{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.IR.ClockGating
-- Description : Static analysis and extraction of clock guards for activity-gated simulation.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module analyzes elaborated VHDL processes to identify synchronous clock-gated
-- processes (processes whose execution is a no-op unless a specific enable/guard signal
-- is active). It emits ClockGuard descriptors used by the VM for dynamic clock subscription.
module Zeno.Elaboration.IR.ClockGating
    ( ClockGuard (..)
    , ClockGatingInfo (..)
    , analyzeClockGuards
    , isClockGatedProcess
    , isRisingEdgeProcess
    , extractRisingEdge
    )
where

import Data.Array (Array, assocs, bounds, elems, (!))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import Data.Maybe (catMaybes, listToMaybe)
import qualified Debug.Trace

import Zeno.Elaboration.IR.Core
    ( BinOpKind (..)
    , Instr (..)
    , Logic9 (..)
    , MemIndex
    , ProcessG (..)
    , ProcessID
    , UnOpKind (..)
    , Value (..)
    )

-- | Represents a dynamic guard on a synchronous process.
-- When ANY condition in @cgActiveConds@ is satisfied, the process is subscribed to @cgClockSig@.
-- Otherwise, the process is desensitized from @cgClockSig@.
data ClockGuard = ClockGuard
    { cgClockSig :: {-# UNPACK #-} !MemIndex
      -- ^ Clock signal memory index
    , cgActiveConds :: ![(MemIndex, Value)]
      -- ^ OR'd list of (guardSig, activeVal)
    , cgProcID :: {-# UNPACK #-} !ProcessID
      -- ^ Process ID
    }
    deriving (Show, Eq)

-- | Aggregated clock gating information for the simulation runtime.
data ClockGatingInfo = ClockGatingInfo
    { cgiGuards :: ![ClockGuard]
    , cgiAlwaysActive :: !(IM.IntMap IS.IntSet)
      -- ^ Clock signal -> Set of un-gated process IDs
    , cgiRisingEdge :: !(IM.IntMap IS.IntSet)
      -- ^ Clock signal -> Set of process IDs that only run on rising edge
    }
    deriving (Show, Eq)

-- | Analyze a list of processes and extract clock-gated processes vs always-active processes.
analyzeClockGuards :: [ProcessG step frame] -> ClockGatingInfo
analyzeClockGuards procs =
    let -- 1. Identify all processes and their wait conditions
        detected =
            [ (p, findWaitClock (procInsts p) low high)
            | p <- procs
            , let (low, high) = bounds (procInsts p)
            , high >= low
            ]
        rawGuards =
            [ (p, clk, conds)
            | (p, Just (clkSigs, waitPos)) <- detected
            , let (low, high) = bounds (procInsts p)
            , Just (clk, conds) <- [extractGuard (procInsts p) low high waitPos clkSigs]
            ]
        gatedPids = IS.fromList [procID p | (p, _, _) <- rawGuards]
        gatedClocks = IS.fromList [clk | (_, clk, _) <- rawGuards]
        edgeClocks =
            IS.fromList
                [ clk
                | (p, _) <- detected
                , let (low, high) = bounds (procInsts p)
                , Just (clk, _) <- [findClockEdge (procInsts p) low high]
                ]
        allClockSigs = IS.union gatedClocks edgeClocks

        guards = [ClockGuard clk conds (procID p) | (p, clk, conds) <- rawGuards]

        -- Populate AlwaysActive for un-gated processes on clock signals
        alwaysActiveMap =
            if null guards
                then
                    foldl'
                        ( \m (p, mWait) ->
                            case mWait of
                                Just (clkSigs, _) ->
                                    foldl'
                                        ( \acc clk ->
                                            IM.insertWith IS.union clk (IS.singleton (procID p)) acc
                                        )
                                        m
                                        clkSigs
                                _ -> m
                        )
                        IM.empty
                        detected
                else
                    foldl'
                        ( \m (p, mWait) ->
                            let pid = procID p
                             in if IS.member pid gatedPids
                                    then m
                                    else case mWait of
                                        Just (clkSigs, _) ->
                                            foldl'
                                                ( \acc clk ->
                                                    if IS.member clk allClockSigs
                                                        then
                                                            IM.insertWith
                                                                IS.union
                                                                clk
                                                                (IS.singleton pid)
                                                                acc
                                                        else acc
                                                )
                                                m
                                                clkSigs
                                        Nothing -> m
                        )
                        IM.empty
                        detected

        risingEdgeList =
            [ (clkSig, procID p)
            | (p, Just (clkSigs, waitPos)) <- detected
            , let (low, high) = bounds (procInsts p)
            , let res =
                    if "zeno:rising_edge" `elem` procPath p
                        then case findClockEdge (procInsts p) low high of
                            Just (clk, _) | clk `elem` clkSigs -> Just clk
                            _ -> Nothing
                        else extractRisingEdge (procInsts p) low high waitPos clkSigs
            , Just clkSig <- [res]
            ]
        risingEdgeMap =
            foldl'
                (\m (clk, pid) -> IM.insertWith IS.union clk (IS.singleton pid) m)
                IM.empty
                risingEdgeList
     in ClockGatingInfo
            { cgiGuards = guards
            , cgiAlwaysActive = alwaysActiveMap
            , cgiRisingEdge = risingEdgeMap
            }

-- | Check if the process contains a single Wait instruction on clock/reset signals.
findWaitClock :: Array Int Instr -> Int -> Int -> Maybe ([MemIndex], Int)
findWaitClock arr _low _high =
    let waits = [(sigs, i) | (i, Wait sigs Nothing) <- assocs arr, not (null sigs)]
     in case waits of
            [(sigs, pos)] -> Just (sigs, pos)
            _ -> Nothing

-- | Find LoadEvent instruction anywhere in the first 250 instructions
findClockEdge :: Array Int Instr -> Int -> Int -> Maybe (MemIndex, Int)
findClockEdge arr low high =
    let scan i
            | i > min (low + 250) (high - 1) = Nothing
            | otherwise = case arr ! i of
                LoadEvent clk _dest -> Just (clk, i)
                _ -> scan (i + 1)
     in scan low

-- | Inspect instruction sequence to detect:
-- 1. Optional async reset before clock edge
-- 2. rising_edge(clk) condition
-- 3. if enable = '1' guard
extractGuard
    :: Array Int Instr -> Int -> Int -> Int -> [MemIndex] -> Maybe (MemIndex, [(MemIndex, Value)])
extractGuard arr low high waitPos clkSigs
    | length clkSigs > 2 || null clkSigs = Nothing
    | otherwise = do
        (clkSig, eventIdx) <- findClockEdge arr low high
        if clkSig `notElem` clkSigs
            then Nothing
            else do
                -- Check async reset if clkSigs has 2 signals
                mRstCond <- case filter (/= clkSig) clkSigs of
                    [] -> checkNoAsyncReset low (eventIdx - 1)
                    [rstSig] -> checkAsyncReset low (eventIdx - 1) rstSig
                    _ -> Nothing
                -- Check clock edge exit jump
                edgeExitIdx <- findEdgeExit (eventIdx + 1) (min (eventIdx + 32) (high - 1))
                -- Check enable guard immediately following edgeExitIdx
                (guardSig, activeVal) <-
                    findStrictEnable (edgeExitIdx + 1) clkSig (fmap fst mRstCond)
                let allConds = case mRstCond of
                        Just rstCond -> [rstCond, (guardSig, activeVal)]
                        Nothing -> [(guardSig, activeVal)]
                return (clkSig, allConds)
    where
        resolveJump seen tgt
            | tgt == waitPos || tgt == waitPos + 1 = tgt
            | tgt `elem` seen = tgt
            | tgt >= low && tgt <= high = case arr ! tgt of
                Jump off -> resolveJump (tgt : seen) (tgt + off)
                _ -> tgt
            | otherwise = tgt

        isWaitExit tgt = isWaitExitWith arr low high waitPos tgt

        -- Verify instructions before eventIdx have no side-effects when there's no async reset
        checkNoAsyncReset cur limit
            | cur > limit = Just Nothing
            | otherwise = case arr ! cur of
                ScheduleAssign{} -> Nothing
                ScheduleSliceAssign{} -> Nothing
                ScheduleArraySliceAssign{} -> Nothing
                StoreArray{} -> Nothing
                StoreSlice{} -> Nothing
                StoreRecordField{} -> Nothing
                StoreGCField{} -> Nothing
                CopyMem{} -> Nothing
                StoreGCElem{} -> Nothing
                Call{} -> Nothing
                Assert{} -> Nothing
                _ -> checkNoAsyncReset (cur + 1) limit

        matchEq (BinOp op s1 s2 d)
            | op `elem` [OpEq, OpEqInt, OpEqBit, OpEqLogic] = Just (s1, s2, d)
        matchEq _ = Nothing

        isCondOp op = op `elem` [OpCondition, OpConditionLogic, OpConditionBit]

        -- Check async reset pattern: Eq rstSig val boolReg -> JumpIfNot boolReg to_clk_check
        -- and the reset body jumps to waitPos
        checkAsyncReset cur limit rstSig =
            scanRst cur
            where
                scanRst i
                    | i > limit = Nothing
                    | otherwise = case arr ! i of
                        inst
                            | Just (s1, s2, boolReg) <- matchEq inst
                            , s1 == rstSig || s2 == rstSig ->
                                case (lookupConst s1, lookupConst s2) of
                                    (Just val, Nothing)
                                        | s2 == rstSig -> checkRstJump (i + 1) val boolReg
                                    (Nothing, Just val)
                                        | s1 == rstSig -> checkRstJump (i + 1) val boolReg
                                    _ -> Nothing
                        LoadConst{} -> scanRst (i + 1)
                        Move{} -> scanRst (i + 1)
                        _ -> Nothing

                checkRstJump j val boolReg
                    | j > limit = Nothing
                    | otherwise = case arr ! j of
                        UnOp op src dest
                            | isCondOp op && src == boolReg -> checkRstJump (j + 1) val dest
                        JumpIfNot condReg _offset
                            | condReg == boolReg ->
                                if hasResetExitToWait (j + 1) limit
                                    then Just (Just (rstSig, val))
                                    else Nothing
                        _ -> Nothing

                hasResetExitToWait j lim
                    | j > lim = False
                    | otherwise = case arr ! j of
                        Jump off | isWaitExit (j + off) -> True
                        _ -> hasResetExitToWait (j + 1) lim

        -- Find the JumpIfNot following eventIdx that exits to waitPos when not on clock edge
        findEdgeExit cur limit
            | cur > limit = Nothing
            | otherwise = case arr ! cur of
                JumpIfNot _cond offset
                    | isWaitExit (cur + offset) -> Just cur
                _ -> findEdgeExit (cur + 1) limit

        -- Find strict enable guard directly following edgeExitIdx
        findStrictEnable cur clkSig mRstSig =
            scanEn cur
            where
                scanEn i
                    | i > min (cur + 16) (waitPos - 1) = Nothing
                    | otherwise = case arr ! i of
                        inst
                            | Just (s1, s2, boolReg) <- matchEq inst
                            , s1 /= clkSig
                                && s2 /= clkSig
                                && Just s1 /= mRstSig
                                && Just s2 /= mRstSig ->
                                case (lookupConstAt (i - 1) s1, lookupConstAt (i - 1) s2) of
                                    (Just val, Nothing)
                                        | s2 >= 0 -> checkEnJump (i + 1) s2 val boolReg
                                    (Nothing, Just val)
                                        | s1 >= 0 -> checkEnJump (i + 1) s1 val boolReg
                                    _ -> scanEn (i + 1)
                        UnOp OpCondition src boolReg
                            | src >= 0 && src /= clkSig && Just src /= mRstSig ->
                                checkEnJump (i + 1) src (VBool True) boolReg
                        UnOp OpConditionLogic src boolReg
                            | src >= 0 && src /= clkSig && Just src /= mRstSig ->
                                checkEnJump (i + 1) src (VLogic L_1) boolReg
                        UnOp OpConditionBit src boolReg
                            | src >= 0 && src /= clkSig && Just src /= mRstSig ->
                                checkEnJump (i + 1) src (VBit 1) boolReg
                        LoadConst{} -> scanEn (i + 1)
                        Move{} -> scanEn (i + 1)
                        ScheduleAssign{} -> Nothing
                        ScheduleSliceAssign{} -> Nothing
                        ScheduleArraySliceAssign{} -> Nothing
                        StoreArray{} -> Nothing
                        StoreSlice{} -> Nothing
                        StoreRecordField{} -> Nothing
                        StoreGCField{} -> Nothing
                        CopyMem{} -> Nothing
                        StoreGCElem{} -> Nothing
                        Call{} -> Nothing
                        Assert{} -> Nothing
                        _ -> scanEn (i + 1)

                checkEnJump j guardSig val boolReg
                    | j > min (cur + 20) (waitPos - 1) = Nothing
                    | otherwise = case arr ! j of
                        UnOp op src dest
                            | isCondOp op && src == boolReg -> checkEnJump (j + 1) guardSig val dest
                        JumpIfNot condReg offset
                            | condReg == boolReg ->
                                let tgt = j + offset
                                    r = resolveJump [] tgt
                                 in if r == waitPos || r == waitPos + 1
                                        then Just (guardSig, val)
                                        else Nothing
                        _ -> checkEnJump (j + 1) guardSig val boolReg

        -- Helper to look back for constant assignment
        lookupConst = lookupConstAt (high - 1)
        lookupConstAt atPos = lookupConstSeen [] atPos

        lookupConstSeen seen atPos reg
            | reg `elem` seen = Nothing
            | otherwise =
                let findC j
                        | j < low = Nothing
                        | otherwise = case arr ! j of
                            LoadConst v d | d == reg -> Just v
                            Move src d | d == reg -> lookupConstSeen (reg : seen) (j - 1) src
                            _ -> findC (j - 1)
                 in findC (min atPos (high - 1))

-- | Check if a jump target leads directly to waitPos (either landing on waitPos,
-- or falling through to waitPos via straight-line terminal instructions).
isWaitExitWith :: Array Int Instr -> Int -> Int -> Int -> Int -> Bool
isWaitExitWith arr low high waitPos tgt =
    let r = resolveJump [] tgt
     in r == waitPos || r == waitPos + 1 || fallsThrough r
    where
        resolveJump seen cur
            | cur == waitPos || cur == waitPos + 1 = cur
            | cur `elem` seen = cur
            | cur >= low && cur <= high = case arr ! cur of
                Jump off -> resolveJump (cur : seen) (cur + off)
                _ -> cur
            | otherwise = cur

        fallsThrough r =
            r < waitPos
                && r >= max low (waitPos - 32)
                && all isStraightLine [arr ! i | i <- [r .. waitPos - 1]]

        isStraightLine inst = case inst of
            ScheduleAssign{} -> True
            ScheduleSliceAssign{} -> True
            ScheduleArraySliceAssign{} -> True
            Move{} -> True
            LoadConst{} -> True
            Jump 1 -> True
            _ -> False

-- | Inspect instruction sequence to detect if process only runs on rising edge of clkSig
-- and jumps directly to waitPos when not on rising edge.
extractRisingEdge :: Array Int Instr -> Int -> Int -> Int -> [MemIndex] -> Maybe MemIndex
extractRisingEdge arr low high waitPos clkSigs
    | length clkSigs > 2 || null clkSigs = Nothing
    | otherwise = do
        (clkSig, eventIdx) <- findClockEdge arr low high
        if clkSig `notElem` clkSigs
            then Nothing
            else do
                -- Check async reset if clkSigs has 2 signals
                _ <- case filter (/= clkSig) clkSigs of
                    [] -> checkNoAsyncReset low (eventIdx - 1)
                    [rstSig] -> checkAsyncReset low (eventIdx - 1) rstSig
                    _ -> Nothing
                -- Check clock edge exit jump
                _ <- findEdgeExit (eventIdx + 1) (min (eventIdx + 32) (high - 1))
                return clkSig
    where
        resolveJump seen tgt
            | tgt == waitPos || tgt == waitPos + 1 = tgt
            | tgt `elem` seen = tgt
            | tgt >= low && tgt <= high = case arr ! tgt of
                Jump off -> resolveJump (tgt : seen) (tgt + off)
                _ -> tgt
            | otherwise = tgt

        isWaitExit tgt = isWaitExitWith arr low high waitPos tgt

        checkNoAsyncReset cur limit
            | cur > limit = Just Nothing
            | otherwise = case arr ! cur of
                ScheduleAssign{} -> Nothing
                ScheduleSliceAssign{} -> Nothing
                ScheduleArraySliceAssign{} -> Nothing
                StoreArray{} -> Nothing
                StoreSlice{} -> Nothing
                StoreRecordField{} -> Nothing
                StoreGCField{} -> Nothing
                CopyMem{} -> Nothing
                StoreGCElem{} -> Nothing
                Call{} -> Nothing
                Assert{} -> Nothing
                _ -> checkNoAsyncReset (cur + 1) limit

        matchEq (BinOp op s1 s2 d)
            | op `elem` [OpEq, OpEqInt, OpEqBit, OpEqLogic] = Just (s1, s2, d)
        matchEq _ = Nothing

        isCondOp op = op `elem` [OpCondition, OpConditionLogic, OpConditionBit]

        checkAsyncReset cur limit rstSig =
            scanRst cur
            where
                scanRst i
                    | i > limit = Nothing
                    | otherwise = case arr ! i of
                        inst
                            | Just (s1, s2, boolReg) <- matchEq inst
                            , s1 == rstSig || s2 == rstSig ->
                                case (lookupConst s1, lookupConst s2) of
                                    (Just val, Nothing)
                                        | s2 == rstSig -> checkRstJump (i + 1) val boolReg
                                    (Nothing, Just val)
                                        | s1 == rstSig -> checkRstJump (i + 1) val boolReg
                                    _ -> Nothing
                        LoadConst{} -> scanRst (i + 1)
                        Move{} -> scanRst (i + 1)
                        _ -> Nothing

                checkRstJump j val boolReg
                    | j > limit = Nothing
                    | otherwise = case arr ! j of
                        UnOp op src dest
                            | isCondOp op && src == boolReg -> checkRstJump (j + 1) val dest
                        JumpIfNot condReg _offset
                            | condReg == boolReg ->
                                if hasResetExitToWait (j + 1) limit
                                    then Just (Just (rstSig, val))
                                    else Nothing
                        _ -> Nothing

                hasResetExitToWait j lim
                    | j > lim = False
                    | otherwise = case arr ! j of
                        Jump off | isWaitExit (j + off) -> True
                        _ -> hasResetExitToWait (j + 1) lim

        findEdgeExit cur limit
            | cur > limit = Nothing
            | otherwise = case arr ! cur of
                JumpIfNot _cond offset
                    | isWaitExit (cur + offset) -> Just cur
                _ -> findEdgeExit (cur + 1) limit

        lookupConst = lookupConstSeen []

        lookupConstSeen seen reg
            | reg `elem` seen = Nothing
            | otherwise =
                let findC j
                        | j < low = Nothing
                        | otherwise = case arr ! j of
                            LoadConst v d | d == reg -> Just v
                            Move src d | d == reg -> lookupConstSeen (reg : seen) src
                            _ -> findC (j - 1)
                 in findC (high - 1)

-- | Check if a process is clock-gated with dynamic guards.
isClockGatedProcess :: ProcessG step frame -> Bool
isClockGatedProcess p =
    let arr = procInsts p
        (low, high) = bounds arr
     in high >= low && case findWaitClock arr low high of
            Just (clkSigs, waitPos) ->
                case extractGuard arr low high waitPos clkSigs of
                    Just _ -> True
                    Nothing -> False
            Nothing -> False

-- | Check if a process is sensitive only to rising edge of clock (with optional async reset).
isRisingEdgeProcess :: ProcessG step frame -> Bool
isRisingEdgeProcess p =
    let arr = procInsts p
        (low, high) = bounds arr
     in high >= low && case findWaitClock arr low high of
            Just (clkSigs, waitPos) ->
                case extractRisingEdge arr low high waitPos clkSigs of
                    Just _ -> True
                    Nothing -> False
            Nothing -> False
