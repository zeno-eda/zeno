{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Optimization
-- Description : SSA-based optimization passes for Zeno IR.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements optimization passes on the Zeno IR, including
-- inlining, constant folding, common subexpression elimination (CSE),
-- loop invariant code motion (LICM), and SSA destruction.
module Zeno.Optimization
    ( optimizeElaboratedDesign
    , optimizeElaboratedProcesses
    , optimizeProcessesFull
    , optimizeProcesses
    , combineProcesses
    , combineProcessesWithStats
    , ProcessCombineStats (..)
    , DeadCodeStats (..)
    , eliminateDeadProcessesAndSignals
    , eliminateDeadProcessesAndSignalsWithStats
    , ClockGuard (..)
    , ClockGatingInfo (..)
    , analyzeClockGuards
    , CombNodeG (..)
    , CombinatorialDAGG (..)
    , IRCombNode
    , IRCombinatorialDAG
    , emptyCombinatorialDAGG
    , extractCombNode
    , extractCombNodeWith
    , buildCombinatorialDAG
    , buildCombinatorialDAGWithDrivers
    , buildCombinatorialDAGWithSubprogs
    , isCombinatorialProcess
    , isCombinatorialProcessWith
    , inlineSubprograms
    , constantFolding
    , commonSubexprElim
    , loopInvariantCodeMotion
    , deadCodeElimSSA
    , destructSSA
    , resolveParallelCopies
    , optimizeSubprograms
    , optimizePostCombine
    )
where

-- Standard Libraries
import Control.Monad (join, (<=<))
import Data.Array (Array, elems, listArray, (!))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (find, foldl', partition, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , CastKind (..)
    , ElaboratedDesign (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ParamInfo (..)
    , ParamMode (..)
    , ProcessG (..)
    , ProcessID
    , SubprogramG (..)
    , TextioOp (..)
    , TraceMap
    , TraceSignal (..)
    , UnOpKind (..)
    , Value (..)
    , buildInitArrayVal
    , concatBitVecVal
    , concatLogicVecVal
    , concatValues
    , eqValues
    , evalMatchEq
    , evalMatchGe
    , evalMatchGt
    , evalMatchLe
    , evalMatchLt
    , evalMatchNeq
    , getDef
    , getUses
    , isCommutativeBinOp
    , renameInstr
    , renameInstrWith
    )
import Zeno.Elaboration.IR.ClockGating
    ( ClockGatingInfo (..)
    , ClockGuard (..)
    , analyzeClockGuards
    )
import Zeno.Elaboration.IR.CombinatorialDAG
    ( CombNodeG (..)
    , CombinatorialDAGG (..)
    , IRCombNode
    , IRCombinatorialDAG
    , buildCombinatorialDAG
    , buildCombinatorialDAGWithDrivers
    , buildCombinatorialDAGWithSubprogs
    , emptyCombinatorialDAGG
    , extractCombNode
    , extractCombNodeWith
    , isCombinatorialProcess
    , isCombinatorialProcessWith
    )
import Zeno.Elaboration.IR.FSMLowering
    ( inlineWaitProceduresAll
    )
import Zeno.Optimization.DeadSignalElimination
    ( DeadCodeStats (..)
    , eliminateDeadProcessesAndSignals
    , eliminateDeadProcessesAndSignalsWithOpts
    , eliminateDeadProcessesAndSignalsWithStats
    )
import Zeno.Optimization.ProcessCombining
    ( ProcessCombineStats (..)
    , combineProcesses
    , combineProcessesWithStats
    )
import Zeno.Optimization.SSA
    ( BasicBlock (..)
    , computeDominatorTree
    , computeDominatorsDJM
    , computePredecessors
    , findNaturalLoopsFromIdoms
    , splitCriticalEdges
    , toCFG
    , toSSA
    )

lookupSubprogOpt :: CallTarget -> Map.Map Text (SubprogramG step) -> Maybe (SubprogramG step)
lookupSubprogOpt (UserSubprog _ n) m = Map.lookup n m
lookupSubprogOpt (NativeIntrinsic _) _ = Nothing

getNativeOutsLocal :: CallTarget -> [MemIndex] -> [MemIndex]
getNativeOutsLocal (NativeIntrinsic (IntrinTextio tio)) actuals = case (tio, actuals) of
    (TioReadLine, _ : a1 : _) -> [a1]
    (TioRead _ _, a0 : a1 : a2 : _) -> [a0, a1, a2]
    (TioRead _ _, a0 : a1 : _) -> [a0, a1]
    (TioHRead _, a0 : a1 : a2 : _) -> [a0, a1, a2]
    (TioHRead _, a0 : a1 : _) -> [a0, a1]
    (TioORead _, a0 : a1 : a2 : _) -> [a0, a1, a2]
    (TioORead _, a0 : a1 : _) -> [a0, a1]
    (TioWrite _ _, a0 : _) -> [a0]
    (TioHWrite _, a0 : _) -> [a0]
    (TioOWrite _, a0 : _) -> [a0]
    (TioFileOpen, [a0, a1, _, _]) -> [a0, a1]
    (TioFileOpen, a0 : _ : _ : _) -> [a0]
    (TioFileClose, a0 : _) -> [a0]
    _ -> []
getNativeOutsLocal (NativeIntrinsic (IntrinForeign fSpec)) actuals =
    [ act
    | (fa, act) <- zip (fcArgs fSpec) actuals
    , faMode fa /= ParamIn
    ]
getNativeOutsLocal _ _ = []

callOuts :: CallTarget -> [MemIndex] -> Map.Map Text (SubprogramG step) -> [MemIndex]
callOuts target actuals subprogMap = case lookupSubprogOpt target subprogMap of
    Just sub ->
        [ act
        | (ParamInfo mode _, act) <- zip (subParamInfos sub) actuals
        , mode `elem` [ParamOut, ParamInOut]
        ]
    Nothing -> getNativeOutsLocal target actuals

-- | Determine if an instruction is side-effect-free (pure arithmetic/logic/SSA).
isPureInstr :: Instr -> Bool
isPureInstr inst = case inst of
    BinOp{} -> True
    UnOp{} -> True
    LoadConst{} -> True
    Move{} -> True
    EnumToInt{} -> True
    IntToEnum{} -> True
    Cast{} -> True
    Phi{} -> True
    _ -> False

collectInPlaceRegs :: Map.Map Text (SubprogramG step) -> [Instr] -> Set.Set MemIndex
collectInPlaceRegs subprogMap insts =
    Set.fromList $ concatMap getInPlace insts
    where
        getInPlace inst = case inst of
            Call target actuals d ->
                let outRegs = callOuts target actuals subprogMap
                    retRegs = case lookupSubprogOpt target subprogMap of
                        Just sub | subReturnCount sub > 1 -> [d .. d + subReturnCount sub - 1]
                        _ -> []
                 in outRegs ++ retRegs
            StoreArray a _ _ _ _ -> [a]
            LoadArray a _ _ _ _ -> [a]
            StoreSlice a _ _ _ _ _ _ -> [a]
            LoadSlice a _ _ _ _ _ _ -> [a]
            InitArray a _ _ -> [a]
            InitArrayDynamic a _ _ -> [a]
            StoreRecordField r _ _ -> [r]
            StoreGCField h _ _ -> [h]
            LoadRecordField r _ _ -> [r]
            LoadGCField h _ _ -> [h]
            CopyMem s d count -> [s .. s + count - 1] ++ [d .. d + count - 1]
            AllocGC s count _ -> if count > 0 then [s .. s + count - 1] else [s]
            StoreGCElem h _ _ -> [h]
            LoadGCElem h _ _ -> [h]
            _ -> []

getDefsAll :: Map.Map Text (SubprogramG step) -> Instr -> [MemIndex]
getDefsAll subprogMap inst = case inst of
    Call target actuals d ->
        let retCount = case lookupSubprogOpt target subprogMap of
                Just sub -> subReturnCount sub
                Nothing -> 1
            retSlots
                | retCount > 1 = [d .. d + retCount - 1]
                | retCount == 1 = [d]
                | otherwise = []
         in retSlots ++ callOuts target actuals subprogMap
    StoreArray a _ _ _ _ -> [a]
    StoreSlice a _ _ _ _ _ _ -> [a]
    StoreRecordField r _ _ -> [r]
    StoreGCField h _ _ -> [h]
    CopyMem _ d count -> if count > 0 then [d .. d + count - 1] else [d]
    StoreGCElem h _ _ -> [h]
    InitArray a _ _ -> [a]
    InitArrayDynamic a _ _ -> [a]
    _ -> case getDef inst of
        Just d -> [d]
        Nothing -> []

-- | Perform full SSA-based constant folding and DCE across all processes.
optimizeProcessesFull
    :: Int
    -> Map.Map Text (SubprogramG step)
    -> Set.Set MemIndex
    -> TraceMap
    -> [([Instr], ProcessID)]
    -> (Int, [([Instr], ProcessID)])
optimizeProcessesFull initNextMem subprogMap fixedIndices traceMap procs =
    (finalNextMem, reverse ssaProcsRev)
    where
        (nextMemInlined, inlinedProcsRev) =
            foldl'
                ( \(currMem, acc) (insts, pid) ->
                    let (newMem, insts') = inlineSubprograms currMem subprogMap insts
                     in (newMem, (insts', pid) : acc)
                )
                (initNextMem, [])
                procs
        inlinedProcs = reverse inlinedProcsRev
        initialLive = Set.union fixedIndices (Set.fromList (map tsIndex traceMap))
        inPlaceRegs = Set.unions [collectInPlaceRegs subprogMap insts | (insts, _) <- inlinedProcs]
        effectiveFixed = Set.union initialLive inPlaceRegs
        (finalNextMem, ssaProcsRev) =
            foldl' optimizeSingleProc (nextMemInlined, []) inlinedProcs
        optimizeSingleProc (currMem, accProcs) (insts, pid)
            | length insts <= 3 = (currMem, (insts, pid) : accProcs)
            | otherwise = (destructMem, (flatInsts, pid) : accProcs)
            where
                cfg = toCFG insts
                (ssaMem, ssaCfg, versionMap) = toSSA subprogMap currMem effectiveFixed cfg
                foldedCfg = constantFolding subprogMap effectiveFixed ssaCfg
                copiedCfg = foldedCfg
                ssaStart = max currMem 100000
                cseCfg = commonSubexprElim subprogMap effectiveFixed ssaStart versionMap copiedCfg
                licmCfg = case cseCfg of
                    [_] -> cseCfg
                    _ -> loopInvariantCodeMotionWith versionMap effectiveFixed cseCfg
                dceCfg = deadCodeElimSSA effectiveFixed licmCfg
                (destructMem, flatInsts) = destructSSA ssaMem ssaStart versionMap dceCfg

data InstTag = OriginalTag !Int | InlinedTag !Int !Int
    deriving (Show, Eq, Ord)

-- | Inline small subprograms into the instruction stream.
inlineSubprograms :: Int -> Map.Map Text (SubprogramG step) -> [Instr] -> (Int, [Instr])
inlineSubprograms nextMem subprogMap insts =
    (finalMem, zipWith resolveJumps [0 ..] finalTagged)
    where
        initialTagged = zipWith (\idx inst -> (OriginalTag idx, inst)) [0 ..] insts
        (finalMem, _, redirects, finalTagged) = inlineHelper nextMem 0 subprogMap initialTagged
        finalIdxMap =
            Map.fromList
                [ (tag, idx)
                | (idx, (tag, _)) <- zip [0 ..] finalTagged
                ]
        resolveTag t = maybe t resolveTag (Map.lookup t redirects)
        resolveJumps idx (tag, inst) = case inst of
            Jump offset -> Jump (relOffset offset)
            JumpIf c offset -> JumpIf c (relOffset offset)
            JumpIfNot c offset -> JumpIfNot c (relOffset offset)
            _ -> inst
            where
                relOffset offset =
                    Map.findWithDefault
                        (idx + offset)
                        (resolveTag (getTargetTag tag offset))
                        finalIdxMap
                        - idx
        getTargetTag (OriginalTag idx) offset = OriginalTag (idx + offset)
        getTargetTag (InlinedTag cid origPC) offset = InlinedTag cid (origPC + offset)

inlineHelper
    :: Int
    -> Int
    -> Map.Map Text (SubprogramG step)
    -> [(InstTag, Instr)]
    -> (Int, Int, Map.Map InstTag InstTag, [(InstTag, Instr)])
inlineHelper nextMem nextCallID subprogMap tagsAndInsts =
    (finalMem, finalCallID, redirects, reverse res)
    where
        (finalMem, finalCallID, redirects, res) = go nextMem nextCallID Map.empty [] tagsAndInsts
        lookupAt n
            | n < 0 = const Nothing
            | otherwise = listToMaybe . drop n
        go mem cid redirectsAcc acc [] = (mem, cid, redirectsAcc, acc)
        go mem cid redirectsAcc acc ((tag, Call target actuals retDest) : rest)
            | Just sub <- lookupSubprogOpt target subprogMap
            , shouldInline sub target =
                go mem' cid' newRedirects (reverse inlinedBody ++ acc) rest
            | otherwise = go mem cid redirectsAcc ((tag, Call target actuals retDest) : acc) rest
            where
                Just sub = lookupSubprogOpt target subprogMap
                numLocals = subLocalCount sub
                newLocalsStart = mem
                newNextMem = mem + numLocals
                remap idx
                    | idx >= 0 = idx
                    | abs idx <= subParamCount sub = fromMaybe idx (lookupAt (abs idx - 1) actuals)
                    | abs idx <= numLocals = newLocalsStart + (abs idx - 1)
                    | otherwise = idx
                retCount = subReturnCount sub
                retBase = subReturnIdx sub
                finalRemap idx
                    | retCount > 0 && idx <= retBase && idx > retBase - retCount && idx < 0 =
                        retDest + (retBase - idx)
                    | otherwise = remap idx
                remapMap = Map.fromList [(i, finalRemap i) | i <- [-numLocals .. -1]]
                subBody = elems (subInsts sub)
                subLen = length subBody
                replaceReturn idx Return = Jump (subLen - idx)
                replaceReturn _ inst = inst
                bodyWithJumps = zipWith replaceReturn [0 ..] subBody
                bodyTagged =
                    zipWith
                        (\idx inst -> (InlinedTag cid idx, renameInstr inst remapMap))
                        [0 ..]
                        bodyWithJumps
                (mem', cid', bodyRedirects, inlinedBody) =
                    inlineHelper newNextMem (cid + 1) subprogMap bodyTagged
                newRedirects = case inlinedBody of
                    (firstBodyTag, _) : _ ->
                        Map.union bodyRedirects (Map.insert tag firstBodyTag redirectsAcc)
                    [] -> redirectsAcc
        go mem cid redirectsAcc acc (x : rest) = go mem cid redirectsAcc (x : acc) rest

shouldInline :: SubprogramG step -> CallTarget -> Bool
shouldInline sub target =
    not (isNativeCallTarget target)
        && length body < 20
        && not (hasRecursiveCall target body)
        && not (hasWait body)
    where
        body = elems (subInsts sub)
        hasWait b = any isWait b
            where
                isWait (Wait _ _) = True
                isWait _ = False
        hasRecursiveCall t b = any isCallToTarget b
            where
                isCallToTarget (Call ct _ _) = ct == t
                isCallToTarget _ = False

isNativeCallTarget :: CallTarget -> Bool
isNativeCallTarget (NativeIntrinsic _) = True
isNativeCallTarget (UserSubprog _ _) = False

-- | Perform Loop Invariant Code Motion on the CFG.
loopInvariantCodeMotion :: Set.Set MemIndex -> [BasicBlock] -> [BasicBlock]
loopInvariantCodeMotion = loopInvariantCodeMotionWith Map.empty

-- | Perform Loop Invariant Code Motion on the CFG using the SSA version map
-- so instructions whose original register is redefined elsewhere in the loop
-- are never hoisted and clobbered during 'destructSSA'.
loopInvariantCodeMotionWith
    :: Map.Map MemIndex MemIndex -> Set.Set MemIndex -> [BasicBlock] -> [BasicBlock]
loopInvariantCodeMotionWith versionMap fixed cfg =
    let preds = computePredecessors cfg
        idoms = computeDominatorsDJM cfg preds
        loops = findNaturalLoopsFromIdoms cfg idoms preds
     in foldl'
            (\currCfg (header, nodes) -> hoistLoop versionMap fixed currCfg header nodes preds)
            cfg
            loops

-- | Hoist loop invariant instructions out of a single loop.
hoistLoop
    :: Map.Map MemIndex MemIndex
    -> Set.Set MemIndex
    -> [BasicBlock]
    -> Int
    -> Set.Set Int
    -> Map.Map Int [Int]
    -> [BasicBlock]
hoistLoop versionMap fixed cfg headerId loopNodes preds
    | null invariants = cfg
    | null externalPreds = cfg
    | otherwise = rebuild cfg
    where
        invariants = findInvariants versionMap fixed headerId loopNodes cfg
        externalPreds =
            let allPreds = Map.findWithDefault [] headerId preds
             in filter (\p -> not (Set.member p loopNodes)) allPreds
        maxId = maximum (map bbID cfg)
        preHeaderId = maxId + 1
        preHeader =
            BasicBlock
                preHeaderId
                (invariants ++ [JumpBlock headerId])
                [headerId]
        isAmong i invs
            | Just d <- getDef i = any (\inv -> getDef inv == Just d) invs
            | otherwise = False
        rebuild [] = []
        rebuild (b : bs)
            | bbID b == headerId = preHeader : updateHeaderBlock b : rebuild bs
            | otherwise = updateBlock b : rebuild bs
        updateHeaderBlock b =
            let insts' = filter (\i -> not (isAmong i invariants)) (bbInsts b)
                insts'' = map updatePhi insts'
                updatePhi (Phi dest args) =
                    Phi
                        dest
                        ( map
                            ( \(pId, src) ->
                                if pId `elem` externalPreds then (preHeaderId, src) else (pId, src)
                            )
                            args
                        )
                updatePhi inst = inst
             in b{bbInsts = insts''}
        updateBlock b =
            let insts'
                    | Set.member (bbID b) loopNodes =
                        filter (\i -> not (isAmong i invariants)) (bbInsts b)
                    | otherwise = bbInsts b
                (insts'', next')
                    | Set.member (bbID b) (Set.fromList externalPreds) =
                        let repInst = repTarget headerId preHeaderId
                            repNext n
                                | n == headerId = preHeaderId
                                | otherwise = n
                         in (map repInst insts', map repNext (bbNext b))
                    | otherwise = (insts', bbNext b)
             in b{bbInsts = insts'', bbNext = next'}
        repTarget old new inst =
            let rep x = if x == old then new else x
             in case inst of
                    JumpBlock t -> JumpBlock (rep t)
                    JumpIfBlock c t f -> JumpIfBlock c (rep t) (rep f)
                    JumpIfBlockOnly c t -> JumpIfBlockOnly c (rep t)
                    JumpIfNotBlock c f -> JumpIfNotBlock c (rep f)
                    _ -> inst

-- | Identify invariant instructions inside a natural loop.
findInvariants
    :: Map.Map MemIndex MemIndex
    -> Set.Set MemIndex
    -> Int
    -> Set.Set Int
    -> [BasicBlock]
    -> [Instr]
findInvariants versionMap fixed headerId loopNodes cfg =
    reverse (step [] IS.empty initialCandidates)
    where
        loopBlocks = filter (\b -> bbID b == headerId) cfg
        allLoopBlocks = filter (\b -> Set.member (bbID b) loopNodes) cfg
        loopInsts = concatMap bbInsts loopBlocks
        isVolatileLoop = any (any isProcessSuspend . bbInsts) allLoopBlocks
        origReg r = Map.findWithDefault r r versionMap
        defCounts :: IM.IntMap Int
        defCounts =
            foldl'
                (\acc inst -> maybe acc (\d -> IM.insertWith (+) d 1 acc) (getDef inst))
                IM.empty
                (concatMap bbInsts allLoopBlocks)
        origDefCounts :: IM.IntMap Int
        origDefCounts =
            foldl'
                (\acc inst -> maybe acc (\d -> IM.insertWith (+) (origReg d) 1 acc) (getDef inst))
                IM.empty
                (concatMap bbInsts allLoopBlocks)
        loopInstsWithUsedBefore :: [(Instr, IS.IntSet)]
        loopInstsWithUsedBefore = reverse (snd (foldl' stepUsed (IS.empty, []) loopInsts))
            where
                stepUsed (!used, !acc) inst =
                    let used' = foldl' (flip IS.insert) used (getUses inst)
                     in (used', (inst, used) : acc)
        isDefOutside v = not (IM.member v defCounts)
        usesFixed uses = any (`Set.member` fixed) uses
        initialCandidates =
            [ (inst, d, uses)
            | (inst, usedBefore) <- loopInstsWithUsedBefore
            , Just d <- [getDef inst]
            , not (Set.member d fixed)
            , IM.findWithDefault 0 d defCounts == 1
            , IM.findWithDefault 0 (origReg d) origDefCounts == 1
            , not (IS.member d usedBefore)
            , isPureInstr inst
            , let uses = getUses inst
            , not isVolatileLoop || not (usesFixed uses)
            ]
        step !invAcc !invDefs candidates = go [] IS.empty [] candidates
            where
                go !newAcc !newDefs !remRev []
                    | null newAcc = invAcc
                    | otherwise =
                        step (newAcc ++ invAcc) (IS.union newDefs invDefs) (reverse remRev)
                go !newAcc !newDefs !remRev (cand@(inst, d, uses) : rest)
                    | not (IS.member d invDefs)
                    , not (IS.member d newDefs)
                    , all (\u -> isDefOutside u || IS.member u invDefs || IS.member u newDefs) uses =
                        go (inst : newAcc) (IS.insert d newDefs) remRev rest
                    | otherwise =
                        go newAcc newDefs (cand : remRev) rest

-- | Perform Dead Code Elimination on the SSA CFG.
-- Removes pure instructions and dead Phi nodes whose definitions are never used.
deadCodeElimSSA :: Set.Set MemIndex -> [BasicBlock] -> [BasicBlock]
deadCodeElimSSA fixed cfg = step (0 :: Int) cfg
    where
        hasCandidateInst = any (any isDroppableCandidate . bbInsts)
        isDroppableCandidate inst
            | isPureInstr inst, Just d <- getDef inst = Set.notMember d fixed
            | otherwise = False
        step iter blocks
            | iter > 20 || not (hasCandidateInst blocks) = blocks
            | otherwise =
                let allUses =
                        foldl'
                            ( \acc b ->
                                foldl'
                                    (\a inst -> foldl' (flip IS.insert) a (getUses inst))
                                    acc
                                    (bbInsts b)
                            )
                            IS.empty
                            blocks
                    pruneBlock b =
                        let goDrop !changed acc [] = (reverse acc, changed)
                            goDrop !changed acc (inst : rest)
                                | isLive allUses inst = goDrop changed (inst : acc) rest
                                | otherwise = goDrop True acc rest
                            (insts', chg) = goDrop False [] (bbInsts b)
                         in (b{bbInsts = insts'}, chg)
                    stepBlocks (!acc, !anyChg) b =
                        let (b', chg) = pruneBlock b
                         in (b' : acc, anyChg || chg)
                    (newBlocksRev, anyChanged) = foldl' stepBlocks ([], False) blocks
                 in if anyChanged
                        then step (iter + 1) (reverse newBlocksRev)
                        else blocks

        isLive allUses inst
            | Just d <- getDef inst =
                Set.member d fixed || IS.member d allUses || not (isPureInstr inst)
            | otherwise = True

-- | Perform dead-code elimination across all processes (Stub for flat lists).
optimizeProcesses :: TraceMap -> [([Instr], ProcessID)] -> [([Instr], ProcessID)]
optimizeProcesses _traceMap procs = procs -- Flat list filtering breaks jump offsets!

-- | Fold constant expressions and propagate values.
constantFolding
    :: Map.Map Text (SubprogramG step) -> Set.Set MemIndex -> [BasicBlock] -> [BasicBlock]
constantFolding subprogMap fixed cfg = step (0 :: Int) Map.empty cfg
    where
        step iter constants blocks
            | iter > 10 = blocks -- Safety limit
            | otherwise =
                let (newConstants, newBlocksRev, changed) =
                        foldl' processBlock (constants, [], False) blocks
                    newBlocks = reverse newBlocksRev
                 in if changed
                        then step (iter + 1) newConstants newBlocks
                        else newBlocks
        processBlock (c, bs, chg) b =
            let (c', instsRev, chg') =
                    foldl' (processInstr b) (c, [], False) (bbInsts b)
             in (c', b{bbInsts = reverse instsRev} : bs, chg || chg')
        processInstr _b (cc, is, cChg) inst
            | Just val <- evaluateInstr inst cc
            , Just dest <- getDef inst
            , Set.notMember dest fixed =
                let alreadyKnown = Map.lookup dest cc == Just val
                 in if alreadyKnown
                        then (cc, inst : is, cChg)
                        else (Map.insert dest val cc, LoadConst val dest : is, True)
            | Just _val <- evaluateInstr inst cc =
                (cc, inst : is, cChg)
            | Phi dest args <- inst
            , not (null args)
            , argVals <- map (\(_, src) -> Map.lookup src cc) args
            , Just firstVal : _ <- argVals
            , all (== Just firstVal) argVals
            , Set.notMember dest fixed =
                let alreadyKnown = Map.lookup dest cc == Just firstVal
                 in if alreadyKnown
                        then (cc, inst : is, cChg)
                        else (Map.insert dest firstVal cc, LoadConst firstVal dest : is, True)
            | Phi dest _ <- inst =
                (Map.delete dest cc, inst : is, cChg)
            | otherwise =
                let cc' = foldl' (flip Map.delete) cc (getDefsAll subprogMap inst)
                 in (cc', inst : is, cChg)

-- | Return 'True' if a binary opcode produces a 'VBool' value.
isBoolProducingBinOp :: (MemIndex -> Bool) -> BinOpKind -> MemIndex -> MemIndex -> Bool
isBoolProducingBinOp isBool op s1 s2
    | op `elem` [OpAnd, OpOr, OpXor] = isBool s1 && isBool s2
    | otherwise = case op of
        OpEq -> True
        OpNeq -> True
        OpLt -> True
        OpLte -> True
        OpGt -> True
        OpGte -> True
        OpEqInt -> True
        OpNeqInt -> True
        OpLtInt -> True
        OpLteInt -> True
        OpGtInt -> True
        OpGteInt -> True
        OpEqReal -> True
        OpNeqReal -> True
        OpLtReal -> True
        OpLteReal -> True
        OpGtReal -> True
        OpGteReal -> True
        OpEqTime -> True
        OpNeqTime -> True
        OpLtTime -> True
        OpLteTime -> True
        OpGtTime -> True
        OpGteTime -> True
        OpEqBit -> True
        OpNeqBit -> True
        OpLtBit -> True
        OpLteBit -> True
        OpGtBit -> True
        OpGteBit -> True
        OpEqLogic -> True
        OpNeqLogic -> True
        OpLtLogic -> True
        OpLteLogic -> True
        OpGtLogic -> True
        OpGteLogic -> True
        OpEqBitVec -> True
        OpNeqBitVec -> True
        OpLtBitVec -> True
        OpLteBitVec -> True
        OpGtBitVec -> True
        OpGteBitVec -> True
        OpEqLogicVec -> True
        OpNeqLogicVec -> True
        OpLtLogicVec -> True
        OpLteLogicVec -> True
        OpGtLogicVec -> True
        OpGteLogicVec -> True
        OpEqString -> True
        OpNeqString -> True
        OpLtString -> True
        OpLteString -> True
        OpGtString -> True
        OpGteString -> True
        OpEqBool -> True
        OpNeqBool -> True
        _ -> False

-- | Return 'True' if a unary opcode produces a 'VBool' value.
isBoolProducingUnOp :: (MemIndex -> Bool) -> UnOpKind -> MemIndex -> Bool
isBoolProducingUnOp isBool uop s = case uop of
    OpCondition -> True
    OpConditionBit -> True
    OpConditionLogic -> True
    OpNot -> isBool s
    _ -> False

-- | Evaluate a single IR instruction if all operands are known constants.
evaluateInstr :: Instr -> Map.Map MemIndex Value -> Maybe Value
evaluateInstr inst c = eval inst
    where
        getVal idx = Map.lookup idx c
        binOp op s1 s2 = join (liftA2 op (getVal s1) (getVal s2))
        unOp op = op <=< getVal
        relOp op s1 s2 = liftA2 op (getVal s1) (getVal s2)

        eval (BinOp op s1 s2 _) = evalBinOp op s1 s2
        eval (UnOp op s1 _) = evalUnOp op s1
        eval (LoadConst v _) = Just v
        eval (Move s1 _) = getVal s1
        eval (EnumToInt s1 _) = do
            v <- getVal s1
            case v of
                VEnum i -> Just (VInt i)
                VInt i -> Just (VInt i)
                _ -> Nothing
        eval (IntToEnum s1 _) = do
            v <- getVal s1
            case v of
                VInt i -> Just (VEnum i)
                VEnum i -> Just (VEnum i)
                _ -> Nothing
        eval (Cast t s1 _) = do
            v <- getVal s1
            evalCast t v
        eval _ = Nothing

        evalBinOp op s1 s2 = case op of
            OpAdd -> binOp safeAdd s1 s2
            OpAddInt -> binOp safeAdd s1 s2
            OpAddReal -> binOp safeAdd s1 s2
            OpAddTime -> binOp safeAdd s1 s2
            OpSub -> binOp safeSub s1 s2
            OpSubInt -> binOp safeSub s1 s2
            OpSubReal -> binOp safeSub s1 s2
            OpSubTime -> binOp safeSub s1 s2
            OpMul -> binOp safeMul s1 s2
            OpMulInt -> binOp safeMul s1 s2
            OpMulReal -> binOp safeMul s1 s2
            OpMulTimeInt -> binOp safeMul s1 s2
            OpMulIntTime -> binOp safeMul s1 s2
            OpMulTimeReal -> binOp safeMul s1 s2
            OpMulRealTime -> binOp safeMul s1 s2
            OpDiv -> binOp safeDiv s1 s2
            OpDivInt -> binOp safeDiv s1 s2
            OpDivReal -> binOp safeDiv s1 s2
            OpDivTime -> binOp safeDiv s1 s2
            OpDivTimeInt -> binOp safeDiv s1 s2
            OpDivTimeReal -> binOp safeDiv s1 s2
            OpMod -> binOp safeMod s1 s2
            OpModInt -> binOp safeMod s1 s2
            OpModReal -> binOp safeMod s1 s2
            OpRem -> binOp safeRem s1 s2
            OpRemInt -> binOp safeRem s1 s2
            OpPow -> binOp safePow s1 s2
            OpPowInt -> binOp safePow s1 s2
            OpPowReal -> binOp safePow s1 s2
            OpPowRealInt -> binOp safePow s1 s2
            OpConcat -> binOp safeConcat s1 s2
            OpConcatString -> binOp safeConcat s1 s2
            OpConcatBitVec -> binOp safeConcatBitVec s1 s2
            OpConcatLogicVec -> binOp safeConcatLogicVec s1 s2
            OpAnd -> binOp safeAnd s1 s2
            OpAndBool -> binOp safeAnd s1 s2
            OpAndBit -> binOp safeAnd s1 s2
            OpAndLogic -> binOp safeAnd s1 s2
            OpAndBitVec -> binOp safeAnd s1 s2
            OpAndLogicVec -> binOp safeAnd s1 s2
            OpOr -> binOp safeOr s1 s2
            OpOrBool -> binOp safeOr s1 s2
            OpOrBit -> binOp safeOr s1 s2
            OpOrLogic -> binOp safeOr s1 s2
            OpOrBitVec -> binOp safeOr s1 s2
            OpOrLogicVec -> binOp safeOr s1 s2
            OpXor -> binOp safeXor s1 s2
            OpXorBool -> binOp safeXor s1 s2
            OpXorBit -> binOp safeXor s1 s2
            OpXorLogic -> binOp safeXor s1 s2
            OpXorBitVec -> binOp safeXor s1 s2
            OpXorLogicVec -> binOp safeXor s1 s2
            OpEq -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqInt -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqReal -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqTime -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqBit -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqLogic -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqBitVec -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqLogicVec -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqString -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpEqBool -> relOp (\v1 v2 -> VBool (eqValues v1 v2)) s1 s2
            OpMatchEq -> relOp evalMatchEq s1 s2
            OpMatchEqBit -> relOp evalMatchEq s1 s2
            OpMatchEqLogic -> relOp evalMatchEq s1 s2
            OpMatchEqBitVec -> relOp evalMatchEq s1 s2
            OpMatchEqLogicVec -> relOp evalMatchEq s1 s2
            OpMatchNeq -> relOp evalMatchNeq s1 s2
            OpMatchNeqBit -> relOp evalMatchNeq s1 s2
            OpMatchNeqLogic -> relOp evalMatchNeq s1 s2
            OpMatchNeqBitVec -> relOp evalMatchNeq s1 s2
            OpMatchNeqLogicVec -> relOp evalMatchNeq s1 s2
            OpMatchLt -> relOp evalMatchLt s1 s2
            OpMatchLtLogic -> relOp evalMatchLt s1 s2
            OpMatchLtLogicVec -> relOp evalMatchLt s1 s2
            OpMatchLte -> relOp evalMatchLe s1 s2
            OpMatchLteLogic -> relOp evalMatchLe s1 s2
            OpMatchLteLogicVec -> relOp evalMatchLe s1 s2
            OpMatchGt -> relOp evalMatchGt s1 s2
            OpMatchGtLogic -> relOp evalMatchGt s1 s2
            OpMatchGtLogicVec -> relOp evalMatchGt s1 s2
            OpMatchGte -> relOp evalMatchGe s1 s2
            OpMatchGteLogic -> relOp evalMatchGe s1 s2
            OpMatchGteLogicVec -> relOp evalMatchGe s1 s2
            OpNeq -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqInt -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqReal -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqTime -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqBit -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqLogic -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqBitVec -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqLogicVec -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqString -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpNeqBool -> relOp (\v1 v2 -> VBool (not (eqValues v1 v2))) s1 s2
            OpLt -> binOp safeLt s1 s2
            OpLtInt -> binOp safeLt s1 s2
            OpLtReal -> binOp safeLt s1 s2
            OpLtTime -> binOp safeLt s1 s2
            OpLtBit -> binOp safeLt s1 s2
            OpLtLogic -> binOp safeLt s1 s2
            OpLtBitVec -> binOp safeLt s1 s2
            OpLtLogicVec -> binOp safeLt s1 s2
            OpLtString -> binOp safeLt s1 s2
            OpLte -> binOp safeLte s1 s2
            OpLteInt -> binOp safeLte s1 s2
            OpLteReal -> binOp safeLte s1 s2
            OpLteTime -> binOp safeLte s1 s2
            OpLteBit -> binOp safeLte s1 s2
            OpLteLogic -> binOp safeLte s1 s2
            OpLteBitVec -> binOp safeLte s1 s2
            OpLteLogicVec -> binOp safeLte s1 s2
            OpLteString -> binOp safeLte s1 s2
            OpGt -> binOp safeGt s1 s2
            OpGtInt -> binOp safeGt s1 s2
            OpGtReal -> binOp safeGt s1 s2
            OpGtTime -> binOp safeGt s1 s2
            OpGtBit -> binOp safeGt s1 s2
            OpGtLogic -> binOp safeGt s1 s2
            OpGtBitVec -> binOp safeGt s1 s2
            OpGtLogicVec -> binOp safeGt s1 s2
            OpGtString -> binOp safeGt s1 s2
            OpGte -> binOp safeGte s1 s2
            OpGteInt -> binOp safeGte s1 s2
            OpGteReal -> binOp safeGte s1 s2
            OpGteTime -> binOp safeGte s1 s2
            OpGteBit -> binOp safeGte s1 s2
            OpGteLogic -> binOp safeGte s1 s2
            OpGteBitVec -> binOp safeGte s1 s2
            OpGteLogicVec -> binOp safeGte s1 s2
            OpGteString -> binOp safeGte s1 s2
            _ -> Nothing

        evalUnOp op s1 = case op of
            OpAbs -> unOp safeAbs s1
            OpAbsInt -> unOp safeAbs s1
            OpAbsReal -> unOp safeAbs s1
            OpAbsTime -> unOp safeAbs s1
            OpNeg -> unOp safeNeg s1
            OpNegInt -> unOp safeNeg s1
            OpNegReal -> unOp safeNeg s1
            OpNegTime -> unOp safeNeg s1
            OpNot -> unOp safeNot s1
            OpNotBool -> unOp safeNot s1
            OpNotBit -> unOp safeNot s1
            OpNotLogic -> unOp safeNot s1
            OpNotBitVec -> unOp safeNot s1
            OpNotLogicVec -> unOp safeNot s1
            _ -> Nothing

        evalCast CastToInt (VReal r) = Just (VInt (round r))
        evalCast CastToInt (VInt i) = Just (VInt i)
        evalCast CastToInt (VTime t) = Just (VInt (fromIntegral t))
        evalCast CastToReal (VInt i) = Just (VReal (fromIntegral i))
        evalCast CastToReal (VReal r) = Just (VReal r)
        evalCast CastToReal (VTime t) = Just (VReal (fromIntegral t))
        evalCast CastToTime (VInt i) = Just (VTime (fromIntegral i))
        evalCast CastToTime (VReal r) = Just (VTime (round r))
        evalCast CastToTime (VTime t) = Just (VTime t)
        evalCast _ _ = Nothing

-- | Perform safe constant addition.
safeAdd :: Value -> Value -> Maybe Value
safeAdd (VInt a) (VInt b) = Just (VInt (a + b))
safeAdd (VReal a) (VReal b) = Just (VReal (a + b))
safeAdd (VTime a) (VTime b) = Just (VTime (a + b))
safeAdd _ _ = Nothing

-- | Perform safe constant subtraction.
safeSub :: Value -> Value -> Maybe Value
safeSub (VInt a) (VInt b) = Just (VInt (a - b))
safeSub (VReal a) (VReal b) = Just (VReal (a - b))
safeSub (VTime a) (VTime b) = Just (VTime (a - b))
safeSub _ _ = Nothing

-- | Perform safe constant multiplication.
safeMul :: Value -> Value -> Maybe Value
safeMul (VInt a) (VInt b) = Just (VInt (a * b))
safeMul (VReal a) (VReal b) = Just (VReal (a * b))
safeMul (VTime a) (VInt b) = Just (VTime (a * b))
safeMul (VInt a) (VTime b) = Just (VTime (a * b))
safeMul (VTime a) (VReal b) = Just (VTime (round (fromIntegral a * b)))
safeMul (VReal a) (VTime b) = Just (VTime (round (a * fromIntegral b)))
safeMul _ _ = Nothing

-- | Perform safe constant division.
safeDiv :: Value -> Value -> Maybe Value
safeDiv (VInt a) (VInt b) | b /= 0 = Just (VInt (a `div` b))
safeDiv (VReal a) (VReal b) | b /= 0.0 = Just (VReal (a / b))
safeDiv (VTime a) (VInt b) | b /= 0 = Just (VTime (a `div` b))
safeDiv (VTime a) (VTime b) | b /= 0 = Just (VInt (a `div` b))
safeDiv (VTime a) (VReal b) | b /= 0.0 = Just (VTime (round (fromIntegral a / b)))
safeDiv _ _ = Nothing

-- | Perform safe constant modulo.
safeMod :: Value -> Value -> Maybe Value
safeMod (VInt a) (VInt b) | b /= 0 = Just (VInt (a `mod` b))
safeMod _ _ = Nothing

-- | Perform safe constant remainder.
safeRem :: Value -> Value -> Maybe Value
safeRem (VInt a) (VInt b) | b /= 0 = Just (VInt (a `rem` b))
safeRem _ _ = Nothing

-- | Perform safe constant exponentiation.
safePow :: Value -> Value -> Maybe Value
safePow (VInt a) (VInt b) | b >= 0 = Just (VInt (a ^ b))
safePow (VReal a) (VReal b) = Just (VReal (a ** b))
safePow _ _ = Nothing

-- | Perform safe constant array concatenation.
safeConcat :: Value -> Value -> Maybe Value
safeConcat v1 v2 = Just (concatValues v1 v2)

safeConcatLogicVec :: Value -> Value -> Maybe Value
safeConcatLogicVec v1 v2 = Just (concatLogicVecVal v1 v2)

safeConcatBitVec :: Value -> Value -> Maybe Value
safeConcatBitVec v1 v2 = Just (concatBitVecVal v1 v2)

-- | Perform safe constant absolute value.
safeAbs :: Value -> Maybe Value
safeAbs (VInt a) = Just (VInt (abs a))
safeAbs (VReal a) = Just (VReal (abs a))
safeAbs _ = Nothing

-- | Perform safe constant negation.
safeNeg :: Value -> Maybe Value
safeNeg (VInt a) = Just (VInt (-a))
safeNeg (VReal a) = Just (VReal (-a))
safeNeg _ = Nothing

-- | Perform safe constant logical AND.
safeAnd :: Value -> Value -> Maybe Value
safeAnd (VBool a) (VBool b) = Just (VBool (a && b))
safeAnd _ _ = Nothing

-- | Perform safe constant logical OR.
safeOr :: Value -> Value -> Maybe Value
safeOr (VBool a) (VBool b) = Just (VBool (a || b))
safeOr _ _ = Nothing

-- | Perform safe constant logical NOT.
safeNot :: Value -> Maybe Value
safeNot (VBool a) = Just (VBool (not a))
safeNot _ = Nothing

-- | Perform safe constant logical XOR.
safeXor :: Value -> Value -> Maybe Value
safeXor (VBool a) (VBool b) = Just (VBool (a /= b))
safeXor _ _ = Nothing

-- | Perform safe constant less-than comparison.
safeLt :: Value -> Value -> Maybe Value
safeLt (VInt a) (VInt b) = Just (VBool (a < b))
safeLt (VReal a) (VReal b) = Just (VBool (a < b))
safeLt _ _ = Nothing

-- | Perform safe constant less-than-or-equal comparison.
safeLte :: Value -> Value -> Maybe Value
safeLte (VInt a) (VInt b) = Just (VBool (a <= b))
safeLte (VReal a) (VReal b) = Just (VBool (a <= b))
safeLte _ _ = Nothing

-- | Perform safe constant greater-than comparison.
safeGt :: Value -> Value -> Maybe Value
safeGt (VInt a) (VInt b) = Just (VBool (a > b))
safeGt (VReal a) (VReal b) = Just (VBool (a > b))
safeGt _ _ = Nothing

-- | Perform safe constant greater-than-or-equal comparison.
safeGte :: Value -> Value -> Maybe Value
safeGte (VInt a) (VInt b) = Just (VBool (a >= b))
safeGte (VReal a) (VReal b) = Just (VBool (a >= b))
safeGte _ _ = Nothing

getRegs :: Instr -> [MemIndex]
getRegs inst = case getDef inst of
    Just d -> d : getUses inst
    Nothing -> getUses inst

-- | Destruct SSA form back to flat instructions.
-- Returns the next available memory index after destruction.
destructSSA :: Int -> Int -> Map.Map MemIndex MemIndex -> [BasicBlock] -> (Int, [Instr])
destructSSA nextMem ssaStart versionMap cfgRaw =
    (destructNextMem, zipWith mapJump [0 ..] (reverse flatInstsWithoutJumpsRev))
    where
        hasPhis = any (any isPhi . bbInsts) cfgRaw
        (afterPhiMem, withMovesNoPhis)
            | not hasPhis = (nextMem, IM.fromList [(bbID b, b) | b <- cfgRaw])
            | otherwise =
                let cfg = splitCriticalEdges cfgRaw
                    phiCopies =
                        IM.fromListWith
                            (++)
                            [ (pId, [(src, dest)])
                            | b <- cfg
                            , Phi dest args <- bbInsts b
                            , (pId, src) <- args
                            ]
                    (m', withMoves) =
                        foldl'
                            insertMovesForPred
                            (nextMem, IM.fromList [(bbID b, b) | b <- cfg])
                            (IM.toList phiCopies)
                    insertMovesForPred (currMem, blks) (pId, copies)
                        | Just predBlock <- IM.lookup pId blks =
                            let (newMem, moves) = resolveParallelCopies currMem copies
                                (term, bodyRev) = case reverse (bbInsts predBlock) of
                                    [] -> (Halt, [])
                                    (t : br) -> (t, br)
                                newPredInsts = reverse (term : reverse moves ++ bodyRev)
                             in (newMem, IM.insert pId (predBlock{bbInsts = newPredInsts}) blks)
                        | otherwise = (currMem, blks)
                 in (m', IM.map (\b -> b{bbInsts = filter (not . isPhi) (bbInsts b)}) withMoves)
        isPhi Phi{} = True
        isPhi _ = False
        allSSA =
            IS.toAscList $
                foldl'
                    ( \acc b ->
                        foldl'
                            ( \acc' inst ->
                                foldl'
                                    (\s r -> if r >= ssaStart then IS.insert r s else s)
                                    acc'
                                    (getRegs inst)
                            )
                            acc
                            (bbInsts b)
                    )
                    IS.empty
                    (IM.elems withMovesNoPhis)
        (completeIM, destructNextMem) =
            foldl'
                ( \(m, currMem) r -> case Map.lookup r versionMap of
                    Just orig -> (IM.insert r orig m, currMem)
                    Nothing -> (IM.insert r currMem m, currMem + 1)
                )
                (IM.empty, afterPhiMem)
                allSSA
        renamedBlocks
            | IM.null completeIM = withMovesNoPhis
            | otherwise =
                let repReg r = IM.findWithDefault r r completeIM
                 in IM.map
                        ( \b ->
                            b
                                { bbInsts =
                                    filter
                                        (not . isNoOpMove)
                                        (map (renameInstrWith repReg) (bbInsts b))
                                }
                        )
                        withMovesNoPhis
        isNoOpMove (Move s d) = s == d
        isNoOpMove _ = False
        -- Keep the entry block (head cfgRaw) at PC 0 even if a pass (such as
        -- LICM hoisting a preheader before block 0) gave it a higher bbID.
        linearBlocks = case cfgRaw of
            (entry : _) ->
                let eid = bbID entry
                    allBlocks = IM.elems renamedBlocks
                 in filter ((== eid) . bbID) allBlocks
                        ++ sortOn bbID (filter ((/= eid) . bbID) allBlocks)
            [] -> sortOn bbID (IM.elems renamedBlocks)
        pairWithNext [] = []
        pairWithNext [b] = [(b, Nothing)]
        pairWithNext (b1 : b2 : bs) = (b1, Just (bbID b2)) : pairWithNext (b2 : bs)
        linearBlocksWithNext = pairWithNext linearBlocks
        expandedBlocks =
            map
                ( \(b, mNext) ->
                    let (term, body) = case reverse (bbInsts b) of
                            [] -> (Halt, [])
                            (t : br) -> (t, reverse br)
                     in b{bbInsts = body ++ expandTerm term mNext}
                )
                linearBlocksWithNext
        expandTerm (JumpIfBlock cond tId fId) mNext
            | mNext == Just tId = [JumpIfNotBlock cond fId]
            | mNext == Just fId = [JumpIfBlockOnly cond tId]
            | otherwise = [JumpIfBlockOnly cond tId, JumpBlock fId]
        expandTerm (JumpBlock tId) mNext
            | mNext == Just tId = []
            | otherwise = [JumpBlock tId]
        expandTerm term _ = [term]
        (flatInstsWithoutJumpsRev, _, blockStarts) =
            foldl'
                ( \(instsRev, currLen, bMap) b ->
                    let bInsts = bbInsts b
                     in ( reverse bInsts ++ instsRev
                        , currLen + length bInsts
                        , IM.insert (bbID b) currLen bMap
                        )
                )
                ([], 0, IM.empty)
                expandedBlocks
        mapJump idx inst = case inst of
            JumpBlock tId -> Jump (targetOffset tId)
            JumpIfBlockOnly cond tId -> JumpIf cond (targetOffset tId)
            JumpIfNotBlock cond fId -> JumpIfNot cond (targetOffset fId)
            JumpIfBlock{} -> error "JumpIfBlock not expanded during SSA destruction"
            _ -> inst
            where
                targetOffset tId = IM.findWithDefault 0 tId blockStarts - idx

-- | Resolve parallel copies using temporary registers when cycles are detected.
-- Uses a standard algorithm: find a move where dest is not a source (can execute safely),
-- or if all dests are sources (cycle), break the cycle by using a temp register.
resolveParallelCopies :: Int -> [(MemIndex, MemIndex)] -> (Int, [Instr])
resolveParallelCopies nextMem initCopies =
    go [] nextMem initActive initCounts initBySrc safeQueue
    where
        dedupCopies _ acc [] = reverse acc
        dedupCopies !seen acc ((s, d) : rest)
            | s == d || Set.member (s, d) seen = dedupCopies seen acc rest
            | otherwise = dedupCopies (Set.insert (s, d) seen) ((s, d) : acc) rest
        filtered = dedupCopies Set.empty [] initCopies
        indexed = zip [0 :: Int ..] filtered
        initActive = IM.fromDistinctAscList indexed
        initCounts = IM.fromListWith (+) [(s, 1 :: Int) | (_, (s, _)) <- indexed]
        initBySrc = IM.fromListWith (++) [(s, [pid]) | (pid, (s, _)) <- indexed]
        byDest = IM.fromListWith (++) [(d, [pid]) | (pid, (_, d)) <- indexed]
        safeQueue =
            [ pid
            | (pid, (_, d)) <- indexed
            , IM.findWithDefault 0 d initCounts == 0
            ]

        decrementSrc !s !counts !active' q =
            let !newCnt = IM.findWithDefault 0 s counts - 1
                !counts'
                    | newCnt <= 0 = IM.delete s counts
                    | otherwise = IM.insert s newCnt counts
                !q'
                    | newCnt == 0 =
                        foldl'
                            (\acc p -> if IM.member p active' then p : acc else acc)
                            q
                            (IM.findWithDefault [] s byDest)
                    | otherwise = q
             in (counts', q')

        go !m !mem !active !counts !bySrc (pid : qRest) =
            case IM.lookup pid active of
                Nothing -> go m mem active counts bySrc qRest
                Just (src, dest) ->
                    let !active' = IM.delete pid active
                        (!counts', !q') = decrementSrc src counts active' qRest
                     in go (Move src dest : m) mem active' counts' bySrc q'
        go !m !mem !active !counts !bySrc [] =
            case IM.minViewWithKey active of
                Nothing -> (mem, reverse m)
                Just ((_, (_, dest)), _) ->
                    let !temp = mem
                        !pidsForDest =
                            filter (`IM.member` active) (IM.findWithDefault [] dest bySrc)
                        !active' =
                            foldl'
                                ( \act p -> case IM.lookup p act of
                                    Just (_, d') -> IM.insert p (temp, d') act
                                    Nothing -> act
                                )
                                active
                                pidsForDest
                        !nMoved = length pidsForDest
                        !counts' =
                            let c1 = IM.delete dest counts
                             in if nMoved > 0 then IM.insert temp nMoved c1 else c1
                        !bySrc' =
                            let b1 = IM.delete dest bySrc
                             in if nMoved > 0 then IM.insert temp pidsForDest b1 else b1
                        !q' =
                            filter (`IM.member` active') (IM.findWithDefault [] dest byDest)
                     in go (Move dest temp : m) (mem + 1) active' counts' bySrc' q'

-- | Cached metadata for an available CSE expression entry.
data CSEEntry = CSEEntry
    { cseDest :: !MemIndex
    , cseUses :: ![MemIndex]
    , cseOrig :: !MemIndex
    , cseUsesFixed :: !Bool
    }

-- | Perform Common Subexpression Elimination on basic blocks.
commonSubexprElim
    :: Map.Map Text (SubprogramG step)
    -> Set.Set MemIndex
    -> Int
    -> Map.Map MemIndex MemIndex
    -> [BasicBlock]
    -> [BasicBlock]
commonSubexprElim subprogMap fixed ssaStart versionMap cfg
    | null cfg = []
    | [b] <- cfg =
        let (rMap', _, newInstsRev) =
                foldl'
                    (processInstrCSE subprogMap fixed ssaStart versionMap)
                    (Map.empty, Map.empty, [])
                    (bbInsts b)
            newInsts =
                if Map.null rMap'
                    then reverse newInstsRev
                    else map (`renameInstr` rMap') (reverse newInstsRev)
         in [b{bbInsts = newInsts}]
    | otherwise = mapMaybe (fmap applyGlobalRMap . (`Map.lookup` finalBlksMap) . bbID) cfg
    where
        preds = computePredecessors cfg
        idoms = computeDominatorsDJM cfg preds
        domTree = computeDominatorTree cfg idoms
        blockMap = Map.fromList [(bbID b, b) | b <- cfg]
        (globalRMap, finalBlksMap) =
            case cfg of
                (firstBlock : _) -> processBlock (bbID firstBlock) Map.empty Map.empty blockMap
                [] -> (Map.empty, Map.empty)
        applyGlobalRMap b
            | Map.null globalRMap = b
            | otherwise = b{bbInsts = map (`renameInstr` globalRMap) (bbInsts b)}
        processBlock bId rMap eMap blks
            | Just b <- Map.lookup bId blks =
                let (rMap', eMap', newInstsRev) =
                        foldl'
                            (processInstrCSE subprogMap fixed ssaStart versionMap)
                            (rMap, eMap, [])
                            (bbInsts b)
                    blks' = Map.insert bId (b{bbInsts = reverse newInstsRev}) blks
                    children = Map.findWithDefault [] bId domTree
                 in foldl'
                        ( \(currR, currBlks) childId ->
                            let childEMap
                                    | Map.findWithDefault [] childId preds == [bId] = eMap'
                                    | otherwise = Map.filter (not . cseUsesFixed) eMap'
                                (childR, childBlks) = processBlock childId rMap' childEMap currBlks
                             in (Map.union childR currR, childBlks)
                        )
                        (rMap', blks')
                        children
            | otherwise = (rMap, blks)

-- | Helper to process a single instruction during CSE.
processInstrCSE
    :: Map.Map Text (SubprogramG step)
    -> Set.Set MemIndex
    -> Int
    -> Map.Map MemIndex MemIndex
    -> (Map.Map MemIndex MemIndex, Map.Map Instr CSEEntry, [Instr])
    -> Instr
    -> (Map.Map MemIndex MemIndex, Map.Map Instr CSEEntry, [Instr])
processInstrCSE subprogMap fixed ssaStart versionMap (r, e, is) inst
    | Just _ <- getExprKey inst'
    , Just dest <- getDef inst'
    , Set.member dest fixed =
        (r, ePurged, inst' : is)
    | Just key <- getExprKey inst'
    , Just dest <- getDef inst'
    , Just existingEnt <- Map.lookup key ePurged =
        let !existingDest = cseDest existingEnt
            isUserVar reg = reg < ssaStart || Map.member reg versionMap
         in if not (isUserVar dest) && not (isUserVar existingDest)
                then
                    let r' = Map.insert dest existingDest r
                     in (r', ePurged, is)
                else (r, ePurged, Move existingDest dest : is)
    | Just key <- getExprKey inst'
    , Just dest <- getDef inst' =
        let !kUses = getUses key
            !kUsesFixed = any (`Set.member` fixed) kUses
            !dOrig = Map.findWithDefault dest dest versionMap
            !ent = CSEEntry dest kUses dOrig kUsesFixed
            e' = Map.insert key ent ePurged
         in (r, e', inst' : is)
    | otherwise =
        (r, ePurged, inst' : is)
    where
        !inst' = if Map.null r then inst else renameInstr inst r
        ePurged
            | Map.null e = e
            | isProcessSuspend inst || isEffectfulCall inst' =
                Map.filter (not . cseUsesFixed) e
            | otherwise = case getDefsAll subprogMap inst' of
                [] -> e
                [m] ->
                    let !mOrig = Map.findWithDefault m m versionMap
                     in Map.filter (\ent -> m `notElem` cseUses ent && cseOrig ent /= mOrig) e
                mutated ->
                    let mutatedOrig =
                            Set.fromList [Map.findWithDefault m m versionMap | m <- mutated]
                     in Map.filter
                            ( \ent ->
                                not (any (`elem` mutated) (cseUses ent))
                                    && Set.notMember (cseOrig ent) mutatedOrig
                            )
                            e

-- | Get the normalized key for subexpression elimination.
getExprKey :: Instr -> Maybe Instr
getExprKey inst = case inst of
    BinOp op s1 s2 _
        | isCommutativeBinOp op -> Just (BinOp op (min s1 s2) (max s1 s2) (-1))
        | otherwise -> Just (BinOp op s1 s2 (-1))
    UnOp op s1 _ -> Just (UnOp op s1 (-1))
    LoadConst v _ -> Just (LoadConst v (-1))
    EnumToInt s1 _ -> Just (EnumToInt s1 (-1))
    IntToEnum s1 _ -> Just (IntToEnum s1 (-1))
    Cast t s1 _ -> Just (Cast t s1 (-1))
    LoadRecordField r f _ -> Just (LoadRecordField r f (-1))
    _ -> Nothing

-- | Check if an instruction is a call that may read or mutate global/heap state.
isEffectfulCall :: Instr -> Bool
isEffectfulCall (Call (NativeIntrinsic (IntrinVectorPkg _)) _ _) = False
isEffectfulCall Call{} = True
isEffectfulCall _ = False

-- | Check if an instruction suspends the current process execution.
isProcessSuspend :: Instr -> Bool
isProcessSuspend Wait{} = True
isProcessSuspend Halt = True
isProcessSuspend _ = False

-- | Optimize all compiled subprogram bodies safely for negative frame slots
-- while preserving all writes to global registers (@>= 0@).
optimizeSubprograms :: Map.Map k (SubprogramG step) -> Map.Map k (SubprogramG step)
optimizeSubprograms = Map.map optSub
    where
        optSub sub
            | null optInsts = sub
            | otherwise = sub{subInsts = listArray (0, length optInsts - 1) optInsts}
            where
                insts = elems (subInsts sub)
                globalRegs =
                    foldl'
                        ( \acc inst ->
                            maybe acc (\d -> if d >= 0 then IS.insert d acc else acc) (getDef inst)
                        )
                        IS.empty
                        insts
                optInsts = compactFlatInstsWith globalRegs insts

-- | Run final post-combining cleanup over sequential processes cleanly inside Optimizer.
optimizePostCombine :: Set.Set MemIndex -> [ProcessG step frame] -> [ProcessG step frame]
optimizePostCombine rootSignals = map optProc
    where
        !rootIntSet = Set.foldl' (flip IS.insert) IS.empty rootSignals
        isSpecialProc p =
            procPath p == ["initialization"] || any isResolve (elems (procInsts p))
            where
                isResolve Resolve{} = True
                isResolve _ = False
        optProc p
            | isSpecialProc p = p
            | null insts' = p
            | otherwise = p{procInsts = listArray (0, length insts' - 1) insts'}
            where
                insts' = compactFlatInstsWith rootIntSet (elems (procInsts p))

-- | Per-basic-block dataflow state for late post-lowering cleanup.
data BlockEnv = BlockEnv
    { beConst :: !(IM.IntMap Value)
      -- ^ Known constant values in the block.
    , beCopy :: !(IM.IntMap MemIndex)
      -- ^ Copy aliases (dest -> root).
    , beBool :: !IS.IntSet
      -- ^ Registers guaranteed to hold @VBool@.
    }

-- | Empty intra-block cleanup state.
emptyBlockEnv :: BlockEnv
emptyBlockEnv = BlockEnv IM.empty IM.empty IS.empty

-- | Resolve a register through flattened copy aliases.
resolveBlockCopy :: IM.IntMap MemIndex -> MemIndex -> MemIndex
resolveBlockCopy copies !r = case IM.lookup r copies of
    Just root -> root
    Nothing -> r

-- | Invalidate cached facts mentioning mutated register @r@.
killBlockReg :: MemIndex -> BlockEnv -> BlockEnv
killBlockReg !r env =
    BlockEnv
        { beConst = IM.delete r (beConst env)
        , beCopy = IM.filter (/= r) (IM.delete r (beCopy env))
        , beBool = IS.delete r (beBool env)
        }

-- | Post-lowering cleanup on flattened instructions: propagates intra-block
-- @resolveParallelCopies@ \/ subprogram moves, folds residual constants and
-- boolean identities, eliminates dead pure temps, and threads\/elides jumps.
compactFlatInsts :: Set.Set MemIndex -> [Instr] -> [Instr]
compactFlatInsts fixedRegs =
    compactFlatInstsWith (Set.foldl' (flip IS.insert) IS.empty fixedRegs)

-- | Post-lowering cleanup with a prebuilt global 'IS.IntSet' of fixed registers.
compactFlatInstsWith :: IS.IntSet -> [Instr] -> [Instr]
compactFlatInstsWith _ [] = []
compactFlatInstsWith _ [x] = [x]
compactFlatInstsWith !baseFixed rawInsts =
    threadAndRemapInsts cleaned
    where
        !n = length rawInsts
        arr = listArray (0, n - 1) rawInsts
        blockStarts = collectBlockStarts n arr
        simplified = forwardSimplifyFlat n blockStarts arr
        !localProtected = collectLocalProtected simplified
        cleaned = deadElimFlat baseFixed localProtected 4 (zip [0 .. n - 1] simplified)

-- | Collect indices starting basic blocks (jump targets and post-branch PCs).
collectBlockStarts :: Int -> Array Int Instr -> IS.IntSet
collectBlockStarts !n insts = foldl' step (IS.singleton 0) [0 .. n - 1]
    where
        addIfValid !tgt !s
            | tgt >= 0 && tgt < n = IS.insert tgt s
            | otherwise = s
        step !s !idx = case insts ! idx of
            Jump off -> addIfValid (idx + off) (addIfValid (idx + 1) s)
            JumpIf _ off -> addIfValid (idx + off) (addIfValid (idx + 1) s)
            JumpIfNot _ off -> addIfValid (idx + off) (addIfValid (idx + 1) s)
            Wait{} -> addIfValid (idx + 1) s
            Break{} -> addIfValid (idx + 1) s
            Halt -> addIfValid (idx + 1) s
            Stop -> addIfValid (idx + 1) s
            Return -> addIfValid (idx + 1) s
            Assert{} -> addIfValid (idx + 1) s
            Call (NativeIntrinsic (IntrinVectorPkg _)) _ _ -> s
            Call{} -> addIfValid (idx + 1) s
            _ -> s

-- | Single-pass intra-block constant\/copy forwarding for flat IR streams.
forwardSimplifyFlat :: Int -> IS.IntSet -> Array Int Instr -> [Instr]
forwardSimplifyFlat !n blockStarts insts = go 0 emptyBlockEnv []
    where
        go !idx !env !acc
            | idx >= n = reverse acc
            | otherwise =
                let !envStart =
                        if IS.member idx blockStarts
                            then emptyBlockEnv
                            else env
                    (!inst', !envNext) = simplifyFlatStep envStart (insts ! idx)
                 in go (idx + 1) envNext (inst' : acc)

-- | Simplify one flat instruction against @env0@ and return updated state.
simplifyFlatStep :: BlockEnv -> Instr -> (Instr, BlockEnv)
simplifyFlatStep !env0 !inst = (finalInst, nextEnv)
    where
        !rewritten = rewriteFlatUses (resolveBlockCopy (beCopy env0)) inst
        !constMap = beConst env0
        !finalInst = case rewritten of
            InitArray d sizeReg defVal
                | Just (VInt sz) <- IM.lookup sizeReg constMap
                , sz >= 0 && sz <= 4096 ->
                    LoadConst (buildInitArrayVal sz defVal) d
            InitArrayDynamic d sizeReg valReg
                | Just (VInt sz) <- IM.lookup sizeReg constMap
                , Just elemVal <- IM.lookup valReg constMap
                , sz >= 0 && sz <= 4096 ->
                    LoadConst (buildInitArrayVal sz elemVal) d
            UnOp OpCondition s d
                | IS.member s (beBool env0) ->
                    case IM.lookup s constMap of
                        Just v -> LoadConst v d
                        Nothing -> Move s d
            BinOp op s1 s2 d ->
                case evalFlatBinConst op s1 s2 constMap of
                    Just v -> LoadConst v d
                    Nothing -> simplifyFlatAlg env0 op s1 s2 d
            Move{} -> rewritten
            _ ->
                case getDef rewritten of
                    Just d -> case evalFlatUnaryConst rewritten constMap of
                        Just v -> LoadConst v d
                        Nothing -> rewritten
                    Nothing -> rewritten
        !nextEnv
            | resetsFlatEnv finalInst = emptyBlockEnv
            | otherwise =
                let !mutated = flatMutatedRegs finalInst
                    !envKilled = foldl' (flip killBlockReg) env0 mutated
                 in recordFlatFacts env0 envKilled finalInst

-- | Evaluate binary instruction constants using intra-block @beConst@.
evalFlatBinConst
    :: BinOpKind
    -> MemIndex
    -> MemIndex
    -> IM.IntMap Value
    -> Maybe Value
evalFlatBinConst op !s1 !s2 constMap = do
    v1 <- IM.lookup s1 constMap
    v2 <- IM.lookup s2 constMap
    evaluateInstr (BinOp op s1 s2 0) (Map.fromList [(s1, v1), (s2, v2)])

-- | Evaluate unary\/conversion instruction constants using intra-block @beConst@.
evalFlatUnaryConst :: Instr -> IM.IntMap Value -> Maybe Value
evalFlatUnaryConst inst constMap = case inst of
    UnOp _ s _ -> lookupAndEval s
    EnumToInt s _ -> lookupAndEval s
    IntToEnum s _ -> lookupAndEval s
    Cast _ s _ -> lookupAndEval s
    _ -> Nothing
    where
        lookupAndEval !s = do
            v <- IM.lookup s constMap
            evaluateInstr inst (Map.singleton s v)

-- | Apply intra-block algebraic identities when SSA didn't run (e.g. subprograms).
simplifyFlatAlg :: BlockEnv -> BinOpKind -> MemIndex -> MemIndex -> MemIndex -> Instr
simplifyFlatAlg !env !op !s1 !s2 !d = case op of
    OpAnd
        | IS.member s1 (beBool env), Just (VBool True) <- c2 -> Move s1 d
        | IS.member s2 (beBool env), Just (VBool True) <- c1 -> Move s2 d
        | IS.member s1 (beBool env), Just (VBool False) <- c2 -> LoadConst (VBool False) d
        | IS.member s2 (beBool env), Just (VBool False) <- c1 -> LoadConst (VBool False) d
        | IS.member s1 (beBool env), s1 == s2 -> Move s1 d
    OpOr
        | IS.member s1 (beBool env), Just (VBool False) <- c2 -> Move s1 d
        | IS.member s2 (beBool env), Just (VBool False) <- c1 -> Move s2 d
        | IS.member s1 (beBool env), Just (VBool True) <- c2 -> LoadConst (VBool True) d
        | IS.member s2 (beBool env), Just (VBool True) <- c1 -> LoadConst (VBool True) d
        | IS.member s1 (beBool env), s1 == s2 -> Move s1 d
    opAdd
        | opAdd `elem` [OpAdd, OpAddInt], Just (VInt 0) <- c2 -> Move s1 d
        | opAdd `elem` [OpAdd, OpAddInt], Just (VInt 0) <- c1 -> Move s2 d
    opSub
        | opSub `elem` [OpSub, OpSubInt], Just (VInt 0) <- c2 -> Move s1 d
    _ -> BinOp op s1 s2 d
    where
        !c1 = IM.lookup s1 (beConst env)
        !c2 = IM.lookup s2 (beConst env)

-- | Return 'True' if executing @inst@ ends or invalidates intra-block facts.
resetsFlatEnv :: Instr -> Bool
resetsFlatEnv inst = case inst of
    Wait{} -> True
    Break{} -> True
    Jump{} -> True
    JumpIf{} -> True
    JumpIfNot{} -> True
    Halt -> True
    Stop -> True
    Return -> True
    Assert{} -> True
    Resolve{} -> True
    AllocGC{} -> True
    StoreGCElem{} -> True
    StoreGCField{} -> True
    CopyMem{} -> True
    Equ{} -> True
    Call (NativeIntrinsic (IntrinVectorPkg _)) _ _ -> False
    Call{} -> True
    _ -> False

-- | Return all registers overwritten or mutated in-place by @inst@.
flatMutatedRegs :: Instr -> [MemIndex]
flatMutatedRegs inst =
    maybe [] (: []) (getDef inst) ++ case inst of
        StoreArray a _ _ _ _ -> [a]
        StoreSlice a _ _ _ _ _ _ -> [a]
        InitArray a _ _ -> [a]
        InitArrayDynamic a _ _ -> [a]
        StoreRecordField r _ _ -> [r]
        StoreGCField h _ _ -> [h]
        FreeGC h -> [h]
        SetGCBounds h _ _ -> [h]
        Call (NativeIntrinsic (IntrinForeign fSpec)) actuals _ ->
            [act | (fa, act) <- zip (fcArgs fSpec) actuals, faMode fa /= ParamIn]
        _ -> []

-- | Record new intra-block constant, copy, and boolean facts for @inst@.
recordFlatFacts :: BlockEnv -> BlockEnv -> Instr -> BlockEnv
recordFlatFacts !envBefore !envKilled !inst = case inst of
    LoadConst v d ->
        let !consts' = IM.insert d v (beConst envKilled)
            !bools' = case v of
                VBool _ -> IS.insert d (beBool envKilled)
                _ -> beBool envKilled
         in envKilled{beConst = consts', beBool = bools'}
    Move s d
        | s == d -> envKilled
        | otherwise ->
            let !root = resolveBlockCopy (beCopy envBefore) s
                !copies' =
                    if root /= d
                        then IM.insert d root (beCopy envKilled)
                        else beCopy envKilled
                !consts' = case IM.lookup s (beConst envBefore) of
                    Just v -> IM.insert d v (beConst envKilled)
                    Nothing -> beConst envKilled
                !bools' =
                    if IS.member s (beBool envBefore)
                        then IS.insert d (beBool envKilled)
                        else beBool envKilled
             in BlockEnv consts' copies' bools'
    BinOp op s1 s2 d
        | isBoolProducingBinOp (`IS.member` beBool envBefore) op s1 s2 ->
            envKilled{beBool = IS.insert d (beBool envKilled)}
    UnOp uop s d
        | isBoolProducingUnOp (`IS.member` beBool envBefore) uop s ->
            envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadEvent _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadActive _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadTransaction _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadQuiet _ _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadStable _ _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    LoadDriving _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    Above _ _ d -> envKilled{beBool = IS.insert d (beBool envKilled)}
    _ -> envKilled

-- | Replace pure read operands with copy roots, leaving targets\/actuals intact.
rewriteFlatUses :: (MemIndex -> MemIndex) -> Instr -> Instr
rewriteFlatUses rep inst = case inst of
    BinOp op s1 s2 d -> BinOp op (rep s1) (rep s2) d
    UnOp op s d -> UnOp op (rep s) d
    Move s d -> Move (rep s) d
    EnumToInt s d -> EnumToInt (rep s) d
    IntToEnum s d -> IntToEnum (rep s) d
    Cast t s d -> Cast t (rep s) d
    JumpIf c o -> JumpIf (rep c) o
    JumpIfNot c o -> JumpIfNot (rep c) o
    ScheduleAssign s t d -> ScheduleAssign (rep s) t d
    ScheduleArrayAssign s idx t d -> ScheduleArrayAssign (rep s) (rep idx) t d
    ScheduleSliceAssign s l r b dr drS t d ->
        ScheduleSliceAssign (rep s) (rep l) (rep r) (rep b) dr drS t d
    ScheduleArraySliceAssign s idx l r b dr drS t d ->
        ScheduleArraySliceAssign (rep s) (rep idx) (rep l) (rep r) (rep b) dr drS t d
    LoadArray a i b dr d -> LoadArray (rep a) (rep i) (rep b) dr d
    StoreArray a i b dr s -> StoreArray a (rep i) (rep b) dr (rep s)
    LoadSlice a l r b dr drS d -> LoadSlice (rep a) (rep l) (rep r) (rep b) dr drS d
    StoreSlice a l r b dr drS s -> StoreSlice a (rep l) (rep r) (rep b) dr drS (rep s)
    ConstructArray srcs d -> ConstructArray (map rep srcs) d
    InitArray a s v -> InitArray a (rep s) v
    InitArrayDynamic a s v -> InitArrayDynamic a (rep s) (rep v)
    LoadRecordField r f d -> LoadRecordField (rep r) f d
    LoadArrayAttr r attr dr d -> LoadArrayAttr (rep r) attr dr d
    StoreRecordField r f s -> StoreRecordField r f (rep s)
    StoreGCField h off s -> StoreGCField h off (rep s)
    StoreGCElem h off s -> StoreGCElem h off (rep s)
    Image t s d -> Image t (rep s) d
    Value t s d -> Value t (rep s) d
    Assert c m s -> Assert (rep c) (fmap rep m) s
    Report m s -> Report (fmap rep m) s
    Call tgt@(NativeIntrinsic (IntrinVectorPkg _)) actuals d ->
        Call tgt (map rep actuals) d
    Call tgt@(NativeIntrinsic (IntrinForeign fSpec)) actuals d ->
        let rw (fa, act) = if faMode fa == ParamIn then rep act else act
         in Call tgt (map rw (zip (fcArgs fSpec) actuals)) d
    _ -> inst

-- | Collect process-local registers whose writes must not be dropped during dead-temp cleanup.
collectLocalProtected :: [Instr] -> IS.IntSet
collectLocalProtected = foldl' step IS.empty
    where
        addRange !lo !hi !s = go lo s
            where
                go !i !acc
                    | i > hi = acc
                    | otherwise = go (i + 1) (IS.insert i acc)
        step !s inst = case inst of
            CopyMem src dst cnt ->
                let !hi = max 0 (cnt - 1)
                 in addRange src (src + hi) (addRange dst (dst + hi) s)
            AllocGC src cnt dst ->
                let !hi = max 0 (cnt - 1)
                 in IS.insert dst (addRange src (src + hi) s)
            LoadGCElem h _ d -> IS.insert h (IS.insert d s)
            StoreGCElem h _ v -> IS.insert h (IS.insert v s)
            FreeGC h -> IS.insert h s
            SetGCBounds h l _ -> IS.insert h (IS.insert l s)
            LoadGCField h _ d -> IS.insert h (IS.insert d s)
            StoreGCField h _ v -> IS.insert h (IS.insert v s)
            Equ r1 r2 d -> IS.insert r1 (IS.insert r2 (IS.insert d s))
            Resolve _ drivers d -> foldl' (flip IS.insert) (IS.insert d s) drivers
            Call (NativeIntrinsic (IntrinVectorPkg _)) _ _ -> s
            Call _ actuals d ->
                addRange d (d + 15) (foldl' (flip IS.insert) s actuals)
            _ -> s

-- | Return 'True' if @inst@ is pure and safe to delete when its def is unused.
isPureDroppableFlat :: Instr -> Bool
isPureDroppableFlat inst = case inst of
    LoadConst{} -> True
    Move{} -> True
    UnOp{} -> True
    EnumToInt{} -> True
    IntToEnum{} -> True
    Cast{} -> True
    LoadArrayAttr{} -> True
    BinOp op _ _ _ -> case op of
        OpDiv -> False
        OpDivInt -> False
        OpDivReal -> False
        OpDivTime -> False
        OpDivTimeInt -> False
        OpDivTimeReal -> False
        OpMod -> False
        OpModInt -> False
        OpModReal -> False
        OpRem -> False
        OpRemInt -> False
        _ -> True
    _ -> False

-- | Bounded fixpoint pass removing dead pure registers and @Move x x@ no-ops.
deadElimFlat :: IS.IntSet -> IS.IntSet -> Int -> [(Int, Instr)] -> [(Int, Instr)]
deadElimFlat !baseFixed !localProtected !iters !pairs
    | iters <= 0 = pairs
    | length pairs' == length pairs = pairs'
    | otherwise = deadElimFlat baseFixed localProtected (iters - 1) pairs'
    where
        !used =
            foldl'
                (\acc (_, inst) -> foldl' (flip IS.insert) acc (getUses inst))
                localProtected
                pairs
        keepPair (_, Move s d) | s == d = False
        keepPair (_, inst)
            | isPureDroppableFlat inst
            , Just d <- getDef inst
            , d >= 0
            , IS.notMember d baseFixed
            , IS.notMember d used =
                False
        keepPair _ = True
        pairs' = filter keepPair pairs

-- | Thread jump-to-jump chains, remove fallthrough @Jump 1@, and remap offsets.
threadAndRemapInsts :: [(Int, Instr)] -> [Instr]
threadAndRemapInsts [] = []
threadAndRemapInsts pairs = finalInsts
    where
        maxOrig = fst (foldl1Fst pairs)
            where
                foldl1Fst (x : xs) = foldl' (\a b -> if fst a >= fst b then a else b) x xs
                foldl1Fst [] = (0, Halt)
        !nOrig = maxOrig + 1
        populated =
            foldl' (\acc (idx, inst) -> IM.insert idx inst acc) IM.empty pairs

        threadTarget :: Int -> Int -> Int
        threadTarget !fuel !idx
            | fuel <= 0 = idx
            | Just (Jump off) <- IM.lookup idx populated =
                let !nxt = idx + off
                 in if nxt == idx then idx else threadTarget (fuel - 1) nxt
            | otherwise = idx

        isFallthroughJump (idx, Jump off) nextSurviving =
            threadTarget 16 (idx + off) == nextSurviving
        isFallthroughJump _ _ = False

        dropFallthrough [] = []
        dropFallthrough [(idx, inst)] =
            [(idx, inst) | not (isFallthroughJump (idx, inst) nOrig)]
        dropFallthrough (p@(idx, inst) : rest@((nxtIdx, _) : _))
            | isFallthroughJump (idx, inst) nxtIdx = dropFallthrough rest
            | otherwise = p : dropFallthrough rest

        surviving = dropFallthrough pairs
        !nSurv = length surviving
        remappedPairs = zip [0 ..] surviving

        idxMap :: Array Int Int
        idxMap = listArray (0, nOrig) (scanFill 0 remappedPairs)
            where
                scanFill !orig []
                    | orig > nOrig = []
                    | otherwise = replicate (nOrig - orig + 1) nSurv
                scanFill !orig xs@((newIdx, (sIdx, _)) : rest)
                    | orig > nOrig = []
                    | orig > sIdx = scanFill orig rest
                    | orig < sIdx = newIdx : scanFill (orig + 1) xs
                    | otherwise = newIdx : scanFill (orig + 1) rest

        remapPC :: Int -> Int
        remapPC !origTgt
            | origTgt >= nOrig = nSurv
            | origTgt < 0 = 0
            | otherwise = idxMap ! origTgt

        remapInst !newIdx !origIdx inst = case inst of
            Jump off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in Jump (tgt - newIdx)
            JumpIf c off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in JumpIf c (tgt - newIdx)
            JumpIfNot c off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in JumpIfNot c (tgt - newIdx)
            other -> other

        finalInsts = [remapInst newIdx origIdx inst | (newIdx, (origIdx, inst)) <- remappedPairs]

-- | Run the full IR optimization pipeline (Wait inlining, SSA passes,
-- dead-process\/signal elimination, process combining, and post-combine folding)
-- over elaborated processes and subprograms.
optimizeElaboratedProcesses
    :: Bool
    -> Bool
    -> Int
    -> Map.Map Text (SubprogramG step)
    -> Set.Set MemIndex
    -> Set.Set MemIndex
    -> TraceMap
    -> [ProcessG step frame]
    -> (Int, [ProcessG step frame])
optimizeElaboratedProcesses
    optimize
    preserveExplicitProcs
    initNextMem
    subprogMap
    fixedIndices
    observableRoots
    traceMap
    procs =
        (nextMem, combinedProcessList)
        where
            isSpecialProc p =
                procPath p == ["initialization"] || any isResolve (elems (procInsts p))
                where
                    isResolve Resolve{} = True
                    isResolve _ = False
            (specialProcs, normalProcs) = partition isSpecialProc procs
            rawProcs = [(elems (procInsts p), procID p) | p <- normalProcs]
            (nextMemAfterWait, inlinedNormalProcs) =
                inlineWaitProceduresAll initNextMem subprogMap rawProcs
            subprogGlobalReads =
                Set.fromList
                    [ r
                    | sub <- Map.elems subprogMap
                    , inst <- elems (subInsts sub)
                    , r <- getUses inst
                    , r >= 0
                    ]
            effectiveFixedIndices = Set.union fixedIndices subprogGlobalReads
            (nextMem, optimizedNormalProcs)
                | optimize =
                    optimizeProcessesFull
                        nextMemAfterWait
                        subprogMap
                        effectiveFixedIndices
                        traceMap
                        inlinedNormalProcs
                | otherwise = (nextMemAfterWait, inlinedNormalProcs)
            specialRawProcs = [(elems (procInsts p), procID p) | p <- specialProcs]
            optimizedProcs = specialRawProcs ++ optimizedNormalProcs
            procMap = IM.fromList [(procID p, p) | p <- procs]
            optProcessList =
                [ p{procInsts = listArray (0, length insts - 1) insts}
                | (insts, pid) <- optimizedProcs
                , Just p <- [IM.lookup pid procMap]
                ]
            dseRootSignals =
                Set.unions [observableRoots, subprogGlobalReads, Set.fromList (map tsIndex traceMap)]
            postCombineFixed =
                Set.unions [effectiveFixedIndices, Set.fromList (map tsIndex traceMap)]
            prunedProcessList
                | optimize =
                    eliminateDeadProcessesAndSignalsWithOpts
                        preserveExplicitProcs
                        dseRootSignals
                        optProcessList
                | otherwise = optProcessList
            combinedProcessList
                | optimize =
                    optimizePostCombine postCombineFixed (combineProcesses prunedProcessList)
                | otherwise = prunedProcessList

-- | Apply post-elaboration IR optimization to an 'ElaboratedDesign'.
optimizeElaboratedDesign :: Bool -> Set.Set MemIndex -> ElaboratedDesign -> ElaboratedDesign
optimizeElaboratedDesign optimize fixedIndices ed =
    let (nextMem, optProcs) =
            optimizeElaboratedProcesses
                optimize
                True
                (edMemSize ed)
                (edSubprograms ed)
                fixedIndices
                fixedIndices
                (edTraceMap ed)
                (edProcesses ed)
     in ed{edMemSize = nextMem, edProcesses = optProcs}
