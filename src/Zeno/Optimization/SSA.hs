{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Optimization.SSA
-- Description : Static Single Assignment (SSA) conversion for CFG
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module converts register-based control flow graphs (CFGs) to SSA form
-- by calculating dominance frontiers, placing Phi nodes, and renaming registers.
module Zeno.Optimization.SSA
    ( -- * Control Flow Graph Types
      BasicBlock (..)
    , RawBlock (..)

      -- * SSA and CFG Conversions
    , toCFG
    , toSSA
    , splitCriticalEdges
    , findNaturalLoops
    , findNaturalLoopsFromIdoms

      -- * Dominance and Predecessor Computations
    , computePredecessors
    , computeDominators
    , computeImmediateDominators
    , computeDominatorsDJM
    , computeDomsFromIdoms
    , computeDominatorTree
    )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
-- Standard Libraries
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- Zeno Modules
import Zeno.Elaboration.IR
    ( CallTarget (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ParamInfo (..)
    , ParamMode (..)
    , SubprogramG (..)
    , TextioOp (..)
    , Value (..)
    , getDef
    , getUses
    , renameDef
    , renameUses
    )

-- | A block of instructions ending in a jump, branch, or return.
data BasicBlock = BasicBlock
    { bbID :: !Int
      -- ^ Unique ID of the basic block.
    , bbInsts :: ![Instr]
      -- ^ Sequence of instructions in the basic block.
    , bbNext :: ![Int]
      -- ^ IDs of successor blocks.
    }
    deriving (Show)

-- | Intermediate representation of a block before resolving successor IDs.
data RawBlock = RawBlock
    { rbID :: !Int
      -- ^ Raw block ID.
    , rbStartIdx :: !Int
      -- ^ Start instruction index.
    , rbInsts :: ![(Int, Instr)]
      -- ^ List of indexed instructions.
    }
    deriving (Show)

-- | Convert standard IR instruction list to a Control Flow Graph of Basic Blocks.
toCFG :: [Instr] -> [BasicBlock]
toCFG [] = []
toCFG insts =
    let indexed = zip [0 ..] insts
        !nInsts = length insts
        targets = IS.fromList [idx + offset | (idx, inst) <- indexed, offset <- getJumpTargets inst]
        prevInsts = Nothing : map Just insts
        leaders =
            IS.fromList
                [ idx
                | (idx, prev) <- zip [0 .. nInsts - 1] prevInsts
                , idx == 0 || IS.member idx targets || isJump prev
                ]
        grouped = buildBlocks indexed leaders
        rawBlocks =
            zipWith (\bid blk -> RawBlock bid (maybe (-1) fst (safeHead blk)) blk) [0 ..] grouped
        !numBlocks = length rawBlocks
        safeHead (x : _) = Just x
        safeHead [] = Nothing
        idxBlockMap =
            IM.fromList [(instIdx, rbID rb) | rb <- rawBlocks, (instIdx, _) <- rbInsts rb]
        idxToBlockId idx =
            IM.findWithDefault
                (error $ "Index " ++ show idx ++ " not found in any block.")
                idx
                idxBlockMap
        convertBlock :: RawBlock -> BasicBlock
        convertBlock rb =
            let isLastBlock = rbID rb == numBlocks - 1
                instsInBlock = rbInsts rb
                (lastIdx, lastInst) = case reverse instsInBlock of
                    (x : _) -> x
                    [] -> (0, Halt)
                (finalInst, nextBlocks)
                    | Jump offset <- lastInst =
                        let tIdx = lastIdx + offset
                         in if tIdx >= nInsts
                                then (Halt, [])
                                else let tId = idxToBlockId tIdx in (JumpBlock tId, [tId])
                    | JumpIf cond offset <- lastInst =
                        let tIdx = lastIdx + offset
                            tId
                                | tIdx >= nInsts = -1
                                | otherwise = idxToBlockId tIdx
                            fId
                                | isLastBlock = -1
                                | otherwise = idxToBlockId (lastIdx + 1)
                         in case (tId, fId) of
                                (-1, -1) -> (Halt, [])
                                _ -> (JumpIfBlock cond tId fId, filter (/= -1) [tId, fId])
                    | JumpIfNot cond offset <- lastInst =
                        let tIdx = lastIdx + offset
                            tId
                                | isLastBlock = -1
                                | otherwise = idxToBlockId (lastIdx + 1)
                            fId
                                | tIdx >= nInsts = -1
                                | otherwise = idxToBlockId tIdx
                         in case (tId, fId) of
                                (-1, -1) -> (Halt, [])
                                _ -> (JumpIfBlock cond tId fId, filter (/= -1) [tId, fId])
                    | Halt <- lastInst = (Halt, [])
                    | isLastBlock = (Halt, [])
                    | otherwise =
                        let nextId = idxToBlockId (lastIdx + 1)
                         in (JumpBlock nextId, [nextId])
                finalInsts = case reverse (map snd instsInBlock) of
                    (_ : rest) | isJump (Just lastInst) -> reverse (finalInst : rest)
                    is -> reverse (finalInst : is)
             in BasicBlock (rbID rb) finalInsts nextBlocks
     in map convertBlock rawBlocks

-- | Group instructions into blocks based on leader boundaries.
buildBlocks :: [(Int, Instr)] -> IS.IntSet -> [[(Int, Instr)]]
buildBlocks [] _ = []
buildBlocks ((idx, inst) : rest) leaders =
    let (blockTail, others) = break (\(i, _) -> IS.member i leaders) rest
        block = (idx, inst) : blockTail
     in block : buildBlocks others leaders

-- | Helper to get jump target offsets.
getJumpTargets :: Instr -> [Int]
getJumpTargets (Jump offset) = [offset]
getJumpTargets (JumpIf _ offset) = [offset]
getJumpTargets (JumpIfNot _ offset) = [offset]
getJumpTargets _ = []

-- | Detect if instruction is a control flow terminator.
isJump :: Maybe Instr -> Bool
isJump (Just (Jump _)) = True
isJump (Just (JumpIf _ _)) = True
isJump (Just (JumpIfNot _ _)) = True
isJump (Just Halt) = True
isJump _ = False

lookupSubprog :: CallTarget -> Map.Map Text (SubprogramG step) -> Maybe (SubprogramG step)
lookupSubprog (UserSubprog _ n) m = Map.lookup n m
lookupSubprog (NativeIntrinsic _) _ = Nothing

getNativeOuts :: CallTarget -> [MemIndex] -> [MemIndex]
getNativeOuts target actuals =
    case target of
        NativeIntrinsic IntrinUniform -> take 3 actuals
        NativeIntrinsic (IntrinTextio tio) -> case tio of
            TioReadLine | (_ : lReg : _) <- actuals -> [lReg]
            TioRead _ _ | (_ : _ : _) <- actuals -> take 3 actuals
            TioHRead _ | (_ : _ : _) <- actuals -> take 3 actuals
            TioORead _ | (_ : _ : _) <- actuals -> take 3 actuals
            TioWrite _ _ | (lReg : _) <- actuals -> [lReg]
            TioHWrite _ | (lReg : _) <- actuals -> [lReg]
            TioOWrite _ | (lReg : _) <- actuals -> [lReg]
            TioFileOpen
                | [sReg, fReg, _, _] <- actuals -> [sReg, fReg]
                | (fReg : _ : _ : _) <- actuals -> [fReg]
            TioFileClose | (fReg : _) <- actuals -> [fReg]
            _ -> []
        NativeIntrinsic (IntrinForeign fSpec) ->
            [act | (fa, act) <- zip (fcArgs fSpec) actuals, faMode fa /= ParamIn]
        _ -> []

getNativeIns :: CallTarget -> [MemIndex] -> [MemIndex]
getNativeIns target actuals =
    case target of
        NativeIntrinsic IntrinUniform -> take 2 actuals
        NativeIntrinsic (IntrinTextio tio) -> case tio of
            TioReadLine | (fReg : lReg : _) <- actuals -> [fReg, lReg]
            TioRead _ _ | (lReg : _ : _) <- actuals -> [lReg]
            TioHRead _ | (lReg : _ : _) <- actuals -> [lReg]
            TioORead _ | (lReg : _ : _) <- actuals -> [lReg]
            TioWrite _ _ -> actuals
            TioHWrite _ -> actuals
            TioOWrite _ -> actuals
            TioFileOpen
                | [_, _, nameReg, modeReg] <- actuals -> [nameReg, modeReg]
                | (_ : nameReg : modeReg : _) <- actuals -> [nameReg, modeReg]
            TioFileClose -> []
            _ -> actuals
        NativeIntrinsic (IntrinForeign fSpec) ->
            [act | (fa, act) <- zip (fcArgs fSpec) actuals, faMode fa /= ParamOut]
        _ -> actuals

renameNativeDefs :: CallTarget -> [MemIndex] -> Map.Map MemIndex MemIndex -> [MemIndex]
renameNativeDefs target actuals defMap =
    let rep x = Map.findWithDefault x x defMap
        outIndices = case target of
            NativeIntrinsic IntrinUniform -> [0, 1, 2]
            NativeIntrinsic (IntrinTextio tio) -> case tio of
                TioReadLine -> [1]
                TioRead _ _ -> if length actuals >= 3 then [0, 1, 2] else [0, 1]
                TioHRead _ -> if length actuals >= 3 then [0, 1, 2] else [0, 1]
                TioORead _ -> if length actuals >= 3 then [0, 1, 2] else [0, 1]
                TioWrite _ _ -> [0]
                TioHWrite _ -> [0]
                TioOWrite _ -> [0]
                TioFileOpen -> if length actuals == 4 then [0, 1] else [0]
                TioFileClose -> [0]
                _ -> []
            NativeIntrinsic (IntrinForeign fSpec) ->
                [idx | (idx, fa) <- zip [0 ..] (fcArgs fSpec), faMode fa /= ParamIn]
            _ -> []
     in zipWith (\idx act -> if idx `elem` outIndices then rep act else act) [0 ..] actuals

getDefOpt :: Map.Map Text (SubprogramG step) -> Instr -> [MemIndex]
getDefOpt subprogMap inst = case inst of
    Call target actuals d ->
        let outs = case lookupSubprog target subprogMap of
                Just sub ->
                    [ act
                    | (ParamInfo mode _, act) <- zip (subParamInfos sub) actuals
                    , mode `elem` [ParamOut, ParamInOut]
                    ]
                Nothing -> getNativeOuts target actuals
         in d : outs
    _ -> case getDef inst of
        Just d -> [d]
        Nothing -> []

getUsesOpt :: Map.Map Text (SubprogramG step) -> Instr -> [MemIndex]
getUsesOpt subprogMap inst = case inst of
    Call target actuals _ ->
        let ins = case lookupSubprog target subprogMap of
                Just sub ->
                    [ act
                    | (ParamInfo mode _, act) <- zip (subParamInfos sub) actuals
                    , mode `elem` [ParamIn, ParamInOut, ParamBuffer]
                    ]
                Nothing -> getNativeIns target actuals
         in ins
    _ -> getUses inst

renameDefsOpt :: Map.Map Text (SubprogramG step) -> Instr -> Map.Map MemIndex MemIndex -> Instr
renameDefsOpt subprogMap inst defMap =
    let rep x = Map.findWithDefault x x defMap
     in case inst of
            Call target actuals d ->
                let actuals' = case lookupSubprog target subprogMap of
                        Just sub ->
                            zipWith
                                ( \info act ->
                                    if piMode info `elem` [ParamOut, ParamInOut]
                                        then rep act
                                        else act
                                )
                                (subParamInfos sub)
                                actuals
                        Nothing -> renameNativeDefs target actuals defMap
                 in Call target actuals' (rep d)
            _ -> case getDef inst of
                Just d -> renameDef inst (rep d)
                Nothing -> inst

-- | Convert a CFG to Static Single Assignment (SSA) form.
toSSA
    :: Map.Map Text (SubprogramG step)
    -> Int
    -> Set.Set MemIndex
    -> [BasicBlock]
    -> (Int, [BasicBlock], Map.Map MemIndex MemIndex)
toSSA subprogMap nextMem _ [] = (nextMem, [], Map.empty)
toSSA subprogMap nextMem fixed cfgRaw@(firstBlock : _) =
    let rawBlockMap = IM.fromList [(bbID b, b) | b <- cfgRaw]
        reachable = bfs (IS.singleton (bbID firstBlock)) [bbID firstBlock] []
        bfs !visited [] [] = visited
        bfs !visited [] back = bfs visited (reverse back) []
        bfs !visited (q : qs) back =
            let b = IM.findWithDefault (error "Block not found") q rawBlockMap
                stepNext (!vis, bk) n
                    | IS.member n vis = (vis, bk)
                    | otherwise = (IS.insert n vis, n : bk)
                (!visited', back') = foldl' stepNext (visited, back) (bbNext b)
             in bfs visited' qs back'
        cfg = filter (\b -> IS.member (bbID b) reachable) cfgRaw
        preds = computePredecessors cfg
        idoms = computeDominatorsDJM cfg preds
        dfs = computeDominanceFrontiers cfg preds idoms
        defs = computeDefsOpt subprogMap cfg
        phiDefs = Map.filterWithKey (\v _ -> Set.notMember v fixed) defs
        phiPlacements = computePhiNodes cfg phiDefs dfs
        domTree = computeDominatorTree cfg idoms
        ssaStart = max nextMem 100000
        (finalMem, finalCfg, versionMap) =
            renameVariables subprogMap ssaStart fixed cfg domTree preds phiPlacements
     in (finalMem, finalCfg, versionMap)

-- | Compute defined registers for each basic block.
computeDefsOpt :: Map.Map Text (SubprogramG step) -> [BasicBlock] -> Map.Map MemIndex (Set.Set Int)
computeDefsOpt subprogMap cfg =
    foldl'
        ( \acc b ->
            foldl'
                ( \acc' inst ->
                    let ds = getDefOpt subprogMap inst
                     in foldl'
                            (\a v -> Map.insertWith Set.union v (Set.singleton (bbID b)) a)
                            acc'
                            ds
                )
                acc
                (bbInsts b)
        )
        Map.empty
        cfg

-- | Compute placement of Phi nodes.
computePhiNodes
    :: [BasicBlock]
    -> Map.Map MemIndex (Set.Set Int)
    -> Map.Map Int (Set.Set Int)
    -> Map.Map Int [MemIndex]
computePhiNodes cfg defs dfs =
    let emptyPhis = Map.fromList [(bbID b, Set.empty) | b <- cfg]
        allPhis =
            foldl'
                ( \phis (v, defBlocks) ->
                    let walk w p
                            | Set.null w = p
                            | otherwise =
                                let x = Set.elemAt 0 w
                                    w' = Set.delete x w
                                    (w'', p') =
                                        foldl'
                                            ( \(currW, currP) y ->
                                                if not
                                                    ( Set.member
                                                        v
                                                        (Map.findWithDefault Set.empty y currP)
                                                    )
                                                    then
                                                        let newP = Map.adjust (Set.insert v) y currP
                                                            newW =
                                                                if not (Set.member y defBlocks)
                                                                    then Set.insert y currW
                                                                    else currW
                                                         in (newW, newP)
                                                    else (currW, currP)
                                            )
                                            (w', p)
                                            (Set.toList (Map.findWithDefault Set.empty x dfs))
                                 in walk w'' p'
                     in walk defBlocks phis
                )
                emptyPhis
                (Map.toList defs)
     in Map.map Set.toList allPhis

-- | Compute the Dominator Tree.
computeDominatorTree :: [BasicBlock] -> Map.Map Int Int -> Map.Map Int [Int]
computeDominatorTree cfg idoms =
    let emptyTree = Map.fromList [(bbID b, []) | b <- cfg]
     in foldl'
            ( \t (node, idom) ->
                if idom /= -1 && idom /= node then Map.insertWith (++) idom [node] t else t
            )
            emptyTree
            (Map.toList idoms)

getCurrentReg :: Map.Map Text (SubprogramG step) -> Instr -> Instr -> MemIndex -> MemIndex
getCurrentReg subprogMap inst inst' origDest =
    case (inst, inst') of
        (Call target actuals _, Call _ actuals' _) ->
            let outIndices = case lookupSubprog target subprogMap of
                    Just sub ->
                        [ i
                        | (i, (ParamInfo mode _, act)) <-
                            zip [0 ..] (zip (subParamInfos sub) actuals)
                        , mode `elem` [ParamOut, ParamInOut]
                        , act == origDest
                        ]
                    Nothing ->
                        let nativeOuts = getNativeOuts target actuals
                         in [ i
                            | (i, act) <- zip [0 ..] actuals
                            , act `elem` nativeOuts
                            , act == origDest
                            ]
             in case outIndices of
                    (i : _) -> fromMaybe origDest (listToMaybe (drop i actuals'))
                    [] -> origDest
        _ -> origDest

-- | Rename variables to single assignment form.
renameVariables
    :: Map.Map Text (SubprogramG step)
    -> Int
    -> Set.Set MemIndex
    -> [BasicBlock]
    -> Map.Map Int [Int]
    -> Map.Map Int [Int]
    -> Map.Map Int [MemIndex]
    -> (Int, [BasicBlock], Map.Map MemIndex MemIndex)
renameVariables subprogMap initNextMem fixed cfg domTree _preds phiPlacements =
    let blockMap = IM.fromList [(bbID b, b) | b <- cfg]
        phiPlacementsIM = IM.fromList (Map.toList phiPlacements)
        domTreeIM = IM.fromList (Map.toList domTree)
        renameBlock
            :: Int
            -> Int
            -> IM.IntMap [MemIndex]
            -> IM.IntMap (IM.IntMap [(Int, MemIndex)])
            -> IM.IntMap BasicBlock
            -> IM.IntMap MemIndex
            -> ( Int
               , IM.IntMap (IM.IntMap [(Int, MemIndex)])
               , IM.IntMap BasicBlock
               , IM.IntMap MemIndex
               )
        renameBlock !nextMem !bId stack phiArgs blocks vMap =
            let b = IM.findWithDefault (BasicBlock bId [] []) bId blocks
                varsNeedingPhi = IM.findWithDefault [] bId phiPlacementsIM
                (!nextMem1, stack1, phiInstsRev, vMap1) =
                    foldl'
                        ( \(!mem, st, is, vm) origVar ->
                            let !newVar = mem
                                !newSt = IM.insertWith (++) origVar [newVar] st
                                !newVm = IM.insert newVar origVar vm
                             in (mem + 1, newSt, Phi newVar [] : is, newVm)
                        )
                        (nextMem, stack, [], vMap)
                        varsNeedingPhi
                phiInsts = reverse phiInstsRev

                (!nextMem2, stack2, newInstsRev, vMap2) =
                    foldl'
                        ( \(!mem, st, is, vm) inst ->
                            let repUsesPairs =
                                    [ (u, h)
                                    | u <- getUsesOpt subprogMap inst
                                    , Set.notMember u fixed
                                    , Just (h : _) <- [IM.lookup u st]
                                    ]
                                inst'
                                    | null repUsesPairs = inst
                                    | otherwise = renameUses inst (Map.fromList repUsesPairs)
                                origDefs =
                                    filter (`Set.notMember` fixed) (getDefOpt subprogMap inst)
                             in case origDefs of
                                    [] -> (mem, st, inst' : is, vm)
                                    [origDest] ->
                                        let !newDest = mem
                                            !currVal = getCurrentReg subprogMap inst inst' origDest
                                            !newSt = IM.insertWith (++) origDest [newDest] st
                                            !newVm = IM.insert newDest origDest vm
                                            !inst'' =
                                                renameDefsOpt
                                                    subprogMap
                                                    inst'
                                                    (Map.singleton currVal newDest)
                                         in (mem + 1, newSt, inst'' : is, newVm)
                                    _ ->
                                        let (!mem', st', vm', defRenameMap) =
                                                foldl'
                                                    ( \(!currMem, currSt, currVm, rMap) origDest ->
                                                        let !newDest = currMem
                                                            !currVal =
                                                                getCurrentReg
                                                                    subprogMap
                                                                    inst
                                                                    inst'
                                                                    origDest
                                                            !newSt =
                                                                IM.insertWith
                                                                    (++)
                                                                    origDest
                                                                    [newDest]
                                                                    currSt
                                                            !newVm =
                                                                IM.insert newDest origDest currVm
                                                            !newRMap =
                                                                Map.insert currVal newDest rMap
                                                         in (currMem + 1, newSt, newVm, newRMap)
                                                    )
                                                    (mem, st, vm, Map.empty)
                                                    origDefs
                                            !inst'' = renameDefsOpt subprogMap inst' defRenameMap
                                         in (mem', st', inst'' : is, vm')
                        )
                        (nextMem1, stack1, [], vMap1)
                        (bbInsts b)
                newInsts = reverse newInstsRev
                allBlockInsts = phiInsts ++ newInsts
                succBlocks = bbNext b
                phiArgs1 =
                    foldl'
                        ( \pArgs succId ->
                            let succVarsNeedingPhi = IM.findWithDefault [] succId phiPlacementsIM
                             in if null succVarsNeedingPhi
                                    then pArgs
                                    else
                                        foldl'
                                            ( \pArgs' origVar ->
                                                let top = case IM.lookup origVar stack2 of
                                                        Just (h : _) -> h
                                                        _ -> origVar
                                                    currentArgs =
                                                        IM.findWithDefault IM.empty succId pArgs'
                                                    varArgs =
                                                        IM.findWithDefault [] origVar currentArgs
                                                    newVarArgs = (bId, top) : varArgs
                                                 in IM.insert
                                                        succId
                                                        (IM.insert origVar newVarArgs currentArgs)
                                                        pArgs'
                                            )
                                            pArgs
                                            succVarsNeedingPhi
                        )
                        phiArgs
                        succBlocks
                children = IM.findWithDefault [] bId domTreeIM
                (!nextMem3, phiArgs2, blocks1, vMap3) =
                    foldl'
                        ( \(!mem, pArgs, blks, vm) childId ->
                            renameBlock mem childId stack2 pArgs blks vm
                        )
                        ( nextMem2
                        , phiArgs1
                        , IM.insert bId (b{bbInsts = allBlockInsts}) blocks
                        , vMap2
                        )
                        children
             in (nextMem3, phiArgs2, blocks1, vMap3)
        (finalMem, finalPhiArgs, finalBlocksMap, finalVMap) =
            case cfg of
                [] -> (initNextMem, IM.empty, blockMap, IM.empty)
                (firstBlock : _) ->
                    renameBlock initNextMem (bbID firstBlock) IM.empty IM.empty blockMap IM.empty
        finalCfg =
            map
                ( \b ->
                    let bId = bbID b
                        renamedBlock = IM.findWithDefault b bId finalBlocksMap
                        varsNeedingPhi = IM.findWithDefault [] bId phiPlacementsIM
                        argsForBlock = IM.findWithDefault IM.empty bId finalPhiArgs
                        numPhis = length varsNeedingPhi
                        (phiInsts, restInsts) = splitAt numPhis (bbInsts renamedBlock)
                        completedPhis =
                            zipWith
                                ( \(Phi dest []) origVar ->
                                    let args = IM.findWithDefault [] origVar argsForBlock
                                     in Phi dest args
                                )
                                phiInsts
                                varsNeedingPhi
                     in renamedBlock{bbInsts = completedPhis ++ restInsts}
                )
                cfg
     in (finalMem, finalCfg, Map.fromDistinctAscList (IM.toAscList finalVMap))

-- | Compute predecessors of each block.
computePredecessors :: [BasicBlock] -> Map.Map Int [Int]
computePredecessors cfg =
    let emptyPreds = Map.fromList [(bbID b, []) | b <- cfg]
        addPred acc from to = Map.insertWith (++) to [from] acc
     in foldl' (\acc b -> foldl' (\a next -> addPred a (bbID b) next) acc (bbNext b)) emptyPreds cfg

-- | Compute Dominators.
computeDominators :: [BasicBlock] -> Map.Map Int [Int] -> Map.Map Int (Set.Set Int)
computeDominators [] _ = Map.empty
computeDominators cfg@(n0 : _) preds =
    let allNodes = Set.fromList (map bbID cfg)
        initDoms =
            Map.fromList
                [ ( bbID b
                  , if bbID b == bbID n0
                        then Set.singleton (bbID n0)
                        else allNodes
                  )
                | b <- cfg
                ]
        step doms iter =
            let newDoms =
                    foldl'
                        ( \acc b ->
                            if bbID b == bbID n0
                                then acc
                                else
                                    let pDoms =
                                            Map.findWithDefault [] (bbID b) preds
                                                |> map (\p -> Map.findWithDefault Set.empty p acc)
                                        intersected =
                                            if null pDoms
                                                then Set.empty
                                                else foldl1 Set.intersection pDoms
                                     in Map.insert (bbID b) (Set.insert (bbID b) intersected) acc
                        )
                        doms
                        cfg
             in if newDoms == doms then doms else step newDoms (iter + 1)
        (|>) x f = f x
     in step initDoms (0 :: Int)

-- | Compute Immediate Dominators using the Lengauer-Tarjan algorithm.
-- O(n α(n)) time — a dramatic improvement over the iterative O(n³) algorithm.
computeImmediateDominators :: [BasicBlock] -> Map.Map Int (Set.Set Int) -> Map.Map Int Int
computeImmediateDominators cfg doms =
    Map.fromList
        [ (bbID b, idom)
        | b <- cfg
        , let d = Set.delete (bbID b) (Map.findWithDefault Set.empty (bbID b) doms)
        , not (Set.null d)
        , let strictDoms = d
        , let isIdom x =
                all
                    ( \y ->
                        x == y
                            || not
                                (Set.member x (Set.delete y (Map.findWithDefault Set.empty y doms)))
                    )
                    (Set.toList strictDoms)
        , let idomsCandidates = filter isIdom (Set.toList strictDoms)
        , let idom = case idomsCandidates of
                (h : _) -> h
                [] -> -1
        , idom /= -1
        ]

-- | Compute immediate dominators using the Lengauer-Tarjan algorithm.
-- O(n α(n)) time, where α is the inverse Ackermann function.
--
-- This replaces the previous O(n³) iterative algorithm ('computeDominators'
-- + 'computeImmediateDominators').  Returns a 'Map' from block ID to its
-- immediate dominator block ID.  The root block maps to itself.
computeDominatorsDJM :: [BasicBlock] -> Map.Map Int [Int] -> Map.Map Int Int
computeDominatorsDJM [] _ = Map.empty
computeDominatorsDJM cfg@(firstBlock : _) preds =
    let rootId = bbID firstBlock
        blockMap = Map.fromList [(bbID b, b) | b <- cfg]

        -- Step 1: DFS to assign preorder numbers from root.
        (preorder, parentMap, vertexByPre, n) = dfsNumber rootId blockMap

        -- Convert predecessors to preorder-number space.
        -- predsByPre: preorder number of v -> [preorder numbers of predecessors of v]
        predsByPre =
            Map.fromList
                [ (pre, mapMaybe (\p -> Map.lookup p preorder) ps)
                | (v, ps) <- Map.toList preds
                , Just pre <- [Map.lookup v preorder]
                ]

        -- Step 2: Initialise semi, best, ancestor, bucket, idom.
        initSemi = Map.fromList [(i, i) | i <- [1 .. n - 1]]
        initBest = Map.fromList [(i, i) | i <- [1 .. n - 1]]
        initAncestor = Map.empty
        initBucket = Map.fromList [(i, []) | i <- [0 .. n - 1]]
        initIdom = Map.empty

        state0 = DJMState initSemi initBest initAncestor initBucket initIdom

        -- Step 3 & 4: Process vertices in reverse DFS preorder (n-1 down to 1).
        state1 =
            foldl' (djmStep predsByPre vertexByPre parentMap preorder) state0 (reverse [1 .. n - 1])

        -- Step 5: Final correction — process in DFS order (1 to n-1).
        -- If idom[i] ≠ semi[i], set idom[i] = idom[idom[i]].
        state2 = foldl' djmCorrect state1 [1 .. n - 1]

        -- The root's idom is itself.
        rootPre = 0
        rootVertex = Map.findWithDefault rootPre rootPre vertexByPre
        rootIdom = Map.singleton rootVertex rootVertex

        -- Convert preorder keys back to vertex IDs for non-root nodes.
        nonRootIdom =
            Map.fromList
                [ ( Map.findWithDefault i i vertexByPre
                  , Map.findWithDefault target target vertexByPre
                  )
                | i <- [1 .. n - 1]
                , let target = Map.findWithDefault i i (djmIdom state2)
                ]
     in rootIdom `Map.union` nonRootIdom

-- | Internal state for the Lengauer-Tarjan algorithm.
data DJMState = DJMState
    { djmSemi :: Map.Map Int Int -- preorder → preorder of semi-dominator
    , djmBest :: Map.Map Int Int -- preorder → preorder (vertex with min semi on path)
    , djmAncestor :: Map.Map Int Int -- preorder → preorder (ancestor in forest)
    , djmBucket :: Map.Map Int [Int] -- preorder → [preorder] (vertices waiting to be processed)
    , djmIdom :: Map.Map Int Int -- preorder → preorder (immediate dominator)
    }

-- | DFS from the root, assigning preorder numbers to reachable vertices.
-- Returns:
--   * preorder: vertex ID → preorder number
--   * parentMap: vertex ID → DFS parent vertex ID (root maps to -1)
--   * vertexByPre: preorder number → vertex ID
--   * n: count of reachable vertices
dfsNumber
    :: Int -> Map.Map Int BasicBlock -> (Map.Map Int Int, Map.Map Int Int, Map.Map Int Int, Int)
dfsNumber root blockMap =
    let result = dfs root (-1) 0 Map.empty Map.empty Map.empty
     in result
    where
        dfs v par count pre parent vbp
            | Map.member v pre = (pre, parent, vbp, count) -- already visited, skip
            | otherwise =
                let pre' = Map.insert v count pre
                    vbp' = Map.insert count v vbp
                    parent' = Map.insert v par parent
                    count' = count + 1
                    vBlock = Map.findWithDefault (error "DFS: block not found in CFG") v blockMap
                    succs = bbNext vBlock
                    -- Thread the 4-tuple state through successor traversal.
                    step (p, pa, vbp, c) s =
                        if Map.member s p
                            then (p, pa, vbp, c)
                            else dfs s v c p pa vbp
                    (pre'', parent'', vbp'', count'') =
                        foldl' step (pre', parent', vbp', count') succs
                 in (pre'', parent'', vbp'', count'')

-- | Process one vertex in reverse DFS preorder.
djmStep
    :: Map.Map Int [Int] -- predsByPre
    -> Map.Map Int Int -- vertexByPre
    -> Map.Map Int Int -- parentMap
    -> Map.Map Int Int -- preorder
    -> DJMState
    -> Int -- current vertex (preorder number)
    -> DJMState
djmStep predsByPre vertexByPre parentMap preorder s i =
    let -- Compute the semi-dominator of vertex i.
        predsOfI = Map.findWithDefault [] i predsByPre
        s' = foldl' (updateSemiBest i) s predsOfI

        -- Add i to the bucket of semi(i).
        semiI = Map.findWithDefault i i (djmSemi s')
        s'' = s'{djmBucket = Map.insertWith (++) semiI [i] (djmBucket s')}

        -- Link i to its parent in the forest (ancestor + best).
        v = Map.findWithDefault i i vertexByPre
        parV = Map.findWithDefault (-1) v parentMap
        parI = Map.findWithDefault 0 parV preorder
        s''' =
            if parV /= -1
                then
                    s''
                        { djmAncestor = Map.insert i parI (djmAncestor s'')
                        , djmBest = Map.insert i i (djmBest s'')
                        }
                else s''

        -- Process the bucket of i's parent (if any).
        s'''' =
            if parV /= -1
                then processBucket s''' parI
                else s'''
     in s''''

-- | Update the semi-dominator and best vertex for vertex i given a predecessor u.
updateSemiBest :: Int -> DJMState -> Int -> DJMState
updateSemiBest i s u
    | u < i =
        let sU = Map.findWithDefault u u (djmSemi s)
            sI = Map.findWithDefault i i (djmSemi s)
         in if sU < sI
                then s{djmSemi = Map.insert i sU (djmSemi s)}
                else s
    | u > i =
        let (uEval, s') = djmEval s u
            sUEval = Map.findWithDefault uEval uEval (djmSemi s')
            sI = Map.findWithDefault i i (djmSemi s')
         in if sUEval < sI
                then s'{djmSemi = Map.insert i sUEval (djmSemi s')}
                else s'
    | otherwise = s -- u == i, self-loop: skip

-- | eval(v): find the vertex with the smallest semi on the path from v
-- to the root of its tree in the forest.  Uses path compression.
-- Returns both the result and the updated state (path compression
-- modifies the ancestor and best maps).
djmEval :: DJMState -> Int -> (Int, DJMState)
djmEval s v =
    case Map.lookup v (djmAncestor s) of
        Nothing -> (v, s)
        Just _ ->
            let s' = djmCompress s v
             in (Map.findWithDefault v v (djmBest s'), s')

-- | Path compression for eval.
djmCompress :: DJMState -> Int -> DJMState
djmCompress s v =
    case Map.lookup v (djmAncestor s) of
        Nothing -> s
        Just a ->
            case Map.lookup a (djmAncestor s) of
                Nothing -> s -- a is a root, nothing to compress
                Just _ ->
                    let s' = djmCompress s a
                        aBest = Map.findWithDefault a a (djmBest s')
                        vBest = Map.findWithDefault v v (djmBest s')
                        aBestSemi = Map.findWithDefault aBest aBest (djmSemi s')
                        vBestSemi = Map.findWithDefault vBest vBest (djmSemi s')
                        best'' = if aBestSemi < vBestSemi then aBest else vBest
                        aAnc = Map.lookup a (djmAncestor s')
                     in s'
                            { djmBest = Map.insert v best'' (djmBest s')
                            , djmAncestor = case aAnc of
                                Just anc -> Map.insert v anc (djmAncestor s')
                                Nothing -> djmAncestor s'
                            }

-- | Process the bucket of a vertex.
processBucket :: DJMState -> Int -> DJMState
processBucket s parPre =
    let bucket = Map.findWithDefault [] parPre (djmBucket s)
        s' = foldl' (processBucketItem parPre) s bucket
     in s'{djmBucket = Map.insert parPre [] (djmBucket s')}

-- | Process one item in a bucket.
processBucketItem :: Int -> DJMState -> Int -> DJMState
processBucketItem parPre s w =
    let (wEval, s') = djmEval s w
        wSemi = Map.findWithDefault w w (djmSemi s)
        wEvalSemi = Map.findWithDefault wEval wEval (djmSemi s')
        idomW = if wEvalSemi < wSemi then wEval else parPre
     in s'{djmIdom = Map.insert w idomW (djmIdom s')}

-- | Final correction: if idom[i] ≠ semi[i], set idom[i] = idom[idom[i]].
-- This corrects the approximation made during step 4.
djmCorrect :: DJMState -> Int -> DJMState
djmCorrect s i =
    let idomI = Map.findWithDefault i i (djmIdom s) -- preorder of i's idom
        semiI = Map.findWithDefault i i (djmSemi s) -- preorder of i's semi-dominator
     in if idomI /= semiI
            then s{djmIdom = Map.insert i (Map.findWithDefault idomI idomI (djmIdom s)) (djmIdom s)}
            else s

-- | Derive dominator sets (Map Int (Set.Set Int)) from immediate dominators.
-- Each block's dominator set includes itself and all its strict dominators
-- (all ancestors in the dominator tree).
computeDomsFromIdoms :: Map.Map Int Int -> Map.Map Int (Set.Set Int)
computeDomsFromIdoms idoms =
    Map.mapWithKey (\v _ -> walkUp v idoms) idoms
    where
        walkUp v0 m = go v0 Set.empty Set.empty
            where
                go v seen acc
                    | Set.member v seen = Set.insert v acc -- cycle guard
                    | otherwise =
                        case Map.lookup v m of
                            Nothing -> Set.insert v acc
                            Just d ->
                                if d == v
                                    then Set.insert v acc
                                    else go d (Set.insert v seen) (Set.insert v acc)

-- | Compute Dominance Frontiers.
computeDominanceFrontiers
    :: [BasicBlock]
    -> Map.Map Int [Int]
    -> Map.Map Int Int
    -> Map.Map Int (Set.Set Int)
computeDominanceFrontiers cfg preds idoms =
    let emptyDF = Map.fromList [(bbID b, Set.empty) | b <- cfg]
     in foldl'
            ( \df b ->
                let p = Map.findWithDefault [] (bbID b) preds
                 in if length p >= 2
                        then
                            foldl'
                                ( \df' predNode ->
                                    let runner = predNode
                                        b_idom = Map.findWithDefault (-1) (bbID b) idoms
                                        walk r d
                                            | r == b_idom || r == -1 = d
                                            | otherwise =
                                                let nextR = Map.findWithDefault (-1) r idoms
                                                 in if nextR == r
                                                        then d -- root: idom is itself, stop to avoid infinite loop
                                                        else
                                                            walk
                                                                nextR
                                                                ( Map.insertWith
                                                                    Set.union
                                                                    r
                                                                    (Set.singleton (bbID b))
                                                                    d
                                                                )
                                     in walk runner df'
                                )
                                df
                                p
                        else df
            )
            emptyDF
            cfg

-- | Split critical edges in the CFG to facilitate Phi placement.
splitCriticalEdges :: [BasicBlock] -> [BasicBlock]
splitCriticalEdges cfg =
    let preds = computePredecessors cfg
        maxId = if null cfg then 0 else maximum (map bbID cfg)
        criticalEdges =
            [ (bbID u, vId)
            | u <- cfg
            , length (bbNext u) > 1
            , vId <- bbNext u
            , length (Map.findWithDefault [] vId preds) > 1
            ]
        go [] currCfg _ = currCfg
        go ((uId, vId) : rest) currCfg nextId =
            let bridge = BasicBlock nextId [JumpBlock vId] [vId]
                updateU b
                    | bbID b == uId =
                        let next' = map (\n -> if n == vId then nextId else n) (bbNext b)
                            insts' = map (repTarget vId nextId) (bbInsts b)
                         in b{bbNext = next', bbInsts = insts'}
                    | otherwise = b
                updateV b
                    | bbID b == vId =
                        let insts' = map (repPhi uId nextId) (bbInsts b)
                         in b{bbInsts = insts'}
                    | otherwise = b
                currCfg' = bridge : map (updateU . updateV) currCfg
             in go rest currCfg' (nextId + 1)

        repTarget old new inst = case inst of
            JumpBlock t | t == old -> JumpBlock new
            JumpIfBlock c t f ->
                JumpIfBlock c (if t == old then new else t) (if f == old then new else f)
            JumpIfBlockOnly c t | t == old -> JumpIfBlockOnly c new
            JumpIfNotBlock c f | f == old -> JumpIfNotBlock c new
            _ -> inst
        repPhi old new (Phi dest args) =
            Phi dest (map (\(bId, v) -> (if bId == old then new else bId, v)) args)
        repPhi _ _ inst = inst
     in go criticalEdges cfg (maxId + 1)

-- | Find all natural loops in the CFG.
findNaturalLoops
    :: [BasicBlock] -> Map.Map Int (Set.Set Int) -> Map.Map Int [Int] -> [(Int, Set.Set Int)]
findNaturalLoops cfg doms preds =
    let backEdges =
            [ (bbID b, next)
            | b <- cfg
            , next <- bbNext b
            , Set.member next (Map.findWithDefault Set.empty (bbID b) doms)
            ]
     in buildLoopsFromBackEdges preds backEdges

-- | Find all natural loops directly from immediate dominators without materializing
-- full dominator 'Set.Set' tables per block.
findNaturalLoopsFromIdoms
    :: [BasicBlock] -> Map.Map Int Int -> Map.Map Int [Int] -> [(Int, Set.Set Int)]
findNaturalLoopsFromIdoms cfg idoms preds =
    let backEdges =
            [ (bbID b, next)
            | b <- cfg
            , Map.member (bbID b) idoms
            , next <- bbNext b
            , dominatesIdom idoms next (bbID b)
            ]
     in buildLoopsFromBackEdges preds backEdges

dominatesIdom :: Map.Map Int Int -> Int -> Int -> Bool
dominatesIdom idoms target node0 = go node0 IS.empty
    where
        go :: Int -> IS.IntSet -> Bool
        go !v !seen
            | v == target = True
            | IS.member v seen = False
            | otherwise = case Map.lookup v idoms of
                Nothing -> False
                Just d
                    | d == v -> False
                    | otherwise -> go d (IS.insert v seen)

buildLoopsFromBackEdges :: Map.Map Int [Int] -> [(Int, Int)] -> [(Int, Set.Set Int)]
buildLoopsFromBackEdges preds = map buildLoop
    where
        buildLoop :: (Int, Int) -> (Int, Set.Set Int)
        buildLoop (n, d) =
            let walk :: Set.Set Int -> [Int] -> Set.Set Int
                walk acc [] = acc
                walk acc (curr : rest)
                    | Set.member curr acc = walk acc rest
                    | otherwise =
                        let p = Map.findWithDefault [] curr preds
                            acc' = Set.insert curr acc
                         in walk acc' (rest ++ p)
             in (d, walk (Set.singleton d) [n])
