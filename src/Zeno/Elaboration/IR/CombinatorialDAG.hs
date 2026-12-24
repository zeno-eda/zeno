{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.IR.CombinatorialDAG
-- Description : Extraction, topological ordering, and levelization of combinatorial RTL logic.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module extracts stateless concurrent signal assignments and combinatorial processes
-- into a Directed Acyclic Graph (DAG). Nodes are topologically ordered and levelized to enable
-- single-pass, zero-delta evaluation in the simulation engine.
module Zeno.Elaboration.IR.CombinatorialDAG
    ( CombNodeG (..)
    , CombinatorialDAGG (..)
    , IRCombNode
    , IRCombinatorialDAG
    , emptyCombinatorialDAGG
    , extractCombNode
    , extractCombNodeWith
    , buildCombinatorialDAG
    , buildCombinatorialDAGWithDrivers
    , buildCombinatorialDAGWithDriversLimit
    , buildCombinatorialDAGWithSubprogs
    , isCombinatorialProcess
    , isCombinatorialProcessWith
    , isUnsafeCombInstr
    , findAllAssignedTargets
    , findAllTargets
    , detectConflictingTargets
    )
where

import Data.Array (Array, bounds, elems, listArray, (!))
import Data.Graph (SCC (..), stronglyConnComp)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', nub, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Debug.Trace (trace)

import Zeno.Elaboration.IR.ClockGating (isClockGatedProcess, isRisingEdgeProcess)
import Zeno.Elaboration.IR.Core
    ( BinOpKind (..)
    , CallTarget (..)
    , CombNodeG (..)
    , CombinatorialDAGG (..)
    , IRCombNode
    , IRCombinatorialDAG
    , Instr (..)
    , Intrinsic (..)
    , MemIndex
    , ProcessG (..)
    , ProcessID
    , UnOpKind (..)
    , Value (..)
    , emptyCombinatorialDAGG
    )

-- | Check if an instruction is unsafe in a stateless combinatorial DAG node.
isUnsafeCombInstr :: Instr -> Bool
isUnsafeCombInstr = isUnsafeCombInstrWith (const False)

-- | Check if an instruction is unsafe in a stateless combinatorial DAG node,
-- given a predicate identifying pure compiled user subprograms.
isUnsafeCombInstrWith :: (CallTarget -> Bool) -> Instr -> Bool
isUnsafeCombInstrWith isPureCall inst = case inst of
    LoadEvent{} -> True
    LoadLastValue{} -> True
    LoadLastEvent{} -> True
    LoadLastActive{} -> True
    LoadActive{} -> True
    LoadTransaction{} -> True
    LoadQuiet{} -> True
    LoadStable{} -> True
    LoadDriving{} -> True
    LoadDrivingValue{} -> True
    Resolve{} -> True
    AllocGC{} -> True
    LoadGCElem{} -> True
    StoreGCElem{} -> True
    LoadGCField{} -> True
    StoreGCField{} -> True
    FreeGC{} -> True
    SetGCBounds{} -> True
    Equ{} -> True
    Above{} -> True
    Dot{} -> True
    Integ{} -> True
    Delayed{} -> True
    Tolerance{} -> True
    Slew{} -> True
    Laplace{} -> True
    ZTransform{} -> True
    Call target@(UserSubprog{}) _ _ -> not (isPureCall target)
    Call (NativeIntrinsic (IntrinTextio _)) _ _ -> True
    Call (NativeIntrinsic (IntrinForeign _)) _ _ -> True
    Call (NativeIntrinsic IntrinNow) _ _ -> True
    Call (NativeIntrinsic (IntrinEnv _)) _ _ -> True
    Call (NativeIntrinsic (IntrinReflection _)) _ _ -> True
    Assert{} -> True
    Report{} -> True
    _ -> False

-- | Check if a process is a candidate for combinatorial evaluation (non-clocked).
isCombinatorialProcess :: ProcessG step frame -> Bool
isCombinatorialProcess = isCombinatorialProcessWith (const False)

-- | Check if a process is a candidate for combinatorial evaluation (non-clocked)
-- with a custom purity predicate for subprogram calls.
isCombinatorialProcessWith :: (CallTarget -> Bool) -> ProcessG step frame -> Bool
isCombinatorialProcessWith isPureCall p =
    let isClocked = isClockGatedProcess p || isRisingEdgeProcess p
        isCompSpecial = case procPath p of
            ["initialization"] -> True
            ["resolution"] -> True
            _ -> False
        instList = elems (procInsts p)
        hasUnsafe = any (isUnsafeCombInstrWith isPureCall) instList
     in not isClocked && not isCompSpecial && not hasUnsafe

-- | Extract a CombNode from a process, returning Nothing if not combinable.
extractCombNode
    :: IS.IntSet -> IS.IntSet -> Int -> ProcessG step frame -> Maybe (CombNodeG () () frame)
extractCombNode = extractCombNodeWith (const False)

-- | Extract a CombNode from a process with a custom purity predicate for subprogram calls.
extractCombNodeWith
    :: (CallTarget -> Bool)
    -> IS.IntSet
    -> IS.IntSet
    -> Int
    -> ProcessG step frame
    -> Maybe (CombNodeG () () frame)
extractCombNodeWith isPureCall triggerSigs multiDrivers nid p
    | not (isCombinatorialProcessWith isPureCall p) = Nothing
    | otherwise =
        let arr = procInsts p
            (low, high) = bounds arr
            len = high - low + 1
            instList = [arr ! (low + i) | i <- [0 .. len - 1]]
         in case findWaitAndTargets instList of
                Just (inputs, targets)
                    | not (any (`IS.member` multiDrivers) targets) ->
                        let !pTarget = case targets of
                                [t] -> t
                                _ -> -1
                            !isTrigger = any (`IS.member` triggerSigs) targets
                         in Just $
                                CombNode
                                    { nodeID = nid
                                    , nodeProcID = procID p
                                    , nodeInputs = inputs
                                    , nodeTargets = targets
                                    , nodeTarget = pTarget
                                    , nodeLevel = 0 -- Computed during topological sort
                                    , nodeInstrs = instList
                                    , nodeIsTrigger = isTrigger
                                    , nodeStep = ()
                                    , nodeCombStep = ()
                                    , nodeProcess =
                                        p
                                            { procSteps = listArray (0, -1) []
                                            , procBlockSteps = listArray (0, -1) []
                                            }
                                    }
                _ -> Nothing
    where
        findWaitAndTargets insts =
            case (findSingleWait insts, checkTargets insts) of
                (Just inputs, tgts@(_ : _))
                    | not (any (`elem` inputs) tgts) -> Just (inputs, tgts)
                _ -> Nothing

        findSingleWait insts =
            let indexed = zip [0 :: Int ..] insts
                waits = [(idx, sens) | (idx, Wait sens Nothing) <- indexed]
                hasTimedWait = any isTimedWait insts
                len = length insts
             in case waits of
                    [(wIdx, sens)]
                        | not hasTimedWait
                        , not (null sens)
                        , all (>= 0) sens
                        , wIdx == len - 1
                            || ( wIdx == len - 2
                                    && case listToMaybe (drop (wIdx + 1) insts) of
                                        Just (Jump loopOff) -> wIdx + 1 + loopOff == 0
                                        _ -> False
                               ) ->
                            Just (IS.toList (IS.fromList sens))
                    _ -> Nothing
            where
                isTimedWait (Wait _ (Just _)) = True
                isTimedWait _ = False

        checkTargets insts =
            let allAssigned = findAllAssignedTargets insts
                zeroDelayAssigned = findAllTargets insts
             in if null zeroDelayAssigned
                    || length allAssigned /= length zeroDelayAssigned
                    || any (< 0) zeroDelayAssigned
                    then []
                    else nub zeroDelayAssigned

-- | Find all assignment target signals in an instruction sequence regardless of delay.
findAllAssignedTargets :: [Instr] -> [MemIndex]
findAllAssignedTargets [] = []
findAllAssignedTargets (x : xs) = case x of
    ScheduleAssign _ tgt _ -> tgt : findAllAssignedTargets xs
    ScheduleSliceAssign _ _ _ _ _ _ tgt _ -> tgt : findAllAssignedTargets xs
    ScheduleArrayAssign _ _ tgt _ -> tgt : findAllAssignedTargets xs
    ScheduleArraySliceAssign _ _ _ _ _ _ _ tgt _ -> tgt : findAllAssignedTargets xs
    _ -> findAllAssignedTargets xs

-- | Find all 0-delay assignment target signals in an instruction sequence.
findAllTargets :: [Instr] -> [MemIndex]
findAllTargets [] = []
findAllTargets (x : xs) = case x of
    ScheduleAssign _ tgt 0 -> tgt : findAllTargets xs
    ScheduleSliceAssign _ _ _ _ _ _ tgt 0 -> tgt : findAllTargets xs
    ScheduleArrayAssign _ _ tgt 0 -> tgt : findAllTargets xs
    ScheduleArraySliceAssign _ _ _ _ _ _ _ tgt 0 -> tgt : findAllTargets xs
    _ -> findAllTargets xs

-- | Sub-target access kind within a composite or scalar signal.
data TargetSubAccess
    = AccessFull
    | AccessField !T.Text !(Maybe TargetSubAccess)
    | AccessArray !Int !(Maybe TargetSubAccess)
    | AccessSlice !Int !Int
    deriving (Eq, Ord, Show)

-- | Check if two sub-target accesses overlap (i.e. access non-disjoint elements).
subAccessesOverlap :: TargetSubAccess -> TargetSubAccess -> Bool
subAccessesOverlap AccessFull _ = True
subAccessesOverlap _ AccessFull = True
subAccessesOverlap (AccessArray k1 sub1) (AccessArray k2 sub2)
    | k1 /= k2 = False
    | otherwise = case (sub1, sub2) of
        (Just s1, Just s2) -> subAccessesOverlap s1 s2
        _ -> True
subAccessesOverlap (AccessSlice s1 e1) (AccessSlice s2 e2) =
    max s1 s2 <= min e1 e2
subAccessesOverlap (AccessSlice s1 e1) (AccessArray k _) =
    k >= s1 && k <= e1
subAccessesOverlap (AccessArray k _) (AccessSlice s2 e2) =
    k >= s2 && k <= e2
subAccessesOverlap (AccessField f1 sub1) (AccessField f2 sub2)
    | f1 /= f2 = False
    | otherwise = case (sub1, sub2) of
        (Just s1, Just s2) -> subAccessesOverlap s1 s2
        _ -> True
subAccessesOverlap _ _ = True

data RegVal
    = RVInt !Int
    | RVField !T.Text !(Maybe TargetSubAccess)
    | RVRecord !(Map.Map T.Text (Maybe TargetSubAccess))
    | RVArray !Int !(Maybe TargetSubAccess)
    | RVSlice !Int !Int
    deriving (Eq, Show)

-- | Target signal index along with its specific sub-access kind.
data TargetAccess = TargetAccess {-# UNPACK #-} !MemIndex !TargetSubAccess
    deriving (Eq, Ord, Show)

-- | Extract target accesses from an instruction list.
extractTargetAccesses :: [Instr] -> [TargetAccess]
extractTargetAccesses instrs = go instrs IM.empty []
    where
        toSub (RVRecord m) =
            case Map.toList m of
                [(f, s)] -> Just (AccessField f s)
                _ -> Nothing
        toSub (RVField f s) = Just (AccessField f s)
        toSub (RVArray k s) = Just (AccessArray k s)
        toSub (RVSlice s e) = Just (AccessSlice s e)
        toSub _ = Nothing

        go [] _ acc = reverse acc
        go (inst : rest) !regs acc = case inst of
            LoadConst (VInt k) reg ->
                go rest (IM.insert reg (RVInt k) regs) acc
            LoadConst (VEnum k) reg ->
                go rest (IM.insert reg (RVInt k) regs) acc
            LoadConst (VBit b) reg ->
                go rest (IM.insert reg (RVInt (fromIntegral b)) regs) acc
            Move src dst ->
                let !regs' = case IM.lookup src regs of
                        Just v -> IM.insert dst v regs
                        Nothing -> IM.delete dst regs
                 in go rest regs' acc
            BinOp op r1 r2 dst
                | op == OpAdd || op == OpAddInt ->
                    let !regs' = case (IM.lookup r1 regs, IM.lookup r2 regs) of
                            (Just (RVInt k1), Just (RVInt k2)) ->
                                IM.insert dst (RVInt (k1 + k2)) regs
                            _ -> IM.delete dst regs
                     in go rest regs' acc
                | op == OpSub || op == OpSubInt ->
                    let !regs' = case (IM.lookup r1 regs, IM.lookup r2 regs) of
                            (Just (RVInt k1), Just (RVInt k2)) ->
                                IM.insert dst (RVInt (k1 - k2)) regs
                            _ -> IM.delete dst regs
                     in go rest regs' acc
                | op == OpMul || op == OpMulInt ->
                    let !regs' = case (IM.lookup r1 regs, IM.lookup r2 regs) of
                            (Just (RVInt k1), Just (RVInt k2)) ->
                                IM.insert dst (RVInt (k1 * k2)) regs
                            _ -> IM.delete dst regs
                     in go rest regs' acc
            UnOp op r1 dst
                | op == OpNeg || op == OpNegInt ->
                    let !regs' = case IM.lookup r1 regs of
                            Just (RVInt k1) -> IM.insert dst (RVInt (-k1)) regs
                            _ -> IM.delete dst regs
                     in go rest regs' acc
            StoreArray arrReg idxReg _baseReg _isDownto srcReg ->
                let !sub = case IM.lookup srcReg regs of
                        Just v -> toSub v
                        Nothing -> Nothing
                    !regs' = case IM.lookup idxReg regs of
                        Just (RVInt k) -> IM.insert arrReg (RVArray k sub) regs
                        _ -> IM.delete arrReg regs
                 in go rest regs' acc
            StoreRecordField recReg fieldOrd valReg ->
                let !sub = case IM.lookup valReg regs of
                        Just v -> toSub v
                        Nothing -> Nothing
                    !field = T.pack (show fieldOrd)
                    !curFields = case IM.lookup recReg regs of
                        Just (RVRecord m) -> m
                        Just (RVField f s) -> Map.singleton f s
                        _ -> Map.empty
                    !newFields = Map.insert field sub curFields
                    !regs' = IM.insert recReg (RVRecord newFields) regs
                 in go rest regs' acc
            StoreGCField recReg off valReg ->
                let !sub = case IM.lookup valReg regs of
                        Just v -> toSub v
                        Nothing -> Nothing
                    !field = T.pack (show off)
                    !curFields = case IM.lookup recReg regs of
                        Just (RVRecord m) -> m
                        Just (RVField f s) -> Map.singleton f s
                        _ -> Map.empty
                    !newFields = Map.insert field sub curFields
                    !regs' = IM.insert recReg (RVRecord newFields) regs
                 in go rest regs' acc
            ScheduleArrayAssign _ idx tgt _
                | tgt >= 0 ->
                    let sub = case IM.lookup idx regs of
                            Just (RVInt k) -> AccessArray k Nothing
                            _ -> AccessFull
                     in go rest regs (TargetAccess tgt sub : acc)
            ScheduleSliceAssign _ sIdx eIdx _ _ _ tgt _
                | tgt >= 0 ->
                    let sub = case (IM.lookup sIdx regs, IM.lookup eIdx regs) of
                            (Just (RVInt s), Just (RVInt e)) -> AccessSlice (min s e) (max s e)
                            _ -> AccessFull
                     in go rest regs (TargetAccess tgt sub : acc)
            ScheduleArraySliceAssign _ arrIdx sIdx eIdx _ _ _ tgt _
                | tgt >= 0 ->
                    let sliceSub = case (IM.lookup sIdx regs, IM.lookup eIdx regs) of
                            (Just (RVInt s), Just (RVInt e)) ->
                                Just (AccessSlice (min s e) (max s e))
                            _ -> Nothing
                        sub = case IM.lookup arrIdx regs of
                            Just (RVInt k) -> AccessArray k sliceSub
                            _ -> AccessFull
                     in go rest regs (TargetAccess tgt sub : acc)
            ScheduleAssign src tgt _
                | tgt >= 0 ->
                    let subs = case IM.lookup src regs of
                            Just (RVRecord m)
                                | not (Map.null m) -> [AccessField f s | (f, s) <- Map.toList m]
                            Just (RVField f s) -> [AccessField f s]
                            Just (RVArray k s) -> [AccessArray k s]
                            Just (RVSlice s e) -> [AccessSlice s e]
                            _ -> [AccessFull]
                        newAcc = [TargetAccess tgt s | s <- subs] ++ acc
                     in go rest regs newAcc
            _ -> go rest regs acc

-- | Detect signals that have conflicting (overlapping) drivers across different processes.
-- Signals where different processes only assign disjoint record fields, disjoint array
-- indices, or disjoint slices are not considered conflicting.
detectConflictingTargets :: [ProcessG step frame] -> IS.IntSet
detectConflictingTargets procs =
    let allAccesses =
            [ (tgt, sub, procID p)
            | p <- procs
            , TargetAccess tgt sub <- extractTargetAccesses (elems (procInsts p))
            ]
        byTarget =
            foldl'
                (\m (tgt, sub, pid) -> IM.insertWith (++) tgt [(sub, pid)] m)
                IM.empty
                allAccesses
        isConflicting accesses =
            let hasConflict [] = False
                hasConflict ((s1, p1) : rest) =
                    any (\(s2, p2) -> p1 /= p2 && subAccessesOverlap s1 s2) rest
                        || hasConflict rest
             in hasConflict accesses
     in IS.fromList [tgt | (tgt, accs) <- IM.toList byTarget, isConflicting accs]

-- | Build a topologically sorted, levelized Combinatorial DAG from a list of processes.
-- Returns the DAG and the remaining processes (clocked, timed, testbench, cyclic, or multi-driver processes).
buildCombinatorialDAG
    :: IS.IntSet -> [ProcessG step frame] -> (CombinatorialDAGG () () frame, [ProcessG step frame])
buildCombinatorialDAG triggerSigs = buildCombinatorialDAGWithDrivers triggerSigs IS.empty

-- | Build a topologically sorted, levelized Combinatorial DAG from a list of processes with multi-driver exclusions.
buildCombinatorialDAGWithDrivers
    :: IS.IntSet
    -> IS.IntSet
    -> [ProcessG step frame]
    -> (CombinatorialDAGG () () frame, [ProcessG step frame])
buildCombinatorialDAGWithDrivers = buildCombinatorialDAGWithDriversLimit Nothing

-- | Build a topologically sorted, levelized Combinatorial DAG with optional node extraction limit.
buildCombinatorialDAGWithDriversLimit
    :: Maybe Int
    -> IS.IntSet
    -> IS.IntSet
    -> [ProcessG step frame]
    -> (CombinatorialDAGG () () frame, [ProcessG step frame])
buildCombinatorialDAGWithDriversLimit = buildCombinatorialDAGWithSubprogs (const False)

-- | Build a topologically sorted, levelized Combinatorial DAG with a purity predicate for subprograms.
buildCombinatorialDAGWithSubprogs
    :: (CallTarget -> Bool)
    -> Maybe Int
    -> IS.IntSet
    -> IS.IntSet
    -> [ProcessG step frame]
    -> (CombinatorialDAGG () () frame, [ProcessG step frame])
buildCombinatorialDAGWithSubprogs isPureCall mLimit triggerSigs resolvedDrivers procs =
    let conflictingSigs = detectConflictingTargets procs
        multiDrivers = IS.union resolvedDrivers conflictingSigs
        (combCandidates, _otherProcs) = partition (isCombinatorialProcessWith isPureCall) procs
        rawNodesAll =
            [ node
            | (nid, p) <- zip [0 ..] combCandidates
            , Just node <- [extractCombNodeWith isPureCall triggerSigs multiDrivers nid p]
            ]
        rawNodes = case mLimit of
            Just lim -> take lim rawNodesAll
            Nothing -> rawNodesAll
     in if null rawNodes
            then (emptyCombinatorialDAGG, procs)
            else
                let -- Re-index nodes 0 .. N-1
                    numNodes = length rawNodes
                    indexedNodes = [n{nodeID = i} | (i, n) <- zip [0 .. numNodes - 1] rawNodes]
                    nodeArr = listArray (0, numNodes - 1) indexedNodes

                    -- Build target -> NodeID mapping
                    targetMap =
                        foldl'
                            ( \m n ->
                                foldl'
                                    (\m' tgt -> IM.insertWith (++) tgt [nodeID n] m')
                                    m
                                    (nodeTargets n)
                            )
                            IM.empty
                            indexedNodes

                    -- Build dependency graph: u -> v means node u produces a signal consumed by node v
                    buildEdges n =
                        let inps = nodeInputs n
                            predNodes =
                                [ u
                                | inp <- inps
                                , Just us <- [IM.lookup inp targetMap]
                                , u <- us
                                , u /= nodeID n
                                ]
                         in IS.toList (IS.fromList predNodes)

                    preds = [(nodeID n, buildEdges n) | n <- indexedNodes]
                    predMap = IM.fromList preds

                    -- Successor map: u -> list of downstream nodes v
                    succMap =
                        foldl'
                            (\m (v, us) -> foldl' (\m' u -> IM.insertWith (++) u [v] m') m us)
                            IM.empty
                            preds

                    -- Find strongly connected components (SCCs) to isolate true feedback cycles
                    graphEdges =
                        [ (nodeID n, nodeID n, IM.findWithDefault [] (nodeID n) succMap)
                        | n <- indexedNodes
                        ]
                    sccs = stronglyConnComp graphEdges
                    cyclicNodeIDs = [u | CyclicSCC us <- sccs, u <- us]
                    cyclicNodeSet = IS.fromList cyclicNodeIDs
                    cyclicPidSet = IS.fromList [nodeProcID (nodeArr ! u) | u <- cyclicNodeIDs]

                    -- Prune edges from cyclic nodes so downstream feedforward nodes can enter DAG
                    acyclicPredMap =
                        IM.fromList
                            [ ( nodeID n
                              , filter
                                    (`IS.notMember` cyclicNodeSet)
                                    (IM.findWithDefault [] (nodeID n) predMap)
                              )
                            | n <- indexedNodes
                            , IS.notMember (nodeID n) cyclicNodeSet
                            ]

                    acyclicSuccMap =
                        foldl'
                            (\m (v, us) -> foldl' (\m' u -> IM.insertWith (++) u [v] m') m us)
                            IM.empty
                            (IM.toList acyclicPredMap)

                    -- In-degree map for acyclic nodes
                    initInDegree = IM.map length acyclicPredMap

                    -- Initial zero in-degree queue
                    zeroQueue = [u | (u, deg) <- IM.toList initInDegree, deg == 0]

                    -- Kahn's algorithm with level calculation
                    kahn !q !inDeg !levels !order
                        | null q = (reverse order, inDeg, levels)
                        | otherwise =
                            let (u : restQ) = q
                                uLvl = IM.findWithDefault 0 u levels
                                succs = IM.findWithDefault [] u acyclicSuccMap
                                updateSucc (qAcc, inDegAcc, lvlAcc) v =
                                    let curDeg = IM.findWithDefault 1 v inDegAcc - 1
                                        newDeg = max 0 curDeg
                                        curLvl = IM.findWithDefault 0 v lvlAcc
                                        newLvl = max curLvl (uLvl + 1)
                                        qAcc' = if newDeg == 0 then v : qAcc else qAcc
                                     in ( qAcc'
                                        , IM.insert v newDeg inDegAcc
                                        , IM.insert v newLvl lvlAcc
                                        )
                                (!q', !inDeg', !levels') =
                                    foldl' updateSucc (restQ, inDeg, levels) succs
                             in kahn q' inDeg' levels' (u : order)

                    initLevels = IM.fromList [(u, 0) | u <- IM.keys acyclicPredMap]
                    (sortedOrder, _finalInDeg, finalLevels) =
                        kahn zeroQueue initInDegree initLevels []

                    validOrder = sortedOrder
                    maxLvl =
                        if null validOrder
                            then -1
                            else maximum (map (\u -> IM.findWithDefault 0 u finalLevels) validOrder)

                    -- Update node structures with final levels
                    updatedNodes =
                        [ (nodeArr ! u){nodeLevel = IM.findWithDefault 0 u finalLevels}
                        | u <- validOrder
                        ]

                    finalNodeArr =
                        listArray
                            (0, length updatedNodes - 1)
                            [n{nodeID = i} | (i, n) <- zip [0 ..] updatedNodes]
                    finalOrder = [0 .. length updatedNodes - 1]

                    -- Group nodes by level
                    levelMap =
                        foldl'
                            (\m (i, n) -> IM.insertWith (++) (nodeLevel n) [i] m)
                            IM.empty
                            (zip [0 ..] updatedNodes)

                    levelsArr =
                        if maxLvl < 0
                            then listArray (0, -1) []
                            else
                                listArray
                                    (0, maxLvl)
                                    [ reverse (IM.findWithDefault [] l levelMap)
                                    | l <- [0 .. maxLvl]
                                    ]

                    -- Signal dependencies: signal -> dependent node indices
                    sigDeps =
                        foldl'
                            ( \m (i, n) ->
                                foldl' (\m' inp -> IM.insertWith (++) inp [i] m') m (nodeInputs n)
                            )
                            IM.empty
                            (zip [0 ..] updatedNodes)

                    maxSig = if IM.null sigDeps then -1 else fst (IM.findMax sigDeps)
                    sigDepsArr =
                        if maxSig < 0
                            then listArray (0, -1) []
                            else
                                listArray
                                    (0, maxSig)
                                    [IM.findWithDefault [] s sigDeps | s <- [0 .. maxSig]]

                    -- Any process not actively in the compiled DAG is retained for discrete-event execution
                    extractedPidSet = IS.fromList [nodeProcID n | n <- updatedNodes]
                    retainedProcs = [p | p <- procs, not (IS.member (procID p) extractedPidSet)]

                    dag =
                        CombinatorialDAG
                            { dagNodes = finalNodeArr
                            , dagOrder = finalOrder
                            , dagLevels = levelsArr
                            , dagMaxLevel = maxLvl
                            , dagSignalDeps = sigDeps
                            , dagSignalDepsArray = sigDepsArr
                            , dagMaxSig = maxSig
                            , dagCyclicPids = cyclicPidSet
                            }
                 in (dag, retainedProcs)
