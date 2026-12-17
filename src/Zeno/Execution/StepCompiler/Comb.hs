{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.Comb
-- Description : Step compilation for combinatorial DAG nodes and pure subprograms.
module Zeno.Execution.StepCompiler.Comb
    ( compileCombSteps
    , compileCombStepsWithCS
    , compileCombNode
    , compileCombNodeWithCS
    , compileCombDAG
    , compileCombDAGWithCS
    )
where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Array (Array, bounds, listArray, (!))
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( setByteString
    , unsafeReadArray
    , unsafeWriteArray
    )
import Zeno.Elaboration.IR
import Zeno.Execution.Composite
import Zeno.Execution.LoweredDesign
    ( SlotRef (..)
    , inferRegMeta
    )
import Zeno.Execution.Monad
import Zeno.Execution.Resolution (executeResolveComb)
import Zeno.Execution.StepCompiler.Pure
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types
import Zeno.Execution.VecOps
    ( vecCopyWordsIO
    , vecResolveIO
    , vecStoreSliceIO
    , vecStoreSliceInArrIO
    , vecStoreSliceScalarIO
    , vecStoreSliceScalarInArrIO
    )
import Zeno.Lowering.Vector
    ( VecLayout (..)
    , vecWordCount
    )

-- | Compile combinatorial branching, call, and terminal instructions into 'CombStep'.
compileCombControl
    :: CompiledSubprogs
    -> (Int, Int)
    -> Array Int CombStep
    -> (Int -> Int)
    -> (MemIndex -> MemIndex)
    -> (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> CombStep
    -> Int
    -> CombStep
    -> Instr
    -> Maybe CombStep
compileCombControl
    cs
    (low, high)
    steps
    resolveJump
    resIdx
    resSlot
    lookupType
    !terminalStep
    !i
    !next
    inst =
        let branchTarget off =
                let !jt = resolveJump (i + off)
                 in if jt >= low && jt <= high + 1 then steps ! jt else terminalStep
            compileCondJump !wantTrue s off =
                let dest = branchTarget off
                    !rs = resIdx s
                    {-# INLINE pick #-}
                    pick !c = if c == wantTrue then dest else next
                 in if lookupType s == TyBool
                        then CombStep $ \mem -> do
                            cv <- unsafeReadArray (mpInts mem) rs
                            runCombStep (pick (cv /= 0)) mem
                        else CombStep $ \mem -> do
                            condTrue <- isConditionTrueIO mem rs
                            runCombStep (pick condTrue) mem
         in case inst of
                Wait _ _ -> Just terminalStep
                Halt -> Just terminalStep
                Stop -> Just terminalStep
                Return -> Just terminalStep
                Call target@(UserSubprog{}) actuals retDest
                    | Just (targetSub, fBase, cStep) <- lookupPureSubprog cs target ->
                        Just $
                            compilePureSubprogCallComb
                                resSlot
                                next
                                targetSub
                                fBase
                                cStep
                                actuals
                                retDest
                Jump off ->
                    let dest = branchTarget off
                     in Just $ CombStep $ \mem -> runCombStep dest mem
                JumpIf s off -> Just $ compileCondJump True s off
                JumpIfNot s off -> Just $ compileCondJump False s off
                _ -> Nothing

-- | Compile direct combinatorial signal, slice, array, and unboxed vector assignments.
compileCombSchedule
    :: CompiledSubprogs
    -> (MemIndex -> MemIndex)
    -> (MemIndex -> MemIndex)
    -> CombStep
    -> Instr
    -> Maybe CombStep
compileCombSchedule cs resIdx resolveDriverTarget !next inst = case inst of
    ScheduleAssign src target _delay ->
        let !rsrc = resIdx src
            !rtarget = resolveDriverTarget (resIdx target)
         in Just $ CombStep $ \mem -> do
                srcTag <- unsafeReadArray (mpTags mem) rsrc
                if srcTag == TagLogic
                    || srcTag == TagBit
                    || srcTag == TagInt
                    || srcTag == TagBool
                    || srcTag == TagEnum
                    then do
                        srcVal <- unsafeReadArray (mpInts mem) rsrc
                        unsafeWriteArray (mpTags mem) rtarget srcTag
                        unsafeWriteArray (mpInts mem) rtarget srcVal
                        runCombStep next mem
                    else
                        if srcTag == TagLogicVector
                            then do
                                v <- unsafeReadArray (mpCompos mem) rsrc
                                curTag <- unsafeReadArray (mpTags mem) rtarget
                                if curTag == TagLogicVector
                                    then do
                                        curVal <- unsafeReadArray (mpCompos mem) rtarget
                                        case (curVal, v) of
                                            (VLogicVector oldBs, VLogicVector newBs)
                                                | oldBs == newBs -> runCombStep next mem
                                                | not (BS.elem 255 newBs)
                                                    && BS.length oldBs == BS.length newBs -> do
                                                    unsafeWriteArray (mpCompos mem) rtarget v
                                                    runCombStep next mem
                                            _ -> do
                                                let !mergedVal = mergeSignalValues curVal v
                                                writeMemPool mem rtarget mergedVal
                                                runCombStep next mem
                                    else do
                                        writeMemPool mem rtarget v
                                        runCombStep next mem
                            else do
                                assignCombCompositeIO mem rsrc rtarget
                                runCombStep next mem
    ScheduleSliceAssign src sIdx eIdx bIdx isArrayDownto isSliceDownto target _delay ->
        let !rsrc = resIdx src
            !rs = resIdx sIdx
            !re = resIdx eIdx
            !rb = resIdx bIdx
            !rtarget = resolveDriverTarget (resIdx target)
         in Just $ CombStep $ \mem -> do
                assignCombSliceIO mem rsrc rs re rb isArrayDownto isSliceDownto rtarget
                runCombStep next mem
    ScheduleArrayAssign src idx target _delay ->
        let !rsrc = resIdx src
            !ridx = resIdx idx
            !rtarget = resolveDriverTarget (resIdx target)
         in Just $ CombStep $ \mem -> do
                vSrc <- readMemPool mem rsrc
                vIdx <- readMemPool mem ridx
                oldVal <- readMemPool mem rtarget
                actualArr <- derefMemIO mem oldVal
                actualIdx <- derefMemIO mem vIdx
                actualSrc <- derefMemIO mem vSrc
                case (actualArr, getIntValue actualIdx) of
                    (VBitVector bs, Just iVal) -> do
                        let bidx = fromIntegral iVal
                        if bidx >= 0 && bidx < fromIntegral (BS.length bs)
                            then do
                                let newByte = case actualSrc of
                                        VBit b -> b .&. 1
                                        VLogic L_1 -> 1
                                        VLogic L_H -> 1
                                        VEnum val -> if val == 3 || val == 1 then 1 else 0
                                        VInt val -> if val /= 0 then 1 else 0
                                        VBool True -> 1
                                        _ -> 0
                                    vec =
                                        VBitVector (setByteString (fromIntegral bidx) newByte 0 bs)
                                writeMemPool mem rtarget vec
                                runCombStep next mem
                            else runCombStep next mem
                    (VLogicVector bs, Just iVal) -> do
                        let bidx = fromIntegral iVal
                        if bidx >= 0 && bidx < fromIntegral (BS.length bs)
                            then do
                                let newByte = case actualSrc of
                                        VLogic val -> logic9ToWord8 val
                                        VBit b -> if b /= 0 then 3 else 2
                                        VEnum val -> fromIntegral val
                                        VInt val -> fromIntegral val
                                        VBool True -> 3
                                        VBool False -> 2
                                        _ -> 2
                                    vec =
                                        VLogicVector
                                            (setByteString (fromIntegral bidx) newByte 255 bs)
                                writeMemPool mem rtarget vec
                                runCombStep next mem
                            else runCombStep next mem
                    (_, Just iVal) -> do
                        let bidx = fromIntegral iVal
                        if bidx >= 0
                            then do
                                let (extendedItems, oldElem) = extendArrayAt bidx actualArr
                                    calcMerged prevElem val = case (prevElem, val) of
                                        (VRecordVal _, VRecordVal _) -> mergeValues prevElem val
                                        (VLogicVector _oldBs, VLogicVector newBs)
                                            | BS.elem 255 newBs -> mergeValues prevElem val
                                            | otherwise -> val
                                        (VArray _, VArray _)
                                            | hasUnassigned val -> mergeValues prevElem val
                                            | otherwise -> val
                                        _ -> val
                                    mergedVal = calcMerged oldElem actualSrc
                                    arr = VArray (updateList bidx mergedVal extendedItems)
                                writeMemPool mem rtarget arr
                                runCombStep next mem
                            else runCombStep next mem
                    _ -> runCombStep next mem
    ScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx isArrayDownto isSliceDownto target _delay ->
        let !rsrc = resIdx src
            !rarr = resIdx arrIdx
            !rs = resIdx sIdx
            !re = resIdx eIdx
            !rb = resIdx bIdx
            !rtarget = resolveDriverTarget (resIdx target)
         in Just $ CombStep $ \mem -> do
                vSrc <- readMemPool mem rsrc
                vArrIdx <- readMemPool mem rarr
                vStart <- readMemPool mem rs
                vEnd <- readMemPool mem re
                vBase <- readMemPool mem rb
                oldVal <- readMemPool mem rtarget
                actualArr <- derefMemIO mem oldVal
                actualIdx <- derefMemIO mem vArrIdx
                actualS <- derefMemIO mem vStart
                actualE <- derefMemIO mem vEnd
                actualB <- derefMemIO mem vBase
                actualNewVal <- derefMemIO mem vSrc
                case getIntValue actualIdx of
                    Just iVal -> do
                        let idx = fromIntegral iVal
                        if idx >= 0
                            then do
                                let (extendedItems, oldElem) = extendArrayAt idx actualArr
                                case applySliceUpdateVal
                                    oldElem
                                    actualS
                                    actualE
                                    actualB
                                    isArrayDownto
                                    isSliceDownto
                                    actualNewVal of
                                    Just newElem -> do
                                        let arr = VArray (updateList idx newElem extendedItems)
                                        writeMemPool mem rtarget arr
                                        runCombStep next mem
                                    Nothing -> runCombStep next mem
                            else runCombStep next mem
                    _ -> runCombStep next mem
    Resolve resFn drivers target ->
        let !rDrivers = map resIdx drivers
            !rTarget = resIdx target
         in Just $ CombStep $ \mem -> do
                executeResolveComb resFn rDrivers rTarget mem
                runCombStep next mem
    ScheduleAssignVec kind width src0 target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !rtgt = resolveDriverTarget (resIdx target0)
            !sOff = vecRegWordOff vl rsrc
            !tOff = vecRegWordOff vl rtgt
            !nW = vecWordCount kind width
         in Just $ CombStep $ \mem -> do
                vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) tOff nW
                runCombStep next mem
    ScheduleSliceAssignVec kind dstW srcW src0 bounds target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !rtgt = resolveDriverTarget (resIdx target0)
            !sOff = vecRegWordOff vl rsrc
            !tOff = vecRegWordOff vl rtgt
         in Just $
                if srcW == 0
                    then case bounds of
                        SliceConst aStart _ _ ->
                            CombStep $ \mem -> do
                                vecStoreSliceScalarIO mem kind dstW tOff aStart rsrc
                                runCombStep next mem
                        SliceDyn sIdx _ bIdx arrDw _ ->
                            let !rs = resIdx sIdx
                                !rb = resIdx bIdx
                             in CombStep $ \mem -> do
                                    !aStart <- evalDynStartIO mem rs rb arrDw
                                    vecStoreSliceScalarIO mem kind dstW tOff aStart rsrc
                                    runCombStep next mem
                    else case bounds of
                        SliceConst aStart _ isRev ->
                            let !step = if isRev then -1 else 1
                             in CombStep $ \mem -> do
                                    vecStoreSliceIO mem kind dstW srcW tOff sOff aStart step
                                    runCombStep next mem
                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                            let !rs = resIdx sIdx
                                !re = resIdx eIdx
                                !rb = resIdx bIdx
                             in CombStep $ \mem -> do
                                    (!aStart, !step) <- evalSliceStartStepIO mem rs re rb arrDw slDw
                                    vecStoreSliceIO mem kind dstW srcW tOff sOff aStart step
                                    runCombStep next mem
    ResolveVec kind width drvs target ->
        let !vl = csVecLayout cs
            !drvOffs = map (\d -> vecRegWordOff vl (resIdx d)) drvs
            !tOff = vecRegWordOff vl (resIdx target)
         in Just $ CombStep $ \mem -> do
                vecResolveIO mem kind width drvOffs tOff
                runCombStep next mem
    ScheduleAssignVecArray kind elemW arrLen src0 target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !rtgt = resolveDriverTarget (resIdx target0)
            !sOff = vecArrWordOff vl rsrc
            !tOff = vecArrWordOff vl rtgt
            !totW = arrLen * vecWordCount kind elemW
         in Just $ CombStep $ \mem -> do
                vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) tOff totW
                runCombStep next mem
    ScheduleVecElem kind width src0 idx0 target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !ridx = resIdx idx0
            !rtgt = resolveDriverTarget (resIdx target0)
            !tOff = vecRegWordOff vl rtgt
         in Just $ CombStep $ \mem -> do
                !actualIdx <- unsafeReadArray (mpInts mem) ridx
                vecStoreSliceScalarIO mem kind width tOff actualIdx rsrc
                runCombStep next mem
    ScheduleVecArrayElem kind elemW arrLen src0 idx0 target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !ridx = resIdx idx0
            !rtgt = resolveDriverTarget (resIdx target0)
            !sOff = vecRegWordOff vl rsrc
            !tOff = vecArrWordOff vl rtgt
            !ewc = vecWordCount kind elemW
         in Just $ CombStep $ \mem -> do
                !elemIdx <- unsafeReadArray (mpInts mem) ridx
                when (elemIdx >= 0 && elemIdx < arrLen) $
                    vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) (tOff + elemIdx * ewc) ewc
                runCombStep next mem
    ScheduleVecArraySlice kind elemW sw arrLen src0 idx0 bounds target0 _delay ->
        let !vl = csVecLayout cs
            !rsrc = resIdx src0
            !ridx = resIdx idx0
            !rtgt = resolveDriverTarget (resIdx target0)
            !sOff = vecRegWordOff vl rsrc
            !tOff = vecArrWordOff vl rtgt
            !ewc = vecWordCount kind elemW
         in Just $
                if sw == 0
                    then case bounds of
                        SliceConst aStart _ _ -> CombStep $ \mem -> do
                            !elemIdx <- unsafeReadArray (mpInts mem) ridx
                            when (elemIdx >= 0 && elemIdx < arrLen) $
                                vecStoreSliceScalarInArrIO
                                    mem
                                    (mpVecWords mem)
                                    kind
                                    elemW
                                    (tOff + elemIdx * ewc)
                                    aStart
                                    rsrc
                            runCombStep next mem
                        SliceDyn sIdx _ bIdx arrDw _ ->
                            let !rs = resIdx sIdx
                                !rb = resIdx bIdx
                             in CombStep $ \mem -> do
                                    !elemIdx <- unsafeReadArray (mpInts mem) ridx
                                    !aStart <- evalDynStartIO mem rs rb arrDw
                                    when (elemIdx >= 0 && elemIdx < arrLen) $
                                        vecStoreSliceScalarInArrIO
                                            mem
                                            (mpVecWords mem)
                                            kind
                                            elemW
                                            (tOff + elemIdx * ewc)
                                            aStart
                                            rsrc
                                    runCombStep next mem
                    else case bounds of
                        SliceConst aStart _ isRev ->
                            let !slStep = if isRev then -1 else 1
                             in CombStep $ \mem -> do
                                    !elemIdx <- unsafeReadArray (mpInts mem) ridx
                                    when (elemIdx >= 0 && elemIdx < arrLen) $
                                        vecStoreSliceInArrIO
                                            (mpVecWords mem)
                                            (mpVecWords mem)
                                            kind
                                            elemW
                                            sw
                                            (tOff + elemIdx * ewc)
                                            sOff
                                            aStart
                                            slStep
                                    runCombStep next mem
                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                            let !rs = resIdx sIdx
                                !re = resIdx eIdx
                                !rb = resIdx bIdx
                             in CombStep $ \mem -> do
                                    !elemIdx <- unsafeReadArray (mpInts mem) ridx
                                    (!aStart, !slStep) <-
                                        evalSliceStartStepIO mem rs re rb arrDw slDw
                                    when (elemIdx >= 0 && elemIdx < arrLen) $
                                        vecStoreSliceInArrIO
                                            (mpVecWords mem)
                                            (mpVecWords mem)
                                            kind
                                            elemW
                                            sw
                                            (tOff + elemIdx * ewc)
                                            sOff
                                            aStart
                                            slStep
                                    runCombStep next mem
    _ -> Nothing

-- | Compile an array of IR instructions into memory-only 'CombStep' continuations.
compileCombSteps
    :: SignalDriverMap
    -> ProcessID
    -> MemIndex
    -> RegTypeMap
    -> Array Int Instr
    -> Array Int CombStep
compileCombSteps = compileCombStepsWithCS emptyCompiledSubprogs

-- | Compile an array of IR instructions into 'CombStep' continuations with subprogram registry.
compileCombStepsWithCS
    :: CompiledSubprogs
    -> SignalDriverMap
    -> ProcessID
    -> MemIndex
    -> RegTypeMap
    -> Array Int Instr
    -> Array Int CombStep
compileCombStepsWithCS cs drivers !pid !frameBase typeMap insts = steps
    where
        bnds@(low, high) = bounds insts
        steps = listArray (low, high + 1) (map compileInstr [low .. high] ++ [terminalStep])

        resolveJump = resolveJumpTarget insts bnds []
        resIdx !k = if k >= 0 then k else frameBase + abs k - 1
        resSlot !k = StaticSlot (resIdx k)
        resolveDriverTarget = resolveStaticDriver drivers pid
        terminalStep = dummyCombStep
        lookupType r = IM.findWithDefault TyGeneric r typeMap

        compileInstr i =
            let !inst = insts ! i
                !next = steps ! (i + 1)
                unsupportedInst = failUnsupportedCombStep inst
             in fromMaybe
                    (compilePureComb (csVecLayout cs) resSlot lookupType next unsupportedInst inst)
                    ( compileCombControl
                        cs
                        bnds
                        steps
                        resolveJump
                        resIdx
                        resSlot
                        lookupType
                        terminalStep
                        i
                        next
                        inst
                        <|> compileCombSchedule cs resIdx resolveDriverTarget next inst
                    )

-- | Compile a single Combinatorial DAG node using empty subprogram registry.
compileCombNode :: SignalDriverMap -> CombNode -> CombNode
compileCombNode = compileCombNodeWithCS emptyCompiledSubprogs

-- | Compile a single Combinatorial DAG node with pre-compiled subprogram continuations.
compileCombNodeWithCS :: CompiledSubprogs -> SignalDriverMap -> CombNode -> CombNode
compileCombNodeWithCS cs drivers node =
    node{nodeCombStep = entryCombStep, nodeStep = entryStep}
    where
        insts = nodeInstrs node
        len = length insts
        instArr = listArray (0, len - 1) insts
        proc = nodeProcess node
        (typeMap, _) = inferRegMeta (procRegTypes proc) (procRegWidths proc) insts
        combStepsArr =
            compileCombStepsWithCS cs drivers (nodeProcID node) (procFrameBase proc) typeMap instArr
        entryCombStep = if len == 0 then dummyCombStep else combStepsArr ! 0
        entryStep = combStepToStep entryCombStep

-- | Pre-compile all nodes in a Combinatorial DAG using empty subprogram registry.
compileCombDAG :: SignalDriverMap -> CombinatorialDAG -> CombinatorialDAG
compileCombDAG = compileCombDAGWithCS emptyCompiledSubprogs

-- | Pre-compile all nodes in a Combinatorial DAG with pre-compiled subprograms.
compileCombDAGWithCS :: CompiledSubprogs -> SignalDriverMap -> CombinatorialDAG -> CombinatorialDAG
compileCombDAGWithCS cs drivers dag
    | dagMaxLevel dag < 0 = dag
    | otherwise = dag{dagNodes = listArray (low, high) compiled}
    where
        (low, high) = bounds (dagNodes dag)
        compiled = [compileCombNodeWithCS cs drivers (dagNodes dag ! i) | i <- [low .. high]]
