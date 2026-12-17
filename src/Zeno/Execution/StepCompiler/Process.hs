{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.Process
-- Description : Step compilation for sequential VHDL/VHDL-AMS processes and subprograms.
module Zeno.Execution.StepCompiler.Process
    ( translateProcess
    , translateProcessWithDrivers
    , translateProcessWithCS
    , compileBlocksWithCS
    , translateSubprogram
    , translateSubprogramWithCS
    , compileSteps
    , compileStepsWithMode
    , compileStepsWithCS
    , compileStepsWithSigParams
    )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Array (Array, bounds, elems, listArray, (!))
import Data.Array.IO (IOUArray)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.IORef (readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
import Data.Word (Word64, Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( unsafeReadArray
    , unsafeWriteArray
    )
import Zeno.Elaboration.IR
import Zeno.Execution.Composite
    ( isConditionTrueIO
    , scheduleNextDeltaComposite
    , scheduleNextDeltaScalar
    , scheduleNextDeltaSignal
    )
import Zeno.Execution.HostCall
    ( HostCallOp (..)
    , execAssertFailureStep
    , execHostCallStep
    )
import Zeno.Execution.LoweredDesign
    ( SlotRef (..)
    , classifySlot
    , inferRegMeta
    , isStaticSlot
    , unwrapStaticSlot
    )
import Zeno.Execution.Monad
import Zeno.Execution.Resolution (executeResolveWithState)
import Zeno.Execution.StepCompiler.Pure
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types
import Zeno.Execution.VecOps
    ( vecCopyWordsIO
    , vecEqWordsIO
    , vecResolveIO
    , vecStoreSliceNextIO
    , vecStoreSliceScalarNextIO
    , vecToByteStringIO
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , vecWordCount
    )

-- | Translate a process into compiled basic-block steps with no static driver overrides.
translateProcess :: Process -> Process
translateProcess = translateProcessWithDrivers IM.empty

-- | Translate a process using static single-driver mappings.
translateProcessWithDrivers :: SignalDriverMap -> Process -> Process
translateProcessWithDrivers = translateProcessWithCS emptyCompiledSubprogs

-- | Translate a process using pre-compiled subprogram continuations and static drivers.
translateProcessWithCS :: CompiledSubprogs -> SignalDriverMap -> Process -> Process
translateProcessWithCS cs drivers p =
    p
        { procSteps = stepsArr
        , procBlocks = blocksArr
        , procBlockSteps = blockStepsArr
        , procRegTypes = typeMap
        , procRegWidths = widthMap
        }
    where
        instsList = elems (procInsts p)
        (typeMap, widthMap) = inferRegMeta (procRegTypes p) (procRegWidths p) instsList
        stepsArr =
            compileStepsWithSigParams
                cs
                drivers
                (procID p)
                (Just (procFrameBase p))
                IS.empty
                typeMap
                (procInsts p)
        blocks = lowerProcessBlocks instsList
        blocksArr
            | snd (bounds (procBlocks p)) >= 0 = procBlocks p
            | otherwise = listArray (0, length blocks - 1) blocks
        blockStarts = lowerProcessBlockStarts instsList
        blockStepsArr = compileBlocksWithCS stepsArr blockStarts

-- | Extract entry steps for basic blocks from compiled instruction steps.
compileBlocksWithCS :: Array Int Step -> [Int] -> Array Int Step
compileBlocksWithCS stepsArr blockStarts =
    listArray (0, n) ([stepsArr ! startIdx | startIdx <- blockStarts] ++ [terminalStep])
    where
        n = length blockStarts
        terminalStep = stepsArr ! snd (bounds stepsArr)

-- | Translate a subprogram using empty pre-compiled subprogram tables.
translateSubprogram :: Subprogram -> Subprogram
translateSubprogram = translateSubprogramWithCS emptyCompiledSubprogs

-- | Translate a subprogram with access to the compiled subprogram registry.
translateSubprogramWithCS :: CompiledSubprogs -> Subprogram -> Subprogram
translateSubprogramWithCS cs sub =
    sub
        { subBlocks = blocksArr
        , subSteps = stepsArr
        , subRegTypes = typeMap
        , subRegWidths = widthMap
        }
    where
        instsList = elems (subInsts sub)
        sigParamSet =
            IS.fromList
                [ idx + 1
                | (idx, info) <- zip [0 ..] (subParamInfos sub)
                , piIsSignal info
                ]
        (typeMap, widthMap) = inferRegMeta (subRegTypes sub) (subRegWidths sub) instsList
        blocks = lowerSubprogramBlocks instsList
        blocksArr
            | snd (bounds (subBlocks sub)) >= 0 = subBlocks sub
            | otherwise = listArray (0, length blocks - 1) blocks
        stepsArr =
            compileStepsWithSigParams cs IM.empty (-1) Nothing sigParamSet typeMap (subInsts sub)

-- | Legacy entry point compiling instruction arrays with optional mode flag.
compileStepsWithMode
    :: Bool -> SignalDriverMap -> ProcessID -> RegTypeMap -> Array Int Instr -> Array Int Step
compileStepsWithMode _ = compileSteps

-- | Compile an instruction array into 'Step' continuations with no subprogram registry.
compileSteps :: SignalDriverMap -> ProcessID -> RegTypeMap -> Array Int Instr -> Array Int Step
compileSteps drivers !pid = compileStepsWithCS emptyCompiledSubprogs drivers pid Nothing

-- | Compile an instruction array into 'Step' continuations with pre-compiled subprograms.
compileStepsWithCS
    :: CompiledSubprogs
    -> SignalDriverMap
    -> ProcessID
    -> Maybe MemIndex
    -> RegTypeMap
    -> Array Int Instr
    -> Array Int Step
compileStepsWithCS cs drivers !pid mFrameBase =
    compileStepsWithSigParams cs drivers pid mFrameBase IS.empty

{-# INLINE isCompositeTag #-}
isCompositeTag :: Word8 -> Bool
isCompositeTag t =
    t == TagLogicVector || t == TagBitVector || t == TagRecord || t == TagArray

{-# INLINE withIndex1 #-}
withIndex1
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> (MemIndex -> MemoryPool -> SimState -> Process -> IO SimState)
    -> Step
withIndex1 resSlot !s0 act = case resSlot s0 of
    StaticSlot !s -> Step $ \mem sState p -> act s mem sState p
    ref -> Step $ \mem sState p -> do
        rs <- resolveSlotIO mem p ref
        act rs mem sState p

{-# INLINE withIndices2 #-}
withIndices2
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> MemIndex
    -> (MemIndex -> MemIndex -> MemoryPool -> SimState -> Process -> IO SimState)
    -> Step
withIndices2 resSlot !s0 !d0 act = case (resSlot s0, resSlot d0) of
    (StaticSlot !s, StaticSlot !d) -> Step $ \mem sState p -> act s d mem sState p
    (refS, refD) -> Step $ \mem sState p -> do
        rs <- resolveSlotIO mem p refS
        rd <- resolveSlotIO mem p refD
        act rs rd mem sState p

{-# INLINE withIndices3 #-}
withIndices3
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> (MemIndex -> MemIndex -> MemIndex -> MemoryPool -> SimState -> Process -> IO SimState)
    -> Step
withIndices3 resSlot !s10 !s20 !d0 act = case (resSlot s10, resSlot s20, resSlot d0) of
    (StaticSlot !s1, StaticSlot !s2, StaticSlot !d) -> Step $ \mem sState p ->
        act s1 s2 d mem sState p
    (ref1, ref2, refD) -> Step $ \mem sState p -> do
        r1 <- resolveSlotIO mem p ref1
        r2 <- resolveSlotIO mem p ref2
        rd <- resolveSlotIO mem p refD
        act r1 r2 rd mem sState p

{-# INLINE withIndices4 #-}
withIndices4
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> ( MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemoryPool
         -> SimState
         -> Process
         -> IO SimState
       )
    -> Step
withIndices4 resSlot !s10 !s20 !s30 !d0 act =
    case (resSlot s10, resSlot s20, resSlot s30, resSlot d0) of
        (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3, StaticSlot !d) ->
            Step $ \mem sState p -> act s1 s2 s3 d mem sState p
        (ref1, ref2, ref3, refD) -> Step $ \mem sState p -> do
            r1 <- resolveSlotIO mem p ref1
            r2 <- resolveSlotIO mem p ref2
            r3 <- resolveSlotIO mem p ref3
            rd <- resolveSlotIO mem p refD
            act r1 r2 r3 rd mem sState p

{-# INLINE withIndices5 #-}
withIndices5
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> ( MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemoryPool
         -> SimState
         -> Process
         -> IO SimState
       )
    -> Step
withIndices5 resSlot !s10 !s20 !s30 !s40 !d0 act =
    case (resSlot s10, resSlot s20, resSlot s30, resSlot s40, resSlot d0) of
        (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3, StaticSlot !s4, StaticSlot !d) ->
            Step $ \mem sState p -> act s1 s2 s3 s4 d mem sState p
        (ref1, ref2, ref3, ref4, refD) -> Step $ \mem sState p -> do
            r1 <- resolveSlotIO mem p ref1
            r2 <- resolveSlotIO mem p ref2
            r3 <- resolveSlotIO mem p ref3
            r4 <- resolveSlotIO mem p ref4
            rd <- resolveSlotIO mem p refD
            act r1 r2 r3 r4 rd mem sState p

{-# INLINE withIndices6 #-}
withIndices6
    :: (MemIndex -> SlotRef)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> ( MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemIndex
         -> MemoryPool
         -> SimState
         -> Process
         -> IO SimState
       )
    -> Step
withIndices6 resSlot !s10 !s20 !s30 !s40 !s50 !d0 act =
    case (resSlot s10, resSlot s20, resSlot s30, resSlot s40, resSlot s50, resSlot d0) of
        (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3, StaticSlot !s4, StaticSlot !s5, StaticSlot !d) ->
            Step $ \mem sState p -> act s1 s2 s3 s4 s5 d mem sState p
        (ref1, ref2, ref3, ref4, ref5, refD) -> Step $ \mem sState p -> do
            r1 <- resolveSlotIO mem p ref1
            r2 <- resolveSlotIO mem p ref2
            r3 <- resolveSlotIO mem p ref3
            r4 <- resolveSlotIO mem p ref4
            r5 <- resolveSlotIO mem p ref5
            rd <- resolveSlotIO mem p refD
            act r1 r2 r3 r4 r5 rd mem sState p

{-# INLINE withDriversAndTarget #-}
withDriversAndTarget
    :: (MemIndex -> SlotRef)
    -> [MemIndex]
    -> MemIndex
    -> ([MemIndex] -> MemIndex -> MemoryPool -> SimState -> Process -> IO SimState)
    -> Step
withDriversAndTarget resSlot !drvs0 !d0 act =
    let !drvRefs = map resSlot drvs0
        !dRef = resSlot d0
     in if all isStaticSlot drvRefs && isStaticSlot dRef
            then
                let !drvs = map unwrapStaticSlot drvRefs
                    !d = unwrapStaticSlot dRef
                 in Step $ \mem sState p -> act drvs d mem sState p
            else Step $ \mem sState p -> do
                rdrvs <- mapM (resolveSlotIO mem p) drvRefs
                rd <- resolveSlotIO mem p dRef
                act rdrvs rd mem sState p

{-# INLINE dispatchDelayedEvent #-}
dispatchDelayedEvent :: Time -> Event -> Step -> MemoryPool -> SimState -> Process -> IO SimState
dispatchDelayedEvent !delay !ev !next mem sState p
    | delay == 0 = pushNextDeltaComplex sState ev >> runStep next mem sState p
    | otherwise =
        insertEventQueue (simTime sState + delay) 0 ev (simEventQueue sState)
            >> runStep next mem sState p

{-# INLINE readVecWordTupleIO #-}
readVecWordTupleIO :: IOUArray Int Word64 -> Int -> Int -> IO (Word64, Word64, [Word64])
readVecWordTupleIO !vWords !sOff !nWords = case nWords of
    1 -> do
        !w0 <- unsafeReadArray vWords sOff
        return (w0, 0, [])
    2 -> do
        !w0 <- unsafeReadArray vWords sOff
        !w1 <- unsafeReadArray vWords (sOff + 1)
        return (w0, w1, [])
    _ -> do
        ws <- mapM (\k -> unsafeReadArray vWords (sOff + k)) [0 .. nWords - 1]
        return $ case ws of
            (a : b : rs) -> (a, b, rs)
            _ -> (0, 0, [])

-- | Compile control-flow and suspension instructions for sequential processes.
compileControlFlow
    :: Array Int Instr
    -> (Int, Int)
    -> Array Int Step
    -> (Int -> Int)
    -> (MemIndex -> SlotRef)
    -> (MemIndex -> TypeTag)
    -> (Int -> Int)
    -> Bool
    -> Int
    -> Step
    -> Instr
    -> Maybe Step
compileControlFlow
    insts
    (low, high)
    steps
    resolveJump
    resSlot
    lookupType
    toBlockId
    !isProcess
    !i
    !next
    inst =
        let resolveBranchTarget offset =
                let !jt = resolveJump (i + offset)
                 in if jt >= low && jt <= high + 1 then steps ! jt else steps ! (i + offset)
            computeResumeTarget =
                let !resumeIdx =
                        if i + 1 <= high
                            then case insts ! (i + 1) of
                                Jump off ->
                                    let tgt = (i + 1) + off
                                     in if tgt >= low && tgt <= high then tgt else i + 1
                                _ -> i + 1
                            else i + 1
                 in if isProcess then toBlockId resumeIdx else resumeIdx
            compileCondJump !wantTrue s0 offset =
                let !isBool = lookupType s0 == TyBool
                    dest = resolveBranchTarget offset
                    {-# INLINE pick #-}
                    pick !cond = if cond == wantTrue then dest else next
                 in case resSlot s0 of
                        StaticSlot !s
                            | isBool -> Step $ \mem sState p -> do
                                v <- unsafeReadArray (mpInts mem) s
                                runStep (pick (v /= 0)) mem sState p
                            | otherwise -> Step $ \mem sState p -> do
                                condTrue <- isConditionTrueIO mem s
                                runStep (pick condTrue) mem sState p
                        FrameSlot !off
                            | isBool -> Step $ \mem sState p -> do
                                v <- unsafeReadArray (mpInts mem) (procFrameBase p + off)
                                runStep (pick (v /= 0)) mem sState p
                        ref -> Step $ \mem sState p -> do
                            rs <- resolveSlotIO mem p ref
                            condTrue <- isConditionTrueIO mem rs
                            runStep (pick condTrue) mem sState p
         in case inst of
                Jump offset ->
                    let dest = resolveBranchTarget offset
                     in Just $ Step $ \mem sState p -> runStep dest mem sState p
                JumpIf s0 offset ->
                    Just $ compileCondJump True s0 offset
                JumpIfNot s0 offset ->
                    Just $ compileCondJump False s0 offset
                Wait sigs0 Nothing ->
                    let !sigRefs = map resSlot sigs0
                        !resumeTarget = computeResumeTarget
                     in Just $
                            if all isStaticSlot sigRefs
                                then
                                    let !sigs = map unwrapStaticSlot sigRefs
                                        !waitState = ProcWait sigs Nothing
                                     in Step $ \_ sState p -> do
                                            let pt = simProcs sState
                                                procId = procID p
                                            writeProcessState pt procId waitState
                                            writeProcessPC pt procId resumeTarget
                                            when (not isProcess) $ writeProcessTable pt procId p
                                            return sState
                                else Step $ \mem sState p -> do
                                    resolvedSigs <- mapM (resolveSlotIO mem p) sigRefs
                                    let pt = simProcs sState
                                        procId = procID p
                                    writeProcessState pt procId (ProcWait resolvedSigs Nothing)
                                    writeProcessPC pt procId resumeTarget
                                    when (not isProcess) $ writeProcessTable pt procId p
                                    return sState
                Wait sigs0 (Just delay) ->
                    let !sigRefs = map resSlot sigs0
                        !resumeTarget = computeResumeTarget
                     in Just $
                            if all isStaticSlot sigRefs && delay == 0
                                then
                                    let !sigs = map unwrapStaticSlot sigRefs
                                        !waitStateGen = \absTime -> ProcWait sigs (Just absTime)
                                     in Step $ \_ sState p -> do
                                            let procId = procID p
                                                ev = EventProcessWakeup procId
                                                !absTime = simTime sState
                                                pt = simProcs sState
                                            pushNextDeltaComplex sState ev
                                            writeProcessState pt procId (waitStateGen absTime)
                                            writeProcessPC pt procId resumeTarget
                                            when (not isProcess) $ writeProcessTable pt procId p
                                            return sState
                                else
                                    if all isStaticSlot sigRefs
                                        then
                                            let !sigs = map unwrapStaticSlot sigRefs
                                                !waitStateGen = \absTime ->
                                                    ProcWait sigs (Just absTime)
                                             in Step $ \_ sState p -> do
                                                    let procId = procID p
                                                        !absTime = simTime sState + delay
                                                        delta = 0
                                                        pt = simProcs sState
                                                    writeProcessState
                                                        pt
                                                        procId
                                                        (waitStateGen absTime)
                                                    writeProcessPC pt procId resumeTarget
                                                    when (not isProcess) $
                                                        writeProcessTable pt procId p
                                                    insertTimedHeapWakeup
                                                        (simEventQueue sState)
                                                        absTime
                                                        delta
                                                        procId
                                                    return sState
                                        else Step $ \mem sState p -> do
                                            resolvedSigs <- mapM (resolveSlotIO mem p) sigRefs
                                            let procId = procID p
                                                ev = EventProcessWakeup procId
                                                !absTime = simTime sState + delay
                                                pt = simProcs sState
                                            writeProcessState
                                                pt
                                                procId
                                                (ProcWait resolvedSigs (Just absTime))
                                            writeProcessPC pt procId resumeTarget
                                            when (not isProcess) $ writeProcessTable pt procId p
                                            if delay == 0
                                                then do
                                                    pushNextDeltaComplex sState ev
                                                    return sState
                                                else do
                                                    let delta = 0
                                                    insertTimedHeapWakeup
                                                        (simEventQueue sState)
                                                        absTime
                                                        delta
                                                        procId
                                                    return sState
                Halt ->
                    Just $ Step $ \_ sState p -> do
                        writeProcessState (simProcs sState) (procID p) ProcTerminated
                        return sState
                Stop ->
                    Just $ Step $ \_ sState p -> do
                        writeProcessState (simProcs sState) (procID p) ProcTerminated
                        setSimStop sState
                        return sState
                _ -> Nothing

-- | Compile signal scheduling and resolution instructions for processes.
compileSignalSchedule
    :: CompiledSubprogs
    -> (MemIndex -> SlotRef)
    -> (MemIndex -> MemIndex)
    -> Step
    -> Instr
    -> Maybe Step
compileSignalSchedule cs resSlot resolveDriverTarget !next inst =
    let {-# INLINE scheduleAssignZeroDelay #-}
        scheduleAssignZeroDelay mem !rsrc !rtarget = do
            srcTag <- unsafeReadArray (mpTags mem) rsrc
            if isScalarTag srcTag
                then do
                    srcVal <- unsafeReadArray (mpInts mem) rsrc
                    scheduleNextDeltaScalar mem rtarget srcTag srcVal
                else
                    if isCompositeTag srcTag
                        then do
                            v <- unsafeReadArray (mpCompos mem) rsrc
                            scheduleNextDeltaComposite mem rtarget srcTag v
                        else do
                            v <- readMemPool mem rsrc
                            scheduleNextDeltaSignal mem rtarget v

        {-# INLINE scheduleAssignTimed #-}
        scheduleAssignTimed mem eq !time !rsrc !rtarget = do
            srcTag <- unsafeReadArray (mpTags mem) rsrc
            if isScalarTag srcTag
                then do
                    srcVal <- unsafeReadArray (mpInts mem) rsrc
                    insertTimedHeapScalar eq time 0 rtarget srcTag srcVal
                else
                    if isCompositeTag srcTag
                        then do
                            v <- unsafeReadArray (mpCompos mem) rsrc
                            _ <- insertEventQueue time 0 (EventSignalUpdate rtarget v) eq
                            return ()
                        else do
                            v <- readMemPool mem rsrc
                            _ <- insertEventQueue time 0 (EventSignalUpdate rtarget v) eq
                            return ()

        staticTargetOverride target = case resSlot target of
            StaticSlot t -> Just (resolveDriverTarget t)
            _ -> Nothing
        pickTarget staticTgt rtarget p sState =
            fromMaybe (resolveStaticDriver (simDrivers sState) (procID p) rtarget) staticTgt
     in case inst of
            ScheduleAssign src0 target0 delay ->
                let !srcRef = resSlot src0
                    !tgtRef = resSlot target0
                 in Just $ case (srcRef, tgtRef, delay == 0) of
                        (StaticSlot !src, StaticSlot !target, True) ->
                            let !resTarget = resolveDriverTarget target
                             in Step $ \mem sState p -> do
                                    scheduleAssignZeroDelay mem src resTarget
                                    runStep next mem sState p
                        (StaticSlot !src, StaticSlot !target, False) ->
                            let !resTarget = resolveDriverTarget target
                             in Step $ \mem sState p -> do
                                    scheduleAssignTimed
                                        mem
                                        (simEventQueue sState)
                                        (simTime sState + delay)
                                        src
                                        resTarget
                                    runStep next mem sState p
                        (_, StaticSlot !target, True) ->
                            let !resTarget = resolveDriverTarget target
                             in Step $ \mem sState p -> do
                                    rsrc <- resolveSlotIO mem p srcRef
                                    scheduleAssignZeroDelay mem rsrc resTarget
                                    runStep next mem sState p
                        (_, StaticSlot !target, False) ->
                            let !resTarget = resolveDriverTarget target
                             in Step $ \mem sState p -> do
                                    rsrc <- resolveSlotIO mem p srcRef
                                    scheduleAssignTimed
                                        mem
                                        (simEventQueue sState)
                                        (simTime sState + delay)
                                        rsrc
                                        resTarget
                                    runStep next mem sState p
                        (_, _, True) ->
                            Step $ \mem sState p -> do
                                rsrc <- resolveSlotIO mem p srcRef
                                rtarget <- resolveSlotIO mem p tgtRef
                                let !rtarget' =
                                        resolveStaticDriver (simDrivers sState) (procID p) rtarget
                                scheduleAssignZeroDelay mem rsrc rtarget'
                                runStep next mem sState p
                        (_, _, False) ->
                            Step $ \mem sState p -> do
                                rsrc <- resolveSlotIO mem p srcRef
                                rtarget <- resolveSlotIO mem p tgtRef
                                let !rtarget' =
                                        resolveStaticDriver (simDrivers sState) (procID p) rtarget
                                scheduleAssignTimed
                                    mem
                                    (simEventQueue sState)
                                    (simTime sState + delay)
                                    rsrc
                                    rtarget'
                                runStep next mem sState p
            ScheduleSliceAssign src sIdx eIdx bIdx isArrayDownto isSliceDownto target delay ->
                let !staticTarget = staticTargetOverride target
                 in Just $ withIndices5 resSlot src sIdx eIdx bIdx target $ \rsrc rs re rb rtarget mem sState p -> do
                        vSrc <- readMemPool mem rsrc
                        vStart <- readMemPool mem rs
                        vEnd <- readMemPool mem re
                        vBase <- readMemPool mem rb
                        let !rtarget' = pickTarget staticTarget rtarget p sState
                            !event =
                                EventSliceUpdate
                                    rtarget'
                                    vStart
                                    vEnd
                                    vBase
                                    isArrayDownto
                                    isSliceDownto
                                    vSrc
                        dispatchDelayedEvent delay event next mem sState p
            ScheduleArrayAssign src idx target delay ->
                let !staticTarget = staticTargetOverride target
                 in Just $ withIndices3 resSlot src idx target $ \rsrc ridx rtarget mem sState p -> do
                        vSrc <- readMemPool mem rsrc
                        vIdx <- readMemPool mem ridx
                        let !rtarget' = pickTarget staticTarget rtarget p sState
                            !event = EventArrayUpdate rtarget' vIdx vSrc
                        dispatchDelayedEvent delay event next mem sState p
            ScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx isArrayDownto isSliceDownto target delay ->
                let !staticTarget = staticTargetOverride target
                 in Just $ withIndices6 resSlot src arrIdx sIdx eIdx bIdx target $ \rsrc rarr rs re rb rtarget mem sState p -> do
                        vSrc <- readMemPool mem rsrc
                        vArrIdx <- readMemPool mem rarr
                        vStart <- readMemPool mem rs
                        vEnd <- readMemPool mem re
                        vBase <- readMemPool mem rb
                        let !rtarget' = pickTarget staticTarget rtarget p sState
                            !event =
                                EventArraySliceUpdate
                                    rtarget'
                                    vArrIdx
                                    vStart
                                    vEnd
                                    vBase
                                    isArrayDownto
                                    isSliceDownto
                                    vSrc
                        dispatchDelayedEvent delay event next mem sState p
            Resolve resFn drivers target ->
                Just $ withDriversAndTarget resSlot drivers target $ \rDrivers rTarget mem sState p -> do
                    sState' <- executeResolveWithState resFn rDrivers rTarget mem sState
                    runStep next mem sState' p
            ScheduleAssignVec kind width src0 target0 delay ->
                let !vl = csVecLayout cs
                    !rsrc = unwrapStaticSlot (resSlot src0)
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !sOff = vecRegWordOff vl rsrc
                    !tOff = vecRegWordOff vl rtgt
                    !nW = vecWordCount kind width
                 in Just $
                        if delay == 0
                            then
                                let !nOff = fromMaybe 0 (IM.lookup rtgt (vlNextOff vl))
                                    {-# INLINE pushDirtyVec #-}
                                    pushDirtyVec mem !pend = do
                                        when (pend == 0) $ do
                                            cnt <- readIORef (mpDirtyCount mem)
                                            unsafeWriteArray (mpDirtyQueue mem) cnt rtgt
                                            writeIORef (mpDirtyCount mem) (cnt + 1)
                                        unsafeWriteArray (mpHasPending mem) rtgt 3
                                 in case nW of
                                        1 -> Step $ \mem sState p -> do
                                            let !vWords = mpVecWords mem
                                            !w0 <- unsafeReadArray vWords sOff
                                            !pend <- unsafeReadArray (mpHasPending mem) rtgt
                                            if pend == 0
                                                && not
                                                    ( simHasTrackedSignals sState
                                                        && IS.member rtgt (simTrackedSignals sState)
                                                    )
                                                then do
                                                    !cur0 <- unsafeReadArray vWords tOff
                                                    when (w0 /= cur0) $ do
                                                        unsafeWriteArray
                                                            (mpNextVecWords mem)
                                                            nOff
                                                            w0
                                                        pushDirtyVec mem 0
                                                else do
                                                    unsafeWriteArray (mpNextVecWords mem) nOff w0
                                                    pushDirtyVec mem pend
                                            runStep next mem sState p
                                        2 -> Step $ \mem sState p -> do
                                            let !vWords = mpVecWords mem
                                                !dstArr = mpNextVecWords mem
                                            !w0 <- unsafeReadArray vWords sOff
                                            !w1 <- unsafeReadArray vWords (sOff + 1)
                                            !pend <- unsafeReadArray (mpHasPending mem) rtgt
                                            if pend == 0
                                                && not
                                                    ( simHasTrackedSignals sState
                                                        && IS.member rtgt (simTrackedSignals sState)
                                                    )
                                                then do
                                                    !cur0 <- unsafeReadArray vWords tOff
                                                    !cur1 <- unsafeReadArray vWords (tOff + 1)
                                                    when (w0 /= cur0 || w1 /= cur1) $ do
                                                        unsafeWriteArray dstArr nOff w0
                                                        unsafeWriteArray dstArr (nOff + 1) w1
                                                        pushDirtyVec mem 0
                                                else do
                                                    unsafeWriteArray dstArr nOff w0
                                                    unsafeWriteArray dstArr (nOff + 1) w1
                                                    pushDirtyVec mem pend
                                            runStep next mem sState p
                                        _ -> Step $ \mem sState p -> do
                                            !pend <- unsafeReadArray (mpHasPending mem) rtgt
                                            if pend == 0
                                                && not
                                                    ( simHasTrackedSignals sState
                                                        && IS.member rtgt (simTrackedSignals sState)
                                                    )
                                                then do
                                                    same <-
                                                        vecEqWordsIO
                                                            (mpVecWords mem)
                                                            sOff
                                                            (mpVecWords mem)
                                                            tOff
                                                            nW
                                                    unless same $ do
                                                        vecCopyWordsIO
                                                            (mpVecWords mem)
                                                            sOff
                                                            (mpNextVecWords mem)
                                                            nOff
                                                            nW
                                                        pushDirtyVec mem 0
                                                else do
                                                    vecCopyWordsIO
                                                        (mpVecWords mem)
                                                        sOff
                                                        (mpNextVecWords mem)
                                                        nOff
                                                        nW
                                                    pushDirtyVec mem pend
                                            runStep next mem sState p
                            else Step $ \mem sState p -> do
                                !bs <- vecToByteStringIO (mpVecWords mem) kind width sOff
                                let !val = case kind of
                                        VecBit -> VBitVector bs
                                        VecLogic -> VLogicVector bs
                                    !ev = EventSignalUpdate rtgt val
                                insertEventQueue
                                    (simTime sState + delay)
                                    0
                                    ev
                                    (simEventQueue sState)
                                runStep next mem sState p
            ScheduleSliceAssignVec kind dstW srcW src0 bounds target0 delay ->
                let !vl = csVecLayout cs
                    !rsrcStatic = unwrapStaticSlot (resSlot src0)
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !sOff = vecRegWordOff vl rsrcStatic
                    !tOff = vecRegWordOff vl rtgt
                    !nOff = fromMaybe 0 (IM.lookup rtgt (vlNextOff vl))
                    !nDstW = vecWordCount kind dstW
                    initPending mem = do
                        pend <- unsafeReadArray (mpHasPending mem) rtgt
                        when (pend == 0) $ do
                            vecCopyWordsIO (mpVecWords mem) tOff (mpNextVecWords mem) nOff nDstW
                            markVecDirtyIO mem rtgt
                 in Just $
                        if delay == 0
                            then
                                if srcW == 0
                                    then case bounds of
                                        SliceConst aStart _ _ ->
                                            withIndex1 resSlot src0 $ \rsrc mem sState p -> do
                                                initPending mem
                                                vecStoreSliceScalarNextIO
                                                    mem
                                                    kind
                                                    dstW
                                                    nOff
                                                    aStart
                                                    rsrc
                                                runStep next mem sState p
                                        SliceDyn sIdx _ bIdx arrDw _ ->
                                            withIndices3 resSlot sIdx bIdx src0 $ \rs rb rsrc mem sState p -> do
                                                !aStart <- evalDynStartIO mem rs rb arrDw
                                                initPending mem
                                                vecStoreSliceScalarNextIO
                                                    mem
                                                    kind
                                                    dstW
                                                    nOff
                                                    aStart
                                                    rsrc
                                                runStep next mem sState p
                                    else case bounds of
                                        SliceConst aStart _ isRev ->
                                            let !step = if isRev then -1 else 1
                                             in Step $ \mem sState p -> do
                                                    initPending mem
                                                    vecStoreSliceNextIO
                                                        mem
                                                        kind
                                                        dstW
                                                        srcW
                                                        nOff
                                                        sOff
                                                        aStart
                                                        step
                                                    runStep next mem sState p
                                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                                            withIndices3 resSlot sIdx eIdx bIdx $ \rs re rb mem sState p -> do
                                                (!aStart, !step) <-
                                                    evalSliceStartStepIO mem rs re rb arrDw slDw
                                                initPending mem
                                                vecStoreSliceNextIO
                                                    mem
                                                    kind
                                                    dstW
                                                    srcW
                                                    nOff
                                                    sOff
                                                    aStart
                                                    step
                                                runStep next mem sState p
                            else Step $ \mem sState p -> do
                                !bs <-
                                    if srcW == 0
                                        then do
                                            !elRaw <- unsafeReadArray (mpInts mem) rsrcStatic
                                            return $ BS.singleton $ case kind of
                                                VecBit -> fromIntegral elRaw .&. 1
                                                VecLogic -> fromIntegral elRaw .&. 0xF
                                        else vecToByteStringIO (mpVecWords mem) kind srcW sOff
                                let !val = case kind of
                                        VecBit -> VBitVector bs
                                        VecLogic -> VLogicVector bs
                                ev <- case bounds of
                                    SliceConst aStart aLen isRev ->
                                        if srcW == 0
                                            then
                                                return $
                                                    EventSliceUpdate
                                                        rtgt
                                                        (VInt aStart)
                                                        (VInt aStart)
                                                        (VInt 0)
                                                        False
                                                        False
                                                        val
                                            else
                                                if isRev
                                                    then
                                                        return $
                                                            EventSliceUpdate
                                                                rtgt
                                                                (VInt aStart)
                                                                (VInt (aStart - aLen + 1))
                                                                (VInt 0)
                                                                False
                                                                True
                                                                val
                                                    else
                                                        return $
                                                            EventSliceUpdate
                                                                rtgt
                                                                (VInt aStart)
                                                                (VInt (aStart + aLen - 1))
                                                                (VInt 0)
                                                                False
                                                                False
                                                                val
                                    SliceDyn sIdx eIdx bIdx arrDw slDw -> do
                                        sv <- readMemPool mem (unwrapStaticSlot (resSlot sIdx))
                                        ev' <- readMemPool mem (unwrapStaticSlot (resSlot eIdx))
                                        bv <- readMemPool mem (unwrapStaticSlot (resSlot bIdx))
                                        return $ EventSliceUpdate rtgt sv ev' bv arrDw slDw val
                                insertEventQueue
                                    (simTime sState + delay)
                                    0
                                    ev
                                    (simEventQueue sState)
                                runStep next mem sState p
            ResolveVec kind width drvs target ->
                let !vl = csVecLayout cs
                    !rtgt = unwrapStaticSlot (resSlot target)
                    !drvOffs = map (\d -> vecRegWordOff vl (unwrapStaticSlot (resSlot d))) drvs
                    !tOff = vecRegWordOff vl rtgt
                    !mNextOff = IM.lookup rtgt (vlNextOff vl)
                    !mLastOff = IM.lookup rtgt (vlLastOff vl)
                    !nW = vecWordCount kind width
                 in Just $ Step $ \mem sState p -> do
                        case mNextOff of
                            Just nOff ->
                                vecCopyWordsIO (mpVecWords mem) tOff (mpNextVecWords mem) nOff nW
                            Nothing -> return ()
                        vecResolveIO mem kind width drvOffs tOff
                        changed <- case mNextOff of
                            Just nOff ->
                                not
                                    <$> vecEqWordsIO
                                        (mpVecWords mem)
                                        tOff
                                        (mpNextVecWords mem)
                                        nOff
                                        nW
                            Nothing -> return True
                        let !isTracked =
                                simHasTrackedSignals sState
                                    && IS.member rtgt (simTrackedSignals sState)
                        if changed
                            then do
                                pushEventBuffer mem rtgt
                                unsafeWriteArray (mpEventDelta mem) rtgt (simDelta sState)
                                unsafeWriteArray (mpActiveDelta mem) rtgt (simDelta sState)
                                when isTracked $ do
                                    case (mNextOff, mLastOff) of
                                        (Just nOff, Just lOff) ->
                                            vecCopyWordsIO
                                                (mpNextVecWords mem)
                                                nOff
                                                (mpLastVecWords mem)
                                                lOff
                                                nW
                                        _ -> return ()
                                    let !vTag = case kind of
                                            VecBit -> TagVecBit
                                            VecLogic -> TagVecLogic
                                    recordSignalEventMem
                                        mem
                                        rtgt
                                        (simTime sState)
                                        (simDelta sState)
                                        vTag
                                        0
                                !clk' <-
                                    if IS.member rtgt (simGuardSignals sState)
                                        then
                                            updateGuardListenersClockActiveMem
                                                mem
                                                rtgt
                                                (simGuardListeners sState)
                                                (simClockActiveProcs sState)
                                        else return (simClockActiveProcs sState)
                                runStep next mem (sState{simClockActiveProcs = clk'}) p
                            else do
                                when isTracked $
                                    recordSignalActiveOnlyMem
                                        mem
                                        rtgt
                                        (simTime sState)
                                        (simDelta sState)
                                runStep next mem sState p
            ScheduleAssignVecArray kind elemW arrLen src0 target0 delay ->
                let !vl = csVecLayout cs
                    !rsrc = unwrapStaticSlot (resSlot src0)
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !sOff = vecArrWordOff vl rsrc
                    !ewc = vecWordCount kind elemW
                    !totW = arrLen * ewc
                 in Just $
                        if delay == 0
                            then
                                let !nOff = fromMaybe 0 (IM.lookup rtgt (vlNextOff vl))
                                 in Step $ \mem sState p -> do
                                        vecCopyWordsIO
                                            (mpVecWords mem)
                                            sOff
                                            (mpNextVecWords mem)
                                            nOff
                                            totW
                                        markVecDirtyIO mem rtgt
                                        runStep next mem sState p
                            else Step $ \mem sState p -> do
                                let !vWords = mpVecWords mem
                                elems <- forM [0 .. arrLen - 1] $ \i -> do
                                    !bs <- vecToByteStringIO vWords kind elemW (sOff + i * ewc)
                                    return $ case kind of
                                        VecBit -> VBitVector bs
                                        VecLogic -> VLogicVector bs
                                let !ev = EventSignalUpdate rtgt (VArray elems)
                                insertEventQueue
                                    (simTime sState + delay)
                                    0
                                    ev
                                    (simEventQueue sState)
                                runStep next mem sState p
            ScheduleVecElem kind width src0 idx0 target0 delay ->
                let !vl = csVecLayout cs
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !tOff = vecRegWordOff vl rtgt
                    !nOff = fromMaybe 0 (IM.lookup rtgt (vlNextOff vl))
                    !nDstW = vecWordCount kind width
                 in Just $
                        if delay == 0
                            then withIndices2 resSlot src0 idx0 $ \rsrc ridx mem sState p -> do
                                !actualIdx <- unsafeReadArray (mpInts mem) ridx
                                pend <- unsafeReadArray (mpHasPending mem) rtgt
                                when (pend == 0) $ do
                                    vecCopyWordsIO
                                        (mpVecWords mem)
                                        tOff
                                        (mpNextVecWords mem)
                                        nOff
                                        nDstW
                                    markVecDirtyIO mem rtgt
                                vecStoreSliceScalarNextIO mem kind width nOff actualIdx rsrc
                                runStep next mem sState p
                            else withIndices2 resSlot src0 idx0 $ \rsrc ridx mem sState p -> do
                                !actualIdx <- unsafeReadArray (mpInts mem) ridx
                                !elRaw <- unsafeReadArray (mpInts mem) rsrc
                                let !bs = BS.singleton $ case kind of
                                        VecBit -> fromIntegral elRaw .&. 1
                                        VecLogic -> fromIntegral elRaw .&. 0xF
                                    !val = case kind of
                                        VecBit -> VBitVector bs
                                        VecLogic -> VLogicVector bs
                                    !ev =
                                        EventSliceUpdate
                                            rtgt
                                            (VInt actualIdx)
                                            (VInt actualIdx)
                                            (VInt 0)
                                            False
                                            False
                                            val
                                insertEventQueue
                                    (simTime sState + delay)
                                    0
                                    ev
                                    (simEventQueue sState)
                                runStep next mem sState p
            ScheduleVecArrayElem kind elemW _arrLen src0 idx0 target0 delay ->
                let !vl = csVecLayout cs
                    !rsrc = unwrapStaticSlot (resSlot src0)
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !sOff = vecRegWordOff vl rsrc
                    !ewc = vecWordCount kind elemW
                 in Just $ withIndex1 resSlot idx0 $ \ridx mem sState p -> do
                        !elemIdx <- unsafeReadArray (mpInts mem) ridx
                        (!w0, !w1, !restW) <- readVecWordTupleIO (mpVecWords mem) sOff ewc
                        let !ev = EventVecArrayElem rtgt elemIdx kind elemW w0 w1 restW
                        dispatchDelayedEvent delay ev next mem sState p
            ScheduleVecArraySlice kind elemW sw _arrLen src0 idx0 bounds target0 delay ->
                let !vl = csVecLayout cs
                    !rsrcStatic = unwrapStaticSlot (resSlot src0)
                    !rtgt = resolveDriverTarget (unwrapStaticSlot (resSlot target0))
                    !sOff = vecRegWordOff vl rsrcStatic
                    mkEv mem !elemIdx !aStart !slStep =
                        if sw == 0
                            then do
                                !elRaw <- unsafeReadArray (mpInts mem) rsrcStatic
                                let !bByte = case kind of
                                        VecBit -> fromIntegral elRaw .&. 1
                                        VecLogic -> fromIntegral elRaw .&. 0xF
                                return $!
                                    EventVecArraySlice
                                        rtgt
                                        elemIdx
                                        kind
                                        elemW
                                        0
                                        aStart
                                        slStep
                                        bByte
                                        0
                                        0
                                        []
                            else do
                                (!w0, !w1, !restW) <-
                                    readVecWordTupleIO (mpVecWords mem) sOff (vecWordCount kind sw)
                                return $!
                                    EventVecArraySlice
                                        rtgt
                                        elemIdx
                                        kind
                                        elemW
                                        sw
                                        aStart
                                        slStep
                                        0
                                        w0
                                        w1
                                        restW
                 in Just $ case bounds of
                        SliceConst aStart _ isRev ->
                            let !slStep = if isRev then -1 else 1
                             in withIndex1 resSlot idx0 $ \ridx mem sState p -> do
                                    !elemIdx <- unsafeReadArray (mpInts mem) ridx
                                    ev <- mkEv mem elemIdx aStart slStep
                                    dispatchDelayedEvent delay ev next mem sState p
                        SliceDyn sIdx eIdx bIdx arrDw slDw ->
                            withIndices4 resSlot idx0 sIdx eIdx bIdx $ \ridx rs re rb mem sState p -> do
                                !elemIdx <- unsafeReadArray (mpInts mem) ridx
                                (!aStart, !slStep0) <- evalSliceStartStepIO mem rs re rb arrDw slDw
                                let !slStep = if sw == 0 then 1 else slStep0
                                ev <- mkEv mem elemIdx aStart slStep
                                dispatchDelayedEvent delay ev next mem sState p
            _ -> Nothing

-- | Compile signal attribute queries and simulation time reads.
compileSignalAttr
    :: (MemIndex -> SlotRef)
    -> Step
    -> Instr
    -> Maybe Step
compileSignalAttr resSlot !next inst =
    let emitLastDiff :: (MemoryPool -> IOUArray Int Time) -> MemIndex -> MemIndex -> Step
        emitLastDiff arrSel sigIdx dest =
            withIndices2 resSlot sigIdx dest $ \idx rd mem sState p -> do
                t <- unsafeReadArray (arrSel mem) idx
                let !diff = simTime sState - t
                unsafeWriteArray (mpInts mem) rd diff
                unsafeWriteArray (mpTags mem) rd TagTime
                runStep next mem sState p
        emitTimeCheck
            :: (MemoryPool -> IOUArray Int Time) -> MemIndex -> MemIndex -> MemIndex -> Step
        emitTimeCheck arrSel sigIdx timeIdx dest =
            withIndices3 resSlot sigIdx timeIdx dest $ \idx rt rd mem sState p -> do
                tagT <- unsafeReadArray (mpTags mem) rt
                tLimit <-
                    if tagT == TagTime
                        then unsafeReadArray (mpInts mem) rt
                        else do
                            vt <- readMemPool mem rt
                            case vt of
                                VTime t -> return t
                                _ -> return 0
                lastT <- unsafeReadArray (arrSel mem) idx
                let !ok = (simTime sState - lastT) >= tLimit
                unsafeWriteArray (mpInts mem) rd (if ok then 1 else 0)
                unsafeWriteArray (mpTags mem) rd TagBool
                runStep next mem sState p
     in case inst of
            Call (NativeIntrinsic IntrinNow) _ retDest ->
                Just $ withIndex1 resSlot retDest $ \rd mem sState p -> do
                    unsafeWriteArray (mpInts mem) rd (simTime sState)
                    unsafeWriteArray (mpTags mem) rd TagTime
                    runStep next mem sState p
            LoadEvent sigIdx dest ->
                Just $ withIndices2 resSlot sigIdx dest $ \idx rd mem sState p -> do
                    hasEv <- isSignalEventMem mem idx (simDelta sState)
                    unsafeWriteArray (mpInts mem) rd (if hasEv then 1 else 0)
                    unsafeWriteArray (mpTags mem) rd TagBool
                    runStep next mem sState p
            LoadActive sigIdx dest ->
                Just $ withIndices2 resSlot sigIdx dest $ \idx rd mem sState p -> do
                    hasAct <- isSignalActiveMem mem idx (simDelta sState)
                    unsafeWriteArray (mpInts mem) rd (if hasAct then 1 else 0)
                    unsafeWriteArray (mpTags mem) rd TagBool
                    runStep next mem sState p
            LoadLastValue sigIdx dest ->
                Just $ withIndices2 resSlot sigIdx dest $ \idx rd mem sState p -> do
                    tag <- unsafeReadArray (mpLastValTag mem) idx
                    if isScalarTag tag
                        then do
                            val <- unsafeReadArray (mpLastValInt mem) idx
                            unsafeWriteArray (mpTags mem) rd tag
                            unsafeWriteArray (mpInts mem) rd val
                        else do
                            v <- unsafeReadArray (mpLastValCompos mem) idx
                            writeMemPool mem rd v
                    runStep next mem sState p
            LoadLastEvent sigIdx dest -> Just $ emitLastDiff mpLastEvent sigIdx dest
            LoadLastActive sigIdx dest -> Just $ emitLastDiff mpLastActive sigIdx dest
            LoadTransaction sigIdx dest ->
                Just $ withIndices2 resSlot sigIdx dest $ \idx rd mem sState p -> do
                    trans <- unsafeReadArray (mpLastTrans mem) idx
                    unsafeWriteArray (mpInts mem) rd trans
                    unsafeWriteArray (mpTags mem) rd TagEnum
                    runStep next mem sState p
            LoadQuiet sigIdx timeIdx dest -> Just $ emitTimeCheck mpLastActive sigIdx timeIdx dest
            LoadStable sigIdx timeIdx dest -> Just $ emitTimeCheck mpLastEvent sigIdx timeIdx dest
            _ -> Nothing

-- | Compile subprogram calls, returns, assertions, reports, and host calls.
compileCallOrHost
    :: CompiledSubprogs
    -> (MemIndex -> SlotRef)
    -> Int
    -> Step
    -> Instr
    -> Maybe Step
compileCallOrHost cs resSlot !i !next inst = case inst of
    Assert condIdx eMsg sev ->
        Just $ withIndex1 resSlot condIdx $ \rc mem sState p -> do
            condTrue <- isConditionTrueIO mem rc
            if condTrue
                then runStep next mem sState p
                else execAssertFailureStep mem sState p (i + 1) eMsg sev next
    Report eMsg sev ->
        Just $ Step $ \mem sState p ->
            execHostCallStep mem sState p (i + 1) (HostReport eMsg sev) next
    Call (NativeIntrinsic (IntrinTextio op)) actuals retDest ->
        Just $ Step $ \mem sState p ->
            execHostCallStep mem sState p (i + 1) (HostTextio op actuals retDest) next
    Call (NativeIntrinsic (IntrinEnv op)) actuals retDest ->
        Just $ Step $ \mem sState p ->
            execHostCallStep mem sState p (i + 1) (HostEnv op actuals retDest) next
    Call (NativeIntrinsic (IntrinReflection op)) actuals retDest ->
        Just $ Step $ \mem sState p ->
            execHostCallStep mem sState p (i + 1) (HostReflection op actuals retDest) next
    Call (NativeIntrinsic (IntrinForeign spec)) _ _ ->
        Just $ Step $ \_ _ _ ->
            ioError
                $ userError
                $ "VHPIDIRECT foreign call `"
                    ++ T.unpack (fcSymbol spec)
                    ++ "` is currently supported only with --backend c"
    Call target@(UserSubprog (SubprogId sid) subName) actuals retDest ->
        Just $ case lookupPureSubprog cs target of
            Just (targetSub, fBase, cStep) ->
                compilePureSubprogCallStep resSlot next targetSub fBase cStep actuals retDest
            Nothing ->
                let mStaticSub = lookupSubprogCS cs target
                    !returnPC = i + 1
                    execSubCall mem sState p sub = do
                        let !frameOffset = procNextDynMem p
                            !pInfos = subParamInfos sub
                        actualPhysIdxs <-
                            mapM
                                ( \(idx, info, act) -> do
                                    let !actSlot = resSlot act
                                        !vIdx = slotBaseIO p actSlot
                                        !physIdx = frameOffset + idx
                                    if piIsSignal info
                                        then do
                                            resolvedAct <- resolveSlotIO mem p actSlot
                                            unsafeWriteArray (mpInts mem) physIdx resolvedAct
                                            unsafeWriteArray (mpTags mem) physIdx TagInt
                                        else copySlotIO mem vIdx physIdx
                                    return vIdx
                                )
                                (zip3 [0 ..] pInfos actuals)
                        rdest <-
                            if subReturnIdx sub /= 0
                                then resolveSlotIO mem p (resSlot retDest)
                                else return (-1)
                        let !frame =
                                StackFrame
                                    { sfReturnPC = returnPC
                                    , sfReturnDest = rdest
                                    , sfActuals = actualPhysIdxs
                                    , sfFrameOffset = procFrameBase p
                                    , sfSubprogId = subId sub
                                    , sfSubprogName = subName
                                    , sfOldInsts = procInsts p
                                    , sfOldSteps = procSteps p
                                    , sfOldSubprog = procSubprog p
                                    , sfOldSignalParams = procSignalParams p
                                    }
                            !entryStep = subSteps sub ! 0
                            !p' =
                                p
                                    { procInsts = subInsts sub
                                    , procSteps = subSteps sub
                                    , procPC = 0
                                    , procCallStack = frame : procCallStack p
                                    , procFrameBase = frameOffset
                                    , procNextDynMem = frameOffset + subLocalCount sub
                                    , procSubprog = Just subName
                                    }
                        runStep entryStep mem sState p'
                 in Step $ \mem sState p ->
                        case mStaticSub of
                            Just staticSub -> execSubCall mem sState p staticSub
                            Nothing -> do
                                let mSub =
                                        if sid >= 0
                                            then IM.lookup sid (simSubprogs sState)
                                            else Map.lookup subName (simSubprogByName sState)
                                case mSub of
                                    Just sub -> execSubCall mem sState p sub
                                    Nothing ->
                                        error $
                                            "Runtime Error: Subprogram "
                                                ++ T.unpack subName
                                                ++ " not found."
    Return ->
        Just $ Step $ \mem sState p ->
            case procCallStack p of
                (f : fs) -> do
                    let SubprogId sid = sfSubprogId f
                        mSub
                            | sid >= 0 =
                                IM.lookup sid (csAllById cs) <|> IM.lookup sid (simSubprogs sState)
                            | otherwise =
                                Map.lookup (sfSubprogName f) (csAllByName cs)
                                    <|> Map.lookup (sfSubprogName f) (simSubprogByName sState)
                        sub =
                            fromMaybe
                                ( error $
                                    "Runtime Error: Subprogram "
                                        ++ T.unpack (sfSubprogName f)
                                        ++ " not found on return."
                                )
                                mSub
                        !fBase = procFrameBase p
                    forM_ (zip3 [0 ..] (subParamInfos sub) (sfActuals f)) $ \(idx, info, vIdx) ->
                        when (not (piIsSignal info) && (piMode info == ParamOut || piMode info == ParamInOut)) $
                            copySlotIO mem (fBase + idx) vIdx
                    let !retIdx = subReturnIdx sub
                        !retCount = subReturnCount sub
                    when (sfReturnDest f /= -1 && retIdx /= 0) $
                        forM_ [0 .. retCount - 1] $ \k ->
                            copySlotIO mem (fBase + abs retIdx - 1 + k) (sfReturnDest f + k)
                    let !retStep = sfOldSteps f ! sfReturnPC f
                        !p' =
                            p
                                { procInsts = sfOldInsts f
                                , procSteps = sfOldSteps f
                                , procPC = sfReturnPC f
                                , procCallStack = fs
                                , procFrameBase = sfFrameOffset f
                                , procNextDynMem = fBase
                                , procSubprog = sfOldSubprog f
                                , procSignalParams = sfOldSignalParams f
                                }
                    runStep retStep mem sState p'
                [] -> error "Runtime Error: Return instruction executed with empty stack."
    _ -> Nothing

-- | Compile an IR instruction array into 'Step' continuations with explicit signal-parameter indices.
compileStepsWithSigParams
    :: CompiledSubprogs
    -> SignalDriverMap
    -> ProcessID
    -> Maybe MemIndex
    -> IS.IntSet
    -> RegTypeMap
    -> Array Int Instr
    -> Array Int Step
compileStepsWithSigParams cs drivers !pid mFrameBase sigParams typeMap insts = steps
    where
        bnds@(low, high) = bounds insts
        steps = listArray (low, high + 1) (map compileInstr [low .. high] ++ [terminalStep])

        resIdx !k = case mFrameBase of
            Just fb | k < 0 -> fb + abs k - 1
            _ -> k

        resSlot !k = classifySlot resIdx sigParams k
        resolveJump = resolveJumpTarget insts bnds []
        lookupType r = IM.findWithDefault TyGeneric r typeMap
        resolveDriverTarget = resolveStaticDriver drivers pid
        toBlockId = lowerProcessInstToBlock (elems insts)
        !isProcess = isJust mFrameBase

        terminalStep = Step $ \_ s p -> do
            let pt = simProcs s
                procId = procID p
            writeProcessState pt procId ProcTerminated
            writeProcessTable pt procId p
            return s

        compileInstr i =
            let !inst = insts ! i
                !next = steps ! (i + 1)
                unsupportedInst = failUnsupportedStep inst
             in fromMaybe
                    (compilePureStep (csVecLayout cs) resSlot lookupType next unsupportedInst inst)
                    ( compileControlFlow
                        insts
                        bnds
                        steps
                        resolveJump
                        resSlot
                        lookupType
                        toBlockId
                        isProcess
                        i
                        next
                        inst
                        <|> compileSignalSchedule cs resSlot resolveDriverTarget next inst
                        <|> compileSignalAttr resSlot next inst
                        <|> compileCallOrHost cs resSlot i next inst
                    )
