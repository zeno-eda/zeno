{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.Engine
-- Description : Core simulation engine, delta cycles, event loop, and scheduling
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements the main discrete-event simulation engine, event queue
-- dispatching, clock-gating wakeups, process scheduling, and FST/VCD tracing.
module Zeno.Execution.Engine
    ( EventEvalEnv (..)
    , DeltaStepAcc (..)
    , mkEventEvalEnv
    , initialSimState
    , initialSimStateWithDrivers
    , compileSimStateFromLowered
    , runProcess
    , runSimulation
    , initClockGuards
    , evalCombinatorialDAG
    , evalCombinatorialDAGInitial
    , applyEvent
    , processCompactedEvents
    , processNextDelta
    , processEvents
    , mergeSignalEvents
    , updateGuardListenersIO
    , getProcsToWakeWith
    , getProcsToWake
    , recordSignalUpdate
    , applyEventBatchStep
    , runActiveProcesses
    )
where

import Control.Monad (foldM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Array (bounds, elems, listArray, (!))
import Data.Array.IO (IOArray, IOUArray, newArray, readArray, writeArray)
import Data.Array.MArray (getElems)
import Data.Bits (complement, countTrailingZeros, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (find, foldl', nub, sort, transpose)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (forM, mapM)
import Data.Word (Word64, Word8)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO (setByteString, unsafeAtArray, unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR
import Zeno.Execution.AMS (solveAMSOperatingPoint, stepAMSTransient)
import Zeno.Execution.AsciiWave
import Zeno.Execution.Composite
import Zeno.Execution.FST (dumpFST)
import Zeno.Execution.LoweredDesign
    ( LowerConfig (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , buildLoweredDesignFromParts
    , buildSignalFanout
    , defaultLowerConfig
    , emptyLoweredAMS
    , toVMCombDAG
    , toVMProcess
    )
import Zeno.Execution.Monad
import Zeno.Execution.Resolution
import Zeno.Execution.StepCompiler
import Zeno.Execution.TextIO
    ( closeAllFiles
    , openInitialFiles
    )
import Zeno.Execution.Types
import Zeno.Execution.VecOps
    ( vecCopyWordsIO
    , vecEqWordsIO
    , vecStoreSliceInArrIO
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , vecWordCount
    )

-- | Create an initial simulation state from a list of processes
initialSimState
    :: Int
    -> [ProcessG step frame]
    -> Map.Map T.Text (SubprogramG step2)
    -> FileInfoMap
    -> IO SimState
initialSimState memSize processes subprogs fileInfos =
    initialSimStateWithDrivers memSize processes subprogs fileInfos IM.empty

-- | Create an initial simulation state from a list of processes with pre-resolved drivers
initialSimStateWithDrivers
    :: Int
    -> [ProcessG step frame]
    -> Map.Map T.Text (SubprogramG step2)
    -> FileInfoMap
    -> SignalDriverMap
    -> IO SimState
initialSimStateWithDrivers memSize processes subprogs fileInfos drivers = do
    mDagLimitStr <- lookupEnv "ZENO_DAG_LIMIT"
    let cfg =
            defaultLowerConfig
                { lcCombDagLimit = mDagLimitStr >>= readMaybe
                , lcMaxUnboxedVecWidth = 0
                }
        lowered =
            buildLoweredDesignFromParts
                cfg
                memSize
                processes
                subprogs
                fileInfos
                drivers
                []
                emptyLoweredAMS
    compileSimStateFromLowered lowered

-- | Reconstruct the VM startup process from split declarative constants and
-- any remaining dynamic initialization instructions.
buildInitVMProc :: LoweredDesign -> Maybe Process
buildInitVMProc lowered
    | null initVals, null initVecVals, Nothing <- ldInitProcess lowered = Nothing
    | Just lp <- ldInitProcess lowered =
        let vmBase = toVMProcess lp
            instsList = constInsts ++ elems (procInsts vmBase)
         in Just $
                vmBase
                    { procInsts = listArray (0, length instsList - 1) instsList
                    , procBlocks = listArray (0, -1) []
                    }
    | otherwise =
        let initPid
                | any ((== 0) . lpID) (ldProcesses lowered) =
                    maximum (0 : map lpID (ldProcesses lowered)) + 1
                | otherwise = 0
            instsList = constInsts ++ [Wait [] Nothing]
         in Just $
                Process
                    { procID = initPid
                    , procPath = ["initialization"]
                    , procState = ProcRunning
                    , procPC = 0
                    , procInsts = listArray (0, length instsList - 1) instsList
                    , procSteps = listArray (0, -1) []
                    , procBlocks = listArray (0, -1) []
                    , procBlockSteps = listArray (0, -1) []
                    , procCallStack = []
                    , procFrameBase = 0
                    , procNextDynMem = 0
                    , procSubprog = Nothing
                    , procSignalParams = IS.empty
                    , procRegTypes = IM.empty
                    , procRegWidths = IM.empty
                    }
    where
        initVals = ldInitValues lowered
        initVecVals = ldInitVecValues lowered
        vlMap = vlRegs (ldVecLayout lowered)
        vaMap = vlVecArrays (ldVecLayout lowered)
        constInsts =
            [LoadConst v r | (r, v) <- initVals]
                ++ [ mkVecInit r ws
                   | (r, ws) <- initVecVals
                   , Just mkVecInit <-
                        [ case (IM.lookup r vlMap, IM.lookup r vaMap) of
                            (Just info, _) ->
                                Just (\reg words' -> LoadConstVec (vsiKind info) (vsiWidth info) words' reg)
                            (_, Just ainfo) ->
                                Just (\reg words' -> LoadConstVecArray (vaiKind ainfo) (vaiElemWidth ainfo) (vaiArrayLen ainfo) words' reg)
                            _ -> Nothing
                        ]
                   ]

-- | Materialize the Haskell VM 'SimState' from a backend-neutral 'LoweredDesign'.
compileSimStateFromLowered :: LoweredDesign -> IO SimState
compileSimStateFromLowered lowered = do
    let cgi = ldClockGuards lowered
        drivers = ldDrivers lowered
        compiledSubprogs =
            compileSubprogramsFromAnalysisWithVecs
                (ldVecLayout lowered)
                (ldPureSubprograms lowered)
        compiledDag =
            compileCombDAGWithCS compiledSubprogs drivers (toVMCombDAG (ldCombDAG lowered))
        vmSeqProcs =
            maybe id (:) (buildInitVMProc lowered) (map toVMProcess (ldProcesses lowered))
        optProcs = map (translateProcessWithCS compiledSubprogs drivers) vmSeqProcs
        subprogIdMap = csAllById compiledSubprogs
        subprogByName = csAllByName compiledSubprogs
        guardListeners =
            foldl'
                ( \m (ClockGuard clk conds pid) ->
                    foldl'
                        ( \acc (guardSig, _) ->
                            IM.insertWith (++) guardSig [(clk, pid, conds)] acc
                        )
                        m
                        conds
                )
                IM.empty
                (cgiGuards cgi)
        initialClockActive = cgiAlwaysActive cgi
        clockGuardsMap =
            foldl'
                (\m (ClockGuard clk _ pid) -> IM.insertWith IS.union clk (IS.singleton pid) m)
                IM.empty
                (cgiGuards cgi)
        guardSignals = IM.keysSet guardListeners
        fanoutMap = ldCombinedFanout lowered
        fanoutArray = ldSignalFanout lowered
        trackedSigSet = ldTrackedSignals lowered
        hasLoadEvent = ldHasLoadEvent lowered

    procTable <- newProcessTable optProcs
    eventQ <- newEventQueue 4096
    nextDeltaComplexRef <- newIORef []
    assertFailedRef <- newIORef False
    stopRef <- newIORef False
    exitCodeRef <- newIORef Nothing
    assertCountsRef <- newIORef IM.empty
    return $
        SimState
            { simTime = 0
            , simAsciiWave = False
            , simTraceMap = []
            , simDelta = 0
            , simEventQueue = eventQ
            , simNextDeltaComplex = nextDeltaComplexRef
            , simProcs = procTable
            , simCombDAG = compiledDag
            , simReadySet = IS.empty
            , simSensList = IM.empty
            , simSignalFanout = fanoutMap
            , simSignalFanoutArray = fanoutArray
            , simClockGuards = clockGuardsMap
            , simClockActiveProcs = initialClockActive
            , simRisingEdgeProcs = cgiRisingEdge cgi
            , simGuardListeners = guardListeners
            , simGuardSignals = guardSignals
            , simSignalState = IM.empty
            , simSignalActive = IS.empty
            , simSignalEvent = IS.empty
            , simTrackedSignals = trackedSigSet
            , simHasTrackedSignals = not (IS.null trackedSigSet)
            , simHasLoadEvent = hasLoadEvent
            , simMaxFanoutSig = snd (bounds fanoutArray)
            , simTracing = False
            , simDrivers = drivers
            , simNextDynMem = ldTotalMemSize lowered
            , simAssertFailed = assertFailedRef
            , simSubprogs = subprogIdMap
            , simSubprogByName = subprogByName
            , simStop = stopRef
            , simExitCode = exitCodeRef
            , simFileInfos = ldFileInfos lowered
            , simFileHandles = FileHandleMap Map.empty
            , simNextFileHandle = 0
            , simAssertCounts = assertCountsRef
            , simAssertEnabled = IM.fromList [(i, True) | i <- [0 .. 3]]
            , simAssertFormats = IM.fromList [(i, "[{t}] {S}: {r}") | i <- [0 .. 3]]
            , simReadSeverity = 2
            , simAMS = emptyAMSState
            , simTrajectoryRecorders = emptyTrajectoryMap
            }

-- | Notify the discrete-event engine of registers modified by the AMS solver.
notifyAMSChanges :: MemoryPool -> SimState -> [MemIndex] -> IO SimState
notifyAMSChanges _ state [] = return state
notifyAMSChanges mem state changedRegs = do
    forM_ changedRegs $ \r ->
        when (r >= 0) $ pushEventBuffer mem r
    finishEventBatch
        mem
        state
        (simSignalActive state)
        (simSignalState state)
        (simClockActiveProcs state)
        IS.empty

-- | Check whether any non-daemon sequential process is currently waiting on a signal edge.
hasActiveSignalWaiter :: ProcessTable -> IO Bool
hasActiveSignalWaiter pt = do
    allProcs <- getElems (ptArray pt)
    let isTestbenchOrSeq p =
            let insts = elems (procInsts p)
                waits = [w | w@(Wait _ _) <- insts]
                hasTerminalOrTimed =
                    any
                        ( \case
                            Wait [] Nothing -> True
                            Wait _ (Just _) -> True
                            Halt -> True
                            Stop -> True
                            _ -> False
                        )
                        insts
             in procID p > 0 && (length waits > 1 || hasTerminalOrTimed)
    let check [] = return False
        check (p : rest)
            | not (isTestbenchOrSeq p) = check rest
            | otherwise = do
                st <- readProcessState pt (procID p)
                case st of
                    ProcWait sigs Nothing | not (null sigs) -> return True
                    _ -> check rest
    check allProcs

-- | Execute a single process until it waits or halts.
runProcess :: MemoryPool -> SimState -> Process -> IO SimState
runProcess mem state proc = do
    let pt = simProcs state
        pid = procID proc
    p <- readProcessTable pt pid
    bbOrPc <- readProcessPC pt pid
    let !step0 =
            if null (procCallStack p)
                then unsafeAtArray (procBlockSteps p) bbOrPc
                else unsafeAtArray (procSteps p) bbOrPc
    runStep step0 mem state p

-- | Initialize flat unboxed clock domain bitmasks for activity-gated simulation.
setupClockBitmasks :: MemoryPool -> SimState -> IO ()
setupClockBitmasks mem s = do
    let clockGuards = simClockGuards s
        risingEdgeProcs = simRisingEdgeProcs s
        clockSigs = sort (nub (IM.keys clockGuards ++ IM.keys risingEdgeProcs))
    let !maxPid = max 0 (ptMaxPid (simProcs s))
        !wordsPerDomain = (maxPid + 64) `div` 64
    writeIORef (mpWordsPerDomain mem) wordsPerDomain
    let maxSig = simMaxFanoutSig s
        fanoutArr = simSignalFanoutArray s
    forM_ (zip [0 ..] clockSigs) $ \(domainIdx, clk) -> do
        when (clk >= 0) $
            unsafeWriteArray (mpClockDomain mem) clk domainIdx
        let !base = domainIdx * wordsPerDomain
        forM_ [0 .. wordsPerDomain - 1] $ \w -> do
            unsafeWriteArray (mpClockStaticMask mem) (base + w) 0
            unsafeWriteArray (mpClockRisingMask mem) (base + w) 0
            unsafeWriteArray (mpClockActiveMask mem) (base + w) (complement 0)

        let staticPids =
                if clk >= 0 && clk <= maxSig
                    then sfStatic (unsafeAtArray fanoutArr clk)
                    else []
        forM_ staticPids $ \pid -> do
            let !off = base + (pid `unsafeShiftR` 6)
                !mask = 1 `unsafeShiftL` (pid .&. 63)
            curr <- unsafeReadArray (mpClockStaticMask mem) off
            unsafeWriteArray (mpClockStaticMask mem) off (curr .|. mask)

        let risingPids = IM.findWithDefault IS.empty clk risingEdgeProcs
        forM_ (IS.toList risingPids) $ \pid -> do
            let !off = base + (pid `unsafeShiftR` 6)
                !mask = 1 `unsafeShiftL` (pid .&. 63)
            curr <- unsafeReadArray (mpClockRisingMask mem) off
            unsafeWriteArray (mpClockRisingMask mem) off (curr .|. mask)

    let allGuards =
            concatMap
                (\(_guardSig, list) -> [(c, p, conds) | (c, p, conds) <- list])
                (IM.toList (simGuardListeners s))
        uniqueGuards = nub allGuards
    forM_ uniqueGuards $ \(clk, pid, conds) -> do
        active <- isGuardActiveMem mem conds
        domainIdx <- unsafeReadArray (mpClockDomain mem) clk
        when (domainIdx >= 0) $ do
            let !off = domainIdx * wordsPerDomain + (pid `unsafeShiftR` 6)
                !mask = 1 `unsafeShiftL` (pid .&. 63)
            curr <- unsafeReadArray (mpClockActiveMask mem) off
            let !next = if active then curr .|. mask else curr .&. complement mask
            unsafeWriteArray (mpClockActiveMask mem) off next

-- | Initialize clock guards from current memory values
initClockGuards :: MemoryPool -> SimState -> IO SimState
initClockGuards mem s = do
    setupClockBitmasks mem s
    let allGuards =
            concatMap
                (\(_guardSig, list) -> [(clk, pid, conds) | (clk, pid, conds) <- list])
                (IM.toList (simGuardListeners s))
        uniqueGuards = nub allGuards
    activeMap <-
        foldM
            ( \acc (clk, pid, conds) -> do
                active <- isGuardActiveMem mem conds
                if active
                    then return $ IM.insertWith IS.union clk (IS.singleton pid) acc
                    else return acc
            )
            (simClockActiveProcs s)
            uniqueGuards
    return (s{simClockActiveProcs = activeMap})

-- | Main simulation loop
runSimulation :: MemoryPool -> Time -> SimState -> IO SimState
runSimulation mem stopTime state = do
    let FileHandleMap handlesMap = simFileHandles state
        isFirstStep = simTime state == 0 && simDelta state == 0 && Map.null handlesMap
    state' <-
        if isFirstStep then (openInitialFiles mem state >>= initClockGuards mem) else return state

    state''' <-
        if IM.null (simSignalFanout state')
            then do
                allProcs <- getElems (ptArray (simProcs state'))
                let subprogs = IM.elems (simSubprogs state')
                    clockSigs =
                        IS.union
                            (IM.keysSet (simClockGuards state'))
                            (IM.keysSet (simRisingEdgeProcs state'))
                    (fanout, fanoutArr, tracked, hasLoadEv) =
                        buildSignalFanout clockSigs allProcs subprogs
                let !sPrepared =
                        state'
                            { simSignalFanout = fanout
                            , simSignalFanoutArray = fanoutArr
                            , simTrackedSignals = tracked
                            , simHasTrackedSignals = not (IS.null tracked)
                            , simHasLoadEvent = hasLoadEv
                            , simMaxFanoutSig = snd (bounds fanoutArr)
                            }
                setupClockBitmasks mem sPrepared
                return sPrepared
            else do
                setupClockBitmasks mem state'
                return state'

    -- Apply guardrail limits to the TraceMap
    let (traceMapToUse, mWarning) =
            if simAsciiWave state'''
                then limitTraceMap (simTraceMap state''')
                else (simTraceMap state''', Nothing)
        isAscii = simAsciiWave state''' && not (null traceMapToUse)
        colWidths = [staticColWidth i ts | (i, ts) <- zip [0 ..] traceMapToUse]

    lastPrintedRef <- newIORef (Map.empty :: Map.Map MemIndex Value)

    let recordTraj !t =
            let !tMap = unTrajectoryMap (simTrajectoryRecorders state''')
             in unless (IM.null tMap) $ do
                    let !tSec = fromIntegral t * 1.0e-15 :: Double
                    IM.foldlWithKey'
                        ( \acc targetIdx (TrajectoryRef trajRef) -> do
                            acc
                            tag <- unsafeReadArray (mpTags mem) targetIdx
                            val <- case tag of
                                TagReal -> unsafeReadArray (mpReals mem) targetIdx
                                TagInt ->
                                    fromIntegral <$> unsafeReadArray (mpInts mem) targetIdx
                                _ -> unsafeReadArray (mpReals mem) targetIdx
                            modifyIORef' trajRef ((tSec, val) :)
                        )
                        (pure ())
                        tMap

    let onAdvanceTime curTime curDelta newTime = do
            when (isAscii && newTime > curTime) $
                printAsciiRow
                    curTime
                    curDelta
                    mem
                    traceMapToUse
                    colWidths
                    lastPrintedRef
                    False
            when (newTime > curTime) $ recordTraj newTime
        onExit s = do
            when isAscii $
                printAsciiRow
                    (simTime s)
                    (simDelta s)
                    mem
                    traceMapToUse
                    colWidths
                    lastPrintedRef
                    False
            recordTraj (simTime s)

    let mainLoop !s = do
            when (not (IS.null (simReadySet s))) $
                forM_ (IS.toList (simReadySet s)) (wakeProcessTable (simProcs s))
            let !s' = if IS.null (simReadySet s) then s else s{simReadySet = IS.empty}
                pt = simProcs s'
            when (simDelta s' >= 1000) $ do
                cnt <- readIORef (ptReadyCount pt)
                let procsArr = ptArray pt
                    readyQueue = ptReadyQueue pt
                procs <- forM [0 .. cnt - 1] $ \i -> do
                    pid <- readArray readyQueue i
                    p <- readArray procsArr pid
                    return (pid, procPath p)
                error $
                    "[DELTA CYCLE LIMIT EXCEEDED] Infinite delta loop at time="
                        ++ show (simTime s')
                        ++ " delta="
                        ++ show (simDelta s')
                        ++ " readyProcs="
                        ++ show procs
            readyCount <- readIORef (ptReadyCount pt)
            dirtyCount <- readIORef (mpDirtyCount mem)
            stepSimulation s' readyCount dirtyCount

        stepSimulation s' readyCount dirtyCount = do
            stopped <- readSimStop s'
            if stopped || simTime s' >= stopTime
                then do
                    onExit s'
                    return s'
                else
                    if readyCount > 0
                        then do
                            !newState <- runActiveProcesses mem s'
                            mainLoop newState
                        else do
                            complexEvents <- drainNextDeltaComplex s'
                            if dirtyCount > 0 || not (null complexEvents)
                                then do
                                    let !nextDelta = simDelta s' + 1
                                        !stateWithDelta =
                                            s'
                                                { simDelta = nextDelta
                                                , simSignalActive = IS.empty
                                                , simSignalEvent = IS.empty
                                                }
                                    !newState <-
                                        processNextDelta mem stateWithDelta dirtyCount complexEvents
                                    when (simTracing newState || not (null (simTraceMap newState))) $
                                        dumpFST
                                            (simTime s')
                                            nextDelta
                                            mem
                                            (Just (simSignalEvent newState))
                                    mainLoop newState
                                else
                                    if amsActive (simAMS s')
                                        then do
                                            brk <- readIORef (mpBreakPending mem)
                                            if brk /= 0
                                                then do
                                                    writeIORef (mpBreakPending mem) 0
                                                    (sAMS, chg) <- solveAMSOperatingPoint mem s'
                                                    !sNotified <- notifyAMSChanges mem sAMS chg
                                                    newReady <-
                                                        readIORef
                                                            (ptReadyCount (simProcs sNotified))
                                                    newDirty <- readIORef (mpDirtyCount mem)
                                                    hasComplex <- hasNextDeltaComplex sNotified
                                                    if newReady > 0 || newDirty > 0 || hasComplex
                                                        then mainLoop sNotified
                                                        else runAfterBreak sNotified
                                                else runAfterBreak s'
                                        else runAfterBreak s'
            where
                runAfterBreak !sSettled = do
                    popRes <- popMinEventQueue (simEventQueue sSettled)
                    case popRes of
                        EventQueueEmpty -> do
                            if amsActive (simAMS sSettled)
                                && simTime sSettled < stopTime
                                && amsNumAboves (simAMS sSettled) > 0
                                then do
                                    waiting <- hasActiveSignalWaiter (simProcs sSettled)
                                    if waiting
                                        then do
                                            (sOp, _) <- solveAMSOperatingPoint mem sSettled
                                            (sTrans, tDone, chg) <-
                                                stepAMSTransient mem stopTime sOp
                                            onAdvanceTime
                                                (simTime sSettled)
                                                (simDelta sSettled)
                                                tDone
                                            let !sAtDone =
                                                    sTrans
                                                        { simTime = tDone
                                                        , simDelta = 0
                                                        , simSignalActive = IS.empty
                                                        , simSignalEvent = IS.empty
                                                        }
                                            !sNotified <- notifyAMSChanges mem sAtDone chg
                                            readyAfter <-
                                                readIORef (ptReadyCount (simProcs sNotified))
                                            dirtyAfter <- readIORef (mpDirtyCount mem)
                                            if readyAfter > 0 || dirtyAfter > 0 || tDone < stopTime
                                                then mainLoop sNotified
                                                else do
                                                    onExit sNotified
                                                    return sNotified
                                        else do
                                            onExit sSettled
                                            return sSettled
                                else do
                                    onExit sSettled
                                    return sSettled
                        EventPop evTime evDelta events queue'
                            | evTime > stopTime -> do
                                onExit sSettled
                                return sSettled
                            | amsActive (simAMS sSettled) && evTime > simTime sSettled -> do
                                (sOp, _) <- solveAMSOperatingPoint mem sSettled
                                (sTrans, tDone, chg) <- stepAMSTransient mem evTime sOp
                                if tDone < evTime
                                    then do
                                        insertEventsEventQueue
                                            (evTime, evDelta)
                                            (reverse events)
                                            queue'
                                        onAdvanceTime (simTime sSettled) (simDelta sSettled) tDone
                                        let !sAtCross =
                                                sTrans
                                                    { simTime = tDone
                                                    , simDelta = 0
                                                    , simEventQueue = queue'
                                                    , simSignalActive = IS.empty
                                                    , simSignalEvent = IS.empty
                                                    }
                                        !sNotified <- notifyAMSChanges mem sAtCross chg
                                        when (simTracing sNotified || not (null (simTraceMap sNotified))) $
                                            dumpFST tDone 0 mem (Just (simSignalEvent sNotified))
                                        mainLoop sNotified
                                    else do
                                        onAdvanceTime (simTime sSettled) (simDelta sSettled) evTime
                                        forM_ chg $ \r ->
                                            when (r >= 0) $ pushEventBuffer mem r
                                        let !stateWithTime =
                                                sTrans
                                                    { simTime = evTime
                                                    , simDelta = evDelta
                                                    , simEventQueue = queue'
                                                    , simSignalActive = IS.empty
                                                    , simSignalEvent = IS.empty
                                                    }
                                        !newState <-
                                            processCompactedEvents
                                                mem
                                                stateWithTime
                                                (reverse events)
                                        when (simTracing newState || not (null (simTraceMap newState))) $
                                            dumpFST
                                                evTime
                                                evDelta
                                                mem
                                                (Just (simSignalEvent newState))
                                        mainLoop newState
                            | otherwise -> do
                                onAdvanceTime (simTime sSettled) (simDelta sSettled) evTime
                                let !stateWithTime =
                                        sSettled
                                            { simTime = evTime
                                            , simDelta = evDelta
                                            , simEventQueue = queue'
                                            , simSignalActive = IS.empty
                                            , simSignalEvent = IS.empty
                                            }
                                !newState <-
                                    processCompactedEvents mem stateWithTime (reverse events)
                                when (simTracing newState || not (null (simTraceMap newState))) $
                                    dumpFST evTime evDelta mem (Just (simSignalEvent newState))
                                mainLoop newState

    let initPhase !s = do
            when (not (IS.null (simReadySet s))) $
                forM_ (IS.toList (simReadySet s)) (wakeProcessTable (simProcs s))
            let !s' = if IS.null (simReadySet s) then s else s{simReadySet = IS.empty}
            readyCount <- readIORef (ptReadyCount (simProcs s'))
            stepInit s' readyCount

        stepInit s' readyCount = do
            stopped <- readSimStop s'
            if stopped || simTime s' >= stopTime
                then do
                    onExit s'
                    return s'
                else
                    if readyCount > 0
                        then do
                            !newState <- runActiveProcesses mem s'
                            initPhase newState
                        else do
                            !sCurrent <-
                                if dagMaxLevel (simCombDAG s') >= 0
                                    then evalCombinatorialDAGInitial mem (simCombDAG s') s'
                                    else return s'
                            !sWithAMS <-
                                if amsActive (simAMS sCurrent)
                                    then do
                                        writeIORef (mpBreakPending mem) 0
                                        (sAMS, chg) <- solveAMSOperatingPoint mem sCurrent
                                        notifyAMSChanges mem sAMS chg
                                    else return sCurrent
                            mainLoop sWithAMS

    when isAscii $
        printAsciiHeader traceMapToUse colWidths mWarning

    finalState <- initPhase state'''
    closeAllFiles finalState
    return finalState

processEvents :: MemoryPool -> SimState -> [Event] -> IO SimState
processEvents mem state events = processCompactedEvents mem state (reverse events)

{-# INLINE updateGuardListenersIO #-}
-- | Update dynamic clock gating active sets when a guard/enable signal changes value
updateGuardListenersIO :: MemoryPool -> MemIndex -> Value -> SimState -> IO SimState
updateGuardListenersIO mem target newVal s = do
    clockActive' <-
        updateGuardListenersClockActive
            mem
            target
            newVal
            (simGuardListeners s)
            (simClockActiveProcs s)
    return $ s{simClockActiveProcs = clockActive'}

-- | Read-only environment for evaluating a batch of signal events within a delta step.
data EventEvalEnv = EventEvalEnv
    { eeeMem :: !MemoryPool
    , eeeCurrentTime :: !Time
    , eeeDelta :: !Delta
    , eeeGuardListeners :: !GuardListenerMap
    , eeeGuardSignals :: !SignalSet
    , eeeHasTracked :: !Bool
    , eeeTrackedSigs :: !SignalSet
    }

-- | Mutable accumulator state threaded through signal event batch evaluation.
data DeltaStepAcc = DeltaStepAcc
    { dsaActiveSigs :: !SignalSet
    , dsaHistMap :: !SignalHistoryMap
    , dsaClockActive :: !ClockProcessMap
    , dsaWakePids :: !ProcessSet
    }

-- | Construct an 'EventEvalEnv' from a 'MemoryPool' and 'SimState'.
{-# INLINE mkEventEvalEnv #-}
mkEventEvalEnv :: MemoryPool -> SimState -> EventEvalEnv
mkEventEvalEnv mem state =
    EventEvalEnv
        { eeeMem = mem
        , eeeCurrentTime = simTime state
        , eeeDelta = simDelta state
        , eeeGuardListeners = simGuardListeners state
        , eeeGuardSignals = simGuardSignals state
        , eeeHasTracked = simHasTrackedSignals state
        , eeeTrackedSigs = simTrackedSignals state
        }

{-# INLINE getProcsToWakeWith #-}
getProcsToWakeWith :: MemIndex -> ClockProcessMap -> ClockProcessMap -> ProcessSet
getProcsToWakeWith target sensList clockActive =
    maybe staticSens (`IS.union` staticSens) (IM.lookup target clockActive)
    where
        staticSens = IM.findWithDefault IS.empty target sensList

{-# INLINE getProcsToWake #-}
-- | Get processes to wake on a signal event, using active clock sets if it is a clock domain
getProcsToWake :: MemIndex -> SimState -> ProcessSet
getProcsToWake target s = getProcsToWakeWith target (simSensList s) (simClockActiveProcs s)

{-# INLINE recordSignalUpdate #-}

valueToTagVal :: Value -> Word8
valueToTagVal = \case
    VInt _ -> TagInt
    VBool _ -> TagBool
    VReal _ -> TagReal
    VEnum _ -> TagEnum
    VTime _ -> TagTime
    VString _ -> TagString
    VArray _ -> TagArray
    VRecordVal _ -> TagRecord
    VMirrorVal _ -> TagMirror
    VHeapRef _ -> TagHeapRef
    VFile _ -> TagFile
    VLogicVector _ -> TagLogicVector
    VBitVector _ -> TagBitVector
    VBit _ -> TagBit
    VLogic _ -> TagLogic
    _ -> 0

valueToIntVal :: Value -> Int
valueToIntVal = \case
    VInt n -> n
    VBool b -> if b then 1 else 0
    VEnum e -> e
    VTime t -> t
    VBit b -> fromIntegral b
    VLogic l -> fromEnum l
    VHeapRef h -> h
    VFile f -> f
    _ -> 0

recordSignalUpdate
    :: EventEvalEnv
    -> MemIndex
    -> Value
    -> Value
    -> Bool
    -> DeltaStepAcc
    -> IO DeltaStepAcc
recordSignalUpdate env target oldVal _newVal' hasEvent acc
    | hasEvent = do
        pushEventBuffer mem target
        unsafeWriteArray (mpEventDelta mem) target curDelta
        unsafeWriteArray (mpActiveDelta mem) target curDelta
        !clockActive' <-
            if not (IS.member target guardSignals)
                then return clockActive
                else updateGuardListenersClockActiveMem mem target guardListeners clockActive
        when isTracked $ do
            let !oldTag = valueToTagVal oldVal
            if isComposTag oldTag
                then
                    recordSignalEventComposMem
                        mem
                        target
                        currentTime
                        curDelta
                        oldTag
                        oldVal
                else do
                    let !oldValInt = valueToIntVal oldVal
                    recordSignalEventMem
                        mem
                        target
                        currentTime
                        curDelta
                        oldTag
                        oldValInt
        return $!
            acc
                { dsaActiveSigs = activeSigs'
                , dsaHistMap = histMap
                , dsaClockActive = clockActive'
                }
    | otherwise = do
        unsafeWriteArray (mpActiveDelta mem) target curDelta
        when isTracked $
            recordSignalActiveOnlyMem mem target currentTime curDelta
        return $! acc{dsaActiveSigs = activeSigs', dsaHistMap = histMap}
    where
        EventEvalEnv mem currentTime curDelta guardListeners guardSignals hasTracked trackedSigs =
            env
        DeltaStepAcc activeSigs histMap clockActive _ = acc
        isTracked = hasTracked && IS.member target trackedSigs
        !activeSigs' = if isTracked then IS.insert target activeSigs else activeSigs

applyEventBatchStep
    :: EventEvalEnv
    -> DeltaStepAcc
    -> Event
    -> IO DeltaStepAcc
applyEventBatchStep env !acc ev =
    case ev of
        EventSliceUpdate target vS vE vB isArrayDownto isSliceDownto newVal -> do
            oldVal <- readMemPool mem target
            actualArr <- derefMemIO mem oldVal
            actualS <- derefMemIO mem vS
            actualE <- derefMemIO mem vE
            actualB <- derefMemIO mem vB
            actualNewVal <- derefMemIO mem newVal
            case applySliceUpdateVal
                actualArr
                actualS
                actualE
                actualB
                isArrayDownto
                isSliceDownto
                actualNewVal of
                Just newVal' -> do
                    let hasEvent = not (fastEqValues newVal' actualArr)
                    when hasEvent $ writeTargetOrPtr oldVal target newVal'
                    recordSignalUpdate env target oldVal newVal' hasEvent acc
                Nothing -> return acc
        EventArraySliceUpdate target vIdx vS vE vB isArrayDownto isSliceDownto newVal -> do
            oldVal <- readMemPool mem target
            actualArr <- derefMemIO mem oldVal
            actualIdx <- derefMemIO mem vIdx
            actualS <- derefMemIO mem vS
            actualE <- derefMemIO mem vE
            actualB <- derefMemIO mem vB
            actualNewVal <- derefMemIO mem newVal
            case getIntValue actualIdx of
                Just i | idx >= 0 -> do
                    let items = case actualArr of VArray itms -> itms; _ -> []
                        curLen = length items
                        extendedItems
                            | idx >= curLen = items ++ replicate (idx - curLen + 1) VNull
                            | otherwise = items
                        oldElem = fromMaybe VNull (listToMaybe (drop idx extendedItems))
                    case applySliceUpdateVal
                        oldElem
                        actualS
                        actualE
                        actualB
                        isArrayDownto
                        isSliceDownto
                        actualNewVal of
                        Just newElem -> do
                            let hasEvent = not (fastEqValues newElem oldElem)
                            newArr <-
                                if hasEvent
                                    then do
                                        let arr = VArray (updateList idx newElem extendedItems)
                                        writeTargetOrPtr oldVal target arr
                                        return arr
                                    else return actualArr
                            recordSignalUpdate env target oldVal newArr hasEvent acc
                        Nothing -> return acc
                    where
                        idx = fromIntegral i
                _ -> return acc
        EventArrayUpdate target vIdx newVal -> do
            oldVal <- readMemPool mem target
            actualArr <- derefMemIO mem oldVal
            actualIdx <- derefMemIO mem vIdx
            case (actualArr, getIntValue actualIdx) of
                (VBitVector bs, Just i)
                    | idx >= 0 && idx < BS.length bs -> do
                        let oldByte = BS.index bs idx
                            newByte = case newVal of
                                VBit b -> b .&. 1
                                VLogic L_1 -> 1
                                VLogic L_H -> 1
                                VEnum val -> if val == 3 || val == 1 then 1 else 0
                                VInt val -> if val /= 0 then 1 else 0
                                VBool True -> 1
                                VBool False -> 0
                                _ -> 0
                            hasEvent = newByte /= oldByte
                        newVec <-
                            if hasEvent
                                then do
                                    let vec = VBitVector (setByteString idx newByte 0 bs)
                                    writeTargetOrPtr oldVal target vec
                                    return vec
                                else return actualArr
                        recordSignalUpdate env target oldVal newVec hasEvent acc
                    | otherwise -> return acc
                    where
                        idx = fromIntegral i
                (VLogicVector bs, Just i)
                    | idx >= 0 && idx < BS.length bs -> do
                        let oldByte = BS.index bs idx
                            newByte = case newVal of
                                VLogic val -> logic9ToWord8 val
                                VBit b -> if b /= 0 then 3 else 2
                                VEnum val -> fromIntegral val
                                VInt val -> fromIntegral val
                                VBool True -> 3
                                VBool False -> 2
                                _ -> oldByte
                            hasEvent = newByte /= oldByte
                        newVec <-
                            if hasEvent
                                then do
                                    let vec = VLogicVector (setByteString idx newByte 255 bs)
                                    writeTargetOrPtr oldVal target vec
                                    return vec
                                else return actualArr
                        recordSignalUpdate env target oldVal newVec hasEvent acc
                    | otherwise -> return acc
                    where
                        idx = fromIntegral i
                (VString text, Just i)
                    | idx >= 0 && idx < T.length text -> do
                        let oldChar = T.index text idx
                            newChar = case newVal of
                                VEnum val -> toEnum val
                                VInt val -> toEnum val
                                _ -> oldChar
                            hasEvent = newChar /= oldChar
                        newArr <-
                            if hasEvent
                                then case splitAt idx (T.unpack text) of
                                    (before, _ : after) -> do
                                        let arr = VString (T.pack (before ++ [newChar] ++ after))
                                        writeTargetOrPtr oldVal target arr
                                        return arr
                                    _ -> return actualArr
                                else return actualArr
                        recordSignalUpdate env target oldVal newArr hasEvent acc
                    | otherwise -> return acc
                    where
                        idx = fromIntegral i
                (_, Just i)
                    | idx >= 0 -> do
                        let items = case actualArr of VArray itms -> itms; _ -> []
                            calcMerged oldElem val = case (oldElem, val) of
                                (VRecordVal _, VRecordVal _) -> mergeValues oldElem val
                                (VLogicVector _oldBs, VLogicVector newBs)
                                    | BS.elem 255 newBs -> mergeValues oldElem val
                                    | otherwise -> val
                                (VArray _, VArray _)
                                    | hasUnassigned val -> mergeValues oldElem val
                                    | otherwise -> val
                                _ -> val
                            getAndModify :: Int -> Value -> [Value] -> (Bool, [Value])
                            getAndModify 0 val (x : xs) =
                                let mergedVal = calcMerged x val
                                 in (mergedVal /= x, forceValue mergedVal : xs)
                            getAndModify i' val (x : xs) =
                                let (hasEv, rest) = getAndModify (i' - 1) val xs
                                 in (hasEv, x : rest)
                            getAndModify 0 val [] =
                                (val /= VNull, [forceValue val])
                            getAndModify i' val [] =
                                let (hasEv, rest) = getAndModify (i' - 1) val []
                                 in (hasEv, VNull : rest)
                            (hasEvent, newItems) = getAndModify idx newVal items
                        newArr <-
                            if hasEvent
                                then do
                                    let arr = VArray newItems
                                    writeTargetOrPtr oldVal target arr
                                    return arr
                                else return actualArr
                        recordSignalUpdate env target oldVal newArr hasEvent acc
                    | otherwise -> return acc
                    where
                        idx :: Int
                        idx = i
                _ -> return acc
        EventVecArrayElem target elemIdx kind _elemW w0 w1 restW -> do
            !arrOff <- unsafeReadArray (mpVecWordOff mem) target
            !arrLen <- unsafeReadArray (mpVecArrLen mem) target
            if arrOff >= 0 && elemIdx >= 0 && elemIdx < arrLen
                then do
                    !ewc <- unsafeReadArray (mpVecElemWords mem) target
                    let !eOff = arrOff + elemIdx * ewc
                        !vWords = mpVecWords mem
                        !isTracked = eeeHasTracked env && IS.member target (eeeTrackedSigs env)
                        !activeSigs' =
                            if isTracked
                                then IS.insert target (dsaActiveSigs acc)
                                else dsaActiveSigs acc
                        !currentTime = eeeCurrentTime env
                        !curDelta = eeeDelta env
                        checkChanged :: IO Bool
                        checkChanged = case ewc of
                            1 -> do
                                !cur0 <- unsafeReadArray vWords eOff
                                return $! cur0 /= w0
                            2 -> do
                                !cur0 <- unsafeReadArray vWords eOff
                                !cur1 <- unsafeReadArray vWords (eOff + 1)
                                return $! cur0 /= w0 || cur1 /= w1
                            _ -> do
                                let cmpLoop :: Int -> [Word64] -> IO Bool
                                    cmpLoop !_ [] = return False
                                    cmpLoop !k (w : ws) = do
                                        !cw <- unsafeReadArray vWords (eOff + k)
                                        if cw /= w then return True else cmpLoop (k + 1) ws
                                cmpLoop 0 (w0 : w1 : restW)
                    hasEv <- checkChanged
                    if hasEv
                        then do
                            when isTracked $ do
                                !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                when (lOff >= 0) $ do
                                    !totW <- unsafeReadArray (mpVecWordCnt mem) target
                                    vecCopyWordsIO vWords arrOff (mpLastVecWords mem) lOff totW
                                let !vTag = case kind of
                                        VecBit -> TagVecArrayBit
                                        VecLogic -> TagVecArrayLogic
                                recordSignalEventMem mem target currentTime curDelta vTag 0
                            case ewc of
                                1 -> unsafeWriteArray vWords eOff w0
                                2 -> do
                                    unsafeWriteArray vWords eOff w0
                                    unsafeWriteArray vWords (eOff + 1) w1
                                _ -> do
                                    let wrLoop :: Int -> [Word64] -> IO ()
                                        wrLoop !_ [] = return ()
                                        wrLoop !k (w : ws) =
                                            unsafeWriteArray vWords (eOff + k) w
                                                >> wrLoop (k + 1) ws
                                    wrLoop 0 (w0 : w1 : restW)
                            pushEventBuffer mem target
                            unsafeWriteArray (mpEventDelta mem) target curDelta
                            unsafeWriteArray (mpActiveDelta mem) target curDelta
                            !clockActive' <-
                                if not (IS.member target (eeeGuardSignals env))
                                    then return (dsaClockActive acc)
                                    else
                                        updateGuardListenersClockActiveMem
                                            mem
                                            target
                                            (eeeGuardListeners env)
                                            (dsaClockActive acc)
                            return $!
                                acc{dsaActiveSigs = activeSigs', dsaClockActive = clockActive'}
                        else do
                            unsafeWriteArray (mpActiveDelta mem) target curDelta
                            when isTracked $
                                recordSignalActiveOnlyMem mem target currentTime curDelta
                            return $! acc{dsaActiveSigs = activeSigs'}
                else return acc
        EventVecArraySlice target elemIdx kind elemW sw aStart slStep scalarB slW0 slW1 slRest -> do
            !arrOff <- unsafeReadArray (mpVecWordOff mem) target
            !arrLen <- unsafeReadArray (mpVecArrLen mem) target
            if arrOff >= 0 && elemIdx >= 0 && elemIdx < arrLen
                then do
                    !ewc <- unsafeReadArray (mpVecElemWords mem) target
                    let !eOff = arrOff + elemIdx * ewc
                        !vWords = mpVecWords mem
                        !isTracked = eeeHasTracked env && IS.member target (eeeTrackedSigs env)
                        !activeSigs' =
                            if isTracked
                                then IS.insert target (dsaActiveSigs acc)
                                else dsaActiveSigs acc
                        !currentTime = eeeCurrentTime env
                        !curDelta = eeeDelta env
                        applySliceWrite :: IO ()
                        applySliceWrite
                            | sw == 0 = do
                                let !tMask =
                                        if elemW `mod` (if kind == VecBit then 64 else 16) == 0
                                            then complement 0
                                            else
                                                let !s =
                                                        if kind == VecBit
                                                            then elemW `mod` 64
                                                            else (elemW `mod` 16) * 4
                                                 in (1 `unsafeShiftL` s) - 1
                                when (aStart >= 0 && aStart < elemW) $ do
                                    let !wIdx = case kind of
                                            VecBit -> aStart `unsafeShiftR` 6
                                            VecLogic -> aStart `unsafeShiftR` 4
                                        !bSh = case kind of
                                            VecBit -> aStart .&. 63
                                            VecLogic -> (aStart .&. 15) `unsafeShiftL` 2
                                        !eMask = case kind of VecBit -> 1 :: Word64; VecLogic -> 0xF
                                    !curW <- unsafeReadArray vWords (eOff + wIdx)
                                    let !newW =
                                            (curW .&. complement (eMask `unsafeShiftL` bSh))
                                                .|. ( (fromIntegral scalarB .&. eMask)
                                                        `unsafeShiftL` bSh
                                                    )
                                        !finW = if wIdx == ewc - 1 then newW .&. tMask else newW
                                    unsafeWriteArray vWords (eOff + wIdx) finW
                            | otherwise = do
                                let !sEwc = vecWordCount kind sw
                                tmpArr <-
                                    if sEwc <= 64
                                        then return (mpVecSliceScratch mem)
                                        else newArray (0, max 0 (sEwc - 1)) 0
                                unsafeWriteArray tmpArr 0 slW0
                                when (sEwc >= 2) $ unsafeWriteArray tmpArr 1 slW1
                                when (sEwc > 2) $
                                    let writeRest :: Int -> [Word64] -> IO ()
                                        writeRest !_ [] = return ()
                                        writeRest !k (w : ws) =
                                            unsafeWriteArray tmpArr k w >> writeRest (k + 1) ws
                                     in writeRest 2 slRest
                                vecStoreSliceInArrIO
                                    tmpArr
                                    vWords
                                    kind
                                    elemW
                                    sw
                                    eOff
                                    0
                                    aStart
                                    slStep
                        finishSliceEv :: Bool -> IO () -> IO DeltaStepAcc
                        finishSliceEv !hasEv restoreOldLast =
                            if hasEv
                                then do
                                    when isTracked $ do
                                        !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                        when (lOff >= 0) $ do
                                            !totW <- unsafeReadArray (mpVecWordCnt mem) target
                                            vecCopyWordsIO
                                                vWords
                                                arrOff
                                                (mpLastVecWords mem)
                                                lOff
                                                totW
                                            restoreOldLast
                                        let !vTag = case kind of
                                                VecBit -> TagVecArrayBit
                                                VecLogic -> TagVecArrayLogic
                                        recordSignalEventMem mem target currentTime curDelta vTag 0
                                    pushEventBuffer mem target
                                    unsafeWriteArray (mpEventDelta mem) target curDelta
                                    unsafeWriteArray (mpActiveDelta mem) target curDelta
                                    !clockActive' <-
                                        if not (IS.member target (eeeGuardSignals env))
                                            then return (dsaClockActive acc)
                                            else
                                                updateGuardListenersClockActiveMem
                                                    mem
                                                    target
                                                    (eeeGuardListeners env)
                                                    (dsaClockActive acc)
                                    return $!
                                        acc
                                            { dsaActiveSigs = activeSigs'
                                            , dsaClockActive = clockActive'
                                            }
                                else do
                                    unsafeWriteArray (mpActiveDelta mem) target curDelta
                                    when isTracked $
                                        recordSignalActiveOnlyMem mem target currentTime curDelta
                                    return $! acc{dsaActiveSigs = activeSigs'}
                    case ewc of
                        1 -> do
                            !old0 <- unsafeReadArray vWords eOff
                            applySliceWrite
                            !new0 <- unsafeReadArray vWords eOff
                            finishSliceEv (new0 /= old0) $ do
                                !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                unsafeWriteArray (mpLastVecWords mem) (lOff + elemIdx) old0
                        2 -> do
                            !old0 <- unsafeReadArray vWords eOff
                            !old1 <- unsafeReadArray vWords (eOff + 1)
                            applySliceWrite
                            !new0 <- unsafeReadArray vWords eOff
                            !new1 <- unsafeReadArray vWords (eOff + 1)
                            finishSliceEv (new0 /= old0 || new1 /= old1) $ do
                                !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                let !dst = lOff + elemIdx * 2
                                unsafeWriteArray (mpLastVecWords mem) dst old0
                                unsafeWriteArray (mpLastVecWords mem) (dst + 1) old1
                        _ -> do
                            oldBuf <-
                                if ewc <= 64
                                    then return (mpVecOldScratch mem)
                                    else newArray (0, max 0 (ewc - 1)) 0
                            vecCopyWordsIO vWords eOff oldBuf 0 ewc
                            applySliceWrite
                            same <- vecEqWordsIO vWords eOff oldBuf 0 ewc
                            finishSliceEv (not same) $ do
                                !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                vecCopyWordsIO
                                    oldBuf
                                    0
                                    (mpLastVecWords mem)
                                    (lOff + elemIdx * ewc)
                                    ewc
                else return acc
        EventSignalUpdate target newVal ->
            applySingleSignalUpdate env target newVal acc
        EventProcessWakeup pid ->
            return $! acc{dsaWakePids = IS.insert pid (dsaWakePids acc)}
    where
        mem = eeeMem env
        writeTargetOrPtr _ target val = writeMemPool mem target val

{-# INLINE applySingleSignalUpdate #-}
applySingleSignalUpdate
    :: EventEvalEnv
    -> MemIndex
    -> Value
    -> DeltaStepAcc
    -> IO DeltaStepAcc
applySingleSignalUpdate env target newVal !acc = do
    let mem = eeeMem env
    oldVal <- readMemPool mem target
    if oldVal == newVal
        then recordSignalUpdate env target oldVal oldVal False acc
        else do
            let mergedVal = case (oldVal, newVal) of
                    (VRecordVal oldMap, VRecordVal newMap)
                        | IM.size newMap == IM.size oldMap && not (hasUnassigned newVal) -> newVal
                        | otherwise -> mergeValues oldVal newVal
                    (VLogicVector _oldBs, VLogicVector newBs)
                        | BS.elem 255 newBs -> mergeValues oldVal newVal
                        | otherwise -> newVal
                    (VArray oldItems, VArray newItems)
                        | not (hasUnassigned newVal) && length oldItems == length newItems -> newVal
                        | hasUnassigned newVal -> mergeValues oldVal newVal
                        | otherwise -> newVal
                    (VLogicVector _, VArray _) -> mergeValues oldVal newVal
                    (VArray _, VLogicVector _) -> mergeValues oldVal newVal
                    (_, VNull) -> oldVal
                    _ -> newVal
                hasEvent = mergedVal /= oldVal
                !newVal' = forceValue mergedVal
            when hasEvent $ writeMemPool mem target newVal'
            recordSignalUpdate env target oldVal newVal' hasEvent acc

{-# INLINE applySingleSignalUpdateFast #-}
applySingleSignalUpdateFast
    :: EventEvalEnv
    -> MemIndex
    -> Value
    -> SignalHistoryMap
    -> ClockProcessMap
    -> IO (Bool, SignalHistoryMap, ClockProcessMap)
applySingleSignalUpdateFast env target newVal !histMap !clockActive = do
    oldTag <- unsafeReadArray (mpTags mem) target
    case newVal of
        VLogic l | oldTag == TagLogic || oldTag == TagEnum -> updateScalarInt (fromEnum l)
        VBit b | oldTag == TagBit || oldTag == TagEnum -> updateScalarInt (fromIntegral b)
        VBool b | oldTag == TagBool || oldTag == TagEnum -> updateScalarInt (if b then 1 else 0)
        VEnum e | oldTag == TagEnum || oldTag == TagLogic -> updateScalarInt e
        VInt n | oldTag == TagInt -> updateScalarInt n
        VLogicVector newBs | oldTag == TagLogicVector -> do
            oldVal <- unsafeReadArray (mpCompos mem) target
            case oldVal of
                VLogicVector oldBs
                    | oldBs == newBs -> do
                        when isTracked $ recordSignalActiveOnlyMem mem target currentTime curDelta
                        return (False, histMap, clockActive)
                    | not (BS.elem 255 newBs) -> do
                        unsafeWriteArray (mpCompos mem) target newVal
                        when isTracked $
                            recordSignalEventComposMem mem target currentTime curDelta oldTag oldVal
                        recordFast
                    | otherwise -> genericFallback
                _ -> genericFallback
        VBitVector newBs | oldTag == TagBitVector -> do
            oldVal <- unsafeReadArray (mpCompos mem) target
            case oldVal of
                VBitVector oldBs
                    | oldBs == newBs -> do
                        when isTracked $ recordSignalActiveOnlyMem mem target currentTime curDelta
                        return (False, histMap, clockActive)
                    | otherwise -> do
                        unsafeWriteArray (mpCompos mem) target newVal
                        when isTracked $
                            recordSignalEventComposMem mem target currentTime curDelta oldTag oldVal
                        recordFast
                _ -> genericFallback
        VRecordVal newMap | oldTag == TagRecord -> do
            oldVal <- unsafeReadArray (mpCompos mem) target
            case oldVal of
                VRecordVal oldMap
                    | oldMap == newMap -> do
                        when isTracked $ recordSignalActiveOnlyMem mem target currentTime curDelta
                        return (False, histMap, clockActive)
                    | IM.size newMap == IM.size oldMap && not (hasUnassigned newVal) -> do
                        unsafeWriteArray (mpCompos mem) target newVal
                        when isTracked $
                            recordSignalEventComposMem mem target currentTime curDelta oldTag oldVal
                        recordFast
                    | otherwise -> genericFallback
                _ -> genericFallback
        VArray newItems | oldTag == TagArray -> do
            oldVal <- unsafeReadArray (mpCompos mem) target
            case oldVal of
                VArray oldItems
                    | oldItems == newItems -> do
                        when isTracked $ recordSignalActiveOnlyMem mem target currentTime curDelta
                        return (False, histMap, clockActive)
                    | not (hasUnassigned newVal) && length oldItems == length newItems -> do
                        unsafeWriteArray (mpCompos mem) target newVal
                        when isTracked $
                            recordSignalEventComposMem mem target currentTime curDelta oldTag oldVal
                        recordFast
                    | otherwise -> genericFallback
                _ -> genericFallback
        _ -> genericFallback
    where
        EventEvalEnv mem currentTime curDelta guardListeners guardSignals hasTracked trackedSigs =
            env
        isTracked = hasTracked && IS.member target trackedSigs

        {-# INLINE updateScalarInt #-}
        updateScalarInt !newInt = do
            oldInt <- unsafeReadArray (mpInts mem) target
            oldTag' <- unsafeReadArray (mpTags mem) target
            if oldInt == newInt
                then do
                    unsafeWriteArray (mpActiveDelta mem) target curDelta
                    when isTracked $
                        recordSignalActiveOnlyMem mem target currentTime curDelta
                    return (False, histMap, clockActive)
                else do
                    unsafeWriteArray (mpInts mem) target newInt
                    unsafeWriteArray (mpEventDelta mem) target curDelta
                    unsafeWriteArray (mpActiveDelta mem) target curDelta
                    when isTracked $
                        recordSignalEventMem mem target currentTime curDelta oldTag' oldInt
                    recordFast

        {-# INLINE recordFast #-}
        recordFast = do
            pushEventBuffer mem target
            unsafeWriteArray (mpEventDelta mem) target curDelta
            unsafeWriteArray (mpActiveDelta mem) target curDelta
            !clockActive' <-
                if not (IS.member target guardSignals)
                    then return clockActive
                    else updateGuardListenersClockActiveMem mem target guardListeners clockActive
            return (True, histMap, clockActive')

        genericFallback = do
            oldVal <- readMemPool mem target
            oldTag' <- unsafeReadArray (mpTags mem) target
            oldInt' <- unsafeReadArray (mpInts mem) target
            if oldVal == newVal
                then do
                    unsafeWriteArray (mpActiveDelta mem) target curDelta
                    when isTracked $
                        recordSignalActiveOnlyMem mem target currentTime curDelta
                    return (False, histMap, clockActive)
                else do
                    let mergedVal = case (oldVal, newVal) of
                            (VRecordVal oldMap, VRecordVal newMap)
                                | IM.size newMap == IM.size oldMap && not (hasUnassigned newVal) ->
                                    newVal
                                | otherwise -> mergeValues oldVal newVal
                            (VLogicVector _oldBs, VLogicVector newBs)
                                | BS.elem 255 newBs -> mergeValues oldVal newVal
                                | otherwise -> newVal
                            (VArray oldItems, VArray newItems)
                                | not (hasUnassigned newVal) && length oldItems == length newItems ->
                                    newVal
                                | hasUnassigned newVal -> mergeValues oldVal newVal
                                | otherwise -> newVal
                            (VLogicVector _, VArray _) -> mergeValues oldVal newVal
                            (VArray _, VLogicVector _) -> mergeValues oldVal newVal
                            (_, VNull) -> oldVal
                            _ -> newVal
                        hasEvent = mergedVal /= oldVal
                        !newVal' = forceValue mergedVal
                    when hasEvent $ do
                        writeMemPool mem target newVal'
                        pushEventBuffer mem target
                        unsafeWriteArray (mpEventDelta mem) target curDelta
                        unsafeWriteArray (mpActiveDelta mem) target curDelta
                    !clockActive' <-
                        if not hasEvent || not (IS.member target guardSignals)
                            then return clockActive
                            else
                                updateGuardListenersClockActiveMem
                                    mem
                                    target
                                    guardListeners
                                    clockActive
                    when isTracked $ do
                        if hasEvent
                            then do
                                if isComposTag oldTag'
                                    then
                                        recordSignalEventComposMem
                                            mem
                                            target
                                            currentTime
                                            curDelta
                                            oldTag'
                                            oldVal
                                    else
                                        recordSignalEventMem
                                            mem
                                            target
                                            currentTime
                                            curDelta
                                            oldTag'
                                            oldInt'
                            else recordSignalActiveOnlyMem mem target currentTime curDelta
                    return (hasEvent, histMap, clockActive')

-- | Handle a signal value change for a combinatorial DAG node output without boxing unless tracked.
{-# INLINE recordCombTargetChange #-}
recordCombTargetChange
    :: MemoryPool
    -> MemIndex
    -> Word8
    -> Int
    -> Value
    -> SimState
    -> IM.IntMap SignalHistory
    -> IM.IntMap IS.IntSet
    -> IS.IntSet
    -> IO (IM.IntMap SignalHistory, IM.IntMap IS.IntSet, IS.IntSet)
recordCombTargetChange
    mem
    !target
    !oldTag
    !oldInt
    oldValLazy
    !sState
    !histMap
    !clockActive
    !activeSigs = do
        pushEventBuffer mem target
        unsafeWriteArray (mpEventDelta mem) target (simDelta sState)
        unsafeWriteArray (mpActiveDelta mem) target (simDelta sState)
        !clockActive' <-
            if not (IS.member target (simGuardSignals sState))
                then return clockActive
                else
                    updateGuardListenersClockActiveMem
                        mem
                        target
                        (simGuardListeners sState)
                        clockActive
        if simHasTrackedSignals sState && IS.member target (simTrackedSignals sState)
            then do
                if isComposTag oldTag
                    then
                        recordSignalEventComposMem
                            mem
                            target
                            (simTime sState)
                            (simDelta sState)
                            oldTag
                            oldValLazy
                    else
                        recordSignalEventMem
                            mem
                            target
                            (simTime sState)
                            (simDelta sState)
                            oldTag
                            oldInt
                return (histMap, clockActive', IS.insert target activeSigs)
            else return (histMap, clockActive', activeSigs)

-- | Direct zero-delta execution of a combinatorial DAG node in memory.
{-# INLINE evalCombNodeDirect #-}
evalCombNodeDirect
    :: MemoryPool
    -> CombNode
    -> SimState
    -> IM.IntMap SignalHistory
    -> IM.IntMap IS.IntSet
    -> IS.IntSet
    -> IO (Bool, SimState, IM.IntMap SignalHistory, IM.IntMap IS.IntSet, IS.IntSet)
evalCombNodeDirect mem !node !sState !histMap !clockActive !activeSigs = do
    let !target = nodeTarget node
    if target >= 0
        then do
            oldTag <- unsafeReadArray (mpTags mem) target
            let isScalar = oldTag == 14 || oldTag == 13 || oldTag == 1 || oldTag == 2 || oldTag == 4
            if isScalar
                then do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    runCombStep (nodeCombStep node) mem
                    newTag <- unsafeReadArray (mpTags mem) target
                    newInt <- unsafeReadArray (mpInts mem) target
                    if oldTag == newTag && oldInt == newInt
                        then return (False, sState, histMap, clockActive, activeSigs)
                        else do
                            (!hist', !clk', !act') <-
                                recordCombTargetChange
                                    mem
                                    target
                                    oldTag
                                    oldInt
                                    VNull
                                    sState
                                    histMap
                                    clockActive
                                    activeSigs
                            return (True, sState, hist', clk', act')
                else
                    if oldTag == TagVecBit
                        || oldTag == TagVecLogic
                        || oldTag == TagVecArrayBit
                        || oldTag == TagVecArrayLogic
                        then do
                            !wOff <- unsafeReadArray (mpVecWordOff mem) target
                            if wOff >= 0
                                then do
                                    !nW <- unsafeReadArray (mpVecWordCnt mem) target
                                    let !vWords = mpVecWords mem
                                    case nW of
                                        1 -> do
                                            !old0 <- unsafeReadArray vWords wOff
                                            runCombStep (nodeCombStep node) mem
                                            !new0 <- unsafeReadArray vWords wOff
                                            if old0 == new0
                                                then
                                                    return
                                                        ( False
                                                        , sState
                                                        , histMap
                                                        , clockActive
                                                        , activeSigs
                                                        )
                                                else do
                                                    !lOff <-
                                                        unsafeReadArray (mpVecLastOff mem) target
                                                    when (lOff >= 0) $
                                                        unsafeWriteArray
                                                            (mpLastVecWords mem)
                                                            lOff
                                                            old0
                                                    (!hist', !clk', !act') <-
                                                        recordCombTargetChange
                                                            mem
                                                            target
                                                            oldTag
                                                            0
                                                            VNull
                                                            sState
                                                            histMap
                                                            clockActive
                                                            activeSigs
                                                    return (True, sState, hist', clk', act')
                                        2 -> do
                                            !old0 <- unsafeReadArray vWords wOff
                                            !old1 <- unsafeReadArray vWords (wOff + 1)
                                            runCombStep (nodeCombStep node) mem
                                            !new0 <- unsafeReadArray vWords wOff
                                            !new1 <- unsafeReadArray vWords (wOff + 1)
                                            if old0 == new0 && old1 == new1
                                                then
                                                    return
                                                        ( False
                                                        , sState
                                                        , histMap
                                                        , clockActive
                                                        , activeSigs
                                                        )
                                                else do
                                                    !lOff <-
                                                        unsafeReadArray (mpVecLastOff mem) target
                                                    when (lOff >= 0) $ do
                                                        unsafeWriteArray
                                                            (mpLastVecWords mem)
                                                            lOff
                                                            old0
                                                        unsafeWriteArray
                                                            (mpLastVecWords mem)
                                                            (lOff + 1)
                                                            old1
                                                    (!hist', !clk', !act') <-
                                                        recordCombTargetChange
                                                            mem
                                                            target
                                                            oldTag
                                                            0
                                                            VNull
                                                            sState
                                                            histMap
                                                            clockActive
                                                            activeSigs
                                                    return (True, sState, hist', clk', act')
                                        _ -> do
                                            !cOff <- unsafeReadArray (mpVecCombOldOff mem) target
                                            if cOff >= 0
                                                then do
                                                    vecCopyWordsIO
                                                        vWords
                                                        wOff
                                                        (mpCombOldVecWords mem)
                                                        cOff
                                                        nW
                                                    runCombStep (nodeCombStep node) mem
                                                    same <-
                                                        vecEqWordsIO
                                                            vWords
                                                            wOff
                                                            (mpCombOldVecWords mem)
                                                            cOff
                                                            nW
                                                    if same
                                                        then
                                                            return
                                                                ( False
                                                                , sState
                                                                , histMap
                                                                , clockActive
                                                                , activeSigs
                                                                )
                                                        else do
                                                            !lOff <-
                                                                unsafeReadArray
                                                                    (mpVecLastOff mem)
                                                                    target
                                                            when (lOff >= 0) $
                                                                vecCopyWordsIO
                                                                    (mpCombOldVecWords mem)
                                                                    cOff
                                                                    (mpLastVecWords mem)
                                                                    lOff
                                                                    nW
                                                            (!hist', !clk', !act') <-
                                                                recordCombTargetChange
                                                                    mem
                                                                    target
                                                                    oldTag
                                                                    0
                                                                    VNull
                                                                    sState
                                                                    histMap
                                                                    clockActive
                                                                    activeSigs
                                                            return (True, sState, hist', clk', act')
                                                else do
                                                    runCombStep (nodeCombStep node) mem
                                                    return
                                                        ( False
                                                        , sState
                                                        , histMap
                                                        , clockActive
                                                        , activeSigs
                                                        )
                                else do
                                    runCombStep (nodeCombStep node) mem
                                    return (False, sState, histMap, clockActive, activeSigs)
                        else
                            if oldTag == 12
                                || oldTag == 15
                                || oldTag == 8
                                || oldTag == 7
                                || oldTag == 6
                                then do
                                    oldVal <- unsafeReadArray (mpCompos mem) target
                                    runCombStep (nodeCombStep node) mem
                                    newTag <- unsafeReadArray (mpTags mem) target
                                    newVal <-
                                        if newTag == oldTag
                                            then unsafeReadArray (mpCompos mem) target
                                            else readMemPool mem target
                                    if fastEqValues oldVal newVal
                                        then
                                            return (False, sState, histMap, clockActive, activeSigs)
                                        else do
                                            (!hist', !clk', !act') <-
                                                recordCombTargetChange
                                                    mem
                                                    target
                                                    oldTag
                                                    0
                                                    oldVal
                                                    sState
                                                    histMap
                                                    clockActive
                                                    activeSigs
                                            return (True, sState, hist', clk', act')
                                else do
                                    oldVal <- readMemPool mem target
                                    runCombStep (nodeCombStep node) mem
                                    newVal <- readMemPool mem target
                                    if fastEqValues oldVal newVal
                                        then
                                            return (False, sState, histMap, clockActive, activeSigs)
                                        else do
                                            (!hist', !clk', !act') <-
                                                recordCombTargetChange
                                                    mem
                                                    target
                                                    oldTag
                                                    0
                                                    oldVal
                                                    sState
                                                    histMap
                                                    clockActive
                                                    activeSigs
                                            return (True, sState, hist', clk', act')
        else do
            let targets = nodeTargets node
                !oldTagsArr = mpCombOldTags mem
                !oldIntsArr = mpCombOldInts mem
                !oldValsArr = mpCombOldVals mem
                saveTargets :: [MemIndex] -> IO ()
                saveTargets [] = return ()
                saveTargets (tgt : rest) = do
                    oldTag <- unsafeReadArray (mpTags mem) tgt
                    unsafeWriteArray oldTagsArr tgt oldTag
                    let isScalar =
                            oldTag == 14
                                || oldTag == 13
                                || oldTag == 1
                                || oldTag == 2
                                || oldTag == 4
                    if isScalar
                        then do
                            oldInt <- unsafeReadArray (mpInts mem) tgt
                            unsafeWriteArray oldIntsArr tgt oldInt
                        else
                            if oldTag == TagVecBit
                                || oldTag == TagVecLogic
                                || oldTag == TagVecArrayBit
                                || oldTag == TagVecArrayLogic
                                then do
                                    !wOff <- unsafeReadArray (mpVecWordOff mem) tgt
                                    !cOff <- unsafeReadArray (mpVecCombOldOff mem) tgt
                                    when (wOff >= 0 && cOff >= 0) $ do
                                        !nW <- unsafeReadArray (mpVecWordCnt mem) tgt
                                        vecCopyWordsIO
                                            (mpVecWords mem)
                                            wOff
                                            (mpCombOldVecWords mem)
                                            cOff
                                            nW
                                else
                                    if oldTag == 12
                                        || oldTag == 15
                                        || oldTag == 8
                                        || oldTag == 7
                                        || oldTag == 6
                                        then do
                                            oldVal <- unsafeReadArray (mpCompos mem) tgt
                                            unsafeWriteArray oldValsArr tgt oldVal
                                        else do
                                            oldVal <- readMemPool mem tgt
                                            unsafeWriteArray oldValsArr tgt oldVal
                    saveTargets rest
                checkTargets
                    :: [MemIndex]
                    -> Bool
                    -> IM.IntMap SignalHistory
                    -> IM.IntMap IS.IntSet
                    -> IS.IntSet
                    -> IO (Bool, SimState, IM.IntMap SignalHistory, IM.IntMap IS.IntSet, IS.IntSet)
                checkTargets [] !anyChg !hAcc !cAcc !aAcc =
                    return (anyChg, sState, hAcc, cAcc, aAcc)
                checkTargets (tgt : rest) !anyChg !hAcc !cAcc !aAcc = do
                    oldTag <- unsafeReadArray oldTagsArr tgt
                    let isScalar =
                            oldTag == 14
                                || oldTag == 13
                                || oldTag == 1
                                || oldTag == 2
                                || oldTag == 4
                    if isScalar
                        then do
                            oldInt <- unsafeReadArray oldIntsArr tgt
                            newTag <- unsafeReadArray (mpTags mem) tgt
                            newInt <- unsafeReadArray (mpInts mem) tgt
                            if oldTag == newTag && oldInt == newInt
                                then checkTargets rest anyChg hAcc cAcc aAcc
                                else do
                                    (!h', !c', !a') <-
                                        recordCombTargetChange
                                            mem
                                            tgt
                                            oldTag
                                            oldInt
                                            VNull
                                            sState
                                            hAcc
                                            cAcc
                                            aAcc
                                    checkTargets rest True h' c' a'
                        else
                            if oldTag == TagVecBit
                                || oldTag == TagVecLogic
                                || oldTag == TagVecArrayBit
                                || oldTag == TagVecArrayLogic
                                then do
                                    !wOff <- unsafeReadArray (mpVecWordOff mem) tgt
                                    !cOff <- unsafeReadArray (mpVecCombOldOff mem) tgt
                                    if wOff >= 0 && cOff >= 0
                                        then do
                                            !nW <- unsafeReadArray (mpVecWordCnt mem) tgt
                                            same <-
                                                vecEqWordsIO
                                                    (mpVecWords mem)
                                                    wOff
                                                    (mpCombOldVecWords mem)
                                                    cOff
                                                    nW
                                            if same
                                                then checkTargets rest anyChg hAcc cAcc aAcc
                                                else do
                                                    !lOff <- unsafeReadArray (mpVecLastOff mem) tgt
                                                    when (lOff >= 0) $
                                                        vecCopyWordsIO
                                                            (mpCombOldVecWords mem)
                                                            cOff
                                                            (mpLastVecWords mem)
                                                            lOff
                                                            nW
                                                    (!h', !c', !a') <-
                                                        recordCombTargetChange
                                                            mem
                                                            tgt
                                                            oldTag
                                                            0
                                                            VNull
                                                            sState
                                                            hAcc
                                                            cAcc
                                                            aAcc
                                                    checkTargets rest True h' c' a'
                                        else checkTargets rest anyChg hAcc cAcc aAcc
                                else do
                                    oldVal <- unsafeReadArray oldValsArr tgt
                                    newTag <- unsafeReadArray (mpTags mem) tgt
                                    newVal <-
                                        if newTag == 12
                                            || newTag == 15
                                            || newTag == 8
                                            || newTag == 7
                                            || newTag == 6
                                            then unsafeReadArray (mpCompos mem) tgt
                                            else readMemPool mem tgt
                                    if oldVal == newVal
                                        then checkTargets rest anyChg hAcc cAcc aAcc
                                        else do
                                            (!h', !c', !a') <-
                                                recordCombTargetChange
                                                    mem
                                                    tgt
                                                    oldTag
                                                    0
                                                    oldVal
                                                    sState
                                                    hAcc
                                                    cAcc
                                                    aAcc
                                            checkTargets rest True h' c' a'
            saveTargets targets
            runCombStep (nodeCombStep node) mem
            checkTargets targets False histMap clockActive activeSigs

-- | Evaluate a Combinatorial DAG with levelized selective dirty evaluation.
{-# INLINE evalCombinatorialDAG #-}
evalCombinatorialDAG
    :: MemoryPool
    -> CombinatorialDAG
    -> Int
    -> SimState
    -> IM.IntMap SignalHistory
    -> IM.IntMap IS.IntSet
    -> IS.IntSet
    -> IO (SimState, IM.IntMap SignalHistory, IM.IntMap IS.IntSet, IS.IntSet)
evalCombinatorialDAG mem dag !evCount0 s0 hist0 clk0 act0
    | dagMaxLevel dag < 0 || evCount0 <= 0 = return (s0, hist0, clk0, act0)
    | otherwise = do
        let !maxLvl = dagMaxLevel dag
            !maxSig = dagMaxSig dag
            !sigDepsArr = dagSignalDepsArray dag
            !nodeArr = dagNodes dag
            !nodeDirty = mpCombNodeDirty mem
            !lvlCount = mpCombLevelCount mem
            !lvlQueue = mpCombLevelQueue mem

            {-# INLINE enqueueDirtyNode #-}
            enqueueDirtyNode :: Int -> Int -> IO ()
            enqueueDirtyNode !nid !lvl = do
                cnt <- unsafeReadArray lvlCount lvl
                unsafeWriteArray lvlQueue ((lvl `unsafeShiftL` 11) + cnt) nid
                unsafeWriteArray lvlCount lvl (cnt + 1)

        -- Step 1: Scan changed signals in mpEventBuffer [0 .. evCount0 - 1] and mark initial dirty nodes
        let markInputs :: Int -> Int -> IO Int
            markInputs !i !minLvl
                | i >= evCount0 = return minLvl
                | otherwise = do
                    sig <- unsafeReadArray (mpEventBuffer mem) i
                    minLvl' <-
                        if sig >= 0 && sig <= maxSig
                            then do
                                let !deps = unsafeAtArray sigDepsArr sig
                                    markDeps :: [Int] -> Int -> IO Int
                                    markDeps [] !curMin = return curMin
                                    markDeps (nid : rest) !curMin = do
                                        flg <- unsafeReadArray nodeDirty nid
                                        if flg == 0
                                            then do
                                                unsafeWriteArray nodeDirty nid 1
                                                let !node = unsafeAtArray nodeArr nid
                                                    !lvl = nodeLevel node
                                                if lvl >= 0 && lvl <= maxLvl
                                                    then do
                                                        enqueueDirtyNode nid lvl
                                                        markDeps rest (min curMin lvl)
                                                    else markDeps rest curMin
                                            else markDeps rest curMin
                                markDeps deps minLvl
                            else return minLvl
                    markInputs (i + 1) minLvl'

        minDirtyLvl <- markInputs 0 (maxLvl + 1)
        if minDirtyLvl > maxLvl
            then return (s0, hist0, clk0, act0)
            else do
                -- Step 2: Iterate through levels from minDirtyLvl to maxLvl visiting only queued dirty nodes
                let loopLevel
                        :: Int
                        -> SimState
                        -> IM.IntMap SignalHistory
                        -> IM.IntMap IS.IntSet
                        -> IS.IntSet
                        -> IO (SimState, IM.IntMap SignalHistory, IM.IntMap IS.IntSet, IS.IntSet)
                    loopLevel !lvl !st !h !c !a
                        | lvl > maxLvl = return (st, h, c, a)
                        | otherwise = do
                            cnt <- unsafeReadArray lvlCount lvl
                            if cnt == 0
                                then loopLevel (lvl + 1) st h c a
                                else do
                                    unsafeWriteArray lvlCount lvl 0
                                    let !baseIdx = lvl `unsafeShiftL` 11
                                        evalDirtyNodes
                                            :: Int
                                            -> SimState
                                            -> IM.IntMap SignalHistory
                                            -> IM.IntMap IS.IntSet
                                            -> IS.IntSet
                                            -> IO
                                                ( SimState
                                                , IM.IntMap SignalHistory
                                                , IM.IntMap IS.IntSet
                                                , IS.IntSet
                                                )
                                        evalDirtyNodes !idx !stAcc !hAcc !cAcc !aAcc
                                            | idx >= cnt = return (stAcc, hAcc, cAcc, aAcc)
                                            | otherwise = do
                                                nid <- unsafeReadArray lvlQueue (baseIdx + idx)
                                                unsafeWriteArray nodeDirty nid 0
                                                let !node = unsafeAtArray nodeArr nid
                                                    !tgt = nodeTarget node
                                                    markSuccs :: [Int] -> IO ()
                                                    markSuccs [] = return ()
                                                    markSuccs (succNid : rest) = do
                                                        sFlg <- unsafeReadArray nodeDirty succNid
                                                        if sFlg == 0
                                                            then do
                                                                unsafeWriteArray nodeDirty succNid 1
                                                                let !succNode =
                                                                        unsafeAtArray
                                                                            nodeArr
                                                                            succNid
                                                                    !succLvl = nodeLevel succNode
                                                                when (succLvl >= 0 && succLvl <= maxLvl) $
                                                                    enqueueDirtyNode succNid succLvl
                                                                markSuccs rest
                                                            else markSuccs rest
                                                if tgt >= 0
                                                    then do
                                                        (!changed, !stNew, !hNew, !cNew, !aNew) <-
                                                            evalCombNodeDirect
                                                                mem
                                                                node
                                                                stAcc
                                                                hAcc
                                                                cAcc
                                                                aAcc
                                                        when (changed && tgt <= maxSig) $ do
                                                            let !succs =
                                                                    unsafeAtArray sigDepsArr tgt
                                                            markSuccs succs
                                                        evalDirtyNodes
                                                            (idx + 1)
                                                            stNew
                                                            hNew
                                                            cNew
                                                            aNew
                                                    else do
                                                        evCntBefore <- readIORef (mpEventCount mem)
                                                        (!changed, !stNew, !hNew, !cNew, !aNew) <-
                                                            evalCombNodeDirect
                                                                mem
                                                                node
                                                                stAcc
                                                                hAcc
                                                                cAcc
                                                                aAcc
                                                        evCntAfter <- readIORef (mpEventCount mem)
                                                        when (changed || evCntAfter > evCntBefore) $ do
                                                            let markEvBuffer :: Int -> IO ()
                                                                markEvBuffer !k
                                                                    | k >= evCntAfter = return ()
                                                                    | otherwise = do
                                                                        t <-
                                                                            unsafeReadArray
                                                                                (mpEventBuffer mem)
                                                                                k
                                                                        when (t >= 0 && t <= maxSig) $ do
                                                                            let !succs =
                                                                                    unsafeAtArray
                                                                                        sigDepsArr
                                                                                        t
                                                                            markSuccs succs
                                                                        markEvBuffer (k + 1)
                                                            markEvBuffer evCntBefore
                                                        evalDirtyNodes
                                                            (idx + 1)
                                                            stNew
                                                            hNew
                                                            cNew
                                                            aNew

                                    (!st', !h', !c', !a') <- evalDirtyNodes 0 st h c a
                                    loopLevel (lvl + 1) st' h' c' a'

                loopLevel minDirtyLvl s0 hist0 clk0 act0

-- | Evaluate all nodes in the combinatorial DAG once during simulation initialization.
evalCombinatorialDAGInitial :: MemoryPool -> CombinatorialDAG -> SimState -> IO SimState
evalCombinatorialDAGInitial mem dag s0
    | dagMaxLevel dag < 0 = return s0
    | otherwise = do
        let nodes = dagNodes dag
            order = dagOrder dag
            hist0 = simSignalState s0
            clk0 = simClockActiveProcs s0
            act0 = simSignalActive s0

        (!s', !hist', !clk', !act') <-
            foldM
                ( \(!st, !h, !c, !a) nid -> do
                    let node = nodes ! nid
                    (!_changed, !st', !h', !c', !a') <- evalCombNodeDirect mem node st h c a
                    return (st', h', c', a')
                )
                (s0, hist0, clk0, act0)
                order

        evCount <- readIORef (mpEventCount mem)
        if evCount > 0
            then finishEventBatch mem s' act' hist' clk' IS.empty
            else
                return $!
                    s'
                        { simSignalState = hist'
                        , simClockActiveProcs = clk'
                        , simSignalActive = act'
                        }

-- | Finish a batch of events by waking processes sensitive to changed signals
-- or timed wait expirations.
finishEventBatch
    :: MemoryPool
    -> SimState
    -> IS.IntSet
    -> IM.IntMap SignalHistory
    -> IM.IntMap IS.IntSet
    -> IS.IntSet
    -> IO SimState
finishEventBatch mem state !activeSigs !histMap !clockActive !wakePids = do
    let pt = simProcs state
    -- 1. Timed wait wakeups
    when (not (IS.null wakePids)) $
        forM_ (IS.toList wakePids) $ \pid -> do
            st <- readProcessState pt pid
            case st of
                ProcWait _ (Just expireTime)
                    | expireTime <= simTime state ->
                        wakeProcessTable pt pid
                _ -> return ()

    -- 1b. Evaluate Combinatorial DAG if there are active wire events
    evCount0 <- readIORef (mpEventCount mem)
    (!state', !histMap', !clockActive', !activeSigs') <-
        if evCount0 > 0 && dagMaxLevel (simCombDAG state) >= 0
            then
                evalCombinatorialDAG
                    mem
                    (simCombDAG state)
                    evCount0
                    state
                    histMap
                    clockActive
                    activeSigs
            else return (state, histMap, clockActive, activeSigs)

    -- 2. Signal event wakeups using static fanout and process wait state
    evCount <- readIORef (mpEventCount mem)
    eventSigs <-
        if evCount == 0
            then return IS.empty
            else do
                writeIORef (mpEventCount mem) 0
                let maxFanoutSig = simMaxFanoutSig state'
                    fanoutArr = simSignalFanoutArray state'
                    getFanout target =
                        if target >= 0 && target <= maxFanoutSig
                            then unsafeAtArray fanoutArr target
                            else SignalFanout [] [] False
                    needEventSet =
                        simTracing state'
                            || not (null (simTraceMap state'))
                    wakeLoop !i !evAcc
                        | i >= evCount = return evAcc
                        | otherwise = do
                            target <- unsafeReadArray (mpEventBuffer mem) i
                            unsafeWriteArray (mpEventFlags mem) target 0
                            unsafeWriteArray (mpEventDelta mem) target (simDelta state')
                            unsafeWriteArray (mpActiveDelta mem) target (simDelta state')
                            let !evAcc' = if needEventSet then IS.insert target evAcc else evAcc
                                !(SignalFanout staticCandidates dynamicCandidates _) =
                                    getFanout target
                            unless (null staticCandidates && null dynamicCandidates) $ do
                                domain <-
                                    if target >= 0
                                        then unsafeReadArray (mpClockDomain mem) target
                                        else return (-1)
                                if domain >= 0
                                    then do
                                        wordsPerDomain <- readIORef (mpWordsPerDomain mem)
                                        let !base = domain * wordsPerDomain
                                        isHigh <- isConditionTrueIO mem target
                                        let scanWords !w
                                                | w >= wordsPerDomain = return ()
                                                | otherwise = do
                                                    let !offset = base + w
                                                    staticWord <-
                                                        unsafeReadArray
                                                            (mpClockStaticMask mem)
                                                            offset
                                                    if staticWord == 0
                                                        then scanWords (w + 1)
                                                        else do
                                                            activeWord <-
                                                                unsafeReadArray
                                                                    (mpClockActiveMask mem)
                                                                    offset
                                                            risingWord <-
                                                                unsafeReadArray
                                                                    (mpClockRisingMask mem)
                                                                    offset
                                                            let !allowedWord =
                                                                    if isHigh
                                                                        then activeWord
                                                                        else
                                                                            activeWord
                                                                                .&. complement
                                                                                    risingWord
                                                                !wakeWord =
                                                                    staticWord .&. allowedWord
                                                            let wakeBits !bits
                                                                    | bits == 0 = return ()
                                                                    | otherwise = do
                                                                        let !ctz =
                                                                                countTrailingZeros
                                                                                    bits
                                                                            !pid =
                                                                                (w `unsafeShiftL` 6)
                                                                                    + ctz
                                                                        wakeProcessTable pt pid
                                                                        wakeBits
                                                                            (bits .&. (bits - 1))
                                                            when (wakeWord /= 0) $
                                                                wakeBits wakeWord
                                                            scanWords (w + 1)
                                        scanWords 0
                                        unless (null dynamicCandidates) $
                                            forM_ dynamicCandidates $ \pid -> do
                                                flg <- unsafeReadArray (ptReadyFlag pt) pid
                                                when (flg == 0) $ do
                                                    let !w = pid `unsafeShiftR` 6
                                                        !bit = pid .&. 63
                                                        !offset = base + w
                                                    activeWord <-
                                                        unsafeReadArray
                                                            (mpClockActiveMask mem)
                                                            offset
                                                    risingWord <-
                                                        unsafeReadArray
                                                            (mpClockRisingMask mem)
                                                            offset
                                                    let !allowed =
                                                            (activeWord .&. (1 `unsafeShiftL` bit))
                                                                /= 0
                                                                && ( isHigh
                                                                        || ( risingWord
                                                                                .&. ( 1
                                                                                        `unsafeShiftL` bit
                                                                                    )
                                                                           )
                                                                            == 0
                                                                   )
                                                    when allowed $ do
                                                        st <- readProcessState pt pid
                                                        case st of
                                                            ProcWait sigs _
                                                                | target `elem` sigs ->
                                                                    wakeProcessTable pt pid
                                                            _ -> return ()
                                    else do
                                        unless (null staticCandidates) $
                                            forM_ staticCandidates (wakeProcessTable pt)
                                        unless (null dynamicCandidates) $
                                            forM_ dynamicCandidates $ \pid -> do
                                                flg <- unsafeReadArray (ptReadyFlag pt) pid
                                                when (flg == 0) $ do
                                                    st <- readProcessState pt pid
                                                    case st of
                                                        ProcWait sigs _
                                                            | target `elem` sigs ->
                                                                wakeProcessTable pt pid
                                                        _ -> return ()
                            wakeLoop (i + 1) evAcc'
                wakeLoop 0 IS.empty

    let !finalState =
            state'
                { simSignalState = histMap'
                , simSignalActive = activeSigs'
                , simSignalEvent = eventSigs
                , simClockActiveProcs = clockActive'
                , simReadySet = IS.empty
                }
    return finalState

-- | Process next-delta updates from the flat mutable buffer and any complex events.
processNextDelta :: MemoryPool -> SimState -> Int -> [Event] -> IO SimState
processNextDelta mem state !dirtyCount complexEvents = do
    writeIORef (mpDirtyCount mem) 0
    let !env = mkEventEvalEnv mem state
        drainBuffer !i !activeSigs !histMap !clockActive
            | i >= dirtyCount = return (activeSigs, histMap, clockActive)
            | otherwise = do
                target <- unsafeReadArray (mpDirtyQueue mem) i
                pending <- unsafeReadArray (mpHasPending mem) target
                unsafeWriteArray (mpHasPending mem) target 0
                let isTracked =
                        simHasTrackedSignals state && IS.member target (simTrackedSignals state)
                if pending == 1
                    then do
                        newTag <- unsafeReadArray (mpNextTags mem) target
                        newInt <- unsafeReadArray (mpNextInts mem) target
                        oldTag <- unsafeReadArray (mpTags mem) target
                        oldInt <- unsafeReadArray (mpInts mem) target
                        if oldTag == newTag && oldInt == newInt
                            then do
                                unsafeWriteArray (mpActiveDelta mem) target (simDelta state)
                                when isTracked $
                                    recordSignalActiveOnlyMem
                                        mem
                                        target
                                        (simTime state)
                                        (simDelta state)
                                drainBuffer (i + 1) activeSigs histMap clockActive
                            else do
                                unsafeWriteArray (mpTags mem) target newTag
                                unsafeWriteArray (mpInts mem) target newInt
                                pushEventBuffer mem target
                                unsafeWriteArray (mpEventDelta mem) target (simDelta state)
                                unsafeWriteArray (mpActiveDelta mem) target (simDelta state)
                                when isTracked $
                                    recordSignalEventMem
                                        mem
                                        target
                                        (simTime state)
                                        (simDelta state)
                                        oldTag
                                        oldInt
                                !clockActive' <-
                                    if not (IS.member target (simGuardSignals state))
                                        then return clockActive
                                        else
                                            updateGuardListenersClockActiveMem
                                                mem
                                                target
                                                (simGuardListeners state)
                                                clockActive
                                let !activeSigs' =
                                        if isTracked
                                            then IS.insert target activeSigs
                                            else activeSigs
                                drainBuffer (i + 1) activeSigs' histMap clockActive'
                    else
                        if pending == 3
                            then do
                                !wOff <- unsafeReadArray (mpVecWordOff mem) target
                                !nOff <- unsafeReadArray (mpVecNextOff mem) target
                                if wOff >= 0 && nOff >= 0
                                    then do
                                        !nW <- unsafeReadArray (mpVecWordCnt mem) target
                                        same <-
                                            if nW == 1
                                                then do
                                                    !a0 <- unsafeReadArray (mpVecWords mem) wOff
                                                    !b0 <- unsafeReadArray (mpNextVecWords mem) nOff
                                                    return $! a0 == b0
                                                else
                                                    vecEqWordsIO
                                                        (mpVecWords mem)
                                                        wOff
                                                        (mpNextVecWords mem)
                                                        nOff
                                                        nW
                                        if same
                                            then do
                                                unsafeWriteArray
                                                    (mpActiveDelta mem)
                                                    target
                                                    (simDelta state)
                                                when isTracked $
                                                    recordSignalActiveOnlyMem
                                                        mem
                                                        target
                                                        (simTime state)
                                                        (simDelta state)
                                                drainBuffer (i + 1) activeSigs histMap clockActive
                                            else do
                                                !lOff <- unsafeReadArray (mpVecLastOff mem) target
                                                when (lOff >= 0) $
                                                    vecCopyWordsIO
                                                        (mpVecWords mem)
                                                        wOff
                                                        (mpLastVecWords mem)
                                                        lOff
                                                        nW
                                                if nW == 1
                                                    then do
                                                        !b0 <-
                                                            unsafeReadArray
                                                                (mpNextVecWords mem)
                                                                nOff
                                                        unsafeWriteArray (mpVecWords mem) wOff b0
                                                    else
                                                        vecCopyWordsIO
                                                            (mpNextVecWords mem)
                                                            nOff
                                                            (mpVecWords mem)
                                                            wOff
                                                            nW
                                                pushEventBuffer mem target
                                                unsafeWriteArray
                                                    (mpEventDelta mem)
                                                    target
                                                    (simDelta state)
                                                unsafeWriteArray
                                                    (mpActiveDelta mem)
                                                    target
                                                    (simDelta state)
                                                when isTracked $ do
                                                    !vTag <- unsafeReadArray (mpTags mem) target
                                                    recordSignalEventMem
                                                        mem
                                                        target
                                                        (simTime state)
                                                        (simDelta state)
                                                        vTag
                                                        0
                                                !clockActive' <-
                                                    if not
                                                        (IS.member target (simGuardSignals state))
                                                        then return clockActive
                                                        else
                                                            updateGuardListenersClockActiveMem
                                                                mem
                                                                target
                                                                (simGuardListeners state)
                                                                clockActive
                                                let !activeSigs' =
                                                        if isTracked
                                                            then IS.insert target activeSigs
                                                            else activeSigs
                                                drainBuffer (i + 1) activeSigs' histMap clockActive'
                                    else drainBuffer (i + 1) activeSigs histMap clockActive
                            else do
                                v <- unsafeReadArray (mpNextVals mem) target
                                unsafeWriteArray (mpNextVals mem) target VNull
                                (!_hasEvent, !histMap', !clockActive') <-
                                    applySingleSignalUpdateFast env target v histMap clockActive
                                let !activeSigs'
                                        | isTracked = IS.insert target activeSigs
                                        | otherwise = activeSigs
                                drainBuffer (i + 1) activeSigs' histMap' clockActive'

    (!actBuffer, !histBuffer, !clkBuffer) <-
        drainBuffer 0 IS.empty (simSignalState state) (simClockActiveProcs state)

    let !initAcc = DeltaStepAcc actBuffer histBuffer clkBuffer IS.empty
    DeltaStepAcc activeSigs histMap clockActive wakePids <-
        if null complexEvents
            then return initAcc
            else foldM (applyEventBatchStep env) initAcc complexEvents

    finishEventBatch mem state activeSigs histMap clockActive wakePids

-- | Process a batch of compacted events in a single pass, updating memory, history,
-- active/event sets, dynamic clock gating, and waking sensitive processes.
processCompactedEvents :: MemoryPool -> SimState -> [Event] -> IO SimState
processCompactedEvents mem state events = do
    let !env = mkEventEvalEnv mem state
        !initAcc = DeltaStepAcc IS.empty (simSignalState state) (simClockActiveProcs state) IS.empty
    DeltaStepAcc activeSigs histMap clockActive wakePids <-
        foldM (applyEventBatchStep env) initAcc events
    finishEventBatch mem state activeSigs histMap clockActive wakePids

-- | Apply a single event to simulation state (used in testing and single-event updates)
applyEvent :: MemoryPool -> (SimState, IS.IntSet) -> Event -> IO (SimState, IS.IntSet)
applyEvent mem (state, pids) ev = do
    let pt = simProcs state
    forM_ (IS.toList pids) (wakeProcessTable pt)
    state' <- processCompactedEvents mem state [ev]
    cnt <- readIORef (ptReadyCount pt)
    readyPids <- mapM (readArray (ptReadyQueue pt)) [0 .. cnt - 1]
    return (state', IS.fromList readyPids)

-- | In-place insertion sort on the unboxed process ready queue.
-- Optimized with early exit for pre-sorted sequences.
sortReadyQueue :: IOUArray Int ProcessID -> Int -> IO ()
sortReadyQueue !queue !cnt = insertionSort 1
    where
        insertionSort :: Int -> IO ()
        insertionSort !j
            | j >= cnt = return ()
            | otherwise = do
                key <- unsafeReadArray queue j
                prev0 <- unsafeReadArray queue (j - 1)
                if prev0 <= key
                    then insertionSort (j + 1)
                    else do
                        let shift :: Int -> IO ()
                            shift !k
                                | k < 0 = unsafeWriteArray queue 0 key
                                | otherwise = do
                                    prev <- unsafeReadArray queue k
                                    if prev > key
                                        then do
                                            unsafeWriteArray queue (k + 1) prev
                                            shift (k - 1)
                                        else unsafeWriteArray queue (k + 1) key
                        unsafeWriteArray queue j prev0
                        shift (j - 2)
                        insertionSort (j + 1)

runActiveProcesses :: MemoryPool -> SimState -> IO SimState
runActiveProcesses mem state = do
    let pt = simProcs state
    cnt <- readIORef (ptReadyCount pt)
    writeIORef (ptReadyCount pt) 0
    let procsArr = ptArray pt
        readyQueue = ptReadyQueue pt
        readyFlag = ptReadyFlag pt
        pcArr = ptPC pt
    when (cnt > 1) $ do
        sortReadyQueue readyQueue cnt
    let drain !i !s
            | i >= cnt = do
                when (not (IS.null (simReadySet s))) $ do
                    forM_ (IS.toList (simReadySet s)) (wakeProcessTable pt)
                return (if IS.null (simReadySet s) then s else s{simReadySet = IS.empty})
            | otherwise = do
                pid <- unsafeReadArray readyQueue i
                unsafeWriteArray readyFlag pid 0
                p <- unsafeReadArray procsArr pid
                bbOrPc <- unsafeReadArray pcArr pid
                let !step0 =
                        if null (procCallStack p)
                            then unsafeAtArray (procBlockSteps p) bbOrPc
                            else unsafeAtArray (procSteps p) bbOrPc
                !s' <- runStep step0 mem s p
                drain (i + 1) s'
    sFinal <- drain 0 state
    evCount <- readIORef (mpEventCount mem)
    if evCount > 0
        then
            finishEventBatch
                mem
                sFinal
                (simSignalActive sFinal)
                (simSignalState sFinal)
                (simClockActiveProcs sFinal)
                IS.empty
        else return sFinal
