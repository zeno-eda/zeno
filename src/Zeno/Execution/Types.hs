{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.Types
-- Description : Execution/VM state types and events for the simulator
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the types representing simulator state, processes,
-- instructions, memory, events, and stack frames for execution.
module Zeno.Execution.Types
    ( FileHandleMap (..)
    , Event (..)
    , Step (..)
    , dummyStep
    , CombStep (..)
    , dummyCombStep
    , dummyProcess
    , dummySimState
    , TimedHeap (..)
    , newTimedHeap
    , newEventQueue
    , insertTimedHeapScalar
    , insertTimedHeapWakeup
    , insertTimedHeapBoxed
    , valFromTagInt
    , EventQueue (..)
    , EventPop (..)
    , emptyEventQueue
    , insertEventQueue
    , popMinEventQueue
    , lookupEventQueue
    , insertEventsEventQueue
    , ProcessState (..)
    , BBTerminator (..)
    , BasicBlock (..)
    , StackFrame (..)
    , ParamInfo (..)
    , ProcessG (..)
    , Process
    , IRProcess
    , ProcessTable (..)
    , newProcessTable
    , emptyProcessTable
    , readProcessTable
    , writeProcessTable
    , readProcessState
    , writeProcessState
    , readProcessPC
    , writeProcessPC
    , wakeProcessTable
    , isProcessReady
    , resetProcessTableReady
    , getProcessList
    , SubprogramG (..)
    , Subprogram
    , IRSubprogram
    , SignalHistory (..)
    , SignalFanout (..)
    , CombNodeG (..)
    , CombNode
    , IRCombNode
    , CombinatorialDAGG (..)
    , CombinatorialDAG
    , IRCombinatorialDAG
    , emptyCombinatorialDAG
    , AMSZtfRuntime (..)
    , AMSUnknowns (..)
    , AMSWorkBuffers (..)
    , AMSAttributes (..)
    , AMSState (..)
    , emptyAMSState
    , amsNumAlg
    , amsAlgRegs
    , amsNumDiff
    , amsDiffQuantRegs
    , amsDiffDotRegs
    , amsCommittedQ
    , amsCommittedDot
    , amsStageQ
    , amsStageDot
    , amsPrevQ
    , amsPrevDot
    , amsWorkActive
    , amsWorkX
    , amsWorkF
    , amsWorkFPert
    , amsWorkDx
    , amsWorkJac
    , amsWorkSysA
    , amsWorkSysB
    , amsNumIntegs
    , amsIntegSrcRegs
    , amsIntegDestRegs
    , amsIntegState
    , amsNumSlews
    , amsSlewRegs
    , amsSlewState
    , amsNumRamps
    , amsRampRegs
    , amsRampState
    , amsNumDelays
    , amsDelayRegs
    , amsDelayMeta
    , amsDelayTimes
    , amsDelayVals
    , amsNumAboves
    , amsAboveRegs
    , amsAbovePrev
    , amsNumLimits
    , amsLimitRegs
    , amsZtfs
    , SimState (..)
    , readSimStop
    , setSimStop
    , readSimExitCode
    , setSimExitCode
    , readSimAssertFailed
    , setSimAssertFailed
    , readSimAssertCounts
    , recordAssertCount
    , clearSimAssertState
    , pushNextDeltaComplex
    , drainNextDeltaComplex
    , hasNextDeltaComplex
    , TrajectoryRef (..)
    , TrajectoryMap (..)
    , emptyTrajectoryMap
    , MemoryPool (..)
    , newMemoryPool
    , newMemoryPoolWithVecs
    , initMemoryPoolVecs
    , readMemPool
    , writeMemPool
    , pushEventBuffer
    , isSignalActiveMem
    , isSignalEventMem
    , isComposTag
    , isScalarTag
    , recordSignalEventMem
    , recordSignalEventComposMem
    , recordSignalActiveOnlyMem
    , isGuardActive
    , isGuardActiveMem
    , isClockProcessActiveBitmask
    , updateGuardListenersClockActive
    , updateGuardListenersClockActiveMem

      -- * Unboxed Memory Pool Tags
    , pattern TagNull
    , pattern TagInt
    , pattern TagBool
    , pattern TagReal
    , pattern TagEnum
    , pattern TagTime
    , pattern TagString
    , pattern TagArray
    , pattern TagRecord
    , pattern TagFile
    , pattern TagProtected
    , pattern TagLogicVector
    , pattern TagBit
    , pattern TagLogic
    , pattern TagBitVector
    , pattern TagMirror
    , pattern TagHeapRef
    , pattern TagVecBit
    , pattern TagVecLogic
    , pattern TagVecArrayBit
    , pattern TagVecArrayLogic

      -- * Garbage-Collected Heap
    , GCHeap (..)
    , newGCHeap
    , allocGCHeap
    , allocGCHeapFromMem
    , readGCHeap
    , writeGCHeap
    , freeGCHeap
    , setGCHeapBounds
    , getGCHeapBounds

      -- * Domain Type Aliases
    , ProcessSet
    , SignalSet
    , ClockProcessMap
    , GuardCond
    , GuardListener
    , GuardListenerMap
    , SignalHistoryMap
    , SubprogramMap
    , SubprogramNameMap

      -- * Re-exports from IR
    , MemIndex
    , HeapRef
    , ProcessID
    , Time
    , Delta
    , Value
    , Instr
    , TypeTag (..)
    , RegTypeMap
    , RegWidthMap
    , TraceMap
    , TraceSignal
    , SubprogId (..)
    , ProcessDrivers
    , SignalDriverMap
    , FileOpenInfo
    , FileInfoMap
    , Renamable (..)
    )
where

import Control.Monad (foldM, when)
import Data.Array (Array, listArray)
import Data.Array.IO (IOArray, IOUArray, newArray, readArray, writeArray)
import Data.Array.MArray (getElems)
import Data.Bits (complement, countTrailingZeros, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
-- External Libraries
import Data.Text (Text)
import Data.Traversable (forM, mapM)
import Data.Word (Word64, Word8)
import qualified System.IO as SIO
import System.IO.Unsafe (unsafePerformIO)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR
    ( BBTerminator (..)
    , BasicBlock (..)
    , CombNodeG (..)
    , CombinatorialDAGG (..)
    , Delta
    , FileInfoMap
    , FileOpenInfo
    , HeapRef
    , IRCombNode
    , IRCombinatorialDAG
    , IRProcess
    , IRSubprogram
    , Instr
    , MemIndex
    , ParamInfo (..)
    , ProcessDrivers
    , ProcessG (..)
    , ProcessID
    , ProcessState (..)
    , RegTypeMap
    , RegWidthMap
    , Renamable (..)
    , SignalDriverMap
    , SignalFanout (..)
    , SubprogId (..)
    , SubprogramG (..)
    , Time
    , TraceMap
    , TraceSignal
    , TypeTag (..)
    , Value (..)
    , VecRepKind (..)
    , dummyProcessG
    , emptyCombinatorialDAGG
    , remapRegMap
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , emptyVecLayout
    , packArrayBytesToWords
    , packBytesToWords
    , unpackWordsToBytes
    )

-- | A set of process identifiers.
type ProcessSet = IS.IntSet

-- =============================================================================
-- Unboxed Memory Pool Tags
-- =============================================================================

pattern TagNull :: Word8
pattern TagNull = 0

pattern TagInt :: Word8
pattern TagInt = 1

pattern TagBool :: Word8
pattern TagBool = 2

pattern TagReal :: Word8
pattern TagReal = 3

pattern TagEnum :: Word8
pattern TagEnum = 4

pattern TagTime :: Word8
pattern TagTime = 5

pattern TagString :: Word8
pattern TagString = 6

pattern TagArray :: Word8
pattern TagArray = 7

pattern TagRecord :: Word8
pattern TagRecord = 8

pattern TagFile :: Word8
pattern TagFile = 10

pattern TagProtected :: Word8
pattern TagProtected = 11

pattern TagLogicVector :: Word8
pattern TagLogicVector = 12

pattern TagBit :: Word8
pattern TagBit = 13

pattern TagLogic :: Word8
pattern TagLogic = 14

pattern TagBitVector :: Word8
pattern TagBitVector = 15

pattern TagMirror :: Word8
pattern TagMirror = 16

pattern TagHeapRef :: Word8
pattern TagHeapRef = 17

pattern TagVecBit :: Word8
pattern TagVecBit = 18

pattern TagVecLogic :: Word8
pattern TagVecLogic = 19

pattern TagVecArrayBit :: Word8
pattern TagVecArrayBit = 20

pattern TagVecArrayLogic :: Word8
pattern TagVecArrayLogic = 21

-- | A set of signal memory indices.
type SignalSet = IS.IntSet

-- | Map from a clock or trigger signal MemIndex to a set of sensitive ProcessIDs.
type ClockProcessMap = IM.IntMap ProcessSet

-- | A clock guard condition pairing a guard signal MemIndex with its expected active Value.
type GuardCond = (MemIndex, Value)

-- | A listener entry for clock gating: (clockSignal, guardedProcessID, guardConditions).
type GuardListener = (MemIndex, ProcessID, [GuardCond])

-- | Map from guard signal MemIndex to its registered clock-gating listeners.
type GuardListenerMap = IM.IntMap [GuardListener]

-- | Map from signal MemIndex to its SignalHistory.
type SignalHistoryMap = IM.IntMap SignalHistory

-- | Map from integer SubprogId to compiled Subprogram.
type SubprogramMap = IM.IntMap Subprogram

-- | Map from rendered subprogram name to Subprogram.
type SubprogramNameMap = Map.Map Text Subprogram

newtype Step = Step{runStep :: MemoryPool -> SimState -> Process -> IO SimState}

dummyStep :: Step
dummyStep = Step $ \_ s _ -> return s

instance Show Step where
    show _ = "<step>"

-- | Direct memory-only step continuation for combinatorial DAG nodes.
newtype CombStep = CombStep{runCombStep :: MemoryPool -> IO ()}

dummyCombStep :: CombStep
dummyCombStep = CombStep $ \_ -> return ()

instance Show CombStep where
    show _ = "<comb-step>"

-- | Map representing open file handles in the simulation.
data FileHandleMap = FileHandleMap (Map.Map Int (SIO.Handle, Value))

instance Show FileHandleMap where
    show _ = "FileHandleMap"

-- | Representation of an Event in the simulation queue.
data Event
    = -- | A scheduled update to a signal's value in the memory pool.
      EventSignalUpdate
        { evTargetSignal :: !MemIndex
        , evNewValue :: !Value
        }
    | -- | A scheduled update to an array element.
      EventArrayUpdate
        { evTargetSignal :: !MemIndex
        , evIndex :: !Value
        , evNewValue :: !Value
        }
    | -- | A scheduled slice update to a signal.
      EventSliceUpdate
        { evTargetSignal :: !MemIndex
        , evStart :: !Value
        , evEnd :: !Value
        , evBase :: !Value
        , evIsArrayDownto :: !Bool
        , evIsSliceDownto :: !Bool
        , evNewValue :: !Value
        }
    | -- | A scheduled slice update to an array element.
      EventArraySliceUpdate
        { evTargetSignal :: !MemIndex
        , evIndex :: !Value
        , evStart :: !Value
        , evEnd :: !Value
        , evBase :: !Value
        , evIsArrayDownto :: !Bool
        , evIsSliceDownto :: !Bool
        , evNewValue :: !Value
        }
    | -- | A scheduled element update on a lowered unboxed 1D vector array.
      EventVecArrayElem
        { evTargetSignal :: !MemIndex
        , evElemIdx :: !Int
        , evArrKind :: !VecRepKind
        , evElemWidth :: !Int
        , evWord0 :: !Word64
        , evWord1 :: !Word64
        , evRestWords :: ![Word64]
        }
    | -- | A scheduled element-slice update on a lowered unboxed 1D vector array.
      EventVecArraySlice
        { evTargetSignal :: !MemIndex
        , evElemIdx :: !Int
        , evArrKind :: !VecRepKind
        , evElemWidth :: !Int
        , evSliceWidth :: !Int
        , evSliceStart :: !Int
        , evSliceStep :: !Int
        , evScalarByte :: !Word8
        , evSliceW0 :: !Word64
        , evSliceW1 :: !Word64
        , evSliceRest :: ![Word64]
        }
    | -- | A scheduled wakeup for a suspended process.
      EventProcessWakeup
        { evProcessID :: !ProcessID
        }
    deriving (Show, Eq)

-- | Reconstruct a Value from a scalar tag and unboxed integer.
{-# INLINE valFromTagInt #-}
valFromTagInt :: Word8 -> Int -> Value
valFromTagInt !tag !val = case tag of
    TagLogic -> VLogic (toEnum val)
    TagBit -> VBit (fromIntegral val)
    TagBool -> VBool (val /= 0)
    TagEnum -> VEnum val
    _ -> VInt val

-- | Contiguous array-based binary min-heap for simulation events.
data TimedHeap = TimedHeap
    { thCapacity :: !(IORef Int)
    , thSize :: !(IORef Int)
    , thSeqCount :: !(IORef Word64)
    , thTimes :: !(IORef (IOUArray Int Time))
    , thDeltas :: !(IORef (IOUArray Int Delta))
    , thSeqs :: !(IORef (IOUArray Int Word64))
    , thKinds :: !(IORef (IOUArray Int Word8))
    , thTargets :: !(IORef (IOUArray Int MemIndex))
    , thTags :: !(IORef (IOUArray Int Word8))
    , thVals :: !(IORef (IOUArray Int Int))
    , thEvents :: !(IORef (IOArray Int Event))
    }

-- | Flat Priority Queue wrapper backed by an unboxed TimedHeap.
newtype EventQueue = EventQueue TimedHeap

instance Show EventQueue where
    show (EventQueue h) = unsafePerformIO $ do
        sz <- readIORef (thSize h)
        return $ "<EventQueue: " ++ show sz ++ " events>"
    {-# NOINLINE show #-}

-- | Unpacked result of popping the earliest scheduled event from the EventQueue.
data EventPop
    = EventQueueEmpty
    | EventPop
        {-# UNPACK #-} !Time
        {-# UNPACK #-} !Delta
        ![Event]
        !EventQueue
    deriving (Show)

dummyEvent :: Event
dummyEvent = EventProcessWakeup (-1)

-- | Allocate a new TimedHeap with the specified initial capacity.
newTimedHeap :: Int -> IO TimedHeap
newTimedHeap initCap = do
    let cap = max 64 initCap
    capRef <- newIORef cap
    szRef <- newIORef 0
    seqRef <- newIORef 0
    timesArr <- newArray (0, cap - 1) 0
    deltasArr <- newArray (0, cap - 1) 0
    seqsArr <- newArray (0, cap - 1) 0
    kindsArr <- newArray (0, cap - 1) 0
    tgtsArr <- newArray (0, cap - 1) 0
    tagsArr <- newArray (0, cap - 1) 0
    valsArr <- newArray (0, cap - 1) 0
    evsArr <- newArray (0, cap - 1) dummyEvent
    timesRef <- newIORef timesArr
    deltasRef <- newIORef deltasArr
    seqsRef <- newIORef seqsArr
    kindsRef <- newIORef kindsArr
    tgtsRef <- newIORef tgtsArr
    tagsRef <- newIORef tagsArr
    valsRef <- newIORef valsArr
    evsRef <- newIORef evsArr
    return $!
        TimedHeap
            capRef
            szRef
            seqRef
            timesRef
            deltasRef
            seqsRef
            kindsRef
            tgtsRef
            tagsRef
            valsRef
            evsRef

-- | Allocate a new EventQueue.
newEventQueue :: Int -> IO EventQueue
newEventQueue cap = EventQueue <$> newTimedHeap cap

-- | A shared empty EventQueue.
emptyEventQueue :: EventQueue
emptyEventQueue = unsafePerformIO (newEventQueue 1024)
{-# NOINLINE emptyEventQueue #-}

-- | Dynamically double the capacity of the TimedHeap when full.
growTimedHeap :: TimedHeap -> IO ()
growTimedHeap heap = do
    oldCap <- readIORef (thCapacity heap)
    let !newCap = max 64 (oldCap * 2)
    writeIORef (thCapacity heap) newCap

    oldTimes <- readIORef (thTimes heap)
    oldDeltas <- readIORef (thDeltas heap)
    oldSeqs <- readIORef (thSeqs heap)
    oldKinds <- readIORef (thKinds heap)
    oldTargets <- readIORef (thTargets heap)
    oldTags <- readIORef (thTags heap)
    oldVals <- readIORef (thVals heap)
    oldEvents <- readIORef (thEvents heap)

    newTimes <- newArray (0, newCap - 1) 0
    newDeltas <- newArray (0, newCap - 1) 0
    newSeqs <- newArray (0, newCap - 1) 0
    newKinds <- newArray (0, newCap - 1) 0
    newTargets <- newArray (0, newCap - 1) 0
    newTags <- newArray (0, newCap - 1) 0
    newVals <- newArray (0, newCap - 1) 0
    newEvents <- newArray (0, newCap - 1) dummyEvent

    sz <- readIORef (thSize heap)
    forM_ [0 .. sz - 1] $ \i -> do
        unsafeReadArray oldTimes i >>= unsafeWriteArray newTimes i
        unsafeReadArray oldDeltas i >>= unsafeWriteArray newDeltas i
        unsafeReadArray oldSeqs i >>= unsafeWriteArray newSeqs i
        unsafeReadArray oldKinds i >>= unsafeWriteArray newKinds i
        unsafeReadArray oldTargets i >>= unsafeWriteArray newTargets i
        unsafeReadArray oldTags i >>= unsafeWriteArray newTags i
        unsafeReadArray oldVals i >>= unsafeWriteArray newVals i
        unsafeReadArray oldEvents i >>= unsafeWriteArray newEvents i

    writeIORef (thTimes heap) newTimes
    writeIORef (thDeltas heap) newDeltas
    writeIORef (thSeqs heap) newSeqs
    writeIORef (thKinds heap) newKinds
    writeIORef (thTargets heap) newTargets
    writeIORef (thTags heap) newTags
    writeIORef (thVals heap) newVals
    writeIORef (thEvents heap) newEvents

-- | Internal raw insertion into the TimedHeap with sift-up.
{-# INLINE insertTimedHeapRaw #-}
insertTimedHeapRaw
    :: TimedHeap
    -> Time
    -> Delta
    -> Word8
    -> MemIndex
    -> Word8
    -> Int
    -> Event
    -> IO ()
insertTimedHeapRaw heap !newTime !newDelta !newKind !newTarget !newTag !newVal !newEvent = do
    sz <- readIORef (thSize heap)
    cap <- readIORef (thCapacity heap)
    when (sz >= cap) $ growTimedHeap heap

    seqId <- readIORef (thSeqCount heap)
    writeIORef (thSeqCount heap) (seqId + 1)

    timesArr <- readIORef (thTimes heap)
    deltasArr <- readIORef (thDeltas heap)
    seqsArr <- readIORef (thSeqs heap)
    kindsArr <- readIORef (thKinds heap)
    targetsArr <- readIORef (thTargets heap)
    tagsArr <- readIORef (thTags heap)
    valsArr <- readIORef (thVals heap)
    eventsArr <- readIORef (thEvents heap)

    let siftUp :: Int -> IO ()
        siftUp !hole
            | hole == 0 = writeSlot hole
            | otherwise = do
                let !parent = (hole - 1) `quot` 2
                pt <- unsafeReadArray timesArr parent
                pd <- unsafeReadArray deltasArr parent
                ps <- unsafeReadArray seqsArr parent
                let parentGreater =
                        if pt > newTime
                            then True
                            else
                                if pt < newTime
                                    then False
                                    else
                                        if pd > newDelta
                                            then True
                                            else
                                                if pd < newDelta
                                                    then False
                                                    else ps > seqId
                if parentGreater
                    then do
                        unsafeWriteArray timesArr hole pt
                        unsafeWriteArray deltasArr hole pd
                        unsafeWriteArray seqsArr hole ps
                        unsafeReadArray kindsArr parent >>= unsafeWriteArray kindsArr hole
                        unsafeReadArray targetsArr parent >>= unsafeWriteArray targetsArr hole
                        unsafeReadArray tagsArr parent >>= unsafeWriteArray tagsArr hole
                        unsafeReadArray valsArr parent >>= unsafeWriteArray valsArr hole
                        unsafeReadArray eventsArr parent >>= unsafeWriteArray eventsArr hole
                        siftUp parent
                    else writeSlot hole

        writeSlot :: Int -> IO ()
        writeSlot !pos = do
            unsafeWriteArray timesArr pos newTime
            unsafeWriteArray deltasArr pos newDelta
            unsafeWriteArray seqsArr pos seqId
            unsafeWriteArray kindsArr pos newKind
            unsafeWriteArray targetsArr pos newTarget
            unsafeWriteArray tagsArr pos newTag
            unsafeWriteArray valsArr pos newVal
            unsafeWriteArray eventsArr pos newEvent

    siftUp sz
    writeIORef (thSize heap) (sz + 1)

-- | Insert an unboxed scalar signal update directly into the event queue without allocations.
{-# INLINE insertTimedHeapScalar #-}
insertTimedHeapScalar :: EventQueue -> Time -> Delta -> MemIndex -> Word8 -> Int -> IO ()
insertTimedHeapScalar (EventQueue heap) !t !d !tgt !tag !val =
    insertTimedHeapRaw heap t d 0 tgt tag val dummyEvent

-- | Insert an unboxed process wakeup directly into the event queue without allocations.
{-# INLINE insertTimedHeapWakeup #-}
insertTimedHeapWakeup :: EventQueue -> Time -> Delta -> ProcessID -> IO ()
insertTimedHeapWakeup (EventQueue heap) !t !d !pid =
    insertTimedHeapRaw heap t d 1 pid 0 0 dummyEvent

-- | Insert a boxed event directly into the event queue.
{-# INLINE insertTimedHeapBoxed #-}
insertTimedHeapBoxed :: EventQueue -> Time -> Delta -> Event -> IO ()
insertTimedHeapBoxed (EventQueue heap) !t !d !ev =
    insertTimedHeapRaw heap t d 2 (-1) 0 0 ev

-- | Insert an event into the EventQueue, automatically decomposing scalars and wakeups.
{-# INLINE insertEventQueue #-}
insertEventQueue :: Time -> Delta -> Event -> EventQueue -> IO EventQueue
insertEventQueue !t !d !ev eq = do
    case ev of
        EventProcessWakeup pid ->
            insertTimedHeapWakeup eq t d pid
        EventSignalUpdate tgt val ->
            case val of
                VLogic l -> insertTimedHeapScalar eq t d tgt TagLogic (fromEnum l)
                VBit b -> insertTimedHeapScalar eq t d tgt TagBit (fromIntegral b)
                VBool b -> insertTimedHeapScalar eq t d tgt TagBool (if b then 1 else 0)
                VEnum e -> insertTimedHeapScalar eq t d tgt TagEnum e
                VInt n -> insertTimedHeapScalar eq t d tgt TagInt n
                _ -> insertTimedHeapBoxed eq t d ev
        _ -> insertTimedHeapBoxed eq t d ev
    return eq

-- | Pop a single minimum root from the TimedHeap, sifting down the last element.
{-# INLINE popSingleRoot #-}
popSingleRoot :: TimedHeap -> IO Event
popSingleRoot heap = do
    sz <- readIORef (thSize heap)
    if sz == 0
        then error "popSingleRoot: empty heap"
        else do
            timesArr <- readIORef (thTimes heap)
            deltasArr <- readIORef (thDeltas heap)
            seqsArr <- readIORef (thSeqs heap)
            kindsArr <- readIORef (thKinds heap)
            targetsArr <- readIORef (thTargets heap)
            tagsArr <- readIORef (thTags heap)
            valsArr <- readIORef (thVals heap)
            eventsArr <- readIORef (thEvents heap)

            rootKind <- unsafeReadArray kindsArr 0
            rootTarget <- unsafeReadArray targetsArr 0
            rootTag <- unsafeReadArray tagsArr 0
            rootVal <- unsafeReadArray valsArr 0
            rootEvent <- unsafeReadArray eventsArr 0

            let !ev = case rootKind of
                    0 -> EventSignalUpdate rootTarget (valFromTagInt rootTag rootVal)
                    1 -> EventProcessWakeup rootTarget
                    _ -> rootEvent

            let !lastIdx = sz - 1
            writeIORef (thSize heap) lastIdx
            if lastIdx == 0
                then do
                    unsafeWriteArray eventsArr 0 dummyEvent
                    return ev
                else do
                    lastTime <- unsafeReadArray timesArr lastIdx
                    lastDelta <- unsafeReadArray deltasArr lastIdx
                    lastSeq <- unsafeReadArray seqsArr lastIdx
                    lastKind <- unsafeReadArray kindsArr lastIdx
                    lastTarget <- unsafeReadArray targetsArr lastIdx
                    lastTag <- unsafeReadArray tagsArr lastIdx
                    lastVal <- unsafeReadArray valsArr lastIdx
                    lastEv <- unsafeReadArray eventsArr lastIdx
                    unsafeWriteArray eventsArr lastIdx dummyEvent

                    let siftDown :: Int -> IO ()
                        siftDown !hole
                            | left >= lastIdx = writeSlot hole
                            | otherwise = do
                                child <-
                                    if right < lastIdx
                                        then do
                                            lt <- unsafeReadArray timesArr left
                                            rt <- unsafeReadArray timesArr right
                                            if rt < lt
                                                then return right
                                                else
                                                    if rt > lt
                                                        then return left
                                                        else do
                                                            ld <- unsafeReadArray deltasArr left
                                                            rd <- unsafeReadArray deltasArr right
                                                            if rd < ld
                                                                then return right
                                                                else
                                                                    if rd > ld
                                                                        then return left
                                                                        else do
                                                                            ls <-
                                                                                unsafeReadArray
                                                                                    seqsArr
                                                                                    left
                                                                            rs <-
                                                                                unsafeReadArray
                                                                                    seqsArr
                                                                                    right
                                                                            if rs < ls
                                                                                then return right
                                                                                else return left
                                        else return left

                                ct <- unsafeReadArray timesArr child
                                cd <- unsafeReadArray deltasArr child
                                cs <- unsafeReadArray seqsArr child

                                let childSmaller =
                                        if ct < lastTime
                                            then True
                                            else
                                                if ct > lastTime
                                                    then False
                                                    else
                                                        if cd < lastDelta
                                                            then True
                                                            else
                                                                if cd > lastDelta
                                                                    then False
                                                                    else cs < lastSeq

                                if childSmaller
                                    then do
                                        unsafeWriteArray timesArr hole ct
                                        unsafeWriteArray deltasArr hole cd
                                        unsafeWriteArray seqsArr hole cs
                                        unsafeReadArray kindsArr child
                                            >>= unsafeWriteArray kindsArr hole
                                        unsafeReadArray targetsArr child
                                            >>= unsafeWriteArray targetsArr hole
                                        unsafeReadArray tagsArr child
                                            >>= unsafeWriteArray tagsArr hole
                                        unsafeReadArray valsArr child
                                            >>= unsafeWriteArray valsArr hole
                                        unsafeReadArray eventsArr child
                                            >>= unsafeWriteArray eventsArr hole
                                        siftDown child
                                    else writeSlot hole
                            where
                                !left = 2 * hole + 1
                                !right = left + 1

                        writeSlot :: Int -> IO ()
                        writeSlot !pos = do
                            unsafeWriteArray timesArr pos lastTime
                            unsafeWriteArray deltasArr pos lastDelta
                            unsafeWriteArray seqsArr pos lastSeq
                            unsafeWriteArray kindsArr pos lastKind
                            unsafeWriteArray targetsArr pos lastTarget
                            unsafeWriteArray tagsArr pos lastTag
                            unsafeWriteArray valsArr pos lastVal
                            unsafeWriteArray eventsArr pos lastEv

                    siftDown 0
                    return ev

-- | Pop the earliest scheduled events at the minimum (Time, Delta) in the queue.
{-# INLINE popMinEventQueue #-}
popMinEventQueue :: EventQueue -> IO EventPop
popMinEventQueue eq@(EventQueue heap) = do
    sz <- readIORef (thSize heap)
    if sz == 0
        then return EventQueueEmpty
        else do
            timesArr <- readIORef (thTimes heap)
            deltasArr <- readIORef (thDeltas heap)
            minTime <- unsafeReadArray timesArr 0
            minDelta <- unsafeReadArray deltasArr 0

            let collect !acc = do
                    curSz <- readIORef (thSize heap)
                    if curSz == 0
                        then return acc
                        else do
                            t <- unsafeReadArray timesArr 0
                            d <- unsafeReadArray deltasArr 0
                            if t == minTime && d == minDelta
                                then do
                                    ev <- popSingleRoot heap
                                    collect (ev : acc)
                                else return acc

            eventsRev <- collect []
            return $! EventPop minTime minDelta eventsRev eq

-- | Query events scheduled at a specific (Time, Delta) key.
lookupEventQueue :: (Time, Delta) -> EventQueue -> IO (Maybe [Event])
lookupEventQueue (!t, !d) (EventQueue heap) = do
    sz <- readIORef (thSize heap)
    if sz == 0
        then return Nothing
        else do
            timesArr <- readIORef (thTimes heap)
            deltasArr <- readIORef (thDeltas heap)
            seqsArr <- readIORef (thSeqs heap)
            kindsArr <- readIORef (thKinds heap)
            targetsArr <- readIORef (thTargets heap)
            tagsArr <- readIORef (thTags heap)
            valsArr <- readIORef (thVals heap)
            eventsArr <- readIORef (thEvents heap)

            let scan :: Int -> [(Word64, Event)] -> IO [(Word64, Event)]
                scan !i !acc
                    | i >= sz = return acc
                    | otherwise = do
                        ti <- unsafeReadArray timesArr i
                        di <- unsafeReadArray deltasArr i
                        if ti == t && di == d
                            then do
                                si <- unsafeReadArray seqsArr i
                                ki <- unsafeReadArray kindsArr i
                                tgt <- unsafeReadArray targetsArr i
                                tag <- unsafeReadArray tagsArr i
                                v <- unsafeReadArray valsArr i
                                evObj <- unsafeReadArray eventsArr i
                                let !ev = case ki of
                                        0 -> EventSignalUpdate tgt (valFromTagInt tag v)
                                        1 -> EventProcessWakeup tgt
                                        _ -> evObj
                                scan (i + 1) ((si, ev) : acc)
                            else scan (i + 1) acc

            matches <- scan 0 []
            if null matches
                then return Nothing
                else do
                    let sorted =
                            map snd (sortBy (comparing (fst :: (Word64, Event) -> Word64)) matches)
                    return (Just sorted)

-- | Insert multiple events at (Time, Delta).
insertEventsEventQueue :: (Time, Delta) -> [Event] -> EventQueue -> IO EventQueue
insertEventsEventQueue (!t, !d) evs eq = do
    forM_ evs $ \ev -> insertEventQueue t d ev eq
    return eq

-- | Information about a subprogram call on the stack.
data StackFrame = StackFrame
    { sfReturnPC :: !Int
      -- ^ PC to return to.
    , sfReturnDest :: !MemIndex
      -- ^ Index to store function return value.
    , sfActuals :: ![MemIndex]
      -- ^ Actual parameter indices (for copy-back).
    , sfFrameOffset :: !MemIndex
      -- ^ Base memory index for this frame's locals.
    , sfSubprogId :: !SubprogId
      -- ^ Identifier of the subprogram for O(1) return.
    , sfSubprogName :: !Text
      -- ^ Name of the subprogram (for debugging/tracing).
    , sfOldInsts :: !(Array Int Instr)
      -- ^ The instruction set of the caller.
    , sfOldSteps :: !(Array Int Step)
      -- ^ The compiled steps of the caller.
    , sfOldSubprog :: !(Maybe Text)
      -- ^ The subprogram we are returning to.
    , sfOldSignalParams :: !IS.IntSet
      -- ^ Signal parameter local indices of the caller.
    }
    deriving (Show)

-- | A VHDL Process loaded into the VM.
type Process = ProcessG Step StackFrame

-- | Empty placeholder VM 'Process'.
dummyProcess :: Process
dummyProcess = dummyProcessG

-- | Mutable process table mapping ProcessID to Process and its dynamic execution state.
data ProcessTable = ProcessTable
    { ptSize :: {-# UNPACK #-} !Int
    , ptMinPid :: {-# UNPACK #-} !ProcessID
    , ptMaxPid :: {-# UNPACK #-} !ProcessID
    , ptArray :: !(IOArray ProcessID Process)
    , ptState :: !(IOArray ProcessID ProcessState)
    , ptPC :: !(IOUArray ProcessID Int)
    , ptReadyFlag :: !(IOUArray ProcessID Word8)
    , ptReadyQueue :: !(IOUArray Int ProcessID)
    , ptReadyCount :: !(IORef Int)
    }

instance Show ProcessTable where
    show pt = "<ProcessTable: " ++ show (ptSize pt) ++ " processes>"

-- | Allocate and populate a ProcessTable from a list of processes.
newProcessTable :: [Process] -> IO ProcessTable
newProcessTable procs = do
    let maxPid = maximum (0 : [procID p | p <- procs])
        minPid = minimum (0 : [procID p | p <- procs])
    arr <- newArray (minPid, maxPid) dummyProcess
    states <- newArray (minPid, maxPid) ProcTerminated
    pcArr <- newArray (minPid, maxPid) 0
    readyFlag <- newArray (minPid, maxPid) (0 :: Word8)
    readyQueue <- newArray (0, maxPid + 1) (0 :: ProcessID)
    readyCount <- newIORef 0
    forM_ procs $ \p -> do
        let pid = procID p
        writeArray arr pid p
        writeArray states pid (procState p)
        writeArray pcArr pid (procPC p)
        when (pid >= 0) $ do
            flg <- readArray readyFlag pid
            when (flg == 0) $ do
                writeArray readyFlag pid 1
                cnt <- readIORef readyCount
                writeArray readyQueue cnt pid
                writeIORef readyCount (cnt + 1)
    return $!
        ProcessTable
            (length procs)
            minPid
            maxPid
            arr
            states
            pcArr
            readyFlag
            readyQueue
            readyCount

-- | An empty ProcessTable for dummy states.
emptyProcessTable :: ProcessTable
emptyProcessTable = unsafePerformIO (newProcessTable [])
{-# NOINLINE emptyProcessTable #-}

{-# INLINE wakeProcessTable #-}
wakeProcessTable :: ProcessTable -> ProcessID -> IO ()
wakeProcessTable (ProcessTable _ !minP !maxP _ _ _ readyFlag readyQueue readyCount) pid = do
    when (pid >= minP && pid <= maxP) $ do
        flg <- unsafeReadArray readyFlag pid
        when (flg == 0) $ do
            unsafeWriteArray readyFlag pid 1
            cnt <- readIORef readyCount
            unsafeWriteArray readyQueue cnt pid
            writeIORef readyCount (cnt + 1)

{-# INLINE isProcessReady #-}
isProcessReady :: ProcessTable -> ProcessID -> IO Bool
isProcessReady (ProcessTable _ !minP !maxP _ _ _ readyFlag _ _) pid = do
    if pid >= minP && pid <= maxP
        then do
            flg <- unsafeReadArray readyFlag pid
            return (flg /= 0)
        else return False

{-# INLINE resetProcessTableReady #-}
resetProcessTableReady :: ProcessTable -> IO ()
resetProcessTableReady (ProcessTable _ _ _ _ _ _ readyFlag readyQueue readyCount) = do
    cnt <- readIORef readyCount
    forM_ [0 .. cnt - 1] $ \i -> do
        pid <- unsafeReadArray readyQueue i
        unsafeWriteArray readyFlag pid 0
    writeIORef readyCount 0

{-# INLINE readProcessTable #-}
readProcessTable :: ProcessTable -> ProcessID -> IO Process
readProcessTable (ProcessTable _ _ _ arr _ _ _ _ _) pid = unsafeReadArray arr pid

{-# INLINE writeProcessTable #-}
writeProcessTable :: ProcessTable -> ProcessID -> Process -> IO ()
writeProcessTable (ProcessTable _ _ _ arr _ _ _ _ _) pid !p = unsafeWriteArray arr pid p

{-# INLINE readProcessState #-}
readProcessState :: ProcessTable -> ProcessID -> IO ProcessState
readProcessState (ProcessTable _ _ _ _ states _ _ _ _) pid = unsafeReadArray states pid

{-# INLINE writeProcessState #-}
writeProcessState :: ProcessTable -> ProcessID -> ProcessState -> IO ()
writeProcessState (ProcessTable _ _ _ _ states _ _ _ _) pid !st = unsafeWriteArray states pid st

{-# INLINE readProcessPC #-}
readProcessPC :: ProcessTable -> ProcessID -> IO Int
readProcessPC (ProcessTable _ _ _ _ _ pcArr _ _ _) pid = unsafeReadArray pcArr pid

{-# INLINE writeProcessPC #-}
writeProcessPC :: ProcessTable -> ProcessID -> Int -> IO ()
writeProcessPC (ProcessTable _ _ _ _ _ pcArr _ _ _) pid !pc = unsafeWriteArray pcArr pid pc

-- | Extract all valid processes from a ProcessTable.
getProcessList :: ProcessTable -> IO [Process]
getProcessList (ProcessTable _ _ _ arr states pcArr _ _ _) = do
    elems <- getElems arr
    forM [p | p <- elems, procID p >= 0] $ \p -> do
        let pid = procID p
        st <- readArray states pid
        pc <- readArray pcArr pid
        return $! p{procState = st, procPC = pc}

-- | Standalone Subprogram definition for formal calls.
type Subprogram = SubprogramG Step

-- | Signal history for attributes like 'event, 'last_value, etc.
data SignalHistory = SignalHistory
    { sigLastValue :: !Value
      -- ^ Last value of the signal.
    , sigLastEvent :: !Time
      -- ^ Time of the last event.
    , sigLastActive :: !Time
      -- ^ Time of the last active state.
    , sigTrans :: !Int
      -- ^ Number of transitions.
    }
    deriving (Show, Eq)

-- | A single combinatorial assignment node in the DAG.
type CombNode = CombNodeG Step CombStep StackFrame

-- | Topologically levelized Combinatorial Directed Acyclic Graph.
type CombinatorialDAG = CombinatorialDAGG Step CombStep StackFrame

-- | An empty Combinatorial DAG.
emptyCombinatorialDAG :: CombinatorialDAG
emptyCombinatorialDAG = emptyCombinatorialDAGG

-- | Runtime state for a discrete Z-transform filter ('ztf).
data AMSZtfRuntime = AMSZtfRuntime
    { ztfRtSrcReg :: {-# UNPACK #-} !MemIndex
    , ztfRtDestReg :: {-# UNPACK #-} !MemIndex
    , ztfRtPeriod :: {-# UNPACK #-} !Time
    , ztfRtNextSample :: !(IORef Time)
    , ztfRtNumLen :: {-# UNPACK #-} !Int
    , ztfRtDenLen :: {-# UNPACK #-} !Int
    , ztfRtNumCoeffs :: !(IOUArray Int Double)
    , ztfRtDenCoeffs :: !(IOUArray Int Double)
    , ztfRtUHist :: !(IOUArray Int Double)
    , ztfRtYHist :: !(IOUArray Int Double)
    }

-- | Unboxed unknowns and state vectors for DAE system.
data AMSUnknowns = AMSUnknowns
    { unkNumAlg :: {-# UNPACK #-} !Int
    , unkAlgRegs :: !(IOUArray Int MemIndex)
    , unkNumDiff :: {-# UNPACK #-} !Int
    , unkDiffQuantRegs :: !(IOUArray Int MemIndex)
    , unkDiffDotRegs :: !(IOUArray Int MemIndex)
    , unkCommittedQ :: !(IOUArray Int Double)
    , unkCommittedDot :: !(IOUArray Int Double)
    , unkStageQ :: !(IOUArray Int Double)
    , unkStageDot :: !(IOUArray Int Double)
    , unkPrevQ :: !(IOUArray Int Double)
    , unkPrevDot :: !(IOUArray Int Double)
    }

-- | Work buffers allocated for Newton-Raphson & linear solver iterations.
data AMSWorkBuffers = AMSWorkBuffers
    { wbActive :: !(IOUArray Int MemIndex)
    , wbX :: !(IOUArray Int Double)
    , wbF :: !(IOUArray Int Double)
    , wbFPert :: !(IOUArray Int Double)
    , wbDx :: !(IOUArray Int Double)
    , wbJac :: !(IOUArray Int Double)
    , wbSysA :: !(IOUArray Int Double)
    , wbSysB :: !(IOUArray Int Double)
    }

-- | Runtime state for dynamic AMS analog attributes (slews, ramps, delays,
-- aboves, limits, ztfs, integs).
data AMSAttributes = AMSAttributes
    { attrNumIntegs :: {-# UNPACK #-} !Int
    , attrIntegSrc :: !(IOUArray Int MemIndex)
    , attrIntegDest :: !(IOUArray Int MemIndex)
    , attrIntegState :: !(IOUArray Int Double)
    , attrNumSlews :: {-# UNPACK #-} !Int
    , attrSlewRegs :: !(IOUArray Int MemIndex)
    , attrSlewState :: !(IOUArray Int Double)
    , attrNumRamps :: {-# UNPACK #-} !Int
    , attrRampRegs :: !(IOUArray Int MemIndex)
    , attrRampState :: !(IOUArray Int Double)
    , attrNumDelays :: {-# UNPACK #-} !Int
    , attrDelayRegs :: !(IOUArray Int MemIndex)
    , attrDelayMeta :: !(IOUArray Int Int)
    , attrDelayTimes :: !(IOUArray Int Time)
    , attrDelayVals :: !(IOUArray Int Double)
    , attrNumAboves :: {-# UNPACK #-} !Int
    , attrAboveRegs :: !(IOUArray Int MemIndex)
    , attrAbovePrev :: !(IOUArray Int Word8)
    , attrNumLimits :: {-# UNPACK #-} !Int
    , attrLimitRegs :: !(IOUArray Int MemIndex)
    , attrZtfs :: ![AMSZtfRuntime]
    }

-- | Unboxed runtime state and workspace for the VHDL-AMS DAE solver.
data AMSState = AMSState
    { amsActive :: !Bool
    , amsEvalDAEs :: !CombStep
    , amsNumEqus :: {-# UNPACK #-} !Int
    , amsEquResRegs :: !(IOUArray Int MemIndex)
    , amsUnknowns :: !AMSUnknowns
    , amsAttributes :: !AMSAttributes
    , amsWorkspace :: !AMSWorkBuffers
    , amsDomainReg :: {-# UNPACK #-} !MemIndex
    , amsLastTime :: {-# UNPACK #-} !Time
    , amsInitialized :: !Bool
    , amsAdaptiveH :: !(IORef Double)
    }

-- Backward-compatible projection functions for AMSState
amsNumAlg :: AMSState -> Int
amsNumAlg = unkNumAlg . amsUnknowns
{-# INLINE amsNumAlg #-}

amsAlgRegs :: AMSState -> IOUArray Int MemIndex
amsAlgRegs = unkAlgRegs . amsUnknowns
{-# INLINE amsAlgRegs #-}

amsNumDiff :: AMSState -> Int
amsNumDiff = unkNumDiff . amsUnknowns
{-# INLINE amsNumDiff #-}

amsDiffQuantRegs :: AMSState -> IOUArray Int MemIndex
amsDiffQuantRegs = unkDiffQuantRegs . amsUnknowns
{-# INLINE amsDiffQuantRegs #-}

amsDiffDotRegs :: AMSState -> IOUArray Int MemIndex
amsDiffDotRegs = unkDiffDotRegs . amsUnknowns
{-# INLINE amsDiffDotRegs #-}

amsCommittedQ :: AMSState -> IOUArray Int Double
amsCommittedQ = unkCommittedQ . amsUnknowns
{-# INLINE amsCommittedQ #-}

amsCommittedDot :: AMSState -> IOUArray Int Double
amsCommittedDot = unkCommittedDot . amsUnknowns
{-# INLINE amsCommittedDot #-}

amsStageQ :: AMSState -> IOUArray Int Double
amsStageQ = unkStageQ . amsUnknowns
{-# INLINE amsStageQ #-}

amsStageDot :: AMSState -> IOUArray Int Double
amsStageDot = unkStageDot . amsUnknowns
{-# INLINE amsStageDot #-}

amsPrevQ :: AMSState -> IOUArray Int Double
amsPrevQ = unkPrevQ . amsUnknowns
{-# INLINE amsPrevQ #-}

amsPrevDot :: AMSState -> IOUArray Int Double
amsPrevDot = unkPrevDot . amsUnknowns
{-# INLINE amsPrevDot #-}

amsWorkActive :: AMSState -> IOUArray Int MemIndex
amsWorkActive = wbActive . amsWorkspace
{-# INLINE amsWorkActive #-}

amsWorkX :: AMSState -> IOUArray Int Double
amsWorkX = wbX . amsWorkspace
{-# INLINE amsWorkX #-}

amsWorkF :: AMSState -> IOUArray Int Double
amsWorkF = wbF . amsWorkspace
{-# INLINE amsWorkF #-}

amsWorkFPert :: AMSState -> IOUArray Int Double
amsWorkFPert = wbFPert . amsWorkspace
{-# INLINE amsWorkFPert #-}

amsWorkDx :: AMSState -> IOUArray Int Double
amsWorkDx = wbDx . amsWorkspace
{-# INLINE amsWorkDx #-}

amsWorkJac :: AMSState -> IOUArray Int Double
amsWorkJac = wbJac . amsWorkspace
{-# INLINE amsWorkJac #-}

amsWorkSysA :: AMSState -> IOUArray Int Double
amsWorkSysA = wbSysA . amsWorkspace
{-# INLINE amsWorkSysA #-}

amsWorkSysB :: AMSState -> IOUArray Int Double
amsWorkSysB = wbSysB . amsWorkspace
{-# INLINE amsWorkSysB #-}

amsNumIntegs :: AMSState -> Int
amsNumIntegs = attrNumIntegs . amsAttributes
{-# INLINE amsNumIntegs #-}

amsIntegSrcRegs :: AMSState -> IOUArray Int MemIndex
amsIntegSrcRegs = attrIntegSrc . amsAttributes
{-# INLINE amsIntegSrcRegs #-}

amsIntegDestRegs :: AMSState -> IOUArray Int MemIndex
amsIntegDestRegs = attrIntegDest . amsAttributes
{-# INLINE amsIntegDestRegs #-}

amsIntegState :: AMSState -> IOUArray Int Double
amsIntegState = attrIntegState . amsAttributes
{-# INLINE amsIntegState #-}

amsNumSlews :: AMSState -> Int
amsNumSlews = attrNumSlews . amsAttributes
{-# INLINE amsNumSlews #-}

amsSlewRegs :: AMSState -> IOUArray Int MemIndex
amsSlewRegs = attrSlewRegs . amsAttributes
{-# INLINE amsSlewRegs #-}

amsSlewState :: AMSState -> IOUArray Int Double
amsSlewState = attrSlewState . amsAttributes
{-# INLINE amsSlewState #-}

amsNumRamps :: AMSState -> Int
amsNumRamps = attrNumRamps . amsAttributes
{-# INLINE amsNumRamps #-}

amsRampRegs :: AMSState -> IOUArray Int MemIndex
amsRampRegs = attrRampRegs . amsAttributes
{-# INLINE amsRampRegs #-}

amsRampState :: AMSState -> IOUArray Int Double
amsRampState = attrRampState . amsAttributes
{-# INLINE amsRampState #-}

amsNumDelays :: AMSState -> Int
amsNumDelays = attrNumDelays . amsAttributes
{-# INLINE amsNumDelays #-}

amsDelayRegs :: AMSState -> IOUArray Int MemIndex
amsDelayRegs = attrDelayRegs . amsAttributes
{-# INLINE amsDelayRegs #-}

amsDelayMeta :: AMSState -> IOUArray Int Int
amsDelayMeta = attrDelayMeta . amsAttributes
{-# INLINE amsDelayMeta #-}

amsDelayTimes :: AMSState -> IOUArray Int Time
amsDelayTimes = attrDelayTimes . amsAttributes
{-# INLINE amsDelayTimes #-}

amsDelayVals :: AMSState -> IOUArray Int Double
amsDelayVals = attrDelayVals . amsAttributes
{-# INLINE amsDelayVals #-}

amsNumAboves :: AMSState -> Int
amsNumAboves = attrNumAboves . amsAttributes
{-# INLINE amsNumAboves #-}

amsAboveRegs :: AMSState -> IOUArray Int MemIndex
amsAboveRegs = attrAboveRegs . amsAttributes
{-# INLINE amsAboveRegs #-}

amsAbovePrev :: AMSState -> IOUArray Int Word8
amsAbovePrev = attrAbovePrev . amsAttributes
{-# INLINE amsAbovePrev #-}

amsNumLimits :: AMSState -> Int
amsNumLimits = attrNumLimits . amsAttributes
{-# INLINE amsNumLimits #-}

amsLimitRegs :: AMSState -> IOUArray Int MemIndex
amsLimitRegs = attrLimitRegs . amsAttributes
{-# INLINE amsLimitRegs #-}

amsZtfs :: AMSState -> [AMSZtfRuntime]
amsZtfs = attrZtfs . amsAttributes
{-# INLINE amsZtfs #-}

instance Show AMSState where
    show ams = "<AMSState: active=" ++ show (amsActive ams) ++ ">"

-- | An empty AMSState for purely digital simulations.
emptyAMSState :: AMSState
emptyAMSState = unsafePerformIO $ do
    eInt <- newArray (0, -1) (0 :: Int)
    eDbl <- newArray (0, -1) (0.0 :: Double)
    eTim <- newArray (0, -1) (0 :: Time)
    eW8 <- newArray (0, -1) (0 :: Word8)
    hRef <- newIORef 1.0e-9
    let unks = AMSUnknowns 0 eInt 0 eInt eInt eDbl eDbl eDbl eDbl eDbl eDbl
        attrs =
            AMSAttributes
                0
                eInt
                eInt
                eDbl
                0
                eInt
                eDbl
                0
                eInt
                eDbl
                0
                eInt
                eInt
                eTim
                eDbl
                0
                eInt
                eW8
                0
                eInt
                []
        work = AMSWorkBuffers eInt eDbl eDbl eDbl eDbl eDbl eDbl eDbl
    return $!
        AMSState
            { amsActive = False
            , amsEvalDAEs = dummyCombStep
            , amsNumEqus = 0
            , amsEquResRegs = eInt
            , amsUnknowns = unks
            , amsAttributes = attrs
            , amsWorkspace = work
            , amsDomainReg = -1
            , amsLastTime = 0
            , amsInitialized = False
            , amsAdaptiveH = hRef
            }
{-# NOINLINE emptyAMSState #-}

-- | Wrapper around an IORef holding (time, value) samples for post-processing.
newtype TrajectoryRef
    = TrajectoryRef{unTrajectoryRef :: IORef [(Double, Double)]}

instance Show TrajectoryRef where
    show _ = "<TrajectoryRef>"

-- | Map from continuous signal MemIndex to in-memory trajectory recording ref.
newtype TrajectoryMap
    = TrajectoryMap{unTrajectoryMap :: IM.IntMap TrajectoryRef}

instance Show TrajectoryMap where
    show (TrajectoryMap m) = "<TrajectoryMap: " ++ show (IM.keys m) ++ ">"

-- | Empty trajectory recording map.
emptyTrajectoryMap :: TrajectoryMap
emptyTrajectoryMap = TrajectoryMap IM.empty

-- | The Global Simulation State passed through the execution loop.
data SimState = SimState
    { simTime :: !Time
      -- ^ Current simulation time.
    , simAsciiWave :: !Bool
      -- ^ Whether to print ASCII waveform to stdout
    , simTraceMap :: !TraceMap
      -- ^ Signals to print
    , simDelta :: !Delta
      -- ^ Current delta cycle.
    , simEventQueue :: !EventQueue
      -- ^ Priority queue of scheduled events.
    , simNextDeltaComplex :: !(IORef [Event])
      -- ^ Immediate complex/slice/wakeup events scheduled for next delta.
    , simProcs :: !ProcessTable
      -- ^ Process table mapping ProcessID to Process.
    , simCombDAG :: !CombinatorialDAG
      -- ^ Topologically levelized Combinatorial Directed Acyclic Graph.
    , simReadySet :: !ProcessSet
      -- ^ The set of processes ready to run in the current delta cycle.
    , simTrackedSignals :: !SignalSet
      -- ^ Set of signals that have history attributes queried ('last_value, 'last_event, etc.)
    , simHasTrackedSignals :: !Bool
      -- ^ Precomputed flag indicating if any signals are tracked for history attributes.
    , simHasLoadEvent :: !Bool
      -- ^ Precomputed flag indicating if any processes query 'event (LoadEvent).
    , simMaxFanoutSig :: !Int
      -- ^ Precomputed maximum valid signal index for simSignalFanoutArray.
    , simTracing :: !Bool
      -- ^ Whether waveform tracing is actively enabled.
    , simSensList :: !ClockProcessMap
      -- ^ Dependency graph: processes sensitive to each signal.
    , simSignalFanout :: !(IM.IntMap [ProcessID])
      -- ^ Static fanout graph: processes that may wait on each signal.
    , simSignalFanoutArray :: !(Array MemIndex SignalFanout)
      -- ^ Flat array version of static fanout graph for fast O(1) candidate lookup.
    , simClockGuards :: !ClockProcessMap
      -- ^ Map from clock signal to set of guarded process IDs.
    , simClockActiveProcs :: !ClockProcessMap
      -- ^ Active processes for each clock signal.
    , simRisingEdgeProcs :: !ClockProcessMap
      -- ^ Map from clock signal to set of processes that only execute on rising edge.
    , simGuardListeners :: !GuardListenerMap
      -- ^ Map from guard signal index to list of listeners (clkSig, procID, allConds).
    , simGuardSignals :: !SignalSet
      -- ^ Precomputed set of signal indices that are clock guard inputs.
    , simSignalState :: !SignalHistoryMap
      -- ^ Signal state history for attributes.
    , simSignalActive :: !SignalSet
      -- ^ Whether signal was active in current cycle.
    , simSignalEvent :: !SignalSet
      -- ^ Whether signal had an event in current cycle.
    , simDrivers :: !SignalDriverMap
      -- ^ Drivers for signals by process.
    , simNextDynMem :: !MemIndex
      -- ^ Pointer for runtime dynamic memory allocation.
    , simAssertFailed :: !(IORef Bool)
      -- ^ Whether any assertion with severity >= error failed.
    , simSubprogs :: !SubprogramMap
      -- ^ Global subprogram definitions indexed by integer SubprogId.
    , simSubprogByName :: !(Map.Map Text Subprogram)
      -- ^ Global subprogram definitions indexed by text name (compatibility fallback).
    , simStop :: !(IORef Bool)
      -- ^ Whether the simulation was explicitly stopped.
    , simExitCode :: !(IORef (Maybe Int))
      -- ^ Explicit exit status supplied to @std.env.stop@\/@finish@.
    , simFileInfos :: !FileInfoMap
      -- ^ Association of files to their information.
    , simFileHandles :: !FileHandleMap
      -- ^ Map of active file handles.
    , simNextFileHandle :: !Int
      -- ^ Next ID for a newly opened file.
    , simAssertCounts :: !(IORef (IM.IntMap Int))
      -- ^ Severity level (0..3) to count.
    , simAssertEnabled :: !(IM.IntMap Bool)
      -- ^ Severity level (0..3) to enabled status.
    , simAssertFormats :: !(IM.IntMap String)
      -- ^ Severity level (0..3) to format string.
    , simReadSeverity :: !Int
      -- ^ Default read severity.
    , simAMS :: !AMSState
      -- ^ Unboxed VHDL-AMS solver state.
    , simTrajectoryRecorders :: !TrajectoryMap
      -- ^ In-memory trajectory recorders for transient post-processing.
    }

instance Show SimState where
    show s =
        "SimState {simTime = "
            ++ show (simTime s)
            ++ ", simDelta = "
            ++ show (simDelta s)
            ++ "}"

{-# NOINLINE dummySimState #-}
-- | A dummy SimState instance for fallback execution contexts.
dummySimState :: SimState
dummySimState =
    SimState
        { simTime = 0
        , simAsciiWave = False
        , simTraceMap = []
        , simDelta = 0
        , simTrajectoryRecorders = emptyTrajectoryMap
        , simEventQueue = emptyEventQueue
        , simNextDeltaComplex = unsafePerformIO (newIORef [])
        , simProcs = emptyProcessTable
        , simCombDAG = emptyCombinatorialDAG
        , simReadySet = IS.empty
        , simTrackedSignals = IS.empty
        , simHasTrackedSignals = False
        , simHasLoadEvent = False
        , simMaxFanoutSig = -1
        , simTracing = False
        , simSensList = IM.empty
        , simSignalFanout = IM.empty
        , simSignalFanoutArray = listArray (0, -1) []
        , simClockGuards = IM.empty
        , simClockActiveProcs = IM.empty
        , simRisingEdgeProcs = IM.empty
        , simGuardListeners = IM.empty
        , simGuardSignals = IS.empty
        , simSignalState = IM.empty
        , simSignalActive = IS.empty
        , simSignalEvent = IS.empty
        , simDrivers = IM.empty
        , simNextDynMem = 0
        , simAssertFailed = unsafePerformIO (newIORef False)
        , simSubprogs = IM.empty
        , simSubprogByName = Map.empty
        , simStop = unsafePerformIO (newIORef False)
        , simExitCode = unsafePerformIO (newIORef Nothing)
        , simFileInfos = IM.empty
        , simFileHandles = FileHandleMap Map.empty
        , simNextFileHandle = 0
        , simAssertCounts = unsafePerformIO (newIORef IM.empty)
        , simAssertEnabled = IM.empty
        , simAssertFormats = IM.empty
        , simReadSeverity = 0
        , simAMS = emptyAMSState
        }

-- | Read whether the simulation stop flag has been raised.
{-# INLINE readSimStop #-}
readSimStop :: SimState -> IO Bool
readSimStop = readIORef . simStop

-- | Set the simulation stop flag.
{-# INLINE setSimStop #-}
setSimStop :: SimState -> IO ()
setSimStop s = writeIORef (simStop s) True

-- | Read any explicit exit code set by @std.env.stop(status)@\/@finish(status)@.
{-# INLINE readSimExitCode #-}
readSimExitCode :: SimState -> IO (Maybe Int)
readSimExitCode = readIORef . simExitCode

-- | Record an explicit exit code from @std.env.stop(status)@\/@finish(status)@.
{-# INLINE setSimExitCode #-}
setSimExitCode :: SimState -> Int -> IO ()
setSimExitCode s code = writeIORef (simExitCode s) (Just code)

-- | Read whether any assertion with severity >= error has failed.
{-# INLINE readSimAssertFailed #-}
readSimAssertFailed :: SimState -> IO Bool
readSimAssertFailed = readIORef . simAssertFailed

-- | Mark that an assertion with severity >= error has failed.
{-# INLINE setSimAssertFailed #-}
setSimAssertFailed :: SimState -> IO ()
setSimAssertFailed s = writeIORef (simAssertFailed s) True

-- | Read the per-severity assertion count map.
{-# INLINE readSimAssertCounts #-}
readSimAssertCounts :: SimState -> IO (IM.IntMap Int)
readSimAssertCounts = readIORef . simAssertCounts

-- | Increment the count for a diagnostic severity level.
{-# INLINE recordAssertCount #-}
recordAssertCount :: SimState -> Int -> IO ()
recordAssertCount s !sev = modifyIORef' (simAssertCounts s) (IM.insertWith (+) sev 1)

-- | Reset accumulated assertion failure state and counts.
{-# INLINE clearSimAssertState #-}
clearSimAssertState :: SimState -> IO ()
clearSimAssertState s = do
    writeIORef (simAssertCounts s) IM.empty
    writeIORef (simAssertFailed s) False

-- | Append an immediate next-delta complex event without copying 'SimState'.
{-# INLINE pushNextDeltaComplex #-}
pushNextDeltaComplex :: SimState -> Event -> IO ()
pushNextDeltaComplex s !ev = modifyIORef' (simNextDeltaComplex s) (ev :)

-- | Check whether any next-delta complex events are pending.
{-# INLINE hasNextDeltaComplex #-}
hasNextDeltaComplex :: SimState -> IO Bool
hasNextDeltaComplex s = not . null <$> readIORef (simNextDeltaComplex s)

-- | Drain and return pending next-delta complex events in FIFO order.
{-# INLINE drainNextDeltaComplex #-}
drainNextDeltaComplex :: SimState -> IO [Event]
drainNextDeltaComplex s = do
    let !ref = simNextDeltaComplex s
    evs <- readIORef ref
    if null evs
        then return []
        else do
            writeIORef ref []
            return (reverse evs)

-- | Garbage-collected dynamic heap for VHDL access values, lines, and dynamic mirrors.
-- Kept separate from the flat static 'MemoryPool' slot table so static addresses
-- and GC references map cleanly onto C/WasmGC representations.
data GCHeap = GCHeap
    { heapObjects :: !(IORef (IM.IntMap (IOArray Int Value)))
    , heapNextId :: !(IORef HeapRef)
    , heapBounds :: !(IORef (IM.IntMap (Int, Bool)))
    }

-- | Create a new empty 'GCHeap' starting object IDs at @1@ (@0@ = @null@).
newGCHeap :: IO GCHeap
newGCHeap = do
    objs <- newIORef IM.empty
    nextId <- newIORef 1
    bnds <- newIORef IM.empty
    return $ GCHeap objs nextId bnds

-- | Allocate a new GC heap object initialized with the supplied slot values.
allocGCHeap :: GCHeap -> [Value] -> IO HeapRef
allocGCHeap (GCHeap objsRef nextRef _) vals = do
    hid <- readIORef nextRef
    writeIORef nextRef (hid + 1)
    let cnt = max 1 (length vals)
        initVals = if null vals then [VNull] else vals
    arr <- newArray (0, cnt - 1) VNull
    forM_ (zip [0 ..] initVals) $ \(i, v) -> writeArray arr i v
    modifyIORef' objsRef (IM.insert hid arr)
    return hid

-- | Allocate a GC heap object of @count@ slots copied from @mem[src .. src + count - 1]@.
allocGCHeapFromMem :: MemoryPool -> MemIndex -> Int -> IO HeapRef
allocGCHeapFromMem mem !src !cnt = do
    let slotCnt = max 1 cnt
        (GCHeap objsRef nextRef _) = mpHeap mem
    hid <- readIORef nextRef
    writeIORef nextRef (hid + 1)
    arr <- newArray (0, slotCnt - 1) VNull
    forM_ [0 .. slotCnt - 1] $ \i -> do
        v <- readMemPool mem (src + i)
        writeArray arr i v
    modifyIORef' objsRef (IM.insert hid arr)
    return hid

-- | Read slot @off@ from heap object @hid@ (returns 'VNull' for null or invalid refs).
readGCHeap :: GCHeap -> HeapRef -> Int -> IO Value
readGCHeap _ 0 _ = return VNull
readGCHeap (GCHeap objsRef _ _) !hid !off = do
    objs <- readIORef objsRef
    case IM.lookup hid objs of
        Just arr -> readArray arr off
        Nothing -> return VNull

-- | Write @val@ to slot @off@ of heap object @hid@.
writeGCHeap :: GCHeap -> HeapRef -> Int -> Value -> IO ()
writeGCHeap _ 0 _ _ = return ()
writeGCHeap (GCHeap objsRef _ _) !hid !off val = do
    objs <- readIORef objsRef
    case IM.lookup hid objs of
        Just arr -> writeArray arr off val
        Nothing -> return ()

-- | Record array @(leftBound, isDownto)@ metadata for a GC heap allocation.
setGCHeapBounds :: GCHeap -> HeapRef -> Int -> Bool -> IO ()
setGCHeapBounds _ 0 _ _ = return ()
setGCHeapBounds (GCHeap _ _ bndsRef) !hid !lo !bd =
    modifyIORef' bndsRef (IM.insert hid (lo, bd))

-- | Look up array @(leftBound, isDownto)@ metadata for a GC heap allocation.
getGCHeapBounds :: GCHeap -> HeapRef -> IO (Maybe (Int, Bool))
getGCHeapBounds _ 0 = return Nothing
getGCHeapBounds (GCHeap _ _ bndsRef) !hid =
    IM.lookup hid <$> readIORef bndsRef

-- | Release a heap object from the GC heap (no-op for null).
freeGCHeap :: GCHeap -> HeapRef -> IO ()
freeGCHeap _ 0 = return ()
freeGCHeap (GCHeap objsRef _ bndsRef) !hid = do
    modifyIORef' objsRef (IM.delete hid)
    modifyIORef' bndsRef (IM.delete hid)

-- | The Memory Pool stores unboxed scalars, boxed composite values, and
-- a flat mutable next-delta buffer for zero-allocation signal updates.
data MemoryPool = MemoryPool
    { mpInts :: !(IOUArray MemIndex Int)
    , mpReals :: !(IOUArray MemIndex Double)
    , mpCompos :: !(IOArray MemIndex Value)
    , mpTags :: !(IOUArray MemIndex Word8)
    , mpNextVals :: !(IOArray MemIndex Value)
    , mpNextInts :: !(IOUArray MemIndex Int)
    , mpNextTags :: !(IOUArray MemIndex Word8)
    , mpHasPending :: !(IOUArray MemIndex Word8)
    , mpDirtyQueue :: !(IOUArray Int MemIndex)
    , mpDirtyCount :: !(IORef Int)
    , mpEventBuffer :: !(IOUArray Int MemIndex)
    , mpEventCount :: !(IORef Int)
    , mpEventFlags :: !(IOUArray MemIndex Word8)
    , mpCombNodeDirty :: !(IOUArray Int Word8)
    , mpCombLevelDirty :: !(IOUArray Int Word8)
    , mpCombLevelCount :: !(IOUArray Int Int)
    , mpCombLevelQueue :: !(IOUArray Int Int)
    , mpCombOldTags :: !(IOUArray MemIndex Word8)
    , mpCombOldInts :: !(IOUArray MemIndex Int)
    , mpCombOldVals :: !(IOArray MemIndex Value)
    , mpLastEvent :: !(IOUArray MemIndex Time)
    , mpLastActive :: !(IOUArray MemIndex Time)
    , mpLastValInt :: !(IOUArray MemIndex Int)
    , mpLastValTag :: !(IOUArray MemIndex Word8)
    , mpLastValCompos :: !(IOArray MemIndex Value)
    , mpLastTrans :: !(IOUArray MemIndex Int)
    , mpActiveDelta :: !(IOUArray MemIndex Delta)
    , mpEventDelta :: !(IOUArray MemIndex Delta)
    , mpClockDomain :: !(IOUArray MemIndex Int)
    , mpWordsPerDomain :: !(IORef Int)
    , mpClockActiveMask :: !(IOUArray Int Word64)
    , mpClockStaticMask :: !(IOUArray Int Word64)
    , mpClockRisingMask :: !(IOUArray Int Word64)
    , mpBreakPending :: !(IORef Word8)
    , mpHeap :: !GCHeap
    , mpVecWords :: !(IOUArray Int Word64)
    , mpNextVecWords :: !(IOUArray Int Word64)
    , mpLastVecWords :: !(IOUArray Int Word64)
    , mpCombOldVecWords :: !(IOUArray Int Word64)
    , mpVecWordOff :: !(IOUArray MemIndex Int)
    , mpVecWordCnt :: !(IOUArray MemIndex Int)
    , mpVecWidth :: !(IOUArray MemIndex Int)
    , mpVecKind :: !(IOUArray MemIndex Word8)
    , mpVecNextOff :: !(IOUArray MemIndex Int)
    , mpVecLastOff :: !(IOUArray MemIndex Int)
    , mpVecCombOldOff :: !(IOUArray MemIndex Int)
    , mpVecElemWords :: !(IOUArray MemIndex Int)
    , mpVecArrLen :: !(IOUArray MemIndex Int)
    , mpVecSliceScratch :: !(IOUArray Int Word64)
    , mpVecOldScratch :: !(IOUArray Int Word64)
    , mpVecLayout :: !VecLayout
    }

-- | Allocate and initialize a new Memory Pool with the given bounds.
newMemoryPool :: (MemIndex, MemIndex) -> IO MemoryPool
newMemoryPool b = newMemoryPoolWithVecs b emptyVecLayout

-- | Allocate and initialize a new Memory Pool with unboxed vector pools
-- sized according to @vl@.
newMemoryPoolWithVecs :: (MemIndex, MemIndex) -> VecLayout -> IO MemoryPool
newMemoryPoolWithVecs b@(minIdx, maxIdx) vl = do
    ints <- newArray b 0
    reals <- newArray b 0.0
    compos <- newArray b VNull
    tags <- newArray b 1
    nextVals <- newArray b VNull
    nextInts <- newArray b 0
    nextTags <- newArray b 0
    hasPending <- newArray b 0
    let queueSize = max 1024 (maxIdx - minIdx + 1)
    dirtyQueue <- newArray (0, queueSize) 0
    dirtyCount <- newIORef 0
    eventBuffer <- newArray (0, queueSize) 0
    eventCount <- newIORef 0
    eventFlags <- newArray b 0
    let nodeSize = max 4096 (maxIdx - minIdx + 1)
    combNodeDirty <- newArray (0, nodeSize) 0
    combLevelDirty <- newArray (0, 2048) 0
    combLevelCount <- newArray (0, 2048) 0
    combLevelQueue <- newArray (0, 1048575) 0
    combOldTags <- newArray b 0
    combOldInts <- newArray b 0
    combOldVals <- newArray b VNull
    lastEvent <- newArray b 0
    lastActive <- newArray b 0
    lastValInt <- newArray b 0
    lastValTag <- newArray b 1
    lastValCompos <- newArray b VNull
    lastTrans <- newArray b 0
    activeDelta <- newArray b (-1)
    eventDelta <- newArray b (-1)
    clockDomain <- newArray b (-1)
    wordsPerDomain <- newIORef 1
    clockActiveMask <- newArray (0, 4095) 0
    clockStaticMask <- newArray (0, 4095) 0
    clockRisingMask <- newArray (0, 4095) 0
    breakPending <- newIORef 0
    gcHeap <- newGCHeap
    vecWords <- newArray (0, max 0 (vlTotalWords vl - 1)) 0
    nextVecWords <- newArray (0, max 0 (vlNextTotalWords vl - 1)) 0
    lastVecWords <- newArray (0, max 0 (vlLastTotalWords vl - 1)) 0
    combOldVecWords <- newArray (0, max 0 (vlCombOldTotalWords vl - 1)) 0
    vecWordOff <- newArray b (-1)
    vecWordCnt <- newArray b 0
    vecWidth <- newArray b (-1)
    vecKind <- newArray b 255
    vecNextOff <- newArray b (-1)
    vecLastOff <- newArray b (-1)
    vecCombOldOff <- newArray b (-1)
    vecElemWords <- newArray b 0
    vecArrLen <- newArray b 0
    vecSliceScratch <- newArray (0, 63) 0
    vecOldScratch <- newArray (0, 63) 0
    -- Mark every lowered vector/vector-array register with its canonical tag and populate flat offset tables
    forM_ (IM.toList (vlRegs vl)) $ \(reg, info) ->
        when (reg >= minIdx && reg <= maxIdx) $ do
            writeArray tags reg $ case vsiKind info of
                VecBit -> TagVecBit
                VecLogic -> TagVecLogic
            writeArray vecWordOff reg (vsiWordOff info)
            writeArray vecWordCnt reg (vsiWordCount info)
            writeArray vecWidth reg (vsiWidth info)
            writeArray vecKind reg $ case vsiKind info of
                VecBit -> 0
                VecLogic -> 1
    forM_ (IM.toList (vlVecArrays vl)) $ \(reg, info) ->
        when (reg >= minIdx && reg <= maxIdx) $ do
            writeArray tags reg $ case vaiKind info of
                VecBit -> TagVecArrayBit
                VecLogic -> TagVecArrayLogic
            writeArray vecWordOff reg (vaiWordOff info)
            writeArray vecWordCnt reg (vaiTotalWords info)
            writeArray vecWidth reg (vaiElemWidth info)
            writeArray vecElemWords reg (vaiElemWords info)
            writeArray vecArrLen reg (vaiArrayLen info)
            writeArray vecKind reg $ case vaiKind info of
                VecBit -> 0
                VecLogic -> 1
    forM_ (IM.toList (vlNextOff vl)) $ \(reg, off) ->
        when (reg >= minIdx && reg <= maxIdx) $
            writeArray vecNextOff reg off
    forM_ (IM.toList (vlLastOff vl)) $ \(reg, off) ->
        when (reg >= minIdx && reg <= maxIdx) $
            writeArray vecLastOff reg off
    forM_ (IM.toList (vlCombOldOff vl)) $ \(reg, off) ->
        when (reg >= minIdx && reg <= maxIdx) $
            writeArray vecCombOldOff reg off
    return $
        MemoryPool
            ints
            reals
            compos
            tags
            nextVals
            nextInts
            nextTags
            hasPending
            dirtyQueue
            dirtyCount
            eventBuffer
            eventCount
            eventFlags
            combNodeDirty
            combLevelDirty
            combLevelCount
            combLevelQueue
            combOldTags
            combOldInts
            combOldVals
            lastEvent
            lastActive
            lastValInt
            lastValTag
            lastValCompos
            lastTrans
            activeDelta
            eventDelta
            clockDomain
            wordsPerDomain
            clockActiveMask
            clockStaticMask
            clockRisingMask
            breakPending
            gcHeap
            vecWords
            nextVecWords
            lastVecWords
            combOldVecWords
            vecWordOff
            vecWordCnt
            vecWidth
            vecKind
            vecNextOff
            vecLastOff
            vecCombOldOff
            vecElemWords
            vecArrLen
            vecSliceScratch
            vecOldScratch
            vl

-- | Load initial packed @Word64@ values for lowered vector registers into the
-- main vector pool and (when tracked) the @'last_value@ vector shadow pool.
initMemoryPoolVecs :: MemoryPool -> [(MemIndex, [Word64])] -> IO ()
initMemoryPoolVecs mem initVecs = do
    let vl = mpVecLayout mem
        vWords = mpVecWords mem
        lWords = mpLastVecWords mem
        offOf reg = case (IM.lookup reg (vlRegs vl), IM.lookup reg (vlVecArrays vl)) of
            (Just info, _) -> Just (vsiWordOff info)
            (_, Just ainfo) -> Just (vaiWordOff ainfo)
            _ -> Nothing
    forM_ initVecs $ \(reg, ws) ->
        case offOf reg of
            Nothing -> return ()
            Just off -> do
                let !mLast = IM.lookup reg (vlLastOff vl)
                    writeLoop :: Int -> [Word64] -> IO ()
                    writeLoop !_ [] = return ()
                    writeLoop !k (w : rest) = do
                        unsafeWriteArray vWords (off + k) w
                        case mLast of
                            Just lOff -> unsafeWriteArray lWords (lOff + k) w
                            Nothing -> return ()
                        writeLoop (k + 1) rest
                writeLoop 0 ws

-- | Helper to read a value from the dynamic memory pool.
{-# INLINE readMemPool #-}
readMemPool :: MemoryPool -> MemIndex -> IO Value
readMemPool mem !idx
    | idx >= 0 = do
        tag <- unsafeReadArray (mpTags mem) idx
        case tag of
            1 -> VInt <$> unsafeReadArray (mpInts mem) idx
            2 -> do
                b <- unsafeReadArray (mpInts mem) idx
                return $ VBool (b /= 0)
            3 -> VReal <$> unsafeReadArray (mpReals mem) idx
            4 -> VEnum <$> unsafeReadArray (mpInts mem) idx
            5 -> VTime <$> unsafeReadArray (mpInts mem) idx
            6 -> unsafeReadArray (mpCompos mem) idx
            7 -> unsafeReadArray (mpCompos mem) idx
            8 -> unsafeReadArray (mpCompos mem) idx
            10 -> VFile <$> unsafeReadArray (mpInts mem) idx
            11 -> unsafeReadArray (mpCompos mem) idx
            12 -> unsafeReadArray (mpCompos mem) idx
            13 -> (VBit . fromIntegral) <$> unsafeReadArray (mpInts mem) idx
            14 -> (VLogic . toEnum) <$> unsafeReadArray (mpInts mem) idx
            15 -> unsafeReadArray (mpCompos mem) idx
            16 -> unsafeReadArray (mpCompos mem) idx
            17 -> VHeapRef <$> unsafeReadArray (mpInts mem) idx
            18 -> readLoweredVec mem idx
            19 -> readLoweredVec mem idx
            20 -> readLoweredVecArray mem idx
            21 -> readLoweredVecArray mem idx
            _ -> return VNull
    | otherwise = return VNull

-- | Unpack a lowered unboxed 1D vector array from 'mpVecWords' into a boxed 'VArray'.
readLoweredVecArray :: MemoryPool -> MemIndex -> IO Value
readLoweredVecArray mem !idx =
    case IM.lookup idx (vlVecArrays (mpVecLayout mem)) of
        Nothing -> return VNull
        Just info -> do
            let !base = vaiWordOff info
                !ewc = vaiElemWords info
                !n = vaiArrayLen info
                !ew = vaiElemWidth info
                !k = vaiKind info
                !vWords = mpVecWords mem
            elems <- forM [0 .. n - 1] $ \i -> do
                let !eOff = base + i * ewc
                ws <- forM [0 .. ewc - 1] (\j -> unsafeReadArray vWords (eOff + j))
                let !bs = unpackWordsToBytes k ew ws
                return $ case k of
                    VecBit -> VBitVector bs
                    VecLogic -> VLogicVector bs
            return $! VArray elems

-- | Pack a boxed @[Value]@ array of vectors into a lowered vector array in 'mpVecWords'.
writeLoweredVecArray :: MemoryPool -> MemIndex -> [Value] -> IO ()
writeLoweredVecArray mem !idx elems =
    case IM.lookup idx (vlVecArrays (mpVecLayout mem)) of
        Nothing -> return ()
        Just info -> do
            let !base = vaiWordOff info
                !k = vaiKind info
                !ew = vaiElemWidth info
                !n = vaiArrayLen info
                !vWords = mpVecWords mem
                elemBs VecBit (VBitVector bs) = Just bs
                elemBs VecLogic (VLogicVector bs) = Just bs
                elemBs _ _ = Nothing
            case mapM (elemBs k) (take n elems) of
                Just bstrs -> do
                    let ws = packArrayBytesToWords k ew bstrs
                        writeLoop :: Int -> [Word64] -> IO ()
                        writeLoop !_ [] = return ()
                        writeLoop !off (w : rest) = do
                            unsafeWriteArray vWords off w
                            writeLoop (off + 1) rest
                    writeLoop base ws
                Nothing -> return ()

-- | Unpack a lowered unboxed vector register from 'mpVecWords' into a boxed 'Value'.
readLoweredVec :: MemoryPool -> MemIndex -> IO Value
readLoweredVec mem !idx =
    case IM.lookup idx (vlRegs (mpVecLayout mem)) of
        Nothing -> return VNull
        Just info -> do
            let !off = vsiWordOff info
                !nW = vsiWordCount info
                !vWords = mpVecWords mem
            ws <- forM [0 .. nW - 1] (\k -> unsafeReadArray vWords (off + k))
            let !bs = unpackWordsToBytes (vsiKind info) (vsiWidth info) ws
            return $ case vsiKind info of
                VecBit -> VBitVector bs
                VecLogic -> VLogicVector bs

-- | Pack a boxed 'BS.ByteString' into a lowered unboxed vector register in 'mpVecWords'.
writeLoweredVec :: MemoryPool -> MemIndex -> BS.ByteString -> IO ()
writeLoweredVec mem !idx bs =
    case IM.lookup idx (vlRegs (mpVecLayout mem)) of
        Nothing -> return ()
        Just info -> do
            let !off = vsiWordOff info
                !vWords = mpVecWords mem
                ws = packBytesToWords (vsiKind info) (vsiWidth info) bs
                writeLoop :: Int -> [Word64] -> IO ()
                writeLoop !_ [] = return ()
                writeLoop !k (w : rest) = do
                    unsafeWriteArray vWords (off + k) w
                    writeLoop (k + 1) rest
            writeLoop 0 ws

-- | Helper to write a value to the dynamic memory pool.
{-# INLINE writeMemPool #-}
writeMemPool :: MemoryPool -> MemIndex -> Value -> IO ()
writeMemPool mem !idx val
    | idx >= 0 = case val of
        VInt x -> do
            unsafeWriteArray (mpInts mem) idx x
            unsafeWriteArray (mpTags mem) idx 1
        VBool x -> do
            unsafeWriteArray (mpInts mem) idx (if x then 1 else 0)
            unsafeWriteArray (mpTags mem) idx 2
        VReal x -> do
            unsafeWriteArray (mpReals mem) idx x
            unsafeWriteArray (mpTags mem) idx 3
        VEnum x -> do
            unsafeWriteArray (mpInts mem) idx x
            unsafeWriteArray (mpTags mem) idx 4
        VTime x -> do
            unsafeWriteArray (mpInts mem) idx x
            unsafeWriteArray (mpTags mem) idx 5
        VString _ -> do
            unsafeWriteArray (mpCompos mem) idx val
            unsafeWriteArray (mpTags mem) idx 6
        VArray elems -> do
            curTag <- unsafeReadArray (mpTags mem) idx
            if curTag == TagVecArrayBit || curTag == TagVecArrayLogic
                then writeLoweredVecArray mem idx elems
                else do
                    unsafeWriteArray (mpCompos mem) idx val
                    unsafeWriteArray (mpTags mem) idx 7
        VRecordVal _ -> do
            unsafeWriteArray (mpCompos mem) idx val
            unsafeWriteArray (mpTags mem) idx 8
        VFile x -> do
            unsafeWriteArray (mpInts mem) idx x
            unsafeWriteArray (mpTags mem) idx 10
        VProtectedVal _ -> do
            unsafeWriteArray (mpCompos mem) idx val
            unsafeWriteArray (mpTags mem) idx 11
        VLogicVector bs -> do
            curTag <- unsafeReadArray (mpTags mem) idx
            if curTag == TagVecLogic
                then writeLoweredVec mem idx bs
                else do
                    unsafeWriteArray (mpCompos mem) idx val
                    unsafeWriteArray (mpTags mem) idx 12
        VBit x -> do
            unsafeWriteArray (mpInts mem) idx (fromIntegral x)
            unsafeWriteArray (mpTags mem) idx 13
        VLogic x -> do
            unsafeWriteArray (mpInts mem) idx (fromEnum x)
            unsafeWriteArray (mpTags mem) idx 14
        VBitVector bs -> do
            curTag <- unsafeReadArray (mpTags mem) idx
            if curTag == TagVecBit
                then writeLoweredVec mem idx bs
                else do
                    unsafeWriteArray (mpCompos mem) idx val
                    unsafeWriteArray (mpTags mem) idx 15
        VMirrorVal _ -> do
            unsafeWriteArray (mpCompos mem) idx val
            unsafeWriteArray (mpTags mem) idx 16
        VHeapRef x -> do
            unsafeWriteArray (mpInts mem) idx x
            unsafeWriteArray (mpTags mem) idx 17
        VNull -> do
            unsafeWriteArray (mpTags mem) idx 0
    | otherwise = return ()

-- | Check a single clock guard condition directly against unboxed memory arrays.
{-# INLINE checkGuardCondIO #-}
checkGuardCondIO :: MemoryPool -> GuardCond -> IO Bool
checkGuardCondIO mem (!sig, expectedVal)
    | sig < 0 = return False
    | otherwise = case expectedVal of
        VLogic l -> do
            tag <- unsafeReadArray (mpTags mem) sig
            if tag == TagLogic || tag == TagEnum
                then (== fromEnum l) <$> unsafeReadArray (mpInts mem) sig
                else return False
        VBit b -> do
            tag <- unsafeReadArray (mpTags mem) sig
            if tag == TagBit || tag == TagEnum
                then (== fromIntegral b) <$> unsafeReadArray (mpInts mem) sig
                else return False
        VBool b -> do
            tag <- unsafeReadArray (mpTags mem) sig
            if tag == TagBool || tag == TagEnum
                then ((== b) . (/= 0)) <$> unsafeReadArray (mpInts mem) sig
                else return False
        VEnum e -> do
            tag <- unsafeReadArray (mpTags mem) sig
            if tag == TagEnum || tag == TagLogic || tag == TagBit
                then (== e) <$> unsafeReadArray (mpInts mem) sig
                else return False
        VInt i -> do
            tag <- unsafeReadArray (mpTags mem) sig
            if tag == TagInt
                then (== i) <$> unsafeReadArray (mpInts mem) sig
                else return False
        _ -> (== expectedVal) <$> readMemPool mem sig

-- | Compare two scalar guard values, equating unboxed 'VLogic'/'VBit' with
-- canonical elaborated 'VEnum' encodings.
{-# INLINE eqGuardValue #-}
eqGuardValue :: Value -> Value -> Bool
eqGuardValue (VLogic l) (VEnum e) = fromEnum l == e
eqGuardValue (VEnum e) (VLogic l) = e == fromEnum l
eqGuardValue (VBit b) (VEnum e) = fromIntegral b == e
eqGuardValue (VEnum e) (VBit b) = e == fromIntegral b
eqGuardValue (VBool b) (VEnum e) = (if b then 1 else 0) == e
eqGuardValue (VEnum e) (VBool b) = e == (if b then 1 else 0)
eqGuardValue a b = a == b

-- | Check if any guard condition is satisfied directly in memory without boxing.
{-# INLINE isGuardActiveMem #-}
isGuardActiveMem :: MemoryPool -> [GuardCond] -> IO Bool
isGuardActiveMem mem = go
    where
        go [] = return False
        go (c : rest) = do
            ok <- checkGuardCondIO mem c
            if ok then return True else go rest

-- | Helper: check if any guard condition is satisfied given memory and current update
{-# INLINE isGuardActive #-}
isGuardActive :: MemoryPool -> MemIndex -> Value -> [GuardCond] -> IO Bool
isGuardActive mem currentSig currentVal = checkCond
    where
        checkCond [] = return False
        checkCond (c@(sig, expectedVal) : rest)
            | sig == currentSig =
                if eqGuardValue currentVal expectedVal then return True else checkCond rest
            | otherwise = do
                ok <- checkGuardCondIO mem c
                if ok then return True else checkCond rest

-- | Update dynamic clock gating active sets directly from memory when a guard signal changes.
{-# INLINE updateGuardListenersClockActiveMem #-}
updateGuardListenersClockActiveMem
    :: MemoryPool
    -> MemIndex
    -> GuardListenerMap
    -> ClockProcessMap
    -> IO ClockProcessMap
updateGuardListenersClockActiveMem mem !target guardListeners clockActive
    | Just listeners <- IM.lookup target guardListeners = do
        wordsPerDomain <- readIORef (mpWordsPerDomain mem)
        let step acc (clkSig, pid, allConds) = do
                active <- isGuardActiveMem mem allConds
                domain <- unsafeReadArray (mpClockDomain mem) clkSig
                when (domain >= 0) $ do
                    let !offset = domain * wordsPerDomain + (pid `unsafeShiftR` 6)
                        !mask = 1 `unsafeShiftL` (pid .&. 63)
                    curr <- unsafeReadArray (mpClockActiveMask mem) offset
                    let !next =
                            if active
                                then curr .|. mask
                                else curr .&. complement mask
                    unsafeWriteArray (mpClockActiveMask mem) offset next
                return $!
                    if active
                        then IM.insertWith IS.union clkSig (IS.singleton pid) acc
                        else IM.adjust (IS.delete pid) clkSig acc
        foldM step clockActive listeners
    | otherwise = return clockActive

-- | Check if a process is active in the flat bitmask for a given clock signal.
{-# INLINE isClockProcessActiveBitmask #-}
isClockProcessActiveBitmask :: MemoryPool -> MemIndex -> ProcessID -> IO Bool
isClockProcessActiveBitmask mem !clkSig !pid = do
    domain <- unsafeReadArray (mpClockDomain mem) clkSig
    if domain < 0
        then return True
        else do
            wordsPerDomain <- readIORef (mpWordsPerDomain mem)
            let !offset = domain * wordsPerDomain + (pid `unsafeShiftR` 6)
                !mask = 1 `unsafeShiftL` (pid .&. 63)
            w <- unsafeReadArray (mpClockActiveMask mem) offset
            return ((w .&. mask) /= 0)

-- | Helper: update dynamic clock gating active sets when a guard/enable signal changes value
{-# INLINE updateGuardListenersClockActive #-}
updateGuardListenersClockActive
    :: MemoryPool
    -> MemIndex
    -> Value
    -> GuardListenerMap
    -> ClockProcessMap
    -> IO ClockProcessMap
updateGuardListenersClockActive mem target _newVal =
    updateGuardListenersClockActiveMem mem target

{-# INLINE pushEventBuffer #-}
pushEventBuffer :: MemoryPool -> MemIndex -> IO ()
pushEventBuffer mem !target = do
    flg <- unsafeReadArray (mpEventFlags mem) target
    when (flg == 0) $ do
        unsafeWriteArray (mpEventFlags mem) target 1
        cnt <- readIORef (mpEventCount mem)
        unsafeWriteArray (mpEventBuffer mem) cnt target
        writeIORef (mpEventCount mem) (cnt + 1)

-- | Fast check if a signal was active in the specified delta cycle.
{-# INLINE isSignalActiveMem #-}
isSignalActiveMem :: MemoryPool -> MemIndex -> Delta -> IO Bool
isSignalActiveMem mem !sig !curDelta = do
    d <- unsafeReadArray (mpActiveDelta mem) sig
    return (d == curDelta)

-- | Fast check if a tag represents a composite value.
{-# INLINE isComposTag #-}
isComposTag :: Word8 -> Bool
isComposTag !t =
    t == TagLogicVector || t == TagBitVector || t == TagArray || t == TagRecord

-- | Fast check if a tag represents a scalar value.
{-# INLINE isScalarTag #-}
isScalarTag :: Word8 -> Bool
isScalarTag !t =
    t == TagLogic || t == TagBit || t == TagInt || t == TagBool || t == TagEnum

-- | Fast check if a signal had an event in the specified delta cycle.
{-# INLINE isSignalEventMem #-}
isSignalEventMem :: MemoryPool -> MemIndex -> Delta -> IO Bool
isSignalEventMem mem !sig !curDelta = do
    d <- unsafeReadArray (mpEventDelta mem) sig
    return (d == curDelta)

-- | Unboxed recording of a signal event in the flat MemoryPool.
{-# INLINE recordSignalEventMem #-}
recordSignalEventMem
    :: MemoryPool
    -> MemIndex
    -> Time
    -> Delta
    -> Word8
    -> Int
    -> IO ()
recordSignalEventMem mem !sig !curTime !curDelta !oldTag !oldVal = do
    unsafeWriteArray (mpActiveDelta mem) sig curDelta
    unsafeWriteArray (mpEventDelta mem) sig curDelta
    unsafeWriteArray (mpLastActive mem) sig curTime
    unsafeWriteArray (mpLastEvent mem) sig curTime
    unsafeWriteArray (mpLastValTag mem) sig oldTag
    unsafeWriteArray (mpLastValInt mem) sig oldVal
    oldTrans <- unsafeReadArray (mpLastTrans mem) sig
    unsafeWriteArray (mpLastTrans mem) sig (if oldTrans == 0 then 1 else 0)

-- | Recording of a composite signal event in the flat MemoryPool.
{-# INLINE recordSignalEventComposMem #-}
recordSignalEventComposMem
    :: MemoryPool
    -> MemIndex
    -> Time
    -> Delta
    -> Word8
    -> Value
    -> IO ()
recordSignalEventComposMem mem !sig !curTime !curDelta !oldTag !oldVal = do
    unsafeWriteArray (mpActiveDelta mem) sig curDelta
    unsafeWriteArray (mpEventDelta mem) sig curDelta
    unsafeWriteArray (mpLastActive mem) sig curTime
    unsafeWriteArray (mpLastEvent mem) sig curTime
    unsafeWriteArray (mpLastValTag mem) sig oldTag
    unsafeWriteArray (mpLastValCompos mem) sig oldVal
    oldTrans <- unsafeReadArray (mpLastTrans mem) sig
    unsafeWriteArray (mpLastTrans mem) sig (if oldTrans == 0 then 1 else 0)

-- | Recording of active-only status without value change in the flat MemoryPool.
{-# INLINE recordSignalActiveOnlyMem #-}
recordSignalActiveOnlyMem
    :: MemoryPool
    -> MemIndex
    -> Time
    -> Delta
    -> IO ()
recordSignalActiveOnlyMem mem !sig !curTime !curDelta = do
    unsafeWriteArray (mpActiveDelta mem) sig curDelta
    unsafeWriteArray (mpLastActive mem) sig curTime
    oldTrans <- unsafeReadArray (mpLastTrans mem) sig
    unsafeWriteArray (mpLastTrans mem) sig (if oldTrans == 0 then 1 else 0)
