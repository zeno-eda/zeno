{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.Monad
-- Description : Simulation monad stack and core state operations
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the 'SimM' monad stack and foundational primitives
-- for state access, process inspection, memory index resolution, and register I/O.
module Zeno.Execution.Monad
    ( -- * Monad Stack
      SimM
    , runSimM

      -- * State and Process Accessors
    , getSimState
    , modifySimState
    , putSimState
    , getProcess
    , modifyProcess
    , putProcess
    , wakeProcesses

      -- * Memory Index Resolution
    , resolveIdxM
    , resolveIdxIO

      -- * Register Access
    , readReg
    , writeReg
    , readRegResolved
    , writeRegResolved

      -- * Vector Access
    , readBitVec
    , readLogicVec
    , toBitVecBytes
    , toLogicVecBytes

      -- * Signal Updates
    , updateSignalM
    , forceValue

      -- * Typed Register Operations
    , MemScalar (..)
    , readIntM
    , writeIntM
    , readBoolM
    , writeBoolM
    , readRealM
    , writeRealM
    , readEnumM
    , writeEnumM
    , readTimeM
    , writeTimeM
    , readFileM
    , writeFileM

      -- * Fast IO Unboxed Accessors
    , readRealIO
    , readIntIO

      -- * Built-in Math Operators
    , evalMath1
    , evalMath2
    )
where

-- Standard Libraries
import Control.Monad (foldM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.State.Strict (StateT, gets, modify', runStateT)
import Data.Array.IO (readArray, writeArray)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word8)

import Zeno.Compat.IO (unsafeReadArray)
-- Zeno Modules
import Zeno.Elaboration.IR
    ( Logic9 (..)
    , MathOp1 (..)
    , MathOp2 (..)
    , MemIndex
    , ProcessID
    , Value (..)
    , charToLogic9
    , logic9ToWord8
    )
import Zeno.Execution.Types
    ( MemoryPool (..)
    , Process
    , ProcessG (..)
    , ProcessState (..)
    , ProcessTable (..)
    , SignalHistory (..)
    , SignalSet
    , SimState (..)
    , pushEventBuffer
    , readMemPool
    , readProcessState
    , recordSignalActiveOnlyMem
    , recordSignalEventComposMem
    , recordSignalEventMem
    , updateGuardListenersClockActive
    , writeMemPool
    , writeProcessState
    , pattern TagArray
    , pattern TagBit
    , pattern TagBool
    , pattern TagEnum
    , pattern TagFile
    , pattern TagInt
    , pattern TagLogic
    , pattern TagLogicVector
    , pattern TagReal
    , pattern TagRecord
    , pattern TagTime
    )

-- | The Simulation Monad stack: Reader over MemoryPool, State over (SimState, Process)
type SimM a = StateT (SimState, Process) (ReaderT MemoryPool IO) a

-- | Execute a SimM computation given initial state and memory pool
runSimM :: MemoryPool -> SimState -> Process -> SimM a -> IO (a, (SimState, Process))
runSimM mem st proc m = runReaderT (runStateT m (st, proc)) mem

-- | Read the current simulation state
getSimState :: SimM SimState
getSimState = gets fst

-- | Apply an update function strictly to the simulation state
modifySimState :: (SimState -> SimState) -> SimM ()
modifySimState f = modify' (\(s, p) -> let !s' = f s in (s', p))

-- | Replace the current simulation state strictly
putSimState :: SimState -> SimM ()
putSimState !s = modify' (\(_, p) -> (s, p))

-- | Read the currently running process
getProcess :: SimM Process
getProcess = gets snd

-- | Apply an update function strictly to the current process
modifyProcess :: (Process -> Process) -> SimM ()
modifyProcess f = modify' (\(s, p) -> let !p' = f p in (s, p'))

-- | Replace the currently running process strictly
putProcess :: Process -> SimM ()
putProcess !p = modify' (\(s, _) -> (s, p))

-- | Wake processes that are sensitive to a signal update
wakeProcesses :: SimState -> SignalSet -> SimState
wakeProcesses state pids
    | IS.null pids = state
    | otherwise = state{simReadySet = IS.union (simReadySet state) pids}

-- | Resolve a memory index in SimM (handles global vs. local/stack indices and signal references)
resolveIdxM :: MemIndex -> SimM MemIndex
resolveIdxM i | i >= 0 = return i
resolveIdxM i = do
    proc <- getProcess
    let !physIdx = procFrameBase proc + abs i - 1
    if not (IS.null (procSignalParams proc)) && IS.member (abs i) (procSignalParams proc)
        then ask >>= \mem -> liftIO $ unsafeReadArray (mpInts mem) physIdx
        else return physIdx

-- | Resolve a memory index in IO given process frame base and signal parameters
{-# INLINE resolveIdxIO #-}
resolveIdxIO :: MemoryPool -> Process -> MemIndex -> IO MemIndex
resolveIdxIO _ _ i | i >= 0 = return i
resolveIdxIO mem proc i
    | not (IS.null (procSignalParams proc)) && IS.member (abs i) (procSignalParams proc) =
        unsafeReadArray (mpInts mem) physIdx
    | otherwise = return physIdx
    where
        !physIdx = procFrameBase proc + abs i - 1

-- | Read a value from a register (resolving negative indices)
readReg :: MemIndex -> SimM Value
readReg i | i >= 0 = do
    mem <- ask
    liftIO $ readMemPool mem i
readReg i = do
    mem <- ask
    idx <- resolveIdxM i
    liftIO $ readMemPool mem idx

-- | Write a value to a register (resolving negative indices)
writeReg :: MemIndex -> Value -> SimM ()
writeReg i v | i >= 0 = do
    mem <- ask
    let !v' = forceValue v
    liftIO $ writeMemPool mem i v'
writeReg i v = do
    mem <- ask
    idx <- resolveIdxM i
    let !v' = forceValue v
    liftIO $ writeMemPool mem idx v'

-- | Read a value from an already resolved physical register index
readRegResolved :: MemIndex -> SimM Value
readRegResolved idx = do
    mem <- ask
    liftIO $ readMemPool mem idx

-- | Write a value to an already resolved physical register index
writeRegResolved :: MemIndex -> Value -> SimM ()
writeRegResolved idx v = do
    mem <- ask
    let !v' = forceValue v
    liftIO $ writeMemPool mem idx v'

-- | Convert a Value to a packed ByteString of bit values (0 or 1)
toBitVecBytes :: Value -> BS.ByteString
toBitVecBytes v = case v of
    VBitVector bs -> bs
    VArray vals -> BS.pack (map toBitByte vals)
    VString s -> BS.pack (map (\c -> if c == '1' then 1 else 0) (T.unpack s))
    _ -> BS.empty
    where
        toBitByte (VBit b) = b
        toBitByte (VEnum e) = if e == 3 || e == 1 then 1 else 0
        toBitByte (VInt n) = if n /= 0 then 1 else 0
        toBitByte (VLogic l) = if l == L_1 || l == L_H then 1 else 0
        toBitByte _ = 0

-- | Convert a Value to a packed ByteString of logic values (std_logic 9-state ordinal)
toLogicVecBytes :: Value -> BS.ByteString
toLogicVecBytes v = case v of
    VLogicVector bs -> bs
    VArray vals -> BS.pack (map toLogicByte vals)
    VString s -> BS.pack (map (logic9ToWord8 . charToLogic9) (T.unpack s))
    _ -> BS.empty
    where
        toLogicByte (VLogic l) = logic9ToWord8 l
        toLogicByte (VEnum e) = fromIntegral e
        toLogicByte (VBit b) = if b == 1 then 3 else 2
        toLogicByte (VInt n) = if n /= 0 then 3 else 2
        toLogicByte _ = 0

-- | Read a register as a bit ByteString
readBitVec :: MemIndex -> SimM BS.ByteString
readBitVec = fmap toBitVecBytes . readReg

-- | Read a register as a logic ByteString
readLogicVec :: MemIndex -> SimM BS.ByteString
readLogicVec = fmap toLogicVecBytes . readReg

-- | Force spine evaluation of composite values to prevent space leaks
forceValue :: Value -> Value
forceValue v = case v of
    VArray vals -> length vals `seq` v
    VLogicVector bs -> BS.length bs `seq` v
    VBitVector bs -> BS.length bs `seq` v
    VRecordVal m -> IM.size m `seq` v
    VMirrorVal m -> Map.size m `seq` v
    _ -> v

-- | Update a signal register and record an event if the value changed
updateSignalM :: MemIndex -> Value -> SimM ()
updateSignalM i newVal = do
    target <- resolveIdxM i
    oldVal <- readReg target
    let hasEvent = newVal /= oldVal
    writeReg target newVal
    state <- getSimState
    mem <- ask
    let curTime = simTime state
        curDelta = simDelta state
    when hasEvent $ liftIO $ pushEventBuffer mem target
    !clockActive' <-
        if hasEvent
            then
                liftIO $
                    updateGuardListenersClockActive
                        mem
                        target
                        newVal
                        (simGuardListeners state)
                        (simClockActiveProcs state)
            else return (simClockActiveProcs state)
    liftIO $ do
        oldTag <- unsafeReadArray (mpTags mem) target
        if hasEvent
            then do
                if oldTag == TagLogicVector || oldTag == TagArray || oldTag == TagRecord
                    then recordSignalEventComposMem mem target curTime curDelta oldTag oldVal
                    else do
                        oldInt <- unsafeReadArray (mpInts mem) target
                        recordSignalEventMem mem target curTime curDelta oldTag oldInt
            else recordSignalActiveOnlyMem mem target curTime curDelta
    putSimState (state{simClockActiveProcs = clockActive'})

-- | Typeclass for unboxed scalar values stored in 'MemoryPool'.
class MemScalar a where
    readScalarIO :: MemoryPool -> MemIndex -> IO a
    writeScalarIO :: MemoryPool -> MemIndex -> a -> IO ()
    writeScalarTaggedIO :: MemoryPool -> MemIndex -> Word8 -> a -> IO ()

    {-# INLINE readScalarM #-}
    readScalarM :: MemIndex -> SimM a
    readScalarM r = do
        idx <- resolveIdxM r
        mem <- ask
        liftIO $ readScalarIO mem idx

    {-# INLINE writeScalarM #-}
    writeScalarM :: MemIndex -> a -> SimM ()
    writeScalarM r val = do
        idx <- resolveIdxM r
        mem <- ask
        liftIO $ writeScalarIO mem idx val

    {-# INLINE writeScalarTaggedM #-}
    writeScalarTaggedM :: Word8 -> MemIndex -> a -> SimM ()
    writeScalarTaggedM tag r val = do
        idx <- resolveIdxM r
        mem <- ask
        liftIO $ writeScalarTaggedIO mem idx tag val

instance MemScalar Int where
    {-# INLINE readScalarIO #-}
    readScalarIO mem = readArray (mpInts mem)
    {-# INLINE writeScalarTaggedIO #-}
    writeScalarTaggedIO mem idx tag val = do
        writeArray (mpInts mem) idx val
        writeArray (mpTags mem) idx tag
    {-# INLINE writeScalarIO #-}
    writeScalarIO mem idx = writeScalarTaggedIO mem idx TagInt

instance MemScalar Double where
    {-# INLINE readScalarIO #-}
    readScalarIO mem = readArray (mpReals mem)
    {-# INLINE writeScalarTaggedIO #-}
    writeScalarTaggedIO mem idx tag val = do
        writeArray (mpReals mem) idx val
        writeArray (mpTags mem) idx tag
    {-# INLINE writeScalarIO #-}
    writeScalarIO mem idx = writeScalarTaggedIO mem idx TagReal

instance MemScalar Bool where
    {-# INLINE readScalarIO #-}
    readScalarIO mem idx = (/= 0) <$> readArray (mpInts mem) idx
    {-# INLINE writeScalarTaggedIO #-}
    writeScalarTaggedIO mem idx tag val = do
        writeArray (mpInts mem) idx (if val then 1 else 0)
        writeArray (mpTags mem) idx tag
    {-# INLINE writeScalarIO #-}
    writeScalarIO mem idx = writeScalarTaggedIO mem idx TagBool

instance MemScalar Logic9 where
    {-# INLINE readScalarIO #-}
    readScalarIO mem idx = toEnum <$> readArray (mpInts mem) idx
    {-# INLINE writeScalarTaggedIO #-}
    writeScalarTaggedIO mem idx tag val = do
        writeArray (mpInts mem) idx (fromEnum val)
        writeArray (mpTags mem) idx tag
    {-# INLINE writeScalarIO #-}
    writeScalarIO mem idx = writeScalarTaggedIO mem idx TagLogic

instance MemScalar Word8 where
    {-# INLINE readScalarIO #-}
    readScalarIO mem idx = fromIntegral <$> readArray (mpInts mem) idx
    {-# INLINE writeScalarTaggedIO #-}
    writeScalarTaggedIO mem idx tag val = do
        writeArray (mpInts mem) idx (fromIntegral val)
        writeArray (mpTags mem) idx tag
    {-# INLINE writeScalarIO #-}
    writeScalarIO mem idx = writeScalarTaggedIO mem idx TagBit

-- | Read an Int from a register
readIntM :: MemIndex -> SimM Int
readIntM = readScalarM

-- | Write an Int to a register
writeIntM :: MemIndex -> Int -> SimM ()
writeIntM = writeScalarM

-- | Read a Bool from a register
readBoolM :: MemIndex -> SimM Bool
readBoolM = readScalarM

-- | Write a Bool to a register
writeBoolM :: MemIndex -> Bool -> SimM ()
writeBoolM = writeScalarM

-- | Read a Real from a register
readRealM :: MemIndex -> SimM Double
readRealM = readScalarM

-- | Write a Real to a register
writeRealM :: MemIndex -> Double -> SimM ()
writeRealM = writeScalarM

-- | Read an Enum ordinal from a register
readEnumM :: MemIndex -> SimM Int
readEnumM = readScalarM

-- | Write an Enum ordinal to a register
writeEnumM :: MemIndex -> Int -> SimM ()
writeEnumM = writeScalarTaggedM TagEnum

-- | Read a Time value from a register
readTimeM :: MemIndex -> SimM Int
readTimeM = readScalarM

-- | Write a Time value to a register
writeTimeM :: MemIndex -> Int -> SimM ()
writeTimeM = writeScalarTaggedM TagTime

-- | Read a File handle index from a register
readFileM :: MemIndex -> SimM Int
readFileM = readScalarM

-- | Write a File handle index to a register
writeFileM :: MemIndex -> Int -> SimM ()
writeFileM = writeScalarTaggedM TagFile

-- | Fast read of Real operand: checks tag 3, else tag 1, else boxed pool
{-# INLINE readRealIO #-}
readRealIO :: MemoryPool -> MemIndex -> IO Double
readRealIO mem idx = do
    tag <- readArray (mpTags mem) idx
    case tag of
        TagReal -> readArray (mpReals mem) idx
        TagInt -> fromIntegral <$> readArray (mpInts mem) idx
        _ -> do
            v <- readMemPool mem idx
            case v of
                VReal r -> return r
                VInt i -> return (fromIntegral i)
                _ -> return 0.0

-- | Fast read of Int operand: checks unboxed tags 1/4/5, else boxed pool
{-# INLINE readIntIO #-}
readIntIO :: MemoryPool -> MemIndex -> IO Int
readIntIO mem idx = do
    tag <- readArray (mpTags mem) idx
    if tag == TagInt || tag == TagEnum || tag == TagTime
        then readArray (mpInts mem) idx
        else do
            v <- readMemPool mem idx
            case v of
                VInt i -> return (fromIntegral i)
                VEnum i -> return i
                VTime t -> return (fromIntegral t)
                _ -> return 0

-- | Evaluate 1-argument built-in math functions
{-# INLINE evalMath1 #-}
evalMath1 :: MathOp1 -> Double -> Double
evalMath1 mop !x = case mop of
    MathSin -> sin x
    MathCos -> cos x
    MathTan -> tan x
    MathAsin -> asin x
    MathAcos -> acos x
    MathAtan -> atan x
    MathSinh -> sinh x
    MathCosh -> cosh x
    MathTanh -> tanh x
    MathAsinh -> asinh x
    MathAcosh -> acosh x
    MathAtanh -> atanh x
    MathExp -> exp x
    MathLog -> log x
    MathLog10 -> log x / log 10.0
    MathLog2 -> log x / log 2.0
    MathSqrt -> sqrt x
    MathCbrt -> if x < 0 then -((-x) ** (1.0 / 3.0)) else x ** (1.0 / 3.0)
    MathCeil -> fromIntegral (ceiling x :: Integer)
    MathFloor -> fromIntegral (floor x :: Integer)
    MathRound -> fromIntegral (round x :: Integer)
    MathTrunc -> fromIntegral (truncate x :: Integer)
    MathSign -> if x > 0.0 then 1.0 else if x < 0.0 then -1.0 else 0.0

-- | Evaluate 2-argument built-in math functions
{-# INLINE evalMath2 #-}
evalMath2 :: MathOp2 -> Double -> Double -> Double
evalMath2 mop !x1 !x2 = case mop of
    MathAtan2 -> atan2 x1 x2
    MathRealMax -> max x1 x2
    MathRealMin -> min x1 x2
