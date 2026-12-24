{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- |
-- Module      : Zeno.Execution.StepCompiler.Target
-- Description : Core step target abstractions, slot resolution, and shared memory kernels
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Shared continuation target typeclass ('StepTarget'), compiled subprogram
-- registry, slot/jump/driver resolution helpers, and unboxed memory kernels
-- shared by the sequential process and combinatorial DAG step compilers.
module Zeno.Execution.StepCompiler.Target
    ( PureSubprogEntry
    , PureSubprogMap
    , PureSubprogNameMap
    , CompiledSubprogs (..)
    , emptyCompiledSubprogs
    , lookupPureSubprog
    , isPureCompiledSubprog
    , lookupSubprogCS
    , slotBaseIO
    , resolveSlotIO
    , StepTarget (..)
    , combStepToStep
    , failUnsupportedStep
    , failUnsupportedCombStep
    , resolveJumpTarget
    , resolveStaticDriver
    , extendArrayAt
    , vecRegWordOff
    , vecArrWordOff
    , copySlotIO
    , memBinaryInt
    , memBinaryReal
    , memUnaryInt
    , memUnaryReal
    , memRelInt
    , memRelReal
    , memDivInt
    , memDivReal
    , memCopyInt
    , memCopyReal
    , memCopyCompos
    , memMulTimeReal
    , memMulRealTime
    , memDivTimeReal
    , memRelVec
    , memRelVector
    , memDynamicEq
    , memDynamicRel
    , memVecToInteger
    , memVecRel
    , memVecArith
    , memVecDivLike
    , memBitVecBinOp
    , memLogicVecBinOp
    , memBitVecNot
    , memLogicVecNot
    , memReadWrite2
    , memImageIO
    , memValueIO
    , memFixedPkgIO
    , memAllocGC
    , memLoadGCElem
    , memStoreGCElem
    , memLoadGCField
    , memStoreGCField
    , memFreeGC
    , memSetGCBounds
    , andLogicInt
    , orLogicInt
    , xorLogicInt
    , notLogicInt
    , markVecDirtyIO
    , evalDynStartIO
    , evalSliceStartStepIO
    , copyVecWordsFastIO
    )
where

import Control.Monad (when)
import Data.Array (Array, (!))
import Data.Array.IO (IOUArray)
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( unsafeReadArray
    , unsafeWriteArray
    , word64ToBitVec
    , word64ToLogicVec
    )
import Zeno.Elaboration.IR
import Zeno.Execution.FixedPkg (evalFixedPkgPure)
import Zeno.Execution.Format (evalImagePure, evalValuePure)
import Zeno.Execution.LoweredDesign (SlotRef (..), isStaticSlot, unwrapStaticSlot)
import Zeno.Execution.Monad
import Zeno.Execution.Types
import Zeno.Execution.VecOps (vecCopyWordsIO)
import Zeno.Execution.VectorPkg
    ( getVectorLength
    , integerToBitVec
    , integerToLogicVec
    , valToInt
    , valToInt64
    , valToInteger
    , valToWord64
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , emptyVecLayout
    )

-- | Pre-compiled pure subprogram entry: @(Subprogram, staticFrameBase, entryCombStep)@.
type PureSubprogEntry = (Subprogram, MemIndex, CombStep)

-- | Lookup table of pre-compiled pure subprograms indexed by 'SubprogId'.
type PureSubprogMap = IM.IntMap PureSubprogEntry

-- | Lookup table of pre-compiled pure subprograms indexed by rendered/canonical name.
type PureSubprogNameMap = Map.Map T.Text PureSubprogEntry

-- | Registry of pre-compiled subprogram continuations used by the Haskell VM backend.
data CompiledSubprogs = CompiledSubprogs
    { csPureById :: !PureSubprogMap
    , csPureByName :: !PureSubprogNameMap
    , csAllById :: SubprogramMap
    , csAllByName :: SubprogramNameMap
    , csVecLayout :: !VecLayout
    }

-- | Empty 'CompiledSubprogs' registry.
emptyCompiledSubprogs :: CompiledSubprogs
emptyCompiledSubprogs = CompiledSubprogs IM.empty Map.empty IM.empty Map.empty emptyVecLayout

-- | Look up a pre-compiled pure subprogram entry.
lookupPureSubprog :: CompiledSubprogs -> CallTarget -> Maybe PureSubprogEntry
lookupPureSubprog cs (UserSubprog (SubprogId sid) name)
    | sid >= 0, Just res <- IM.lookup sid (csPureById cs) = Just res
    | otherwise = Map.lookup name (csPureByName cs)
lookupPureSubprog _ _ = Nothing

-- | Predicate returning 'True' if a subprogram call target is pure-compiled.
isPureCompiledSubprog :: CompiledSubprogs -> CallTarget -> Bool
isPureCompiledSubprog cs = isJust . lookupPureSubprog cs

-- | Look up any compiled subprogram by ID or name.
lookupSubprogCS :: CompiledSubprogs -> CallTarget -> Maybe Subprogram
lookupSubprogCS cs (UserSubprog (SubprogId sid) name)
    | sid >= 0, Just sub <- IM.lookup sid (csAllById cs) = Just sub
    | otherwise = Map.lookup name (csAllByName cs)
lookupSubprogCS _ _ = Nothing

-- | Static slot base computation assuming non-'SignalParamSlot'.
{-# INLINE slotBaseIO #-}
slotBaseIO :: Process -> SlotRef -> MemIndex
slotBaseIO _ (StaticSlot !s) = s
slotBaseIO p (FrameSlot !off) = procFrameBase p + off
slotBaseIO p (SignalParamSlot !off) = procFrameBase p + off

-- | Resolve a classified 'SlotRef' at runtime without consulting 'procSignalParams'.
{-# INLINE resolveSlotIO #-}
resolveSlotIO :: MemoryPool -> Process -> SlotRef -> IO MemIndex
resolveSlotIO _ _ (StaticSlot !s) = return s
resolveSlotIO _ p (FrameSlot !off) = return (procFrameBase p + off)
resolveSlotIO mem p (SignalParamSlot !off) = unsafeReadArray (mpInts mem) (procFrameBase p + off)

-- | Typeclass unifying continuation emission for 'Step' (processes/subprograms)
-- and 'CombStep' (combinatorial DAG nodes). Specialized via 'SPECIALIZE' pragmas
-- so all index resolution and continuation chaining inline cleanly at compile time.
class StepTarget step where
    emit0 :: step -> (MemoryPool -> IO ()) -> step
    emit1 :: (MemIndex -> SlotRef) -> step -> MemIndex -> (MemIndex -> MemoryPool -> IO ()) -> step
    emit2
        :: (MemIndex -> SlotRef)
        -> step
        -> MemIndex
        -> MemIndex
        -> (MemIndex -> MemIndex -> MemoryPool -> IO ())
        -> step
    emit3
        :: (MemIndex -> SlotRef)
        -> step
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> (MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
        -> step
    emit4
        :: (MemIndex -> SlotRef)
        -> step
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> (MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
        -> step
    emit5
        :: (MemIndex -> SlotRef)
        -> step
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> MemIndex
        -> (MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
        -> step
    emitList
        :: (MemIndex -> SlotRef)
        -> step
        -> [MemIndex]
        -> MemIndex
        -> ([MemIndex] -> MemIndex -> MemoryPool -> IO ())
        -> step

{-# NOINLINE emitDyn1 #-}
emitDyn1 :: Step -> SlotRef -> (MemIndex -> MemoryPool -> IO ()) -> Step
emitDyn1 !next !ref1 f = Step $ \mem sState p -> do
    r1 <- resolveSlotIO mem p ref1
    f r1 mem
    runStep next mem sState p

{-# NOINLINE emitDyn2 #-}
emitDyn2 :: Step -> SlotRef -> SlotRef -> (MemIndex -> MemIndex -> MemoryPool -> IO ()) -> Step
emitDyn2 !next !ref1 !ref2 f = Step $ \mem sState p -> do
    r1 <- resolveSlotIO mem p ref1
    r2 <- resolveSlotIO mem p ref2
    f r1 r2 mem
    runStep next mem sState p

{-# NOINLINE emitDyn3 #-}
emitDyn3
    :: Step
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> (MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
    -> Step
emitDyn3 !next !ref1 !ref2 !ref3 f = Step $ \mem sState p -> do
    r1 <- resolveSlotIO mem p ref1
    r2 <- resolveSlotIO mem p ref2
    r3 <- resolveSlotIO mem p ref3
    f r1 r2 r3 mem
    runStep next mem sState p

{-# NOINLINE emitDyn4 #-}
emitDyn4
    :: Step
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> (MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
    -> Step
emitDyn4 !next !ref1 !ref2 !ref3 !ref4 f = Step $ \mem sState p -> do
    r1 <- resolveSlotIO mem p ref1
    r2 <- resolveSlotIO mem p ref2
    r3 <- resolveSlotIO mem p ref3
    r4 <- resolveSlotIO mem p ref4
    f r1 r2 r3 r4 mem
    runStep next mem sState p

{-# NOINLINE emitDyn5 #-}
emitDyn5
    :: Step
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> SlotRef
    -> (MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ())
    -> Step
emitDyn5 !next !ref1 !ref2 !ref3 !ref4 !ref5 f = Step $ \mem sState p -> do
    r1 <- resolveSlotIO mem p ref1
    r2 <- resolveSlotIO mem p ref2
    r3 <- resolveSlotIO mem p ref3
    r4 <- resolveSlotIO mem p ref4
    r5 <- resolveSlotIO mem p ref5
    f r1 r2 r3 r4 r5 mem
    runStep next mem sState p

{-# NOINLINE emitDynList #-}
emitDynList
    :: Step -> [SlotRef] -> SlotRef -> ([MemIndex] -> MemIndex -> MemoryPool -> IO ()) -> Step
emitDynList !next refs !dRef f = Step $ \mem sState p -> do
    ridxs <- mapM (resolveSlotIO mem p) refs
    rd <- resolveSlotIO mem p dRef
    f ridxs rd mem
    runStep next mem sState p

instance StepTarget Step where
    {-# INLINE emit0 #-}
    emit0 !next act = Step $ \mem sState p -> do
        act mem
        runStep next mem sState p

    {-# INLINE emit1 #-}
    emit1 resSlot !next !s10 f = case resSlot s10 of
        StaticSlot !s1 -> Step $ \mem sState p -> do
            f s1 mem
            runStep next mem sState p
        ref1 -> emitDyn1 next ref1 f

    {-# INLINE emit2 #-}
    emit2 resSlot !next !s10 !s20 f = case (resSlot s10, resSlot s20) of
        (StaticSlot !s1, StaticSlot !s2) -> Step $ \mem sState p -> do
            f s1 s2 mem
            runStep next mem sState p
        (ref1, ref2) -> emitDyn2 next ref1 ref2 f

    {-# INLINE emit3 #-}
    emit3 resSlot !next !s10 !s20 !s30 f = case (resSlot s10, resSlot s20, resSlot s30) of
        (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3) -> Step $ \mem sState p -> do
            f s1 s2 s3 mem
            runStep next mem sState p
        (ref1, ref2, ref3) -> emitDyn3 next ref1 ref2 ref3 f

    {-# INLINE emit4 #-}
    emit4 resSlot !next !s10 !s20 !s30 !s40 f =
        case (resSlot s10, resSlot s20, resSlot s30, resSlot s40) of
            (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3, StaticSlot !s4) -> Step $ \mem sState p -> do
                f s1 s2 s3 s4 mem
                runStep next mem sState p
            (ref1, ref2, ref3, ref4) -> emitDyn4 next ref1 ref2 ref3 ref4 f

    {-# INLINE emit5 #-}
    emit5 resSlot !next !s10 !s20 !s30 !s40 !s50 f =
        case (resSlot s10, resSlot s20, resSlot s30, resSlot s40, resSlot s50) of
            (StaticSlot !s1, StaticSlot !s2, StaticSlot !s3, StaticSlot !s4, StaticSlot !s5) -> Step $ \mem sState p -> do
                f s1 s2 s3 s4 s5 mem
                runStep next mem sState p
            (ref1, ref2, ref3, ref4, ref5) -> emitDyn5 next ref1 ref2 ref3 ref4 ref5 f

    {-# INLINE emitList #-}
    emitList resSlot !next idxs0 !d0 f =
        let !refs = map resSlot idxs0
            !dRef = resSlot d0
         in if all isStaticSlot refs && isStaticSlot dRef
                then
                    let !idxs = map unwrapStaticSlot refs
                        !d = unwrapStaticSlot dRef
                     in Step $ \mem sState p -> do
                            f idxs d mem
                            runStep next mem sState p
                else emitDynList next refs dRef f

instance StepTarget CombStep where
    {-# INLINE emit0 #-}
    emit0 !next act = CombStep $ \mem -> do
        act mem
        runCombStep next mem

    {-# INLINE emit1 #-}
    emit1 resSlot !next !s1 f =
        let !r1 = unwrapStaticSlot (resSlot s1)
         in CombStep $ \mem -> do
                f r1 mem
                runCombStep next mem

    {-# INLINE emit2 #-}
    emit2 resSlot !next !s1 !s2 f =
        let !r1 = unwrapStaticSlot (resSlot s1)
            !r2 = unwrapStaticSlot (resSlot s2)
         in CombStep $ \mem -> do
                f r1 r2 mem
                runCombStep next mem

    {-# INLINE emit3 #-}
    emit3 resSlot !next !s1 !s2 !s3 f =
        let !r1 = unwrapStaticSlot (resSlot s1)
            !r2 = unwrapStaticSlot (resSlot s2)
            !r3 = unwrapStaticSlot (resSlot s3)
         in CombStep $ \mem -> do
                f r1 r2 r3 mem
                runCombStep next mem

    {-# INLINE emit4 #-}
    emit4 resSlot !next !s1 !s2 !s3 !s4 f =
        let !r1 = unwrapStaticSlot (resSlot s1)
            !r2 = unwrapStaticSlot (resSlot s2)
            !r3 = unwrapStaticSlot (resSlot s3)
            !r4 = unwrapStaticSlot (resSlot s4)
         in CombStep $ \mem -> do
                f r1 r2 r3 r4 mem
                runCombStep next mem

    {-# INLINE emit5 #-}
    emit5 resSlot !next !s1 !s2 !s3 !s4 !s5 f =
        let !r1 = unwrapStaticSlot (resSlot s1)
            !r2 = unwrapStaticSlot (resSlot s2)
            !r3 = unwrapStaticSlot (resSlot s3)
            !r4 = unwrapStaticSlot (resSlot s4)
            !r5 = unwrapStaticSlot (resSlot s5)
         in CombStep $ \mem -> do
                f r1 r2 r3 r4 r5 mem
                runCombStep next mem

    {-# INLINE emitList #-}
    emitList resSlot !next idxs !d f =
        let !ridxs = map (unwrapStaticSlot . resSlot) idxs
            !rd = unwrapStaticSlot (resSlot d)
         in CombStep $ \mem -> do
                f ridxs rd mem
                runCombStep next mem

-- | Convert a CombStep continuation to a Step continuation.
{-# INLINE combStepToStep #-}
combStepToStep :: CombStep -> Step
combStepToStep (CombStep run) = Step $ \mem s _ -> do
    run mem
    return s

{-# NOINLINE failUnsupportedStep #-}
-- | Error trap for instructions that must be handled before step compilation.
failUnsupportedStep :: Instr -> Step
failUnsupportedStep inst = Step $ \_ _ _ ->
    error $ "StepCompiler: unsupported instruction reached execution: " ++ show inst

{-# NOINLINE failUnsupportedCombStep #-}
-- | Error trap for combinatorial instructions unsupported in 'CombStep'.
failUnsupportedCombStep :: Instr -> CombStep
failUnsupportedCombStep inst = CombStep $ \_ ->
    error $ "StepCompiler (comb): unsupported instruction reached execution: " ++ show inst

-- | Follow jump chains to resolve the final instruction index for a jump.
resolveJumpTarget :: Array Int Instr -> (Int, Int) -> [Int] -> Int -> Int
resolveJumpTarget insts (low, high) !seen !idx
    | idx `elem` seen = idx
    | idx >= low && idx <= high
    , Jump off <- insts ! idx
    , let !target = idx + off
    , target >= low && target <= high + 1 =
        resolveJumpTarget insts (low, high) (idx : seen) target
    | otherwise = idx

-- | Resolve a static signal target to its process-specific driver slot if multiple drivers exist.
{-# INLINE resolveStaticDriver #-}
resolveStaticDriver :: SignalDriverMap -> ProcessID -> MemIndex -> MemIndex
resolveStaticDriver drivers !pid !target
    | IM.null drivers || target < 0 = target
    | Just pmap <- IM.lookup target drivers = IM.findWithDefault target pid pmap
    | otherwise = target

-- | Extend an array value up to index @idx@ with 'VNull' if needed, returning the extended list and element at @idx@.
extendArrayAt :: Int -> Value -> ([Value], Value)
extendArrayAt idx actualArr = (extendedItems, oldElem)
    where
        items = case actualArr of
            VArray itms -> itms
            _ -> []
        curLen = length items
        extendedItems
            | idx >= curLen = items ++ replicate (idx - curLen + 1) VNull
            | otherwise = items
        oldElem = case drop idx extendedItems of
            (x : _) -> x
            [] -> VNull

-- | Look up scalar vector word offset in 'VecLayout'.
{-# INLINE vecRegWordOff #-}
vecRegWordOff :: VecLayout -> MemIndex -> Int
vecRegWordOff !vl !phys = maybe 0 vsiWordOff (IM.lookup phys (vlRegs vl))

-- | Look up vector-array word offset in 'VecLayout'.
{-# INLINE vecArrWordOff #-}
vecArrWordOff :: VecLayout -> MemIndex -> Int
vecArrWordOff !vl !phys = maybe 0 vaiWordOff (IM.lookup phys (vlVecArrays vl))

-- ============================================================================
-- Shared Pure Memory Kernels
-- ============================================================================

{-# INLINE copySlotIO #-}
copySlotIO :: MemoryPool -> MemIndex -> MemIndex -> IO ()
copySlotIO mem !src !dest = do
    let !tags = mpTags mem
        !ints = mpInts mem
    t <- unsafeReadArray tags src
    dt <- unsafeReadArray tags dest
    if t == TagVecBit || t == TagVecLogic || dt == TagVecBit || dt == TagVecLogic
        then do
            !sOff <- unsafeReadArray (mpVecWordOff mem) src
            !dOff <- unsafeReadArray (mpVecWordOff mem) dest
            !sw <- unsafeReadArray (mpVecWidth mem) src
            !dw <- unsafeReadArray (mpVecWidth mem) dest
            if t == dt && sOff >= 0 && dOff >= 0 && sw == dw && sw > 0
                then do
                    !wc <- unsafeReadArray (mpVecWordCnt mem) src
                    vecCopyWordsIO (mpVecWords mem) sOff (mpVecWords mem) dOff wc
                else do
                    v <- readMemPool mem src
                    writeMemPool mem dest v
        else do
            unsafeWriteArray tags dest t
            case t of
                TagInt -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagBool -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagEnum -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagTime -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagHeapRef -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagFile -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagBit -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagLogic -> unsafeReadArray ints src >>= unsafeWriteArray ints dest
                TagReal -> do
                    let !reals = mpReals mem
                    unsafeReadArray reals src >>= unsafeWriteArray reals dest
                TagBitVector -> do
                    let !compos = mpCompos mem
                    unsafeReadArray compos src >>= unsafeWriteArray compos dest
                TagLogicVector -> do
                    let !compos = mpCompos mem
                    unsafeReadArray compos src >>= unsafeWriteArray compos dest
                _ -> do
                    v <- readMemPool mem src
                    writeMemPool mem dest v

{-# INLINE memBinaryInt #-}
memBinaryInt
    :: (Int -> Int -> Int) -> Word8 -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memBinaryInt op !tag !r1 !r2 !rd mem = do
    let !ints = mpInts mem
    x <- unsafeReadArray ints r1
    y <- unsafeReadArray ints r2
    unsafeWriteArray ints rd (op x y)
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memBinaryReal #-}
memBinaryReal
    :: (Double -> Double -> Double)
    -> Word8
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memBinaryReal op !tag !r1 !r2 !rd mem = do
    let !reals = mpReals mem
    x <- unsafeReadArray reals r1
    y <- unsafeReadArray reals r2
    unsafeWriteArray reals rd (op x y)
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memUnaryInt #-}
memUnaryInt :: (Int -> Int) -> Word8 -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memUnaryInt op !tag !r1 !rd mem = do
    let !ints = mpInts mem
    x <- unsafeReadArray ints r1
    unsafeWriteArray ints rd (op x)
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memUnaryReal #-}
memUnaryReal :: (Double -> Double) -> Word8 -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memUnaryReal op !tag !r1 !rd mem = do
    let !reals = mpReals mem
    x <- unsafeReadArray reals r1
    unsafeWriteArray reals rd (op x)
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memRelInt #-}
memRelInt :: (Int -> Int -> Bool) -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memRelInt cmp !r1 !r2 !rd mem = do
    let !ints = mpInts mem
    x <- unsafeReadArray ints r1
    y <- unsafeReadArray ints r2
    unsafeWriteArray ints rd (if cmp x y then 1 else 0)
    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memRelReal #-}
memRelReal :: (Double -> Double -> Bool) -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memRelReal cmp !r1 !r2 !rd mem = do
    let !reals = mpReals mem
    x <- unsafeReadArray reals r1
    y <- unsafeReadArray reals r2
    unsafeWriteArray (mpInts mem) rd (if cmp x y then 1 else 0)
    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memDivInt #-}
memDivInt :: Word8 -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memDivInt !tag !r1 !r2 !rd mem = do
    let !ints = mpInts mem
    x <- unsafeReadArray ints r1
    y <- unsafeReadArray ints r2
    let !res = if y == 0 then 0 else x `div` y
    unsafeWriteArray ints rd res
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memDivReal #-}
memDivReal :: Word8 -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memDivReal !tag !r1 !r2 !rd mem = do
    let !reals = mpReals mem
    x <- unsafeReadArray reals r1
    y <- unsafeReadArray reals r2
    let !res = if y == 0.0 then 0.0 else x / y
    unsafeWriteArray reals rd res
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memCopyInt #-}
memCopyInt :: Word8 -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memCopyInt !tag !rs !rd mem = do
    let !ints = mpInts mem
    v <- unsafeReadArray ints rs
    unsafeWriteArray ints rd v
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memCopyReal #-}
memCopyReal :: Word8 -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memCopyReal !tag !rs !rd mem = do
    let !reals = mpReals mem
    v <- unsafeReadArray reals rs
    unsafeWriteArray reals rd v
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memCopyCompos #-}
memCopyCompos :: Word8 -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memCopyCompos !tag !rs !rd mem = do
    let !compos = mpCompos mem
    v <- unsafeReadArray compos rs
    unsafeWriteArray compos rd v
    unsafeWriteArray (mpTags mem) rd tag

{-# INLINE memMulTimeReal #-}
memMulTimeReal :: MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memMulTimeReal !r1 !r2 !rd mem = do
    t <- unsafeReadArray (mpInts mem) r1
    r <- unsafeReadArray (mpReals mem) r2
    unsafeWriteArray (mpInts mem) rd (round (fromIntegral t * r))
    unsafeWriteArray (mpTags mem) rd TagTime

{-# INLINE memMulRealTime #-}
memMulRealTime :: MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memMulRealTime !r1 !r2 !rd mem = do
    r <- unsafeReadArray (mpReals mem) r1
    t <- unsafeReadArray (mpInts mem) r2
    unsafeWriteArray (mpInts mem) rd (round (r * fromIntegral t))
    unsafeWriteArray (mpTags mem) rd TagTime

{-# INLINE memDivTimeReal #-}
memDivTimeReal :: MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memDivTimeReal !r1 !r2 !rd mem = do
    t <- unsafeReadArray (mpInts mem) r1
    r <- unsafeReadArray (mpReals mem) r2
    let !res = if r == 0.0 then 0 else round (fromIntegral t / r)
    unsafeWriteArray (mpInts mem) rd res
    unsafeWriteArray (mpTags mem) rd TagTime

{-# INLINE memRelVec #-}
memRelVec
    :: (BS.ByteString -> BS.ByteString -> Bool)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memRelVec cmp !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let b1 = toBitVecBytes v1
        b2 = toBitVecBytes v2
    unsafeWriteArray (mpInts mem) rd (if cmp b1 b2 then 1 else 0)
    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memRelVector #-}
memRelVector
    :: (BS.ByteString -> BS.ByteString -> Bool)
    -> (Value -> Value -> Bool)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memRelVector cmp fallbackCmp !r1 !r2 !rd mem = do
    let !compos = mpCompos mem
    c1 <- unsafeReadArray compos r1
    c2 <- unsafeReadArray compos r2
    case (c1, c2) of
        (VBitVector b1, VBitVector b2) -> do
            unsafeWriteArray (mpInts mem) rd (if cmp b1 b2 then 1 else 0)
            unsafeWriteArray (mpTags mem) rd TagBool
        (VLogicVector b1, VLogicVector b2) -> do
            unsafeWriteArray (mpInts mem) rd (if cmp b1 b2 then 1 else 0)
            unsafeWriteArray (mpTags mem) rd TagBool
        _ -> do
            v1 <- readMemPool mem r1
            v2 <- readMemPool mem r2
            unsafeWriteArray (mpInts mem) rd (if fallbackCmp v1 v2 then 1 else 0)
            unsafeWriteArray (mpTags mem) rd TagBool

-- | Fast unboxed equality/inequality helper for dynamically typed operands.
memDynamicEq
    :: Bool
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memDynamicEq !negateRes !r1 !r2 !rd mem = do
    t1' <- unsafeReadArray (mpTags mem) r1
    t2' <- unsafeReadArray (mpTags mem) r2
    !res <-
        if t1' == t2'
            && ( t1' == TagInt
                    || t1' == TagBool
                    || t1' == TagEnum
                    || t1' == TagTime
                    || t1' == TagBit
                    || t1' == TagLogic
               )
            then do
                x <- unsafeReadArray (mpInts mem) r1
                y <- unsafeReadArray (mpInts mem) r2
                return (x == y)
            else
                if (t1' == TagEnum && t2' == TagLogic) || (t1' == TagLogic && t2' == TagEnum)
                    then do
                        x <- unsafeReadArray (mpInts mem) r1
                        y <- unsafeReadArray (mpInts mem) r2
                        if x >= 0 && x <= 8 && y >= 0 && y <= 8
                            then return (x == y)
                            else do
                                v1 <- readMemPool mem r1
                                v2 <- readMemPool mem r2
                                return (eqValues v1 v2)
                    else
                        if t1' == t2' && (t1' == TagBitVector || t1' == TagLogicVector)
                            then do
                                c1 <- unsafeReadArray (mpCompos mem) r1
                                c2 <- unsafeReadArray (mpCompos mem) r2
                                case (c1, c2) of
                                    (VBitVector b1, VBitVector b2) -> return (b1 == b2)
                                    (VLogicVector b1, VLogicVector b2) -> return (b1 == b2)
                                    _ -> do
                                        v1 <- readMemPool mem r1
                                        v2 <- readMemPool mem r2
                                        return (eqValues v1 v2)
                            else do
                                v1 <- readMemPool mem r1
                                v2 <- readMemPool mem r2
                                return (eqValues v1 v2)
    unsafeWriteArray (mpInts mem) rd (if res /= negateRes then 1 else 0)
    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memDynamicRel #-}
memDynamicRel
    :: (Int -> Int -> Bool)
    -> (BS.ByteString -> BS.ByteString -> Bool)
    -> (Value -> Value -> Bool)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memDynamicRel intCmp bsCmp valCmp !r1 !r2 !rd mem = do
    t1' <- unsafeReadArray (mpTags mem) r1
    t2' <- unsafeReadArray (mpTags mem) r2
    if t1' == t2'
        && ( t1' == TagInt
                || t1' == TagBool
                || t1' == TagEnum
                || t1' == TagTime
                || t1' == TagBit
                || t1' == TagLogic
           )
        then do
            x <- unsafeReadArray (mpInts mem) r1
            y <- unsafeReadArray (mpInts mem) r2
            unsafeWriteArray (mpInts mem) rd (if intCmp x y then 1 else 0)
            unsafeWriteArray (mpTags mem) rd TagBool
        else
            if t1' == t2' && (t1' == TagBitVector || t1' == TagLogicVector)
                then do
                    c1 <- unsafeReadArray (mpCompos mem) r1
                    c2 <- unsafeReadArray (mpCompos mem) r2
                    case (c1, c2) of
                        (VBitVector b1, VBitVector b2) -> do
                            unsafeWriteArray (mpInts mem) rd (if bsCmp b1 b2 then 1 else 0)
                            unsafeWriteArray (mpTags mem) rd TagBool
                        (VLogicVector b1, VLogicVector b2) -> do
                            unsafeWriteArray (mpInts mem) rd (if bsCmp b1 b2 then 1 else 0)
                            unsafeWriteArray (mpTags mem) rd TagBool
                        _ -> do
                            v1 <- readMemPool mem r1
                            v2 <- readMemPool mem r2
                            unsafeWriteArray (mpInts mem) rd (if valCmp v1 v2 then 1 else 0)
                            unsafeWriteArray (mpTags mem) rd TagBool
                else do
                    v1 <- readMemPool mem r1
                    v2 <- readMemPool mem r2
                    unsafeWriteArray (mpInts mem) rd (if valCmp v1 v2 then 1 else 0)
                    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memVecToInteger #-}
memVecToInteger :: Bool -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memVecToInteger !isSigned !ract !rd mem = do
    v <- readMemPool mem ract
    let !intVal = valToInt isSigned v
    unsafeWriteArray (mpInts mem) rd intVal
    unsafeWriteArray (mpTags mem) rd TagInt

{-# INLINE memVecRel #-}
memVecRel :: (Ordering -> Bool) -> Bool -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memVecRel relOp !isSigned !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let len1 = case getVectorLength v1 of Just l -> l; _ -> 32
        len2 = case getVectorLength v2 of Just l -> l; _ -> 32
        !res =
            if len1 <= 64 && len2 <= 64
                then
                    if isSigned
                        then relOp (compare (valToInt64 True v1) (valToInt64 True v2))
                        else relOp (compare (valToWord64 v1) (valToWord64 v2))
                else relOp (compare (valToInteger isSigned v1) (valToInteger isSigned v2))
    unsafeWriteArray (mpInts mem) rd (if res then 1 else 0)
    unsafeWriteArray (mpTags mem) rd TagBool

{-# INLINE memVecArith #-}
memVecArith
    :: (forall a. Num a => a -> a -> a)
    -> Bool
    -> Bool
    -> Bool
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memVecArith op !isMul !isSigned !isBit !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let vectorLens = [l | Just l <- [getVectorLength v1, getVectorLength v2]]
        len = case vectorLens of
            [] -> 32
            [l] -> if isMul then 2 * l else l
            [l1, l2] | isMul -> l1 + l2
            ls -> maximum ls
    if len <= 64
        then do
            let valA = valToInt64 isSigned v1
                valB = valToInt64 isSigned v2
                !resW = fromIntegral (op valA valB) :: Word64
                !resVal =
                    if isBit
                        then VBitVector (word64ToBitVec len resW)
                        else VLogicVector (word64ToLogicVec len resW)
            writeMemPool mem rd resVal
        else do
            let valA = valToInteger isSigned v1
                valB = valToInteger isSigned v2
                !resVal =
                    if isBit
                        then VBitVector (integerToBitVec len (op valA valB))
                        else VLogicVector (integerToLogicVec len (op valA valB))
            writeMemPool mem rd resVal

-- | numeric_std division-like operators (div / rem / mod) with divide-by-zero yielding 0.
memVecDivLike
    :: (Integer -> Integer -> Integer)
    -> Bool
    -> Bool
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memVecDivLike op !isSigned !isBit !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let vectorLens = [l | Just l <- [getVectorLength v1, getVectorLength v2]]
        len = case vectorLens of [] -> 32; ls -> maximum ls
        valA = valToInteger isSigned v1
        valB = valToInteger isSigned v2
        !resInt = if valB == 0 then 0 else op valA valB
        !resVal =
            if isBit
                then VBitVector (integerToBitVec len resInt)
                else VLogicVector (integerToLogicVec len resInt)
    writeMemPool mem rd resVal

{-# INLINE memBitVecBinOp #-}
memBitVecBinOp
    :: (BS.ByteString -> BS.ByteString -> BS.ByteString)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memBitVecBinOp f !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let !res = VBitVector (f (toBitVecBytes v1) (toBitVecBytes v2))
    writeMemPool mem rd res

{-# INLINE memLogicVecBinOp #-}
memLogicVecBinOp
    :: (BS.ByteString -> BS.ByteString -> BS.ByteString)
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemoryPool
    -> IO ()
memLogicVecBinOp f !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    let !res = VLogicVector (f (toLogicVecBytes v1) (toLogicVecBytes v2))
    writeMemPool mem rd res

{-# INLINE memBitVecNot #-}
memBitVecNot :: (BS.ByteString -> BS.ByteString) -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memBitVecNot f !r1 !rd mem = do
    v1 <- readMemPool mem r1
    let !res = VBitVector (f (toBitVecBytes v1))
    writeMemPool mem rd res

{-# INLINE memLogicVecNot #-}
memLogicVecNot :: (BS.ByteString -> BS.ByteString) -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memLogicVecNot f !r1 !rd mem = do
    v1 <- readMemPool mem r1
    let !res = VLogicVector (f (toLogicVecBytes v1))
    writeMemPool mem rd res

{-# INLINE memReadWrite2 #-}
memReadWrite2
    :: (Value -> Value -> Value) -> MemIndex -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memReadWrite2 f !r1 !r2 !rd mem = do
    v1 <- readMemPool mem r1
    v2 <- readMemPool mem r2
    writeMemPool mem rd (f v1 v2)

{-# NOINLINE memImageIO #-}
-- | Execute pure scalar @'image@ conversion directly in memory pool slots.
memImageIO :: ScalarFormat -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memImageIO fmt !rs !rd mem = do
    v <- readMemPool mem rs
    writeMemPool mem rd (evalImagePure fmt v)

{-# NOINLINE memValueIO #-}
-- | Execute pure scalar @'value@ conversion directly in memory pool slots.
memValueIO :: ScalarFormat -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memValueIO fmt !rs !rd mem = do
    v <- readMemPool mem rs
    writeMemPool mem rd (evalValuePure fmt v)

{-# NOINLINE memFixedPkgIO #-}
-- | Execute pure @fixed_pkg@ intrinsic operation directly in memory pool slots.
memFixedPkgIO :: FixedOp -> [MemIndex] -> MemIndex -> MemoryPool -> IO ()
memFixedPkgIO fop rActs !rd mem = do
    vals <- mapM (readMemPool mem) rActs
    writeMemPool mem rd (evalFixedPkgPure fop vals)

{-# NOINLINE memAllocGC #-}
-- | Allocate an object or array in 'GCHeap' initialized from contiguous memory pool slots.
memAllocGC :: Int -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memAllocGC !count !rsrc !rdest mem = do
    !hid <- allocGCHeapFromMem mem rsrc count
    unsafeWriteArray (mpInts mem) rdest hid
    unsafeWriteArray (mpTags mem) rdest TagHeapRef

{-# NOINLINE memLoadGCElem #-}
-- | Read an element from a GC heap reference.
memLoadGCElem :: Int -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memLoadGCElem !off !rptr !rdest mem = do
    vPtr <- readMemPool mem rptr
    v <- case vPtr of
        VHeapRef h -> readGCHeap (mpHeap mem) h off
        _ ->
            error $
                "Cannot dereference non-heap-ref value: "
                    ++ show vPtr
                    ++ " (rptr="
                    ++ show rptr
                    ++ ", off="
                    ++ show off
                    ++ ", rdest="
                    ++ show rdest
                    ++ ")"
    writeMemPool mem rdest v

{-# NOINLINE memStoreGCElem #-}
-- | Write an element into a GC heap reference.
memStoreGCElem :: Int -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memStoreGCElem !off !rptr !rsrc mem = do
    vPtr <- readMemPool mem rptr
    vSrc <- readMemPool mem rsrc
    case vPtr of
        VHeapRef h -> writeGCHeap (mpHeap mem) h off vSrc
        _ -> error "Cannot store through non-heap-ref value"

{-# NOINLINE memLoadGCField #-}
-- | Read a field at a fixed slot offset from a GC heap object or static record.
memLoadGCField :: Int -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memLoadGCField !off !rrec !rdest mem = do
    vRec <- readMemPool mem rrec
    v <- case vRec of
        VHeapRef href -> readGCHeap (mpHeap mem) href off
        _ -> readMemPool mem (rrec + off)
    writeMemPool mem rdest v

{-# NOINLINE memStoreGCField #-}
-- | Write a field at a fixed slot offset into a GC heap object or static record.
memStoreGCField :: Int -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memStoreGCField !off !rrec !rsrc mem = do
    vRec <- readMemPool mem rrec
    vSrc <- readMemPool mem rsrc
    case vRec of
        VHeapRef href -> writeGCHeap (mpHeap mem) href off vSrc
        _ -> writeMemPool mem (rrec + off) vSrc

{-# NOINLINE memFreeGC #-}
-- | Explicitly release a GC heap allocation (VHDL @deallocate@) and null out the handle.
memFreeGC :: MemIndex -> MemoryPool -> IO ()
memFreeGC !rptr mem = do
    vPtr <- readMemPool mem rptr
    case vPtr of
        VHeapRef h -> do
            freeGCHeap (mpHeap mem) h
            unsafeWriteArray (mpInts mem) rptr 0
            unsafeWriteArray (mpTags mem) rptr TagHeapRef
        _ -> return ()

{-# NOINLINE memSetGCBounds #-}
-- | Attach @(leftBound, isDownto)@ array bounds metadata to a GC heap object.
memSetGCBounds :: Bool -> MemIndex -> MemIndex -> MemoryPool -> IO ()
memSetGCBounds !isDownto !rptr !rleft mem = do
    vPtr <- readMemPool mem rptr
    case vPtr of
        VHeapRef h -> do
            vLeft <- readMemPool mem rleft
            case vLeft of
                VInt lo -> setGCHeapBounds (mpHeap mem) h lo isDownto
                _ -> return ()
        _ -> return ()

{-# INLINE andLogicInt #-}
andLogicInt :: Int -> Int -> Int
andLogicInt !x !y = fromIntegral (andLogicWord8 (fromIntegral x) (fromIntegral y))

{-# INLINE orLogicInt #-}
orLogicInt :: Int -> Int -> Int
orLogicInt !x !y = fromIntegral (orLogicWord8 (fromIntegral x) (fromIntegral y))

{-# INLINE xorLogicInt #-}
xorLogicInt :: Int -> Int -> Int
xorLogicInt !x !y = fromIntegral (xorLogicWord8 (fromIntegral x) (fromIntegral y))

{-# INLINE notLogicInt #-}
notLogicInt :: Int -> Int
notLogicInt !x = fromIntegral (notLogicWord8 (fromIntegral x))

-- | Mark a vector signal dirty in the current delta-cycle queue if not already pending.
{-# INLINE markVecDirtyIO #-}
markVecDirtyIO :: MemoryPool -> MemIndex -> IO ()
markVecDirtyIO !mem !rtgt = do
    pend <- unsafeReadArray (mpHasPending mem) rtgt
    when (pend == 0) $ do
        cnt <- readIORef (mpDirtyCount mem)
        unsafeWriteArray (mpDirtyQueue mem) cnt rtgt
        writeIORef (mpDirtyCount mem) (cnt + 1)
    unsafeWriteArray (mpHasPending mem) rtgt 3

-- | Evaluate a dynamic 0-based slice start index from @sIdx@ and base @bIdx@.
{-# INLINE evalDynStartIO #-}
evalDynStartIO :: MemoryPool -> MemIndex -> MemIndex -> Bool -> IO Int
evalDynStartIO !mem !rs !rb !arrDw = do
    !sv <- unsafeReadArray (mpInts mem) rs
    !bv <- unsafeReadArray (mpInts mem) rb
    return $! if arrDw then bv - sv else sv - bv

-- | Evaluate a dynamic slice @(actualStart, step)@ from start/end/base slots.
-- Returns @step = 0@ when the slice range is null.
{-# INLINE evalSliceStartStepIO #-}
evalSliceStartStepIO
    :: MemoryPool -> MemIndex -> MemIndex -> MemIndex -> Bool -> Bool -> IO (Int, Int)
evalSliceStartStepIO !mem !rs !re !rb !arrDw !slDw = do
    !sv <- unsafeReadArray (mpInts mem) rs
    !ev <- unsafeReadArray (mpInts mem) re
    !bv <- unsafeReadArray (mpInts mem) rb
    let !isNull = (slDw && sv < ev) || (not slDw && sv > ev)
        !aStart = if arrDw then bv - sv else sv - bv
        !aEnd = if arrDw then bv - ev else ev - bv
        !slStep
            | isNull = 0
            | arrDw == slDw || aEnd >= aStart = 1
            | otherwise = -1
    return (aStart, slStep)

-- | Copy @nW@ words between offsets in 'mpVecWords', specializing 1 and 2 words.
{-# INLINE copyVecWordsFastIO #-}
copyVecWordsFastIO :: IOUArray Int Word64 -> Int -> Int -> Int -> IO ()
copyVecWordsFastIO !arr !sOff !dOff !nW = case nW of
    1 -> unsafeReadArray arr sOff >>= unsafeWriteArray arr dOff
    2 -> do
        !w0 <- unsafeReadArray arr sOff
        !w1 <- unsafeReadArray arr (sOff + 1)
        unsafeWriteArray arr dOff w0
        unsafeWriteArray arr (dOff + 1) w1
    _ -> vecCopyWordsIO arr sOff arr dOff nW
