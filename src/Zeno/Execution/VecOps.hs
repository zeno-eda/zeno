{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.VecOps
-- Description : Unboxed contiguous Word64 vector operations for the Haskell VM
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Implements zero-allocation unboxed @Word64@ vector operations operating
-- directly on 'MemoryPool' vector pools ('mpVecWords', 'mpNextVecWords',
-- 'mpLastVecWords').
module Zeno.Execution.VecOps
    ( -- * Word-Pool Utilities
      vecCopyWordsIO
    , vecEqWordsIO
    , vecTrailingMask
    , vecToByteStringIO

      -- * Element Access
    , vecLoadElemIO
    , vecStoreElemIO
    , vecSplatElemIO

      -- * Slice Access
    , vecLoadSliceIO
    , vecStoreSliceIO
    , vecStoreSliceInArrIO
    , vecStoreSliceNextIO
    , vecStoreSliceScalarIO
    , vecStoreSliceScalarInArrIO
    , vecStoreSliceScalarNextIO

      -- * Unary & Binary Vector Operations
    , vecUnOpIO
    , vecReduceSliceIO
    , vecNegIO
    , vecBinOpIO

      -- * Numeric Vector Arithmetic
    , vecArithIO

      -- * Driver Resolution
    , vecResolveIO

      -- * Boxing & Unboxing Boundaries
    , vecBoxIO
    , vecUnboxIO
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray_)
import Data.Bits
    ( Bits (..)
    , complement
    , shiftL
    , testBit
    , unsafeShiftL
    , unsafeShiftR
    , (.&.)
    , (.|.)
    )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.Foldable (forM_)
import Data.Int (Int64)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr (plusPtr)
import Foreign.Storable (peekByteOff, pokeElemOff)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO (createByteStringCompat, unsafeReadArray, unsafeWriteArray)
-- Zeno Modules
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , MemIndex
    , UnOpKind (..)
    , Value (..)
    , VecRepKind (..)
    , VectorOp (..)
    , hexNibbleChar
    , logic9ToWord8
    )
import Zeno.Execution.Types
    ( MemoryPool (..)
    , readMemPool
    , writeMemPool
    , pattern TagBit
    , pattern TagBool
    , pattern TagInt
    , pattern TagLogic
    )
import Zeno.Lowering.Vector
    ( vecWordCount
    )

-- =============================================================================
-- Word-Pool Helpers
-- =============================================================================

{-# INLINE readW #-}
readW :: IOUArray Int Word64 -> Int -> IO Word64
readW = unsafeReadArray

{-# INLINE writeW #-}
writeW :: IOUArray Int Word64 -> Int -> Word64 -> IO ()
writeW = unsafeWriteArray

{-# INLINE writeIntIO #-}
writeIntIO :: IOUArray MemIndex Int -> MemIndex -> Int -> IO ()
writeIntIO = unsafeWriteArray

{-# INLINE readIntIO #-}
readIntIO :: IOUArray MemIndex Int -> MemIndex -> IO Int
readIntIO = unsafeReadArray

{-# INLINE writeTagIO #-}
writeTagIO :: IOUArray MemIndex Word8 -> MemIndex -> Word8 -> IO ()
writeTagIO = unsafeWriteArray

-- | Trailing valid-bit mask for the final @Word64@ of a vector of kind @k@ and
-- width @w@. All trailing unused bits/nibbles are guaranteed zero.
{-# INLINE vecTrailingMask #-}
vecTrailingMask :: VecRepKind -> Int -> Word64
vecTrailingMask VecBit !w =
    let !remBits = w .&. 63
     in if remBits == 0 then complement 0 else (1 `unsafeShiftL` remBits) - 1
vecTrailingMask VecLogic !w =
    let !remElems = w .&. 15
     in if remElems == 0
            then complement 0
            else (1 `unsafeShiftL` (remElems `unsafeShiftL` 2)) - 1

-- | Copy @nWords@ consecutive @Word64@s from @srcArr[srcOff..]@ to
-- @dstArr[dstOff..]@.
{-# INLINE vecCopyWordsIO #-}
vecCopyWordsIO
    :: IOUArray Int Word64
    -> Int
    -> IOUArray Int Word64
    -> Int
    -> Int
    -> IO ()
vecCopyWordsIO !srcArr !srcOff !dstArr !dstOff !nWords
    | nWords == 1 = do
        w0 <- readW srcArr srcOff
        writeW dstArr dstOff w0
    | nWords == 2 = do
        w0 <- readW srcArr srcOff
        w1 <- readW srcArr (srcOff + 1)
        writeW dstArr dstOff w0
        writeW dstArr (dstOff + 1) w1
    | otherwise = go 0
    where
        go !k
            | k >= nWords = return ()
            | otherwise = do
                w <- readW srcArr (srcOff + k)
                writeW dstArr (dstOff + k) w
                go (k + 1)

-- | Compare @nWords@ consecutive @Word64@s between two arrays.
{-# INLINE vecEqWordsIO #-}
vecEqWordsIO
    :: IOUArray Int Word64
    -> Int
    -> IOUArray Int Word64
    -> Int
    -> Int
    -> IO Bool
vecEqWordsIO !arrA !offA !arrB !offB !nWords
    | nWords == 1 = do
        a0 <- readW arrA offA
        b0 <- readW arrB offB
        return (a0 == b0)
    | nWords == 2 = do
        a0 <- readW arrA offA
        b0 <- readW arrB offB
        if a0 /= b0
            then return False
            else do
                a1 <- readW arrA (offA + 1)
                b1 <- readW arrB (offB + 1)
                return (a1 == b1)
    | otherwise = go 0
    where
        go !k
            | k >= nWords = return True
            | otherwise = do
                a <- readW arrA (offA + k)
                b <- readW arrB (offB + k)
                if a /= b then return False else go (k + 1)

-- | Read a single element (0-based from leftmost) from a word pool.
{-# INLINE readElemRaw #-}
readElemRaw :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> IO Word8
readElemRaw !arr VecBit !off !actual = do
    w <- readW arr (off + (actual `unsafeShiftR` 6))
    return $! fromIntegral ((w `unsafeShiftR` (actual .&. 63)) .&. 1)
readElemRaw !arr VecLogic !off !actual = do
    w <- readW arr (off + (actual `unsafeShiftR` 4))
    return $! fromIntegral ((w `unsafeShiftR` ((actual .&. 15) `unsafeShiftL` 2)) .&. 0xF)

-- | Write a single element (0-based from leftmost) into a word pool.
{-# INLINE writeElemRaw #-}
writeElemRaw :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> Word8 -> IO ()
writeElemRaw !arr VecBit !off !actual !val = do
    let !wIdx = off + (actual `unsafeShiftR` 6)
        !bitPos = actual .&. 63
        !mask = 1 `unsafeShiftL` bitPos
    w <- readW arr wIdx
    let !w' = if (val .&. 1) /= 0 then w .|. mask else w .&. complement mask
    writeW arr wIdx w'
writeElemRaw !arr VecLogic !off !actual !val = do
    let !wIdx = off + (actual `unsafeShiftR` 4)
        !shift = (actual .&. 15) `unsafeShiftL` 2
        !mask = (0xF :: Word64) `unsafeShiftL` shift
    w <- readW arr wIdx
    let !w' = (w .&. complement mask) .|. ((fromIntegral val .&. 0xF) `unsafeShiftL` shift)
    writeW arr wIdx w'

-- =============================================================================
-- Element Access
-- =============================================================================

-- | Read a single scalar element from a lowered vector register into @dest@.
{-# INLINE vecLoadElemIO #-}
vecLoadElemIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecLoadElemIO !mem !kind !width !arrOff !actual !dest
    | actual >= 0 && actual < width = do
        el <- readElemRaw (mpVecWords mem) kind arrOff actual
        writeIntIO (mpInts mem) dest (fromIntegral el)
        writeTagIO (mpTags mem) dest $ case kind of
            VecBit -> TagBit
            VecLogic -> TagLogic
    | otherwise = do
        writeIntIO (mpInts mem) dest 0
        writeTagIO (mpTags mem) dest $ case kind of
            VecBit -> TagBit
            VecLogic -> TagLogic

-- | Write a single scalar element from @src@ into a lowered vector register.
{-# INLINE vecStoreElemIO #-}
vecStoreElemIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecStoreElemIO !mem !kind !width !arrOff !actual !src
    | actual >= 0 && actual < width = do
        raw <- readIntIO (mpInts mem) src
        let !el = case kind of
                VecBit -> fromIntegral (raw .&. 1)
                VecLogic -> fromIntegral (raw .&. 0xF)
        writeElemRaw (mpVecWords mem) kind arrOff actual el
    | otherwise = return ()

-- =============================================================================
-- Slice Access
-- =============================================================================

-- | Extract a slice starting at 0-based @actualStart@ with @step@ (+1 or -1)
-- and length @dstWidth@ from @srcOff@ into @dstOff@ in 'mpVecWords'.
{-# INLINE vecLoadSliceIO #-}
vecLoadSliceIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> IO ()
vecLoadSliceIO !mem !kind !srcWidth !dstWidth !srcOff !dstOff !actualStart !step = do
    let !arr = mpVecWords mem
        !dstWords = vecWordCount kind dstWidth
        !tMask = vecTrailingMask kind dstWidth
    if step == 0
        then clearWords arr dstOff dstWords
        else
            if step == 1 && actualStart >= 0 && actualStart + dstWidth <= srcWidth
                then extractContiguous arr kind srcOff dstOff actualStart dstWords tMask
                else do
                    clearWords arr dstOff dstWords
                    let copyLoop !i
                            | i >= dstWidth = return ()
                            | otherwise = do
                                let !srcPos = actualStart + i * step
                                when (srcPos >= 0 && srcPos < srcWidth) $ do
                                    el <- readElemRaw arr kind srcOff srcPos
                                    writeElemRaw arr kind dstOff i el
                                copyLoop (i + 1)
                    copyLoop 0

-- | Extract a forward contiguous slice using word-shifted SWAR operations.
{-# INLINE extractContiguous #-}
extractContiguous
    :: IOUArray Int Word64
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Word64
    -> IO ()
extractContiguous !arr !kind !srcOff !dstOff !actualStart !dstWords !tMask
    | dstWords == 1 && bitShift == 0 = do
        !w <- readW arr baseW
        writeW arr dstOff (w .&. tMask)
    | dstWords == 1 = do
        !lo <- readW arr baseW
        let !invShift = 64 - bitShift
        !hi <-
            if (tMask `unsafeShiftR` invShift) /= 0
                then readW arr (baseW + 1)
                else return 0
        writeW
            arr
            dstOff
            (((lo `unsafeShiftR` bitShift) .|. (hi `unsafeShiftL` invShift)) .&. tMask)
    | bitShift == 0 = copyMasked arr baseW arr dstOff dstWords tMask
    | otherwise = extractShifted arr baseW arr dstOff dstWords bitShift tMask
    where
        (!baseW, !bitShift) = case kind of
            VecBit -> (srcOff + (actualStart `unsafeShiftR` 6), actualStart .&. 63)
            VecLogic ->
                (srcOff + (actualStart `unsafeShiftR` 4), (actualStart .&. 15) `unsafeShiftL` 2)

-- | Copy @nWords@ words and mask the final word with @tMask@.
copyMasked
    :: IOUArray Int Word64
    -> Int
    -> IOUArray Int Word64
    -> Int
    -> Int
    -> Word64
    -> IO ()
copyMasked !srcArr !srcOff !dstArr !dstOff !nWords !tMask = go 0
    where
        go !k
            | k >= nWords = return ()
            | k == nWords - 1 = do
                w <- readW srcArr (srcOff + k)
                writeW dstArr (dstOff + k) (w .&. tMask)
            | otherwise = do
                w <- readW srcArr (srcOff + k)
                writeW dstArr (dstOff + k) w
                go (k + 1)

-- | Extract @nWords@ shifted by @bitShift@ (1..63) from @srcArr[srcOff..]@
-- into @dstArr[dstOff..]@, masking the final word with @tMask@.
extractShifted
    :: IOUArray Int Word64
    -> Int
    -> IOUArray Int Word64
    -> Int
    -> Int
    -> Int
    -> Word64
    -> IO ()
extractShifted !srcArr !srcOff !dstArr !dstOff !nWords !bitShift !tMask = go 0
    where
        !invShift = 64 - bitShift
        go !k
            | k >= nWords = return ()
            | otherwise = do
                lo <- readW srcArr (srcOff + k)
                let !needHi =
                        if k < nWords - 1
                            then True
                            else (tMask `unsafeShiftR` invShift) /= 0
                hi <-
                    if needHi
                        then readW srcArr (srcOff + k + 1)
                        else return 0
                let !combined = (lo `unsafeShiftR` bitShift) .|. (hi `unsafeShiftL` invShift)
                    !finalW = if k == nWords - 1 then combined .&. tMask else combined
                writeW dstArr (dstOff + k) finalW
                go (k + 1)

-- | Insert a slice of length @srcWidth@ from @srcOff@ in 'mpVecWords' into
-- @dstOff@ in @dstArr@ starting at 0-based @actualStart@ with @step@ (+1 or -1).
{-# INLINE vecStoreSliceInArrIO #-}
vecStoreSliceInArrIO
    :: IOUArray Int Word64
    -> IOUArray Int Word64
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> IO ()
vecStoreSliceInArrIO !srcArr !dstArr !kind !dstWidth !srcWidth !dstOff !srcOff !actualStart !step
    | step == 0 = return ()
    | step == 1 && actualStart >= 0 && actualStart + srcWidth <= dstWidth =
        insertContiguous srcArr dstArr kind dstOff srcOff actualStart srcWidth
    | otherwise = go 0
    where
        go !i
            | i >= srcWidth = return ()
            | otherwise = do
                let !dstPos = actualStart + i * step
                when (dstPos >= 0 && dstPos < dstWidth) $ do
                    el <- readElemRaw srcArr kind srcOff i
                    writeElemRaw dstArr kind dstOff dstPos el
                go (i + 1)

-- | Store a slice into 'mpVecWords'.
{-# INLINE vecStoreSliceIO #-}
vecStoreSliceIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> IO ()
vecStoreSliceIO !mem =
    let !arr = mpVecWords mem
     in vecStoreSliceInArrIO arr arr

-- | Store a slice from 'mpVecWords' into 'mpNextVecWords'.
{-# INLINE vecStoreSliceNextIO #-}
vecStoreSliceNextIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> IO ()
vecStoreSliceNextIO !mem =
    vecStoreSliceInArrIO (mpVecWords mem) (mpNextVecWords mem)

-- | Store a single scalar element (from @srcReg@) at 0-based @actualStart@.
{-# INLINE vecStoreSliceScalarInArrIO #-}
vecStoreSliceScalarInArrIO
    :: MemoryPool
    -> IOUArray Int Word64
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecStoreSliceScalarInArrIO !mem !dstArr !kind !dstWidth !dstOff !actualStart !srcReg =
    when (actualStart >= 0 && actualStart < dstWidth) $ do
        elRaw <- readIntIO (mpInts mem) srcReg
        let !el = case kind of
                VecBit -> fromIntegral elRaw .&. 1
                VecLogic -> fromIntegral elRaw .&. 0xF
        writeElemRaw dstArr kind dstOff actualStart el

-- | Store a scalar element slice into 'mpVecWords'.
{-# INLINE vecStoreSliceScalarIO #-}
vecStoreSliceScalarIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecStoreSliceScalarIO !mem =
    vecStoreSliceScalarInArrIO mem (mpVecWords mem)

-- | Store a scalar element slice into 'mpNextVecWords'.
{-# INLINE vecStoreSliceScalarNextIO #-}
vecStoreSliceScalarNextIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecStoreSliceScalarNextIO !mem =
    vecStoreSliceScalarInArrIO mem (mpNextVecWords mem)

-- | Insert a forward contiguous slice into @dstArr@ using word-shifted writes.
{-# INLINE insertContiguous #-}
insertContiguous
    :: IOUArray Int Word64
    -> IOUArray Int Word64
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> IO ()
insertContiguous !srcArr !dstArr !kind !dstOff !srcOff !actualStart !srcWidth = do
    let !elemBits = case kind of VecBit -> 1; VecLogic -> 4
        !totalBits = srcWidth * elemBits
        !dstBitOff = actualStart * elemBits
        !srcWords = vecWordCount kind srcWidth
        !tMask = vecTrailingMask kind srcWidth
        !baseW = dstOff + (dstBitOff `unsafeShiftR` 6)
        !bitShift = dstBitOff .&. 63
    if bitShift == 0
        then
            if srcWords == 1
                then do
                    !sv <- readW srcArr srcOff
                    !dv <- readW dstArr baseW
                    writeW dstArr baseW ((dv .&. complement tMask) .|. (sv .&. tMask))
                else do
                    let copyFull !k
                            | k >= srcWords = return ()
                            | k == srcWords - 1 = do
                                sv <- readW srcArr (srcOff + k)
                                dv <- readW dstArr (baseW + k)
                                writeW
                                    dstArr
                                    (baseW + k)
                                    ((dv .&. complement tMask) .|. (sv .&. tMask))
                            | otherwise = do
                                sv <- readW srcArr (srcOff + k)
                                writeW dstArr (baseW + k) sv
                                copyFull (k + 1)
                    copyFull 0
        else
            if srcWords == 1 && totalBits <= 64 - bitShift
                then do
                    !sv <- readW srcArr srcOff
                    !dv <- readW dstArr baseW
                    let !loMask = tMask `unsafeShiftL` bitShift
                    writeW
                        dstArr
                        baseW
                        ((dv .&. complement loMask) .|. ((sv `unsafeShiftL` bitShift) .&. loMask))
                else do
                    let !invShift = 64 - bitShift
                        insertLoop !k !remBits
                            | k >= srcWords || remBits <= 0 = return ()
                            | otherwise = do
                                sv <- readW srcArr (srcOff + k)
                                let !wBits = min 64 remBits
                                    !srcMask =
                                        if wBits == 64
                                            then complement 0
                                            else (1 `unsafeShiftL` wBits) - 1
                                    !svMasked = sv .&. srcMask
                                    !loBits = min wBits invShift
                                    !loMask =
                                        if loBits == 64
                                            then complement 0
                                            else
                                                ((1 `unsafeShiftL` loBits) - 1)
                                                    `unsafeShiftL` bitShift
                                d0 <- readW dstArr (baseW + k)
                                writeW
                                    dstArr
                                    (baseW + k)
                                    ( (d0 .&. complement loMask)
                                        .|. ((svMasked `unsafeShiftL` bitShift) .&. loMask)
                                    )
                                when (wBits > invShift) $ do
                                    let !hiBits = wBits - invShift
                                        !hiMask = (1 `unsafeShiftL` hiBits) - 1
                                    d1 <- readW dstArr (baseW + k + 1)
                                    writeW
                                        dstArr
                                        (baseW + k + 1)
                                        ( (d1 .&. complement hiMask)
                                            .|. ((svMasked `unsafeShiftR` invShift) .&. hiMask)
                                        )
                                insertLoop (k + 1) (remBits - 64)
                    insertLoop 0 totalBits

clearWords :: IOUArray Int Word64 -> Int -> Int -> IO ()
clearWords !arr !off !n = go 0
    where
        go !k
            | k >= n = return ()
            | otherwise = do
                writeW arr (off + k) 0
                go (k + 1)

-- =============================================================================
-- 9-Value Std_Logic Primitives & SWAR Fast Paths
-- =============================================================================

{-# INLINE logicNotNib #-}
logicNotNib :: Word8 -> Word8
logicNotNib = \case
    0 -> 0 -- U -> U
    2 -> 3 -- 0 -> 1
    3 -> 2 -- 1 -> 0
    6 -> 3 -- L -> 1
    7 -> 2 -- H -> 0
    _ -> 1 -- X, Z, W, - -> X

{-# INLINE logicAndNib #-}
logicAndNib :: Word8 -> Word8 -> Word8
logicAndNib !a !b
    | a == 2 || a == 6 || b == 2 || b == 6 = 2
    | (a == 3 || a == 7) && (b == 3 || b == 7) = 3
    | a == 0 || b == 0 = 0
    | otherwise = 1

{-# INLINE logicOrNib #-}
logicOrNib :: Word8 -> Word8 -> Word8
logicOrNib !a !b
    | a == 3 || a == 7 || b == 3 || b == 7 = 3
    | (a == 2 || a == 6) && (b == 2 || b == 6) = 2
    | a == 0 || b == 0 = 0
    | otherwise = 1

{-# INLINE logicXorNib #-}
logicXorNib :: Word8 -> Word8 -> Word8
logicXorNib !a !b
    | a == 0 || b == 0 = 0
    | isZeroOne a && isZeroOne b =
        if toBit a /= toBit b then 3 else 2
    | otherwise = 1
    where
        isZeroOne x = x == 2 || x == 3 || x == 6 || x == 7
        toBit x = x == 3 || x == 7

{-# INLINE logicResolveNib #-}
logicResolveNib :: Word8 -> Word8 -> Word8
logicResolveNib !a !b
    | a == 0 || b == 0 = 0 -- U dominates everything (including Z)
    | a == 1 || b == 1 || a == 8 || b == 8 = 1 -- X / '-' resolves to X
    | a == 4 = b -- Z yields to 0,1,Z,W,L,H
    | b == 4 = a
    | a == b = a
    | a == 2 || a == 3 =
        if b == 2 || b == 3 then 1 else a -- strong 0/1 beats weak W/L/H
    | b == 2 || b == 3 = b
    | otherwise = 5 -- conflicting weak drivers (W, L, H) -> W

-- | Apply a nibble-wise 9-value logic unary function across @nElems@ nibbles of a word.
{-# INLINE mapNibbles1 #-}
mapNibbles1 :: (Word8 -> Word8) -> Int -> Word64 -> Word64
mapNibbles1 f !nElems !w = go 0 0
    where
        go !i !acc
            | i >= nElems = acc
            | otherwise =
                let !sh = i `unsafeShiftL` 2
                    !nib = fromIntegral ((w `unsafeShiftR` sh) .&. 0xF)
                    !r = fromIntegral (f nib) :: Word64
                 in go (i + 1) (acc .|. (r `unsafeShiftL` sh))

-- | Apply a nibble-wise 9-value logic binary function across @nElems@ nibbles.
{-# INLINE mapNibbles2 #-}
mapNibbles2 :: (Word8 -> Word8 -> Word8) -> Int -> Word64 -> Word64 -> Word64
mapNibbles2 f !nElems !wa !wb = go 0 0
    where
        go !i !acc
            | i >= nElems = acc
            | otherwise =
                let !sh = i `unsafeShiftL` 2
                    !na = fromIntegral ((wa `unsafeShiftR` sh) .&. 0xF)
                    !nb = fromIntegral ((wb `unsafeShiftR` sh) .&. 0xF)
                    !r = fromIntegral (f na nb) :: Word64
                 in go (i + 1) (acc .|. (r `unsafeShiftL` sh))

-- | Check whether all valid nibbles in a @Word64@ (masked by @mask@) are strictly
-- 2-state @'0'@ (2) or @'1'@ (3).
{-# INLINE isTwoStateWord #-}
isTwoStateWord :: Word64 -> Word64 -> Bool
isTwoStateWord !w !mask =
    (w .&. (0xEEEEEEEEEEEEEEEE .&. mask)) == (0x2222222222222222 .&. mask)

-- =============================================================================
-- Unary Vector Operations
-- =============================================================================

-- | Execute a lowered unary vector operation ('VecUnOp').
{-# INLINE vecUnOpIO #-}
vecUnOpIO
    :: MemoryPool
    -> UnOpKind
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecUnOpIO !mem !op !kind !width !srcOff !dstOff !dstReg = do
    let !arr = mpVecWords mem
        !nWords = vecWordCount kind width
        !tMask = vecTrailingMask kind width
    case op of
        OpNotBitVec -> notBitLoop arr srcOff dstOff nWords tMask
        OpNotLogicVec -> notLogicLoop arr srcOff dstOff width nWords tMask
        OpNot -> case kind of
            VecBit -> notBitLoop arr srcOff dstOff nWords tMask
            VecLogic -> notLogicLoop arr srcOff dstOff width nWords tMask
        OpReduceAndBitVec -> reduceBit arr srcOff nWords tMask dstReg True
        OpReduceOrBitVec -> reduceBit arr srcOff nWords tMask dstReg False
        OpReduceXorBitVec -> reduceBitXor arr srcOff nWords dstReg
        OpReduceAndLogicVec -> reduceLogic arr srcOff width dstReg 3 logicAndNib
        OpReduceOrLogicVec -> reduceLogic arr srcOff width dstReg 2 logicOrNib
        OpReduceXorLogicVec -> reduceLogic arr srcOff width dstReg 2 logicXorNib
        _ -> return ()
    where
        notBitLoop !arr !sOff !dOff !nW !tM = go 0
            where
                go !k
                    | k >= nW = return ()
                    | otherwise = do
                        w <- readW arr (sOff + k)
                        let !r = if k == nW - 1 then complement w .&. tM else complement w
                        writeW arr (dOff + k) r
                        go (k + 1)

        notLogicLoop !arr !sOff !dOff !wLen !nW !tM = go 0
            where
                go !k
                    | k >= nW = return ()
                    | otherwise = do
                        w <- readW arr (sOff + k)
                        let !mask = if k == nW - 1 then tM else complement 0
                            !r =
                                if isTwoStateWord w mask
                                    then w `xor` (0x1111111111111111 .&. mask)
                                    else
                                        let !r0 = wLen .&. 15
                                            !nEl = if k == nW - 1 && r0 /= 0 then r0 else 16
                                         in mapNibbles1 logicNotNib nEl w
                        writeW arr (dOff + k) r
                        go (k + 1)

        reduceBit !arr !sOff !nW !tM !dReg !isAnd = go 0 (if isAnd then 1 else 0)
            where
                go !k !acc
                    | k >= nW = do
                        writeIntIO (mpInts mem) dReg acc
                        writeTagIO (mpTags mem) dReg TagBit
                    | otherwise = do
                        w <- readW arr (sOff + k)
                        let !mask = if k == nW - 1 then tM else complement 0
                        if isAnd
                            then if (w .&. mask) /= mask then go nW 0 else go (k + 1) 1
                            else if (w .&. mask) /= 0 then go nW 1 else go (k + 1) 0

        reduceBitXor !arr !sOff !nW !dReg = go 0 (0 :: Word64)
            where
                go !k !acc
                    | k >= nW = do
                        writeIntIO (mpInts mem) dReg (popCount acc .&. 1)
                        writeTagIO (mpTags mem) dReg TagBit
                    | otherwise = do
                        w <- readW arr (sOff + k)
                        go (k + 1) (acc `xor` w)

        reduceLogic !arr !sOff !wLen !dReg !initNib f = go 0 initNib
            where
                go !i !acc
                    | i >= wLen = do
                        writeIntIO (mpInts mem) dReg (fromIntegral acc)
                        writeTagIO (mpTags mem) dReg TagLogic
                    | otherwise = do
                        el <- readElemRaw arr VecLogic sOff i
                        go (i + 1) (f acc el)

-- | Execute a fused slice-and-reduce on a lowered vector without intermediate allocation.
{-# INLINE vecReduceSliceIO #-}
vecReduceSliceIO
    :: MemoryPool
    -> UnOpKind
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecReduceSliceIO !mem !op !kind !srcWidth !srcOff !actualStart !step !sliceLen !dstReg = do
    let !arr = mpVecWords mem
    case kind of
        VecBit -> case op of
            o | o == OpReduceAndBitVec || o == OpReduceAnd || o == OpReduceAndLogicVec -> do
                let loop !i
                        | i >= sliceLen = finishBit 1
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecBit srcOff sp
                                    else pure 0
                            if (el .&. 1) == 0 then finishBit 0 else loop (i + 1)
                loop 0
            o | o == OpReduceOrBitVec || o == OpReduceOr || o == OpReduceOrLogicVec -> do
                let loop !i
                        | i >= sliceLen = finishBit 0
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecBit srcOff sp
                                    else pure 0
                            if (el .&. 1) /= 0 then finishBit 1 else loop (i + 1)
                loop 0
            _ -> do
                let loop !i !acc
                        | i >= sliceLen = finishBit acc
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecBit srcOff sp
                                    else pure 0
                            loop (i + 1) (acc `xor` (fromIntegral el .&. 1))
                loop 0 0
        VecLogic -> case op of
            o | o == OpReduceAndLogicVec || o == OpReduceAnd || o == OpReduceAndBitVec -> do
                let loop !i !acc
                        | i >= sliceLen = finishLogic (fromIntegral acc)
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecLogic srcOff sp
                                    else pure 0
                            let !next = logicAndNib acc el
                            if next == 2 then finishLogic 2 else loop (i + 1) next
                loop 0 3
            o | o == OpReduceOrLogicVec || o == OpReduceOr || o == OpReduceOrBitVec -> do
                let loop !i !acc
                        | i >= sliceLen = finishLogic (fromIntegral acc)
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecLogic srcOff sp
                                    else pure 0
                            let !next = logicOrNib acc el
                            if next == 3 then finishLogic 3 else loop (i + 1) next
                loop 0 2
            _ -> do
                let loop !i !acc
                        | i >= sliceLen = finishLogic (fromIntegral acc)
                        | otherwise = do
                            let !sp = actualStart + i * step
                            el <-
                                if sp >= 0 && sp < srcWidth
                                    then readElemRaw arr VecLogic srcOff sp
                                    else pure 0
                            loop (i + 1) (logicXorNib acc el)
                loop 0 2
    where
        finishBit !v = do
            writeIntIO (mpInts mem) dstReg v
            writeTagIO (mpTags mem) dstReg TagBit
        finishLogic !v = do
            writeIntIO (mpInts mem) dstReg v
            writeTagIO (mpTags mem) dstReg TagLogic

-- =============================================================================
-- Binary Vector Operations
-- =============================================================================

-- | Execute a lowered binary vector operation ('VecBinOp').
{-# INLINE vecBinOpIO #-}
vecBinOpIO
    :: MemoryPool
    -> BinOpKind
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> IO ()
vecBinOpIO !mem !op !kind !w1 !w2 !off1 !off2 !dstOff !s1Reg !s2Reg !dstReg = do
    let !arr = mpVecWords mem
        !nW1 = vecWordCount kind w1
        !tMask1 = vecTrailingMask kind w1
    case op of
        -- Bitwise vector ops
        OpAndBitVec -> bitBin arr off1 off2 dstOff nW1 tMask1 (.&.) False
        OpOrBitVec -> bitBin arr off1 off2 dstOff nW1 tMask1 (.|.) False
        OpXorBitVec -> bitBin arr off1 off2 dstOff nW1 tMask1 xor False
        OpAndLogicVec -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 0
        OpOrLogicVec -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 1
        OpXorLogicVec -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 2
        OpAnd -> case kind of
            VecBit -> bitBin arr off1 off2 dstOff nW1 tMask1 (.&.) False
            VecLogic -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 0
        OpOr -> case kind of
            VecBit -> bitBin arr off1 off2 dstOff nW1 tMask1 (.|.) False
            VecLogic -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 1
        OpXor -> case kind of
            VecBit -> bitBin arr off1 off2 dstOff nW1 tMask1 xor False
            VecLogic -> logicBin arr off1 off2 dstOff w1 nW1 tMask1 2

        -- Concatenation (handles Vec-Vec, Vec-Scalar w2==0, and Scalar-Vec w1==0)
        OpConcatBitVec -> concatVecAny arr kind w1 w2 off1 off2 dstOff s1Reg s2Reg
        OpConcatLogicVec -> concatVecAny arr kind w1 w2 off1 off2 dstOff s1Reg s2Reg
        OpConcat -> concatVecAny arr kind w1 w2 off1 off2 dstOff s1Reg s2Reg

        -- Shifts / Rotates (s2Reg holds Int shift count)
        OpSllBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 0
        OpSrlBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 1
        OpSlaBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 2
        OpSraBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 3
        OpRolBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 4
        OpRorBitVec -> shiftVec arr VecBit w1 off1 dstOff s2Reg 5
        OpSllLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 0
        OpSrlLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 1
        OpSlaLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 2
        OpSraLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 3
        OpRolLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 4
        OpRorLogicVec -> shiftVec arr VecLogic w1 off1 dstOff s2Reg 5

        -- Relational ops (same width w1 == w2)
        OpEq -> writeBool dstReg =<< vecEqWordsIO arr off1 arr off2 nW1
        OpEqBitVec -> writeBool dstReg =<< vecEqWordsIO arr off1 arr off2 nW1
        OpEqLogicVec -> writeBool dstReg =<< vecEqWordsIO arr off1 arr off2 nW1
        OpNeq -> writeBool dstReg . not =<< vecEqWordsIO arr off1 arr off2 nW1
        OpNeqBitVec -> writeBool dstReg . not =<< vecEqWordsIO arr off1 arr off2 nW1
        OpNeqLogicVec -> writeBool dstReg . not =<< vecEqWordsIO arr off1 arr off2 nW1
        OpLt -> lexCmp arr kind w1 off1 off2 dstReg (<)
        OpLtBitVec -> lexCmp arr VecBit w1 off1 off2 dstReg (<)
        OpLtLogicVec -> lexCmp arr VecLogic w1 off1 off2 dstReg (<)
        OpLte -> lexCmp arr kind w1 off1 off2 dstReg (<=)
        OpLteBitVec -> lexCmp arr VecBit w1 off1 off2 dstReg (<=)
        OpLteLogicVec -> lexCmp arr VecLogic w1 off1 off2 dstReg (<=)
        OpGt -> lexCmp arr kind w1 off1 off2 dstReg (>)
        OpGtBitVec -> lexCmp arr VecBit w1 off1 off2 dstReg (>)
        OpGtLogicVec -> lexCmp arr VecLogic w1 off1 off2 dstReg (>)
        OpGte -> lexCmp arr kind w1 off1 off2 dstReg (>=)
        OpGteBitVec -> lexCmp arr VecBit w1 off1 off2 dstReg (>=)
        OpGteLogicVec -> lexCmp arr VecLogic w1 off1 off2 dstReg (>=)
        OpMatchEq -> matchCmp arr kind w1 off1 off2 dstReg False
        OpMatchEqBitVec -> matchCmp arr VecBit w1 off1 off2 dstReg False
        OpMatchEqLogicVec -> matchCmp arr VecLogic w1 off1 off2 dstReg False
        OpMatchNeq -> matchCmp arr kind w1 off1 off2 dstReg True
        OpMatchNeqBitVec -> matchCmp arr VecBit w1 off1 off2 dstReg True
        OpMatchNeqLogicVec -> matchCmp arr VecLogic w1 off1 off2 dstReg True
        _ -> return ()
    where
        writeBool !dReg !b = do
            writeIntIO (mpInts mem) dReg (if b then 1 else 0)
            writeTagIO (mpTags mem) dReg TagBool

        bitBin !arr !o1 !o2 !od !nW !tM f !inv = go 0
            where
                go !k
                    | k >= nW = return ()
                    | otherwise = do
                        a <- readW arr (o1 + k)
                        b <- readW arr (o2 + k)
                        let !r0 = f a b
                            !r1 = if inv then complement r0 else r0
                            !r2 = if k == nW - 1 then r1 .&. tM else r1
                        writeW arr (od + k) r2
                        go (k + 1)

        -- opCode: 0=AND, 1=OR, 2=XOR, 3=NAND, 4=NOR, 5=XNOR
        logicBin !arr !o1 !o2 !od !wLen !nW !tM !opCode = go 0
            where
                go !k
                    | k >= nW = return ()
                    | otherwise = do
                        a <- readW arr (o1 + k)
                        b <- readW arr (o2 + k)
                        let !mask = if k == nW - 1 then tM else complement 0
                            !mE = 0xEEEEEEEEEEEEEEEE .&. mask
                            !m2 = 0x2222222222222222 .&. mask
                            !twoState = (a .&. mE) == m2 && (b .&. mE) == m2
                            !r
                                | twoState = case opCode of
                                    0 -> a .&. b
                                    1 -> a .|. b
                                    2 -> (a `xor` b) .|. (0x2222222222222222 .&. mask)
                                    3 -> (a .&. b) `xor` (0x1111111111111111 .&. mask)
                                    4 -> (a .|. b) `xor` (0x1111111111111111 .&. mask)
                                    _ ->
                                        ((a `xor` b) .|. (0x2222222222222222 .&. mask))
                                            `xor` (0x1111111111111111 .&. mask)
                                | otherwise =
                                    let !nEl =
                                            if k == nW - 1
                                                then
                                                    let r0 = wLen .&. 15
                                                     in if r0 == 0 then 16 else r0
                                                else 16
                                     in case opCode of
                                            0 -> mapNibbles2 logicAndNib nEl a b
                                            1 -> mapNibbles2 logicOrNib nEl a b
                                            2 -> mapNibbles2 logicXorNib nEl a b
                                            3 ->
                                                mapNibbles2
                                                    (\x y -> logicNotNib (logicAndNib x y))
                                                    nEl
                                                    a
                                                    b
                                            4 ->
                                                mapNibbles2
                                                    (\x y -> logicNotNib (logicOrNib x y))
                                                    nEl
                                                    a
                                                    b
                                            _ ->
                                                mapNibbles2
                                                    (\x y -> logicNotNib (logicXorNib x y))
                                                    nEl
                                                    a
                                                    b
                        writeW arr (od + k) r
                        go (k + 1)

        concatVecAny !arr !k !len1 !len2 !o1 !o2 !od !r1 !r2
            | len1 == 0 && len2 == 0 = do
                !elRaw1 <- readIntIO (mpInts mem) r1
                !elRaw2 <- readIntIO (mpInts mem) r2
                let (!w1, !w2, !sh) = case k of
                        VecBit -> (fromIntegral elRaw1 .&. 1, fromIntegral elRaw2 .&. 1, 1)
                        VecLogic -> (fromIntegral elRaw1 .&. 0xF, fromIntegral elRaw2 .&. 0xF, 4)
                writeW arr od (w1 .|. (w2 `unsafeShiftL` sh))
            | len1 == 0 = do
                elRaw <- readIntIO (mpInts mem) r1
                let !el = case k of
                        VecBit -> fromIntegral elRaw .&. 1
                        VecLogic -> fromIntegral elRaw .&. 0xF
                    !nWd = vecWordCount k (1 + len2)
                clearWords arr od nWd
                insertContiguous arr arr k od o2 1 len2
                writeElemRaw arr k od 0 el
            | len2 == 0 = do
                elRaw <- readIntIO (mpInts mem) r2
                let !el = case k of
                        VecBit -> fromIntegral elRaw .&. 1
                        VecLogic -> fromIntegral elRaw .&. 0xF
                    !nW1 = vecWordCount k len1
                    !nWd = vecWordCount k (len1 + 1)
                clearWords arr od nWd
                vecCopyWordsIO arr o1 arr od nW1
                writeElemRaw arr k od len1 el
            | otherwise = do
                let !nW1 = vecWordCount k len1
                    !nWd = vecWordCount k (len1 + len2)
                clearWords arr od nWd
                vecCopyWordsIO arr o1 arr od nW1
                insertContiguous arr arr k od o2 len1 len2

        -- mode: 0=sll, 1=srl, 2=sla, 3=sra, 4=rol, 5=ror
        shiftVec !arr !k !wLen !o1 !od !cntReg !mode = when (wLen > 0) $ do
            cnt <- readIntIO (mpInts mem) cntReg
            let !zeroEl = case k of VecBit -> 0 :: Word8; VecLogic -> 2
                (!m, !n)
                    | cnt >= 0 = (mode, cnt)
                    | otherwise = (flipShiftMode mode, negate cnt)
                shiftElem getEl !lFill !rFill !i = case m of
                    0 -> if i + n < wLen then getEl (i + n) else zeroEl
                    1 -> if i - n >= 0 then getEl (i - n) else zeroEl
                    2 -> if i + n < wLen then getEl (i + n) else rFill
                    3 -> if i - n >= 0 then getEl (i - n) else lFill
                    4 -> getEl ((i + (n `mod` wLen)) `mod` wLen)
                    _ -> getEl ((i - (n `mod` wLen) + wLen) `mod` wLen)
            case k of
                VecBit | wLen <= 64 -> do
                    !w0 <- readW arr o1
                    let getEl !i = fromIntegral ((w0 `unsafeShiftR` i) .&. 1) :: Word8
                        !lFill = getEl 0
                        !rFill = getEl (wLen - 1)
                        build !i !acc
                            | i >= wLen = acc
                            | otherwise =
                                let !el = shiftElem getEl lFill rFill i
                                    !acc' =
                                        if (el .&. 1) /= 0
                                            then acc .|. (1 `unsafeShiftL` i)
                                            else acc
                                 in build (i + 1) acc'
                    writeW arr od (build 0 0)
                VecLogic | wLen <= 16 -> do
                    !w0 <- readW arr o1
                    let getEl !i =
                            fromIntegral ((w0 `unsafeShiftR` (i `unsafeShiftL` 2)) .&. 0xF) :: Word8
                        !lFill = getEl 0
                        !rFill = getEl (wLen - 1)
                        build !i !acc
                            | i >= wLen = acc
                            | otherwise =
                                let !el = fromIntegral (shiftElem getEl lFill rFill i) :: Word64
                                 in build (i + 1) (acc .|. (el `unsafeShiftL` (i `unsafeShiftL` 2)))
                    writeW arr od (build 0 0)
                VecLogic | wLen <= 32 -> do
                    !w0 <- readW arr o1
                    !w1 <- readW arr (o1 + 1)
                    let getEl !i =
                            let !w = if i < 16 then w0 else w1
                             in fromIntegral
                                    ((w `unsafeShiftR` ((i .&. 15) `unsafeShiftL` 2)) .&. 0xF)
                                    :: Word8
                        !lFill = getEl 0
                        !rFill = getEl (wLen - 1)
                        buildWord !base !lim !i !acc
                            | i >= lim = acc
                            | otherwise =
                                let !el =
                                        fromIntegral (shiftElem getEl lFill rFill (base + i))
                                            :: Word64
                                 in buildWord
                                        base
                                        lim
                                        (i + 1)
                                        (acc .|. (el `unsafeShiftL` (i `unsafeShiftL` 2)))
                    writeW arr od (buildWord 0 16 0 0)
                    writeW arr (od + 1) (buildWord 16 (wLen - 16) 0 0)
                _ | o1 /= od -> shiftFrom m n zeroEl arr o1
                _ -> do
                    let !nW = vecWordCount k wLen
                    snapArr <- newArray_ (0, max 0 (nW - 1)) :: IO (IOUArray Int Word64)
                    vecCopyWordsIO arr o1 snapArr 0 nW
                    shiftFrom m n zeroEl snapArr 0
            where
                shiftFrom !m !n !zeroEl !srcArr !sOff = do
                    !lFill <- readElemRaw srcArr k sOff 0
                    !rFill <- readElemRaw srcArr k sOff (wLen - 1)
                    let !nW = vecWordCount k wLen
                        loop !i
                            | i >= wLen = return ()
                            | otherwise = do
                                !el <- case m of
                                    0 ->
                                        if i + n < wLen
                                            then readElemRaw srcArr k sOff (i + n)
                                            else return zeroEl
                                    1 ->
                                        if i - n >= 0
                                            then readElemRaw srcArr k sOff (i - n)
                                            else return zeroEl
                                    2 ->
                                        if i + n < wLen
                                            then readElemRaw srcArr k sOff (i + n)
                                            else return rFill
                                    3 ->
                                        if i - n >= 0
                                            then readElemRaw srcArr k sOff (i - n)
                                            else return lFill
                                    4 -> readElemRaw srcArr k sOff ((i + (n `mod` wLen)) `mod` wLen)
                                    _ ->
                                        readElemRaw
                                            srcArr
                                            k
                                            sOff
                                            ((i - (n `mod` wLen) + wLen) `mod` wLen)
                                writeElemRaw arr k od i el
                                loop (i + 1)
                    clearWords arr od nW
                    loop 0

        flipShiftMode = \case
            0 -> 1
            1 -> 0
            2 -> 3
            3 -> 2
            4 -> 5
            _ -> 4

        lexCmp !arr !k !wLen !o1 !o2 !dReg cmp = go 0
            where
                go !i
                    | i >= wLen = writeBool dReg (cmp (0 :: Word8) 0)
                    | otherwise = do
                        a <- readElemRaw arr k o1 i
                        b <- readElemRaw arr k o2 i
                        if a == b
                            then go (i + 1)
                            else writeBool dReg (cmp a b)

        matchCmp !arr !k !wLen !o1 !o2 !dReg !negateRes =
            case k of
                VecBit -> do
                    eq <- vecEqWordsIO arr o1 arr o2 (vecWordCount VecBit wLen)
                    let !res = if negateRes then not eq else eq
                    writeIntIO (mpInts mem) dReg (if res then 1 else 0)
                    writeTagIO (mpTags mem) dReg TagBit
                VecLogic -> go 0 3
                    where
                        go !i !acc
                            | i >= wLen = do
                                let !out = if negateRes then logicNotNib acc else acc
                                writeIntIO (mpInts mem) dReg (fromIntegral out)
                                writeTagIO (mpTags mem) dReg TagLogic
                            | otherwise = do
                                a <- readElemRaw arr VecLogic o1 i
                                b <- readElemRaw arr VecLogic o2 i
                                let !pairRes
                                        | a == 8 || b == 8 = 3
                                        | a == 0 || b == 0 = 0
                                        | (a == 2 || a == 6) && (b == 2 || b == 6) = 3
                                        | (a == 3 || a == 7) && (b == 3 || b == 7) = 3
                                        | (a == 2 || a == 6 || a == 3 || a == 7)
                                            && (b == 2 || b == 6 || b == 3 || b == 7) =
                                            2
                                        | otherwise = 1
                                go (i + 1) (logicAndNib acc pairRes)

-- =============================================================================
-- Numeric Vector Arithmetic (numeric_std)
-- =============================================================================

-- | Read a lowered vector as a signed or unsigned 'Integer' (MSB = element 0).
vecToIntegerIO
    :: IOUArray Int Word64
    -> VecRepKind
    -> Int
    -> Int
    -> Bool
    -> IO Integer
vecToIntegerIO !arr !kind !w !off !isSigned
    | w <= 0 = return 0
    | w <= 64 = do
        u <- vecToWord64IO arr kind w off
        if isSigned && testBit u (w - 1)
            then return $! toInteger u - (1 `shiftL` w)
            else return $! toInteger u
    | otherwise = do
        let go !i !acc
                | i >= w = return acc
                | otherwise = do
                    el <- readElemRaw arr kind off i
                    let !b = isOneElem kind el
                    go (i + 1) ((acc `shiftL` 1) .|. (if b then 1 else 0))
        u <- go 0 0
        if isSigned && testBit u (w - 1)
            then return $! u - (1 `shiftL` w)
            else return u

-- | Reverse all 64 bits of a 'Word64' via SWAR butterfly swaps.
{-# INLINE bitrev64 #-}
bitrev64 :: Word64 -> Word64
bitrev64 !x0 =
    let !x1 =
            ((x0 .&. 0x5555555555555555) `unsafeShiftL` 1)
                .|. ((x0 `unsafeShiftR` 1) .&. 0x5555555555555555)
        !x2 =
            ((x1 .&. 0x3333333333333333) `unsafeShiftL` 2)
                .|. ((x1 `unsafeShiftR` 2) .&. 0x3333333333333333)
        !x3 =
            ((x2 .&. 0x0F0F0F0F0F0F0F0F) `unsafeShiftL` 4)
                .|. ((x2 `unsafeShiftR` 4) .&. 0x0F0F0F0F0F0F0F0F)
        !x4 =
            ((x3 .&. 0x00FF00FF00FF00FF) `unsafeShiftL` 8)
                .|. ((x3 `unsafeShiftR` 8) .&. 0x00FF00FF00FF00FF)
        !x5 =
            ((x4 .&. 0x0000FFFF0000FFFF) `unsafeShiftL` 16)
                .|. ((x4 `unsafeShiftR` 16) .&. 0x0000FFFF0000FFFF)
     in (x5 `unsafeShiftL` 32) .|. (x5 `unsafeShiftR` 32)

-- | Fast @Word64@ gather for vectors of width @1 <= w <= 64@ (MSB = element 0).
{-# INLINE vecToWord64IO #-}
vecToWord64IO :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> IO Word64
vecToWord64IO !arr VecBit !w !off
    | w <= 0 = return 0
    | otherwise = do
        !raw <- readW arr off
        let !rev = bitrev64 raw
        return $! if w < 64 then rev `unsafeShiftR` (64 - w) else rev
vecToWord64IO !arr VecLogic !w !off
    | w <= 16 = do
        !w0 <- readW arr off
        let go !i !acc
                | i >= w = acc
                | otherwise =
                    let !nib = (w0 `unsafeShiftR` (i `unsafeShiftL` 2)) .&. 0xF
                        !bitVal = if nib == 3 || nib == 7 then 1 else 0
                     in go (i + 1) ((acc `unsafeShiftL` 1) .|. bitVal)
        return $! go 0 0
    | w <= 32 = do
        !w0 <- readW arr off
        !w1 <- readW arr (off + 1)
        let go !i !acc
                | i >= w = acc
                | otherwise =
                    let !word = if i < 16 then w0 else w1
                        !nib = (word `unsafeShiftR` ((i .&. 15) `unsafeShiftL` 2)) .&. 0xF
                        !bitVal = if nib == 3 || nib == 7 then 1 else 0
                     in go (i + 1) ((acc `unsafeShiftL` 1) .|. bitVal)
        return $! go 0 0
    | otherwise = go 0 0
    where
        go !i !acc
            | i >= w = return acc
            | otherwise = do
                el <- readElemRaw arr VecLogic off i
                let !bitVal = if el == 3 || el == 7 then 1 else 0
                go (i + 1) ((acc `unsafeShiftL` 1) .|. bitVal)

{-# INLINE isOneElem #-}
isOneElem :: VecRepKind -> Word8 -> Bool
isOneElem VecBit !e = (e .&. 1) /= 0
isOneElem VecLogic !e = e == 3 || e == 7

-- | Sign-extend a @w@-bit unsigned value (@1 <= w <= 64@) to signed @Int64@.
{-# INLINE vecU64ToInt64 #-}
vecU64ToInt64 :: Int -> Word64 -> Int64
vecU64ToInt64 !w !u
    | w >= 64 = fromIntegral u
    | testBit u (w - 1) = fromIntegral (u .|. complement ((1 `unsafeShiftL` w) - 1))
    | otherwise = fromIntegral u

-- | Write a @Word64@ (for @w <= 64@) into a lowered vector (MSB = element 0).
{-# INLINE word64ToVecIO #-}
word64ToVecIO :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> Word64 -> IO ()
word64ToVecIO !arr VecBit !w !off !val = when (w > 0) $ do
    let !sh = if w < 64 then val `unsafeShiftL` (64 - w) else val
    writeW arr off (bitrev64 sh)
word64ToVecIO !arr VecLogic !w !off !val = do
    let !nW = vecWordCount VecLogic w
        buildWord !k !lim !j !acc
            | j >= lim = acc
            | otherwise =
                let !elemIdx = (k `unsafeShiftL` 4) + j
                    !bitPos = w - 1 - elemIdx
                    !nib = (if ((val `unsafeShiftR` bitPos) .&. 1) /= 0 then 3 else 2) :: Word64
                 in buildWord k lim (j + 1) (acc .|. (nib `unsafeShiftL` (j `unsafeShiftL` 2)))
        writeLoop !k
            | k >= nW = return ()
            | otherwise = do
                let !lim = min 16 (w - (k `unsafeShiftL` 4))
                writeW arr (off + k) (buildWord k lim 0 0)
                writeLoop (k + 1)
    writeLoop 0

-- | Write an arbitrary-precision 'Integer' into a lowered vector (MSB = element 0).
integerToVecIO :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> Integer -> IO ()
integerToVecIO !arr !kind !w !off !val
    | w <= 64 = word64ToVecIO arr kind w off (fromIntegral val)
    | otherwise = do
        let !nW = vecWordCount kind w
        clearWords arr off nW
        let go !i
                | i >= w = return ()
                | otherwise = do
                    let !bitPos = w - 1 - i
                        !b = testBit val bitPos
                        !el = case kind of
                            VecBit -> if b then 1 else 0
                            VecLogic -> if b then 3 else 2
                    writeElemRaw arr kind off i el
                    go (i + 1)
        go 0

-- | Execute a lowered @numeric_std@ operation ('VecArith').
{-# INLINE vecArithIO #-}
vecArithIO
    :: MemoryPool
    -> VectorOp
    -> VecRepKind
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> IO ()
vecArithIO !mem !vop !kind !w1 !w2 !dw !off1 !off2 !dstOff !arg0Reg !arg1Reg !dstReg =
    case vop of
        VecToInteger isSigned -> do
            !res <-
                if w1 <= 64
                    then do
                        u <- vecToWord64IO arr kind w1 off1
                        return $!
                            if isSigned
                                then fromIntegral (vecU64ToInt64 w1 u)
                                else fromIntegral u
                    else fromIntegral <$> vecToIntegerIO arr kind w1 off1 isSigned
            writeIntIO (mpInts mem) dstReg res
            writeTagIO (mpTags mem) dstReg TagInt
        VecToUnsigned _ -> toFixedVec
        VecToSigned _ -> toFixedVec
        VecResize isSigned _ -> runResize arr isSigned
        VecAdd isSigned _ -> runArithBin arr isSigned (+) (+)
        VecSub isSigned _ -> runArithBin arr isSigned (-) (-)
        VecMul isSigned _ _ -> runArithBin arr isSigned (*) (*)
        VecEq isSigned -> cmpArith arr isSigned (==) (==) (==)
        VecNeq isSigned -> cmpArith arr isSigned (/=) (/=) (/=)
        VecLt isSigned -> cmpArith arr isSigned (<) (<) (<)
        VecLte isSigned -> cmpArith arr isSigned (<=) (<=) (<=)
        VecGt isSigned -> cmpArith arr isSigned (>) (>) (>)
        VecGte isSigned -> cmpArith arr isSigned (>=) (>=) (>=)
        VecShiftLeft _ isBit ->
            vecBinOpIO
                mem
                (if isBit then OpSllBitVec else OpSllLogicVec)
                kind
                w1
                0
                off1
                off2
                dstOff
                arg0Reg
                arg1Reg
                dstReg
        VecShiftRight isSigned isBit ->
            let !op = case (isSigned, isBit) of
                    (True, True) -> OpSraBitVec
                    (True, False) -> OpSraLogicVec
                    (False, True) -> OpSrlBitVec
                    (False, False) -> OpSrlLogicVec
             in vecBinOpIO mem op kind w1 0 off1 off2 dstOff arg0Reg arg1Reg dstReg
        VecRotLeft _ isBit ->
            vecBinOpIO
                mem
                (if isBit then OpRolBitVec else OpRolLogicVec)
                kind
                w1
                0
                off1
                off2
                dstOff
                arg0Reg
                arg1Reg
                dstReg
        VecRotRight _ isBit ->
            vecBinOpIO
                mem
                (if isBit then OpRorBitVec else OpRorLogicVec)
                kind
                w1
                0
                off1
                off2
                dstOff
                arg0Reg
                arg1Reg
                dstReg
        VecIsX -> do
            hasX <- case kind of
                VecBit -> return False
                VecLogic -> checkLogicX 0 (vecWordCount VecLogic w1) (vecTrailingMask VecLogic w1)
            writeIntIO (mpInts mem) dstReg (if hasX then 1 else 0)
            writeTagIO (mpTags mem) dstReg TagBool
        VecToHString -> do
            txt <- formatHStringIO arr kind w1 off1
            writeMemPool mem dstReg (VString txt)
        _ -> return ()
    where
        !arr = mpVecWords mem
        checkLogicX !k !nW !tM
            | k >= nW = return False
            | otherwise = do
                w <- readW arr (off1 + k)
                let !mask = if k == nW - 1 then tM else complement 0
                if (w .&. 0xAAAAAAAAAAAAAAAA .&. mask) /= (0x2222222222222222 .&. mask)
                    then return True
                    else checkLogicX (k + 1) nW tM
        formatHStringIO !wArr !knd !wLen !sOff
            | wLen <= 0 = return T.empty
            | otherwise = do
                let !remBits = wLen .&. 3
                    !topBits = if remBits == 0 then 4 else remBits
                    !nChars = (wLen + 3) `unsafeShiftR` 2
                    readNibble !startBit !nbits = goBit 0 0 True
                        where
                            goBit !b !acc !ok
                                | b >= nbits = return $! if ok then hexNibbleChar acc else 'X'
                                | otherwise = do
                                    el <- readElemRaw wArr knd sOff (startBit + b)
                                    let (!acc', !ok') = case knd of
                                            VecBit -> (acc * 2 + fromIntegral (el .&. 1), ok)
                                            VecLogic -> case el .&. 0xF of
                                                2 -> (acc * 2, ok)
                                                6 -> (acc * 2, ok)
                                                3 -> (acc * 2 + 1, ok)
                                                7 -> (acc * 2 + 1, ok)
                                                _ -> (acc * 2, False)
                                    goBit (b + 1) acc' ok'
                    loopChar !i !bitPos !accChars
                        | i >= nChars = return (T.pack (reverse accChars))
                        | otherwise = do
                            let !nb = if i == 0 then topBits else 4
                            ch <- readNibble bitPos nb
                            loopChar (i + 1) (bitPos + nb) (ch : accChars)
                loopChar 0 0 []
        readArgArith64 !isSigned !w !off !reg
            | w == 0 = fromIntegral <$> readIntIO (mpInts mem) reg
            | isSigned = do
                u <- vecToWord64IO arr kind w off
                return $! fromIntegral (vecU64ToInt64 w u)
            | otherwise = vecToWord64IO arr kind w off
        readArgInteger !w !off !reg !isSigned
            | w == 0 = toInteger <$> readIntIO (mpInts mem) reg
            | otherwise = vecToIntegerIO arr kind w off isSigned
        toFixedVec
            | dw <= 64 = do
                v <- readIntIO (mpInts mem) arg0Reg
                word64ToVecIO arr kind dw dstOff (fromIntegral v)
            | otherwise = do
                v <- readIntIO (mpInts mem) arg0Reg
                integerToVecIO arr kind dw dstOff (toInteger v)
        runResize !wArr !isSigned
            | dw <= 0 = return ()
            | kind == VecBit && w1 <= 64 && dw <= 64 = do
                u <- vecToWord64IO wArr VecBit w1 off1
                let !v = if isSigned then fromIntegral (vecU64ToInt64 w1 u) else u
                word64ToVecIO wArr VecBit dw dstOff v
            | otherwise = do
                let !zeroEl = case kind of VecBit -> (0 :: Word8); VecLogic -> 2
                    !oneEl = case kind of VecBit -> (1 :: Word8); VecLogic -> 3
                fillEl <-
                    if isSigned && w1 > 0
                        then do
                            s0 <- readElemRaw wArr kind off1 0
                            let !is1 = case kind of VecBit -> (s0 .&. 1) /= 0; VecLogic -> s0 == 3
                            return $! if is1 then oneEl else zeroEl
                        else return zeroEl
                let !dnw = vecWordCount kind dw
                    !tmask = vecTrailingMask kind dw
                    !fillPat = case kind of
                        VecBit -> if (fillEl .&. 1) /= 0 then complement 0 else 0
                        VecLogic -> 0x1111111111111111 * fromIntegral fillEl
                    fillWords !k
                        | k >= dnw = return ()
                        | otherwise = do
                            let !w = if k == dnw - 1 then fillPat .&. tmask else fillPat
                            writeW wArr (dstOff + k) w
                            fillWords (k + 1)
                    !cp = min w1 dw
                if off1 == dstOff && w1 == dw
                    then return ()
                    else do
                        !vals <- mapM (\i -> readElemRaw wArr kind off1 (w1 - 1 - i)) [0 .. cp - 1]
                        fillWords 0
                        let writeBack !i [] = return ()
                            writeBack !i (el : rest) = do
                                writeElemRaw wArr kind dstOff (dw - 1 - i) el
                                writeBack (i + 1) rest
                        writeBack 0 vals
        runArithBin !wArr !isSigned opW opI =
            if w1 <= 64 && w2 <= 64 && dw <= 64
                then do
                    a <- readArgArith64 isSigned w1 off1 arg0Reg
                    b <- readArgArith64 isSigned w2 off2 arg1Reg
                    word64ToVecIO wArr kind dw dstOff (opW a b)
                else do
                    a <- readArgInteger w1 off1 arg0Reg isSigned
                    b <- readArgInteger w2 off2 arg1Reg isSigned
                    integerToVecIO wArr kind dw dstOff (opI a b)
        cmpArith !wArr !isSigned cmpU cmpS cmpI = do
            res <-
                if w1 <= 64 && w2 <= 64
                    then
                        if isSigned
                            then do
                                a <-
                                    if w1 == 0
                                        then fromIntegral <$> readIntIO (mpInts mem) arg0Reg
                                        else vecU64ToInt64 w1 <$> vecToWord64IO wArr kind w1 off1
                                b <-
                                    if w2 == 0
                                        then fromIntegral <$> readIntIO (mpInts mem) arg1Reg
                                        else vecU64ToInt64 w2 <$> vecToWord64IO wArr kind w2 off2
                                return $! cmpS (a :: Int64) b
                            else case (w1, w2) of
                                (0, _) -> do
                                    ia <- readIntIO (mpInts mem) arg0Reg
                                    if ia < 0
                                        then return $! cmpS (0 :: Int64) 1
                                        else
                                            cmpU (fromIntegral ia :: Word64)
                                                <$> vecToWord64IO wArr kind w2 off2
                                (_, 0) -> do
                                    ib <- readIntIO (mpInts mem) arg1Reg
                                    if ib < 0
                                        then return $! cmpS (1 :: Int64) 0
                                        else do
                                            a <- vecToWord64IO wArr kind w1 off1
                                            return $! cmpU a (fromIntegral ib :: Word64)
                                _ -> do
                                    a <- vecToWord64IO wArr kind w1 off1
                                    b <- vecToWord64IO wArr kind w2 off2
                                    return $! cmpU a b
                    else do
                        a <- readArgInteger w1 off1 arg0Reg isSigned
                        b <- readArgInteger w2 off2 arg1Reg isSigned
                        return $! cmpI a b
            writeIntIO (mpInts mem) dstReg (if res then 1 else 0)
            writeTagIO (mpTags mem) dstReg TagBool

-- | Execute unary vector negation @-arg@ on a lowered vector.
vecNegIO :: MemoryPool -> VecRepKind -> Bool -> Int -> Int -> Int -> Int -> IO ()
vecNegIO !mem !kind !isSigned !w1 !dw !off1 !dstOff = do
    let !wArr = mpVecWords mem
    if w1 <= 64 && dw <= 64
        then do
            u <- vecToWord64IO wArr kind w1 off1
            let !a = if isSigned then fromIntegral (vecU64ToInt64 w1 u) else u
            word64ToVecIO wArr kind dw dstOff (0 - a)
        else do
            a <- vecToIntegerIO wArr kind w1 off1 isSigned
            integerToVecIO wArr kind dw dstOff (negate a)

-- =============================================================================
-- Driver Resolution
-- =============================================================================

-- | Resolve multiple lowered vector driver registers into @dstOff@.
vecResolveIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> [Int]
    -> Int
    -> IO ()
vecResolveIO !mem !kind !width !drvOffs !dstOff =
    case drvOffs of
        [] -> return ()
        [d0] -> vecCopyWordsIO (mpVecWords mem) d0 (mpVecWords mem) dstOff (vecWordCount kind width)
        (d0 : rest) -> do
            let !arr = mpVecWords mem
                !nW = vecWordCount kind width
            vecCopyWordsIO arr d0 arr dstOff nW
            case kind of
                VecBit ->
                    -- Wired-OR fallback for multi-driver bit_vector
                    forM_ rest $ \dOff ->
                        let loop !k
                                | k >= nW = return ()
                                | otherwise = do
                                    a <- readW arr (dstOff + k)
                                    b <- readW arr (dOff + k)
                                    writeW arr (dstOff + k) (a .|. b)
                                    loop (k + 1)
                         in loop 0
                VecLogic ->
                    forM_ rest $ \dOff ->
                        let loop !k
                                | k >= nW = return ()
                                | otherwise = do
                                    a <- readW arr (dstOff + k)
                                    b <- readW arr (dOff + k)
                                    let !nEl =
                                            if k == nW - 1
                                                then
                                                    let r0 = width .&. 15
                                                     in if r0 == 0 then 16 else r0
                                                else 16
                                    writeW arr (dstOff + k) (mapNibbles2 logicResolveNib nEl a b)
                                    loop (k + 1)
                         in loop 0

-- =============================================================================
-- Boxing & Unboxing Boundaries
-- =============================================================================

-- | Unpack a lowered unboxed vector directly into a 'BS.ByteString' without
-- intermediate list or array allocations.
vecToByteStringIO :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> IO BS.ByteString
vecToByteStringIO !arr !kind !width !srcOff =
    createByteStringCompat width $ \ptr -> case kind of
        VecBit ->
            let wordLoop !wi !pos
                    | pos >= width = return ()
                    | otherwise = do
                        !w <- readW arr (srcOff + wi)
                        let !lim = min width (pos + 64)
                            bitLoop !i
                                | i >= lim = return ()
                                | otherwise = do
                                    pokeElemOff
                                        ptr
                                        i
                                        ( fromIntegral ((w `unsafeShiftR` (i .&. 63)) .&. 1)
                                            :: Word8
                                        )
                                    bitLoop (i + 1)
                        bitLoop pos
                        wordLoop (wi + 1) lim
             in wordLoop 0 0
        VecLogic ->
            let wordLoop !wi !pos
                    | pos >= width = return ()
                    | otherwise = do
                        !w <- readW arr (srcOff + wi)
                        let !lim = min width (pos + 16)
                            nibLoop !i
                                | i >= lim = return ()
                                | otherwise = do
                                    let !nib =
                                            (w `unsafeShiftR` ((i .&. 15) `unsafeShiftL` 2)) .&. 0xF
                                    pokeElemOff ptr i (fromIntegral nib :: Word8)
                                    nibLoop (i + 1)
                        nibLoop pos
                        wordLoop (wi + 1) lim
             in wordLoop 0 0

-- | Replicate a scalar element register @srcReg@ @width@ times into @dstOff@.
{-# INLINE vecSplatElemIO #-}
vecSplatElemIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> MemIndex
    -> Int
    -> IO ()
vecSplatElemIO !mem !kind !width !srcReg !dstOff = do
    !elRaw <- readIntIO (mpInts mem) srcReg
    let !arr = mpVecWords mem
        !nW = vecWordCount kind width
        !tMask = vecTrailingMask kind width
        !fillWord = case kind of
            VecBit -> if (elRaw .&. 1) /= 0 then complement 0 else 0
            VecLogic ->
                let !nib = fromIntegral (elRaw .&. 0xF) :: Word64
                 in 0x1111111111111111 * nib
        go !k
            | k >= nW = return ()
            | otherwise = do
                let !wVal = if k == nW - 1 then fillWord .&. tMask else fillWord
                writeW arr (dstOff + k) wVal
                go (k + 1)
    go 0

-- | Pack a lowered unboxed vector register into a boxed 'VBitVector' or
-- 'VLogicVector' in @dstReg@.
{-# INLINE vecBoxIO #-}
vecBoxIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> Int
    -> MemIndex
    -> IO ()
vecBoxIO !mem !kind !width !srcOff !dstReg = do
    bs <- vecToByteStringIO (mpVecWords mem) kind width srcOff
    writeMemPool mem dstReg $ case kind of
        VecBit -> VBitVector bs
        VecLogic -> VLogicVector bs

-- | Unpack a boxed 'VBitVector' / 'VLogicVector' / 'VArray' in @srcReg@ into a
-- lowered unboxed vector register at @dstOff@ without intermediate list allocs.
{-# INLINE vecUnboxIO #-}
vecUnboxIO
    :: MemoryPool
    -> VecRepKind
    -> Int
    -> MemIndex
    -> Int
    -> IO ()
vecUnboxIO !mem !kind !width !srcReg !dstOff = do
    v <- readMemPool mem srcReg
    let !arr = mpVecWords mem
        !nW = vecWordCount kind width
    case v of
        VBitVector bs -> packBytesDirect arr VecBit width dstOff nW bs
        VLogicVector bs -> packBytesDirect arr VecLogic width dstOff nW bs
        VArray elems -> packArrayDirect arr kind width dstOff nW elems
        _ -> clearWords arr dstOff nW

packBytesDirect :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> Int -> BS.ByteString -> IO ()
packBytesDirect !arr !kind !w !dstOff !nW !bs = do
    let (!fp, !off, !bsLen) = BSI.toForeignPtr bs
        !limTotal = min w bsLen
    withForeignPtr fp $ \ptr ->
        let !srcPtr = ptr `plusPtr` off
         in case kind of
                VecBit ->
                    let wordLoop !k
                            | k >= nW = return ()
                            | otherwise = do
                                let !base = k * 64
                                    !lim = min 64 (limTotal - base)
                                    bitLoop !j !acc
                                        | j >= lim = return acc
                                        | otherwise = do
                                            !b <- peekByteOff srcPtr (base + j) :: IO Word8
                                            let !acc' =
                                                    if (b .&. 1) /= 0
                                                        then acc .|. (1 `unsafeShiftL` j)
                                                        else acc
                                            bitLoop (j + 1) acc'
                                !wVal <- if lim > 0 then bitLoop 0 0 else return 0
                                writeW arr (dstOff + k) wVal
                                wordLoop (k + 1)
                     in wordLoop 0
                VecLogic ->
                    let wordLoop !k
                            | k >= nW = return ()
                            | otherwise = do
                                let !base = k * 16
                                    !lim = min 16 (limTotal - base)
                                    nibLoop !j !acc
                                        | j >= lim = return acc
                                        | otherwise = do
                                            !b <- peekByteOff srcPtr (base + j) :: IO Word8
                                            let !nib = fromIntegral (b .&. 0xF) :: Word64
                                            nibLoop (j + 1) (acc .|. (nib `unsafeShiftL` (j * 4)))
                                !wVal <- if lim > 0 then nibLoop 0 0 else return 0
                                writeW arr (dstOff + k) wVal
                                wordLoop (k + 1)
                     in wordLoop 0

packArrayDirect :: IOUArray Int Word64 -> VecRepKind -> Int -> Int -> Int -> [Value] -> IO ()
packArrayDirect !arr !kind !w !dstOff !nW elems0 = wordLoop 0 0 elems0
    where
        wordLoop !k !pos _
            | k >= nW = return ()
            | pos >= w = clearRest k
        wordLoop !k !pos xs = case kind of
            VecBit ->
                let !lim = min 64 (w - pos)
                    step !_ !acc [] = return (acc, [])
                    step !j !acc rest
                        | j >= lim = return (acc, rest)
                    step !j !acc (v : vs) =
                        let !acc' =
                                if (elemToByte v .&. 1) /= 0
                                    then acc .|. (1 `unsafeShiftL` j)
                                    else acc
                         in step (j + 1) acc' vs
                 in do
                        (!wVal, rest) <- step 0 0 xs
                        writeW arr (dstOff + k) wVal
                        wordLoop (k + 1) (pos + lim) rest
            VecLogic ->
                let !lim = min 16 (w - pos)
                    step !_ !acc [] = return (acc, [])
                    step !j !acc rest
                        | j >= lim = return (acc, rest)
                    step !j !acc (v : vs) =
                        let !nib = fromIntegral (elemToByte v .&. 0xF) :: Word64
                         in step (j + 1) (acc .|. (nib `unsafeShiftL` (j * 4))) vs
                 in do
                        (!wVal, rest) <- step 0 0 xs
                        writeW arr (dstOff + k) wVal
                        wordLoop (k + 1) (pos + lim) rest

        clearRest !k
            | k >= nW = return ()
            | otherwise = writeW arr (dstOff + k) 0 >> clearRest (k + 1)

        elemToByte = \case
            VBit b -> b .&. 1
            VLogic l -> logic9ToWord8 l
            VEnum e -> fromIntegral e
            VInt i -> fromIntegral i
            _ -> 0
