{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.Header
-- Description : Fixed-size FST Header block serialization and finalization
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements serialization of the 330-byte FST Header Block
-- (tag 'blHdr' = 0, length 329) and in-place header finalization upon trace close.
module Zeno.FST.Header
    ( writeHeader
    , finalizeHeader
    , putWord64BE
    )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int8)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64, Word8)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, poke)
import System.IO (Handle, SeekMode (AbsoluteSeek), hFlush, hPutStr)
import System.IO.Unsafe (unsafePerformIO)

import Zeno.Compat.IO (hSeekCompat)
import Zeno.FST.Types
    ( blHdr
    , fileTypeVHDL
    , fstDoubleEndtest
    , fstHeaderDateSize
    , fstHeaderSimVersionSize
    )

-- | Serializes a 64-bit word in Big-Endian format.
putWord64BE :: Word64 -> BSB.Builder
putWord64BE = BSB.word64BE

-- | Converts the 64-bit Double endian test value to 8 raw Big-Endian bytes.
doubleToBEBytes :: Double -> BS.ByteString
doubleToBEBytes !d = unsafePerformIO $
    alloca $ \ptrD -> do
        poke ptrD d
        w <- peek (castPtr ptrD :: Ptr Word64)
        return $ BSL.toStrict $ BSB.toLazyByteString (BSB.word64BE w)

-- | Formats a fixed-width string zero-padded to @size@ bytes.
padString :: Int -> String -> BS.ByteString
padString !size str =
    let bs = BS.take size (BS.pack (map (fromIntegral . fromEnum) str))
        padLen = size - BS.length bs
     in bs <> BS.replicate padLen 0

-- | Writes the initial 330-byte FST header to the trace file handle.
writeHeader :: Handle -> Int8 -> IO ()
writeHeader h timescale = do
    now <- getCurrentTime
    let dateStr = formatTime defaultTimeLocale "%a %b %e %H:%M:%S %Y" now
        verBs = padString fstHeaderSimVersionSize "Zeno Pure Haskell FST Writer"
        dateBs = padString fstHeaderDateSize dateStr
        endianBs = doubleToBEBytes fstDoubleEndtest

    let builder =
            BSB.word8 blHdr
                <> putWord64BE 329 -- Section length
                <> putWord64BE 0 -- Start time (placeholder)
                <> putWord64BE 0 -- End time (placeholder)
                <> BSB.byteString endianBs -- Endian test
                <> putWord64BE 4194304 -- Memory used (4MB break size)
                <> putWord64BE 0 -- Num scopes (placeholder)
                <> putWord64BE 0 -- Num vars (placeholder)
                <> putWord64BE 0 -- Max handle (placeholder)
                <> putWord64BE 0 -- VC section count (placeholder)
                <> BSB.int8 timescale -- Timescale (e.g. -18)
                <> BSB.byteString verBs -- Version
                <> BSB.byteString dateBs -- Date
                <> BSB.word8 fileTypeVHDL -- Filetype
                <> putWord64BE 0 -- Timezero (8 bytes 0)

    BSL.hPut h (BSB.toLazyByteString builder)
    hFlush h

-- | Seeks in-place to update the header counters and timestamps upon trace close.
finalizeHeader
    :: Handle
    -> Word64
    -- ^ Start time
    -> Word64
    -- ^ End time
    -> Word64
    -- ^ Scope count
    -> Word64
    -- ^ Var count
    -> Word64
    -- ^ Max handle
    -> Word64
    -- ^ Section count
    -> IO ()
finalizeHeader h startTime endTime numScopes numVars maxHandle numSections = do
    -- Update Start Time and End Time at offset 9
    hSeekCompat h AbsoluteSeek 9
    let timeBuilder = putWord64BE startTime <> putWord64BE endTime
    BSL.hPut h (BSB.toLazyByteString timeBuilder)

    -- Update Scope, Var, MaxHandle, and Section count at offset 41
    hSeekCompat h AbsoluteSeek 41
    let countBuilder =
            putWord64BE numScopes
                <> putWord64BE numVars
                <> putWord64BE maxHandle
                <> putWord64BE numSections
    BSL.hPut h (BSB.toLazyByteString countBuilder)
    hFlush h
