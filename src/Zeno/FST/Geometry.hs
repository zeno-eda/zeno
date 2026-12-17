{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.Geometry
-- Description : Geometry block serialization (signal bit widths)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module serializes the FST Geometry Block ('blGeom' = 2), which records
-- the bit length and type characteristics of handles 1..maxhandle.
module Zeno.FST.Geometry
    ( writeGeometry
    , writeGeometryLbs
    , encodeGeom
    , SignalGeometry (..)
    )
where

import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.Word (Word64)
import System.IO (Handle, hFlush)

import Zeno.FST.Header (putWord64BE)
import Zeno.FST.Types (blGeom)
import Zeno.FST.Varint (putVarint64)

-- | Signal geometry classification for handle metadata.
data SignalGeometry
    = -- | Bit vector of specified width (> 0)
      GeomBitVector !Int
    | -- | Real/Floating-point signal (encoded as length 0 in geometry)
      GeomReal
    | -- | Zero-length variable (encoded as 0xFFFFFFFF in geometry)
      GeomZeroLen
    deriving (Show, Eq)

-- | Encode a single 'SignalGeometry' entry into a 'BSB.Builder'.
encodeGeom :: SignalGeometry -> BSB.Builder
encodeGeom GeomReal = BSB.word8 0
encodeGeom GeomZeroLen = putVarint64 0xFFFFFFFF
encodeGeom (GeomBitVector len)
    | len <= 0 = putVarint64 0xFFFFFFFF
    | otherwise = putVarint64 (fromIntegral len)
{-# INLINE encodeGeom #-}

-- | Serializes the Geometry block to the trace file handle.
writeGeometry :: Handle -> Word64 -> [SignalGeometry] -> IO ()
writeGeometry h maxHandle geoms =
    writeGeometryLbs h maxHandle (BSB.toLazyByteString (mconcat (map encodeGeom geoms)))

-- | Writes a pre-encoded Geometry payload ('BSL.ByteString') to the trace file handle.
writeGeometryLbs :: Handle -> Word64 -> BSL.ByteString -> IO ()
writeGeometryLbs h maxHandle payloadLbs = do
    let !tlen = fromIntegral (BSL.length payloadLbs) :: Word64
        headerBuilder =
            BSB.word8 blGeom
                <> putWord64BE (tlen + 24) -- Section length (tlen + 3 * 8 bytes)
                <> putWord64BE tlen -- Uncompressed length
                <> putWord64BE maxHandle -- Max handle
    BSL.hPut h (BSB.toLazyByteString headerBuilder <> payloadLbs)
    hFlush h
