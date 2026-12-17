{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.Varint
-- Description : ULEB128 and SLEB128 variable-length integer encoders/decoders
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements high-performance variable-length integer (varint)
-- encoding and decoding for the FST trace format.
module Zeno.FST.Varint
    ( -- * Unsigned Varint (ULEB128)
      encodeVarint64
    , encodeVarint32
    , putVarint64
    , putVarint32
    , decodeVarint64
    , decodeVarint32

      -- * Signed Varint (SLEB128)
    , encodeSVarint64
    , putSVarint64
    , decodeSVarint64
    )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.Word (Word32, Word64, Word8)

-- | Encode a 64-bit unsigned integer using ULEB128 to a strict 'BS.ByteString'.
encodeVarint64 :: Word64 -> BS.ByteString
encodeVarint64 = BL.toStrict . B.toLazyByteString . putVarint64
{-# INLINE encodeVarint64 #-}

-- | Encode a 32-bit unsigned integer using ULEB128 to a strict 'BS.ByteString'.
encodeVarint32 :: Word32 -> BS.ByteString
encodeVarint32 = encodeVarint64 . fromIntegral
{-# INLINE encodeVarint32 #-}

-- | Append a 64-bit unsigned integer as ULEB128 to a 'B.Builder'.
putVarint64 :: Word64 -> B.Builder
putVarint64 !v
    | v < 0x80 = B.word8 (fromIntegral v)
    | otherwise = putVarint64Slow v
{-# INLINE putVarint64 #-}

putVarint64Slow :: Word64 -> B.Builder
putVarint64Slow !v
    | v < 0x80 = B.word8 (fromIntegral v)
    | otherwise =
        B.word8 (fromIntegral (v .&. 0x7F .|. 0x80))
            <> putVarint64Slow (v `shiftR` 7)

-- | Append a 32-bit unsigned integer as ULEB128 to a 'B.Builder'.
putVarint32 :: Word32 -> B.Builder
putVarint32 = putVarint64 . fromIntegral
{-# INLINE putVarint32 #-}

-- | Decode a ULEB128 64-bit unsigned integer from a strict 'BS.ByteString'.
decodeVarint64 :: BS.ByteString -> Maybe (Word64, BS.ByteString)
decodeVarint64 bs = go 0 0 bs
    where
        go !acc !shift !remBs = case BS.uncons remBs of
            Nothing -> Nothing
            Just (!b, !rest)
                | b < 0x80 ->
                    let !res = acc .|. (fromIntegral b `shiftL` shift)
                     in Just (res, rest)
                | shift >= 63 -> Nothing
                | otherwise ->
                    let !acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift)
                     in go acc' (shift + 7) rest

-- | Decode a ULEB128 32-bit unsigned integer from a strict 'BS.ByteString'.
decodeVarint32 :: BS.ByteString -> Maybe (Word32, BS.ByteString)
decodeVarint32 bs = case decodeVarint64 bs of
    Just (v, rest) -> Just (fromIntegral v, rest)
    Nothing -> Nothing
{-# INLINE decodeVarint32 #-}

-- | Encode a 64-bit signed integer using SLEB128 to a strict 'BS.ByteString'.
encodeSVarint64 :: Int64 -> BS.ByteString
encodeSVarint64 = BL.toStrict . B.toLazyByteString . putSVarint64
{-# INLINE encodeSVarint64 #-}

-- | Append a 64-bit signed integer as SLEB128 to a 'B.Builder'.
putSVarint64 :: Int64 -> B.Builder
putSVarint64 !val =
    let !b = fromIntegral (val .&. 0x7F) :: Word8
        !val' = val `shiftR` 7
        !signBit = (b .&. 0x40) /= 0
     in if (val' == 0 && not signBit) || (val' == -1 && signBit)
            then B.word8 b
            else B.word8 (b .|. 0x80) <> putSVarint64 val'

-- | Decode an SLEB128 64-bit signed integer from a strict 'BS.ByteString'.
decodeSVarint64 :: BS.ByteString -> Maybe (Int64, BS.ByteString)
decodeSVarint64 bs = go 0 0 bs
    where
        go !acc !shift !remBs = case BS.uncons remBs of
            Nothing -> Nothing
            Just (!b, !rest) ->
                let !part = fromIntegral (b .&. 0x7F) :: Int64
                    !acc' = acc .|. (part `shiftL` shift)
                    !newShift = shift + 7
                 in if b < 0x80
                        then
                            let !res =
                                    if (b .&. 0x40) /= 0 && newShift < 64
                                        then acc' .|. ((-1) `shiftL` newShift)
                                        else acc'
                             in Just (res, rest)
                        else
                            if newShift >= 70
                                then Nothing
                                else go acc' newShift rest
