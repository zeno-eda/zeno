{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.Hierarchy
-- Description : Hierarchy token stream encoding and LZ4 block packing
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module encodes the design scope, variable declaration, and enumeration
-- metadata token stream, and packages it into an 'FST_BL_HIER_LZ4' block.
module Zeno.FST.Hierarchy
    ( HierarchyToken (..)
    , writeHierarchyBlock
    , writeHierarchyLbs
    , encodeHierarchyTokens
    , encodeScopeB
    , encodeUpscopeB
    , encodeVarB
    , encodeVar2B
    , encodeEnumTableB
    , encodeEnumTableRefB
    , packLZ4Block
    )
where

import Data.Bits (shiftL)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.List (intersperse)
import qualified Data.Text as T
import Data.Word (Word64, Word8)
import System.IO (Handle, hFlush)

import Zeno.Compat.IO (encodeUtf8BuilderCompat)
import Zeno.FST.Header (putWord64BE)
import Zeno.FST.Types
    ( EnumHandle
    , ScopeType
    , SupplementalDataType
    , SupplementalVarType
    , VarDir
    , VarHandle
    , VarType
    , attrMisc
    , blHierLz4
    , encodeSupplementalAttr
    , miscEnumTable
    , miscSupVar
    , scopeTypeToWord8
    , stGenAttrBegin
    , stGenAttrEnd
    , stVcdScope
    , stVcdUpscope
    , varDirToWord8
    , varTypeToWord8
    )
import Zeno.FST.Varint (putVarint64)

-- | Elements comprising the FST hierarchy declaration stream.
data HierarchyToken
    = TokScope !ScopeType !T.Text !T.Text
    | TokUpscope
    | TokVar !VarType !VarDir !T.Text !Int !VarHandle
    | TokVar2
        !VarType
        !VarDir
        !T.Text
        !Int
        !VarHandle
        !T.Text
        !SupplementalVarType
        !SupplementalDataType
    | TokEnumTable !T.Text ![T.Text] ![T.Text] !EnumHandle
    | TokEnumTableRef !EnumHandle
    deriving (Show, Eq)

-- | Null-terminated UTF-8 string builder from 'T.Text', avoiding intermediate 'ByteString' copies.
putNullTermText :: T.Text -> BSB.Builder
putNullTermText txt
    | T.null txt = BSB.word8 0
    | otherwise = encodeUtf8BuilderCompat txt <> BSB.word8 0
{-# INLINE putNullTermText #-}

-- | Encode a scope entry token directly to a 'BSB.Builder'.
encodeScopeB :: ScopeType -> T.Text -> T.Text -> BSB.Builder
encodeScopeB sType name comp =
    BSB.word8 stVcdScope
        <> BSB.word8 (scopeTypeToWord8 sType)
        <> putNullTermText name
        <> putNullTermText comp
{-# INLINE encodeScopeB #-}

-- | Encode a scope exit token directly to a 'BSB.Builder'.
encodeUpscopeB :: BSB.Builder
encodeUpscopeB = BSB.word8 stVcdUpscope
{-# INLINE encodeUpscopeB #-}

-- | Encode a variable declaration token directly to a 'BSB.Builder'.
encodeVarB :: VarType -> VarDir -> T.Text -> Int -> VarHandle -> BSB.Builder
encodeVarB vType vDir name len aliasH =
    BSB.word8 (varTypeToWord8 vType)
        <> BSB.word8 (varDirToWord8 vDir)
        <> putNullTermText name
        <> putVarint64 (fromIntegral (max 0 len))
        <> (if aliasH == 0 then BSB.word8 0 else putVarint64 (fromIntegral aliasH))
{-# INLINE encodeVarB #-}

-- | Encode an extended variable declaration with supplemental attributes.
encodeVar2B
    :: VarType
    -> VarDir
    -> T.Text
    -> Int
    -> VarHandle
    -> T.Text
    -> SupplementalVarType
    -> SupplementalDataType
    -> BSB.Builder
encodeVar2B vType vDir name len aliasH typeName svt sdt =
    attrBuilder <> encodeVarB vType vDir name len aliasH
    where
        attrCode = encodeSupplementalAttr svt sdt
        attrBuilder =
            BSB.word8 stGenAttrBegin
                <> BSB.word8 attrMisc
                <> BSB.word8 miscSupVar
                <> putNullTermText typeName
                <> putVarint64 (fromIntegral attrCode)
                <> BSB.word8 stGenAttrEnd
{-# INLINE encodeVar2B #-}

-- | Escape ASCII whitespace and NUL bytes inside an FST enum table field so
-- that space-delimited parsing in GTKWave preserves the @2 * elem_count@ token
-- structure (for example, VHDL @character@'s literal @' '@).
sanitizeEnumField :: T.Text -> T.Text
sanitizeEnumField = T.concatMap escapeChar
    where
        escapeChar ' ' = "\\x20"
        escapeChar '\t' = "\\t"
        escapeChar '\n' = "\\n"
        escapeChar '\r' = "\\r"
        escapeChar '\0' = "\\0"
        escapeChar c = T.singleton c

-- | Encode an enumeration value mapping table token directly to a 'BSB.Builder'.
encodeEnumTableB :: T.Text -> [T.Text] -> [T.Text] -> EnumHandle -> BSB.Builder
encodeEnumTableB name literals values handle =
    BSB.word8 stGenAttrBegin
        <> BSB.word8 attrMisc
        <> BSB.word8 miscEnumTable
        <> encodeUtf8BuilderCompat (sanitizeEnumField name)
        <> BSB.word8 32
        <> BSB.intDec elemCount
        <> BSB.word8 32
        <> mconcat (intersperse (BSB.word8 32) (map encodeField literals))
        <> BSB.word8 32
        <> mconcat (intersperse (BSB.word8 32) (map encodeField values))
        <> BSB.word8 0
        <> putVarint64 (fromIntegral handle)
    where
        elemCount = length literals
        encodeField = encodeUtf8BuilderCompat . sanitizeEnumField

-- | Encode an enumeration table reference token directly to a 'BSB.Builder'.
encodeEnumTableRefB :: EnumHandle -> BSB.Builder
encodeEnumTableRefB handle =
    BSB.word8 stGenAttrBegin
        <> BSB.word8 attrMisc
        <> BSB.word8 miscEnumTable
        <> BSB.word8 0
        <> putVarint64 (fromIntegral handle)
{-# INLINE encodeEnumTableRefB #-}

-- | Encodes a single hierarchy token into binary builder format.
encodeToken :: HierarchyToken -> BSB.Builder
encodeToken (TokScope sType name comp) = encodeScopeB sType name comp
encodeToken TokUpscope = encodeUpscopeB
encodeToken (TokVar vType vDir name len aliasH) = encodeVarB vType vDir name len aliasH
encodeToken (TokVar2 vType vDir name len aliasH typeName svt sdt) =
    encodeVar2B vType vDir name len aliasH typeName svt sdt
encodeToken (TokEnumTable name literals values handle) =
    encodeEnumTableB name literals values handle
encodeToken (TokEnumTableRef handle) = encodeEnumTableRefB handle

-- | Encodes a list of hierarchy tokens into a strict 'BS.ByteString'.
encodeHierarchyTokens :: [HierarchyToken] -> BS.ByteString
encodeHierarchyTokens tokens =
    BSL.toStrict (BSB.toLazyByteString (mconcat (map encodeToken tokens)))

-- | Builds the uncompressed literal token header for an LZ4 block of @uclen@ bytes.
lz4LiteralHeader :: Int -> BS.ByteString
lz4LiteralHeader !uclen
    | uclen <= 0 = BS.empty
    | uclen < 15 = BS.singleton (fromIntegral (uclen `shiftL` 4))
    | otherwise = BS.pack (0xF0 : emitExtra (uclen - 15))
    where
        emitExtra !r
            | r >= 255 = 255 : emitExtra (r - 255)
            | otherwise = [fromIntegral r]

-- | Packs uncompressed data into a standard LZ4 block containing literal tokens.
packLZ4Block :: BS.ByteString -> BS.ByteString
packLZ4Block !input
    | BS.null input = BS.empty
    | otherwise = lz4LiteralHeader (BS.length input) <> input

-- | Writes the compressed hierarchy section ('blHierLz4' = 8) to the trace file handle.
writeHierarchyBlock :: Handle -> [HierarchyToken] -> IO ()
writeHierarchyBlock h tokens =
    writeHierarchyLbs h (BSB.toLazyByteString (mconcat (map encodeToken tokens)))

-- | Writes a pre-encoded hierarchy token stream ('BSL.ByteString') as an
-- LZ4-packed 'blHierLz4' section without copying the payload buffer.
writeHierarchyLbs :: Handle -> BSL.ByteString -> IO ()
writeHierarchyLbs h uncompressedLbs = do
    let !uclenInt = fromIntegral (BSL.length uncompressedLbs) :: Int
        !uclen = fromIntegral uclenInt :: Word64
        !headerBs = lz4LiteralHeader uclenInt
        !clen = uclen + fromIntegral (BS.length headerBs)
        -- Section length is 16 (8 bytes section length + 8 bytes uncompressed length) + clen
        sectionLen = clen + 16
        prefixBuilder =
            BSB.word8 blHierLz4
                <> putWord64BE sectionLen
                <> putWord64BE uclen
                <> BSB.byteString headerBs
    BSL.hPut h (BSB.toLazyByteString prefixBuilder <> uncompressedLbs)
    hFlush h
