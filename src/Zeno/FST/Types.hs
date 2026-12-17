{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.Types
-- Description : Core types and constants for the Fast Signal Trace (FST) format
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the enumerations, record types, and constants specified
-- by the GTKWave Fast Signal Trace (FST) file format.
module Zeno.FST.Types
    ( -- * Block Types
      BlockType (..)
    , blockTypeToWord8

      -- * File Types
    , FileType (..)
    , fileTypeToWord8

      -- * Scope Types
    , ScopeType (..)
    , scopeTypeToWord8

      -- * Variable Types & Directions
    , VarType (..)
    , varTypeToWord8
    , VarDir (..)
    , varDirToWord8

      -- * Supplemental VHDL Types
    , SupplementalVarType (..)
    , suppVarTypeToWord32
    , SupplementalDataType (..)
    , suppDataTypeToWord32
    , encodeSupplementalAttr

      -- * Attribute & Misc Types
    , AttrType (..)
    , attrTypeToWord8
    , MiscType (..)
    , miscTypeToWord8

      -- * Identifiers and Constants
    , VarHandle
    , EnumHandle
    , fstDoubleEndtest
    , fstHeaderSimVersionSize
    , fstHeaderDateSize
    , fstHeaderSectionLength

      -- * Block and Section Tag Constants
    , blHdr
    , blVcData
    , blBlackout
    , blGeom
    , blHier
    , blHierLz4
    , blSkip

      -- * Scope and Attribute Token Constants
    , stVcdScope
    , stVcdUpscope
    , stGenAttrBegin
    , stGenAttrEnd

      -- * File Type Constants
    , fileTypeVerilog
    , fileTypeVHDL

      -- * Attribute and Misc Constants
    , attrMisc
    , miscSupVar
    , miscEnumTable
    )
where

import Data.Bits (shiftL, (.&.), (.|.))
import Data.Word (Word32, Word8)

-- | Unique integer handle identifying a signal variable in the FST trace.
type VarHandle = Int

-- | Unique integer handle identifying an enumeration table.
type EnumHandle = Int

-- | Block tag for Header block ('BlockHeader').
blHdr :: Word8
blHdr = 0

-- | Block tag for Value Change block ('BlockVCData').
blVcData :: Word8
blVcData = 1

-- | Block tag for Blackout block ('BlockBlackout').
blBlackout :: Word8
blBlackout = 2

-- | Block tag for Geometry block ('BlockGeometry').
blGeom :: Word8
blGeom = 3

-- | Block tag for Gzip-compressed Hierarchy block ('BlockHierarchy').
blHier :: Word8
blHier = 4

-- | Block tag for LZ4-compressed Hierarchy block ('BlockHierLZ4').
blHierLz4 :: Word8
blHierLz4 = 6

-- | Block tag for temporary placeholder during writes ('BlockSkip').
blSkip :: Word8
blSkip = 255

-- | Hierarchy token tag for scope entry ('FST_ST_VCD_SCOPE').
stVcdScope :: Word8
stVcdScope = 254

-- | Hierarchy token tag for scope exit ('FST_ST_VCD_UPSCOPE').
stVcdUpscope :: Word8
stVcdUpscope = 255

-- | Hierarchy token tag for attribute start ('FST_ST_GEN_ATTRBEGIN').
stGenAttrBegin :: Word8
stGenAttrBegin = 252

-- | Hierarchy token tag for attribute end ('FST_ST_GEN_ATTREND').
stGenAttrEnd :: Word8
stGenAttrEnd = 253

-- | File type byte for Verilog.
fileTypeVerilog :: Word8
fileTypeVerilog = 0

-- | File type byte for VHDL.
fileTypeVHDL :: Word8
fileTypeVHDL = 1

-- | Attribute type byte for miscellaneous attributes.
attrMisc :: Word8
attrMisc = 0

-- | Misc attribute subtype for supplemental VHDL variable metadata.
miscSupVar :: Word8
miscSupVar = 2

-- | Misc attribute subtype for enumeration table definitions and references.
miscEnumTable :: Word8
miscEnumTable = 7

-- | Floating-point endianness verification constant (e = 2.7182818284590452354).
fstDoubleEndtest :: Double
fstDoubleEndtest = 2.7182818284590452354

-- | Fixed length of simulator version field in header.
fstHeaderSimVersionSize :: Int
fstHeaderSimVersionSize = 128

-- | Fixed length of date field in header.
fstHeaderDateSize :: Int
fstHeaderDateSize = 119

-- | Total section length field in the FST header block (excluding the 1 tag byte).
fstHeaderSectionLength :: Int
fstHeaderSectionLength = 329

-- | FST Section and Block Tag Identifiers.
data BlockType
    = -- | Tag 0: Header section with global metadata.
      BlockHeader
    | -- | Tag 1: Value change payload.
      BlockVCData
    | -- | Tag 2: Simulation blackout intervals.
      BlockBlackout
    | -- | Tag 3: Variable bit-length table.
      BlockGeometry
    | -- | Tag 4: Gzip-compressed design hierarchy.
      BlockHierarchy
    | -- | Tag 5: Dynamic alias value change data.
      BlockVCDynAlias
    | -- | Tag 6: LZ4-compressed design hierarchy.
      BlockHierLZ4
    | -- | Tag 7: Double LZ4-compressed design hierarchy.
      BlockHierLZ4Duo
    | -- | Tag 8: Dynamic alias v2 value change data.
      BlockVCDynAlias2
    | -- | Tag 254: Full-file gz compression wrapper.
      BlockZWrapper
    | -- | Tag 255: Temporary placeholder tag during writes.
      BlockSkip
    deriving (Show, Eq, Ord)

-- | Convert a 'BlockType' to its single-byte tag representation.
blockTypeToWord8 :: BlockType -> Word8
blockTypeToWord8 = \case
    BlockHeader -> 0
    BlockVCData -> 1
    BlockBlackout -> 2
    BlockGeometry -> 3
    BlockHierarchy -> 4
    BlockVCDynAlias -> 5
    BlockHierLZ4 -> 6
    BlockHierLZ4Duo -> 7
    BlockVCDynAlias2 -> 8
    BlockZWrapper -> 254
    BlockSkip -> 255

-- | Simulation source language file type.
data FileType
    = FileTypeVerilog
    | FileTypeVHDL
    | FileTypeVerilogVHDL
    deriving (Show, Eq, Ord)

-- | Convert a 'FileType' to its byte representation.
fileTypeToWord8 :: FileType -> Word8
fileTypeToWord8 = \case
    FileTypeVerilog -> 0
    FileTypeVHDL -> 1
    FileTypeVerilogVHDL -> 2

-- | Hierarchical scope categories.
data ScopeType
    = ScopeVcdModule
    | ScopeVcdTask
    | ScopeVcdFunction
    | ScopeVcdBegin
    | ScopeVcdFork
    | ScopeVcdGenerate
    | ScopeVcdStruct
    | ScopeVcdUnion
    | ScopeVcdClass
    | ScopeVcdInterface
    | ScopeVcdPackage
    | ScopeVcdProgram
    | ScopeVhdlArchitecture
    | ScopeVhdlProcedure
    | ScopeVhdlFunction
    | ScopeVhdlRecord
    | ScopeVhdlProcess
    | ScopeVhdlBlock
    | ScopeVhdlForGenerate
    | ScopeVhdlIfGenerate
    | ScopeVhdlGenerate
    | ScopeVhdlPackage
    | ScopeSvArray
    | ScopeGenericAttrBegin
    | ScopeGenericAttrEnd
    | ScopeVcdScope
    | ScopeVcdUpscope
    deriving (Show, Eq, Ord)

-- | Convert a 'ScopeType' to its byte representation.
scopeTypeToWord8 :: ScopeType -> Word8
scopeTypeToWord8 = \case
    ScopeVcdModule -> 0
    ScopeVcdTask -> 1
    ScopeVcdFunction -> 2
    ScopeVcdBegin -> 3
    ScopeVcdFork -> 4
    ScopeVcdGenerate -> 5
    ScopeVcdStruct -> 6
    ScopeVcdUnion -> 7
    ScopeVcdClass -> 8
    ScopeVcdInterface -> 9
    ScopeVcdPackage -> 10
    ScopeVcdProgram -> 11
    ScopeVhdlArchitecture -> 12
    ScopeVhdlProcedure -> 13
    ScopeVhdlFunction -> 14
    ScopeVhdlRecord -> 15
    ScopeVhdlProcess -> 16
    ScopeVhdlBlock -> 17
    ScopeVhdlForGenerate -> 18
    ScopeVhdlIfGenerate -> 19
    ScopeVhdlGenerate -> 20
    ScopeVhdlPackage -> 21
    ScopeSvArray -> 22
    ScopeGenericAttrBegin -> 252
    ScopeGenericAttrEnd -> 253
    ScopeVcdScope -> 254
    ScopeVcdUpscope -> 255

-- | Variable types mapped into the FST symbol table.
data VarType
    = VarVcdEvent
    | VarVcdInteger
    | VarVcdParameter
    | VarVcdReal
    | VarVcdRealParameter
    | VarVcdReg
    | VarVcdSupply0
    | VarVcdSupply1
    | VarVcdTime
    | VarVcdTri
    | VarVcdTriAnd
    | VarVcdTriOr
    | VarVcdTriReg
    | VarVcdTri0
    | VarVcdTri1
    | VarVcdWAnd
    | VarVcdWire
    | VarVcdWOr
    | VarVcdPort
    | VarVcdSparseArray
    | VarVcdRealTime
    | VarGenString
    | VarSvBit
    | VarSvLogic
    | VarSvInt
    | VarSvShortInt
    | VarSvLongInt
    | VarSvByte
    | VarSvEnum
    | VarSvShortReal
    deriving (Show, Eq, Ord)

-- | Convert a 'VarType' to its single-byte representation.
varTypeToWord8 :: VarType -> Word8
varTypeToWord8 = \case
    VarVcdEvent -> 0
    VarVcdInteger -> 1
    VarVcdParameter -> 2
    VarVcdReal -> 3
    VarVcdRealParameter -> 4
    VarVcdReg -> 5
    VarVcdSupply0 -> 6
    VarVcdSupply1 -> 7
    VarVcdTime -> 8
    VarVcdTri -> 9
    VarVcdTriAnd -> 10
    VarVcdTriOr -> 11
    VarVcdTriReg -> 12
    VarVcdTri0 -> 13
    VarVcdTri1 -> 14
    VarVcdWAnd -> 15
    VarVcdWire -> 16
    VarVcdWOr -> 17
    VarVcdPort -> 18
    VarVcdSparseArray -> 19
    VarVcdRealTime -> 20
    VarGenString -> 21
    VarSvBit -> 22
    VarSvLogic -> 23
    VarSvInt -> 24
    VarSvShortInt -> 25
    VarSvLongInt -> 26
    VarSvByte -> 27
    VarSvEnum -> 28
    VarSvShortReal -> 29

-- | Signal port / variable direction.
data VarDir
    = VarDirImplicit
    | VarDirInput
    | VarDirOutput
    | VarDirInOut
    | VarDirBuffer
    | VarDirLinkage
    deriving (Show, Eq, Ord)

-- | Convert a 'VarDir' to its single-byte representation.
varDirToWord8 :: VarDir -> Word8
varDirToWord8 = \case
    VarDirImplicit -> 0
    VarDirInput -> 1
    VarDirOutput -> 2
    VarDirInOut -> 3
    VarDirBuffer -> 4
    VarDirLinkage -> 5

-- | Supplemental VHDL variable object class.
data SupplementalVarType
    = SuppVarNone
    | SuppVarSignal
    | SuppVarVariable
    | SuppVarConstant
    | SuppVarFile
    | SuppVarMemory
    deriving (Show, Eq, Ord)

-- | Convert 'SupplementalVarType' to its integer enum value.
suppVarTypeToWord32 :: SupplementalVarType -> Word32
suppVarTypeToWord32 = \case
    SuppVarNone -> 0
    SuppVarSignal -> 1
    SuppVarVariable -> 2
    SuppVarConstant -> 3
    SuppVarFile -> 4
    SuppVarMemory -> 5

-- | Supplemental VHDL data type indication.
data SupplementalDataType
    = SuppDataNone
    | SuppDataBoolean
    | SuppDataBit
    | SuppDataBitVector
    | SuppDataStdULogic
    | SuppDataStdULogicVector
    | SuppDataStdLogic
    | SuppDataStdLogicVector
    | SuppDataUnsigned
    | SuppDataSigned
    | SuppDataInteger
    | SuppDataReal
    | SuppDataNatural
    | SuppDataPositive
    | SuppDataTime
    | SuppDataCharacter
    | SuppDataString
    deriving (Show, Eq, Ord)

-- | Convert 'SupplementalDataType' to its integer enum value.
suppDataTypeToWord32 :: SupplementalDataType -> Word32
suppDataTypeToWord32 = \case
    SuppDataNone -> 0
    SuppDataBoolean -> 1
    SuppDataBit -> 2
    SuppDataBitVector -> 3
    SuppDataStdULogic -> 4
    SuppDataStdULogicVector -> 5
    SuppDataStdLogic -> 6
    SuppDataStdLogicVector -> 7
    SuppDataUnsigned -> 8
    SuppDataSigned -> 9
    SuppDataInteger -> 10
    SuppDataReal -> 11
    SuppDataNatural -> 12
    SuppDataPositive -> 13
    SuppDataTime -> 14
    SuppDataCharacter -> 15
    SuppDataString -> 16

-- | Combine 'SupplementalVarType' and 'SupplementalDataType' into the 32-bit attribute word.
encodeSupplementalAttr :: SupplementalVarType -> SupplementalDataType -> Word32
encodeSupplementalAttr svt sdt =
    (suppVarTypeToWord32 svt `shiftL` 10) .|. (suppDataTypeToWord32 sdt .&. 0x3FF)

-- | Hierarchy attribute category.
data AttrType
    = AttrMisc
    | AttrArray
    | AttrEnum
    | AttrPack
    deriving (Show, Eq, Ord)

-- | Convert 'AttrType' to its byte representation.
attrTypeToWord8 :: AttrType -> Word8
attrTypeToWord8 = \case
    AttrMisc -> 0
    AttrArray -> 1
    AttrEnum -> 2
    AttrPack -> 3

-- | Miscellaneous attribute subtype.
data MiscType
    = MiscComment
    | MiscEnvVar
    | MiscSupVar
    | MiscPathName
    | MiscSourceStem
    | MiscSourceIStem
    | MiscValueList
    | MiscEnumTable
    | MiscUnknown
    deriving (Show, Eq, Ord)

-- | Convert 'MiscType' to its byte representation.
miscTypeToWord8 :: MiscType -> Word8
miscTypeToWord8 = \case
    MiscComment -> 0
    MiscEnvVar -> 1
    MiscSupVar -> 2
    MiscPathName -> 3
    MiscSourceStem -> 4
    MiscSourceIStem -> 5
    MiscValueList -> 6
    MiscEnumTable -> 7
    MiscUnknown -> 8
