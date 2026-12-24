{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.IR.Core
-- Description : Register-based Intermediate Representation for VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the core Intermediate Representation (IR) instructions,
-- value representations, and helper functions used during simulation and compilation.
module Zeno.Elaboration.IR.Core
    ( -- * Basic Types
      MemIndex
    , HeapRef
    , ProcessID
    , Time
    , Delta
    , HierarchicalName
    , ProcessDrivers
    , SignalDriverMap
    , FileOpenInfo
    , FileInfoMap
    , TypeTag (..)
    , RegTypeMap
    , RegWidthMap
    , remapRegMap

      -- * Tracing
    , TraceEnumLit (..)
    , TraceRecordField (..)
    , TraceType (..)
    , TraceSignal (..)
    , TraceMap
    , TraceConfig (..)
    , isTraceBitCharLiteral
    , isTraceBitLiteral
    , isTraceBitCharLike
    , isTraceBitLike
    , isTraceLogicEnum
    , traceEnumLitToText
    , traceTypeLen

      -- * IR Instructions and Values
    , BinOpKind (..)
    , UnOpKind (..)
    , ArrayAttrKind (..)
    , CastKind (..)
    , ResolveKind (..)
    , ScalarFormat (..)
    , VecRepKind (..)
    , VecSliceBounds (..)
    , VecElemIndex (..)
    , parseArrayAttrKind
    , resolveKindFromIdent
    , Instr (..)
    , isHostCallInstr
    , isCommutativeBinOp
    , Value (..)
    , toLogicVector
    , fromLogicVector
    , toBitVector
    , fromBitVector
    , buildInitArrayVal

      -- * Logic9 IEEE 1164 Types and Operations
    , Logic9 (..)
    , logic9ToWord8
    , word8ToLogic9
    , logic9ToChar
    , charToLogic9
    , andLogic9
    , orLogic9
    , xorLogic9
    , notLogic9
    , andBitVal
    , orBitVal
    , xorBitVal
    , notBitVal
    , andLogicWord8
    , orLogicWord8
    , xorLogicWord8
    , notLogicWord8
    , matchEqLogic9
    , matchNeqLogic9
    , conditionLogic9

      -- * Structured Call Targets and Intrinsics
    , SubprogId (..)
    , MathOp1 (..)
    , MathOp2 (..)
    , TextioOp (..)
    , EnvOp (..)
    , MinMaxOp (..)
    , VectorOp (..)
    , FixedOp (..)
    , ReflectionOp (..)
    , ForeignAbi (..)
    , ForeignTarget (..)
    , ForeignTypeDesc (..)
    , ForeignArgSpec (..)
    , ForeignCallSpec (..)
    , Intrinsic (..)
    , CallTarget (..)
    , extractDesignator
    , parseArrayBounds
    , matchFixedOp
    , matchVectorOp
    , matchReflectionOp
    , classifyFixedOp
    , classifyVectorOp
    , lookupStaticIntrinsic
    , lookupComplexOverloadableMath1
    , matchIntrinsic
    , toCallTarget
    , callTargetName

      -- * Arithmetic on VM Values
    , addValues
    , subValues
    , mulValues
    , divValues
    , modValues
    , remValues
    , powValues
    , concatValues
    , concatLogicVecVal
    , concatBitVecVal
    , toLogicWord8
    , toBitWord8
    , hexNibbleChar
    , absValue
    , negValue

      -- * Shift and Rotation Operators
    , shiftLeftLogical
    , shiftRightLogical
    , shiftLeftArithmetic
    , shiftRightArithmetic
    , rotateLeft
    , rotateRight

      -- * Logical Operators
    , isTrueEnum
    , trueEnum
    , falseEnum
    , andValues
    , orValues
    , xorValues
    , andEnumVal
    , orEnumVal
    , xorEnumVal
    , notEnumVal
    , notLogic9Val
    , reduceAndValue
    , reduceOrValue
    , reduceXorValue
    , notValue
    , conditionValue

      -- * Relational and Matching Operators
    , ltValues
    , lteValues
    , gtValues
    , gteValues
    , normaliseForEq
    , eqValues
    , compareValues
    , evalMatchEq
    , evalMatchNeq
    , evalMatchLt
    , evalMatchLe
    , evalMatchGt
    , evalMatchGe
    , isTrue

      -- * Process & Subprogram Structural IR
    , ProcessState (..)
    , BBTerminator (..)
    , BasicBlock (..)
    , ParamMode (..)
    , ParamInfo (..)
    , SignalFanout (..)
    , ProcessG (..)
    , IRProcess
    , dummyProcessG
    , SubprogramG (..)
    , IRSubprogram
    , CombNodeG (..)
    , IRCombNode
    , CombinatorialDAGG (..)
    , IRCombinatorialDAG
    , emptyCombinatorialDAGG

      -- * Elaboration Output & AMS Descriptors
    , DerivativeCanonicalMap
    , PotentialMap
    , ContributionMap
    , BranchInfo (..)
    , StepLimitDesc (..)
    , SlewDesc (..)
    , RampDesc (..)
    , ZtfDescriptor (..)
    , AcSourceDesc (..)
    , ElabAMSData (..)
    , emptyElabAMSData
    , ElaboratedDesign (..)

      -- * Def/Use Analysis & Renaming
    , Renamable (..)
    , getDef
    , getUses
    , collectInstsRegs
    , renameUses
    , renameUsesWith
    , renameDef
    , renameInstr
    , renameInstrWith
    )
where

import Control.Applicative ((<|>))
-- Standard Libraries
import Data.Array (Array, Ix, listArray)
import Data.Bits (xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.String (IsString (..))
-- External Libraries
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64, Word8)
import Text.Read (readMaybe)

-- | Memory pool index alias for clarity.
-- The runtime MemoryPool is strictly 0-based (indices >= 0), enabling fast unsafe array lookups.
--
-- Index Conventions:
--   idx >= 0 : Physical MemoryPool index (Signals, quantities, constants, or process dynamic memory).
--              - 0 .. 99,999: Global architectural signals, quantities, and package constants.
--              - >= 100,000 : Process-local execution memory and dynamic stack frames.
--   idx < 0  : Relative formal/local parameter offset inside un-inlined subprogram templates.
--              Resolved at runtime to physical index >= 0 via:
--                physIdx = procFrameBase + abs(idx) - 1.
type MemIndex = Int

-- | Garbage-collected heap reference ID (@0@ denotes @null@).
type HeapRef = Int

-- | Static register type classification carried from elaboration/type inference.
data TypeTag
    = TyInt
    | TyBool
    | TyReal
    | TyEnum
    | TyTime
    | TyBit
    | TyLogic
    | TyBitVector
    | TyLogicVector
    | TyHeapRef
    | TyFile
    | TyRecord
    | TyArray
    | TyString
    | TyGeneric
    deriving (Show, Eq)

-- | Map from virtual/physical register index to its inferred static 'TypeTag'.
type RegTypeMap = IM.IntMap TypeTag

-- | Map from virtual/physical register index to its inferred static bit width.
type RegWidthMap = IM.IntMap Int

-- | Remap a per-register metadata map according to a register substitution.
remapRegMap :: Map.Map MemIndex MemIndex -> IM.IntMap a -> IM.IntMap a
remapRegMap subst mp
    | Map.null subst || IM.null mp = mp
    | otherwise =
        IM.foldlWithKey'
            (\acc k v -> IM.insert (Map.findWithDefault k k subst) v acc)
            IM.empty
            mp

-- | Process ID alias.
type ProcessID = Int

-- | Relative time offset in femtoseconds.
type Time = Int

-- | Delta cycle count.
type Delta = Int

-- | Signal name part of a hierarchy.
type HierarchicalName = [Text]

-- | Map from ProcessID to the memory index of its signal driver proxy.
type ProcessDrivers = IM.IntMap MemIndex

-- | Map from a signal's MemIndex to its per-process driver map.
type SignalDriverMap = IM.IntMap ProcessDrivers

-- | File open mode and path expressions evaluated during elaboration.
type FileOpenInfo = (Maybe Value, Maybe Value)

-- | Map from file object MemIndex to its initial open info.
type FileInfoMap = IM.IntMap FileOpenInfo

-- | Single enumeration literal label for waveform tracing and display.
data TraceEnumLit
    = TraceEnumChar !Char
    | TraceEnumId !Text
    deriving (Show, Eq, Ord)

-- | One field of a traced VHDL record signal with precomputed slot offset.
data TraceRecordField = TraceRecordField
    { trfName :: !Text
    , trfOffset :: !Int
    , trfType :: !TraceType
    }
    deriving (Show, Eq)

-- | Backend-neutral, AST-free signal type descriptor carried inside 'TraceSignal'.
data TraceType
    = TraceInteger
    | TraceReal
    | TracePhysical
    | TraceQuantity
    | TraceEnum ![TraceEnumLit]
    | -- | Array: @is1D@, element type, flat element count, and @Just outerLen@ for SoA record arrays.
      TraceArray !Bool !TraceType !Int !(Maybe Int)
    | TraceRecord ![TraceRecordField]
    | TraceSkip
    | TraceUnknown
    deriving (Show, Eq)

-- | Maps a memory pool index to a user-visible signal name.
data TraceSignal = TraceSignal
    { tsPath :: !HierarchicalName
      -- ^ The hierarchical path of the signal.
    , tsIndex :: !MemIndex
      -- ^ The memory index of the signal.
    , tsType :: !TraceType
      -- ^ Backend-neutral trace type metadata for FST and waveform rendering.
    , tsPrettyType :: !Text
      -- ^ Pretty-printed VHDL type name for user display.
    , tsLen :: !Int
      -- ^ Bit-width or array length.
    }
    deriving (Show, Eq)

-- | Check whether a character is an IEEE-1164 or VHDL bit literal character.
isTraceBitChar :: Char -> Bool
isTraceBitChar = \case
    '0' -> True
    '1' -> True
    'Z' -> True
    'X' -> True
    'W' -> True
    'L' -> True
    'H' -> True
    'U' -> True
    '-' -> True
    _ -> False
{-# INLINE isTraceBitChar #-}

-- | Check whether an enumeration literal is a 9-state or single-bit character literal.
isTraceBitCharLiteral :: TraceEnumLit -> Bool
isTraceBitCharLiteral (TraceEnumChar c) = isTraceBitChar c
isTraceBitCharLiteral _ = False
{-# INLINE isTraceBitCharLiteral #-}

-- | Check whether an enumeration literal is a bit\/logic\/boolean literal for FST encoding.
isTraceBitLiteral :: TraceEnumLit -> Bool
isTraceBitLiteral (TraceEnumChar c) = isTraceBitChar c
isTraceBitLiteral (TraceEnumId "false") = True
isTraceBitLiteral (TraceEnumId "true") = True
isTraceBitLiteral _ = False
{-# INLINE isTraceBitLiteral #-}

-- | Check if a 'TraceType' is an enumeration of character bit\/logic literals.
isTraceBitCharLike :: TraceType -> Bool
isTraceBitCharLike (TraceEnum lits) = go lits
    where
        go [] = True
        go (x : xs) = isTraceBitCharLiteral x && go xs
isTraceBitCharLike _ = False
{-# INLINE isTraceBitCharLike #-}

-- | Check if a 'TraceType' behaves like a bit, boolean, or @std_logic@ scalar in FST.
isTraceBitLike :: TraceType -> Bool
isTraceBitLike (TraceEnum lits) = go lits
    where
        go [] = True
        go (x : xs) = isTraceBitLiteral x && go xs
isTraceBitLike _ = False
{-# INLINE isTraceBitLike #-}

-- | Check whether a 'TraceType' is an IEEE-1164 9-state enumeration (@'U'@ present).
isTraceLogicEnum :: TraceType -> Bool
isTraceLogicEnum (TraceEnum lits) = go lits
    where
        go [] = False
        go (TraceEnumChar 'U' : _) = True
        go (_ : xs) = go xs
isTraceLogicEnum _ = False
{-# INLINE isTraceLogicEnum #-}

-- | Format a traced enumeration literal as display text.
traceEnumLitToText :: TraceEnumLit -> Text
traceEnumLitToText (TraceEnumId i) = i
traceEnumLitToText (TraceEnumChar c) = T.singleton '\'' <> T.singleton c <> T.singleton '\''

-- | Estimate the leaf bit-width or element count for a 'TraceType'.
traceTypeLen :: TraceType -> Int
traceTypeLen TraceInteger = 32
traceTypeLen (TraceEnum lits)
    | isTraceBitLike (TraceEnum lits) = 1
    | otherwise = 32
traceTypeLen (TraceArray _ _ arrLen _) = arrLen
traceTypeLen _ = 1
{-# INLINE traceTypeLen #-}

-- | Map representing trace signals.
type TraceMap = [TraceSignal]

-- | Trace configuration provided by the user via CLI.
data TraceConfig
    = -- | Trace all signals.
      TraceAll
    | -- | Trace a specific set of hierarchical signals.
      TraceSignals ![HierarchicalName]
    | -- | Disable tracing.
      TraceNone
    deriving (Show, Eq)

-- | 9-state IEEE 1164 logic values.
data Logic9
    = L_U -- 0: Uninitialized ('U')
    | L_X -- 1: Forcing Unknown ('X')
    | L_0 -- 2: Forcing 0 ('0')
    | L_1 -- 3: Forcing 1 ('1')
    | L_Z -- 4: High Impedance ('Z')
    | L_W -- 5: Weak Unknown ('W')
    | L_L -- 6: Weak 0 ('L')
    | L_H -- 7: Weak 1 ('H')
    | L_DC -- 8: Don't Care ('-')
    deriving (Eq, Ord, Enum, Bounded, Show)

logic9ToWord8 :: Logic9 -> Word8
logic9ToWord8 = fromIntegral . fromEnum

word8ToLogic9 :: Word8 -> Logic9
word8ToLogic9 w
    | w <= 8 = toEnum (fromIntegral w)
    | otherwise = L_X

logic9ToChar :: Logic9 -> Char
logic9ToChar L_U = 'U'
logic9ToChar L_X = 'X'
logic9ToChar L_0 = '0'
logic9ToChar L_1 = '1'
logic9ToChar L_Z = 'Z'
logic9ToChar L_W = 'W'
logic9ToChar L_L = 'L'
logic9ToChar L_H = 'H'
logic9ToChar L_DC = '-'

charToLogic9 :: Char -> Logic9
charToLogic9 'U' = L_U
charToLogic9 'u' = L_U
charToLogic9 'X' = L_X
charToLogic9 'x' = L_X
charToLogic9 '0' = L_0
charToLogic9 '1' = L_1
charToLogic9 'Z' = L_Z
charToLogic9 'z' = L_Z
charToLogic9 'W' = L_W
charToLogic9 'w' = L_W
charToLogic9 'L' = L_L
charToLogic9 'l' = L_L
charToLogic9 'H' = L_H
charToLogic9 'h' = L_H
charToLogic9 '-' = L_DC
charToLogic9 _ = L_X

andLogic9 :: Logic9 -> Logic9 -> Logic9
andLogic9 a b = word8ToLogic9 (fromIntegral (andEnumVal (fromEnum a) (fromEnum b)))

orLogic9 :: Logic9 -> Logic9 -> Logic9
orLogic9 a b = word8ToLogic9 (fromIntegral (orEnumVal (fromEnum a) (fromEnum b)))

xorLogic9 :: Logic9 -> Logic9 -> Logic9
xorLogic9 a b = word8ToLogic9 (fromIntegral (xorEnumVal (fromEnum a) (fromEnum b)))

notLogic9 :: Logic9 -> Logic9
notLogic9 a = word8ToLogic9 (fromIntegral (notLogic9Val (fromEnum a)))

notLogic9Val :: Int -> Int
notLogic9Val 0 = 0 -- 'U'
notLogic9Val 1 = 1 -- 'X'
notLogic9Val 2 = 3 -- '0' -> '1'
notLogic9Val 3 = 2 -- '1' -> '0'
notLogic9Val 4 = 1 -- 'Z' -> 'X'
notLogic9Val 5 = 1 -- 'W' -> 'X'
notLogic9Val 6 = 3 -- 'L' -> '1'
notLogic9Val 7 = 2 -- 'H' -> '0'
notLogic9Val 8 = 1 -- '-' -> 'X'
notLogic9Val x = x

andBitVal :: Word8 -> Word8 -> Word8
andBitVal a b = if a == 1 && b == 1 then 1 else 0

orBitVal :: Word8 -> Word8 -> Word8
orBitVal a b = if a == 1 || b == 1 then 1 else 0

xorBitVal :: Word8 -> Word8 -> Word8
xorBitVal a b = if a /= b then 1 else 0

notBitVal :: Word8 -> Word8
notBitVal a = if a == 1 then 0 else 1

-- | Fast 2-state and 9-state std_logic byte AND operation
{-# INLINE andLogicWord8 #-}
andLogicWord8 :: Word8 -> Word8 -> Word8
andLogicWord8 !w1 !w2
    | (w1 .&. 0xFE) == 2 && (w2 .&. 0xFE) == 2 = 2 .|. (w1 .&. w2 .&. 1)
    | otherwise = fromIntegral (andEnumVal (fromIntegral w1) (fromIntegral w2))

-- | Fast 2-state and 9-state std_logic byte OR operation
{-# INLINE orLogicWord8 #-}
orLogicWord8 :: Word8 -> Word8 -> Word8
orLogicWord8 !w1 !w2
    | (w1 .&. 0xFE) == 2 && (w2 .&. 0xFE) == 2 = 2 .|. ((w1 .|. w2) .&. 1)
    | otherwise = fromIntegral (orEnumVal (fromIntegral w1) (fromIntegral w2))

-- | Fast 2-state and 9-state std_logic byte XOR operation
{-# INLINE xorLogicWord8 #-}
xorLogicWord8 :: Word8 -> Word8 -> Word8
xorLogicWord8 !w1 !w2
    | (w1 .&. 0xFE) == 2 && (w2 .&. 0xFE) == 2 = 2 .|. ((w1 `xor` w2) .&. 1)
    | otherwise = fromIntegral (xorEnumVal (fromIntegral w1) (fromIntegral w2))

-- | Fast 2-state and 9-state std_logic byte NOT operation
{-# INLINE notLogicWord8 #-}
notLogicWord8 :: Word8 -> Word8
notLogicWord8 !w
    | (w .&. 0xFE) == 2 = 5 - w
    | otherwise = fromIntegral (notLogic9Val (fromIntegral w))

matchEqLogic9 :: Logic9 -> Logic9 -> Logic9
matchEqLogic9 L_U _ = L_U
matchEqLogic9 _ L_U = L_U
matchEqLogic9 L_X _ = L_X
matchEqLogic9 _ L_X = L_X
matchEqLogic9 L_Z _ = L_X
matchEqLogic9 _ L_Z = L_X
matchEqLogic9 L_W _ = L_X
matchEqLogic9 _ L_W = L_X
matchEqLogic9 L_DC _ = L_1
matchEqLogic9 _ L_DC = L_1
matchEqLogic9 a b
    | is0 a && is0 b = L_1
    | is1 a && is1 b = L_1
    | otherwise = L_0
    where
        is0 x = x == L_0 || x == L_L
        is1 x = x == L_1 || x == L_H

matchNeqLogic9 :: Logic9 -> Logic9 -> Logic9
matchNeqLogic9 a b
    | r == L_1 = L_0
    | r == L_0 = L_1
    | otherwise = r
    where
        r = matchEqLogic9 a b

conditionLogic9 :: Logic9 -> Bool
conditionLogic9 L_1 = True
conditionLogic9 L_H = True
conditionLogic9 _ = False

-- | Unique identifier for an elaborated user subprogram.
newtype SubprogId = SubprogId Int
    deriving (Eq, Ord, Show)

-- | 1-argument native math operations (ieee.math_real).
data MathOp1
    = MathSin
    | MathCos
    | MathTan
    | MathAsin
    | MathAcos
    | MathAtan
    | MathSinh
    | MathCosh
    | MathTanh
    | MathAsinh
    | MathAcosh
    | MathAtanh
    | MathExp
    | MathLog
    | MathLog10
    | MathLog2
    | MathSqrt
    | MathCbrt
    | MathCeil
    | MathFloor
    | MathRound
    | MathTrunc
    | MathSign
    deriving (Eq, Ord, Show)

-- | 2-argument native math operations (ieee.math_real).
data MathOp2
    = MathAtan2
    | MathRealMax
    | MathRealMin
    deriving (Eq, Ord, Show)

-- | VHDL-2019 reflection introspection operations (std.reflection).
data ReflectionOp
    = ReflValueMirror
    | ReflGetSimpleName
    | ReflGetValueString
    | ReflGetSubtype
    | ReflGetSubtypeMirror
    | ReflToInteger
    | ReflToEnumeration
    | ReflToFloating
    | ReflToPhysical
    | ReflToArray
    | ReflToRecord
    | ReflToAccess
    | ReflGetValueClass
    | ReflGetImage
    | ReflValueOf
    | ReflValue
    | ReflPos
    | ReflImage
    | ReflLength
    | ReflElement
    | ReflGet
    | ReflFieldCount
    | ReflFieldName
    | ReflFieldValue
    | ReflLeft
    | ReflAscending
    | ReflDimensions
    | ReflElementName
    | ReflSimpleName
    | ReflSetSubtypeBounds
    | ReflSetSubtype
    | ReflPackRecord ![Text]
    | ReflSetValue
    deriving (Eq, Ord, Show)

-- | Standard TextIO operations (std.textio).
data TextioOp
    = TioReadLine
    | TioWriteLine
    | TioRead !Bool !Bool
    | TioWrite !Bool !Bool
    | TioHRead !Bool
    | TioHWrite !Bool
    | TioORead !Bool
    | TioOWrite !Bool
    | TioEndFile
    | TioFileOpen
    | TioFileClose
    | TioFileState
    | TioFileMode
    | TioFilePosition
    | TioFileSize
    | TioFileCanSeek
    | TioFileSeek
    | TioFileRewind
    | TioFileTruncate
    deriving (Eq, Ord, Show)

-- | Environment operations (std.env / ieee.env).
data EnvOp
    = EnvStop
    | EnvFinish
    | EnvResolutionLimit
    | EnvEpoch
    | EnvTimeToEpoch
    | EnvEpochToTime
    | EnvGetEnv !Bool
    | EnvLocalTime
    | EnvGmTime
    | EnvToString
    | EnvGetCallPath
    | EnvIsAssertFailed
    | EnvGetAssertCount
    | EnvClearAssert
    | EnvSetAssertEnable
    | EnvGetAssertEnable
    | EnvSetAssertFormat
    | EnvGetAssertFormat
    | EnvSetReadSeverity
    | EnvGetReadSeverity
    deriving (Eq, Ord, Show)

-- | Minimum and maximum operations.
data MinMaxOp
    = MinOp
    | MaxOp
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | Numeric vector operations (ieee.numeric_std / std.standard).
data VectorOp
    = VecToInteger !Bool
    | VecToUnsigned !Bool
    | VecToSigned !Bool
    | VecResize !Bool !Bool
    | VecAdd !Bool !Bool
    | VecSub !Bool !Bool
    | VecMul !Bool !Bool !Bool
    | VecDiv !Bool !Bool
    | VecRem !Bool !Bool
    | VecMod !Bool !Bool
    | VecEq !Bool
    | VecNeq !Bool
    | VecLt !Bool
    | VecLte !Bool
    | VecGt !Bool
    | VecGte !Bool
    | VecShiftLeft !Bool !Bool
    | VecShiftRight !Bool !Bool
    | VecRotLeft !Bool !Bool
    | VecRotRight !Bool !Bool
    | VecIsX
    | VecToHString
    deriving (Eq, Ord, Show)

-- | Fixed-point package operations (ieee.fixed_pkg).
data FixedOp
    = FixedAdd ![(Int, Int, Bool)] !Bool
    | FixedSub ![(Int, Int, Bool)] !Bool
    | FixedMul ![(Int, Int, Bool)] !Bool
    | FixedDiv ![(Int, Int, Bool)] !Bool
    | FixedRem ![(Int, Int, Bool)] !Bool
    | FixedMod ![(Int, Int, Bool)] !Bool
    | FixedEq ![(Int, Int, Bool)] !Bool
    | FixedNeq ![(Int, Int, Bool)] !Bool
    | FixedLt ![(Int, Int, Bool)] !Bool
    | FixedLte ![(Int, Int, Bool)] !Bool
    | FixedGt ![(Int, Int, Bool)] !Bool
    | FixedGte ![(Int, Int, Bool)] !Bool
    | FixedAbs ![(Int, Int, Bool)] !Bool
    | FixedResize ![(Int, Int, Bool)] !Bool
    | FixedToReal ![(Int, Int, Bool)] !Bool
    | FixedToInteger ![(Int, Int, Bool)] !Bool
    | FixedToUnsigned ![(Int, Int, Bool)] !Bool
    | FixedToSigned ![(Int, Int, Bool)] !Bool
    | FixedToUFixed ![(Int, Int, Bool)]
    | FixedToSFixed ![(Int, Int, Bool)]
    | FixedToString ![(Int, Int, Bool)] !Bool
    | FixedToHString ![(Int, Int, Bool)] !Bool
    | FixedToOString ![(Int, Int, Bool)] !Bool
    | FixedAddCarry ![(Int, Int, Bool)] !Bool
    | FixedMac ![(Int, Int, Bool)] !Bool
    | FixedFindLeftmost ![(Int, Int, Bool)] !Bool
    | FixedFindRightmost ![(Int, Int, Bool)] !Bool
    | FixedToSlv
    | FixedToSuv
    | FixedUFixedHigh
    | FixedUFixedLow
    | FixedSFixedHigh
    | FixedSFixedLow
    | FixedGeneric !Text !Text
    deriving (Eq, Ord, Show)

-- | Standard native intrinsic operations.
data Intrinsic
    = IntrinNow
    | IntrinMath1 !MathOp1
    | IntrinMath2 !MathOp2
    | IntrinUniform
    | IntrinTextio !TextioOp
    | IntrinEnv !EnvOp
    | IntrinReflection !ReflectionOp
    | IntrinFixedPkg !FixedOp
    | IntrinVectorPkg !VectorOp
    | IntrinMinMax !MinMaxOp
    | IntrinForeign !ForeignCallSpec
    deriving (Eq, Ord, Show)

-- | Supported foreign subprogram ABIs.
data ForeignAbi
    = AbiVhpiDirect
    deriving (Eq, Ord, Show)

-- | Foreign subprogram binding metadata stored on a resolved subprogram.
data ForeignTarget = ForeignTarget
    { ftAbi :: !ForeignAbi
    , ftLibrary :: !(Maybe Text)
    , ftSymbol :: !Text
    }
    deriving (Eq, Ord, Show)

-- | Backend-neutral scalar, vector, or string type descriptor for foreign calls.
data ForeignTypeDesc
    = FtInt
    | FtReal
    | FtScalarEnum !Int
    | FtVec !VecRepKind !Int
    | FtOpenVec !VecRepKind
    | FtString
    deriving (Eq, Ord, Show)

-- | Subprogram parameter passing direction independent of raw frontend AST.
data ParamMode
    = ParamIn
    | ParamOut
    | ParamInOut
    | ParamBuffer
    | ParamLinkage
    deriving (Eq, Ord, Show)

-- | Formal parameter direction and type metadata for a foreign call.
data ForeignArgSpec = ForeignArgSpec
    { faMode :: !ParamMode
    , faType :: !ForeignTypeDesc
    }
    deriving (Eq, Ord, Show)

-- | Full specification of a foreign subprogram invocation.
data ForeignCallSpec = ForeignCallSpec
    { fcAbi :: !ForeignAbi
    , fcLibrary :: !(Maybe Text)
    , fcSymbol :: !Text
    , fcArgs :: ![ForeignArgSpec]
    , fcRet :: !(Maybe ForeignTypeDesc)
    }
    deriving (Eq, Ord, Show)

-- | Target of a Call instruction.
data CallTarget
    = UserSubprog !SubprogId !Text
    | NativeIntrinsic !Intrinsic
    deriving (Show, Eq, Ord)

-- | Extract simple designator from subprogram name string.
extractDesignator :: Text -> Maybe Text
extractDesignator t =
    let (_, t1) = T.breakOn "did \"" t
     in if not (T.null t1)
            then Just $ T.takeWhile (/= '\"') (T.drop 5 t1)
            else
                let (_, s1) = T.breakOn "dstring \"" t
                 in if not (T.null s1)
                        then Just $ T.takeWhile (/= '\"') (T.drop 9 s1)
                        else
                            let lowered = T.toLower t
                                stripped
                                    | "pure function " `T.isPrefixOf` lowered = T.drop 14 lowered
                                    | "impure function " `T.isPrefixOf` lowered = T.drop 16 lowered
                                    | "function " `T.isPrefixOf` lowered = T.drop 9 lowered
                                    | "procedure " `T.isPrefixOf` lowered = T.drop 10 lowered
                                    | otherwise = lowered
                             in Just $
                                    T.takeWhile
                                        (\c -> not (isSpace c || c == '(' || c == '['))
                                        stripped

breakOnText :: T.Text -> T.Text -> (T.Text, T.Text)
breakOnText pat txt =
    let patStr = T.unpack pat
        txtStr = T.unpack txt
        go [] = ([], [])
        go s@(c : cs)
            | patStr `isPrefixOf` s = ([], s)
            | otherwise =
                let (before, after) = go cs
                 in (c : before, after)
        (before, after) = go txtStr
     in (T.pack before, T.pack after)

parseNextBound :: T.Text -> Maybe (Int, T.Text)
parseNextBound t =
    let uminusIdx = breakOnText "uminus" t
        lintIdx = breakOnText "lint" t
     in if T.null (snd lintIdx)
            then Nothing
            else
                let hasUminus =
                        not (T.null (snd uminusIdx))
                            && T.length (snd uminusIdx) > T.length (snd lintIdx)
                            && (T.length (snd uminusIdx) - T.length (snd lintIdx) < 30)
                    afterLint = T.drop 4 (snd lintIdx)
                    afterStr = T.unpack afterLint
                    (numStr, restStr) =
                        span
                            (\c -> c == '-' || (c >= '0' && c <= '9'))
                            (dropWhile (\c -> c /= '-' && (c < '0' || c > '9')) afterStr)
                 in case readMaybe numStr of
                        Just val -> Just (if hasUminus then negate val else val, T.pack restStr)
                        Nothing -> Nothing

parseNextTwoInts :: T.Text -> Maybe (Int, Int)
parseNextTwoInts t = do
    (val1, rest1) <- parseNextBound t
    (val2, _) <- parseNextBound rest1
    return (val1, val2)

parseArrayBounds :: T.Text -> [(Int, Int, Bool)]
parseArrayBounds txt =
    let go t =
            let downIdx = breakOnText "vrangedownto" t
                toIdx = breakOnText "vrangeto" t
             in case (T.null (snd downIdx), T.null (snd toIdx)) of
                    (True, True) -> []
                    (False, True) ->
                        let after = snd downIdx
                         in case parseNextTwoInts (T.drop 12 after) of
                                Just (l, r) -> (l, r, True) : go (T.drop 12 after)
                                Nothing -> go (T.drop 12 after)
                    (True, False) ->
                        let after = snd toIdx
                         in case parseNextTwoInts (T.drop 8 after) of
                                Just (l, r) -> (l, r, False) : go (T.drop 8 after)
                                Nothing -> go (T.drop 8 after)
                    (False, False) ->
                        if T.length (fst downIdx) < T.length (fst toIdx)
                            then
                                let after = snd downIdx
                                 in case parseNextTwoInts (T.drop 12 after) of
                                        Just (l, r) -> (l, r, True) : go (T.drop 12 after)
                                        Nothing -> go (T.drop 12 after)
                            else
                                let after = snd toIdx
                                 in case parseNextTwoInts (T.drop 8 after) of
                                        Just (l, r) -> (l, r, False) : go (T.drop 8 after)
                                        Nothing -> go (T.drop 8 after)
     in go (T.toLower txt)

matchFixedOp :: Text -> Text -> FixedOp
matchFixedOp fn rawName =
    let bounds = parseArrayBounds rawName
        isSigned = "sfixed" `T.isInfixOf` T.toLower rawName
     in case fn of
            "+" -> FixedAdd bounds isSigned
            "-" -> FixedSub bounds isSigned
            "*" -> FixedMul bounds isSigned
            "/" -> FixedDiv bounds isSigned
            "rem" -> FixedRem bounds isSigned
            "mod" -> FixedMod bounds isSigned
            "=" -> FixedEq bounds isSigned
            "/=" -> FixedNeq bounds isSigned
            "<" -> FixedLt bounds isSigned
            "<=" -> FixedLte bounds isSigned
            ">" -> FixedGt bounds isSigned
            ">=" -> FixedGte bounds isSigned
            "abs" -> FixedAbs bounds isSigned
            "resize" -> FixedResize bounds isSigned
            "to_real" -> FixedToReal bounds isSigned
            "to_integer" -> FixedToInteger bounds isSigned
            "to_unsigned" -> FixedToUnsigned bounds isSigned
            "to_signed" -> FixedToSigned bounds isSigned
            "to_ufixed" -> FixedToUFixed bounds
            "to_sfixed" -> FixedToSFixed bounds
            "to_string" -> FixedToString bounds isSigned
            "to_hstring" -> FixedToHString bounds isSigned
            "to_ostring" -> FixedToOString bounds isSigned
            "add_carry" -> FixedAddCarry bounds isSigned
            "mac" -> FixedMac bounds isSigned
            "find_leftmost" -> FixedFindLeftmost bounds isSigned
            "find_rightmost" -> FixedFindRightmost bounds isSigned
            "to_slv" -> FixedToSlv
            "to_suv" -> FixedToSuv
            "ufixed_high" -> FixedUFixedHigh
            "ufixed_low" -> FixedUFixedLow
            "sfixed_high" -> FixedSFixedHigh
            "sfixed_low" -> FixedSFixedLow
            _ -> FixedGeneric fn rawName

matchVectorOp :: Text -> Text -> VectorOp
matchVectorOp fn rawName =
    let lower = T.toLower rawName
        isSigned = "signed" `T.isInfixOf` lower && not ("unsigned" `T.isInfixOf` lower)
        isBit = "bit" `T.isInfixOf` lower
     in case fn of
            "to_integer" -> VecToInteger isSigned
            "to_unsigned" -> VecToUnsigned isBit
            "to_signed" -> VecToSigned isBit
            "resize" -> VecResize isSigned isBit
            "+" -> VecAdd isSigned isBit
            "-" -> VecSub isSigned isBit
            "*" -> VecMul isSigned isBit True
            "/" -> VecDiv isSigned isBit
            "rem" -> VecRem isSigned isBit
            "mod" -> VecMod isSigned isBit
            "=" -> VecEq isSigned
            "/=" -> VecNeq isSigned
            "<" -> VecLt isSigned
            "<=" -> VecLte isSigned
            ">" -> VecGt isSigned
            ">=" -> VecGte isSigned
            "shift_left" -> VecShiftLeft isSigned isBit
            "shift_right" -> VecShiftRight isSigned isBit
            "rotate_left" -> VecRotLeft isSigned isBit
            "rotate_right" -> VecRotRight isSigned isBit
            _ -> VecAdd isSigned isBit

-- | Match a reflection method or function name to a ReflectionOp.
matchReflectionOp :: Text -> Maybe ReflectionOp
matchReflectionOp fn = case T.toLower fn of
    "value_mirror" -> Just ReflValueMirror
    "get_simple_name" -> Just ReflGetSimpleName
    "get_value_string" -> Just ReflGetValueString
    "get_subtype" -> Just ReflGetSubtype
    "get_subtype_mirror" -> Just ReflGetSubtypeMirror
    "to_integer" -> Just ReflToInteger
    "to_enumeration" -> Just ReflToEnumeration
    "to_floating" -> Just ReflToFloating
    "to_physical" -> Just ReflToPhysical
    "to_array" -> Just ReflToArray
    "to_record" -> Just ReflToRecord
    "to_access" -> Just ReflToAccess
    "get_value_class" -> Just ReflGetValueClass
    "get_image" -> Just ReflGetImage
    "value_of" -> Just ReflValueOf
    "value" -> Just ReflValue
    "pos" -> Just ReflPos
    "image" -> Just ReflImage
    "length" -> Just ReflLength
    "element" -> Just ReflElement
    "get" -> Just ReflGet
    "field_count" -> Just ReflFieldCount
    "field_name" -> Just ReflFieldName
    "field_value" -> Just ReflFieldValue
    "left" -> Just ReflLeft
    "ascending" -> Just ReflAscending
    "dimensions" -> Just ReflDimensions
    "element_name" -> Just ReflElementName
    "simple_name" -> Just ReflSimpleName
    _ -> Nothing

-- | Classify a fixed-point package operator.
classifyFixedOp :: Text -> [(Int, Int, Bool)] -> Bool -> Maybe Intrinsic
classifyFixedOp op bounds isSigned = case op of
    "+" -> Just (IntrinFixedPkg (FixedAdd bounds isSigned))
    "-" -> Just (IntrinFixedPkg (FixedSub bounds isSigned))
    "*" -> Just (IntrinFixedPkg (FixedMul bounds isSigned))
    "/" -> Just (IntrinFixedPkg (FixedDiv bounds isSigned))
    "rem" -> Just (IntrinFixedPkg (FixedRem bounds isSigned))
    "mod" -> Just (IntrinFixedPkg (FixedMod bounds isSigned))
    "=" -> Just (IntrinFixedPkg (FixedEq bounds isSigned))
    "/=" -> Just (IntrinFixedPkg (FixedNeq bounds isSigned))
    "<" -> Just (IntrinFixedPkg (FixedLt bounds isSigned))
    "<=" -> Just (IntrinFixedPkg (FixedLte bounds isSigned))
    ">" -> Just (IntrinFixedPkg (FixedGt bounds isSigned))
    ">=" -> Just (IntrinFixedPkg (FixedGte bounds isSigned))
    "abs" -> Just (IntrinFixedPkg (FixedAbs bounds isSigned))
    "resize" -> Just (IntrinFixedPkg (FixedResize bounds isSigned))
    "add_carry" -> Just (IntrinFixedPkg (FixedAddCarry bounds isSigned))
    "mac" -> Just (IntrinFixedPkg (FixedMac bounds isSigned))
    "find_leftmost" -> Just (IntrinFixedPkg (FixedFindLeftmost bounds isSigned))
    "find_rightmost" -> Just (IntrinFixedPkg (FixedFindRightmost bounds isSigned))
    "to_real" -> Just (IntrinFixedPkg (FixedToReal bounds isSigned))
    "to_integer" -> Just (IntrinFixedPkg (FixedToInteger bounds isSigned))
    "to_unsigned" -> Just (IntrinFixedPkg (FixedToUnsigned bounds isSigned))
    "to_signed" -> Just (IntrinFixedPkg (FixedToSigned bounds isSigned))
    "to_ufixed" -> Just (IntrinFixedPkg (FixedToUFixed bounds))
    "to_sfixed" -> Just (IntrinFixedPkg (FixedToSFixed bounds))
    "to_string" -> Just (IntrinFixedPkg (FixedToString bounds isSigned))
    "to_hstring" -> Just (IntrinFixedPkg (FixedToHString bounds isSigned))
    "to_ostring" -> Just (IntrinFixedPkg (FixedToOString bounds isSigned))
    "to_slv" -> Just (IntrinFixedPkg FixedToSlv)
    "to_suv" -> Just (IntrinFixedPkg FixedToSuv)
    "ufixed_high" -> Just (IntrinFixedPkg FixedUFixedHigh)
    "ufixed_low" -> Just (IntrinFixedPkg FixedUFixedLow)
    "sfixed_high" -> Just (IntrinFixedPkg FixedSFixedHigh)
    "sfixed_low" -> Just (IntrinFixedPkg FixedSFixedLow)
    _ -> Nothing

-- | Classify a standard vector operator.
classifyVectorOp :: Text -> Bool -> Bool -> Maybe Intrinsic
classifyVectorOp op isSigned isBit = case op of
    "+" -> Just (IntrinVectorPkg (VecAdd isSigned isBit))
    "-" -> Just (IntrinVectorPkg (VecSub isSigned isBit))
    "*" -> Just (IntrinVectorPkg (VecMul isSigned isBit True))
    "/" -> Just (IntrinVectorPkg (VecDiv isSigned isBit))
    "rem" -> Just (IntrinVectorPkg (VecRem isSigned isBit))
    "mod" -> Just (IntrinVectorPkg (VecMod isSigned isBit))
    "=" -> Just (IntrinVectorPkg (VecEq isSigned))
    "/=" -> Just (IntrinVectorPkg (VecNeq isSigned))
    "<" -> Just (IntrinVectorPkg (VecLt isSigned))
    "<=" -> Just (IntrinVectorPkg (VecLte isSigned))
    ">" -> Just (IntrinVectorPkg (VecGt isSigned))
    ">=" -> Just (IntrinVectorPkg (VecGte isSigned))
    "shift_left" -> Just (IntrinVectorPkg (VecShiftLeft isSigned isBit))
    "shift_right" -> Just (IntrinVectorPkg (VecShiftRight isSigned isBit))
    "rotate_left" -> Just (IntrinVectorPkg (VecRotLeft isSigned isBit))
    "rotate_right" -> Just (IntrinVectorPkg (VecRotRight isSigned isBit))
    _ -> Nothing

-- | Static intrinsic operations that do not depend on types or complex overloading.
lookupStaticIntrinsic :: Text -> Maybe Intrinsic
lookupStaticIntrinsic = \case
    "now" -> Just IntrinNow
    "uniform" -> Just IntrinUniform
    -- Math 1-arg
    "tan" -> Just (IntrinMath1 MathTan)
    "asin" -> Just (IntrinMath1 MathAsin)
    "acos" -> Just (IntrinMath1 MathAcos)
    "atan" -> Just (IntrinMath1 MathAtan)
    "sinh" -> Just (IntrinMath1 MathSinh)
    "cosh" -> Just (IntrinMath1 MathCosh)
    "tanh" -> Just (IntrinMath1 MathTanh)
    "asinh" -> Just (IntrinMath1 MathAsinh)
    "acosh" -> Just (IntrinMath1 MathAcosh)
    "atanh" -> Just (IntrinMath1 MathAtanh)
    "log10" -> Just (IntrinMath1 MathLog10)
    "log2" -> Just (IntrinMath1 MathLog2)
    "cbrt" -> Just (IntrinMath1 MathCbrt)
    "ceil" -> Just (IntrinMath1 MathCeil)
    "floor" -> Just (IntrinMath1 MathFloor)
    "round" -> Just (IntrinMath1 MathRound)
    "trunc" -> Just (IntrinMath1 MathTrunc)
    "sign" -> Just (IntrinMath1 MathSign)
    -- Math 2-arg
    "atan2" -> Just (IntrinMath2 MathAtan2)
    "real_max" -> Just (IntrinMath2 MathRealMax)
    "real_min" -> Just (IntrinMath2 MathRealMin)
    -- Min/Max
    "minimum" -> Just (IntrinMinMax MinOp)
    "maximum" -> Just (IntrinMinMax MaxOp)
    -- TextIO
    "readline" -> Just (IntrinTextio TioReadLine)
    "writeline" -> Just (IntrinTextio TioWriteLine)
    "endfile" -> Just (IntrinTextio TioEndFile)
    "file_open" -> Just (IntrinTextio TioFileOpen)
    "file_close" -> Just (IntrinTextio TioFileClose)
    "file_state" -> Just (IntrinTextio TioFileState)
    "file_mode" -> Just (IntrinTextio TioFileMode)
    "file_position" -> Just (IntrinTextio TioFilePosition)
    "file_size" -> Just (IntrinTextio TioFileSize)
    "file_canseek" -> Just (IntrinTextio TioFileCanSeek)
    "file_seek" -> Just (IntrinTextio TioFileSeek)
    "file_rewind" -> Just (IntrinTextio TioFileRewind)
    "file_truncate" -> Just (IntrinTextio TioFileTruncate)
    -- Env
    "stop" -> Just (IntrinEnv EnvStop)
    "finish" -> Just (IntrinEnv EnvFinish)
    "resolution_limit" -> Just (IntrinEnv EnvResolutionLimit)
    "epoch" -> Just (IntrinEnv EnvEpoch)
    "time_to_epoch" -> Just (IntrinEnv EnvTimeToEpoch)
    "epoch_to_time" -> Just (IntrinEnv EnvEpochToTime)
    "localtime" -> Just (IntrinEnv EnvLocalTime)
    "gmtime" -> Just (IntrinEnv EnvGmTime)
    "get_call_path" -> Just (IntrinEnv EnvGetCallPath)
    "isvhdlassertfailed" -> Just (IntrinEnv EnvIsAssertFailed)
    "getvhdlassertcount" -> Just (IntrinEnv EnvGetAssertCount)
    "clearvhdlassert" -> Just (IntrinEnv EnvClearAssert)
    "setvhdlassertenable" -> Just (IntrinEnv EnvSetAssertEnable)
    "getvhdlassertenable" -> Just (IntrinEnv EnvGetAssertEnable)
    "setvhdlassertformat" -> Just (IntrinEnv EnvSetAssertFormat)
    "getvhdlassertformat" -> Just (IntrinEnv EnvGetAssertFormat)
    "setvhdlreadseverity" -> Just (IntrinEnv EnvSetReadSeverity)
    "getvhdlreadseverity" -> Just (IntrinEnv EnvGetReadSeverity)
    "item" -> Just (IntrinEnv (EnvGetEnv False))
    "num_items" -> Just (IntrinEnv (EnvGetEnv False))
    _ -> Nothing

-- | Math functions that might be overloaded for complex types.
lookupComplexOverloadableMath1 :: Text -> Maybe MathOp1
lookupComplexOverloadableMath1 = \case
    "sin" -> Just MathSin
    "cos" -> Just MathCos
    "exp" -> Just MathExp
    "log" -> Just MathLog
    "sqrt" -> Just MathSqrt
    _ -> Nothing

-- | Map a subprogram designator or full name to a native intrinsic if applicable.
matchIntrinsic :: Text -> Maybe Intrinsic
matchIntrinsic rawName =
    let lowerName = T.toLower rawName
        mDesignator = extractDesignator rawName
        desig = maybe lowerName id mDesignator
        isReflection = "reflection" `T.isInfixOf` lowerName || "mirror" `T.isInfixOf` lowerName
        isFixedType =
            "ufixed" `T.isInfixOf` lowerName
                || "sfixed" `T.isInfixOf` lowerName
                || "fixed" `T.isInfixOf` lowerName
        fixedNames =
            [ "+"
            , "-"
            , "abs"
            , "*"
            , "/"
            , "rem"
            , "mod"
            , "="
            , "/="
            , ">"
            , "<"
            , ">="
            , "<="
            , "resize"
            , "add_carry"
            , "mac"
            , "ufixed_high"
            , "ufixed_low"
            , "sfixed_high"
            , "sfixed_low"
            , "find_leftmost"
            , "find_rightmost"
            , "to_real"
            , "to_integer"
            , "to_unsigned"
            , "to_signed"
            , "to_slv"
            , "to_suv"
            , "to_string"
            , "to_hstring"
            , "to_ostring"
            , "to_ufixed"
            , "to_sfixed"
            ]
        isVectorType =
            "unsigned" `T.isInfixOf` lowerName
                || "signed" `T.isInfixOf` lowerName
                || "bit_vector" `T.isInfixOf` lowerName
                || "std_logic_vector" `T.isInfixOf` lowerName
        isNumericType = "unsigned" `T.isInfixOf` lowerName || "signed" `T.isInfixOf` lowerName
        vectorNames =
            [ "+"
            , "-"
            , "*"
            , "/"
            , "rem"
            , "mod"
            , "="
            , "/="
            , ">"
            , "<"
            , ">="
            , "<="
            , "to_integer"
            , "to_unsigned"
            , "to_signed"
            ]
        numericShiftNames = ["shift_left", "shift_right", "rotate_left", "rotate_right"]
        isStdLogicTextio =
            "std_logic" `T.isInfixOf` lowerName
                || "std_ulogic" `T.isInfixOf` lowerName
                || "unsigned" `T.isInfixOf` lowerName
                || "signed" `T.isInfixOf` lowerName
        isBitTextio = "bit" `T.isInfixOf` lowerName
     in if isReflection
            then IntrinReflection <$> matchReflectionOp desig
            else case lookupStaticIntrinsic desig
                <|> (IntrinMath1 <$> lookupComplexOverloadableMath1 desig) of
                Just intrin -> Just intrin
                Nothing -> case desig of
                    -- TextIO
                    "read" -> Just (IntrinTextio (TioRead isStdLogicTextio isBitTextio))
                    "write" -> Just (IntrinTextio (TioWrite isStdLogicTextio isBitTextio))
                    "swrite" -> Just (IntrinTextio (TioWrite False False))
                    "hread" -> Just (IntrinTextio (TioHRead isBitTextio))
                    "hwrite" -> Just (IntrinTextio (TioHWrite isBitTextio))
                    "oread" -> Just (IntrinTextio (TioORead isBitTextio))
                    "owrite" -> Just (IntrinTextio (TioOWrite isBitTextio))
                    -- Env
                    "get_env" ->
                        let isLineOverload =
                                "\"line\"" `T.isInfixOf` lowerName
                                    || "return line" `T.isInfixOf` lowerName
                                    || "line" `T.isSuffixOf` lowerName
                         in Just (IntrinEnv (EnvGetEnv isLineOverload))
                    "getenv" ->
                        let isLineOverload =
                                "\"line\"" `T.isInfixOf` lowerName
                                    || "return line" `T.isInfixOf` lowerName
                                    || "line" `T.isSuffixOf` lowerName
                         in Just (IntrinEnv (EnvGetEnv isLineOverload))
                    -- Reflection (unqualified)
                    _ | Just rop <- matchReflectionOp desig -> Just (IntrinReflection rop)
                    -- Conversion & Operators with Package Disambiguation
                    "to_integer"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "to_integer" rawName))
                        | isVectorType ->
                            Just (IntrinVectorPkg (matchVectorOp "to_integer" rawName))
                        | otherwise -> Just (IntrinVectorPkg (matchVectorOp "to_integer" rawName))
                    "to_unsigned"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "to_unsigned" rawName))
                        | isVectorType ->
                            Just (IntrinVectorPkg (matchVectorOp "to_unsigned" rawName))
                        | otherwise -> Just (IntrinVectorPkg (matchVectorOp "to_unsigned" rawName))
                    "to_signed"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "to_signed" rawName))
                        | isVectorType -> Just (IntrinVectorPkg (matchVectorOp "to_signed" rawName))
                        | otherwise -> Just (IntrinVectorPkg (matchVectorOp "to_signed" rawName))
                    "resize"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "resize" rawName))
                        | isNumericType -> Just (IntrinVectorPkg (matchVectorOp "resize" rawName))
                    "to_string"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "to_string" rawName))
                        | "mirror" `T.isInfixOf` lowerName -> Nothing
                        | otherwise -> Just (IntrinEnv EnvToString)
                    "to_hstring"
                        | isFixedType -> Just (IntrinFixedPkg (matchFixedOp "to_hstring" rawName))
                        | isVectorType -> Just (IntrinVectorPkg VecToHString)
                    "is_x"
                        | not isFixedType && not isReflection -> Just (IntrinVectorPkg VecIsX)
                    -- Fixed and Vector Operators
                    _
                        | isFixedType && desig `elem` fixedNames ->
                            Just (IntrinFixedPkg (matchFixedOp desig rawName))
                        | isVectorType && desig `elem` vectorNames ->
                            Just (IntrinVectorPkg (matchVectorOp desig rawName))
                        | isNumericType && desig `elem` numericShiftNames ->
                            Just (IntrinVectorPkg (matchVectorOp desig rawName))
                        | otherwise -> Nothing

-- | Build a CallTarget from a raw subprogram name.
toCallTarget :: Text -> CallTarget
toCallTarget raw =
    case matchIntrinsic raw of
        Just intrin -> NativeIntrinsic intrin
        Nothing -> UserSubprog (SubprogId (-1)) raw

-- | Extract a textual name representation from a CallTarget.
callTargetName :: CallTarget -> Text
callTargetName (NativeIntrinsic (IntrinFixedPkg op)) = T.pack (show op)
callTargetName (NativeIntrinsic (IntrinVectorPkg op)) = T.pack (show op)
callTargetName (NativeIntrinsic intrin) = T.pack (show intrin)
callTargetName (UserSubprog _ sid) = sid

instance IsString CallTarget where
    fromString = toCallTarget . T.pack

-- | Binary operation kinds for 3-address register instructions.
data BinOpKind
    = -- Untyped binary operations
      OpAdd
    | OpSub
    | OpMul
    | OpDiv
    | OpMod
    | OpRem
    | OpPow
    | OpConcat
    | OpSll
    | OpSrl
    | OpSla
    | OpSra
    | OpRol
    | OpRor
    | OpAnd
    | OpOr
    | OpXor
    | OpEq
    | OpMatchEq
    | OpMatchNeq
    | OpMatchLt
    | OpMatchLte
    | OpMatchGt
    | OpMatchGte
    | OpNeq
    | OpLt
    | OpLte
    | OpGt
    | OpGte
    | -- Typed arithmetic operations
      OpAddInt
    | OpAddReal
    | OpAddTime
    | OpSubInt
    | OpSubReal
    | OpSubTime
    | OpMulInt
    | OpMulReal
    | OpMulTimeInt
    | OpMulIntTime
    | OpMulTimeReal
    | OpMulRealTime
    | OpDivInt
    | OpDivReal
    | OpDivTimeInt
    | OpDivTime
    | OpDivTimeReal
    | OpModInt
    | OpModReal
    | OpRemInt
    | OpPowInt
    | OpPowReal
    | OpPowRealInt
    | -- Typed bitwise and logic operations
      OpAndBool
    | OpAndBit
    | OpAndLogic
    | OpOrBool
    | OpOrBit
    | OpOrLogic
    | OpXorBool
    | OpXorBit
    | OpXorLogic
    | -- Typed vector bitwise and shift operations
      OpAndBitVec
    | OpAndLogicVec
    | OpOrBitVec
    | OpOrLogicVec
    | OpXorBitVec
    | OpXorLogicVec
    | OpSllLogicVec
    | OpSrlLogicVec
    | OpSlaLogicVec
    | OpSraLogicVec
    | OpRolLogicVec
    | OpRorLogicVec
    | OpSllBitVec
    | OpSrlBitVec
    | OpSlaBitVec
    | OpSraBitVec
    | OpRolBitVec
    | OpRorBitVec
    | -- Typed relational comparisons
      OpEqInt
    | OpEqReal
    | OpEqTime
    | OpEqBit
    | OpEqLogic
    | OpEqBitVec
    | OpEqLogicVec
    | OpEqString
    | OpEqBool
    | OpNeqInt
    | OpNeqReal
    | OpNeqTime
    | OpNeqBit
    | OpNeqLogic
    | OpNeqBitVec
    | OpNeqLogicVec
    | OpNeqString
    | OpNeqBool
    | OpLtInt
    | OpLtReal
    | OpLtTime
    | OpLtBit
    | OpLtLogic
    | OpLtBitVec
    | OpLtLogicVec
    | OpLtString
    | OpLteInt
    | OpLteReal
    | OpLteTime
    | OpLteBit
    | OpLteLogic
    | OpLteBitVec
    | OpLteLogicVec
    | OpLteString
    | OpGtInt
    | OpGtReal
    | OpGtTime
    | OpGtBit
    | OpGtLogic
    | OpGtBitVec
    | OpGtLogicVec
    | OpGtString
    | OpGteInt
    | OpGteReal
    | OpGteTime
    | OpGteBit
    | OpGteLogic
    | OpGteBitVec
    | OpGteLogicVec
    | OpGteString
    | -- Typed matching comparisons
      OpMatchEqLogic
    | OpMatchEqBit
    | OpMatchEqBitVec
    | OpMatchEqLogicVec
    | OpMatchNeqLogic
    | OpMatchNeqBit
    | OpMatchNeqBitVec
    | OpMatchNeqLogicVec
    | OpMatchLtLogic
    | OpMatchLtLogicVec
    | OpMatchLteLogic
    | OpMatchLteLogicVec
    | OpMatchGtLogic
    | OpMatchGtLogicVec
    | OpMatchGteLogic
    | OpMatchGteLogicVec
    | -- Typed concatenation
      OpConcatString
    | OpConcatLogicVec
    | OpConcatBitVec
    deriving (Show, Eq, Ord, Enum, Bounded)

-- | Unary operation kinds for 2-address register instructions.
data UnOpKind
    = -- Untyped unary operations
      OpAbs
    | OpNeg
    | OpNot
    | OpReduceAnd
    | OpReduceOr
    | OpReduceXor
    | OpCondition
    | -- Typed unary operations
      OpAbsInt
    | OpAbsReal
    | OpAbsTime
    | OpNegInt
    | OpNegReal
    | OpNegTime
    | OpNotBool
    | OpNotBit
    | OpNotLogic
    | OpNotBitVec
    | OpNotLogicVec
    | OpReduceAndBitVec
    | OpReduceAndLogicVec
    | OpReduceOrBitVec
    | OpReduceOrLogicVec
    | OpReduceXorBitVec
    | OpReduceXorLogicVec
    | OpConditionLogic
    | OpConditionBit
    deriving (Show, Eq, Ord, Enum, Bounded)

-- | Check whether a binary operation is commutative (for CSE normalization).
isCommutativeBinOp :: BinOpKind -> Bool
isCommutativeBinOp = \case
    OpAdd -> True
    OpAddInt -> True
    OpAddReal -> True
    OpAddTime -> True
    OpMul -> True
    OpMulInt -> True
    OpMulReal -> True
    OpAnd -> True
    OpAndBool -> True
    OpAndBit -> True
    OpAndLogic -> True
    OpAndBitVec -> True
    OpAndLogicVec -> True
    OpOr -> True
    OpOrBool -> True
    OpOrBit -> True
    OpOrLogic -> True
    OpOrBitVec -> True
    OpOrLogicVec -> True
    OpXor -> True
    OpXorBool -> True
    OpXorBit -> True
    OpXorLogic -> True
    OpXorBitVec -> True
    OpXorLogicVec -> True
    OpEq -> True
    OpEqInt -> True
    OpEqReal -> True
    OpEqTime -> True
    OpEqBit -> True
    OpEqLogic -> True
    OpEqBitVec -> True
    OpEqLogicVec -> True
    OpEqString -> True
    OpEqBool -> True
    OpNeq -> True
    OpNeqInt -> True
    OpNeqReal -> True
    OpNeqTime -> True
    OpNeqBit -> True
    OpNeqLogic -> True
    OpNeqBitVec -> True
    OpNeqLogicVec -> True
    OpNeqString -> True
    OpNeqBool -> True
    OpMatchEq -> True
    OpMatchEqLogic -> True
    OpMatchEqBit -> True
    OpMatchEqBitVec -> True
    OpMatchEqLogicVec -> True
    OpMatchNeq -> True
    OpMatchNeqLogic -> True
    OpMatchNeqBit -> True
    OpMatchNeqBitVec -> True
    OpMatchNeqLogicVec -> True
    _ -> False

-- | Array boundary/length attribute selector for 'LoadArrayAttr'.
data ArrayAttrKind
    = AttrLength
    | AttrLeft
    | AttrRight
    | AttrHigh
    | AttrLow
    deriving (Show, Eq, Ord)

-- | Parse a VHDL array attribute name into 'ArrayAttrKind'.
parseArrayAttrKind :: Text -> Maybe ArrayAttrKind
parseArrayAttrKind attr = case T.toLower attr of
    "length" -> Just AttrLength
    "left" -> Just AttrLeft
    "right" -> Just AttrRight
    "high" -> Just AttrHigh
    "low" -> Just AttrLow
    _ -> Nothing

-- | Concrete scalar conversion target for 'Cast'.
data CastKind
    = CastToInt
    | CastToReal
    | CastToTime
    deriving (Show, Eq, Ord)

-- | Signal resolution kind for 'Resolve'.
data ResolveKind
    = ResolveStdLogic
    | ResolveBit
    | ResolveCustom !Text
    deriving (Show, Eq, Ord)

-- | Classify a resolution function identifier into 'ResolveKind'.
resolveKindFromIdent :: Text -> ResolveKind
resolveKindFromIdent resFn = case T.toLower resFn of
    "resolved_bit" -> ResolveBit
    "resolve_std_logic" -> ResolveStdLogic
    "resolved" -> ResolveStdLogic
    other -> ResolveCustom other

-- | Runtime scalar formatting/parsing descriptor for 'Image' and 'Value'.
data ScalarFormat
    = FmtInt
    | FmtReal
    | FmtTime
    | FmtEnum ![Text]
    | FmtGeneric
    deriving (Show, Eq, Ord)

-- | Register-Based Intermediate Representation (IR) Instructions.
-- Registers are simply `MemIndex` pointing directly to the mutable array.
data Instr
    = -- | Pure 3-address binary operation: BinOp op src1 src2 dest.
      BinOp !BinOpKind !MemIndex !MemIndex !MemIndex
    | -- | Pure 2-address unary operation: UnOp op src dest.
      UnOp !UnOpKind !MemIndex !MemIndex
    | -- Memory Management & Assignments

      -- | Load a literal constant into a memory index.
      LoadConst !Value !MemIndex
    | -- | Copy value from one index to another.
      Move !MemIndex !MemIndex
    | -- | Schedule a signal assignment.
      ScheduleAssign !MemIndex !MemIndex !Time
    | -- | Schedule a signal array element assignment.
      ScheduleArrayAssign !MemIndex !MemIndex !MemIndex !Time
    | -- | Schedule a signal slice assignment: src sIdx eIdx bIdx isArrayDownto isSliceDownto target delay
      ScheduleSliceAssign !MemIndex !MemIndex !MemIndex !MemIndex !Bool !Bool !MemIndex !Time
    | -- | Schedule a signal array slice assignment: src arrIdx sIdx eIdx bIdx isArrayDownto isSliceDownto target delay
      ScheduleArraySliceAssign !MemIndex !MemIndex !MemIndex !MemIndex !MemIndex !Bool !Bool !MemIndex !Time
    | -- Signal Resolution

      -- | Compute resolved value from a list of driver indices.
      Resolve !ResolveKind ![MemIndex] !MemIndex
    | -- Array indexing

      -- | LoadArray array index base is_downto dest.
      LoadArray !MemIndex !MemIndex !MemIndex !Bool !MemIndex
    | -- | StoreArray array index base is_downto src.
      StoreArray !MemIndex !MemIndex !MemIndex !Bool !MemIndex
    | -- | LoadSlice array start end base is_downto is_slice_downto dest.
      LoadSlice !MemIndex !MemIndex !MemIndex !MemIndex !Bool !Bool !MemIndex
    | -- | StoreSlice array start end base is_downto is_slice_downto src.
      StoreSlice !MemIndex !MemIndex !MemIndex !MemIndex !Bool !Bool !MemIndex
    | -- | ConstructArray sources dest.
      ConstructArray ![MemIndex] !MemIndex
    | -- | InitArray array size default_element.
      InitArray !MemIndex !MemIndex !Value
    | -- | InitArrayDynamic array size element_reg.
      InitArrayDynamic !MemIndex !MemIndex !MemIndex
    | -- Record field access

      -- | LoadRecordField record fieldOrd dest.
      LoadRecordField !MemIndex !Int !MemIndex
    | -- | LoadArrayAttr array attribute is_downto dest.
      LoadArrayAttr !MemIndex !ArrayAttrKind !Bool !MemIndex
    | -- | StoreRecordField record fieldOrd src.
      StoreRecordField !MemIndex !Int !MemIndex
    | -- | CopyMem src dest count.
      CopyMem !MemIndex !MemIndex !Int
    | -- Garbage-Collected Heap Operations

      -- | AllocGC init_src slot_count dest_href.
      AllocGC !MemIndex !Int !MemIndex
    | -- | LoadGCElem href offset dest.
      LoadGCElem !MemIndex !Int !MemIndex
    | -- | StoreGCElem href offset src.
      StoreGCElem !MemIndex !Int !MemIndex
    | -- | LoadGCField href field_offset dest.
      LoadGCField !MemIndex !Int !MemIndex
    | -- | StoreGCField href field_offset src.
      StoreGCField !MemIndex !Int !MemIndex
    | -- | FreeGC href.
      FreeGC !MemIndex
    | -- | SetGCBounds href left_bound is_downto.
      SetGCBounds !MemIndex !MemIndex !Bool
    | -- Type Conversions

      -- | Image format src dest.
      Image !ScalarFormat !MemIndex !MemIndex
    | -- | Value format src dest.
      Value !ScalarFormat !MemIndex !MemIndex
    | -- | Cast kind src dest.
      Cast !CastKind !MemIndex !MemIndex
    | -- VHDL-AMS Specific

      -- | Equ lhs rhs dest (residual).
      Equ !MemIndex !MemIndex !MemIndex
    | -- | Above quantity threshold dest.
      Above !MemIndex !MemIndex !MemIndex
    | -- | Dot quantity dest.
      Dot !MemIndex !MemIndex
    | -- | Integ quantity dest.
      Integ !MemIndex !MemIndex
    | -- | Delayed quantity time dest.
      Delayed !MemIndex !MemIndex !MemIndex
    | -- | Tolerance quantity dest.
      Tolerance !MemIndex !MemIndex
    | -- | Slew quantity max_slew dest.
      Slew !MemIndex !MemIndex !MemIndex
    | -- | Laplace quantity params dest.
      Laplace !MemIndex !MemIndex !MemIndex
    | -- | ZTransform quantity params dest.
      ZTransform !MemIndex !MemIndex !MemIndex
    | -- Signal Attributes

      -- | LoadEvent signal dest.
      LoadEvent !MemIndex !MemIndex
    | -- | LoadLastValue signal dest.
      LoadLastValue !MemIndex !MemIndex
    | -- | LoadLastEvent signal dest.
      LoadLastEvent !MemIndex !MemIndex
    | -- | LoadLastActive signal dest.
      LoadLastActive !MemIndex !MemIndex
    | -- | LoadActive signal dest.
      LoadActive !MemIndex !MemIndex
    | -- | LoadTransaction signal dest.
      LoadTransaction !MemIndex !MemIndex
    | -- | LoadQuiet signal time dest.
      LoadQuiet !MemIndex !MemIndex !MemIndex
    | -- | LoadStable signal time dest.
      LoadStable !MemIndex !MemIndex !MemIndex
    | -- | LoadDriving signal dest.
      LoadDriving !MemIndex !MemIndex
    | -- | LoadDrivingValue signal dest.
      LoadDrivingValue !MemIndex !MemIndex
    | -- Control Flow

      -- | Unconditional jump to relative PC offset.
      Jump !Int
    | -- | Conditional jump if true.
      JumpIf !MemIndex !Int
    | -- | Conditional jump if false.
      JumpIfNot !MemIndex !Int
    | -- SSA & CFG Specific

      -- | Phi node dest [(blockId, src)].
      Phi !MemIndex ![(Int, MemIndex)]
    | -- | JumpBlock blockID.
      JumpBlock !Int
    | -- | JumpIfBlock cond trueBlockId falseBlockId.
      JumpIfBlock !MemIndex !Int !Int
    | -- | JumpIfBlockOnly cond trueBlockId.
      JumpIfBlockOnly !MemIndex !Int
    | -- | JumpIfNotBlock cond falseBlockId.
      JumpIfNotBlock !MemIndex !Int
    | -- Process Suspend & Wait

      -- | Wait sensitivity_list timeout.
      Wait ![MemIndex] !(Maybe Time)
    | -- Side Effects (Observable)

      -- | Assert cond message severity.
      Assert !MemIndex !(Either Text MemIndex) !Int
    | -- | Report message severity.
      Report !(Either Text MemIndex) !Int
    | -- Type Conversions

      -- | EnumToInt src dest.
      EnumToInt !MemIndex !MemIndex
    | -- | IntToEnum src dest.
      IntToEnum !MemIndex !MemIndex
    | -- Terminate process or simulation

      -- | Halt execution.
      Halt
    | -- | Stop simulation.
      Stop
    | -- Subprogram Control Flow

      -- | Call subprog_target actuals dest.
      Call !CallTarget ![MemIndex] !MemIndex
    | -- | Return from subprogram.
      Return
    | -- VHDL-AMS Break

      -- | Break sensitivity break_elements condition.
      Break ![MemIndex] ![(MemIndex, MemIndex)] !(Maybe MemIndex)
    | -- Pseudo-instructions for loop control flow

      -- | LoopNext loop_label.
      LoopNext !(Maybe Text)
    | -- | LoopExit loop_label.
      LoopExit !(Maybe Text)
    | -- Lowered unboxed contiguous-Word64 vector instructions

      -- | Load pre-packed static constant words into a lowered vector register.
      LoadConstVec !VecRepKind !Int ![Word64] !MemIndex
    | -- | Copy a lowered vector register (@kind width src dest@).
      MoveVec !VecRepKind !Int !MemIndex !MemIndex
    | -- | Schedule a signal assignment on a lowered vector (@kind width src target delay@).
      ScheduleAssignVec !VecRepKind !Int !MemIndex !MemIndex !Time
    | -- | Schedule a slice assignment on a lowered vector (@kind targetW sliceW src bounds target delay@).
      ScheduleSliceAssignVec !VecRepKind !Int !Int !MemIndex !VecSliceBounds !MemIndex !Time
    | -- | Binary operation on lowered vectors (@op kind w1 w2 src1 src2 dest@).
      VecBinOp !BinOpKind !VecRepKind !Int !Int !MemIndex !MemIndex !MemIndex
    | -- | Unary operation on a lowered vector (@op kind width src dest@).
      VecUnOp !UnOpKind !VecRepKind !Int !MemIndex !MemIndex
    | -- | Load a single scalar element from a lowered vector (@kind width vecReg elemIdx dest@).
      VecLoadElem !VecRepKind !Int !MemIndex !VecElemIndex !MemIndex
    | -- | Store a single scalar element into a lowered vector (@kind width vecReg elemIdx src@).
      VecStoreElem !VecRepKind !Int !MemIndex !VecElemIndex !MemIndex
    | -- | Extract a slice from a lowered vector into another lowered vector (@kind srcW dstW src bounds dest@).
      VecLoadSlice !VecRepKind !Int !Int !MemIndex !VecSliceBounds !MemIndex
    | -- | Fused slice-and-reduce on a lowered vector (@op kind srcW src bounds dest@).
      VecReduceSlice !UnOpKind !VecRepKind !Int !MemIndex !VecSliceBounds !MemIndex
    | -- | Write a lowered vector slice into a lowered vector target (@kind dstW srcW dst bounds src@).
      VecStoreSlice !VecRepKind !Int !Int !MemIndex !VecSliceBounds !MemIndex
    | -- | Numeric vector package op on lowered vector(s) (@vop kind w1 w2 dstW actuals dest@).
      VecArith !VectorOp !VecRepKind !Int !Int !Int ![MemIndex] !MemIndex
    | -- | Multi-driver resolution of lowered vectors (@kind width drivers dest@).
      ResolveVec !VecRepKind !Int ![MemIndex] !MemIndex
    | -- | Read @'last_value@ of a tracked lowered vector signal (@kind width sig dest@).
      LoadLastValueVec !VecRepKind !Int !MemIndex !MemIndex
    | -- | Read @'driving_value@ of a lowered vector signal (@kind width sig dest@).
      LoadDrivingValueVec !VecRepKind !Int !MemIndex !MemIndex
    | -- | Replicate a scalar element register into all elements of a lowered vector (@kind width src dest@).
      VecSplatElem !VecRepKind !Int !MemIndex !MemIndex
    | -- | Cold-boundary conversion: lowered packed words -> boxed 'VBitVector'/'VLogicVector'.
      BoxVec !VecRepKind !Int !MemIndex !MemIndex
    | -- | Cold-boundary conversion: boxed 'VBitVector'/'VLogicVector' -> lowered packed words.
      UnboxVec !VecRepKind !Int !MemIndex !MemIndex
    | -- | Load pre-packed static constant words into a lowered vector-array register (@kind elemW arrLen words dest@).
      LoadConstVecArray !VecRepKind !Int !Int ![Word64] !MemIndex
    | -- | Broadcast pre-packed element words into every element of a lowered vector array (@kind elemW arrLen elemWords dest@).
      InitVecArrayConst !VecRepKind !Int !Int ![Word64] !MemIndex
    | -- | Replicate a lowered element vector register into every element of a lowered vector array (@kind elemW arrLen srcVec dest@).
      InitVecArraySplat !VecRepKind !Int !Int !MemIndex !MemIndex
    | -- | Construct a lowered vector array from element vector registers (@kind elemW elemVecs dest@).
      ConstructVecArray !VecRepKind !Int ![MemIndex] !MemIndex
    | -- | Copy a lowered vector-array register (@kind elemW arrLen src dest@).
      MoveVecArray !VecRepKind !Int !Int !MemIndex !MemIndex
    | -- | Schedule a whole-array signal assignment on a lowered vector array (@kind elemW arrLen src tgt delay@).
      ScheduleAssignVecArray !VecRepKind !Int !Int !MemIndex !MemIndex !Time
    | -- | Schedule a single scalar-element assignment at dynamic index on a lowered vector signal (@kind width elemSrc offsetIdx tgt delay@).
      ScheduleVecElem !VecRepKind !Int !MemIndex !MemIndex !MemIndex !Time
    | -- | Schedule a single-element update on a lowered vector array (@kind elemW arrLen srcVec offsetIdx tgt delay@).
      ScheduleVecArrayElem !VecRepKind !Int !Int !MemIndex !MemIndex !MemIndex !Time
    | -- | Schedule an element-slice update on a lowered vector array (@kind elemW srcW arrLen src offsetIdx bounds tgt delay@).
      ScheduleVecArraySlice !VecRepKind !Int !Int !Int !MemIndex !MemIndex !VecSliceBounds !MemIndex !Time
    | -- | Load an unboxed element vector from a lowered vector array (@kind elemW arrLen arrReg elemIdx destVec@).
      LoadVecArrayElem !VecRepKind !Int !Int !MemIndex !VecElemIndex !MemIndex
    | -- | Store an unboxed element vector into a lowered vector array variable (@kind elemW arrLen arrReg elemIdx srcVec@).
      StoreVecArrayElem !VecRepKind !Int !Int !MemIndex !VecElemIndex !MemIndex
    | -- | Read @'last_value@ of a tracked lowered vector-array signal (@kind elemW arrLen sig dest@).
      LoadLastValueVecArray !VecRepKind !Int !Int !MemIndex !MemIndex
    | -- | Read @'driving_value@ of a lowered vector-array signal (@kind elemW arrLen sig dest@).
      LoadDrivingValueVecArray !VecRepKind !Int !Int !MemIndex !MemIndex
    deriving (Show, Eq, Ord)

-- | Check whether an IR instruction crosses the host boundary
-- (@assert@, @report@, @std.textio@, @std.env@, @std.reflection@, or @VHPIDIRECT@).
isHostCallInstr :: Instr -> Bool
isHostCallInstr (Assert{}) = True
isHostCallInstr (Report{}) = True
isHostCallInstr (Call (NativeIntrinsic (IntrinTextio _)) _ _) = True
isHostCallInstr (Call (NativeIntrinsic (IntrinEnv _)) _ _) = True
isHostCallInstr (Call (NativeIntrinsic (IntrinReflection _)) _ _) = True
isHostCallInstr (Call (NativeIntrinsic (IntrinForeign _)) _ _) = True
isHostCallInstr _ = False

-- | Element representation for unboxed contiguous-@Word64@ vectors.
data VecRepKind
    = -- | 2-state bit vector (1 bit/element, 64 elements per @Word64@).
      VecBit
    | -- | 9-state IEEE 1164 logic vector (4-bit nibble/element, 16 elements per @Word64@).
      VecLogic
    deriving (Eq, Ord, Show)

-- | Static or dynamic slice bounds for lowered vector slice operations.
data VecSliceBounds
    = -- | Folded constant slice: @(lowOffset, sliceLen, reversed)@.
      SliceConst !Int !Int !Bool
    | -- | Dynamic slice bounds: @(startReg, endReg, baseReg, arrDownto, sliceDownto)@.
      SliceDyn !MemIndex !MemIndex !MemIndex !Bool !Bool
    deriving (Eq, Ord, Show)

-- | Static or dynamic element index for lowered vector element access.
data VecElemIndex
    = -- | Folded constant 0-based leftmost offset.
      ElemConst !Int
    | -- | Dynamic element index: @(idxReg, baseReg, arrDownto)@.
      ElemDyn !MemIndex !MemIndex !Bool
    deriving (Eq, Ord, Show)

-- | Value type stored in the Memory Pool.
data Value
    = -- | Integer value.
      VInt !Int
    | -- | Boolean value.
      VBool !Bool
    | -- | Real (floating-point) value.
      VReal !Double
    | -- | Enumeration value.
      VEnum !Int
    | -- | 2-state Bit value (0 or 1).
      VBit !Word8
    | -- | 9-state IEEE 1164 Logic value.
      VLogic !Logic9
    | -- | Physical time value.
      VTime !Time
    | -- | String value.
      VString !Text
    | -- | Array value.
      VArray ![Value]
    | -- | Record value (0-based field ordinal map).
      VRecordVal !(IM.IntMap Value)
    | -- | Reflection mirror or named static metadata record.
      VMirrorVal !(Map.Map Text Value)
    | -- | Garbage-collected heap reference (@0@ denotes @null@).
      VHeapRef !HeapRef
    | -- | File descriptor handle.
      VFile !Int
    | -- | Protected type internal state.
      VProtectedVal !(Map.Map Text MemIndex)
    | -- | Null value.
      VNull
    | -- | Packed 2-state bit vector using ByteString (0 or 1).
      VBitVector !BS.ByteString
    | -- | Packed 9-state logic vector using ByteString.
      VLogicVector !BS.ByteString
    deriving (Show, Eq, Ord)

toLogicVector :: [Value] -> Value
toLogicVector = VLogicVector . BS.pack . map toByte
    where
        toByte (VLogic l) = logic9ToWord8 l
        toByte (VBit b) = if b == 1 then 3 else 2
        toByte (VEnum i) = fromIntegral i
        toByte (VBool True) = 3
        toByte (VBool False) = 2
        toByte (VInt i) = fromIntegral i
        toByte VNull = 255
        toByte (VLogicVector bs)
            | Just (w, _) <- BS.uncons bs = w
            | otherwise = 0
        toByte (VBitVector bs)
            | Just (w, _) <- BS.uncons bs = if w == 1 then 3 else 2
            | otherwise = 0
        toByte _ = 0

fromLogicVector :: Value -> [Value]
fromLogicVector (VLogicVector bs) = map (VEnum . fromIntegral) (BS.unpack bs)
fromLogicVector (VBitVector bs) = map (\b -> VEnum (if b == 1 then 3 else 2)) (BS.unpack bs)
fromLogicVector (VArray items) = items
fromLogicVector v = [v]

toBitVector :: [Value] -> Value
toBitVector = VBitVector . BS.pack . map toByte
    where
        toByte (VBit b) = b
        toByte (VLogic l) = if l == L_1 || l == L_H then 1 else 0
        toByte (VBool True) = 1
        toByte (VBool False) = 0
        toByte (VInt i) = fromIntegral i
        toByte (VEnum i) = if i == 3 || i == 1 then 1 else 0
        toByte (VBitVector bs)
            | Just (w, _) <- BS.uncons bs = w
            | otherwise = 0
        toByte (VLogicVector bs)
            | Just (w, _) <- BS.uncons bs = if w == 3 || w == 7 then 1 else 0
            | otherwise = 0
        toByte _ = 0

fromBitVector :: Value -> [Value]
fromBitVector (VBitVector bs) = map (VBit . fromIntegral) (BS.unpack bs)
fromBitVector (VLogicVector bs) =
    map (\w -> VBit (if w == 3 || w == 7 then 1 else 0)) (BS.unpack bs)
fromBitVector (VArray items) = items
fromBitVector v = [v]

-- | Adds two values.
addValues :: Value -> Value -> Value
addValues (VInt a) (VInt b) = VInt (a + b)
addValues (VReal a) (VReal b) = VReal (a + b)
addValues (VTime a) (VTime b) = VTime (a + b)
addValues (VEnum a) (VInt b) = VInt (fromIntegral a + b)
addValues (VInt a) (VEnum b) = VInt (a + fromIntegral b)
addValues (VEnum a) (VEnum b) = VInt (fromIntegral a + fromIntegral b)
addValues x y = error $ "Invalid types for Add: " ++ show x ++ " and " ++ show y

-- | Subtracts two values.
subValues :: Value -> Value -> Value
subValues (VInt a) (VInt b) = VInt (a - b)
subValues (VReal a) (VReal b) = VReal (a - b)
subValues (VTime a) (VTime b) = VTime (a - b)
subValues (VEnum a) (VInt b) = VInt (fromIntegral a - b)
subValues (VInt a) (VEnum b) = VInt (a - fromIntegral b)
subValues (VEnum a) (VEnum b) = VInt (fromIntegral a - fromIntegral b)
subValues x y = error $ "Invalid types for Sub: " ++ show x ++ " and " ++ show y

-- | Multiplies two values.
mulValues :: Value -> Value -> Value
mulValues (VInt a) (VInt b) = VInt (a * b)
mulValues (VReal a) (VReal b) = VReal (a * b)
mulValues (VTime a) (VInt b) = VTime (a * b)
mulValues (VInt a) (VTime b) = VTime (a * b)
mulValues (VTime a) (VReal b) = VTime (round (fromIntegral a * b))
mulValues (VReal a) (VTime b) = VTime (round (a * fromIntegral b))
mulValues x y = error $ "Invalid types for Mul: " ++ show x ++ " and " ++ show y

-- | Divides two values.
divValues :: Value -> Value -> Value
divValues (VInt a) (VInt b) = VInt (a `div` b)
divValues (VReal a) (VReal b) = VReal (a / b)
divValues (VTime a) (VInt b) = VTime (a `div` b)
divValues (VTime a) (VTime b) = VInt (a `div` b)
divValues (VTime a) (VReal b) = VTime (round (fromIntegral a / b))
divValues x y = error $ "Invalid types for Div: " ++ show x ++ " and " ++ show y

-- | Computes modulo of two values.
modValues :: Value -> Value -> Value
modValues (VInt a) (VInt b) = VInt (a `mod` b)
modValues (VTime a) (VTime b) = VTime (a `mod` b)
modValues (VReal a) (VReal b) = VReal (a - b * fromIntegral (floor (a / b) :: Int))
modValues x y = error $ "Invalid types for Mod: " ++ show x ++ " and " ++ show y

-- | Computes remainder of two values.
remValues :: Value -> Value -> Value
remValues (VInt a) (VInt b) = VInt (a `rem` b)
remValues (VTime a) (VTime b) = VTime (a `rem` b)
remValues _ _ = error "Invalid types for Rem"

-- | Computes power of two values.
powValues :: Value -> Value -> Value
powValues (VInt a) (VInt b) = VInt (a ^ b)
powValues (VReal a) (VReal b) = VReal (a ** b)
powValues (VReal a) (VInt b) = VReal (a ^ b)
powValues _ _ = error "Invalid types for Pow"

-- | Convert a scalar value to a std_logic Word8 representation.
toLogicByte :: Value -> Word8
toLogicByte (VLogic l) = logic9ToWord8 l
toLogicByte (VEnum e) = fromIntegral e
toLogicByte (VBit bitVal) = if bitVal == 1 then 3 else 2
toLogicByte (VInt i) = if i /= 0 then 3 else 2
toLogicByte (VBool b) = if b then 3 else 2
toLogicByte _ = 2

-- | Convert a scalar value to a std_logic Word8 representation (IEEE-1164 enum index: 0..8).
toLogicWord8 :: Value -> Maybe Word8
toLogicWord8 (VLogic l) = Just (logic9ToWord8 l)
toLogicWord8 (VEnum e) = Just (fromIntegral e)
toLogicWord8 (VBit b) = Just (if b == 1 then 3 else 2)
toLogicWord8 (VInt i) = Just (if i /= 0 then 3 else 2)
toLogicWord8 (VBool b) = Just (if b then 3 else 2)
toLogicWord8 _ = Nothing

-- | Convert a scalar value to a bit Word8 representation (0 or 1).
toBitWord8 :: Value -> Maybe Word8
toBitWord8 (VBit b) = Just b
toBitWord8 (VEnum e) = Just (fromIntegral e)
toBitWord8 (VInt i) = Just (if i /= 0 then 1 else 0)
toBitWord8 (VBool b) = Just (if b then 1 else 0)
toBitWord8 (VLogic l) = Just (if l == L_1 || l == L_H then 1 else 0)
toBitWord8 _ = Nothing

-- | Concatenate two values in a logic vector context.
concatLogicVecVal :: Value -> Value -> Value
concatLogicVecVal (VLogicVector bs1) (VLogicVector bs2) = VLogicVector (BS.append bs1 bs2)
concatLogicVecVal (VLogicVector bs1) v2 | Just w <- toLogicWord8 v2 = VLogicVector (BS.snoc bs1 w)
concatLogicVecVal v1 (VLogicVector bs2) | Just w <- toLogicWord8 v1 = VLogicVector (BS.cons w bs2)
concatLogicVecVal v1 v2
    | Just w1 <- toLogicWord8 v1, Just w2 <- toLogicWord8 v2 = VLogicVector (BS.pack [w1, w2])
    | otherwise = concatValues v1 v2

-- | Concatenate two values in a bit vector context.
concatBitVecVal :: Value -> Value -> Value
concatBitVecVal (VBitVector bs1) (VBitVector bs2) = VBitVector (BS.append bs1 bs2)
concatBitVecVal (VBitVector bs1) v2 | Just b <- toBitWord8 v2 = VBitVector (BS.snoc bs1 b)
concatBitVecVal v1 (VBitVector bs2) | Just b <- toBitWord8 v1 = VBitVector (BS.cons b bs2)
concatBitVecVal v1 v2
    | Just b1 <- toBitWord8 v1, Just b2 <- toBitWord8 v2 = VBitVector (BS.pack [b1, b2])
    | otherwise = concatValues v1 v2

-- | Concatenates two array/string values.
concatValues :: Value -> Value -> Value
concatValues (VString s1) (VString s2) = VString (s1 <> s2)
concatValues (VString s) (VArray items)
    | Just cs <- mapM charValOf items = VString (s <> T.pack cs)
    | otherwise = VArray (map (VEnum . fromEnum) (T.unpack s) ++ items)
concatValues (VArray items) (VString s)
    | Just cs <- mapM charValOf items = VString (T.pack cs <> s)
    | otherwise = VArray (items ++ map (VEnum . fromEnum) (T.unpack s))
concatValues (VString s) b
    | Just c <- charValOf b = VString (T.snoc s c)
    | otherwise = VArray [VString s, b]
concatValues a (VString s)
    | Just c <- charValOf a = VString (T.cons c s)
    | otherwise = VArray [a, VString s]
concatValues (VBitVector a) (VBitVector b) = VBitVector (BS.append a b)
concatValues (VBitVector a) (VBit b) = VBitVector (BS.snoc a b)
concatValues (VBit a) (VBitVector b) = VBitVector (BS.cons a b)
concatValues (VBit a) (VBit b) = VBitVector (BS.pack [a, b])
concatValues (VLogicVector a) (VBitVector b) =
    VLogicVector (BS.append a (BS.map (\x -> if x == 1 then 3 else 2) b))
concatValues (VBitVector a) (VLogicVector b) =
    VLogicVector (BS.append (BS.map (\x -> if x == 1 then 3 else 2) a) b)
concatValues (VLogicVector a) (VLogicVector b) = VLogicVector (BS.append a b)
concatValues (VLogicVector a) (VLogic l) = VLogicVector (BS.snoc a (logic9ToWord8 l))
concatValues (VLogic l) (VLogicVector b) = VLogicVector (BS.cons (logic9ToWord8 l) b)
concatValues (VLogic l1) (VLogic l2) = VLogicVector (BS.pack [logic9ToWord8 l1, logic9ToWord8 l2])
concatValues (VLogicVector a) (VArray b)
    | all isLogicElemVal b = VLogicVector (BS.append a (BS.pack (map toLogicByte b)))
    | otherwise = VArray (logicVecToCharEnums a ++ b)
concatValues (VArray a) (VLogicVector b)
    | all isLogicElemVal a = VLogicVector (BS.append (BS.pack (map toLogicByte a)) b)
    | otherwise = VArray (a ++ logicVecToCharEnums b)
concatValues (VLogicVector a) b =
    case b of
        VBit bitVal -> VLogicVector (BS.snoc a (if bitVal == 1 then 3 else 2))
        VEnum i
            | i >= 0 && i <= 8 -> VLogicVector (BS.snoc a (fromIntegral i))
            | otherwise -> VArray (logicVecToCharEnums a ++ [b])
        VBool val -> VLogicVector (BS.snoc a (if val then 3 else 2))
        VInt i -> VLogicVector (BS.snoc a (if i /= 0 then 3 else 2))
        _ -> VArray (fromLogicVector (VLogicVector a) ++ [b])
concatValues a (VLogicVector b) =
    case a of
        VBit bitVal -> VLogicVector (BS.cons (if bitVal == 1 then 3 else 2) b)
        VEnum i
            | i >= 0 && i <= 8 -> VLogicVector (BS.cons (fromIntegral i) b)
            | otherwise -> VArray (a : logicVecToCharEnums b)
        VBool val -> VLogicVector (BS.cons (if val then 3 else 2) b)
        VInt i -> VLogicVector (BS.cons (if i /= 0 then 3 else 2) b)
        _ -> VArray (a : fromLogicVector (VLogicVector b))
concatValues (VLogic l) b =
    case b of
        VEnum i -> VLogicVector (BS.pack [logic9ToWord8 l, fromIntegral i])
        VBit bitVal -> VLogicVector (BS.pack [logic9ToWord8 l, if bitVal == 1 then 3 else 2])
        VBool val -> VLogicVector (BS.pack [logic9ToWord8 l, if val then 3 else 2])
        VInt i -> VLogicVector (BS.pack [logic9ToWord8 l, if i /= 0 then 3 else 2])
        _ -> VArray [VLogic l, b]
concatValues a (VLogic l) =
    case a of
        VEnum i -> VLogicVector (BS.pack [fromIntegral i, logic9ToWord8 l])
        VBit bitVal -> VLogicVector (BS.pack [if bitVal == 1 then 3 else 2, logic9ToWord8 l])
        VBool val -> VLogicVector (BS.pack [if val then 3 else 2, logic9ToWord8 l])
        VInt i -> VLogicVector (BS.pack [if i /= 0 then 3 else 2, logic9ToWord8 l])
        _ -> VArray [a, VLogic l]
concatValues (VArray a) (VArray b) = VArray (a ++ b)
concatValues (VArray a) b = VArray (a ++ [b])
concatValues a (VArray b) = VArray (a : b)
concatValues a b = VArray [a, b]

-- | Extract a character when a Value represents a char enum or ASCII code.
charValOf :: Value -> Maybe Char
charValOf (VEnum i) = Just (toEnum i)
charValOf (VInt i) = Just (toEnum (fromIntegral i))
charValOf _ = Nothing

-- | True when a value represents a logic/bit/small-enum element rather than ASCII text.
isLogicElemVal :: Value -> Bool
isLogicElemVal (VLogic _) = True
isLogicElemVal (VBit _) = True
isLogicElemVal (VEnum i) = i >= 0 && i <= 8
isLogicElemVal _ = False

-- | Convert a packed 'VLogicVector' byte string to character enum values.
logicVecToCharEnums :: BS.ByteString -> [Value]
logicVecToCharEnums = map (VEnum . fromEnum . logic9ToChar . word8ToLogic9) . BS.unpack

-- | Computes absolute value.
absValue :: Value -> Value
absValue (VInt a) = VInt (abs a)
absValue (VReal a) = VReal (abs a)
absValue _ = error "Invalid types for Abs"

-- | Computes negation value.
negValue :: Value -> Value
negValue (VInt a) = VInt (-a)
negValue (VReal a) = VReal (-a)
negValue _ = error "Invalid types for Neg"

-- | Logical shift left for ByteString
bsSll :: Word8 -> BS.ByteString -> Int -> BS.ByteString
bsSll fill bs b
    | BS.null bs = bs
    | b >= BS.length bs = BS.replicate (BS.length bs) fill
    | b >= 0 = BS.append (BS.drop b bs) (BS.replicate b fill)
    | otherwise = bsSrl fill bs (-b)

-- | Logical shift right for ByteString
bsSrl :: Word8 -> BS.ByteString -> Int -> BS.ByteString
bsSrl fill bs b
    | BS.null bs = bs
    | b >= BS.length bs = BS.replicate (BS.length bs) fill
    | b >= 0 = BS.append (BS.replicate b fill) (BS.take (BS.length bs - b) bs)
    | otherwise = bsSll fill bs (-b)

-- | Arithmetic shift left for ByteString
bsSla :: BS.ByteString -> Int -> BS.ByteString
bsSla bs b
    | Just (_, fill) <- BS.unsnoc bs = if b >= 0 then bsSll fill bs b else bsSra bs (-b)
    | otherwise = bs

-- | Arithmetic shift right for ByteString
bsSra :: BS.ByteString -> Int -> BS.ByteString
bsSra bs b
    | Just (fill, _) <- BS.uncons bs = if b >= 0 then bsSrl fill bs b else bsSla bs (-b)
    | otherwise = bs

-- | Rotate left for ByteString
bsRol :: BS.ByteString -> Int -> BS.ByteString
bsRol bs b
    | BS.null bs = bs
    | otherwise = BS.append (BS.drop n bs) (BS.take n bs)
    where
        len = BS.length bs
        n = b `mod` len

-- | Rotate right for ByteString
bsRor :: BS.ByteString -> Int -> BS.ByteString
bsRor bs b
    | BS.null bs = bs
    | otherwise = BS.append (BS.drop splitPoint bs) (BS.take splitPoint bs)
    where
        len = BS.length bs
        n = b `mod` len
        splitPoint = len - n

-- | Logical shift left.
shiftLeftLogical :: Value -> Value -> Value
shiftLeftLogical (VInt a) (VInt b) = VInt (a * (2 ^ b))
shiftLeftLogical (VBitVector bs) (VInt b) = VBitVector (bsSll 0 bs (fromIntegral b))
shiftLeftLogical (VLogicVector bs) (VInt b) = VLogicVector (bsSll 2 bs (fromIntegral b))
shiftLeftLogical (VArray arr) (VInt b) = VArray (drop b arr ++ replicate b (VEnum 0))
shiftLeftLogical _ _ = error "Invalid types for Sll"

-- | Logical shift right.
shiftRightLogical :: Value -> Value -> Value
shiftRightLogical (VInt a) (VInt b) = VInt (a `div` (2 ^ b))
shiftRightLogical (VBitVector bs) (VInt b) = VBitVector (bsSrl 0 bs (fromIntegral b))
shiftRightLogical (VLogicVector bs) (VInt b) = VLogicVector (bsSrl 2 bs (fromIntegral b))
shiftRightLogical (VArray arr) (VInt b) =
    VArray (replicate b (VEnum 0) ++ take (length arr - b) arr)
shiftRightLogical _ _ = error "Invalid types for Srl"

-- | Arithmetic shift left.
shiftLeftArithmetic :: Value -> Value -> Value
shiftLeftArithmetic (VInt a) (VInt b) = VInt (a * (2 ^ b))
shiftLeftArithmetic (VBitVector bs) (VInt b) = VBitVector (bsSla bs (fromIntegral b))
shiftLeftArithmetic (VLogicVector bs) (VInt b) = VLogicVector (bsSla bs (fromIntegral b))
shiftLeftArithmetic (VArray arr) (VInt b)
    | lastBit : _ <- reverse arr = VArray (drop b arr ++ replicate b lastBit)
    | otherwise = VArray []
shiftLeftArithmetic _ _ = error "Invalid types for Sla"

-- | Arithmetic shift right.
shiftRightArithmetic :: Value -> Value -> Value
shiftRightArithmetic (VInt a) (VInt b) = VInt (a `div` (2 ^ b))
shiftRightArithmetic (VBitVector bs) (VInt b) = VBitVector (bsSra bs (fromIntegral b))
shiftRightArithmetic (VLogicVector bs) (VInt b) = VLogicVector (bsSra bs (fromIntegral b))
shiftRightArithmetic (VArray []) (VInt _) = VArray []
shiftRightArithmetic (VArray arr@(x : _)) (VInt b) =
    VArray (replicate b x ++ take (length arr - b) arr)
shiftRightArithmetic _ _ = error "Invalid types for Sra"

-- | Rotate left.
rotateLeft :: Value -> Value -> Value
rotateLeft (VInt a) (VInt _) = VInt a
rotateLeft (VBitVector bs) (VInt b) = VBitVector (bsRol bs (fromIntegral b))
rotateLeft (VLogicVector bs) (VInt b) = VLogicVector (bsRol bs (fromIntegral b))
rotateLeft (VArray []) (VInt _) = VArray []
rotateLeft (VArray arr) (VInt b) = VArray (drop n arr ++ take n arr)
    where
        n = b `mod` length arr
rotateLeft _ _ = error "Invalid types for Rol"

-- | Rotate right.
rotateRight :: Value -> Value -> Value
rotateRight (VInt a) (VInt _) = VInt a
rotateRight (VBitVector bs) (VInt b) = VBitVector (bsRor bs (fromIntegral b))
rotateRight (VLogicVector bs) (VInt b) = VLogicVector (bsRor bs (fromIntegral b))
rotateRight (VArray []) (VInt _) = VArray []
rotateRight (VArray arr) (VInt b) = VArray (drop splitPoint arr ++ take splitPoint arr)
    where
        n = b `mod` length arr
        splitPoint = length arr - n
rotateRight _ _ = error "Invalid types for Ror"

-- | Check if enum representation is standard true.
-- | Check if enum representation is standard true.
isTrueEnum :: Int -> Bool
isTrueEnum 1 = True
isTrueEnum 3 = True
isTrueEnum 7 = True
isTrueEnum _ = False

-- | Map enum value to true.
trueEnum :: Int -> Int
trueEnum x
    | x >= 2 = 3
    | otherwise = 1

-- | Map enum value to false.
falseEnum :: Int -> Int
falseEnum x
    | x >= 2 = 2
    | otherwise = 0

-- | IEEE 1164 std_logic operations (0='U', 1='X', 2='0', 3='1', 4='Z', 5='W', 6='L', 7='H', 8='-')
-- and 2-state bit operations (0='0', 1='1')
andEnumVal :: Int -> Int -> Int
andEnumVal a b
    | (a == 0 || a == 1) && (b == 0 || b == 1) = if a == 1 && b == 1 then 1 else 0
    | a == 2 || a == 6 || b == 2 || b == 6 = 2
    | a == 0 || b == 0 = 0
    | (a == 3 || a == 7) && (b == 3 || b == 7) = 3
    | a == 1 && b == 1 = 1
    | a == 0 && b == 1 = 0
    | a == 1 && b == 0 = 0
    | otherwise = 1

orEnumVal :: Int -> Int -> Int
orEnumVal a b
    | (a == 0 || a == 1) && (b == 0 || b == 1) = if a == 1 || b == 1 then 1 else 0
    | a == 3 || a == 7 || b == 3 || b == 7 = 3
    | a == 0 || b == 0 = 0
    | (a == 2 || a == 6) && (b == 2 || b == 6) = 2
    | a == 1 || b == 1 = 1
    | otherwise = 1

xorEnumVal :: Int -> Int -> Int
xorEnumVal a b
    | (a == 0 || a == 1) && (b == 0 || b == 1) = if a /= b then 1 else 0
    | a == 0 || b == 0 = 0
    | (is0 a && is0 b) || (is1 a && is1 b) = 2
    | (is0 a && is1 b) || (is1 a && is0 b) = 3
    | otherwise = 1
    where
        is0 x = x == 2 || x == 6
        is1 x = x == 3 || x == 7

notEnumVal :: Int -> Int
notEnumVal x
    | isTrueEnum x = falseEnum x
    | otherwise = trueEnum x

-- | Generalized logical binary operator on VM values.
evalLogicVal :: (Int -> Int -> Int) -> (Bool -> Bool -> Bool) -> Value -> Value -> Value
evalLogicVal enumOp boolOp = go
    where
        go (VBool a) (VBool b) = VBool (boolOp a b)
        go (VEnum a) (VEnum b) = VEnum (enumOp a b)
        go (VBool True) (VEnum b) = VEnum (enumOp 3 b)
        go (VBool False) (VEnum b) = VEnum (enumOp 2 b)
        go (VEnum a) (VBool True) = VEnum (enumOp a 3)
        go (VEnum a) (VBool False) = VEnum (enumOp a 2)
        go (VInt a) (VInt b)
            | boolOp (a /= 0) (b /= 0) = VInt 1
            | otherwise = VInt 0
        go (VInt a) (VBool b) = go (VBool (a /= 0)) (VBool b)
        go (VBool a) (VInt b) = go (VBool a) (VBool (b /= 0))
        go (VInt a) (VEnum b) = go (VEnum (if a /= 0 then 3 else 2)) (VEnum b)
        go (VEnum a) (VInt b) = go (VEnum a) (VEnum (if b /= 0 then 3 else 2))
        go (VLogicVector a) (VLogicVector b) =
            VLogicVector
                ( BS.pack
                    ( BS.zipWith
                        (\x y -> fromIntegral (enumOp (fromIntegral x) (fromIntegral y)))
                        a
                        b
                    )
                )
        go (VLogicVector a) b =
            VLogicVector
                ( BS.map
                    ( \x -> case go (VEnum (fromIntegral x)) b of
                        VEnum res -> fromIntegral res
                        _ -> x
                    )
                    a
                )
        go a (VLogicVector b) =
            VLogicVector
                ( BS.map
                    ( \y -> case go a (VEnum (fromIntegral y)) of
                        VEnum res -> fromIntegral res
                        _ -> y
                    )
                    b
                )
        go (VArray a) (VArray b) = VArray (zipWith go a b)
        go (VArray a) b = VArray (map (\x -> go x b) a)
        go a (VArray b) = VArray (map (\y -> go a y) b)
        go VNull b = go (VEnum 0) b
        go a VNull = go a (VEnum 0)
        go _ _ = VEnum 0

-- | Logical AND on VM values.
andValues :: Value -> Value -> Value
andValues = evalLogicVal andEnumVal (&&)

-- | Logical OR on VM values.
orValues :: Value -> Value -> Value
orValues = evalLogicVal orEnumVal (||)

-- | Logical XOR on VM values.
xorValues :: Value -> Value -> Value
xorValues = evalLogicVal xorEnumVal (/=)

{-# INLINE byteReduce #-}
byteReduce :: (Value -> Value -> Value) -> BS.ByteString -> Value
byteReduce op bs = VLogic (word8ToLogic9 (BS.foldl1 step bs))
    where
        step x y = case op (VEnum (fromIntegral x)) (VEnum (fromIntegral y)) of
            VEnum r -> fromIntegral r
            VLogic l -> logic9ToWord8 l
            _ -> x

-- | Array reduction AND.
reduceAndValue :: Value -> Value
reduceAndValue (VArray []) = VBool True
reduceAndValue (VArray arr) = foldl1 andValues arr
reduceAndValue (VLogicVector bs)
    | BS.null bs = VLogic L_1
    | otherwise = byteReduce andValues bs
reduceAndValue VNull = VEnum 0
reduceAndValue _ = VEnum 0

-- | Array reduction OR.
reduceOrValue :: Value -> Value
reduceOrValue (VArray []) = VBool False
reduceOrValue (VArray arr) = foldl1 orValues arr
reduceOrValue (VLogicVector bs)
    | BS.null bs = VLogic L_0
    | otherwise = byteReduce orValues bs
reduceOrValue VNull = VEnum 0
reduceOrValue _ = VEnum 0

-- | Array reduction XOR.
reduceXorValue :: Value -> Value
reduceXorValue (VArray []) = VBool False
reduceXorValue (VArray arr) = foldl1 xorValues arr
reduceXorValue (VLogicVector bs)
    | BS.null bs = VLogic L_0
    | otherwise = byteReduce xorValues bs
reduceXorValue VNull = VEnum 0
reduceXorValue _ = VEnum 0

-- | Logical NOT.
notValue :: Value -> Value
notValue (VBool a) = VBool (not a)
notValue (VEnum a) = VEnum (notEnumVal a)
notValue (VLogic l) = VLogic (notLogic9 l)
notValue (VBit b) = VBit (if b == 1 then 0 else 1)
notValue (VInt a)
    | a == 0 = VInt 1
    | otherwise = VInt 0
notValue (VLogicVector bs) =
    VLogicVector (BS.map (\x -> fromIntegral (notEnumVal (fromIntegral x))) bs)
notValue (VBitVector bs) = VBitVector (BS.map (\x -> if x == 1 then 0 else 1) bs)
notValue (VArray arr) = VArray (map notValue arr)
notValue (VRecordVal m) = VRecordVal (IM.map notValue m)
notValue (VMirrorVal m) = VMirrorVal (Map.map notValue m)
notValue VNull = VEnum 0
notValue _ = VEnum 0

-- | Condition evaluation.
conditionValue :: Value -> Value
conditionValue (VBool a) = VBool a
conditionValue (VEnum a) = VBool (isTrueEnum a)
conditionValue (VLogic l) = VBool (conditionLogic9 l)
conditionValue (VBit b) = VBool (b == 1)
conditionValue (VInt a) = VBool (a /= 0)
conditionValue VNull = VBool False
conditionValue _ = VBool False

-- | Compare two element lists lexicographically (VHDL LRM §9.2.3).
lexCmpValues :: [Value] -> [Value] -> Ordering
lexCmpValues [] [] = EQ
lexCmpValues [] (_ : _) = LT
lexCmpValues (_ : _) [] = GT
lexCmpValues (x : xs) (y : ys) = case scalarOrd x y of
    EQ -> lexCmpValues xs ys
    ord -> ord
  where
    scalarOrd (VInt a) (VInt b) = compare a b
    scalarOrd (VReal a) (VReal b) = compare a b
    scalarOrd (VTime a) (VTime b) = compare a b
    scalarOrd (VEnum a) (VEnum b) = compare a b
    scalarOrd (VBool a) (VBool b) = compare a b
    scalarOrd (VBit a) (VBit b) = compare a b
    scalarOrd (VLogic a) (VLogic b) = compare a b
    scalarOrd a b = compareValues a b

-- | Extract a string or array value as a list of element values for ordering.
asOrdElems :: Value -> Maybe [Value]
asOrdElems (VArray xs) = Just xs
asOrdElems (VString t) = Just [VEnum (fromEnum c) | c <- T.unpack t]
asOrdElems _ = Nothing

-- | Less than comparison.
ltValues :: Value -> Value -> Value
ltValues (VInt a) (VInt b) = VBool (a < b)
ltValues (VReal a) (VReal b) = VBool (a < b)
ltValues (VTime a) (VTime b) = VBool (a < b)
ltValues (VEnum a) (VEnum b) = VBool (a < b)
ltValues (VBool a) (VBool b) = VBool (a < b)
ltValues (VBool a) (VEnum b) = VBool (not a && isTrueEnum b)
ltValues (VEnum a) (VBool b) = VBool (not (isTrueEnum a) && b)
ltValues (VBitVector a) (VBitVector b) = VBool (compare a b == LT)
ltValues (VLogicVector a) (VLogicVector b) = VBool (compare a b == LT)
ltValues VNull b = ltValues (VEnum 0) b
ltValues a VNull = ltValues a (VEnum 0)
ltValues a b
    | Just xs <- asOrdElems a
    , Just ys <- asOrdElems b =
        VBool (lexCmpValues xs ys == LT)
    | otherwise = error $ "Invalid types for Lt: " ++ show a ++ " vs " ++ show b

-- | Less than or equal comparison.
lteValues :: Value -> Value -> Value
lteValues (VInt a) (VInt b) = VBool (a <= b)
lteValues (VReal a) (VReal b) = VBool (a <= b)
lteValues (VTime a) (VTime b) = VBool (a <= b)
lteValues (VEnum a) (VEnum b) = VBool (a <= b)
lteValues (VBool a) (VBool b) = VBool (a <= b)
lteValues (VBool a) (VEnum b) = VBool (not a || isTrueEnum b)
lteValues (VEnum a) (VBool b) = VBool (not (isTrueEnum a) || b)
lteValues (VBitVector a) (VBitVector b) = VBool (compare a b /= GT)
lteValues (VLogicVector a) (VLogicVector b) = VBool (compare a b /= GT)
lteValues VNull b = lteValues (VEnum 0) b
lteValues a VNull = lteValues a (VEnum 0)
lteValues a b
    | Just xs <- asOrdElems a
    , Just ys <- asOrdElems b =
        VBool (lexCmpValues xs ys /= GT)
    | otherwise = error $ "Invalid types for Lte: " ++ show a ++ " vs " ++ show b

-- | Greater than comparison.
gtValues :: Value -> Value -> Value
gtValues (VInt a) (VInt b) = VBool (a > b)
gtValues (VReal a) (VReal b) = VBool (a > b)
gtValues (VTime a) (VTime b) = VBool (a > b)
gtValues (VEnum a) (VEnum b) = VBool (a > b)
gtValues (VBool a) (VBool b) = VBool (a > b)
gtValues (VBool a) (VEnum b) = VBool (a && not (isTrueEnum b))
gtValues (VEnum a) (VBool b) = VBool (isTrueEnum a && not b)
gtValues (VBitVector a) (VBitVector b) = VBool (compare a b == GT)
gtValues (VLogicVector a) (VLogicVector b) = VBool (compare a b == GT)
gtValues VNull b = gtValues (VEnum 0) b
gtValues a VNull = gtValues a (VEnum 0)
gtValues a b
    | Just xs <- asOrdElems a
    , Just ys <- asOrdElems b =
        VBool (lexCmpValues xs ys == GT)
    | otherwise = error $ "Invalid types for Gt: " ++ show a ++ " vs " ++ show b

-- | Greater than or equal comparison.
gteValues :: Value -> Value -> Value
gteValues (VInt a) (VInt b) = VBool (a >= b)
gteValues (VReal a) (VReal b) = VBool (a >= b)
gteValues (VTime a) (VTime b) = VBool (a >= b)
gteValues (VEnum a) (VEnum b) = VBool (a >= b)
gteValues (VBool a) (VBool b) = VBool (a >= b)
gteValues (VBool a) (VEnum b) = VBool (a || not (isTrueEnum b))
gteValues (VEnum a) (VBool b) = VBool (isTrueEnum a || not b)
gteValues (VBitVector a) (VBitVector b) = VBool (compare a b /= LT)
gteValues (VLogicVector a) (VLogicVector b) = VBool (compare a b /= LT)
gteValues VNull b = gteValues (VEnum 0) b
gteValues a VNull = gteValues a (VEnum 0)
gteValues a b
    | Just xs <- asOrdElems a
    , Just ys <- asOrdElems b =
        VBool (lexCmpValues xs ys /= LT)
    | otherwise = error $ "Invalid types for Gte: " ++ show a ++ " vs " ++ show b

-- | Map ASCII character code to std_logic enum index if applicable.
charToLogicEnum :: Int -> Int
charToLogicEnum 48 = 2 -- '0'
charToLogicEnum 49 = 3 -- '1'
charToLogicEnum 85 = 0 -- 'U'
charToLogicEnum 117 = 0 -- 'u'
charToLogicEnum 88 = 1 -- 'X'
charToLogicEnum 120 = 1 -- 'x'
charToLogicEnum 90 = 4 -- 'Z'
charToLogicEnum 122 = 4 -- 'z'
charToLogicEnum 87 = 5 -- 'W'
charToLogicEnum 119 = 5 -- 'w'
charToLogicEnum 76 = 6 -- 'L'
charToLogicEnum 108 = 6 -- 'l'
charToLogicEnum 72 = 7 -- 'H'
charToLogicEnum 104 = 7 -- 'h'
charToLogicEnum 45 = 8 -- '-'
charToLogicEnum x = x

-- | Format a 4-bit nibble (@0..15@) as an uppercase hexadecimal character,
-- returning @'X'@ when out of range.
hexNibbleChar :: Int -> Char
hexNibbleChar n
    | n >= 0 && n < 16 = case drop n "0123456789ABCDEF" of
        (c : _) -> c
        [] -> 'X'
    | otherwise = 'X'

-- | Normalise a Value for equality comparison:
-- VString and VArray-of-char-enums should compare equal when they represent the same string.
normaliseForEq :: Value -> Value
normaliseForEq (VString t) = VArray (map (VEnum . fromEnum) (T.unpack t))
normaliseForEq (VLogicVector bs) = VArray (map (VEnum . fromIntegral) (BS.unpack bs))
normaliseForEq (VBitVector bs) = VArray (map (VEnum . fromIntegral) (BS.unpack bs))
normaliseForEq (VLogic l) = VEnum (fromEnum l)
normaliseForEq (VBit b) = VEnum (fromIntegral b)
normaliseForEq v = v

{-# INLINE eqLogicVectorAndArray #-}
eqLogicVectorAndArray :: BS.ByteString -> [Value] -> Bool
eqLogicVectorAndArray bs vals
    | BS.length bs /= length vals = False
    | otherwise = go 0 vals
    where
        go !_ [] = True
        go !i (v : vs) =
            let byte = BS.index bs i
                matched = case v of
                    VLogic l -> logic9ToWord8 l == byte
                    VEnum e ->
                        fromIntegral e == byte
                            || (e == 1 && (byte == 3 || byte == 7))
                            || (e == 0 && (byte == 2 || byte == 6))
                    VBit b ->
                        (b == 1 && (byte == 3 || byte == 7)) || (b == 0 && (byte == 2 || byte == 6))
                    VInt n ->
                        (n /= 0 && (byte == 3 || byte == 7)) || (n == 0 && (byte == 2 || byte == 6))
                    _ -> eqValues (VEnum (fromIntegral byte)) v
             in matched && go (i + 1) vs

{-# INLINE eqBitVectorAndArray #-}
eqBitVectorAndArray :: BS.ByteString -> [Value] -> Bool
eqBitVectorAndArray bs vals
    | BS.length bs /= length vals = False
    | otherwise = go 0 vals
    where
        go !_ [] = True
        go !i (v : vs) =
            let byte = BS.index bs i
                matched = case v of
                    VBit b -> b == byte
                    VEnum e ->
                        fromIntegral e == byte || (e == 1 && byte == 1) || (e == 0 && byte == 0)
                    VInt n -> (if n /= 0 then 1 else 0) == byte
                    _ -> eqValues (VBit byte) v
             in matched && go (i + 1) vs

-- | Check equality of two values.
eqValues :: Value -> Value -> Bool
eqValues (VBitVector a) (VBitVector b) = a == b
eqValues (VBitVector a) (VArray b) = eqBitVectorAndArray a b
eqValues (VArray a) (VBitVector b) = eqBitVectorAndArray b a
eqValues (VLogicVector a) (VLogicVector b) = a == b
eqValues (VLogicVector a) (VArray b) = eqLogicVectorAndArray a b
eqValues (VArray a) (VLogicVector b) = eqLogicVectorAndArray b a
eqValues (VLogic a) (VLogic b) = a == b
eqValues (VLogic a) (VEnum b) = fromEnum a == b || fromEnum a == charToLogicEnum b
eqValues (VEnum a) (VLogic b) = a == fromEnum b || charToLogicEnum a == fromEnum b
eqValues (VBit a) (VBit b) = a == b
eqValues (VBit a) (VEnum b) = fromIntegral a == b || (a == 1 && b == 3) || (a == 0 && b == 2)
eqValues (VEnum a) (VBit b) = a == fromIntegral b || (b == 1 && a == 3) || (b == 0 && a == 2)
eqValues (VBit a) (VLogic b) =
    (a == 1 && (b == L_1 || b == L_H)) || (a == 0 && (b == L_0 || b == L_L))
eqValues (VLogic a) (VBit b) =
    (b == 1 && (a == L_1 || a == L_H)) || (b == 0 && (a == L_0 || a == L_L))
eqValues (VBool a) (VEnum b) = a == isTrueEnum b
eqValues (VEnum a) (VBool b) = isTrueEnum a == b
eqValues (VEnum a) (VEnum b) = a == b
eqValues (VArray a) (VArray b) = length a == length b && and (zipWith eqValues a b)
eqValues (VRecordVal a) (VRecordVal b) =
    IM.keys a == IM.keys b && and (zipWith eqValues (IM.elems a) (IM.elems b))
eqValues (VMirrorVal a) (VMirrorVal b) =
    let normA = Map.mapKeys T.toLower a
        normB = Map.mapKeys T.toLower b
     in Map.keys normA == Map.keys normB
            && and (zipWith eqValues (Map.elems normA) (Map.elems normB))
eqValues (VString a) (VString b) = a == b
eqValues (VHeapRef 0) VNull = True
eqValues VNull (VHeapRef 0) = True
eqValues v1 v2 =
    let n1 = normaliseForEq v1
        n2 = normaliseForEq v2
     in if n1 == v1 && n2 == v2
            then v1 == v2
            else eqValues n1 n2

-- | Compare two values.
compareValues :: Value -> Value -> Ordering
compareValues (VBitVector a) (VBitVector b) = compare a b
compareValues (VLogicVector a) (VLogicVector b) = compare a b
compareValues (VLogic a) (VLogic b) = compare a b
compareValues (VLogic a) (VEnum b) = compare (fromEnum a) b
compareValues (VEnum a) (VLogic b) = compare a (fromEnum b)
compareValues (VBit a) (VBit b) = compare a b
compareValues (VBit a) (VEnum b) = compare (fromIntegral a) b
compareValues (VEnum a) (VBit b) = compare a (fromIntegral b)
compareValues (VBool a) (VEnum b) = compare a (isTrueEnum b)
compareValues (VEnum a) (VBool b) = compare (isTrueEnum a) b
compareValues (VArray a) (VArray b) =
    case compare (length a) (length b) of
        EQ -> mconcat (zipWith compareValues a b)
        ord -> ord
compareValues (VRecordVal a) (VRecordVal b) =
    case compare (IM.keys a) (IM.keys b) of
        EQ -> mconcat (zipWith compareValues (IM.elems a) (IM.elems b))
        ord -> ord
compareValues (VMirrorVal a) (VMirrorVal b) =
    let normA = Map.mapKeys T.toLower a
        normB = Map.mapKeys T.toLower b
     in case compare (Map.keys normA) (Map.keys normB) of
            EQ -> mconcat (zipWith compareValues (Map.elems normA) (Map.elems normB))
            ord -> ord
compareValues (VString a) (VString b) = compare a b
compareValues v1 v2 = compare (normaliseForEq v1) (normaliseForEq v2)

-- | Evaluates VHDL-2008 ?= matching operator.
evalMatchEq :: Value -> Value -> Value
evalMatchEq (VBitVector a) (VBitVector b) = VBool (a == b)
evalMatchEq (VLogicVector a) (VLogicVector b) =
    evalMatchEq
        (VArray (fromLogicVector (VLogicVector a)))
        (VArray (fromLogicVector (VLogicVector b)))
evalMatchEq (VLogicVector a) (VArray b) =
    evalMatchEq (VArray (fromLogicVector (VLogicVector a))) (VArray b)
evalMatchEq (VArray a) (VLogicVector b) =
    evalMatchEq (VArray a) (VArray (fromLogicVector (VLogicVector b)))
evalMatchEq (VLogic l1) (VLogic l2) = evalMatchEq (VEnum (fromEnum l1)) (VEnum (fromEnum l2))
evalMatchEq (VLogic l) (VEnum e) = evalMatchEq (VEnum (fromEnum l)) (VEnum e)
evalMatchEq (VEnum e) (VLogic l) = evalMatchEq (VEnum e) (VEnum (fromEnum l))
evalMatchEq (VBit b1) (VBit b2) = VBool (b1 == b2)
evalMatchEq (VEnum e1) (VEnum e2)
    | c1 >= 0 && c1 <= 8 && c2 >= 0 && c2 <= 8 = cond c1 c2
    | otherwise = VBool (e1 == e2)
    where
        c1 = charToLogicEnum e1
        c2 = charToLogicEnum e2
        cond x y
            | x == 0 || y == 0 = VEnum 0
            | x == 1 || y == 1 = VEnum 1
            | x == 4 || x == 5 || y == 4 || y == 5 = VEnum 1
            | x == 8 || y == 8 = VEnum 3
            | (x == 2 || x == 6) && (y == 2 || y == 6) = VEnum 3
            | (x == 3 || x == 7) && (y == 3 || y == 7) = VEnum 3
            | otherwise = VEnum 2
evalMatchEq (VBool b1) (VBool b2) = VBool (b1 == b2)
evalMatchEq (VArray a1) (VArray a2) =
    let pairs = zip a1 a2
        results = map (uncurry evalMatchEq) pairs
     in if null results
            then VBool True
            else foldl1 andValues results
evalMatchEq v1 v2 = VBool (eqValues v1 v2)

-- | Evaluates VHDL-2008 ?/= matching operator.
evalMatchNeq :: Value -> Value -> Value
evalMatchNeq v1 v2 =
    case evalMatchEq v1 v2 of
        VEnum 3 -> VEnum 2
        VEnum 2 -> VEnum 3
        VEnum 1 -> VEnum 1
        VBool b -> VBool (not b)
        v -> v

-- | Generalized relational matching operator helper.
evalMatchRel :: Bool -> (Ordering -> Bool) -> Value -> Value -> Value
evalMatchRel arrayReturnsEnum ordPred v1 v2 = case (v1, v2) of
    (VEnum e1, VEnum e2)
        | e1 >= 0 && e1 <= 8 && e2 >= 0 && e2 <= 8 ->
            evalEnumRel ordMatches e1 e2
    (VArray _, VArray _)
        | arrayReturnsEnum -> if ordMatches then VEnum 3 else VEnum 2
    _ -> VBool ordMatches
    where
        ordMatches = ordPred (compareValues v1 v2)
        evalEnumRel matched x y
            | x == 0 || y == 0 = VEnum 0
            | x == 1 || y == 1 || x == 4 || x == 5 || y == 4 || y == 5 = VEnum 1
            | x == 8 || y == 8 = VEnum 1
            | matched = VEnum 3
            | otherwise = VEnum 2

-- | Evaluates VHDL-2008 ?< matching operator.
evalMatchLt :: Value -> Value -> Value
evalMatchLt = evalMatchRel True (== LT)

-- | Evaluates VHDL-2008 ?<= matching operator.
evalMatchLe :: Value -> Value -> Value
evalMatchLe = evalMatchRel False (`elem` [LT, EQ])

-- | Evaluates VHDL-2008 ?> matching operator.
evalMatchGt :: Value -> Value -> Value
evalMatchGt = evalMatchRel False (== GT)

-- | Evaluates VHDL-2008 ?>= matching operator.
evalMatchGe :: Value -> Value -> Value
evalMatchGe = evalMatchRel False (`elem` [GT, EQ])

-- | Helper to check if a value is logically true.
isTrue :: Value -> Bool
isTrue (VBool b) = b
isTrue (VInt i) = i /= 0
isTrue (VEnum i) = isTrueEnum i
isTrue _ = False

-- | Get the destination memory index defined by an instruction.
getDef :: Instr -> Maybe MemIndex
getDef (BinOp _ _ _ d) = Just d
getDef (UnOp _ _ d) = Just d
getDef (LoadConst _ d) = Just d
getDef (Move _ d) = Just d
getDef (LoadArray _ _ _ _ d) = Just d
getDef (LoadSlice _ _ _ _ _ _ d) = Just d
getDef (ConstructArray _ d) = Just d
getDef (InitArray arrIdx _ _) = Just arrIdx
getDef (InitArrayDynamic arrIdx _ _) = Just arrIdx
getDef (Resolve _ _ d) = Just d
getDef (AllocGC _ _ d) = Just d
getDef (Equ _ _ d) = Just d
getDef (LoadRecordField _ _ d) = Just d
getDef (LoadGCField _ _ d) = Just d
getDef (LoadArrayAttr _ _ _ d) = Just d
getDef (LoadGCElem _ _ d) = Just d
getDef (Image _ _ d) = Just d
getDef (Value _ _ d) = Just d
getDef (Above _ _ d) = Just d
getDef (Dot _ d) = Just d
getDef (Integ _ d) = Just d
getDef (Delayed _ _ d) = Just d
getDef (Tolerance _ d) = Just d
getDef (Slew _ _ d) = Just d
getDef (Laplace _ _ d) = Just d
getDef (ZTransform _ _ d) = Just d
getDef (LoadEvent _ d) = Just d
getDef (LoadLastValue _ d) = Just d
getDef (LoadLastEvent _ d) = Just d
getDef (LoadLastActive _ d) = Just d
getDef (LoadActive _ d) = Just d
getDef (LoadTransaction _ d) = Just d
getDef (LoadQuiet _ _ d) = Just d
getDef (LoadStable _ _ d) = Just d
getDef (LoadDriving _ d) = Just d
getDef (LoadDrivingValue _ d) = Just d
getDef (EnumToInt _ d) = Just d
getDef (IntToEnum _ d) = Just d
getDef (Cast _ _ d) = Just d
getDef (Phi d _) = Just d
getDef (Call _ _ d) = Just d
getDef (LoadConstVec _ _ _ d) = Just d
getDef (MoveVec _ _ _ d) = Just d
getDef (VecBinOp _ _ _ _ _ _ d) = Just d
getDef (VecUnOp _ _ _ _ d) = Just d
getDef (VecLoadElem _ _ _ _ d) = Just d
getDef (VecLoadSlice _ _ _ _ _ d) = Just d
getDef (VecReduceSlice _ _ _ _ _ d) = Just d
getDef (VecArith _ _ _ _ _ _ d) = Just d
getDef (ResolveVec _ _ _ d) = Just d
getDef (LoadLastValueVec _ _ _ d) = Just d
getDef (LoadDrivingValueVec _ _ _ d) = Just d
getDef (BoxVec _ _ _ d) = Just d
getDef (UnboxVec _ _ _ d) = Just d
getDef (VecSplatElem _ _ _ d) = Just d
getDef (LoadConstVecArray _ _ _ _ d) = Just d
getDef (InitVecArrayConst _ _ _ _ d) = Just d
getDef (InitVecArraySplat _ _ _ _ d) = Just d
getDef (ConstructVecArray _ _ _ d) = Just d
getDef (MoveVecArray _ _ _ _ d) = Just d
getDef (LoadVecArrayElem _ _ _ _ _ d) = Just d
getDef (LoadLastValueVecArray _ _ _ _ d) = Just d
getDef (LoadDrivingValueVecArray _ _ _ _ d) = Just d
getDef _ = Nothing

-- | Get all memory indices used/read by an instruction.
getUses :: Instr -> [MemIndex]
getUses inst = case inst of
    BinOp _ s1 s2 _ -> [s1, s2]
    UnOp _ s1 _ -> [s1]
    Move s1 _ -> [s1]
    ScheduleAssign s1 s2 _ -> [s1, s2]
    ScheduleArrayAssign s1 idx t _ -> [s1, idx, t]
    ScheduleSliceAssign s1 s e b _ _ t _ -> [s1, s, e, b, t]
    ScheduleArraySliceAssign s1 idx s e b _ _ t _ -> [s1, idx, s, e, b, t]
    Resolve _ drivers dest -> drivers ++ [dest]
    LoadArray a i b _ _ -> [a, i, b]
    StoreArray a i b _ s -> [a, i, b, s]
    LoadSlice a s e b _ _ _ -> [a, s, e, b]
    StoreSlice a s e b _ _ src -> [a, s, e, b, src]
    ConstructArray srcs _ -> srcs
    InitArray _ sizeIdx _ -> [sizeIdx]
    InitArrayDynamic _ sizeIdx valIdx -> [sizeIdx, valIdx]
    LoadRecordField r _ _ -> [r]
    LoadGCField h _ _ -> [h]
    LoadArrayAttr r _ _ _ -> [r]
    StoreRecordField r _ s -> [r, s]
    StoreGCField h _ s -> [h, s]
    CopyMem s _ count -> if count > 0 then [s .. s + count - 1] else [s]
    AllocGC s count _ -> if count > 0 then [s .. s + count - 1] else [s]
    LoadGCElem h _ _ -> [h]
    StoreGCElem h _ s -> [h, s]
    FreeGC h -> [h]
    SetGCBounds h l _ -> [h, l]
    Image _ s _ -> [s]
    Value _ s _ -> [s]
    Equ s1 s2 d -> [s1, s2, d]
    Above q t _ -> [q, t]
    Dot q _ -> [q]
    Integ q _ -> [q]
    Delayed q t _ -> [q, t]
    Tolerance q _ -> [q]
    Slew q m _ -> [q, m]
    Laplace q p _ -> [q, p]
    ZTransform q p _ -> [q, p]
    LoadEvent s _ -> [s]
    LoadLastValue s _ -> [s]
    LoadLastEvent s _ -> [s]
    LoadLastActive s _ -> [s]
    LoadActive s _ -> [s]
    LoadTransaction s _ -> [s]
    LoadQuiet s t _ -> [s, t]
    LoadStable s t _ -> [s, t]
    LoadDriving s _ -> [s]
    LoadDrivingValue s _ -> [s]
    JumpIf c _ -> [c]
    JumpIfNot c _ -> [c]
    Break sens elems mCond ->
        sens ++ concatMap (\(q, v) -> [q, v]) elems ++ maybe [] pure mCond
    Wait sigs _ -> sigs
    Assert c m _ ->
        c
            : ( case m of
                    Right msg -> [msg]
                    Left _ -> []
              )
    Report m _ -> case m of
        Right msg -> [msg]
        Left _ -> []
    EnumToInt s _ -> [s]
    IntToEnum s _ -> [s]
    Cast _ s _ -> [s]
    Phi _ args -> map snd args
    JumpIfBlock c _ _ -> [c]
    JumpIfBlockOnly c _ -> [c]
    JumpIfNotBlock c _ -> [c]
    Call _ actuals _ -> actuals
    MoveVec _ _ s _ -> [s]
    ScheduleAssignVec _ _ s t _ -> [s, t]
    ScheduleSliceAssignVec _ _ _ s b t _ -> s : t : sliceBoundRegs b
    VecBinOp _ _ _ _ s1 s2 _ -> [s1, s2]
    VecUnOp _ _ _ s _ -> [s]
    VecLoadElem _ _ v ei _ -> v : elemIdxRegs ei
    VecStoreElem _ _ v ei s -> v : s : elemIdxRegs ei
    VecLoadSlice _ _ _ v b _ -> v : sliceBoundRegs b
    VecReduceSlice _ _ _ v b _ -> v : sliceBoundRegs b
    VecStoreSlice _ _ _ v b s -> v : s : sliceBoundRegs b
    VecArith _ _ _ _ _ acts _ -> acts
    ResolveVec _ _ drvs d -> drvs ++ [d]
    LoadLastValueVec _ _ s _ -> [s]
    LoadDrivingValueVec _ _ s _ -> [s]
    BoxVec _ _ s _ -> [s]
    UnboxVec _ _ s _ -> [s]
    VecSplatElem _ _ s _ -> [s]
    InitVecArraySplat _ _ _ s _ -> [s]
    ConstructVecArray _ _ xs _ -> xs
    MoveVecArray _ _ _ s _ -> [s]
    ScheduleAssignVecArray _ _ _ s t _ -> [s, t]
    ScheduleVecElem _ _ s idx t _ -> [s, idx, t]
    ScheduleVecArrayElem _ _ _ s idx t _ -> [s, idx, t]
    ScheduleVecArraySlice _ _ _ _ s idx b t _ -> s : idx : t : sliceBoundRegs b
    LoadVecArrayElem _ _ _ a ei _ -> a : elemIdxRegs ei
    StoreVecArrayElem _ _ _ a ei s -> a : s : elemIdxRegs ei
    LoadLastValueVecArray _ _ _ s _ -> [s]
    LoadDrivingValueVecArray _ _ _ s _ -> [s]
    _ -> []
    where
        sliceBoundRegs (SliceConst{}) = []
        sliceBoundRegs (SliceDyn s e b _ _) = [s, e, b]
        elemIdxRegs (ElemConst _) = []
        elemIdxRegs (ElemDyn i b _) = [i, b]

-- | Collect all 'MemIndex' registers defined, read, or targeted by an IR stream.
collectInstsRegs :: [Instr] -> IS.IntSet
collectInstsRegs = foldl' step IS.empty
    where
        step acc inst =
            let acc' = maybe acc (`IS.insert` acc) (getDef inst)
                acc'' = foldl' (flip IS.insert) acc' (getUses inst)
             in case inst of
                    CopyMem _ d cnt
                        | cnt > 0 -> foldl' (flip IS.insert) acc'' [d .. d + cnt - 1]
                        | otherwise -> IS.insert d acc''
                    _ -> acc''

-- | Map an instruction to a new one with replaced uses ONLY.
renameUses :: Instr -> Map.Map MemIndex MemIndex -> Instr
renameUses inst renameMap
    | Map.null renameMap = inst
    | otherwise = renameUsesWith (\x -> Map.findWithDefault x x renameMap) inst
{-# INLINE renameUses #-}

-- | Map an instruction to a new one with replaced uses ONLY via a total function.
renameUsesWith :: (MemIndex -> MemIndex) -> Instr -> Instr
renameUsesWith rep inst = case inst of
    BinOp op s1 s2 d -> BinOp op (rep s1) (rep s2) d
    UnOp op s1 d -> UnOp op (rep s1) d
    LoadConst v d -> LoadConst v d
    Move s1 d -> Move (rep s1) d
    ScheduleAssign s1 s2 t -> ScheduleAssign (rep s1) (rep s2) t
    ScheduleArrayAssign s1 idx s2 t -> ScheduleArrayAssign (rep s1) (rep idx) (rep s2) t
    ScheduleSliceAssign s1 s e b dr drSlice t d ->
        ScheduleSliceAssign (rep s1) (rep s) (rep e) (rep b) dr drSlice (rep t) d
    ScheduleArraySliceAssign s1 idx s e b dr drSlice t d ->
        ScheduleArraySliceAssign (rep s1) (rep idx) (rep s) (rep e) (rep b) dr drSlice (rep t) d
    Resolve n drivers dest -> Resolve n (map rep drivers) dest
    LoadArray a i b dr d -> LoadArray (rep a) (rep i) (rep b) dr d
    StoreArray a i b dr s -> StoreArray (rep a) (rep i) (rep b) dr (rep s)
    LoadSlice a s e b dr drSlice d -> LoadSlice (rep a) (rep s) (rep e) (rep b) dr drSlice d
    StoreSlice a s e b dr drSlice src ->
        StoreSlice (rep a) (rep s) (rep e) (rep b) dr drSlice (rep src)
    ConstructArray srcs d -> ConstructArray (map rep srcs) d
    InitArray a s v -> InitArray (rep a) (rep s) v
    InitArrayDynamic a s v -> InitArrayDynamic (rep a) (rep s) (rep v)
    LoadRecordField r f d -> LoadRecordField (rep r) f d
    LoadGCField h off d -> LoadGCField (rep h) off d
    LoadArrayAttr r attr isDownto d -> LoadArrayAttr (rep r) attr isDownto d
    StoreRecordField r f s -> StoreRecordField (rep r) f (rep s)
    StoreGCField h off s -> StoreGCField (rep h) off (rep s)
    CopyMem s d count -> CopyMem (rep s) (rep d) count
    AllocGC s count d -> AllocGC (rep s) count d
    LoadGCElem h off d -> LoadGCElem (rep h) off d
    StoreGCElem h off s -> StoreGCElem (rep h) off (rep s)
    FreeGC h -> FreeGC (rep h)
    SetGCBounds h l bd -> SetGCBounds (rep h) (rep l) bd
    Image t s d -> Image t (rep s) d
    Value t s d -> Value t (rep s) d
    Equ s1 s2 d -> Equ (rep s1) (rep s2) d
    Above q t d -> Above (rep q) (rep t) d
    Dot q d -> Dot (rep q) d
    Integ q d -> Integ (rep q) d
    Delayed q t d -> Delayed (rep q) (rep t) d
    Tolerance q d -> Tolerance (rep q) d
    Slew q m d -> Slew (rep q) (rep m) d
    Laplace q p d -> Laplace (rep q) (rep p) d
    ZTransform q p d -> ZTransform (rep q) (rep p) d
    LoadEvent s d -> LoadEvent (rep s) d
    LoadLastValue s d -> LoadLastValue (rep s) d
    LoadLastEvent s d -> LoadLastEvent (rep s) d
    LoadLastActive s d -> LoadLastActive (rep s) d
    LoadActive s d -> LoadActive (rep s) d
    LoadTransaction s d -> LoadTransaction (rep s) d
    LoadQuiet s t d -> LoadQuiet (rep s) (rep t) d
    LoadStable s t d -> LoadStable (rep s) (rep t) d
    LoadDriving s d -> LoadDriving (rep s) d
    LoadDrivingValue s d -> LoadDrivingValue (rep s) d
    JumpIf c o -> JumpIf (rep c) o
    JumpIfNot c o -> JumpIfNot (rep c) o
    Break sens elems mCond ->
        Break
            (map rep sens)
            (map (\(q, v) -> (rep q, rep v)) elems)
            (fmap rep mCond)
    Wait sigs t -> Wait (map rep sigs) t
    Assert c m s -> Assert (rep c) (fmap rep m) s
    Report m s -> Report (fmap rep m) s
    EnumToInt s d -> EnumToInt (rep s) d
    IntToEnum s d -> IntToEnum (rep s) d
    Cast t s d -> Cast t (rep s) d
    Phi d args -> Phi d (map (\(b, a) -> (b, rep a)) args)
    JumpIfBlock c t f -> JumpIfBlock (rep c) t f
    JumpIfBlockOnly c t -> JumpIfBlockOnly (rep c) t
    JumpIfNotBlock c f -> JumpIfNotBlock (rep c) f
    Call n actuals d -> Call n (map rep actuals) d
    MoveVec k w s d -> MoveVec k w (rep s) d
    ScheduleAssignVec k w s t dly -> ScheduleAssignVec k w (rep s) (rep t) dly
    ScheduleSliceAssignVec k tw sw s b t dly ->
        ScheduleSliceAssignVec k tw sw (rep s) (repB b) (rep t) dly
    VecBinOp op k w1 w2 s1 s2 d -> VecBinOp op k w1 w2 (rep s1) (rep s2) d
    VecUnOp op k w s d -> VecUnOp op k w (rep s) d
    VecLoadElem k w v ei d -> VecLoadElem k w (rep v) (repE ei) d
    VecStoreElem k w v ei s -> VecStoreElem k w (rep v) (repE ei) (rep s)
    VecLoadSlice k sw dw v b d -> VecLoadSlice k sw dw (rep v) (repB b) d
    VecReduceSlice op k sw v b d -> VecReduceSlice op k sw (rep v) (repB b) d
    VecStoreSlice k dw sw v b s -> VecStoreSlice k dw sw (rep v) (repB b) (rep s)
    VecArith vop k w1 w2 dw acts d -> VecArith vop k w1 w2 dw (map rep acts) d
    ResolveVec k w drvs d -> ResolveVec k w (map rep drvs) d
    LoadLastValueVec k w s d -> LoadLastValueVec k w (rep s) d
    LoadDrivingValueVec k w s d -> LoadDrivingValueVec k w (rep s) d
    BoxVec k w s d -> BoxVec k w (rep s) d
    UnboxVec k w s d -> UnboxVec k w (rep s) d
    VecSplatElem k w s d -> VecSplatElem k w (rep s) d
    InitVecArraySplat k ew n s d -> InitVecArraySplat k ew n (rep s) d
    ConstructVecArray k ew xs d -> ConstructVecArray k ew (map rep xs) d
    MoveVecArray k ew n s d -> MoveVecArray k ew n (rep s) d
    ScheduleAssignVecArray k ew n s t dly -> ScheduleAssignVecArray k ew n (rep s) (rep t) dly
    ScheduleVecElem k w s idx t dly ->
        ScheduleVecElem k w (rep s) (rep idx) (rep t) dly
    ScheduleVecArrayElem k ew n s idx t dly ->
        ScheduleVecArrayElem k ew n (rep s) (rep idx) (rep t) dly
    ScheduleVecArraySlice k ew sw n s idx b t dly ->
        ScheduleVecArraySlice k ew sw n (rep s) (rep idx) (repB b) (rep t) dly
    LoadVecArrayElem k ew n a ei d -> LoadVecArrayElem k ew n (rep a) (repE ei) d
    StoreVecArrayElem k ew n a ei s -> StoreVecArrayElem k ew n (rep a) (repE ei) (rep s)
    LoadLastValueVecArray k ew n s d -> LoadLastValueVecArray k ew n (rep s) d
    LoadDrivingValueVecArray k ew n s d -> LoadDrivingValueVecArray k ew n (rep s) d
    _ -> inst
    where
        repB b@(SliceConst{}) = b
        repB (SliceDyn s e b ad sd) = SliceDyn (rep s) (rep e) (rep b) ad sd
        repE e@(ElemConst _) = e
        repE (ElemDyn i b ad) = ElemDyn (rep i) (rep b) ad
{-# INLINE renameUsesWith #-}

-- | Map an instruction to a new one with replaced def ONLY.
renameDef :: Instr -> MemIndex -> Instr
renameDef inst newDest = case inst of
    BinOp op s1 s2 _ -> BinOp op s1 s2 newDest
    UnOp op s1 _ -> UnOp op s1 newDest
    LoadConst v _ -> LoadConst v newDest
    Move s1 _ -> Move s1 newDest
    Resolve n drivers _ -> Resolve n drivers newDest
    LoadArray a i b dr _ -> LoadArray a i b dr newDest
    LoadSlice a s e b dr drSlice _ -> LoadSlice a s e b dr drSlice newDest
    ConstructArray srcs _ -> ConstructArray srcs newDest
    InitArray _ s v -> InitArray newDest s v
    InitArrayDynamic _ s v -> InitArrayDynamic newDest s v
    LoadRecordField r f _ -> LoadRecordField r f newDest
    LoadGCField h off _ -> LoadGCField h off newDest
    LoadArrayAttr r attr isDownto _ -> LoadArrayAttr r attr isDownto newDest
    AllocGC s count _ -> AllocGC s count newDest
    LoadGCElem h off _ -> LoadGCElem h off newDest
    Image t s _ -> Image t s newDest
    Value t s _ -> Value t s newDest
    Equ s1 s2 _ -> Equ s1 s2 newDest
    Above q t _ -> Above q t newDest
    Dot q _ -> Dot q newDest
    Integ q _ -> Integ q newDest
    Delayed q t _ -> Delayed q t newDest
    Tolerance q _ -> Tolerance q newDest
    Slew q m _ -> Slew q m newDest
    Laplace q p _ -> Laplace q p newDest
    ZTransform q p _ -> ZTransform q p newDest
    LoadEvent s _ -> LoadEvent s newDest
    LoadLastValue s _ -> LoadLastValue s newDest
    LoadLastEvent s _ -> LoadLastEvent s newDest
    LoadLastActive s _ -> LoadLastActive s newDest
    LoadActive s _ -> LoadActive s newDest
    LoadTransaction s _ -> LoadTransaction s newDest
    LoadQuiet s t _ -> LoadQuiet s t newDest
    LoadStable s t _ -> LoadStable s t newDest
    LoadDriving s _ -> LoadDriving s newDest
    LoadDrivingValue s _ -> LoadDrivingValue s newDest
    EnumToInt s _ -> EnumToInt s newDest
    IntToEnum s _ -> IntToEnum s newDest
    Cast t s _ -> Cast t s newDest
    Phi _ args -> Phi newDest args
    Call n actuals _ -> Call n actuals newDest
    LoadConstVec k w ws _ -> LoadConstVec k w ws newDest
    MoveVec k w s _ -> MoveVec k w s newDest
    VecBinOp op k w1 w2 s1 s2 _ -> VecBinOp op k w1 w2 s1 s2 newDest
    VecUnOp op k w s _ -> VecUnOp op k w s newDest
    VecLoadElem k w v ei _ -> VecLoadElem k w v ei newDest
    VecLoadSlice k sw dw v b _ -> VecLoadSlice k sw dw v b newDest
    VecReduceSlice op k sw v b _ -> VecReduceSlice op k sw v b newDest
    VecArith vop k w1 w2 dw acts _ -> VecArith vop k w1 w2 dw acts newDest
    ResolveVec k w drvs _ -> ResolveVec k w drvs newDest
    LoadLastValueVec k w s _ -> LoadLastValueVec k w s newDest
    LoadDrivingValueVec k w s _ -> LoadDrivingValueVec k w s newDest
    BoxVec k w s _ -> BoxVec k w s newDest
    UnboxVec k w s _ -> UnboxVec k w s newDest
    VecSplatElem k w s _ -> VecSplatElem k w s newDest
    LoadConstVecArray k ew n ws _ -> LoadConstVecArray k ew n ws newDest
    InitVecArrayConst k ew n ws _ -> InitVecArrayConst k ew n ws newDest
    InitVecArraySplat k ew n s _ -> InitVecArraySplat k ew n s newDest
    ConstructVecArray k ew xs _ -> ConstructVecArray k ew xs newDest
    MoveVecArray k ew n s _ -> MoveVecArray k ew n s newDest
    LoadVecArrayElem k ew n a ei _ -> LoadVecArrayElem k ew n a ei newDest
    LoadLastValueVecArray k ew n s _ -> LoadLastValueVecArray k ew n s newDest
    LoadDrivingValueVecArray k ew n s _ -> LoadDrivingValueVecArray k ew n s newDest
    _ -> inst

-- | Typeclass for IR constructs that support register renaming.
class Renamable a where
    renameRegs :: Map.Map MemIndex MemIndex -> a -> a

instance Renamable Instr where
    renameRegs m i = renameInstr i m

instance Renamable a => Renamable [a] where
    renameRegs m = map (renameRegs m)

instance Renamable a => Renamable (Map.Map k a) where
    renameRegs m = Map.map (renameRegs m)

instance (Ix i, Renamable a) => Renamable (Array i a) where
    renameRegs m = fmap (renameRegs m)

-- | Map an instruction to a new one with replaced defs and uses via a total function.
renameInstrWith :: (MemIndex -> MemIndex) -> Instr -> Instr
renameInstrWith rep inst =
    let !inst' = renameUsesWith rep inst
     in case getDef inst of
            Just d ->
                let !d' = rep d
                 in if d' /= d then renameDef inst' d' else inst'
            Nothing -> inst'
{-# INLINE renameInstrWith #-}

-- | Map an instruction to a new one with replaced defs and uses.
renameInstr :: Instr -> Map.Map MemIndex MemIndex -> Instr
renameInstr inst renameMap
    | Map.null renameMap = inst
    | otherwise = renameInstrWith (\x -> Map.findWithDefault x x renameMap) inst
{-# INLINE renameInstr #-}

-- | Build initialized container value for @InitArray@ and @InitArrayDynamic@.
buildInitArrayVal :: Int -> Value -> Value
buildInitArrayVal size elemVal =
    let s = fromIntegral size
     in case elemVal of
            VString str -> VString (T.replicate s str)
            VLogic l -> VLogicVector (BS.replicate s (logic9ToWord8 l))
            VBit b -> VBitVector (BS.replicate s b)
            VEnum iVal
                | iVal >= 0 && iVal <= 8 -> VLogicVector (BS.replicate s (fromIntegral iVal))
                | otherwise -> VArray (replicate s elemVal)
            _ -> VArray (replicate s elemVal)

-- ============================================================================
-- Process, Subprogram & Combinatorial DAG Structural IR
-- ============================================================================

-- | Current execution state of a process.
data ProcessState
    = ProcRunning
    | -- | Suspended waiting on signal indices and/or an absolute timeout.
      ProcWait ![MemIndex] !(Maybe Time)
    | -- | Process terminated.
      ProcTerminated
    deriving (Show, Eq)

-- | Explicit control-flow terminator for a lowered 'BasicBlock'.
data BBTerminator
    = -- | Suspend execution waiting on signals and/or optional timeout, resuming at block ID.
      TermWait ![MemIndex] !(Maybe Time) !Int
    | -- | Unconditional jump to target basic block ID.
      TermJump !Int
    | -- | Conditional branch: condition register, true block ID, false block ID.
      TermBranch !MemIndex !Int !Int
    | -- | Return from subprogram execution.
      TermReturn
    | -- | Stop entire simulation cleanly.
      TermStop
    | -- | Terminate process execution.
      TermHalt
    deriving (Show, Eq)

-- | Basic block within a process or subprogram control-flow graph.
data BasicBlock = BasicBlock
    { bbId :: !Int
      -- ^ Unique identifier of the basic block within its owner.
    , bbInsts :: ![Instr]
      -- ^ Sequence of straight-line non-terminator instructions.
    , bbTerm :: !BBTerminator
      -- ^ Explicit block terminator.
    }
    deriving (Show, Eq)

-- | Metadata for a single subprogram formal parameter.
data ParamInfo = ParamInfo
    { piMode :: !ParamMode
      -- ^ Parameter direction mode ('ParamIn', 'ParamOut', 'ParamInOut', etc.).
    , piIsSignal :: !Bool
      -- ^ True if the parameter is passed as a signal reference.
    }
    deriving (Show, Eq)

-- | Classified fanout for a signal, distinguishing static sensitivity (direct wakeup)
-- from dynamic sensitivity (requiring runtime wait-state inspection).
data SignalFanout = SignalFanout
    { sfStatic :: ![ProcessID]
    , sfDynamic :: ![ProcessID]
    , sfIsClock :: !Bool
    }
    deriving (Show, Eq)

-- | Elaborated/optimized process representation, parameterized by compiled
-- step closure type @step@ and runtime stack frame type @frame@.
data ProcessG step frame = Process
    { procID :: !ProcessID
      -- ^ Unique process identifier.
    , procPath :: ![Text]
      -- ^ Hierarchical path of the process.
    , procState :: !ProcessState
      -- ^ Current execution state.
    , procPC :: !Int
      -- ^ Program counter / basic block ID.
    , procInsts :: !(Array Int Instr)
      -- ^ Linear IR instructions.
    , procSteps :: !(Array Int step)
      -- ^ Compiled continuation steps (empty @()@ until runtime compilation).
    , procBlocks :: !(Array Int BasicBlock)
      -- ^ Control-flow basic blocks.
    , procBlockSteps :: !(Array Int step)
      -- ^ Compiled block entry steps (empty @()@ until runtime compilation).
    , procCallStack :: ![frame]
      -- ^ Call stack frames.
    , procFrameBase :: !MemIndex
      -- ^ Base index for locals in current frame.
    , procNextDynMem :: !MemIndex
      -- ^ Next available memory index in process frame space.
    , procSubprog :: !(Maybe Text)
      -- ^ Current subprogram name when executing inside a subprogram.
    , procSignalParams :: !IS.IntSet
      -- ^ Local 1-based parameter indices that hold signal references.
    , procRegTypes :: !RegTypeMap
      -- ^ Static inferred register type tags.
    , procRegWidths :: !RegWidthMap
      -- ^ Static register bit widths.
    }
    deriving (Show)

-- | Pure IR process representation produced by Elaboration and Optimizer.
type IRProcess = ProcessG () ()

instance Renamable (ProcessG step frame) where
    renameRegs subst p =
        p
            { procInsts = renameRegs subst (procInsts p)
            , procRegTypes = remapRegMap subst (procRegTypes p)
            , procRegWidths = remapRegMap subst (procRegWidths p)
            }

-- | Empty placeholder 'ProcessG' shell.
dummyProcessG :: ProcessG step frame
dummyProcessG =
    Process
        { procID = -1
        , procPath = []
        , procState = ProcTerminated
        , procPC = 0
        , procInsts = listArray (0, -1) []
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

-- | Elaborated/optimized subprogram IR template, parameterized by compiled
-- step closure type @step@.
data SubprogramG step = Subprogram
    { subId :: !SubprogId
      -- ^ Unique sequential subprogram identifier.
    , subName :: !Text
      -- ^ Subprogram simple name.
    , subInsts :: !(Array Int Instr)
      -- ^ Subprogram IR instructions.
    , subBlocks :: !(Array Int BasicBlock)
      -- ^ Lowered control-flow basic blocks.
    , subSteps :: !(Array Int step)
      -- ^ Compiled continuation steps (empty @()@ until runtime compilation).
    , subParamCount :: !Int
      -- ^ Number of parameters.
    , subParamInfos :: ![ParamInfo]
      -- ^ Metadata for each parameter.
    , subLocalCount :: !Int
      -- ^ Total memory slots used for locals/params.
    , subReturnIdx :: !MemIndex
      -- ^ Return value local index (if function).
    , subReturnCount :: !Int
      -- ^ Number of contiguous slots for return value.
    , subSpecText :: !Text
      -- ^ Pretty-printed signature.
    , subRenderedName :: !Text
      -- ^ Canonical rendered name key.
    , subRegTypes :: !RegTypeMap
      -- ^ Static inferred register type tags.
    , subRegWidths :: !RegWidthMap
      -- ^ Static register bit widths.
    }
    deriving (Show)

-- | Pure IR subprogram representation produced by Elaboration and Optimizer.
type IRSubprogram = SubprogramG ()

instance Renamable (SubprogramG step) where
    renameRegs subst s =
        s
            { subInsts = renameRegs subst (subInsts s)
            , subRegTypes = remapRegMap subst (subRegTypes s)
            , subRegWidths = remapRegMap subst (subRegWidths s)
            }

-- | Single combinatorial assignment node in the DAG, parameterized over
-- runtime continuation types.
data CombNodeG step cstep frame = CombNode
    { nodeID :: {-# UNPACK #-} !Int
      -- ^ Unique compact index in DAG (@0 .. N-1@).
    , nodeProcID :: {-# UNPACK #-} !ProcessID
      -- ^ Original process ID.
    , nodeInputs :: ![MemIndex]
      -- ^ Input sensitivity / RHS signal indices.
    , nodeTargets :: ![MemIndex]
      -- ^ Output LHS signal indices.
    , nodeTarget :: {-# UNPACK #-} !MemIndex
      -- ^ Primary output LHS signal index (or @-1@ if multiple/none).
    , nodeLevel :: {-# UNPACK #-} !Int
      -- ^ Topological level (@0@ = inputs only).
    , nodeInstrs :: ![Instr]
      -- ^ Body instructions (without @Wait@/@Jump@).
    , nodeIsTrigger :: !Bool
      -- ^ True if target signal drives a clock or async reset.
    , nodeStep :: !step
      -- ^ Compiled 'Step' continuation (or @()@ in pure IR).
    , nodeCombStep :: !cstep
      -- ^ Compiled 'CombStep' continuation (or @()@ in pure IR).
    , nodeProcess :: !(ProcessG step frame)
      -- ^ Process template providing local frame metadata.
    }

-- | Pure IR combinatorial node representation.
type IRCombNode = CombNodeG () () ()

instance Show (CombNodeG step cstep frame) where
    show n =
        "CombNode { nodeID = "
            ++ show (nodeID n)
            ++ ", nodeProcID = "
            ++ show (nodeProcID n)
            ++ ", nodeInputs = "
            ++ show (nodeInputs n)
            ++ ", nodeTargets = "
            ++ show (nodeTargets n)
            ++ ", nodeTarget = "
            ++ show (nodeTarget n)
            ++ ", nodeLevel = "
            ++ show (nodeLevel n)
            ++ ", nodeIsTrigger = "
            ++ show (nodeIsTrigger n)
            ++ " }"

instance Eq (CombNodeG step cstep frame) where
    n1 == n2 =
        nodeID n1 == nodeID n2
            && nodeProcID n1 == nodeProcID n2
            && nodeInputs n1 == nodeInputs n2
            && nodeTargets n1 == nodeTargets n2
            && nodeTarget n1 == nodeTarget n2
            && nodeLevel n1 == nodeLevel n2
            && nodeInstrs n1 == nodeInstrs n2
            && nodeIsTrigger n1 == nodeIsTrigger n2

-- | Topologically levelized Combinatorial Directed Acyclic Graph.
data CombinatorialDAGG step cstep frame = CombinatorialDAG
    { dagNodes :: !(Array Int (CombNodeG step cstep frame))
      -- ^ Nodes indexed by nodeID.
    , dagOrder :: ![Int]
      -- ^ Topologically sorted node IDs.
    , dagLevels :: !(Array Int [Int])
      -- ^ Level -> Node IDs at that level (@0 .. maxLevel@).
    , dagMaxLevel :: {-# UNPACK #-} !Int
      -- ^ Maximum level index (@-1@ if empty).
    , dagSignalDeps :: !(IM.IntMap [Int])
      -- ^ Input signal -> dependent node IDs.
    , dagSignalDepsArray :: !(Array MemIndex [Int])
      -- ^ Flat array mapping signal -> dependent node IDs.
    , dagMaxSig :: {-# UNPACK #-} !Int
      -- ^ Maximum signal index in 'dagSignalDepsArray'.
    , dagCyclicPids :: !IS.IntSet
      -- ^ Process IDs involved in feedback cycles.
    }
    deriving (Show, Eq)

-- | Pure IR combinatorial DAG representation.
type IRCombinatorialDAG = CombinatorialDAGG () () ()

-- | Empty Combinatorial DAG.
emptyCombinatorialDAGG :: CombinatorialDAGG step cstep frame
emptyCombinatorialDAGG =
    CombinatorialDAG
        { dagNodes = listArray (0, -1) []
        , dagOrder = []
        , dagLevels = listArray (0, -1) []
        , dagMaxLevel = -1
        , dagSignalDeps = IM.empty
        , dagSignalDepsArray = listArray (0, -1) []
        , dagMaxSig = -1
        , dagCyclicPids = IS.empty
        }

-- | Map from quantity register to canonical derivative register.
type DerivativeCanonicalMap = IM.IntMap MemIndex

-- | Map from canonical terminal path to node potential register.
type PotentialMap = Map.Map HierarchicalName MemIndex

-- | Map from canonical terminal path to through-sum contribution register.
type ContributionMap = Map.Map HierarchicalName MemIndex

-- | Branch information mapping in VHDL-AMS.
data BranchInfo = BranchInfo
    { brAcross :: ![HierarchicalName]
      -- ^ Across quantities.
    , brThrough :: ![HierarchicalName]
      -- ^ Through quantities.
    , brPlus :: !HierarchicalName
      -- ^ Plus terminal.
    , brMinus :: !(Maybe HierarchicalName)
      -- ^ Minus terminal.
    }
    deriving (Show, Eq)

-- | Step limit descriptor for a quantity (\'limit).
data StepLimitDesc = StepLimitDesc
    { sldQuantity :: !MemIndex
      -- ^ Quantity register index.
    , sldLimit :: !MemIndex
      -- ^ Limit value register index.
    }
    deriving (Show, Eq)

-- | Slew rate descriptor (\'slew).
data SlewDesc = SlewDesc
    { slewSrc :: !MemIndex
      -- ^ Source quantity register index.
    , slewRise :: !MemIndex
      -- ^ Max rising slope register index.
    , slewFall :: !MemIndex
      -- ^ Max falling slope register index.
    , slewDest :: !MemIndex
      -- ^ Output quantity destination register index.
    }
    deriving (Show, Eq)

-- | Signal ramp descriptor (\'ramp).
data RampDesc = RampDesc
    { rampSig :: !MemIndex
      -- ^ Source signal register index.
    , rampTr :: !MemIndex
      -- ^ Rise time register index.
    , rampTf :: !MemIndex
      -- ^ Fall time register index.
    , rampDest :: !MemIndex
      -- ^ Output quantity destination register index.
    }
    deriving (Show, Eq)

-- | Descriptor for a discrete Z-transform filter (\'ztf / \'z).
data ZtfDescriptor = ZtfDescriptor
    { ztfSrcReg :: !MemIndex
      -- ^ Input quantity register.
    , ztfDestReg :: !MemIndex
      -- ^ Output quantity register.
    , ztfNum :: ![Double]
      -- ^ Numerator coefficients b_0, ..., b_m.
    , ztfDen :: ![Double]
      -- ^ Denominator coefficients a_0, ..., a_n.
    , ztfPeriod :: !Time
      -- ^ Sampling period in femtoseconds.
    , ztfDelay :: !Time
      -- ^ Initial delay in femtoseconds.
    }
    deriving (Show, Eq)

-- | Descriptor for a small-signal AC source excitation (magnitude and phase).
data AcSourceDesc = AcSourceDesc
    { acSrcReg :: {-# UNPACK #-} !MemIndex
      -- ^ Target quantity register index.
    , acSrcMag :: {-# UNPACK #-} !Double
      -- ^ Small-signal AC magnitude (linear scale, e.g. 1.0 V).
    , acSrcPhase :: {-# UNPACK #-} !Double
      -- ^ Small-signal AC phase in radians (e.g. 0.0).
    }
    deriving (Show, Eq)

-- | Public VHDL-AMS elaboration metadata bundle handed off to 'LoweredDesign'
-- and execution\/AMS engines without exposing internal 'ElabState'.
data ElabAMSData = ElabAMSData
    { amsRawProcesses :: ![IRProcess]
      -- ^ Pre-optimization elaborated processes (preserving raw DAE\/'above instructions).
    , amsQuantities :: ![HierarchicalName]
      -- ^ Declared analog quantities.
    , amsBranches :: ![BranchInfo]
      -- ^ Declared branch descriptors.
    , amsDAEs :: ![[Instr]]
      -- ^ Elaborated free\/simultaneous DAE equations.
    , amsBranchDAEs :: ![[Instr]]
      -- ^ Synthesized KVL\/KCL\/LTF equations.
    , amsNodePotentials :: !PotentialMap
      -- ^ Canonical terminal node potential registers.
    , amsNodeContribs :: !ContributionMap
      -- ^ Terminal through-sum registers for \'contribution.
    , amsTerminals :: !(Map.Map HierarchicalName HierarchicalName)
      -- ^ Union-find terminal alias map.
    , amsRefTerminals :: ![Text]
      -- ^ Reference terminal identifiers.
    , amsLimits :: ![StepLimitDesc]
      -- ^ Step limit descriptors.
    , amsSlewDescs :: ![SlewDesc]
      -- ^ Slew rate descriptors.
    , amsRampDescs :: ![RampDesc]
      -- ^ Signal ramp descriptors.
    , amsZtfDescs :: ![ZtfDescriptor]
      -- ^ Discrete Z-transform filter descriptors.
    , amsAcSources :: ![AcSourceDesc]
      -- ^ Small-signal AC source descriptors.
    , amsDotCanonical :: !DerivativeCanonicalMap
      -- ^ Canonical derivative register map (qIdx -> dotReg).
    , amsDomainReg :: !MemIndex
      -- ^ Global register for predefined \'domain signal (-1 if unused).
    , amsFreqReg :: !MemIndex
      -- ^ Global register for predefined \'frequency function (-1 if unused).
    }
    deriving (Show)

-- | Empty 'ElabAMSData' for purely digital or unit-test designs.
emptyElabAMSData :: ElabAMSData
emptyElabAMSData =
    ElabAMSData
        { amsRawProcesses = []
        , amsQuantities = []
        , amsBranches = []
        , amsDAEs = []
        , amsBranchDAEs = []
        , amsNodePotentials = Map.empty
        , amsNodeContribs = Map.empty
        , amsTerminals = Map.empty
        , amsRefTerminals = []
        , amsLimits = []
        , amsSlewDescs = []
        , amsRampDescs = []
        , amsZtfDescs = []
        , amsAcSources = []
        , amsDotCanonical = IM.empty
        , amsDomainReg = -1
        , amsFreqReg = -1
        }

-- | Clean public output of VHDL-AMS elaboration, encapsulating internal
-- 'ElabState' while exposing all IR, symbol mappings, and AMS descriptors.
data ElaboratedDesign = ElaboratedDesign
    { edMemSize :: !Int
      -- ^ Total static and dynamic memory slots required by processes.
    , edProcesses :: ![IRProcess]
      -- ^ Elaborated (and optionally optimized) sequential\/concurrent processes.
    , edSubprograms :: !(Map.Map Text IRSubprogram)
      -- ^ Compiled subprogram IR database keyed by rendered unique name.
    , edFileInfos :: !FileInfoMap
      -- ^ Static file open descriptors.
    , edDrivers :: !SignalDriverMap
      -- ^ Resolved multi-driver signal map.
    , edTraceMap :: !TraceMap
      -- ^ Signal\/variable trace descriptors.
    , edGlobalSyms :: !(Map.Map HierarchicalName MemIndex)
      -- ^ Hierarchical signal\/quantity symbol table mapped to static register slots.
    , edInitialValues :: !(Map.Map MemIndex Value)
      -- ^ Static initial register values.
    , edAttributes :: !(Map.Map (HierarchicalName, Text) Value)
      -- ^ Evaluated user-defined attributes.
    , edAMS :: !ElabAMSData
      -- ^ VHDL-AMS analog\/mixed-signal metadata.
    }
    deriving (Show)
