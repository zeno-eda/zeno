{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.FST
-- Description : VM MemoryPool Fast Signal Trace (FST) writer interface
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Exposes high-level simulation trace generation logic. Translates Zeno
-- simulation state modifications and memory updates directly from unboxed
-- 'MemoryPool' storage into FST trace blocks without boxing overhead.
module Zeno.Execution.FST
    ( initFST
    , dumpFST
    , closeFST
    )
where

import Control.Monad (foldM, when)
import Data.Array (Array, accumArray, bounds, listArray, (!))
import Data.Array.IO (IOUArray, newArray)
import Data.Bits (shiftL, shiftR, testBit, (.&.))
-- External libraries
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (forM_, mapM_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', transpose)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO
    ( Handle
    , IOMode (ReadWriteMode)
    , hClose
    , openBinaryFile
    )
import System.IO.Unsafe (unsafePerformIO)
-- Standard libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
-- Zeno modules
import Zeno.Elaboration.IR
    ( Delta
    , MemIndex
    , Time
    , TraceEnumLit (..)
    , TraceMap
    , TraceRecordField (..)
    , TraceSignal (..)
    , TraceType (..)
    , Value (..)
    , VecRepKind (..)
    , fromBitVector
    , fromLogicVector
    , isTraceBitLike
    , isTraceLogicEnum
    , traceEnumLitToText
    , traceTypeLen
    )
import Zeno.Execution.Types
    ( MemoryPool (..)
    , readMemPool
    , pattern TagArray
    , pattern TagBit
    , pattern TagBitVector
    , pattern TagBool
    , pattern TagEnum
    , pattern TagInt
    , pattern TagLogic
    , pattern TagLogicVector
    , pattern TagReal
    , pattern TagTime
    , pattern TagVecArrayBit
    , pattern TagVecArrayLogic
    , pattern TagVecBit
    , pattern TagVecLogic
    )
import Zeno.FST.Geometry
    ( SignalGeometry (..)
    , encodeGeom
    , writeGeometryLbs
    )
import Zeno.FST.Header (finalizeHeader, writeHeader)
import Zeno.FST.Hierarchy
    ( encodeEnumTableB
    , encodeEnumTableRefB
    , encodeScopeB
    , encodeUpscopeB
    , encodeVar2B
    , encodeVarB
    , writeHierarchyLbs
    )
import Zeno.FST.Types
    ( EnumHandle
    , ScopeType (..)
    , SupplementalDataType (..)
    , SupplementalVarType (..)
    , VarDir (..)
    , VarHandle
    , VarType (..)
    )
import Zeno.FST.VCDATA
    ( VCDATASession
    , emitIfChangedBit
    , emitIfChangedReal
    , emitIfChangedVecPtr
    , emitTimeStep
    , ensureScratchPtr
    , finalizeVCDATA
    , newVCDATASession
    )
import Zeno.Lowering.Vector
    ( VecArraySlotInfo (..)
    , VecLayout (..)
    )

-- | Flattened leaf handle descriptor for zero-allocation FST dumping.
data FSTLeafHandle = FSTLeafHandle
    { flhHandle :: !VarHandle
      -- ^ Assigned FST handle
    , flhValOff :: !Int
      -- ^ Byte offset in FST curval snapshot
    , flhBitLen :: !Int
      -- ^ Signal width in bits
    , flhType :: !TraceType
      -- ^ Signal trace type descriptor
    , flhIsLogicEnum :: !Bool
      -- ^ True when enum uses 9-state IEEE logic
    }

-- | Per-slot FST dump entry for O(1) 'MemoryPool' extraction.
data FSTSlotEntry
    = -- | Scalar, logic/bit, real, or packed vector stored directly at slot.
      EntryScalar !MemIndex !FSTLeafHandle
    | -- | 1D array or SoA record-array column with per-element handles and a
      -- lazy 'Word64' diff cache for unboxed 'TagVecArray*' pools.
      EntryArray
        !MemIndex
        !(Array Int FSTLeafHandle)
        !(IORef (Maybe (VecArraySlotInfo, IOUArray Int Word64, IORef Bool)))
    | -- | Fallback for nested non-flattened composite signals.
      EntryFallback !MemIndex !FSTVarInfo !TraceType

-- | Global state of an active FST trace file.
data ActiveFST = ActiveFST
    { afHandle :: !Handle
      -- ^ Open output handle
    , afSession :: !VCDATASession
      -- ^ Active VCDATA session
    , afMaxHandle :: !Word64
      -- ^ Total registered handles
    , afNumScopes :: !Word64
      -- ^ Total registered scopes
    , afNumVars :: !Word64
      -- ^ Total emitted variables
    , afGeomsLbs :: !BSL.ByteString
      -- ^ Encoded geometry payload bytes
    , afTokensLbs :: !BSL.ByteString
      -- ^ Encoded hierarchy token bytes
    , afHasSignals :: !Bool
      -- ^ True if design has signals
    , afAllEntries :: ![FSTSlotEntry]
      -- ^ Flat initial dump entries
    , afSlotArr :: !(Array MemIndex [FSTSlotEntry])
      -- ^ Slot -> dump entries
    , afMaxSlot :: !Int
      -- ^ Max index in 'afSlotArr'
    }

{-# NOINLINE fstActiveRef #-}
fstActiveRef :: IORef (Maybe ActiveFST)
fstActiveRef = unsafePerformIO $ newIORef Nothing

-- | Hierarchical variable registration tree returned during header walk.
data FSTVarInfo
    = -- | FST handle, curval byte offset, bit width
      ScalarVar !VarHandle !Int !Int
    | -- | Record field name, slot, child descriptor, and field type
      RecordVar ![(T.Text, MemIndex, FSTVarInfo, TraceType)]
    | -- | Per-element descriptors of a dense array
      ArrayVar ![FSTVarInfo]
    | -- | Column base slot, array descriptor, and column array type
      SoARecArrayVar ![(MemIndex, FSTVarInfo, TraceType)]
    | -- | Non-traceable signal (access/file/protected)
      SkipVar
    deriving (Show)

-- | Intermediate scope tree built from flattened 'TraceSignal' paths.
data HierTree = HierTree
    { htSignals :: ![TraceSignal]
      -- ^ Signals declared in this scope
    , htChildren :: !(Map.Map T.Text HierTree)
      -- ^ Child sub-scopes by name
    }
    deriving (Show)

-- | Empty hierarchy tree.
emptyTree :: HierTree
emptyTree = HierTree [] Map.empty

-- | Inserts a signal into the hierarchy tree.
insertSignal :: HierTree -> TraceSignal -> HierTree
insertSignal tree sig = go (tsPath sig) tree
    where
        go [] t = t{htSignals = sig : htSignals t}
        go (p : ps) t =
            let child = Map.findWithDefault emptyTree p (htChildren t)
             in t{htChildren = Map.insert p (go ps child) (htChildren t)}

-- | Builds a hierarchy tree from a trace map.
buildTree :: TraceMap -> HierTree
buildTree = foldl' insertSignal emptyTree

-- | Shared 4KB slice of ASCII 'x' (120) bytes to avoid repeated allocations.
{-# NOINLINE xBytesChunk #-}
xBytesChunk :: BS.ByteString
xBytesChunk = BS.replicate 4096 120

-- | Builder for @n@ uninitialized 'x' bytes in FST curval initialization.
replicateXBuilder :: Int -> BSB.Builder
replicateXBuilder !n
    | n <= 0 = mempty
    | n == 1 = BSB.word8 120
    | n <= 4096 = BSB.byteString (BS.take n xBytesChunk)
    | otherwise = BSB.byteString (BS.replicate n 120)
{-# INLINE replicateXBuilder #-}

-- | Cached 'T.Text' representations of non-negative array indices @0..4095@.
{-# NOINLINE cachedIndexTexts #-}
cachedIndexTexts :: Array Int T.Text
cachedIndexTexts = listArray (0, maxCachedIndex) [T.pack (show i) | i <- [0 .. maxCachedIndex]]
    where
        maxCachedIndex = 4095

-- | Convert an integer index to 'T.Text' without allocation for @0..4095@.
indexToText :: Int -> T.Text
indexToText !i
    | i >= 0 && i <= 4095 = cachedIndexTexts ! i
    | otherwise = T.pack (show i)
{-# INLINE indexToText #-}

-- | Builder accumulator state used when traversing hierarchy scopes.
data RegState = RegState
    { rsNextHandle :: !VarHandle
      -- ^ Next FST handle ID to allocate
    , rsNextEnumHandle :: !EnumHandle
      -- ^ Next enum table handle ID
    , rsEnumTables :: !(Map.Map [TraceEnumLit] EnumHandle)
      -- ^ Deduplicated enum table IDs
    , rsTokens :: !BSB.Builder
      -- ^ Forward-order hierarchy token builder
    , rsGeoms :: !BSB.Builder
      -- ^ Forward-order signal geometry builder
    , rsScopeCount :: !Word64
      -- ^ Emitted scope counter
    , rsVarCount :: !Word64
      -- ^ Emitted variable counter
    , rsInitValues :: !BSB.Builder
      -- ^ Concatenated curval init bytes
    , rsMaxValPos :: !Int
      -- ^ Running curval byte offset
    }

-- | Initial builder state before walking the hierarchy tree.
initialRegState :: RegState
initialRegState =
    RegState
        { rsNextHandle = 1
        , rsNextEnumHandle = 1
        , rsEnumTables = Map.empty
        , rsTokens = mempty
        , rsGeoms = mempty
        , rsScopeCount = 0
        , rsVarCount = 0
        , rsInitValues = mempty
        , rsMaxValPos = 0
        }

-- | Allocate one leaf handle in 'RegState' with encoded tokens, geometry, and init builder.
regLeafWith
    :: BSB.Builder -> BSB.Builder -> Int -> BSB.Builder -> RegState -> (FSTVarInfo, RegState)
regLeafWith tokB geomB valBytes initB s =
    ( ScalarVar h valOff valBytes
    , s
        { rsNextHandle = h + 1
        , rsTokens = rsTokens s <> tokB
        , rsGeoms = rsGeoms s <> geomB
        , rsVarCount = rsVarCount s + 1
        , rsInitValues = rsInitValues s <> initB
        , rsMaxValPos = valOff + valBytes
        }
    )
    where
        !h = rsNextHandle s
        !valOff = rsMaxValPos s
{-# INLINE regLeafWith #-}

-- | Allocate an 8-byte real leaf in 'RegState'.
regRealLeaf :: BSB.Builder -> RegState -> (FSTVarInfo, RegState)
regRealLeaf tokB = regLeafWith tokB (encodeGeom GeomReal) 8 (BSB.word64LE 0)
{-# INLINE regRealLeaf #-}

-- | Flatten registered 'FSTVarInfo' trees into direct per-slot entries.
flattenVarEntries :: MemIndex -> FSTVarInfo -> TraceType -> IO [(MemIndex, FSTSlotEntry)]
flattenVarEntries !idx info vtype = case info of
    SkipVar -> return []
    ScalarVar h valOff bitLen ->
        let !lh = FSTLeafHandle h valOff bitLen vtype (isTraceLogicEnum vtype)
         in return [(idx, EntryScalar idx lh)]
    RecordVar fieldInfos -> do
        nested <- mapM (\(_, fIdx, fInfo, fType) -> flattenVarEntries fIdx fInfo fType) fieldInfos
        return (concat nested)
    SoARecArrayVar fieldArrays -> do
        cols <- mapM (\(fSlot, fInfo, fType) -> flattenVarEntries fSlot fInfo fType) fieldArrays
        return (concat cols)
    ArrayVar elemInfos
        | not (null elemInfos)
        , let !isLogic = isTraceLogicEnum elemType
        , Just (n, leaves) <- extractScalarLeaves 0 [] elemInfos elemType isLogic -> do
            let !leafArr = listArray (0, n - 1) leaves
            cacheRef <- newIORef Nothing
            return [(idx, EntryArray idx leafArr cacheRef)]
        | otherwise ->
            return [(idx, EntryFallback idx info vtype)]
    where
        elemType = case vtype of
            TraceArray _ et _ _ -> et
            _ -> TraceUnknown
        extractScalarLeaves !cnt acc [] _ _ = Just (cnt, reverse acc)
        extractScalarLeaves !cnt acc (ScalarVar h valOff bitLen : rest) et isLogic =
            let !lh = FSTLeafHandle h valOff bitLen et isLogic
             in extractScalarLeaves (cnt + 1) (lh : acc) rest et isLogic
        extractScalarLeaves _ _ _ _ _ = Nothing

-- | Initializes the pure Haskell FST writer.
initFST :: FilePath -> TraceMap -> IO ()
initFST path traceMap = do
    h <- openBinaryFile path ReadWriteMode
    writeHeader h (-18)

    let tree = buildTree traceMap
        (varMap, finalState) = registerHierarchy tree
        !maxH = fromIntegral (rsNextHandle finalState - 1) :: Word64
        !initValBs = BSL.toStrict (BSB.toLazyByteString (rsInitValues finalState))
        !geomsLbs = BSB.toLazyByteString (rsGeoms finalState)
        !tokensLbs = BSB.toLazyByteString (rsTokens finalState)
        !maxV = rsMaxValPos finalState

    session <- newVCDATASession h maxH maxV initValBs

    pairedLists <-
        mapM
            ( \(TraceSignal _ idx vtype _ _) -> case Map.lookup idx varMap of
                Just info -> flattenVarEntries idx info vtype
                Nothing -> return []
            )
            traceMap

    let flatPairs = concat pairedLists
        allEntries = map snd flatPairs
        maxSlot = foldl' (\acc (s, _) -> max acc s) (-1) flatPairs
        slotArr =
            if maxSlot >= 0
                then accumArray (flip (:)) [] (0, maxSlot) [(s, e) | (s, e) <- flatPairs, s >= 0]
                else listArray (0, -1) []
        !_ = BSL.length geomsLbs + BSL.length tokensLbs
        active =
            ActiveFST
                { afHandle = h
                , afSession = session
                , afMaxHandle = maxH
                , afNumScopes = rsScopeCount finalState
                , afNumVars = rsVarCount finalState
                , afGeomsLbs = geomsLbs
                , afTokensLbs = tokensLbs
                , afHasSignals = not (null traceMap)
                , afAllEntries = allEntries
                , afSlotArr = slotArr
                , afMaxSlot = maxSlot
                }

    writeIORef fstActiveRef (Just active)

-- | Traverses the hierarchy tree to construct variable mappings and metadata.
registerHierarchy :: HierTree -> (Map.Map MemIndex FSTVarInfo, RegState)
registerHierarchy root =
    foldl' registerScope (Map.empty, initialRegState) (Map.toList (htChildren root))
    where
        registerScope (acc, s) (name, node) =
            let sScope =
                    s
                        { rsTokens = rsTokens s <> encodeScopeB ScopeVhdlArchitecture name ""
                        , rsScopeCount = rsScopeCount s + 1
                        }
                (acc', s') = foldl' registerSig (acc, sScope) (htSignals node)
                (acc'', s'') = foldl' registerScope (acc', s') (Map.toList (htChildren node))
             in (acc'', s''{rsTokens = rsTokens s'' <> encodeUpscopeB})

        registerSig (acc, s) (TraceSignal path idx vtype _ len) =
            let name = case reverse path of
                    (lastSeg : _) -> lastSeg
                    [] -> "unnamed"
                (info, s') = registerTypeNode name idx vtype len s
             in (Map.insert idx info acc, s')

-- | Registers variable types and records tokens, geometry, and initial values.
registerTypeNode :: T.Text -> MemIndex -> TraceType -> Int -> RegState -> (FSTVarInfo, RegState)
registerTypeNode name baseIdx (TraceRecord fields) _len s =
    (RecordVar (reverse revFields), s'{rsTokens = rsTokens s' <> encodeUpscopeB})
    where
        sScope =
            s
                { rsTokens = rsTokens s <> encodeScopeB ScopeVhdlRecord name ""
                , rsScopeCount = rsScopeCount s + 1
                }
        (revFields, s') = foldl' stepField ([], sScope) fields
        stepField (acc, st) (TraceRecordField fName fOff fType) =
            let fLen = traceTypeLen fType
                fIdx = baseIdx + fOff
                (fInfo, st') = registerTypeNode fName fIdx fType fLen st
             in ((fName, fIdx, fInfo, fType) : acc, st')
registerTypeNode name _baseIdx (TraceEnum literals) len s =
    regLeafWith tokB (encodeGeom (GeomBitVector len)) len (replicateXBuilder len) s1
    where
        (tokB, s1) = case Map.lookup literals (rsEnumTables s) of
            Just eH ->
                ( encodeVarB VarVcdInteger VarDirImplicit name len 0
                    <> encodeEnumTableRefB eH
                , s
                )
            Nothing ->
                let !eH = rsNextEnumHandle s
                    literalNames = map traceEnumLitToText literals
                    literalVals = map indexToText [0 .. length literals - 1]
                    tokNew =
                        encodeEnumTableB "VHDL_ENUM" literalNames literalVals eH
                            <> encodeVarB VarVcdInteger VarDirImplicit name len 0
                            <> encodeEnumTableRefB eH
                    st' =
                        s
                            { rsNextEnumHandle = eH + 1
                            , rsEnumTables = Map.insert literals eH (rsEnumTables s)
                            }
                 in (tokNew, st')
registerTypeNode name baseIdx (TraceArray _ elemType _ mSoALen) len s
    | isTraceBitLike elemType =
        regLeafWith
            (encodeVarB VarVcdReg VarDirImplicit name len 0)
            (encodeGeom (GeomBitVector len))
            len
            (replicateXBuilder len)
            s
    | Just n <- mSoALen =
        let sScope =
                s
                    { rsTokens = rsTokens s <> encodeScopeB ScopeSvArray name ""
                    , rsScopeCount = rsScopeCount s + 1
                    }
            (revLeaves, s') =
                foldl'
                    ( \(acc, st) i ->
                        let (leaves, st') =
                                registerSoAElemLeaves (indexToText i) baseIdx elemType st
                         in (leaves : acc, st')
                    )
                    ([], sScope)
                    [0 .. n - 1]
            grouped =
                [ (fSlot, ArrayVar [info | (_, info, _) <- col], TraceArray True fType n Nothing)
                | col@((fSlot, _, fType) : _) <- transpose (reverse revLeaves)
                ]
         in (SoARecArrayVar grouped, s'{rsTokens = rsTokens s' <> encodeUpscopeB})
    | otherwise =
        let sScope =
                s
                    { rsTokens = rsTokens s <> encodeScopeB ScopeSvArray name ""
                    , rsScopeCount = rsScopeCount s + 1
                    }
            !elemLen = traceTypeLen elemType
            (revInfos, s') =
                foldl'
                    ( \(acc, st) i ->
                        let (info, st') =
                                registerTypeNode (indexToText i) (baseIdx + i) elemType elemLen st
                         in (info : acc, st')
                    )
                    ([], sScope)
                    [0 .. len - 1]
         in (ArrayVar (reverse revInfos), s'{rsTokens = rsTokens s' <> encodeUpscopeB})
registerTypeNode name _baseIdx TraceQuantity _len s =
    regRealLeaf
        (encodeVar2B VarVcdReal VarDirImplicit name 8 0 "real" SuppVarSignal SuppDataReal)
        s
registerTypeNode _ _baseIdx TraceSkip _len s = (SkipVar, s)
registerTypeNode name _baseIdx _ _len s =
    regRealLeaf (encodeVarB VarVcdReal VarDirImplicit name 8 0) s

-- | Register leaves for a single SoA record-array element under @name@,
-- returning @(leafSlot, leafVarInfo, leafType)@ in flat slot order.
registerSoAElemLeaves
    :: T.Text
    -> MemIndex
    -> TraceType
    -> RegState
    -> ([(MemIndex, FSTVarInfo, TraceType)], RegState)
registerSoAElemLeaves name baseIdx (TraceRecord fields) s =
    (concat (reverse revLeafGroups), s'{rsTokens = rsTokens s' <> encodeUpscopeB})
    where
        sScope =
            s
                { rsTokens = rsTokens s <> encodeScopeB ScopeVhdlRecord name ""
                , rsScopeCount = rsScopeCount s + 1
                }
        (revLeafGroups, s') = foldl' stepField ([], sScope) fields
        stepField (acc, st) (TraceRecordField fName fOff fType) =
            let (subLeaves, st') = registerSoAElemLeaves fName (baseIdx + fOff) fType st
             in (subLeaves : acc, st')
registerSoAElemLeaves name leafSlot leafType s =
    ([(leafSlot, info, leafType)], s')
    where
        (info, s') = registerTypeNode name leafSlot leafType (traceTypeLen leafType) s

-- | Converts an IEEE-1164 9-state encoding byte to its ASCII character.
{-# INLINE ieee9ToAscii #-}
ieee9ToAscii :: Word8 -> Word8
ieee9ToAscii 0 = 85 -- 'U'
ieee9ToAscii 1 = 88 -- 'X'
ieee9ToAscii 2 = 48 -- '0'
ieee9ToAscii 3 = 49 -- '1'
ieee9ToAscii 4 = 90 -- 'Z'
ieee9ToAscii 5 = 87 -- 'W'
ieee9ToAscii 6 = 76 -- 'L'
ieee9ToAscii 7 = 72 -- 'H'
ieee9ToAscii _ = 45 -- '-'

-- | Converts a single bit word byte into ASCII '0' or '1'.
{-# INLINE bitByteToAscii #-}
bitByteToAscii :: Word8 -> Word8
bitByteToAscii !b = if (b .&. 1) /= 0 then 49 else 48

-- | Records the current state of the memory pool for tracing without boxing.
dumpFST :: Time -> Delta -> MemoryPool -> Maybe IS.IntSet -> IO ()
dumpFST time delta mem mActiveSigs = do
    mActive <- readIORef fstActiveRef
    case mActive of
        Nothing -> return ()
        Just active -> when (afHasSignals active) $ do
            let !fstTime = fromIntegral time * 1000000 + fromIntegral delta :: Word64
                !session = afSession active
                !maxSlot = afMaxSlot active
                !slotArr = afSlotArr active
            emitTimeStep session fstTime
            case mActiveSigs of
                Nothing -> forM_ (afAllEntries active) (dumpEntry session mem)
                Just activeSigs ->
                    IS.foldl'
                        ( \acc !idx -> do
                            acc
                            when (idx >= 0 && idx <= maxSlot) $
                                forM_ (slotArr ! idx) (dumpEntry session mem)
                        )
                        (return ())
                        activeSigs

-- | Write @blen@ bits of an unsigned/signed 64-bit word MSB-first into @ptr@.
{-# INLINE writeWordBitsPtr #-}
writeWordBitsPtr :: Ptr Word8 -> Int -> Word64 -> IO ()
writeWordBitsPtr !ptr !blen !val = go 0
    where
        go !i
            | i >= blen = return ()
            | otherwise = do
                let !sh = blen - 1 - i
                    !b = if sh < 64 && testBit val sh then (49 :: Word8) else 48
                pokeByteOff ptr i b
                go (i + 1)

-- | Write @blen@ ASCII bits from an unboxed 'VecBit' word pool into @ptr@.
writeVecBitPtr :: IOUArray Int Word64 -> Int -> Int -> Int -> Ptr Word8 -> IO ()
writeVecBitPtr !vWords !wOff !maxBits !blen !ptr = go 0
    where
        !n = min maxBits blen
        go !k
            | k >= blen = return ()
            | k >= n = pokeByteOff ptr k (120 :: Word8) >> go (k + 1)
            | otherwise = do
                !w <- unsafeReadArray vWords (wOff + (k `shiftR` 6))
                pokeByteOff ptr k (if testBit w (k .&. 63) then (49 :: Word8) else 48)
                go (k + 1)

-- | Write @blen@ ASCII logic chars from an unboxed 'VecLogic' word pool into
-- @ptr@, reading each 64-bit word once per 16 nibbles.
writeVecLogicPtr :: IOUArray Int Word64 -> Int -> Int -> Int -> Ptr Word8 -> IO ()
writeVecLogicPtr !vWords !wOff !maxElems !blen !ptr = goWord 0
    where
        !n = min maxElems blen
        goWord !base
            | base >= n = padTail base
            | otherwise = do
                !w <- unsafeReadArray vWords (wOff + (base `shiftR` 4))
                let !end = min n (base + 16)
                nibLoop base end w
                goWord end
        nibLoop !k !end !curW
            | k >= end = return ()
            | otherwise = do
                pokeByteOff ptr k (ieee9ToAscii (fromIntegral (curW .&. 0xF)))
                nibLoop (k + 1) end (curW `shiftR` 4)
        padTail !k
            | k >= blen = return ()
            | otherwise = pokeByteOff ptr k (120 :: Word8) >> padTail (k + 1)

-- | Write @blen@ mapped bytes from a 'BS.ByteString' into @ptr@, padding with 'x'.
writeBsMappedPtr :: (Word8 -> Word8) -> Ptr Word8 -> Int -> BS.ByteString -> IO ()
writeBsMappedPtr f !ptr !blen !bs = go 0
    where
        !n = min (BS.length bs) blen
        go !k
            | k >= blen = return ()
            | k >= n = pokeByteOff ptr k (120 :: Word8) >> go (k + 1)
            | otherwise = do
                pokeByteOff ptr k (f (BS.index bs k))
                go (k + 1)

-- | Dump a single pre-flattened 'FSTSlotEntry' directly from 'MemoryPool'.
{-# INLINE dumpEntry #-}
dumpEntry :: VCDATASession -> MemoryPool -> FSTSlotEntry -> IO ()
dumpEntry session mem (EntryScalar !idx !lh) =
    dumpScalarSlot session mem idx lh
dumpEntry session mem (EntryArray !idx !leafArr !cacheRef) =
    dumpArraySlot session mem idx leafArr cacheRef
dumpEntry session mem (EntryFallback !idx !info !vtype) =
    readMemPool mem idx >>= dumpFallbackValue session info vtype

-- | Zero-allocation extraction and change emission for a scalar or vector leaf.
dumpScalarSlot :: VCDATASession -> MemoryPool -> MemIndex -> FSTLeafHandle -> IO ()
dumpScalarSlot session mem !idx !lh = do
    tag <- unsafeReadArray (mpTags mem) idx
    case tag of
        TagVecLogic -> dumpVecSlot True
        TagVecBit -> dumpVecSlot False
        TagLogic -> dumpScalarInt tag
        TagBit -> dumpScalarInt tag
        TagBool -> dumpScalarInt tag
        TagEnum -> dumpScalarInt tag
        TagInt -> dumpScalarInt tag
        TagTime -> dumpScalarInt tag
        TagReal -> do
            r <- unsafeReadArray (mpReals mem) idx
            emitIfChangedReal session h valOff r
        TagLogicVector -> unsafeReadArray (mpCompos mem) idx >>= emitBoxedLeaf session lh
        TagBitVector -> unsafeReadArray (mpCompos mem) idx >>= emitBoxedLeaf session lh
        TagArray -> unsafeReadArray (mpCompos mem) idx >>= emitBoxedLeaf session lh
        _ -> readMemPool mem idx >>= emitBoxedLeaf session lh
    where
        !h = flhHandle lh
        !valOff = flhValOff lh
        !bitLen = flhBitLen lh

        dumpVecSlot :: Bool -> IO ()
        dumpVecSlot !isLogic = do
            !wOff <- unsafeReadArray (mpVecWordOff mem) idx
            when (wOff >= 0 && bitLen > 0) $
                if bitLen == 1
                    then do
                        !w <- unsafeReadArray (mpVecWords mem) wOff
                        let !b
                                | isLogic = ieee9ToAscii (fromIntegral (w .&. 0xF))
                                | testBit w 0 = 49
                                | otherwise = 48
                        emitIfChangedBit session h valOff b
                    else do
                        !wc <- unsafeReadArray (mpVecWordCnt mem) idx
                        ptr <- ensureScratchPtr session bitLen
                        if isLogic
                            then writeVecLogicPtr (mpVecWords mem) wOff (wc * 16) bitLen ptr
                            else writeVecBitPtr (mpVecWords mem) wOff (wc * 64) bitLen ptr
                        emitIfChangedVecPtr session h valOff bitLen ptr

        dumpScalarInt :: Word8 -> IO ()
        dumpScalarInt !tag = do
            raw <- unsafeReadArray (mpInts mem) idx
            if bitLen == 1
                then
                    let !b
                            | tag == TagLogic = ieee9ToAscii (fromIntegral (raw .&. 0xF))
                            | tag == TagBit = if (raw .&. 1) /= 0 then 49 else 48
                            | tag == TagBool = if raw /= 0 then 49 else 48
                            | tag == TagEnum && flhIsLogicEnum lh =
                                ieee9ToAscii (fromIntegral (raw .&. 0xF))
                            | testBit (fromIntegral raw :: Word64) 0 = 49
                            | otherwise = 48
                     in emitIfChangedBit session h valOff b
                else do
                    ptr <- ensureScratchPtr session bitLen
                    writeWordBitsPtr ptr bitLen (fromIntegral raw)
                    emitIfChangedVecPtr session h valOff bitLen ptr

-- | Zero-allocation element-wise diff & emit for 1D arrays and SoA columns.
dumpArraySlot
    :: VCDATASession
    -> MemoryPool
    -> MemIndex
    -> Array Int FSTLeafHandle
    -> IORef (Maybe (VecArraySlotInfo, IOUArray Int Word64, IORef Bool))
    -> IO ()
dumpArraySlot session mem !idx !leafArr !cacheRef = do
    tag <- unsafeReadArray (mpTags mem) idx
    case tag of
        TagVecArrayLogic -> dumpVecArray
        TagVecArrayBit -> dumpVecArray
        TagArray -> do
            val <- unsafeReadArray (mpCompos mem) idx
            case val of
                VArray elems -> emitElemList 0 elems
                _ -> return ()
        TagVecLogic -> dumpPackedArray True
        TagVecBit -> dumpPackedArray False
        _ -> do
            val <- readMemPool mem idx
            case val of
                VArray elems -> emitElemList 0 elems
                VLogicVector bs -> emitMappedVecBytes ieee9ToAscii bs
                VBitVector bs -> emitMappedVecBytes bitByteToAscii bs
                _ -> return ()
    where
        !arrLen = snd (bounds leafArr) + 1

        dumpVecArray :: IO ()
        dumpVecArray = do
            cached <- lookupVecArrayCache
            case cached of
                Nothing -> return ()
                Just (info, prevWords, initRef) -> do
                    prevReady <- readIORef initRef
                    when (not prevReady) $ writeIORef initRef True
                    let !vWords = mpVecWords mem
                        !base = vaiWordOff info
                        !ew = vaiElemWidth info
                        !ewc = vaiElemWords info
                        !n = min arrLen (vaiArrayLen info)
                        !isLogic = vaiKind info == VecLogic
                        loopElems !i
                            | i >= n = return ()
                            | otherwise = do
                                let !pOff = i * ewc
                                    !eOff = base + pOff
                                    !lh = leafArr ! i
                                changed <-
                                    checkAndCopyArrElem vWords eOff prevWords pOff ewc prevReady
                                when changed $ emitElem isLogic vWords ew lh eOff
                                loopElems (i + 1)
                    loopElems 0

        lookupVecArrayCache = do
            mCached <- readIORef cacheRef
            case mCached of
                Just c -> return (Just c)
                Nothing -> case IM.lookup idx (vlVecArrays (mpVecLayout mem)) of
                    Nothing -> return Nothing
                    Just info -> do
                        prevWords <- newArray (0, max 0 (vaiTotalWords info - 1)) 0
                        initRef <- newIORef False
                        let !c = (info, prevWords, initRef)
                        writeIORef cacheRef (Just c)
                        return (Just c)

        checkAndCopyArrElem !vWords !eOff !prevWords !pOff !ewc !prevReady
            | ewc == 1 = do
                !w0 <- unsafeReadArray vWords eOff
                !p0 <- unsafeReadArray prevWords pOff
                if not prevReady || w0 /= p0
                    then unsafeWriteArray prevWords pOff w0 >> return True
                    else return False
            | ewc == 2 = do
                !w0 <- unsafeReadArray vWords eOff
                !p0 <- unsafeReadArray prevWords pOff
                !w1 <- unsafeReadArray vWords (eOff + 1)
                !p1 <- unsafeReadArray prevWords (pOff + 1)
                if not prevReady || w0 /= p0 || w1 /= p1
                    then do
                        unsafeWriteArray prevWords pOff w0
                        unsafeWriteArray prevWords (pOff + 1) w1
                        return True
                    else return False
            | otherwise = checkAndCopyWords vWords eOff prevWords pOff ewc prevReady

        emitElem !isLogic !vWords !ew !lh !eOff =
            when (elemBits > 0) $
                if elemBits == 1
                    then do
                        !w <- unsafeReadArray vWords eOff
                        let !b
                                | isLogic = ieee9ToAscii (fromIntegral (w .&. 0xF))
                                | testBit w 0 = 49
                                | otherwise = 48
                        emitIfChangedBit session (flhHandle lh) (flhValOff lh) b
                    else do
                        ptr <- ensureScratchPtr session elemBits
                        if isLogic
                            then writeVecLogicPtr vWords eOff ew elemBits ptr
                            else writeVecBitPtr vWords eOff ew elemBits ptr
                        emitIfChangedVecPtr session (flhHandle lh) (flhValOff lh) elemBits ptr
            where
                !elemBits = flhBitLen lh

        dumpPackedArray !isLogic = do
            !wOff <- unsafeReadArray (mpVecWordOff mem) idx
            when (wOff >= 0) $ do
                !wc <- unsafeReadArray (mpVecWordCnt mem) idx
                let !perWord = if isLogic then 16 else 64
                    !maxElems = min arrLen (wc * perWord)
                    !vWords = mpVecWords mem
                    go !i
                        | i >= maxElems = return ()
                        | otherwise = do
                            let !wordOff = wOff + (i `shiftR` (if isLogic then 4 else 6))
                                !lh = leafArr ! i
                            !w <- unsafeReadArray vWords wordOff
                            let !b
                                    | isLogic =
                                        let !nib =
                                                fromIntegral
                                                    ((w `shiftR` ((i .&. 15) `shiftL` 2)) .&. 0xF)
                                                    :: Word8
                                         in ieee9ToAscii nib
                                    | testBit w (i .&. 63) = 49
                                    | otherwise = 48
                            emitIfChangedBit session (flhHandle lh) (flhValOff lh) b
                            go (i + 1)
                go 0

        checkAndCopyWords !srcArr !sOff !dstArr !dOff !cnt !prevReady = go 0 (not prevReady)
            where
                go !k !chg
                    | k >= cnt = return chg
                    | otherwise = do
                        !sw <- unsafeReadArray srcArr (sOff + k)
                        !dw <- unsafeReadArray dstArr (dOff + k)
                        if chg || sw /= dw
                            then unsafeWriteArray dstArr (dOff + k) sw >> go (k + 1) True
                            else go (k + 1) False

        emitElemList !i (x : xs)
            | i < arrLen = do
                emitBoxedLeaf session (leafArr ! i) x
                emitElemList (i + 1) xs
        emitElemList _ _ = return ()

        emitMappedVecBytes f !bs = go 0
            where
                !lim = min arrLen (BS.length bs)
                go !i
                    | i >= lim = return ()
                    | otherwise = do
                        let !lh = leafArr ! i
                        emitIfChangedBit session (flhHandle lh) (flhValOff lh) (f (BS.index bs i))
                        go (i + 1)

-- | Fallback recursive emission for nested non-flattened composite signals.
dumpFallbackValue :: VCDATASession -> FSTVarInfo -> TraceType -> Value -> IO ()
dumpFallbackValue _ SkipVar _ _ = return ()
dumpFallbackValue session (ScalarVar h valOff len) vtype val =
    emitBoxedLeaf session (FSTLeafHandle h valOff len vtype (isTraceLogicEnum vtype)) val
dumpFallbackValue session (ArrayVar elemInfos) vtype val =
    mapM_ (\(info, v) -> dumpFallbackValue session info elemType v) (zip elemInfos vals)
    where
        elemType = case vtype of
            TraceArray _ et _ _ -> et
            _ -> TraceUnknown
        vals = case val of
            VArray xs -> xs
            VLogicVector _ -> fromLogicVector val
            VBitVector _ -> fromBitVector val
            _ -> []
dumpFallbackValue _ _ _ _ = return ()

-- | Emit a boxed 'Value' leaf into 'VCDATASession' with byte-level diffing.
emitBoxedLeaf :: VCDATASession -> FSTLeafHandle -> Value -> IO ()
emitBoxedLeaf session !lh val = case val of
    VReal r -> emitIfChangedReal session h valOff r
    VTime t -> emitWord (fromIntegral t)
    VInt i -> emitWord (fromIntegral i)
    VBool b -> emitIfChangedBit session h valOff (if b then 49 else 48)
    VEnum i -> emitEnumWord i
    VLogic l -> emitEnumWord (fromEnum l)
    VBit b -> emitIfChangedBit session h valOff (bitByteToAscii b)
    VArray vals -> emitBitLikeArray vals
    VLogicVector bs -> emitBitLikeBs ieee9ToAscii bs
    VBitVector bs -> emitBitLikeBs bitByteToAscii bs
    _ -> return ()
    where
        !h = flhHandle lh
        !valOff = flhValOff lh
        !bitLen = flhBitLen lh

        emitWord :: Word64 -> IO ()
        emitWord !w
            | bitLen == 1 = emitIfChangedBit session h valOff (if testBit w 0 then 49 else 48)
            | bitLen > 1 = do
                ptr <- ensureScratchPtr session bitLen
                writeWordBitsPtr ptr bitLen w
                emitIfChangedVecPtr session h valOff bitLen ptr
            | otherwise = return ()

        emitEnumWord :: Int -> IO ()
        emitEnumWord !i
            | bitLen == 1 && flhIsLogicEnum lh =
                emitIfChangedBit session h valOff (ieee9ToAscii (fromIntegral (i .&. 0xF)))
            | bitLen == 1 =
                emitIfChangedBit
                    session
                    h
                    valOff
                    (if testBit (fromIntegral i :: Word64) 0 then 49 else 48)
            | otherwise = emitWord (fromIntegral i)

        emitBitLikeArray vals = case flhType lh of
            TraceArray _ elemType _ _ | isTraceBitLike elemType && bitLen > 0 -> do
                ptr <- ensureScratchPtr session bitLen
                writeValBitsPtr elemType ptr bitLen vals
                if bitLen == 1
                    then peekByteOff ptr 0 >>= emitIfChangedBit session h valOff
                    else emitIfChangedVecPtr session h valOff bitLen ptr
            _ -> return ()

        emitBitLikeBs f bs = case flhType lh of
            TraceArray _ elemType _ _
                | isTraceBitLike elemType && bitLen > 0 ->
                    if bitLen == 1
                        then
                            let !b = if BS.length bs >= 1 then f (BS.index bs 0) else 120
                             in emitIfChangedBit session h valOff b
                        else do
                            ptr <- ensureScratchPtr session bitLen
                            writeBsMappedPtr f ptr bitLen bs
                            emitIfChangedVecPtr session h valOff bitLen ptr
            _ -> return ()

        writeValBitsPtr !elemType !ptr !len xs = go 0 xs
            where
                go !k _ | k >= len = return ()
                go !k [] = pokeByteOff ptr k (120 :: Word8) >> go (k + 1) []
                go !k (v : rest) = pokeByteOff ptr k (valueToBitByte elemType v) >> go (k + 1) rest

-- | Translates a scalar bit/enum 'Value' into its ASCII representation byte.
valueToBitByte :: TraceType -> Value -> Word8
valueToBitByte (TraceEnum literals) (VEnum i)
    | i >= 0
    , (lit : _) <- drop i literals = case lit of
        TraceEnumChar c
            | c `elem` ("01XZHWUL-" :: String) -> fromIntegral (fromEnum c)
            | c `elem` ("xzhwul" :: String) -> fromIntegral (fromEnum c)
        TraceEnumId "false" -> 48
        TraceEnumId "true" -> 49
        _ -> 88
    | otherwise = 88
valueToBitByte _ (VLogic l) = ieee9ToAscii (fromIntegral (fromEnum l))
valueToBitByte _ (VBit b) = bitByteToAscii b
valueToBitByte _ _ = 88

-- | Closes the FST file, flushing trailing sections, geometry, and hierarchy.
closeFST :: IO ()
closeFST = do
    mActive <- readIORef fstActiveRef
    case mActive of
        Nothing -> return ()
        Just active -> do
            let h = afHandle active
            (startTime, endTime, sectionCount) <- finalizeVCDATA (afSession active)
            writeGeometryLbs h (afMaxHandle active) (afGeomsLbs active)
            writeHierarchyLbs h (afTokensLbs active)
            finalizeHeader
                h
                startTime
                endTime
                (afNumScopes active)
                (afNumVars active)
                (afMaxHandle active)
                sectionCount
            hClose h
            writeIORef fstActiveRef Nothing
