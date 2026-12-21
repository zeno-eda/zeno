{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.Composite
-- Description : Composite value operations, slices, memory pool dereferencing, and tag patterns
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides centralized operations for composite and slice manipulation,
-- memory pool dereferencing, boundary condition checking, and memory tag patterns.
module Zeno.Execution.Composite
    ( -- * Unboxed Memory Pool Tags
      pattern TagNull
    , pattern TagInt
    , pattern TagBool
    , pattern TagReal
    , pattern TagEnum
    , pattern TagTime
    , pattern TagString
    , pattern TagArray
    , pattern TagRecord
    , pattern TagFile
    , pattern TagProtected
    , pattern TagLogicVector
    , pattern TagBit
    , pattern TagLogic
    , pattern TagBitVector

      -- * Slicing Types & Functions
    , SliceRange (..)
    , computeSliceRange
    , extractSliceVal
    , fitSliceBS
    , fitSliceList
    , spliceBS
    , spliceList
    , isDefaultContainer
    , applySliceUpdateVal
    , updateList

      -- * Dereferencing & Condition Checking
    , derefMemIO
    , derefRegM
    , isConditionTrueIO
    , isConditionTrueM

      -- * Array & Memory Pool Accessors
    , getIntValue
    , getIntFromMem
    , withIntFromMem
    , getArrFromMem
    , getRecFromMem
    , calcArrayAttr
    , applyStoreArrayVal
    , applyStoreArrayFast

      -- * Value Merging & Cleanup
    , mergeValues
    , hasUnassigned
    , cleanLogicBs
    , cleanUnassigned
    , mergeSignalEvents
    , mergeSignalValues
    , scheduleNextDeltaSignal
    , scheduleNextDeltaComposite
    , scheduleNextDeltaScalar
    , fastEqValues
    , assignCombCompositeIO
    , assignCombSliceIO
    , execLoadArrayIO
    , execLoadArrayAttrIO
    )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Array.IO (readArray, writeArray)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.IORef (readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word8)

import Zeno.Compat.IO
    ( fastPtrEq
    , setByteString
    , spliceByteString
    , unsafeReadArray
    , unsafeWriteArray
    )
import Zeno.Elaboration.IR
    ( ArrayAttrKind (..)
    , Logic9 (..)
    , MemIndex
    , Value (..)
    , conditionLogic9
    , eqValues
    , isTrue
    , logic9ToWord8
    )
import Zeno.Execution.Monad (SimM, readReg, resolveIdxM)
import Zeno.Execution.Types
    ( Event (..)
    , MemoryPool (..)
    , allocGCHeap
    , getGCHeapBounds
    , readGCHeap
    , readMemPool
    , valFromTagInt
    , writeMemPool
    , pattern TagArray
    , pattern TagBit
    , pattern TagBitVector
    , pattern TagBool
    , pattern TagEnum
    , pattern TagFile
    , pattern TagHeapRef
    , pattern TagInt
    , pattern TagLogic
    , pattern TagLogicVector
    , pattern TagNull
    , pattern TagProtected
    , pattern TagReal
    , pattern TagRecord
    , pattern TagString
    , pattern TagTime
    , pattern TagVecBit
    , pattern TagVecLogic
    )
import Zeno.Lowering.Vector (VecLayout (..), VecSlotInfo (..))

-- =============================================================================
-- Pointer Dereferencing & Condition Checking
-- =============================================================================

{-# INLINE derefMemIO #-}
derefMemIO :: MemoryPool -> Value -> IO Value
derefMemIO mem (VHeapRef href) = readGCHeap (mpHeap mem) href 0
derefMemIO _ v = return v

{-# INLINE derefRegM #-}
derefRegM :: MemIndex -> SimM Value
derefRegM idx = do
    v <- readReg idx
    mem <- ask
    liftIO $ derefMemIO mem v

-- | Evaluate whether a condition register is true based on its unboxed tag or pool value.
{-# INLINE isConditionTrueIO #-}
isConditionTrueIO :: MemoryPool -> MemIndex -> IO Bool
isConditionTrueIO mem !rCond
    | rCond >= 0 = do
        tag <- unsafeReadArray (mpTags mem) rCond
        case tag of
            TagInt -> (/= 0) <$> unsafeReadArray (mpInts mem) rCond
            TagBool -> (/= 0) <$> unsafeReadArray (mpInts mem) rCond
            TagEnum -> do
                val <- unsafeReadArray (mpInts mem) rCond
                return (val == 1 || val == 3 || val == 7)
            TagBit -> (== 1) <$> unsafeReadArray (mpInts mem) rCond
            TagLogic -> do
                val <- unsafeReadArray (mpInts mem) rCond
                return (val == 3 || val == 7)
            _ -> do
                v <- readMemPool mem rCond
                case v of
                    VBit b -> return (b == 1)
                    VLogic l -> return (conditionLogic9 l)
                    _ -> return (isTrue v)
    | otherwise = do
        tag <- readArray (mpTags mem) rCond
        case tag of
            TagInt -> (/= 0) <$> readArray (mpInts mem) rCond
            TagBool -> (/= 0) <$> readArray (mpInts mem) rCond
            TagEnum -> do
                val <- readArray (mpInts mem) rCond
                return (val == 1 || val == 3 || val == 7)
            TagBit -> (== 1) <$> readArray (mpInts mem) rCond
            TagLogic -> do
                val <- readArray (mpInts mem) rCond
                return (val == 3 || val == 7)
            _ -> do
                v <- readMemPool mem rCond
                case v of
                    VBit b -> return (b == 1)
                    VLogic l -> return (conditionLogic9 l)
                    _ -> return (isTrue v)

{-# INLINE isConditionTrueM #-}
isConditionTrueM :: MemIndex -> SimM Bool
isConditionTrueM condIdx = do
    rCond <- resolveIdxM condIdx
    mem <- ask
    liftIO $ isConditionTrueIO mem rCond

-- =============================================================================
-- Array & Container Attributes / Initialization
-- =============================================================================

-- | Calculate standard array boundary attributes for containers.
{-# INLINE calcArrayAttr #-}
calcArrayAttr :: ArrayAttrKind -> Int -> Bool -> Int
calcArrayAttr attrKind len isDownto = case attrKind of
    AttrLength -> len
    AttrLeft -> if isDownto then len - 1 else 0
    AttrRight -> if isDownto then 0 else len - 1
    AttrHigh -> len - 1
    AttrLow -> 0

-- =============================================================================
-- Memory Pool Value Readers
-- =============================================================================

-- | Helper to get integer value from VInt or VEnum
{-# INLINE getIntValue #-}
getIntValue :: Value -> Maybe Int
getIntValue (VInt i) = Just i
getIntValue (VEnum i) = Just i
getIntValue _ = Nothing

{-# INLINE getIntFromMem #-}
getIntFromMem :: MemoryPool -> MemIndex -> IO (Maybe Int)
getIntFromMem mem !idx
    | idx >= 0 = do
        tag <- unsafeReadArray (mpTags mem) idx
        if tag == TagInt || tag == TagEnum
            then Just <$> unsafeReadArray (mpInts mem) idx
            else do
                val <- readMemPool mem idx
                return (getIntValue val)
    | otherwise = do
        tag <- readArray (mpTags mem) idx
        if tag == TagInt || tag == TagEnum
            then Just <$> readArray (mpInts mem) idx
            else do
                val <- readMemPool mem idx
                return (getIntValue val)

-- | Execute a continuation with an unboxed 'Int' read from memory, avoiding
-- 'Maybe' allocation on the fast path.
{-# INLINE withIntFromMem #-}
withIntFromMem :: MemoryPool -> MemIndex -> IO r -> (Int -> IO r) -> IO r
withIntFromMem mem !idx onFail onInt
    | idx >= 0 = do
        tag <- unsafeReadArray (mpTags mem) idx
        if tag == TagInt || tag == TagEnum
            then unsafeReadArray (mpInts mem) idx >>= onInt
            else
                readMemPool mem idx >>= \case
                    VInt i -> onInt i
                    VEnum i -> onInt i
                    _ -> onFail
    | otherwise = do
        tag <- readArray (mpTags mem) idx
        if tag == TagInt || tag == TagEnum
            then readArray (mpInts mem) idx >>= onInt
            else
                readMemPool mem idx >>= \case
                    VInt i -> onInt i
                    VEnum i -> onInt i
                    _ -> onFail

{-# INLINE getArrFromMem #-}
getArrFromMem :: MemoryPool -> MemIndex -> IO Value
getArrFromMem mem !idx
    | idx >= 0 = do
        tag <- unsafeReadArray (mpTags mem) idx
        if tag == TagHeapRef
            then do
                href <- unsafeReadArray (mpInts mem) idx
                readGCHeap (mpHeap mem) href 0
            else
                if tag == TagLogicVector
                    || tag == TagBitVector
                    || tag == TagArray
                    || tag == TagString
                    then unsafeReadArray (mpCompos mem) idx
                    else readMemPool mem idx
    | otherwise = do
        tag <- readArray (mpTags mem) idx
        if tag == TagHeapRef
            then do
                href <- readArray (mpInts mem) idx
                readGCHeap (mpHeap mem) href 0
            else
                if tag == TagLogicVector
                    || tag == TagBitVector
                    || tag == TagArray
                    || tag == TagString
                    then readArray (mpCompos mem) idx
                    else readMemPool mem idx

{-# INLINE getRecFromMem #-}
getRecFromMem :: MemoryPool -> MemIndex -> IO Value
getRecFromMem mem !idx
    | idx >= 0 = do
        tag <- unsafeReadArray (mpTags mem) idx
        if tag == TagHeapRef
            then do
                href <- unsafeReadArray (mpInts mem) idx
                readGCHeap (mpHeap mem) href 0
            else
                if tag == TagRecord || tag == TagProtected
                    then unsafeReadArray (mpCompos mem) idx
                    else readMemPool mem idx
    | otherwise = do
        tag <- readArray (mpTags mem) idx
        if tag == TagHeapRef
            then do
                href <- readArray (mpInts mem) idx
                readGCHeap (mpHeap mem) href 0
            else
                if tag == TagRecord || tag == TagProtected
                    then readArray (mpCompos mem) idx
                    else readMemPool mem idx

{-# INLINE applyStoreArrayVal #-}
applyStoreArrayVal :: Value -> Value -> Value -> Bool -> Value -> Maybe Value
applyStoreArrayVal actualArr vIdx vBase isDownto vSrc = do
    i <- getIntValue vIdx
    b <- getIntValue vBase
    applyStoreArrayFast actualArr i b isDownto vSrc

{-# INLINE applyStoreArrayFast #-}
applyStoreArrayFast :: Value -> Int -> Int -> Bool -> Value -> Maybe Value
applyStoreArrayFast actualArr !i !b !isDownto vSrc =
    let !actualIdx = if isDownto then b - i else i - b
     in case actualArr of
            VLogicVector bs -> do
                val <- case vSrc of
                    VLogic l -> Just (logic9ToWord8 l)
                    VBit bVal -> Just (if bVal /= 0 then 3 else 2)
                    VEnum c -> Just (fromIntegral c)
                    VInt c -> Just (fromIntegral c)
                    VBool True -> Just 3
                    VBool False -> Just 2
                    VNull -> Just 255
                    _ -> Nothing
                if actualIdx >= 0
                    then Just (VLogicVector (setByteString actualIdx val 255 bs))
                    else Just (VLogicVector bs)
            VBitVector bs ->
                let val = case vSrc of
                        VBit bVal -> bVal .&. 1
                        VEnum c -> if c == 3 || c == 1 then 1 else 0
                        VInt c -> if c /= 0 then 1 else 0
                        VBool True -> 1
                        VBool False -> 0
                        VLogic L_1 -> 1
                        VLogic L_H -> 1
                        _ -> 0
                 in if actualIdx >= 0
                        then Just (VBitVector (setByteString actualIdx val 0 bs))
                        else Just (VBitVector bs)
            VNull -> handleNull actualIdx
            VEnum _ -> handleNull actualIdx
            VInt _ -> handleNull actualIdx
            VArray items ->
                let replaceAt :: Int -> Value -> [Value] -> [Value]
                    replaceAt 0 val (_ : xs) = val : xs
                    replaceAt k val (x : xs) | k > 0 = x : replaceAt (k - 1) val xs
                    replaceAt 0 val [] = [val]
                    replaceAt k val [] | k > 0 = VNull : replaceAt (k - 1) val []
                    replaceAt _ _ xs = xs
                    newArr =
                        VArray
                            (if actualIdx >= 0 then replaceAt actualIdx vSrc items else items)
                 in Just newArr
            VString text
                | actualIdx >= 0 && actualIdx < T.length text -> do
                    charVal <- case vSrc of
                        VEnum c -> Just (toEnum c)
                        VInt c -> Just (toEnum c)
                        _ -> Nothing
                    case splitAt actualIdx (T.unpack text) of
                        (before, _ : after) ->
                            Just (VString (T.pack (before ++ [charVal] ++ after)))
                        _ -> Nothing
                | otherwise -> Nothing
            _ -> Nothing
    where
        handleNull :: Int -> Maybe Value
        handleNull targetIdx =
            let len = max (targetIdx + 1) (if isDownto then b + 1 else 1)
                isScalarLogic = case vSrc of
                    VEnum _ -> True
                    VBool _ -> True
                    _ -> False
             in if isScalarLogic
                    then
                        let val = case vSrc of
                                VEnum c -> fromIntegral c
                                VBool True -> 3
                                VBool False -> 2
                                _ -> 0
                            newBs =
                                BS.pack
                                    [if idx == targetIdx then val else 255 | idx <- [0 .. len - 1]]
                         in Just (VLogicVector newBs)
                    else
                        let newItems =
                                [if idx == targetIdx then vSrc else VNull | idx <- [0 .. len - 1]]
                         in Just (VArray newItems)

-- =============================================================================
-- Slicing and Splicing Operations
-- =============================================================================

fitSliceBS :: Int -> Word8 -> BS.ByteString -> BS.ByteString
fitSliceBS len pad bs
    | l == len = bs
    | l > len = BS.take len bs
    | otherwise = BS.concat [bs, BS.replicate (len - l) pad]
    where
        l = BS.length bs

fitSliceList :: Int -> a -> [a] -> [a]
fitSliceList len pad xs
    | l == len = xs
    | l > len = take len xs
    | otherwise = xs ++ replicate (len - l) pad
    where
        l = length xs

data SliceRange
    = NullSliceRange
    | ValidSliceRange !Int !Int !Bool -- low, len, isReversed

{-# INLINE computeSliceRange #-}
computeSliceRange :: Int -> Int -> Int -> Bool -> Bool -> SliceRange
computeSliceRange s e b isArrayDownto isSliceDownto
    | if isSliceDownto then s < e else s > e = NullSliceRange
    | otherwise =
        let startOffset = if isArrayDownto then b - s else s - b
            endOffset = if isArrayDownto then b - e else e - b
            low = min startOffset endOffset
            high = max startOffset endOffset
            len = high - low + 1
            isRev = startOffset > endOffset
         in ValidSliceRange low len isRev

-- | Extract a slice from a container value using computeSliceRange.
extractSliceVal :: Value -> Int -> Int -> Int -> Bool -> Bool -> Value
extractSliceVal container s e b isArrayDownto isSliceDownto =
    case computeSliceRange s e b isArrayDownto isSliceDownto of
        NullSliceRange -> case container of
            VLogicVector _ -> VLogicVector BS.empty
            VBitVector _ -> VBitVector BS.empty
            VArray _ -> VArray []
            VString _ -> VString T.empty
            _ -> VLogicVector (BS.replicate (abs (s - e) + 1) 0)
        ValidSliceRange low len isRev -> case container of
            VLogicVector bs ->
                let slice = BS.take len (BS.drop low bs)
                    finalSlice = cleanLogicBs $ if isRev then BS.reverse slice else slice
                 in VLogicVector finalSlice
            VBitVector bs ->
                let slice = BS.take len (BS.drop low bs)
                    finalSlice = if isRev then BS.reverse slice else slice
                 in VBitVector finalSlice
            VArray items ->
                let slice = take len (drop low items)
                    finalSlice = if isRev then reverse slice else slice
                 in VArray finalSlice
            VString text ->
                let slice = take len (drop low (T.unpack text))
                    finalSlice = if isRev then reverse slice else slice
                 in VString (T.pack finalSlice)
            _ -> VLogicVector (BS.replicate (abs (s - e) + 1) 0)

spliceBS :: SliceRange -> Word8 -> BS.ByteString -> BS.ByteString -> BS.ByteString
spliceBS NullSliceRange _ bs _ = bs
spliceBS (ValidSliceRange low len isRev) pad bs src =
    spliceByteString low len isRev pad bs src

spliceList :: SliceRange -> a -> [a] -> [a] -> [a]
spliceList NullSliceRange _ items _ = items
spliceList (ValidSliceRange low len isRev) pad items src =
    let curLen = length items
        extendedItems =
            if curLen < low + len then items ++ replicate (low + len - curLen) pad else items
        (before, rest) = splitAt low extendedItems
        (_, after) = splitAt len rest
        normSrc = if isRev then reverse src else src
     in before ++ fitSliceList len pad normSrc ++ after

isDefaultContainer :: Value -> Bool
isDefaultContainer VNull = True
isDefaultContainer (VEnum _) = True
isDefaultContainer (VInt _) = True
isDefaultContainer _ = False

applySliceUpdateVal :: Value -> Value -> Value -> Value -> Bool -> Bool -> Value -> Maybe Value
applySliceUpdateVal vBase vS vE vB isArrayDownto isSliceDownto vSrc =
    case (vBase, getIntValue vS, getIntValue vE, getIntValue vB, vSrc) of
        (v, Just s, Just e, Just b, src)
            | isDefaultContainer v ->
                let baseVal = b
                    high = max s e
                    len =
                        if isArrayDownto
                            then (fromIntegral baseVal + 1)
                            else (fromIntegral high + 1)
                    initCont = case src of
                        VBit _ -> VBitVector (BS.replicate (max 1 len) 0)
                        VBitVector _ -> VBitVector (BS.replicate (max 1 len) 0)
                        _ -> VLogicVector (BS.replicate (max 1 len) 255)
                 in applySliceUpdateVal initCont vS vE vB isArrayDownto isSliceDownto src
        (v, Just s, Just e, Just b, src) ->
            let range = computeSliceRange s e b isArrayDownto isSliceDownto
             in case range of
                    NullSliceRange -> Just v
                    ValidSliceRange low len _ -> case (v, src) of
                        (VArray items, VArray srcSlice) ->
                            Just $ VArray (spliceList range VNull items srcSlice)
                        (VArray items, VBitVector srcSlice) ->
                            let mapped = map (VBit . fromIntegral) (BS.unpack srcSlice)
                             in Just $ VArray (spliceList range (VBit 0) items mapped)
                        (VArray items, VLogicVector srcSlice) ->
                            let mapped = map (VEnum . fromIntegral) (BS.unpack srcSlice)
                             in Just $ VArray (spliceList range (VEnum 0) items mapped)
                        (VArray items, scalar) ->
                            Just $ VArray (spliceList range VNull items (replicate len scalar))
                        (VBitVector bs, VBitVector srcSlice) ->
                            Just $ VBitVector (spliceBS range 0 bs srcSlice)
                        (VBitVector bs, VLogicVector srcSlice) ->
                            let converted =
                                    BS.map
                                        (\w -> if w == 3 || w == 1 || w == 7 then 1 else 0)
                                        srcSlice
                             in Just $ VBitVector (spliceBS range 0 bs converted)
                        (VBitVector bs, VArray srcSlice) ->
                            let toB (VBit w) = w .&. 1
                                toB (VLogic L_1) = 1
                                toB (VLogic L_H) = 1
                                toB (VEnum c) = if c == 3 || c == 1 then 1 else 0
                                toB (VInt c) = if c /= 0 then 1 else 0
                                toB (VBool True) = 1
                                toB _ = 0
                             in Just $ VBitVector (spliceBS range 0 bs (BS.pack (map toB srcSlice)))
                        (VBitVector bs, scalar) ->
                            let byteVal = case scalar of
                                    VBit w -> w .&. 1
                                    VLogic L_1 -> 1
                                    VLogic L_H -> 1
                                    VEnum c -> if c == 3 || c == 1 then 1 else 0
                                    VInt c -> if c /= 0 then 1 else 0
                                    VBool True -> 1
                                    _ -> 0
                             in Just $ VBitVector (spliceBS range 0 bs (BS.replicate len byteVal))
                        (VLogicVector bs, VLogicVector srcSlice) ->
                            Just $ VLogicVector (spliceBS range 255 bs srcSlice)
                        (VLogicVector bs, VBitVector srcSlice) ->
                            let converted = BS.map (\w -> if w /= 0 then 3 else 2) srcSlice
                             in Just $ VLogicVector (spliceBS range 255 bs converted)
                        (VLogicVector bs, VLogic val) ->
                            Just $
                                VLogicVector
                                    (spliceBS range 255 bs (BS.replicate len (logic9ToWord8 val)))
                        (VLogicVector bs, VBit val) ->
                            Just $
                                VLogicVector
                                    ( spliceBS
                                        range
                                        255
                                        bs
                                        (BS.replicate len (if val /= 0 then 3 else 2))
                                    )
                        (VLogicVector bs, VEnum val) ->
                            Just $
                                VLogicVector
                                    (spliceBS range 255 bs (BS.replicate len (fromIntegral val)))
                        (VLogicVector bs, VInt val) ->
                            Just $
                                VLogicVector
                                    (spliceBS range 255 bs (BS.replicate len (fromIntegral val)))
                        (VLogicVector bs, VBool val) ->
                            Just $
                                VLogicVector
                                    ( spliceBS
                                        range
                                        255
                                        bs
                                        (BS.replicate len (if val then 3 else 2))
                                    )
                        (VLogicVector bs, VArray srcSlice) ->
                            let toByteVal = \case
                                    VLogic l -> logic9ToWord8 l
                                    VBit b -> if b == 1 then 3 else 2
                                    VEnum i -> fromIntegral i
                                    VBool True -> 3
                                    VBool False -> 2
                                    VInt i -> fromIntegral i
                                    _ -> 0
                             in Just $
                                    VLogicVector
                                        (spliceBS range 255 bs (BS.pack (map toByteVal srcSlice)))
                        (VString text, VString srcSlice) ->
                            let str = T.unpack text
                                srcStr = T.unpack srcSlice
                             in Just $ VString (T.pack (spliceList range ' ' str srcStr))
                        _ -> Nothing
        _ -> Nothing

updateList :: Int -> a -> [a] -> [a]
updateList _ _ [] = []
updateList 0 v (_ : xs) = v : xs
updateList n v (x : xs) = x : updateList (n - 1) v xs

-- =============================================================================
-- Value Merging & Cleanup
-- =============================================================================

mergeValues :: Value -> Value -> Value
mergeValues (VRecordVal oldMap) (VRecordVal newMap)
    | fastPtrEq oldMap newMap || oldMap == newMap = VRecordVal oldMap
    | otherwise =
        let updateKey k v m =
                case (IM.lookup k oldMap, v) of
                    (_, VNull) -> m
                    (Just oldV, newV)
                        | fastPtrEq oldV newV || oldV == newV -> m
                        | otherwise -> IM.insert k (mergeValues oldV newV) m
                    (Nothing, newV) -> IM.insert k (cleanUnassigned newV) m
         in VRecordVal (IM.foldrWithKey updateKey oldMap newMap)
mergeValues (VLogicVector oldBs) (VLogicVector newBs)
    | fastPtrEq oldBs newBs || oldBs == newBs = VLogicVector oldBs
    | not (BS.elem 255 newBs) && BS.length oldBs == BS.length newBs = VLogicVector newBs
    | otherwise =
        let lenOld = BS.length oldBs
            lenNew = BS.length newBs
         in if lenOld == lenNew
                then
                    let step !i
                            | i >= lenOld = Nothing
                            | otherwise =
                                let !n = BS.index newBs i
                                    !b = if n == 255 then BS.index oldBs i else n
                                 in Just (b, i + 1)
                     in VLogicVector (fst (BS.unfoldrN lenOld step 0))
                else
                    let maxLen = max lenOld lenNew
                        step !i
                            | i >= maxLen = Nothing
                            | otherwise =
                                let !n = if i < lenNew then BS.index newBs i else 255
                                    !o = if i < lenOld then BS.index oldBs i else 255
                                    !b = if n == 255 then o else n
                                 in Just (b, i + 1)
                     in VLogicVector (fst (BS.unfoldrN maxLen step 0))
mergeValues (VLogicVector oldBs) (VArray newItems) =
    let maxLen = max (BS.length oldBs) (length newItems)
        padOld = BS.concat [oldBs, BS.replicate (maxLen - BS.length oldBs) 255]
        padNew = newItems ++ replicate (maxLen - length newItems) VNull
        mergeItem o n = case n of
            VNull -> o
            VLogic l -> logic9ToWord8 l
            VBit b -> if b /= 0 then 3 else 2
            VEnum i -> fromIntegral i
            VInt i -> fromIntegral i
            _ -> o
        merged = BS.pack (zipWith mergeItem (BS.unpack padOld) padNew)
     in VLogicVector merged
mergeValues (VArray oldItems) (VLogicVector newBs) =
    let maxLen = max (length oldItems) (BS.length newBs)
        padOld = oldItems ++ replicate (maxLen - length oldItems) VNull
        padNew = BS.concat [newBs, BS.replicate (maxLen - BS.length newBs) 255]
        mergeItem o n = case (o, n) of
            (o', 255) -> o'
            (_, n') -> VEnum (fromIntegral n')
     in VArray (zipWith mergeItem padOld (BS.unpack padNew))
mergeValues (VArray oldItems) (VArray newItems)
    | oldItems == newItems = VArray oldItems
    | not (hasUnassigned (VArray newItems)) && lenOld == lenNew = VArray newItems
    | lenOld == lenNew =
        VArray (zipWith mergeElem oldItems newItems)
    | otherwise =
        let maxLen = max lenOld lenNew
            padOld = oldItems ++ replicate (maxLen - lenOld) VNull
            padNew = newItems ++ replicate (maxLen - lenNew) VNull
         in VArray (zipWith mergeElem padOld padNew)
    where
        lenOld = length oldItems
        lenNew = length newItems
        mergeElem o VNull = o
        mergeElem o n
            | o == n = o
            | otherwise = mergeValues o n
mergeValues (VLogicVector oldBs) (VInt _) = VLogicVector oldBs
mergeValues (VBitVector oldBs) (VInt _) = VBitVector oldBs
mergeValues (VInt oldI) (VLogicVector _) = VInt oldI
mergeValues (VInt oldI) (VBitVector _) = VInt oldI
mergeValues oldVal newVal =
    if newVal == VNull then oldVal else newVal

hasUnassigned :: Value -> Bool
hasUnassigned (VArray items) = any hasUnassigned items
hasUnassigned (VRecordVal m) = IM.foldr (\v acc -> hasUnassigned v || acc) False m
hasUnassigned (VLogicVector bs) = BS.elem 255 bs
hasUnassigned VNull = True
hasUnassigned _ = False

cleanLogicBs :: BS.ByteString -> BS.ByteString
cleanLogicBs bs =
    if BS.elem 255 bs
        then BS.map (\b -> if b == 255 then 0 else b) bs
        else bs

cleanUnassigned :: Value -> Value
cleanUnassigned (VLogicVector bs) = VLogicVector (cleanLogicBs bs)
cleanUnassigned (VRecordVal m) =
    if any hasUnassigned (IM.elems m)
        then VRecordVal (IM.map cleanUnassigned m)
        else VRecordVal m
cleanUnassigned (VArray items) =
    if any hasUnassigned items
        then VArray (map cleanUnassigned items)
        else VArray items
cleanUnassigned v = v

{-# INLINE mergeSignalValues #-}
mergeSignalValues :: Value -> Value -> Value
mergeSignalValues oldV newV
    | oldV == newV = oldV
    | otherwise = case (oldV, newV) of
        (VRecordVal oldMap, VRecordVal newMap)
            | IM.size newMap == IM.size oldMap && not (hasUnassigned newV) -> newV
            | otherwise -> mergeValues oldV newV
        _ ->
            if hasUnassigned newV
                then mergeValues oldV newV
                else newV

{-# INLINE mergeSignalEvents #-}
mergeSignalEvents :: Event -> Event -> Event
mergeSignalEvents (EventSignalUpdate tgt oldV) (EventSignalUpdate _ newV) =
    EventSignalUpdate tgt (mergeSignalValues oldV newV)
mergeSignalEvents _ newEv = newEv

{-# INLINE scheduleNextDeltaScalar #-}
-- | Schedule an unboxed scalar signal update for the immediate next delta cycle.
scheduleNextDeltaScalar :: MemoryPool -> MemIndex -> Word8 -> Int -> IO ()
scheduleNextDeltaScalar mem !target !tag !val = do
    pending <- unsafeReadArray (mpHasPending mem) target
    if pending == 0
        then do
            curTag <- unsafeReadArray (mpTags mem) target
            curVal <- unsafeReadArray (mpInts mem) target
            if curTag == tag && curVal == val
                then return ()
                else do
                    unsafeWriteArray (mpHasPending mem) target 1
                    unsafeWriteArray (mpNextTags mem) target tag
                    unsafeWriteArray (mpNextInts mem) target val
                    cnt <- readIORef (mpDirtyCount mem)
                    unsafeWriteArray (mpDirtyQueue mem) cnt target
                    writeIORef (mpDirtyCount mem) (cnt + 1)
        else
            if pending == 1
                then do
                    unsafeWriteArray (mpNextTags mem) target tag
                    unsafeWriteArray (mpNextInts mem) target val
                else do
                    let v = case tag of
                            14 -> VLogic (toEnum val)
                            13 -> VBit (fromIntegral val)
                            2 -> VBool (val /= 0)
                            4 -> VEnum val
                            _ -> VInt val
                    oldPending <- unsafeReadArray (mpNextVals mem) target
                    let !merged = mergeSignalValues oldPending v
                    unsafeWriteArray (mpNextVals mem) target merged

{-# INLINE scheduleNextDeltaSignal #-}
-- | Schedule a signal update for the immediate next delta cycle (delay = 0).
-- Uses a flat mutable buffer in the memory pool to avoid ADT allocation,
-- IntMap churn, and SimState record cloning.
scheduleNextDeltaSignal :: MemoryPool -> MemIndex -> Value -> IO ()
scheduleNextDeltaSignal mem !target !val = do
    pending <- unsafeReadArray (mpHasPending mem) target
    if pending /= 0
        then do
            oldPending <-
                if pending == 1
                    then do
                        t <- unsafeReadArray (mpNextTags mem) target
                        i <- unsafeReadArray (mpNextInts mem) target
                        case t of
                            14 -> return (VLogic (toEnum i))
                            13 -> return (VBit (fromIntegral i))
                            2 -> return (VBool (i /= 0))
                            4 -> return (VEnum i)
                            _ -> return (VInt i)
                    else unsafeReadArray (mpNextVals mem) target
            let !merged = mergeSignalValues oldPending val
            unsafeWriteArray (mpHasPending mem) target 2
            unsafeWriteArray (mpNextVals mem) target merged
        else do
            curTag <- unsafeReadArray (mpTags mem) target
            case val of
                VLogicVector newBs | curTag == TagLogicVector -> do
                    curVal <- unsafeReadArray (mpCompos mem) target
                    case curVal of
                        VLogicVector oldBs | oldBs == newBs -> return ()
                        _ -> scheduleNew
                VBitVector newBs | curTag == TagBitVector -> do
                    curVal <- unsafeReadArray (mpCompos mem) target
                    case curVal of
                        VBitVector oldBs | oldBs == newBs -> return ()
                        _ -> scheduleNew
                VRecordVal newMap | curTag == TagRecord -> do
                    curVal <- unsafeReadArray (mpCompos mem) target
                    case curVal of
                        VRecordVal oldMap | fastPtrEq oldMap newMap || oldMap == newMap -> return ()
                        _ -> scheduleNew
                VArray newItems | curTag == TagArray -> do
                    curVal <- unsafeReadArray (mpCompos mem) target
                    case curVal of
                        VArray oldItems
                            | fastPtrEq oldItems newItems || oldItems == newItems -> return ()
                        _ -> scheduleNew
                VLogic l | curTag == TagLogic -> do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    if oldInt == fromEnum l then return () else scheduleNew
                VBit b | curTag == TagBit -> do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    if oldInt == fromIntegral b then return () else scheduleNew
                VBool b | curTag == TagBool -> do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    if (oldInt /= 0) == b then return () else scheduleNew
                VInt n | curTag == TagInt -> do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    if oldInt == n then return () else scheduleNew
                VEnum e | curTag == TagEnum -> do
                    oldInt <- unsafeReadArray (mpInts mem) target
                    if oldInt == e then return () else scheduleNew
                _ -> scheduleNew
    where
        {-# INLINE scheduleNew #-}
        scheduleNew = do
            unsafeWriteArray (mpHasPending mem) target 2
            unsafeWriteArray (mpNextVals mem) target val
            cnt <- readIORef (mpDirtyCount mem)
            unsafeWriteArray (mpDirtyQueue mem) cnt target
            writeIORef (mpDirtyCount mem) (cnt + 1)

{-# INLINE scheduleNextDeltaComposite #-}
-- | Specialized next-delta scheduler for composite values already known by tag.
scheduleNextDeltaComposite
    :: MemoryPool -> MemIndex -> Word8 -> Value -> IO ()
scheduleNextDeltaComposite mem !target !srcTag !val = do
    pending <- unsafeReadArray (mpHasPending mem) target
    if pending /= 0
        then do
            oldPending <-
                if pending == 1
                    then do
                        t <- unsafeReadArray (mpNextTags mem) target
                        i <- unsafeReadArray (mpNextInts mem) target
                        return (valFromTagInt t i)
                    else unsafeReadArray (mpNextVals mem) target
            let !merged = mergeSignalValues oldPending val
            unsafeWriteArray (mpHasPending mem) target 2
            unsafeWriteArray (mpNextVals mem) target merged
        else do
            curTag <- unsafeReadArray (mpTags mem) target
            if curTag /= srcTag
                then scheduleNew
                else do
                    curVal <- unsafeReadArray (mpCompos mem) target
                    let same = case (val, curVal) of
                            (VLogicVector newBs, VLogicVector oldBs) -> oldBs == newBs
                            (VBitVector newBs, VBitVector oldBs) -> oldBs == newBs
                            (VRecordVal newMap, VRecordVal oldMap) ->
                                fastPtrEq oldMap newMap || oldMap == newMap
                            (VArray newItems, VArray oldItems) ->
                                fastPtrEq oldItems newItems || oldItems == newItems
                            _ -> False
                    if same then return () else scheduleNew
    where
        {-# INLINE scheduleNew #-}
        scheduleNew = do
            unsafeWriteArray (mpHasPending mem) target 2
            unsafeWriteArray (mpNextVals mem) target val
            cnt <- readIORef (mpDirtyCount mem)
            unsafeWriteArray (mpDirtyQueue mem) cnt target
            writeIORef (mpDirtyCount mem) (cnt + 1)

-- | Fast structural Value equality with pointer-equality short-circuiting.
{-# INLINE fastEqValues #-}
fastEqValues :: Value -> Value -> Bool
fastEqValues !a !b
    | fastPtrEq a b = True
    | otherwise = case (a, b) of
        (VRecordVal m1, VRecordVal m2) -> fastPtrEq m1 m2 || m1 == m2
        (VArray xs, VArray ys) -> fastPtrEq xs ys || xs == ys
        _ -> a == b

-- | Fast combinatorial-node signal assignment for composite/non-scalar slots.
-- Skips expensive deep record equality before overwriting unless unassigned elements exist.
assignCombCompositeIO :: MemoryPool -> MemIndex -> MemIndex -> IO ()
assignCombCompositeIO mem !rsrc !rtarget = do
    srcTag <- unsafeReadArray (mpTags mem) rsrc
    if srcTag == TagBitVector
        then do
            v <- unsafeReadArray (mpCompos mem) rsrc
            unsafeWriteArray (mpCompos mem) rtarget v
            unsafeWriteArray (mpTags mem) rtarget TagBitVector
        else do
            v <- readMemPool mem rsrc
            curVal <- readMemPool mem rtarget
            if fastPtrEq curVal v
                then return ()
                else case (curVal, v) of
                    (VRecordVal curMap, VRecordVal vMap)
                        | fastPtrEq curMap vMap -> return ()
                        | IM.size vMap == IM.size curMap && not (hasUnassigned v) -> do
                            unsafeWriteArray (mpCompos mem) rtarget v
                            unsafeWriteArray (mpTags mem) rtarget TagRecord
                        | otherwise -> writeMemPool mem rtarget (mergeValues curVal v)
                    _ | hasUnassigned v -> writeMemPool mem rtarget (mergeSignalValues curVal v)
                    _ -> writeMemPool mem rtarget v

-- | Fast unboxed combinatorial-node slice assignment with boxed fallback.
assignCombSliceIO
    :: MemoryPool
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> Bool
    -> MemIndex
    -> IO ()
assignCombSliceIO mem !rsrc !rs !re !rb !isArrayDownto !isSliceDownto !rtarget = do
    tS <- unsafeReadArray (mpTags mem) rs
    tE <- unsafeReadArray (mpTags mem) re
    tB <- unsafeReadArray (mpTags mem) rb
    tTgt <- unsafeReadArray (mpTags mem) rtarget
    tSrc <- unsafeReadArray (mpTags mem) rsrc
    if tS == TagInt
        && tE == TagInt
        && tB == TagInt
        && tTgt == TagLogicVector
        && tSrc == TagLogicVector
        then do
            s <- unsafeReadArray (mpInts mem) rs
            e <- unsafeReadArray (mpInts mem) re
            b <- unsafeReadArray (mpInts mem) rb
            oldVal <- unsafeReadArray (mpCompos mem) rtarget
            srcVal <- unsafeReadArray (mpCompos mem) rsrc
            case (oldVal, srcVal) of
                (VLogicVector oldBs, VLogicVector srcBs) ->
                    case computeSliceRange s e b isArrayDownto isSliceDownto of
                        NullSliceRange -> return ()
                        ValidSliceRange low len isRev -> do
                            let !newBs = spliceByteString low len isRev 255 oldBs srcBs
                            if fastPtrEq oldBs newBs
                                then return ()
                                else unsafeWriteArray (mpCompos mem) rtarget (VLogicVector newBs)
                _ -> fallback
        else
            if tS == TagInt
                && tE == TagInt
                && tB == TagInt
                && tTgt == TagBitVector
                && tSrc == TagBitVector
                then do
                    s <- unsafeReadArray (mpInts mem) rs
                    e <- unsafeReadArray (mpInts mem) re
                    b <- unsafeReadArray (mpInts mem) rb
                    oldVal <- unsafeReadArray (mpCompos mem) rtarget
                    srcVal <- unsafeReadArray (mpCompos mem) rsrc
                    case (oldVal, srcVal) of
                        (VBitVector oldBs, VBitVector srcBs) ->
                            case computeSliceRange s e b isArrayDownto isSliceDownto of
                                NullSliceRange -> return ()
                                ValidSliceRange low len isRev -> do
                                    let !newBs = spliceByteString low len isRev 0 oldBs srcBs
                                    if fastPtrEq oldBs newBs
                                        then return ()
                                        else
                                            unsafeWriteArray
                                                (mpCompos mem)
                                                rtarget
                                                (VBitVector newBs)
                        _ -> fallback
                else fallback
    where
        fallback = do
            vSrc <- readMemPool mem rsrc
            vStart <- readMemPool mem rs
            vEnd <- readMemPool mem re
            vBase <- readMemPool mem rb
            oldVal <- readMemPool mem rtarget
            actualArr <- derefMemIO mem oldVal
            actualS <- derefMemIO mem vStart
            actualE <- derefMemIO mem vEnd
            actualB <- derefMemIO mem vBase
            actualNewVal <- derefMemIO mem vSrc
            case applySliceUpdateVal
                actualArr
                actualS
                actualE
                actualB
                isArrayDownto
                isSliceDownto
                actualNewVal of
                Just newVal' -> writeMemPool mem rtarget newVal'
                Nothing -> return ()

-- | Fast unboxed LoadArrayAttr execution avoiding boxed readMemPool/Maybe churn.
execLoadArrayAttrIO
    :: MemoryPool
    -> MemIndex
    -> MemIndex
    -> ArrayAttrKind
    -> Bool
    -> IO ()
execLoadArrayAttrIO mem !rarr !rdest !attrKind !isDownto = do
    tag0 <- unsafeReadArray (mpTags mem) rarr
    if tag0 == TagVecBit || tag0 == TagVecLogic
        then case IM.lookup rarr (vlRegs (mpVecLayout mem)) of
            Just info -> writeAttr (vsiWidth info)
            Nothing -> fallbackAttr rarr
        else
            if tag0 == TagLogicVector
                then do
                    v <- unsafeReadArray (mpCompos mem) rarr
                    case v of
                        VLogicVector bs -> writeAttr (BS.length bs)
                        _ -> fallbackAttr rarr
                else
                    if tag0 == TagBitVector
                        then do
                            v <- unsafeReadArray (mpCompos mem) rarr
                            case v of
                                VBitVector bs -> writeAttr (BS.length bs)
                                _ -> fallbackAttr rarr
                        else
                            if tag0 == TagArray
                                then do
                                    v <- unsafeReadArray (mpCompos mem) rarr
                                    case v of
                                        VArray items -> writeAttr (length items)
                                        _ -> fallbackAttr rarr
                                else fallbackAttr rarr
    where
        {-# INLINE writeAttr #-}
        writeAttr :: Int -> IO ()
        writeAttr !len = do
            let !res = calcArrayAttr attrKind len isDownto
            unsafeWriteArray (mpInts mem) rdest res
            unsafeWriteArray (mpTags mem) rdest TagInt
        writeAttrWithBounds :: Int -> Int -> Bool -> IO ()
        writeAttrWithBounds !len !lo !bd = do
            let !res = case attrKind of
                    AttrLength -> len
                    AttrLeft -> lo
                    AttrRight -> if bd then lo - len + 1 else lo + len - 1
                    AttrLow -> if bd then lo - len + 1 else lo
                    AttrHigh -> if bd then lo else lo + len - 1
            unsafeWriteArray (mpInts mem) rdest res
            unsafeWriteArray (mpTags mem) rdest TagInt
        writeValAttr :: Value -> IO ()
        writeValAttr actualArr = case actualArr of
            VArray items -> writeAttr (length items)
            VBitVector bs -> writeAttr (BS.length bs)
            VLogicVector bs -> writeAttr (BS.length bs)
            VString s
                | attrKind == AttrLength -> do
                    unsafeWriteArray (mpInts mem) rdest (T.length s)
                    unsafeWriteArray (mpTags mem) rdest TagInt
                | otherwise ->
                    error $ "Unsupported string attribute in LoadArrayAttr: " ++ show attrKind
            _ -> do
                unsafeWriteArray (mpInts mem) rdest 0
                unsafeWriteArray (mpTags mem) rdest TagInt
        fallbackAttr :: MemIndex -> IO ()
        fallbackAttr !idx = do
            vArr <- readMemPool mem idx
            case vArr of
                VHeapRef h -> do
                    mBounds <- getGCHeapBounds (mpHeap mem) h
                    actualArr <- derefMemIO mem vArr
                    case mBounds of
                        Just (lo, bd) ->
                            let !len = case actualArr of
                                    VArray items -> length items
                                    VBitVector bs -> BS.length bs
                                    VLogicVector bs -> BS.length bs
                                    VString s -> T.length s
                                    _ -> 0
                             in writeAttrWithBounds len lo bd
                        Nothing -> writeValAttr actualArr
                _ -> derefMemIO mem vArr >>= writeValAttr

-- | Fast unboxed LoadArray execution handling TagLogicVector, TagBitVector, and TagArray
-- directly via mpTags/mpCompos without boxed getArrFromMem overhead.
execLoadArrayIO
    :: MemoryPool
    -> MemIndex
    -> MemIndex
    -> MemIndex
    -> Bool
    -> MemIndex
    -> IO ()
execLoadArrayIO mem !rarr !ri !rb !isDownto !rdest = do
    tagI <- unsafeReadArray (mpTags mem) ri
    tagB <- unsafeReadArray (mpTags mem) rb
    if (tagI == TagInt || tagI == TagEnum) && (tagB == TagInt || tagB == TagEnum)
        then do
            i <- unsafeReadArray (mpInts mem) ri
            b <- unsafeReadArray (mpInts mem) rb
            let !actualIdx = if isDownto then b - i else i - b
            tag0 <- unsafeReadArray (mpTags mem) rarr
            if tag0 == TagLogicVector
                then do
                    composVal <- unsafeReadArray (mpCompos mem) rarr
                    case composVal of
                        VLogicVector bs -> do
                            let !len = BS.length bs
                                !val =
                                    if actualIdx >= 0 && actualIdx < len
                                        then
                                            let !bVal = BS.index bs actualIdx
                                             in fromIntegral (if bVal == 255 then 0 else bVal)
                                        else 0
                            unsafeWriteArray (mpInts mem) rdest val
                            unsafeWriteArray (mpTags mem) rdest TagEnum
                        _ -> fallbackLoadArray rarr actualIdx
                else
                    if tag0 == TagBitVector
                        then do
                            composVal <- unsafeReadArray (mpCompos mem) rarr
                            case composVal of
                                VBitVector bs -> do
                                    let !len = BS.length bs
                                        !val =
                                            if actualIdx >= 0 && actualIdx < len
                                                then fromIntegral (BS.index bs actualIdx)
                                                else 0
                                    unsafeWriteArray (mpInts mem) rdest val
                                    unsafeWriteArray (mpTags mem) rdest TagBit
                                _ -> fallbackLoadArray rarr actualIdx
                        else
                            if tag0 == TagArray
                                then do
                                    composVal <- unsafeReadArray (mpCompos mem) rarr
                                    case composVal of
                                        VArray items -> indexList actualIdx items
                                        _ -> fallbackLoadArray rarr actualIdx
                                else fallbackLoadArray rarr actualIdx
        else withIntFromMem mem ri (error "Invalid types for LoadArray index/base") $ \i ->
            withIntFromMem mem rb (error "Invalid types for LoadArray index/base") $ \b ->
                fallbackLoadArray rarr (if isDownto then b - i else i - b)
    where
        indexList !k (x : xs)
            | k == 0 = writeMemPool mem rdest x
            | k > 0 = indexList (k - 1) xs
            | otherwise = writeMemPool mem rdest VNull
        indexList _ [] = writeMemPool mem rdest VNull

        fallbackLoadArray !arrIndex !actualIdx = do
            actualArr <- getArrFromMem mem arrIndex
            case actualArr of
                VNull -> writeMemPool mem rdest VNull
                VEnum _ -> do
                    unsafeWriteArray (mpInts mem) rdest 0
                    unsafeWriteArray (mpTags mem) rdest TagEnum
                VInt _ -> do
                    unsafeWriteArray (mpInts mem) rdest 0
                    unsafeWriteArray (mpTags mem) rdest TagEnum
                VArray items -> indexList actualIdx items
                VBitVector bs ->
                    if actualIdx >= 0 && actualIdx < BS.length bs
                        then do
                            let bVal = BS.index bs actualIdx
                            unsafeWriteArray (mpInts mem) rdest (fromIntegral bVal)
                            unsafeWriteArray (mpTags mem) rdest TagBit
                        else do
                            unsafeWriteArray (mpInts mem) rdest 0
                            unsafeWriteArray (mpTags mem) rdest TagBit
                VLogicVector bs ->
                    if actualIdx >= 0 && actualIdx < BS.length bs
                        then do
                            let bVal = BS.index bs actualIdx
                                val = fromIntegral (if bVal == 255 then 0 else bVal)
                            unsafeWriteArray (mpInts mem) rdest val
                            unsafeWriteArray (mpTags mem) rdest TagEnum
                        else do
                            unsafeWriteArray (mpInts mem) rdest 0
                            unsafeWriteArray (mpTags mem) rdest TagEnum
                VString text ->
                    if actualIdx >= 0 && actualIdx < T.length text
                        then do
                            let charVal = fromEnum (T.index text actualIdx)
                            unsafeWriteArray (mpInts mem) rdest charVal
                            unsafeWriteArray (mpTags mem) rdest TagEnum
                        else
                            error $
                                "Array index out of bounds: "
                                    ++ show actualIdx
                                    ++ " in string of length "
                                    ++ show (T.length text)
                _ ->
                    error $
                        "Invalid types for LoadArray array at arrIdx "
                            ++ show arrIndex
                            ++ ": "
                            ++ show actualArr
