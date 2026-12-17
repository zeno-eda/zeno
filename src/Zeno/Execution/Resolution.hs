{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.Resolution
-- Description : Signal resolution algorithms and IEEE 1164 resolution tables
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements IEEE std_logic 9-value resolution logic, resolved bit
-- logic, and composite array/record resolution.
module Zeno.Execution.Resolution
    ( resolveBit
    , resTable
    , resTableArr
    , resolveByte
    , normStdLogicChar
    , normStdLogicByte
    , normDriverValue
    , normalizeStdLogic
    , resolveStdLogic
    , executeResolve
    , executeResolveWithState
    , executeResolveComb
    )
where

import Control.Monad (when)
import Data.Array.Unboxed (UArray, listArray, (!))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( mapByteString
    , unsafeReadArray
    , unsafeWriteArray
    , zipWithByteString
    )
import Zeno.Elaboration.IR
    ( Logic9 (..)
    , MemIndex
    , ResolveKind (..)
    , Value (..)
    , fromLogicVector
    )
import Zeno.Execution.Composite (cleanUnassigned)
import Zeno.Execution.Types
    ( ClockProcessMap
    , GuardListenerMap
    , MemoryPool (..)
    , SignalHistory (..)
    , SimState (..)
    , pushEventBuffer
    , readMemPool
    , recordSignalActiveOnlyMem
    , recordSignalEventComposMem
    , recordSignalEventMem
    , updateGuardListenersClockActiveMem
    , writeMemPool
    , pattern TagBit
    , pattern TagBool
    , pattern TagEnum
    , pattern TagInt
    , pattern TagLogic
    , pattern TagLogicVector
    )

-- | Resolve multiple bit drivers
resolveBit :: [Value] -> Value
resolveBit vals =
    let isOne (VEnum 1) = True
        isOne (VInt 1) = True
        isOne (VEnum 49) = True -- ASCII '1'
        isOne _ = False
     in if any isOne vals then VEnum 1 else VEnum 0

-- | Std_logic resolution table (9x9)
-- Order: 'U', 'X', '0', '1', 'Z', 'W', 'L', 'H', '-'
resTable :: [[Int]]
resTable =
    [ [0, 0, 0, 0, 0, 0, 0, 0, 0] -- U
    , [0, 1, 1, 1, 1, 1, 1, 1, 1] -- X
    , [0, 1, 2, 1, 2, 2, 2, 2, 1] -- 0
    , [0, 1, 1, 3, 3, 3, 3, 3, 1] -- 1
    , [0, 1, 2, 3, 4, 5, 6, 7, 1] -- Z
    , [0, 1, 2, 3, 5, 5, 5, 5, 1] -- W
    , [0, 1, 2, 3, 6, 5, 6, 5, 1] -- L
    , [0, 1, 2, 3, 7, 5, 5, 7, 1] -- H
    , [0, 1, 1, 1, 1, 1, 1, 1, 1] -- -
    ]

resTableArr :: UArray (Int, Int) Word8
resTableArr = listArray ((0, 0), (8, 8)) (map fromIntegral (concat resTable))

{-# INLINE resolveByte #-}
resolveByte :: Word8 -> Word8 -> Word8
resolveByte !x !y
    | x == 255 = y
    | y == 255 = x
    | x == y = x
    | x == 4 = y
    | y == 4 = x
    | x <= 8 && y <= 8 = resTableArr ! (fromIntegral x, fromIntegral y)
    | otherwise = 1

-- | Normalize an ASCII character code to IEEE 1164 std_logic enum (0..8).
{-# INLINE normStdLogicChar #-}
normStdLogicChar :: Integral a => a -> a
normStdLogicChar = \case
    48 -> 2 -- '0'
    49 -> 3 -- '1'
    85 -> 0 -- 'U'
    117 -> 0 -- 'u'
    88 -> 1 -- 'X'
    120 -> 1 -- 'x'
    90 -> 4 -- 'Z'
    122 -> 4 -- 'z'
    87 -> 5 -- 'W'
    119 -> 5 -- 'w'
    76 -> 6 -- 'L'
    108 -> 6 -- 'l'
    72 -> 7 -- 'H'
    104 -> 7 -- 'h'
    45 -> 8 -- '-'
    val -> val

normalizeStdLogic :: Value -> Value
normalizeStdLogic v@(VEnum i)
    | i <= 8 = v
    | otherwise = VEnum (normStdLogicChar i)
normalizeStdLogic v@(VLogicVector bs)
    | BS.any (> 8) bs = VLogicVector (mapByteString normStdLogicChar bs)
    | otherwise = v
normalizeStdLogic (VArray vals) = VArray (map normalizeStdLogic vals)
normalizeStdLogic v = v

-- | Resolve multiple std_logic drivers
resolveStdLogic :: [Value] -> Value
resolveStdLogic [] = VEnum 4 -- Default is 'Z' for std_logic
resolveStdLogic [v] = case v of
    VLogicVector bs
        | not (BS.any (> 8) bs) -> v
        | otherwise -> cleanUnassigned (normalizeStdLogic v)
    VEnum i
        | i <= 8 -> v
        | otherwise -> cleanUnassigned (normalizeStdLogic v)
    _ -> cleanUnassigned (normalizeStdLogic v)
resolveStdLogic (v : vs) =
    cleanUnassigned (foldl' resolve (normalizeStdLogic v) (map normalizeStdLogic vs))
    where
        resolve (VLogicVector a) (VLogicVector b)
            | a == b = VLogicVector a
            | BS.length a == BS.length b =
                VLogicVector (zipWithByteString resolveByte a b)
            | otherwise =
                let maxLen = max (BS.length a) (BS.length b)
                    padA = BS.concat [a, BS.replicate (maxLen - BS.length a) 255]
                    padB = BS.concat [b, BS.replicate (maxLen - BS.length b) 255]
                 in VLogicVector (zipWithByteString resolveByte padA padB)
        resolve (VLogicVector a) (VArray b) =
            VArray (zipWith resolve (fromLogicVector (VLogicVector a)) b)
        resolve (VArray a) (VLogicVector b) =
            VArray (zipWith resolve a (fromLogicVector (VLogicVector b)))
        resolve (VLogic a) (VLogic b)
            | a == b = VLogic a
            | otherwise =
                let x = fromIntegral (fromEnum a)
                    y = fromIntegral (fromEnum b)
                 in if x <= 8 && y <= 8
                        then VLogic (toEnum (fromIntegral (resTableArr ! (x, y))))
                        else VLogic L_X
        resolve (VLogic a) (VEnum j)
            | j == 255 = VLogic a
            | otherwise =
                let x = fromIntegral (fromEnum a)
                    y = fromIntegral j
                 in if x <= 8 && y <= 8
                        then VLogic (toEnum (fromIntegral (resTableArr ! (x, y))))
                        else VLogic L_X
        resolve (VEnum i) (VLogic b)
            | i == 255 = VLogic b
            | otherwise =
                let x = fromIntegral i
                    y = fromIntegral (fromEnum b)
                 in if x <= 8 && y <= 8
                        then VLogic (toEnum (fromIntegral (resTableArr ! (x, y))))
                        else VLogic L_X
        resolve (VEnum i) (VEnum j)
            | i == 255 = VEnum j
            | j == 255 = VEnum i
            | i == j = VEnum i
            | otherwise =
                let x = fromIntegral i
                    y = fromIntegral j
                 in if x <= 8 && y <= 8
                        then VEnum (fromIntegral (resTableArr ! (x, y)))
                        else VEnum 1
        resolve (VRecordVal a) (VRecordVal b)
            | a == b = VRecordVal a
            | otherwise = VRecordVal (IM.unionWith resolve a b)
        resolve a (VEnum 255) = a
        resolve (VEnum 255) b = b
        resolve a VNull = a
        resolve VNull b = b
        resolve _ _ = VEnum 1 -- 'X' if types are wrong

-- | Normalize a byte to an IEEE 1164 logic enum value (0..8).
{-# INLINE normStdLogicByte #-}
normStdLogicByte :: Word8 -> Word8
normStdLogicByte !b
    | b <= 8 = b
    | otherwise = normStdLogicChar b

-- | Normalize a driver value given its tag and unboxed integer.
{-# INLINE normDriverValue #-}
normDriverValue :: Word8 -> Int -> Word8
normDriverValue !tag !val
    | tag == TagBit = if val /= 0 then 3 else 2
    | tag == TagBool = if val /= 0 then 3 else 2
    | otherwise = normStdLogicByte (fromIntegral val)

-- | Execute signal resolution in unboxed MemoryPool without boxing or allocations.
{-# INLINE executeResolve #-}
executeResolve
    :: ResolveKind
    -> [MemIndex]
    -> MemIndex
    -> MemoryPool
    -> GuardListenerMap
    -> ClockProcessMap
    -> IO (Bool, ClockProcessMap)
executeResolve resKind drivers target mem guardListeners clockActive =
    case drivers of
        [] -> do
            oldVal <- unsafeReadArray (mpInts mem) target
            oldTag <- unsafeReadArray (mpTags mem) target
            let (newTag, newVal)
                    | isBit = (TagEnum, 0)
                    | isStdLogic = (TagEnum, 4) -- 'Z'
                    | otherwise = (TagInt, 0)
            if oldTag == newTag && oldVal == newVal
                then return (False, clockActive)
                else do
                    unsafeWriteArray (mpTags mem) target newTag
                    unsafeWriteArray (mpInts mem) target newVal
                    pushEventBuffer mem target
                    clockActive' <-
                        if IS.member target (IM.keysSet guardListeners)
                            then
                                updateGuardListenersClockActiveMem
                                    mem
                                    target
                                    guardListeners
                                    clockActive
                            else return clockActive
                    return (True, clockActive')
        (d1 : rest) -> do
            tag1 <- unsafeReadArray (mpTags mem) d1
            if tag1 == TagEnum
                || tag1 == TagLogic
                || tag1 == TagBit
                || tag1 == TagInt
                || tag1 == TagBool
                then do
                    oldVal <- unsafeReadArray (mpInts mem) target
                    oldTag <- unsafeReadArray (mpTags mem) target
                    v1 <- unsafeReadArray (mpInts mem) d1
                    newVal <-
                        if isBit
                            then do
                                let isOne tag val =
                                        if tag == TagBit || tag == TagBool
                                            then val /= 0
                                            else val == 1 || val == 49
                                if isOne tag1 v1
                                    then return 1
                                    else do
                                        anyOne <- checkRemainingOne rest
                                        return (if anyOne then 1 else 0)
                            else do
                                let !acc0 = normDriverValue tag1 v1
                                foldDrivers acc0 rest
                    let newTag = TagEnum
                    if oldTag == newTag && oldVal == newVal
                        then return (False, clockActive)
                        else do
                            unsafeWriteArray (mpTags mem) target newTag
                            unsafeWriteArray (mpInts mem) target newVal
                            pushEventBuffer mem target
                            clockActive' <-
                                if IS.member target (IM.keysSet guardListeners)
                                    then
                                        updateGuardListenersClockActiveMem
                                            mem
                                            target
                                            guardListeners
                                            clockActive
                                    else return clockActive
                            return (True, clockActive')
                else
                    if tag1 == TagLogicVector
                        then do
                            oldVal <- unsafeReadArray (mpCompos mem) target
                            oldTag <- unsafeReadArray (mpTags mem) target
                            v1 <- unsafeReadArray (mpCompos mem) d1
                            case v1 of
                                VLogicVector bs1 -> do
                                    newBs <- resolveLogicVectorDrivers (normLogicBs bs1) rest
                                    let newVal = VLogicVector newBs
                                    if oldTag == TagLogicVector && oldVal == newVal
                                        then return (False, clockActive)
                                        else do
                                            unsafeWriteArray (mpTags mem) target TagLogicVector
                                            unsafeWriteArray (mpCompos mem) target newVal
                                            pushEventBuffer mem target
                                            clockActive' <-
                                                if IS.member target (IM.keysSet guardListeners)
                                                    then
                                                        updateGuardListenersClockActiveMem
                                                            mem
                                                            target
                                                            guardListeners
                                                            clockActive
                                                    else return clockActive
                                            return (True, clockActive')
                                _ -> fallbackBoxed
                        else fallbackBoxed
    where
        isBit = resKind == ResolveBit
        isStdLogic = resKind == ResolveStdLogic

        checkRemainingOne :: [MemIndex] -> IO Bool
        checkRemainingOne [] = return False
        checkRemainingOne (d : ds) = do
            tag <- unsafeReadArray (mpTags mem) d
            v <- unsafeReadArray (mpInts mem) d
            let isOne =
                    if tag == TagBit || tag == TagBool
                        then v /= 0
                        else v == 1 || v == 49
            if isOne
                then return True
                else checkRemainingOne ds

        foldDrivers :: Word8 -> [MemIndex] -> IO Int
        foldDrivers !acc [] = return (fromIntegral acc)
        foldDrivers !acc (d : ds) = do
            tag <- unsafeReadArray (mpTags mem) d
            v <- unsafeReadArray (mpInts mem) d
            let !b = normDriverValue tag v
                !acc' = resolveByte acc b
            foldDrivers acc' ds

        normLogicBs :: BS.ByteString -> BS.ByteString
        normLogicBs bs
            | BS.any (> 8) bs = mapByteString normStdLogicByte bs
            | otherwise = bs

        resolveLogicVectorDrivers :: BS.ByteString -> [MemIndex] -> IO BS.ByteString
        resolveLogicVectorDrivers !acc [] = return acc
        resolveLogicVectorDrivers !acc (d : ds) = do
            vd <- unsafeReadArray (mpCompos mem) d
            case vd of
                VLogicVector bsd -> do
                    let !bsdNorm = normLogicBs bsd
                        !lenA = BS.length acc
                        !lenB = BS.length bsdNorm
                        !acc'
                            | lenA == lenB = zipWithByteString resolveByte acc bsdNorm
                            | otherwise =
                                let !maxLen = max lenA lenB
                                    !padA =
                                        if lenA < maxLen
                                            then BS.concat [acc, BS.replicate (maxLen - lenA) 4]
                                            else acc
                                    !padB =
                                        if lenB < maxLen
                                            then BS.concat [bsdNorm, BS.replicate (maxLen - lenB) 4]
                                            else bsdNorm
                                 in zipWithByteString resolveByte padA padB
                    resolveLogicVectorDrivers acc' ds
                _ -> resolveLogicVectorDrivers acc ds

        fallbackBoxed :: IO (Bool, ClockProcessMap)
        fallbackBoxed = do
            vals <- mapM (readMemPool mem) drivers
            oldVal <- readMemPool mem target
            let resVal = case vals of
                    [] -> if isStdLogic then VEnum 4 else VInt 0
                    [v] -> normalizeStdLogic v
                    (v : vs) -> resolveStdLogic (v : vs)
            if oldVal == resVal
                then return (False, clockActive)
                else do
                    writeMemPool mem target resVal
                    pushEventBuffer mem target
                    clockActive' <-
                        if IS.member target (IM.keysSet guardListeners)
                            then
                                updateGuardListenersClockActiveMem
                                    mem
                                    target
                                    guardListeners
                                    clockActive
                            else return clockActive
                    return (True, clockActive')

-- | Execute a signal resolution instruction and return updated SimState.
{-# INLINE executeResolveWithState #-}
executeResolveWithState
    :: ResolveKind
    -> [MemIndex]
    -> MemIndex
    -> MemoryPool
    -> SimState
    -> IO SimState
executeResolveWithState resKind drivers target mem sState = do
    let !isTracked = simHasTrackedSignals sState && IS.member target (simTrackedSignals sState)
    oldTag <- if isTracked then unsafeReadArray (mpTags mem) target else return 0
    oldVal <- if isTracked then unsafeReadArray (mpInts mem) target else return 0
    oldCompos <-
        if isTracked && oldTag == TagLogicVector
            then unsafeReadArray (mpCompos mem) target
            else return VNull
    (hasEvent, clockActive') <-
        executeResolve
            resKind
            drivers
            target
            mem
            (simGuardListeners sState)
            (simClockActiveProcs sState)
    if hasEvent
        then do
            unsafeWriteArray (mpEventDelta mem) target (simDelta sState)
            unsafeWriteArray (mpActiveDelta mem) target (simDelta sState)
            when isTracked $
                if oldTag == TagLogicVector
                    then
                        recordSignalEventComposMem
                            mem
                            target
                            (simTime sState)
                            (simDelta sState)
                            oldTag
                            oldCompos
                    else
                        recordSignalEventMem
                            mem
                            target
                            (simTime sState)
                            (simDelta sState)
                            oldTag
                            oldVal
            return $!
                sState
                    { simClockActiveProcs = clockActive'
                    }
        else do
            when isTracked $
                recordSignalActiveOnlyMem mem target (simTime sState) (simDelta sState)
            return sState

-- | Execute a signal resolution instruction in a combinatorial DAG context.
{-# INLINE executeResolveComb #-}
executeResolveComb :: ResolveKind -> [MemIndex] -> MemIndex -> MemoryPool -> IO ()
executeResolveComb resKind drivers target mem = do
    _ <- executeResolve resKind drivers target mem IM.empty IM.empty
    return ()
