{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.VectorPkg
-- Description : IEEE numeric_std and vector operations execution engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements numeric vector package operations ('ieee.numeric_std'),
-- including conversions between vectors and integers, arithmetic, and relational comparisons.
module Zeno.Execution.VectorPkg
    ( execVectorPkgCall
    , valToInteger
    , valToInt64
    , valToInt
    , valToWord64
    , vectorToInteger
    , vectorToInt64
    , integerToVector
    , integerToLogicVec
    , integerToBitVec
    , getVectorLength
    , shiftVectorVal
    , vecValIsX
    , vecValResize
    , vecValToHString
    )
where

import Data.Bits (complement, testBit, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word64, Word8)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( bitVecToWord64
    , logicVecToWord64
    , word64ToBitVec
    , word64ToLogicVec
    )
-- Zeno Modules
import Zeno.Elaboration.IR
    ( MemIndex
    , Value (..)
    , VectorOp (..)
    , hexNibbleChar
    , logic9ToWord8
    , toBitVector
    )
import Zeno.Execution.Format (getIntValue)
import Zeno.Execution.Monad
    ( SimM
    , readReg
    , writeReg
    )

-- | Fast conversion of bit/logic vector list of Values to an Int64 (for len <= 64)
{-# INLINE vectorToInt64 #-}
vectorToInt64 :: Bool -> [Value] -> Int64
vectorToInt64 isSigned bits =
    let toBitInt (VEnum 1) = 1 -- '1' (bit) or true (boolean)
        toBitInt (VEnum 3) = 1 -- '1' (std_logic)
        toBitInt (VEnum 7) = 1 -- 'H' (std_logic)
        toBitInt (VEnum 49) = 1 -- ASCII '1'
        toBitInt (VEnum 72) = 1 -- ASCII 'H'
        toBitInt (VEnum 104) = 1 -- ASCII 'h'
        toBitInt (VInt 1) = 1
        toBitInt (VInt 3) = 1
        toBitInt (VInt 7) = 1
        toBitInt (VInt 49) = 1
        toBitInt (VInt 72) = 1
        toBitInt (VInt 104) = 1
        toBitInt (VBit 1) = 1
        toBitInt _ = 0
        (!len, !val, !msb) =
            foldl'
                ( \(!l, !acc, !m) b ->
                    let !bit = toBitInt b
                        !m' = if l == 0 then bit else m
                        !acc' = (acc `unsafeShiftL` 1) .|. (fromIntegral bit :: Word64)
                     in (l + 1, acc', m')
                )
                (0, 0 :: Word64, 0)
                bits
     in if isSigned && msb == 1 && len > 0
            then
                if len < 64
                    then
                        let !shift = 64 - len
                         in ( (fromIntegral (val `unsafeShiftL` shift) :: Int64)
                                `unsafeShiftR` shift
                            )
                    else fromIntegral val
            else fromIntegral val

-- | Convert a bit/logic vector list of Values to an Integer
vectorToInteger :: Bool -> [Value] -> Integer
vectorToInteger isSigned bits
    | length bits <= 64 = toInteger (vectorToInt64 isSigned bits)
    | otherwise =
        let toBitInt (VEnum 1) = 1 -- '1' (bit) or true (boolean)
            toBitInt (VEnum 3) = 1 -- '1' (std_logic)
            toBitInt (VEnum 7) = 1 -- 'H' (std_logic)
            toBitInt (VEnum 49) = 1 -- ASCII '1'
            toBitInt (VEnum 72) = 1 -- ASCII 'H'
            toBitInt (VEnum 104) = 1 -- ASCII 'h'
            toBitInt (VInt 1) = 1
            toBitInt (VInt 3) = 1
            toBitInt (VInt 7) = 1
            toBitInt (VInt 49) = 1
            toBitInt (VInt 72) = 1
            toBitInt (VInt 104) = 1
            toBitInt (VBit 1) = 1
            toBitInt _ = 0
            (!len, !val, !msb) =
                foldl'
                    ( \(!l, !acc, !m) b ->
                        let !bit = toBitInt b
                            !m' = if l == 0 then bit else m
                            !acc' = (acc `unsafeShiftL` 1) .|. fromIntegral bit
                         in (l + 1, acc', m')
                    )
                    (0, 0 :: Integer, 0)
                    bits
         in if isSigned && msb == 1 && len > 0
                then val - (1 `unsafeShiftL` len)
                else val

-- | Convert an Integer to a list of Value bits/logics of specified length
integerToVector :: Bool -> Int -> Integer -> [Value]
integerToVector isBit len val =
    let !normalizedVal = val .&. ((1 `unsafeShiftL` len) - 1)
        !oneVal = if isBit then VEnum 1 else VEnum 3
        !zeroVal = if isBit then VEnum 0 else VEnum 2
        go !i
            | i < 0 = []
            | testBit normalizedVal i = oneVal : go (i - 1)
            | otherwise = zeroVal : go (i - 1)
     in go (len - 1)

-- | Convert an Integer to a packed logic vector ByteString of specified length
integerToLogicVec :: Int -> Integer -> BS.ByteString
integerToLogicVec !len !val
    | len <= 64 = word64ToLogicVec len (fromIntegral val)
    | otherwise =
        let !normalizedVal = val .&. ((1 `unsafeShiftL` len) - 1)
         in fst
                ( BS.unfoldrN
                    len
                    ( \i ->
                        if i < 0
                            then Nothing
                            else Just (if testBit normalizedVal i then 3 else 2, i - 1)
                    )
                    (len - 1)
                )

-- | Convert an Integer to a packed bit vector ByteString of specified length
integerToBitVec :: Int -> Integer -> BS.ByteString
integerToBitVec !len !val
    | len <= 64 = word64ToBitVec len (fromIntegral val)
    | otherwise =
        let !normalizedVal = val .&. ((1 `unsafeShiftL` len) - 1)
         in fst
                ( BS.unfoldrN
                    len
                    ( \i ->
                        if i < 0
                            then Nothing
                            else Just (if testBit normalizedVal i then 1 else 0, i - 1)
                    )
                    (len - 1)
                )

-- | Convert any integer or vector Value into an Integer
valToInteger :: Bool -> Value -> Integer
valToInteger _ (VInt i) = fromIntegral i
valToInteger _ (VEnum i) = fromIntegral i
valToInteger isSigned (VArray items) = vectorToInteger isSigned items
valToInteger isSigned (VLogicVector bs)
    | len == 0 = 0
    | len <= 64 =
        let !val64 = logicVecToWord64 bs
         in if isSigned && testBit val64 (len - 1)
                then
                    let !shift = 64 - len
                        !s64 =
                            (fromIntegral (val64 `unsafeShiftL` shift) :: Int64)
                                `unsafeShiftR` shift
                     in toInteger s64
                else toInteger val64
    | isSigned
    , Just (h, _) <- BS.uncons bs
    , h == 3 || h == 7 =
        val - (1 `unsafeShiftL` len)
    | otherwise = val
    where
        !len = BS.length bs
        !val =
            BS.foldl'
                (\acc w -> (acc `unsafeShiftL` 1) .|. (if w == 3 || w == 7 then 1 else 0))
                (0 :: Integer)
                bs
valToInteger isSigned (VBitVector bs)
    | len == 0 = 0
    | len <= 64 =
        let !val64 = bitVecToWord64 bs
         in if isSigned && testBit val64 (len - 1)
                then
                    let !shift = 64 - len
                        !s64 =
                            (fromIntegral (val64 `unsafeShiftL` shift) :: Int64)
                                `unsafeShiftR` shift
                     in toInteger s64
                else toInteger val64
    | isSigned
    , Just (h, _) <- BS.uncons bs
    , h /= 0 =
        val - (1 `unsafeShiftL` len)
    | otherwise = val
    where
        !len = BS.length bs
        !val =
            BS.foldl'
                (\acc w -> (acc `unsafeShiftL` 1) .|. (if w /= 0 then 1 else 0))
                (0 :: Integer)
                bs
valToInteger _ VNull = 0
valToInteger _ v = error $ "Cannot convert value to integer: " ++ show v

-- | Fast conversion of Value to Int64 (for len <= 64)
{-# INLINE valToInt64 #-}
valToInt64 :: Bool -> Value -> Int64
valToInt64 isSigned v =
    case v of
        VInt i -> fromIntegral i
        VEnum i -> fromIntegral i
        VLogicVector bs ->
            let !len = BS.length bs
             in if len == 0
                    then 0
                    else
                        let !val64 = logicVecToWord64 bs
                         in if isSigned && len < 64 && testBit val64 (len - 1)
                                then
                                    let !shift = 64 - len
                                     in ( (fromIntegral (val64 `unsafeShiftL` shift) :: Int64)
                                            `unsafeShiftR` shift
                                        )
                                else fromIntegral val64
        VBitVector bs ->
            let !len = BS.length bs
             in if len == 0
                    then 0
                    else
                        let !val64 = bitVecToWord64 bs
                         in if isSigned && len < 64 && testBit val64 (len - 1)
                                then
                                    let !shift = 64 - len
                                     in ( (fromIntegral (val64 `unsafeShiftL` shift) :: Int64)
                                            `unsafeShiftR` shift
                                        )
                                else fromIntegral val64
        VArray items | length items <= 64 -> vectorToInt64 isSigned items
        _ -> fromIntegral (valToInteger isSigned v)

-- | Fast conversion of Value to Int (for len <= 64)
{-# INLINE valToInt #-}
valToInt :: Bool -> Value -> Int
valToInt isSigned v = fromIntegral (valToInt64 isSigned v)

-- | Fast conversion of Value to Word64 (for unsigned operations, len <= 64)
{-# INLINE valToWord64 #-}
valToWord64 :: Value -> Word64
valToWord64 v =
    case v of
        VInt i -> fromIntegral i
        VEnum i -> fromIntegral i
        VLogicVector bs -> logicVecToWord64 bs
        VBitVector bs -> bitVecToWord64 bs
        VArray items | length items <= 64 -> fromIntegral (vectorToInt64 False items)
        _ -> fromIntegral (valToInteger False v)

-- | Query vector length from a Value representation
getVectorLength :: Value -> Maybe Int
getVectorLength (VArray items) = Just (length items)
getVectorLength (VLogicVector bs) = Just (BS.length bs)
getVectorLength (VBitVector bs) = Just (BS.length bs)
getVectorLength _ = Nothing

-- | Execute a vector package operation in SimM
execVectorPkgCall :: VectorOp -> [MemIndex] -> MemIndex -> SimM ()
execVectorPkgCall vop actuals retDest = do
    vals <- mapM readReg actuals
    case vop of
        VecToInteger isSigned ->
            case vals of
                [v] -> writeReg retDest (VInt (fromIntegral (valToInteger isSigned v)))
                _ -> error $ "Invalid arguments for to_integer: " ++ show vals
        VecToUnsigned isBit ->
            case vals of
                [vVal, vSize] -> do
                    let size = case getIntValue vSize of
                            Just s -> s
                            _ -> error "Invalid size for to_unsigned"
                        val = valToInteger False vVal
                        !resVal =
                            if isBit
                                then VBitVector (integerToBitVec size val)
                                else VLogicVector (integerToLogicVec size val)
                    writeReg retDest resVal
                _ -> error $ "Invalid arguments for to_unsigned: " ++ show vals
        VecToSigned isBit ->
            case vals of
                [vVal, vSize] -> do
                    let size = case getIntValue vSize of
                            Just s -> s
                            _ -> error "Invalid size for to_signed"
                        val = valToInteger True vVal
                        !resVal =
                            if isBit
                                then VBitVector (integerToBitVec size val)
                                else VLogicVector (integerToLogicVec size val)
                    writeReg retDest resVal
                _ -> error $ "Invalid arguments for to_signed: " ++ show vals
        VecResize isSigned isBit ->
            case vals of
                [vVal, vSize] -> do
                    let newSize = max 0 (case getIntValue vSize of Just s -> s; _ -> 0)
                        !resVal = vecValResize isSigned isBit newSize vVal
                    writeReg retDest resVal
                _ -> error $ "Invalid arguments for resize: " ++ show vals
        VecShiftLeft _ isBit -> execShift 0 False isBit vals
        VecShiftRight isSigned isBit -> execShift 1 isSigned isBit vals
        VecRotLeft _ isBit -> execShift 2 False isBit vals
        VecRotRight _ isBit -> execShift 3 False isBit vals
        VecIsX ->
            case vals of
                [v] -> writeReg retDest (VBool (vecValIsX v))
                _ -> error $ "Invalid arguments for is_x: " ++ show vals
        VecToHString ->
            case vals of
                [v] -> writeReg retDest (VString (vecValToHString v))
                _ -> error $ "Invalid arguments for to_hstring: " ++ show vals
        _ -> do
            -- Arithmetic and Relational operators
            let (isSigned, isBit) = case vop of
                    VecAdd s b -> (s, b)
                    VecSub s b -> (s, b)
                    VecMul s b _ -> (s, b)
                    VecDiv s b -> (s, b)
                    VecRem s b -> (s, b)
                    VecMod s b -> (s, b)
                    VecEq s -> (s, False)
                    VecNeq s -> (s, False)
                    VecLt s -> (s, False)
                    VecLte s -> (s, False)
                    VecGt s -> (s, False)
                    VecGte s -> (s, False)
                makeVec resInt =
                    if isBit
                        then VBitVector (integerToBitVec len resInt)
                        else VLogicVector (integerToLogicVec len resInt)
                vectorLens = [l | Just l <- map getVectorLength vals]
                isMulOp = case vop of VecMul _ _ True -> True; _ -> False
                len = case vectorLens of
                    [] -> 32
                    [l] -> if isMulOp then 2 * l else l
                    (l1 : l2 : _) | isMulOp -> l1 + l2
                    ls -> maximum ls
                valA = case vals of (a : _) -> valToInteger isSigned a; _ -> 0
                valB = case vals of (_ : b : _) -> valToInteger isSigned b; _ -> 0
            case vop of
                VecAdd _ _ -> writeReg retDest (makeVec (valA + valB))
                VecSub _ _ ->
                    writeReg retDest (makeVec (case vals of [_] -> negate valA; _ -> valA - valB))
                VecMul _ _ _ -> writeReg retDest (makeVec (valA * valB))
                VecDiv _ _ -> writeReg retDest (makeVec (if valB == 0 then 0 else valA `div` valB))
                VecRem _ _ -> writeReg retDest (makeVec (if valB == 0 then 0 else valA `rem` valB))
                VecMod _ _ -> writeReg retDest (makeVec (if valB == 0 then 0 else valA `mod` valB))
                VecEq _ -> writeReg retDest (VBool (valA == valB))
                VecNeq _ -> writeReg retDest (VBool (valA /= valB))
                VecLt _ -> writeReg retDest (VBool (valA < valB))
                VecLte _ -> writeReg retDest (VBool (valA <= valB))
                VecGt _ -> writeReg retDest (VBool (valA > valB))
                VecGte _ -> writeReg retDest (VBool (valA >= valB))
    where
        execShift :: Int -> Bool -> Bool -> [Value] -> SimM ()
        execShift mode isSigned isBit args = case args of
            [vArg, vCnt] -> writeReg retDest (shiftVectorVal mode isSigned isBit vArg vCnt)
            _ -> error $ "Invalid arguments for vector shift/rotate: " ++ show args

-- | Execute a boxed numeric vector shift/rotate purely on 'Value' arguments.
-- @mode@: @0=shift_left@, @1=shift_right@, @2=rotate_left@, @3=rotate_right@.
shiftVectorVal :: Int -> Bool -> Bool -> Value -> Value -> Value
shiftVectorVal !mode !isSigned !isBit vArg vCnt =
    if isBit then VBitVector shifted else VLogicVector shifted
    where
        !bs = toRawVecBytes isBit vArg
        !len = BS.length bs
        !cnt = fromMaybe 0 (getIntValue vCnt)
        !zeroEl = if isBit then 0 else 2
        !shifted = case mode of
            0
                | len == 0 || cnt <= 0 -> bs
                | cnt >= len -> BS.replicate len zeroEl
                | otherwise -> BS.drop cnt bs <> BS.replicate cnt zeroEl
            1
                | len == 0 || cnt <= 0 -> bs
                | otherwise ->
                    let !fillEl = if isSigned then BS.index bs 0 else zeroEl
                     in if cnt >= len
                            then BS.replicate len fillEl
                            else BS.replicate cnt fillEl <> BS.take (len - cnt) bs
            2
                | len == 0 -> bs
                | otherwise ->
                    let !r = (if cnt >= 0 then cnt else cnt `mod` len) `rem` len
                     in if r == 0 then bs else BS.drop r bs <> BS.take r bs
            _
                | len == 0 -> bs
                | otherwise ->
                    let !r = (if cnt >= 0 then cnt else cnt `mod` len) `rem` len
                     in if r == 0 then bs else BS.drop (len - r) bs <> BS.take (len - r) bs

        toRawVecBytes :: Bool -> Value -> BS.ByteString
        toRawVecBytes _ (VBitVector b) = b
        toRawVecBytes _ (VLogicVector b) = b
        toRawVecBytes isB (VArray items) = BS.pack (map (toElemByte isB) items)
        toRawVecBytes _ _ = BS.empty

        toElemByte :: Bool -> Value -> Word8
        toElemByte isB v = case v of
            VBit b -> if isB then b .&. 1 else if (b .&. 1) /= 0 then 3 else 2
            VLogic l ->
                let w = logic9ToWord8 l in if isB then (if w == 3 || w == 7 then 1 else 0) else w
            VEnum e -> if isB then fromIntegral (e .&. 1) else fromIntegral (e .&. 0xF)
            VInt i -> if isB then (if i /= 0 then 1 else 0) else (if i /= 0 then 3 else 2)
            VBool b -> if isB then (if b then 1 else 0) else (if b then 3 else 2)
            _ -> if isB then 0 else 2

-- | Evaluate IEEE @is_x@ on a boxed scalar or vector 'Value'.
vecValIsX :: Value -> Bool
vecValIsX val = case val of
    VBit _ -> False
    VBool _ -> False
    VBitVector _ -> False
    VLogic l -> isLogicXByte (logic9ToWord8 l)
    VEnum e -> isLogicXByte (fromIntegral e)
    VInt i -> isLogicXByte (fromIntegral i)
    VLogicVector bs -> BS.any isLogicXByte bs
    VArray items -> any vecValIsX items
    _ -> False
    where
        isLogicXByte :: Word8 -> Bool
        isLogicXByte b = (b .&. 0xA) /= 2

-- | Format a boxed bit/logic vector as uppercase hexadecimal matching @std_logic_1164.to_hstring@.
vecValToHString :: Value -> T.Text
vecValToHString val = case bitsList of
    [] -> T.empty
    _ ->
        let !len = length bitsList
            !remBits = len .&. 3
            !topBits = if remBits == 0 then 4 else remBits
            (topGrp, restBits) = splitAt topBits bitsList
            groups = topGrp : chunks4 restBits
         in T.pack (map fmtGroup groups)
    where
        bitsList = case val of
            VBitVector bs -> [Right ((b .&. 1) /= 0) | b <- BS.unpack bs]
            VLogicVector bs -> map (Left . logicElem) (BS.unpack bs)
            VArray items -> map elemState items
            _ -> []

        logicElem :: Word8 -> Maybe Bool
        logicElem b = case b .&. 0xF of
            2 -> Just False
            6 -> Just False
            3 -> Just True
            7 -> Just True
            _ -> Nothing

        elemState item = case item of
            VBit b -> Right ((b .&. 1) /= 0)
            VBool b -> Right b
            VLogic l -> Left (logicElem (logic9ToWord8 l))
            VEnum e -> Left (logicElem (fromIntegral e))
            _ -> Left Nothing

        chunks4 [] = []
        chunks4 xs = let (h, t) = splitAt 4 xs in h : chunks4 t

        fmtGroup :: [Either (Maybe Bool) Bool] -> Char
        fmtGroup = go 0 True
            where
                go !acc !ok [] = if ok then hexNibbleChar acc else 'X'
                go !acc !ok (x : xs) = case x of
                    Right True -> go (acc * 2 + 1) ok xs
                    Right False -> go (acc * 2) ok xs
                    Left (Just True) -> go (acc * 2 + 1) ok xs
                    Left (Just False) -> go (acc * 2) ok xs
                    Left Nothing -> go (acc * 2) False xs

-- | Resize a boxed unsigned or signed vector matching IEEE @numeric_std.resize@.
vecValResize :: Bool -> Bool -> Int -> Value -> Value
vecValResize isSigned isBit newSize val
    | newSize <= 0 = if isBit then VBitVector BS.empty else VLogicVector BS.empty
    | isBit =
        let bits = case val of
                VBitVector bs -> [b .&. 1 | b <- BS.unpack bs]
                VLogicVector bs -> [if logicOkOne b then 1 else 0 | b <- BS.unpack bs]
                VArray items -> [if itemBitOne it then 1 else 0 | it <- items]
                _ -> []
            sw = length bits
            fillB = if isSigned && sw > 0 && headBitOne bits then 1 else 0
            cp = min sw newSize
            kept = drop (sw - cp) bits
         in VBitVector (BS.pack (replicate (newSize - cp) fillB ++ kept))
    | otherwise =
        let lgcs = case val of
                VLogicVector bs -> BS.unpack bs
                VBitVector bs -> [if (b .&. 1) /= 0 then 3 else 2 | b <- BS.unpack bs]
                VArray items -> map itemToLogic items
                _ -> []
            sw = length lgcs
            fillL = case lgcs of
                (l0 : _) | isSigned && l0 == 3 -> 3
                _ -> 2
            cp = min sw newSize
            kept = drop (sw - cp) lgcs
         in VLogicVector (BS.pack (replicate (newSize - cp) fillL ++ kept))
    where
        headBitOne (b0 : _) = b0 /= 0
        headBitOne [] = False
        logicOkOne :: Word8 -> Bool
        logicOkOne b = let n = b .&. 0xF in n == 3 || n == 7
        itemBitOne it = case it of
            VBit b -> (b .&. 1) /= 0
            VLogic l -> logicOkOne (logic9ToWord8 l)
            VEnum e -> logicOkOne (fromIntegral e)
            _ -> False
        itemToLogic it = case it of
            VLogic l -> logic9ToWord8 l
            VBit b -> if (b .&. 1) /= 0 then 3 else 2
            VEnum e -> fromIntegral e .&. 0xF
            _ -> 2
