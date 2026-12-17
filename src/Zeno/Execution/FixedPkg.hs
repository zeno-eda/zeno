{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.FixedPkg
-- Description : IEEE fixed_pkg execution engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements fixed-point arithmetic operations from 'ieee.fixed_pkg',
-- including ufixed and sfixed operations, conversions, and alignment.
module Zeno.Execution.FixedPkg
    ( execFixedPkgCall
    , evalFixedPkgPure
    , FixedVal (..)
    , toFixedVal
    , fixedValToValue
    , alignFixed
    , realToFixed
    , castFixedVal
    , getFixedArgs
    )
where

import qualified Data.ByteString as BS
import Data.List (findIndex)
import qualified Data.Text as T
import Data.Traversable (mapM)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( FixedOp (..)
    , MemIndex
    , Value (..)
    , parseArrayBounds
    )
import Zeno.Execution.Format
    ( formatHex
    , formatOctal
    , formatStdLogic
    )
import Zeno.Execution.Monad
    ( SimM
    , readReg
    , writeReg
    )

data FixedVal = FixedVal
    { fVal :: !Integer
    , fLeft :: !Int
    , fRight :: !Int
    , fDownto :: !Bool
    , fSigned :: !Bool
    }
    deriving (Show)

valueToBit :: Value -> Bool
valueToBit (VEnum i) = i == 3 || i == 7
valueToBit (VInt i) = i == 3 || i == 7
valueToBit (VBool b) = b
valueToBit _ = False

bitToValue :: Bool -> Value
bitToValue True = VEnum 3
bitToValue False = VEnum 2

-- | Convert a Value to FixedVal given bit bounds and signedness
toFixedVal :: Value -> (Int, Int, Bool) -> Bool -> FixedVal
toFixedVal v (l, r, downto) isSigned =
    FixedVal val l r downto isSigned
    where
        bits = case v of
            VArray items -> map valueToBit items
            VLogicVector bs -> map (\w -> w == 3 || w == 7) (BS.unpack bs)
            VBitVector bs -> map (/= 0) (BS.unpack bs)
            _ -> error $ "toFixedVal: expected VArray or vector, got " ++ show v
        bitsLSBFirst = if downto then reverse bits else bits
        n = length bits
        unsignedVal = foldr (\b acc -> (if b then 1 else 0) + 2 * acc) 0 bitsLSBFirst
        val
            | isSigned, msb : _ <- reverse bitsLSBFirst, msb = unsignedVal - (2 ^ n)
            | otherwise = unsignedVal

-- | Convert a FixedVal back to an array Value
fixedValToValue :: FixedVal -> Value
fixedValToValue (FixedVal val l r downto _) =
    let len = abs (l - r) + 1
        valUnsigned = val `mod` (2 ^ len)
        bitsLSBFirst = map (\i -> odd (valUnsigned `div` (2 ^ i))) [0 .. len - 1]
        bits = if downto then reverse bitsLSBFirst else bits
     in VArray (map bitToValue bits)

-- | Align two fixed point values to a common binary point
alignFixed :: FixedVal -> FixedVal -> (Integer, Integer, Int)
alignFixed x y =
    let rCommon = min (fRight x) (fRight y)
        valX = fVal x * (2 ^ (fRight x - rCommon))
        valY = fVal y * (2 ^ (fRight y - rCommon))
     in (valX, valY, rCommon)

-- | Convert a Double to a FixedVal
realToFixed :: Double -> (Int, Int, Bool) -> Bool -> FixedVal
realToFixed v (l, r, downto) isSigned =
    let val = round (v * (2.0 ** fromIntegral (negate r)))
     in FixedVal val l r downto isSigned

-- | Scale a FixedVal to target bounds
castFixedVal :: FixedVal -> Int -> Int -> FixedVal
castFixedVal (FixedVal val _ r downto isSigned) lDest rDest =
    let scale = r - rDest
        valScaled =
            if scale >= 0
                then val * (2 ^ scale)
                else val `div` (2 ^ negate scale)
     in FixedVal valScaled lDest rDest downto isSigned

-- | Parse arguments for fixed package operations
getFixedArgs :: [Value] -> [(Int, Int, Bool)] -> Bool -> [Either FixedVal Double]
getFixedArgs [] _ _ = []
getFixedArgs (VArray items : vs) (b : bs) isSigned =
    Left (toFixedVal (VArray items) b isSigned) : getFixedArgs vs bs isSigned
getFixedArgs (VLogicVector bs' : vs) (b : bs) isSigned =
    Left (toFixedVal (VLogicVector bs') b isSigned) : getFixedArgs vs bs isSigned
getFixedArgs (VBitVector bs' : vs) (b : bs) isSigned =
    Left (toFixedVal (VBitVector bs') b isSigned) : getFixedArgs vs bs isSigned
getFixedArgs (VReal r : vs) bs isSigned =
    Right r : getFixedArgs vs bs isSigned
getFixedArgs (_ : vs) bs isSigned =
    getFixedArgs vs bs isSigned

-- | Execute a fixed point operation in SimM
execFixedPkgCall :: FixedOp -> [MemIndex] -> MemIndex -> SimM ()
execFixedPkgCall fop actuals retDest = do
    vals <- mapM readReg actuals
    writeReg retDest (evalFixedPkgPure fop vals)

-- | Purely evaluate a fixed-point package operation on concrete 'Value' arguments.
evalFixedPkgPure :: FixedOp -> [Value] -> Value
evalFixedPkgPure fop vals =
    let (boundsList, isSigned, fn) = case fop of
            FixedAdd bs s -> (bs, s, "+")
            FixedSub bs s -> (bs, s, "-")
            FixedMul bs s -> (bs, s, "*")
            FixedDiv bs s -> (bs, s, "/")
            FixedRem bs s -> (bs, s, "rem")
            FixedMod bs s -> (bs, s, "mod")
            FixedEq bs s -> (bs, s, "=")
            FixedNeq bs s -> (bs, s, "/=")
            FixedLt bs s -> (bs, s, "<")
            FixedLte bs s -> (bs, s, "<=")
            FixedGt bs s -> (bs, s, ">")
            FixedGte bs s -> (bs, s, ">=")
            FixedAbs bs s -> (bs, s, "abs")
            FixedResize bs s -> (bs, s, "resize")
            FixedToReal bs s -> (bs, s, "to_real")
            FixedToInteger bs s -> (bs, s, "to_integer")
            FixedToUnsigned bs s -> (bs, s, "to_unsigned")
            FixedToSigned bs s -> (bs, s, "to_signed")
            FixedToUFixed bs -> (bs, False, "to_ufixed")
            FixedToSFixed bs -> (bs, True, "to_sfixed")
            FixedToString bs s -> (bs, s, "to_string")
            FixedToHString bs s -> (bs, s, "to_hstring")
            FixedToOString bs s -> (bs, s, "to_ostring")
            FixedAddCarry bs s -> (bs, s, "add_carry")
            FixedMac bs s -> (bs, s, "mac")
            FixedFindLeftmost bs s -> (bs, s, "find_leftmost")
            FixedFindRightmost bs s -> (bs, s, "find_rightmost")
            FixedToSlv -> ([], False, "to_slv")
            FixedToSuv -> ([], False, "to_suv")
            FixedUFixedHigh -> ([], False, "ufixed_high")
            FixedUFixedLow -> ([], False, "ufixed_low")
            FixedSFixedHigh -> ([], True, "sfixed_high")
            FixedSFixedLow -> ([], True, "sfixed_low")
            FixedGeneric f rawName ->
                (parseArrayBounds rawName, "sfixed" `T.isInfixOf` T.toLower rawName, f)
        fixedArgs = getFixedArgs vals boundsList isSigned
     in case fn of
            "+" ->
                case fixedArgs of
                    [Left x] ->
                        fixedValToValue x
                    [Left x, Left y] ->
                        let (valX, valY, rCommon) = alignFixed x y
                            valRes = valX + valY
                            lRes = max (fLeft x) (fLeft y) + 1
                            rRes = rCommon
                            res = FixedVal valRes lRes rRes True isSigned
                         in fixedValToValue res
                    [Left x, Right y] ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                            valRes = valX + valY
                            res = FixedVal valRes (fLeft x) (fRight x) (fDownto x) isSigned
                         in fixedValToValue res
                    [Right x, Left y] ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                            valRes = valX + valY
                            res = FixedVal valRes (fLeft y) (fRight y) (fDownto y) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg +: " ++ show vals
            "-" ->
                case fixedArgs of
                    [Left x] ->
                        let res =
                                FixedVal (negate (fVal x)) (fLeft x) (fRight x) (fDownto x) isSigned
                         in fixedValToValue res
                    [Left x, Left y] ->
                        let (valX, valY, rCommon) = alignFixed x y
                            valRes = valX - valY
                            lRes = max (fLeft x) (fLeft y) + 1
                            rRes = rCommon
                            res = FixedVal valRes lRes rRes True isSigned
                         in fixedValToValue res
                    [Left x, Right y] ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                            valRes = valX - valY
                            res = FixedVal valRes (fLeft x) (fRight x) (fDownto x) isSigned
                         in fixedValToValue res
                    [Right x, Left y] ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                            valRes = valX - valY
                            res = FixedVal valRes (fLeft y) (fRight y) (fDownto y) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg -: " ++ show vals
            "abs" ->
                case fixedArgs of
                    [Left x] ->
                        let res = FixedVal (abs (fVal x)) (fLeft x) (fRight x) (fDownto x) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg abs: " ++ show vals
            "*" ->
                case fixedArgs of
                    [Left x, Left y] ->
                        let valRes = fVal x * fVal y
                            lRes = fLeft x + fLeft y + 1
                            rRes = fRight x + fRight y
                            res = FixedVal valRes lRes rRes True isSigned
                         in fixedValToValue res
                    [Left x, Right y] ->
                        let valRes = round (fromIntegral (fVal x) * y)
                            res = FixedVal valRes (fLeft x) (fRight x) (fDownto x) isSigned
                         in fixedValToValue res
                    [Right x, Left y] ->
                        let valRes = round (x * fromIntegral (fVal y))
                            res = FixedVal valRes (fLeft y) (fRight y) (fDownto y) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg *: " ++ show vals
            "/" ->
                case fixedArgs of
                    [Left x, Left y] ->
                        let lRes = fLeft x - fRight y + 1
                            rRes = fRight x - fLeft y - 1
                            divisor = fVal y
                         in if divisor == 0
                                then fixedValToValue (FixedVal 0 lRes rRes True isSigned)
                                else
                                    let scale = rRes - fRight x + fRight y
                                        scaledNumerator =
                                            if scale >= 0
                                                then fVal x * (2 ^ scale)
                                                else fVal x `div` (2 ^ negate scale)
                                        valRes = scaledNumerator `div` divisor
                                        res = FixedVal valRes lRes rRes True isSigned
                                     in fixedValToValue res
                    [Left x, Right y] ->
                        if y == 0
                            then
                                fixedValToValue
                                    (FixedVal 0 (fLeft x) (fRight x) (fDownto x) isSigned)
                            else
                                let valRes = round (fromIntegral (fVal x) / y)
                                    res = FixedVal valRes (fLeft x) (fRight x) (fDownto x) isSigned
                                 in fixedValToValue res
                    [Right x, Left y] ->
                        let divisor = fromIntegral (fVal y) * (2.0 ** fromIntegral (fRight y))
                         in if divisor == 0
                                then
                                    fixedValToValue
                                        (FixedVal 0 (fLeft y) (fRight y) (fDownto y) isSigned)
                                else
                                    let valRes =
                                            round
                                                ( (x / divisor)
                                                    * (2.0 ** fromIntegral (negate (fRight y)))
                                                )
                                        res =
                                            FixedVal
                                                valRes
                                                (fLeft y)
                                                (fRight y)
                                                (fDownto y)
                                                isSigned
                                     in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg /: " ++ show vals
            "rem" ->
                case fixedArgs of
                    [Left x, Left y] ->
                        let (valX, valY, rCommon) = alignFixed x y
                         in if valY == 0
                                then
                                    fixedValToValue
                                        (FixedVal 0 (fLeft x) (fRight x) (fDownto x) isSigned)
                                else
                                    let valResCommon = valX `rem` valY
                                        valRes = valResCommon `div` (2 ^ (fRight x - rCommon))
                                        res =
                                            FixedVal
                                                valRes
                                                (fLeft x)
                                                (fRight x)
                                                (fDownto x)
                                                isSigned
                                     in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg rem: " ++ show vals
            "mod" ->
                case fixedArgs of
                    [Left x, Left y] ->
                        let (valX, valY, rCommon) = alignFixed x y
                         in if valY == 0
                                then
                                    fixedValToValue
                                        (FixedVal 0 (fLeft x) (fRight x) (fDownto x) isSigned)
                                else
                                    let valResCommon = valX `mod` valY
                                        valRes = valResCommon `div` (2 ^ (fRight x - rCommon))
                                        res =
                                            FixedVal
                                                valRes
                                                (fLeft x)
                                                (fRight x)
                                                (fDownto x)
                                                isSigned
                                     in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg mod: " ++ show vals
            "=" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX == valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX == valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX == valY)
                    _ -> error $ "Invalid arguments for fixed_pkg =: " ++ show vals
            "/=" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX /= valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX /= valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX /= valY)
                    _ -> error $ "Invalid arguments for fixed_pkg /=: " ++ show vals
            "<" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX < valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX < valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX < valY)
                    _ -> error $ "Invalid arguments for fixed_pkg <: " ++ show vals
            ">" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX > valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX > valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX > valY)
                    _ -> error $ "Invalid arguments for fixed_pkg >: " ++ show vals
            "<=" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX <= valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX <= valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX <= valY)
                    _ -> error $ "Invalid arguments for fixed_pkg <=: " ++ show vals
            ">=" ->
                case (fixedArgs, vals) of
                    ([Left x, Left y], _) ->
                        let (valX, valY, _) = alignFixed x y
                         in VBool (valX >= valY)
                    ([Left x, Right y], _) ->
                        let yFixed = realToFixed y (fLeft x, fRight x, fDownto x) isSigned
                            (valX, valY, _) = alignFixed x yFixed
                         in VBool (valX >= valY)
                    ([Right x, Left y], _) ->
                        let xFixed = realToFixed x (fLeft y, fRight y, fDownto y) isSigned
                            (valX, valY, _) = alignFixed xFixed y
                         in VBool (valX >= valY)
                    _ -> error $ "Invalid arguments for fixed_pkg >=: " ++ show vals
            "resize" ->
                case (fixedArgs, vals) of
                    ([Left arg], [_, VInt leftIdx, VInt rightIdx]) ->
                        let scale = fRight arg - rightIdx
                            valRes =
                                if scale >= 0
                                    then fVal arg * (2 ^ scale)
                                    else fVal arg `div` (2 ^ negate scale)
                            res = FixedVal valRes leftIdx rightIdx (fDownto arg) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg resize: " ++ show vals
            "add_carry" ->
                case (fixedArgs, vals) of
                    ([Left l, Left r], [_, _, carryIn]) ->
                        let (valL, valR, _) = alignFixed l r
                            carryVal = if valueToBit carryIn then 1 else 0
                            valRes = valL + valR + carryVal
                            lRes = fLeft l
                            rRes = fRight l
                            res = FixedVal valRes lRes rRes (fDownto l) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg add_carry: " ++ show vals
            "mac" ->
                case (fixedArgs, vals) of
                    ([Left l, Left r, Left addVal], _) ->
                        let prodVal = fVal l * fVal r
                            prodRight = fRight l + fRight r
                            prodLeft = fLeft l + fLeft r + 1
                            prod = FixedVal prodVal prodLeft prodRight (fDownto l) isSigned
                            (valProd, valAdd, rCommon) = alignFixed prod addVal
                            valResCommon = valProd + valAdd
                            valRes =
                                if fRight l >= rCommon
                                    then valResCommon * (2 ^ (fRight l - rCommon))
                                    else valResCommon `div` (2 ^ (rCommon - fRight l))
                            res = FixedVal valRes (fLeft l) (fRight l) (fDownto l) isSigned
                         in fixedValToValue res
                    _ -> error $ "Invalid arguments for fixed_pkg mac: " ++ show vals
            "find_leftmost" ->
                case (fixedArgs, vals) of
                    ([Left arg], [_, yVal]) ->
                        let yBit = valueToBit yVal
                            VArray items = fixedValToValue arg
                            matchIdx = findIndex (\item -> valueToBit item == yBit) items
                            l = fLeft arg
                            r = fRight arg
                            downto = fDownto arg
                            res = case matchIdx of
                                Just idx -> if downto then l - idx else l + idx
                                Nothing -> if downto then r - 1 else r + 1
                         in VInt res
                    _ -> error $ "Invalid arguments for fixed_pkg find_leftmost: " ++ show vals
            "find_rightmost" ->
                case (fixedArgs, vals) of
                    ([Left arg], [_, yVal]) ->
                        let yBit = valueToBit yVal
                            VArray items = fixedValToValue arg
                            matchIdx = findIndex (\item -> valueToBit item == yBit) (reverse items)
                            l = fLeft arg
                            r = fRight arg
                            downto = fDownto arg
                            res = case matchIdx of
                                Just idx -> if downto then r + idx else r - idx
                                Nothing -> if downto then l + 1 else l - 1
                         in VInt res
                    _ -> error $ "Invalid arguments for fixed_pkg find_rightmost: " ++ show vals
            "to_real" ->
                case fixedArgs of
                    [Left x] ->
                        let r = fromIntegral (fVal x) * (2.0 ** fromIntegral (fRight x))
                         in VReal r
                    _ -> error $ "Invalid arguments for fixed_pkg to_real: " ++ show vals
            "to_integer" ->
                case fixedArgs of
                    [Left x] ->
                        let scale = fRight x
                            i =
                                if scale >= 0
                                    then fVal x * (2 ^ scale)
                                    else fVal x `quot` (2 ^ negate scale)
                         in VInt (fromIntegral i)
                    _ -> error $ "Invalid arguments for fixed_pkg to_integer: " ++ show vals
            "to_unsigned" ->
                case (fixedArgs, vals) of
                    ([Left x], [_, VInt size]) ->
                        let scale = fRight x
                            i =
                                if scale >= 0
                                    then fVal x * (2 ^ scale)
                                    else fVal x `quot` (2 ^ negate scale)
                            unsignedVal = i `mod` (2 ^ size)
                            bits = map (\idx -> odd (unsignedVal `div` (2 ^ idx))) [0 .. size - 1]
                            resBits = reverse bits
                         in VArray (map bitToValue resBits)
                    _ -> error $ "Invalid arguments for fixed_pkg to_unsigned: " ++ show vals
            "to_signed" ->
                case (fixedArgs, vals) of
                    ([Left x], [_, VInt size]) ->
                        let scale = fRight x
                            i =
                                if scale >= 0
                                    then fVal x * (2 ^ scale)
                                    else fVal x `quot` (2 ^ negate scale)
                            signedVal = i `mod` (2 ^ size)
                            bits = map (\idx -> odd (signedVal `div` (2 ^ idx))) [0 .. size - 1]
                            resBits = reverse bits
                         in VArray (map bitToValue resBits)
                    _ -> error $ "Invalid arguments for fixed_pkg to_signed: " ++ show vals
            "to_slv" ->
                case vals of
                    [v] -> v
                    _ -> error $ "Invalid arguments for fixed_pkg to_slv: " ++ show vals
            "to_suv" ->
                case vals of
                    [v] -> v
                    _ -> error $ "Invalid arguments for fixed_pkg to_suv: " ++ show vals
            "to_string" ->
                case vals of
                    [v] ->
                        let str = formatStdLogic v
                         in VArray (map (VEnum . fromEnum) str)
                    _ -> error $ "Invalid arguments for fixed_pkg to_string: " ++ show vals
            "to_hstring" ->
                case vals of
                    [v] ->
                        let str = formatHex False v
                         in VArray (map (VEnum . fromEnum) str)
                    _ -> error $ "Invalid arguments for fixed_pkg to_hstring: " ++ show vals
            "to_ostring" ->
                case vals of
                    [v] ->
                        let str = formatOctal False v
                         in VArray (map (VEnum . fromEnum) str)
                    _ -> error $ "Invalid arguments for fixed_pkg to_ostring: " ++ show vals
            "to_ufixed" ->
                case vals of
                    [VReal r, VInt leftIdx, VInt rightIdx] ->
                        let f =
                                realToFixed
                                    r
                                    (fromIntegral leftIdx, fromIntegral rightIdx, True)
                                    False
                         in fixedValToValue f
                    _ -> error $ "Invalid arguments for fixed_pkg to_ufixed: " ++ show vals
            "to_sfixed" ->
                case vals of
                    [VReal r, VInt leftIdx, VInt rightIdx] ->
                        let f =
                                realToFixed
                                    r
                                    (fromIntegral leftIdx, fromIntegral rightIdx, True)
                                    True
                         in fixedValToValue f
                    _ -> error $ "Invalid arguments for fixed_pkg to_sfixed: " ++ show vals
            "ufixed_high" ->
                case vals of
                    [VInt l, VInt _] -> VInt l
                    _ -> error $ "Invalid arguments for ufixed_high: " ++ show vals
            "ufixed_low" ->
                case vals of
                    [VInt _, VInt r] -> VInt r
                    _ -> error $ "Invalid arguments for ufixed_low: " ++ show vals
            "sfixed_high" ->
                case vals of
                    [VInt l, VInt _] -> VInt l
                    _ -> error $ "Invalid arguments for sfixed_high: " ++ show vals
            "sfixed_low" ->
                case vals of
                    [VInt _, VInt r] -> VInt r
                    _ -> error $ "Invalid arguments for sfixed_low: " ++ show vals
            _ -> error $ "Unknown fixed_pkg call: " ++ T.unpack fn
