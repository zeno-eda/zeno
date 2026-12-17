{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.Format
-- Description : Value stringification, radix conversion, and parsing utilities
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides string formatting and parsing routines for VHDL simulation values,
-- including hexadecimal, octal, std_logic, bit, scalar, and composite representations.
module Zeno.Execution.Format
    ( -- * Value Formatting
      formatValue
    , valToString
    , valToOpenMode
    , getIntValue
    , formatStdLogic
    , formatBit
    , formatHex
    , formatOctal
    , padString

      -- * Value Parsing
    , parseTypedValue
    , parseStandard
    , parseStdLogic
    , parseBit
    , parseHex
    , parseOctal

      -- * Scalar Image and Value Attributes
    , evalImagePure
    , evalValuePure

      -- * Character and Radix Conversion Helpers
    , charToStdLogic
    , stdLogicToChar
    , chunkList
    , bitsToHex
    , bitsToOctal
    , hexDigitToBits
    , octalDigitToBits
    )
where

-- Standard Libraries
import qualified Data.ByteString as BS
import Data.Char (isDigit, isSpace, toUpper)
import qualified Data.IntMap.Strict as IM
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified System.IO as SIO
import Text.Read (readMaybe)

-- Zeno Modules
import Zeno.Elaboration.IR
    ( Logic9 (..)
    , ScalarFormat (..)
    , Value (..)
    , logic9ToChar
    , toBitVector
    , toLogicVector
    )

-- | Extract a raw string from a string or character array Value
valToString :: Value -> String
valToString (VString t) = T.unpack t
valToString (VLogicVector bs) = map (toEnum . fromIntegral) (BS.unpack bs)
valToString (VArray items) = map itemToChar items
    where
        itemToChar (VEnum i) = toEnum i
        itemToChar (VInt i) = toEnum i
        itemToChar (VBool b) = if b then '1' else '0'
        itemToChar v = error $ "valToString: non-char array element: " ++ show v
valToString v = error $ "valToString: not a string value: " ++ show v

-- | Convert a file open mode Value to standard System.IO.IOMode
valToOpenMode :: Value -> SIO.IOMode
valToOpenMode (VEnum 0) = SIO.ReadMode
valToOpenMode (VEnum 1) = SIO.WriteMode
valToOpenMode (VEnum 2) = SIO.AppendMode
valToOpenMode (VEnum 3) = SIO.ReadWriteMode
valToOpenMode (VInt 0) = SIO.ReadMode
valToOpenMode (VInt 1) = SIO.WriteMode
valToOpenMode (VInt 2) = SIO.AppendMode
valToOpenMode (VInt 3) = SIO.ReadWriteMode
valToOpenMode v = error $ "valToOpenMode: invalid open mode value: " ++ show v

-- | Helper to get integer value from VInt or VEnum
getIntValue :: Value -> Maybe Int
getIntValue (VInt i) = Just i
getIntValue (VEnum i) = Just i
getIntValue _ = Nothing

-- | Convert a character to std_logic integer code (0-8)
charToStdLogic :: Char -> Int
charToStdLogic c = case toUpper c of
    'U' -> 0
    'X' -> 1
    '0' -> 2
    '1' -> 3
    'Z' -> 4
    'W' -> 5
    'L' -> 6
    'H' -> 7
    '-' -> 8
    _ -> 1 -- Default to 'X'

-- | Convert std_logic integer code (0-8) to display character
stdLogicToChar :: Int -> Char
stdLogicToChar = \case
    0 -> 'U'
    1 -> 'X'
    2 -> '0'
    3 -> '1'
    4 -> 'Z'
    5 -> 'W'
    6 -> 'L'
    7 -> 'H'
    8 -> '-'
    _ -> 'X'

-- | Split a list into fixed-sized chunks
chunkList :: Int -> [a] -> [[a]]
chunkList _ [] = []
chunkList n xs = take n xs : chunkList n (drop n xs)

-- | Convert a 4-character bit chunk into a hexadecimal character
bitsToHex :: String -> Char
bitsToHex chunk
    | any (`notElem` ("01" :: String)) chunk =
        case chunk of
            (c : cs) | all (== c) cs -> c
            _ -> 'X'
    | otherwise =
        case chunk of
            "0000" -> '0'
            "0001" -> '1'
            "0010" -> '2'
            "0011" -> '3'
            "0100" -> '4'
            "0101" -> '5'
            "0110" -> '6'
            "0111" -> '7'
            "1000" -> '8'
            "1001" -> '9'
            "1010" -> 'A'
            "1011" -> 'B'
            "1100" -> 'C'
            "1101" -> 'D'
            "1110" -> 'E'
            "1111" -> 'F'
            _ -> 'X'

-- | Convert a 3-character bit chunk into an octal character
bitsToOctal :: String -> Char
bitsToOctal chunk
    | any (`notElem` ("01" :: String)) chunk =
        case chunk of
            (c : cs) | all (== c) cs -> c
            _ -> 'X'
    | otherwise =
        case chunk of
            "000" -> '0'
            "001" -> '1'
            "010" -> '2'
            "011" -> '3'
            "100" -> '4'
            "101" -> '5'
            "110" -> '6'
            "111" -> '7'
            _ -> 'X'

-- | Expand a hexadecimal digit into 4 bits
hexDigitToBits :: Char -> String
hexDigitToBits c = case toUpper c of
    '0' -> "0000"
    '1' -> "0001"
    '2' -> "0010"
    '3' -> "0011"
    '4' -> "0100"
    '5' -> "0101"
    '6' -> "0110"
    '7' -> "0111"
    '8' -> "1000"
    '9' -> "1001"
    'A' -> "1010"
    'B' -> "1011"
    'C' -> "1100"
    'D' -> "1101"
    'E' -> "1110"
    'F' -> "1111"
    sp | sp `elem` ("UXZWLH-" :: String) -> replicate 4 sp
    _ -> "XXXX"

-- | Expand an octal digit into 3 bits
octalDigitToBits :: Char -> String
octalDigitToBits c = case toUpper c of
    '0' -> "000"
    '1' -> "001"
    '2' -> "010"
    '3' -> "011"
    '4' -> "100"
    '5' -> "101"
    '6' -> "110"
    '7' -> "111"
    sp | sp `elem` ("UXZWLH-" :: String) -> replicate 3 sp
    _ -> "XXX"

-- | Parse standard logic scalar/vector from string
parseStdLogic :: Value -> String -> (Value, String, Bool)
parseStdLogic template str = case template of
    VArray items
        | length rest >= len ->
            (VArray (map (VEnum . charToStdLogic) (take len rest)), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = length items
    VLogicVector bs
        | length rest >= len ->
            ( VLogicVector (BS.pack (map (fromIntegral . charToStdLogic) (take len rest)))
            , drop len rest
            , True
            )
        | otherwise -> (template, str, False)
        where
            len = BS.length bs
    _ -> case rest of
        (c : remStr) -> (VEnum (charToStdLogic c), remStr, True)
        [] -> (template, str, False)
    where
        rest = dropWhile isSpace str

-- | Parse bit scalar/vector from string
parseBit :: Value -> String -> (Value, String, Bool)
parseBit template str = case template of
    VBitVector bs
        | length rest >= len ->
            (VBitVector (BS.pack (map charToBitWord (take len rest))), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = BS.length bs
    VArray items
        | length rest >= len ->
            ( VArray (map (VEnum . fromIntegral . charToBitWord) (take len rest))
            , drop len rest
            , True
            )
        | otherwise -> (template, str, False)
        where
            len = length items
    VLogicVector bs
        | length rest >= len ->
            (VLogicVector (BS.pack (map charToBitWord (take len rest))), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = BS.length bs
    _ -> case rest of
        ('0' : remStr) -> (VEnum 0, remStr, True)
        ('1' : remStr) -> (VEnum 1, remStr, True)
        _ -> (template, str, False)
    where
        rest = dropWhile isSpace str
        charToBitWord c = if c == '1' then 1 else 0

-- | Parse standard VHDL values (boolean, integer, string, char array) from string
parseStandard :: Value -> String -> (Value, String, Bool)
parseStandard template str = case template of
    VBool _ -> case rest of
        ('t' : 'r' : 'u' : 'e' : remStr) -> (VBool True, remStr, True)
        ('f' : 'a' : 'l' : 's' : 'e' : remStr) -> (VBool False, remStr, True)
        _ -> (template, str, False)
    VInt _
        | Just n <- readMaybe digits -> (VInt (sign n), remDigits, True)
        | otherwise -> (template, str, False)
        where
            (sign, rest') = case rest of
                ('-' : r) -> (negate, r)
                ('+' : r) -> (id, r)
                _ -> (id, rest)
            (digits, remDigits) = span isDigit rest'
    VString t
        | length rest >= len -> (VString (T.pack (take len rest)), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = T.length t
    VArray items
        | length rest >= len ->
            (VArray (map (VEnum . fromEnum) (take len rest)), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = length items
    VLogicVector bs
        | length rest >= len ->
            (toLogicVector (map (VEnum . fromEnum) (take len rest)), drop len rest, True)
        | otherwise -> (template, str, False)
        where
            len = BS.length bs
    VBitVector bs
        | length rest >= len ->
            ( VBitVector (BS.pack (map (\c -> if c == '1' then 1 else 0) (take len rest)))
            , drop len rest
            , True
            )
        | otherwise -> (template, str, False)
        where
            len = BS.length bs
    VBit _ -> case rest of
        ('0' : remStr) -> (VBit 0, remStr, True)
        ('1' : remStr) -> (VBit 1, remStr, True)
        _ -> (template, str, False)
    VEnum _ -> case rest of
        (c : remStr) -> (VEnum (fromEnum c), remStr, True)
        [] -> (template, str, False)
    _ -> (template, str, False)
    where
        rest = dropWhile isSpace str

-- | Dispatch parsing by expected target type
parseTypedValue :: Bool -> Bool -> Value -> String -> (Value, String, Bool)
parseTypedValue isStdLogic isBit
    | isStdLogic = parseStdLogic
    | isBit = parseBit
    | otherwise = parseStandard

-- | Format std_logic scalar or vector
formatStdLogic :: Value -> String
formatStdLogic (VLogic l) = [logic9ToChar l]
formatStdLogic (VBit b) = if b == 1 then "1" else "0"
formatStdLogic (VEnum i) = [stdLogicToChar i]
formatStdLogic (VInt i) = [stdLogicToChar i]
formatStdLogic (VLogicVector bs) = map (stdLogicToChar . fromIntegral) (BS.unpack bs)
formatStdLogic (VBitVector bs) = map (\w -> if w /= 0 then '1' else '0') (BS.unpack bs)
formatStdLogic (VArray items) =
    map (\case VEnum i -> stdLogicToChar i; VInt i -> stdLogicToChar i; _ -> 'X') items
formatStdLogic v = formatValue v

-- | Format bit scalar or vector
formatBit :: Value -> String
formatBit (VBit 0) = "0"
formatBit (VBit 1) = "1"
formatBit (VEnum 0) = "0"
formatBit (VEnum 1) = "1"
formatBit (VInt 0) = "0"
formatBit (VInt 1) = "1"
formatBit (VBitVector bs) = map (\case 0 -> '0'; 1 -> '1'; _ -> '0') (BS.unpack bs)
formatBit (VLogicVector bs) = map (\case 0 -> '0'; 1 -> '1'; _ -> '0') (BS.unpack bs)
formatBit (VArray items) =
    map (\case VEnum 0 -> '0'; VEnum 1 -> '1'; VInt 0 -> '0'; VInt 1 -> '1'; _ -> '0') items
formatBit v = formatValue v

-- | General string representation of any Value
formatValue :: Value -> String
formatValue (VBool b) = if b then "true" else "false"
formatValue (VInt i) = show i
formatValue (VReal r) = show r
formatValue (VBit 0) = "'0'"
formatValue (VBit 1) = "'1'"
formatValue (VLogic l) = [logic9ToChar l]
formatValue (VEnum i) = [toEnum i]
formatValue (VString t) = T.unpack t
formatValue (VArray vals)
    | all isCharEnum vals = map (\case VEnum i -> toEnum i; VInt i -> toEnum i; _ -> '?') vals
    | otherwise = "(" ++ intercalate ", " (map formatValue vals) ++ ")"
    where
        isCharEnum (VEnum _) = True
        isCharEnum _ = False
formatValue (VRecordVal fields) =
    "(" ++ intercalate ", " [formatValue v | (_, v) <- IM.toAscList fields] ++ ")"
formatValue (VMirrorVal fields) =
    "("
        ++ intercalate ", " [T.unpack k ++ " => " ++ formatValue v | (k, v) <- Map.toList fields]
        ++ ")"
formatValue VNull = "null"
formatValue (VHeapRef h) = if h == 0 then "null" else "heapref(" ++ show h ++ ")"
formatValue (VFile f) = "file(" ++ show f ++ ")"
formatValue (VTime t) = show t ++ " fs"
formatValue (VBitVector bs) = map (\w -> if w /= 0 then '1' else '0') (BS.unpack bs)
formatValue (VLogicVector bs) = formatValue (VArray (map (VEnum . fromIntegral) (BS.unpack bs)))
formatValue v = show v

-- | Generic helper for radix (hex/octal) vector parsing.
parseRadix :: Int -> (Char -> String) -> Bool -> Value -> String -> (Value, String, Bool)
parseRadix groupWidth digitToBits = go
    where
        go _ (VBitVector bs) str =
            case go True (VArray (map (VEnum . fromIntegral) (BS.unpack bs))) str of
                (VArray items, rest, ok) -> (toBitVector items, rest, ok)
                other -> other
        go isBit (VArray items) str
            | length rest >= numDigits = (VArray parsedItems, drop numDigits rest, True)
            | otherwise = (VArray items, str, False)
            where
                rest = dropWhile isSpace str
                n = length items
                numDigits = (n + groupWidth - 1) `div` groupWidth
                elemIsBit = isBit || not (any (\case VEnum x -> x > 1; _ -> False) items)
                digits = take numDigits rest
                bitString = concatMap digitToBits digits
                bits = drop (length bitString - n) bitString
                toElem c
                    | elemIsBit = VEnum (if c == '1' then 1 else 0)
                    | otherwise = VEnum (charToStdLogic c)
                parsedItems = map toElem bits
        go _ (VLogicVector bs) str =
            case go False (VArray (map (VEnum . fromIntegral) (BS.unpack bs))) str of
                (VArray items, rest, ok) -> (toLogicVector items, rest, ok)
                other -> other
        go _ template str = (template, str, False)

-- | Generic helper for radix (hex/octal) vector formatting.
formatRadix :: Int -> (String -> Char) -> Bool -> Value -> String
formatRadix groupWidth chunkToChar = go
    where
        go _ (VBitVector bs) = go True (VArray (map (VEnum . fromIntegral) (BS.unpack bs)))
        go isBit (VArray items) = map chunkToChar (chunkList groupWidth padded)
            where
                elemIsBit = isBit || not (any (\case VEnum x -> x > 1; _ -> False) items)
                stdLogicStr
                    | elemIsBit =
                        map
                            ( \case
                                VEnum 0 -> '0'
                                VEnum 1 -> '1'
                                VInt 0 -> '0'
                                VInt 1 -> '1'
                                _ -> '0'
                            )
                            items
                    | otherwise =
                        map
                            ( \case
                                VEnum i -> stdLogicToChar i
                                VInt i -> stdLogicToChar i
                                _ -> 'X'
                            )
                            items
                n = length stdLogicStr
                padLen = (groupWidth - (n `mod` groupWidth)) `mod` groupWidth
                padded = replicate padLen '0' ++ stdLogicStr
        go isBit (VLogicVector bs) = go isBit (VArray (map (VEnum . fromIntegral) (BS.unpack bs)))
        go _ v = formatValue v

-- | Parse hexadecimal representation into a vector Value
parseHex :: Bool -> Value -> String -> (Value, String, Bool)
parseHex = parseRadix 4 hexDigitToBits

-- | Format a vector Value in hexadecimal
formatHex :: Bool -> Value -> String
formatHex = formatRadix 4 bitsToHex

-- | Parse octal representation into a vector Value
parseOctal :: Bool -> Value -> String -> (Value, String, Bool)
parseOctal = parseRadix 3 octalDigitToBits

-- | Format a vector Value in octal
formatOctal :: Bool -> Value -> String
formatOctal = formatRadix 3 bitsToOctal

-- | Pad a string to field width with justification
padString :: String -> Bool -> Int -> String
padString str justified field
    | len >= field = str
    | justified = pad ++ str
    | otherwise = str ++ pad
    where
        len = length str
        pad = replicate (field - len) ' '

-- | Pure evaluation of VHDL @'image@ attribute using a lowered 'ScalarFormat'.
evalImagePure :: ScalarFormat -> Value -> Value
evalImagePure fmt v = VArray (map (VEnum . fromEnum) str)
    where
        str = case (fmt, v) of
            (FmtInt, VInt i) -> show i
            (FmtTime, VInt i) -> show i
            (FmtTime, VTime t) -> show t
            (FmtReal, VReal r) -> show r
            (FmtEnum lits, VEnum i)
                | i >= 0
                , Just lit <- listToMaybe (drop i lits) ->
                    T.unpack lit
                | otherwise -> show i
            (_, VBool True) -> "TRUE"
            (_, VBool False) -> "FALSE"
            _ -> formatValue v

-- | Pure evaluation of VHDL @'value@ attribute using a lowered 'ScalarFormat'.
evalValuePure :: ScalarFormat -> Value -> Value
evalValuePure fmt v = case v of
    VString _ -> parseStr (extractStr v)
    VArray _ -> parseStr (extractStr v)
    _ -> error "Value attribute requires a string"
    where
        extractStr (VString s) = T.unpack s
        extractStr (VArray items) =
            map (\case VEnum c -> toEnum c; _ -> '?') items
        extractStr _ = ""
        stripQuotes ('"' : rest)
            | '"' : revBody <- reverse rest = reverse revBody
        stripQuotes other = other
        parseStr raw =
            let stripped = stripQuotes raw
             in case fmt of
                    FmtEnum lits ->
                        case lookup
                            (map toUpper stripped)
                            [(T.unpack (T.toUpper lit), i) | (lit, i) <- zip lits [0 ..]] of
                            Just i -> VEnum i
                            Nothing -> VEnum 0
                    FmtInt -> maybe (VInt 0) VInt (readMaybe stripped)
                    FmtReal -> maybe (VReal 0.0) VReal (readMaybe stripped)
                    _ -> case (readMaybe stripped :: Maybe Int) of
                        Just i -> VInt i
                        Nothing -> case (readMaybe stripped :: Maybe Double) of
                            Just r -> VReal r
                            Nothing -> VString (T.pack stripped)
