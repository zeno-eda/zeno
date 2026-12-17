-- |
-- Module      : Zeno.Semantic.BitStrings
-- Description : Functions for expanding VHDL bit string literals.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides utilities to parse and expand VHDL bit string literals,
-- including binary, octal, hexadecimal, and decimal representations, while
-- handling optional length and sign characteristics.
module Zeno.Semantic.BitStrings
    ( expandBitString
    )
where

import Data.Char (toUpper)
import qualified Data.Text as T

-- | Expand a VHDL-2008 bit string literal into a sequence of bits (represented
-- as characters 'U', 'X', '0', '1', etc.)
expandBitString :: Maybe Integer -> Maybe Char -> T.Text -> String
expandBitString mLen mSign rawText = adjustLength n mSign bits
    where
        (baseChar, content) = parseRawText rawText
        bits = convertToBits baseChar content
        n = getLength mLen
        getLength (Just l) = fromIntegral l
        getLength Nothing = length bits

-- | Extracts the base character and the actual string content from raw text
-- like @X"0F"@.
parseRawText :: T.Text -> (Char, String)
parseRawText t = (base, cleanContent)
    where
        s = T.unpack t
        base = getBase s
        content = getContent (dropWhile (/= '"') s)
        cleanContent = filter (/= '_') content
        getBase [] = 'B'
        getBase (c : _) = toUpper c
        getContent ('"' : rest) = takeWhile (/= '"') rest
        getContent _ = ""

-- | Converts a string of characters in a given base to a bit string.
convertToBits :: Char -> String -> String
convertToBits 'B' content = concatMap expandBin content
convertToBits 'O' content = concatMap expandOct content
convertToBits 'X' content = concatMap expandHex content
convertToBits 'D' content = expandDec content
convertToBits _ content = content

-- | Expands a binary character to a string.
expandBin :: Char -> String
expandBin c = [toUpper c]

-- | Expands an octal digit to a 3-bit string representation.
expandOct :: Char -> String
expandOct c = expand (toUpper c)
    where
        expand '0' = "000"
        expand '1' = "001"
        expand '2' = "010"
        expand '3' = "011"
        expand '4' = "100"
        expand '5' = "101"
        expand '6' = "110"
        expand '7' = "111"
        expand 'U' = "UUU"
        expand 'X' = "XXX"
        expand 'Z' = "ZZZ"
        expand 'W' = "WWW"
        expand 'L' = "LLL"
        expand 'H' = "HHH"
        expand '-' = "---"
        expand _ = "XXX"

-- | Expands a hexadecimal digit to a 4-bit string representation.
expandHex :: Char -> String
expandHex c = expand (toUpper c)
    where
        expand '0' = "0000"
        expand '1' = "0001"
        expand '2' = "0010"
        expand '3' = "0011"
        expand '4' = "0100"
        expand '5' = "0101"
        expand '6' = "0110"
        expand '7' = "0111"
        expand '8' = "1000"
        expand '9' = "1001"
        expand 'A' = "1010"
        expand 'B' = "1011"
        expand 'C' = "1100"
        expand 'D' = "1101"
        expand 'E' = "1110"
        expand 'F' = "1111"
        expand 'U' = "UUUU"
        expand 'X' = "XXXX"
        expand 'Z' = "ZZZZ"
        expand 'W' = "WWWW"
        expand 'L' = "LLLL"
        expand 'H' = "HHHH"
        expand '-' = "----"
        expand _ = "XXXX"

-- | Expands a decimal literal string to its binary representation.
expandDec :: String -> String
expandDec content
    | val == 0 = "0"
    | otherwise = toBin val
    where
        val = getVal (reads content :: [(Integer, String)])
        getVal [(v, "")] = v
        getVal _ = 0
        toBin 0 = "0"
        toBin v = go v []
        go 0 acc = acc
        go n acc
            | n `mod` 2 == 0 = go (n `div` 2) ('0' : acc)
            | otherwise = go (n `div` 2) ('1' : acc)

-- | Adjusts the bit string to the specified target length, applying sign
-- extension if requested.
adjustLength :: Int -> Maybe Char -> String -> String
adjustLength n mSign bits
    | len == n = bits
    | len > n = drop (len - n) bits
    | otherwise = replicate padCount padChar ++ bits
    where
        len = length bits
        padCount = n - len
        padChar = getPadChar mSign bits
        getPadChar (Just 'S') (b : _) = b
        getPadChar _ _ = '0'
