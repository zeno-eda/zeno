{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module FSTTest
    ( runFSTTests
    , testFSTIntegration
    )
where

import Control.Exception (bracket)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String
import Foreign.Ptr
import System.Directory (doesFileExist, removeFile)

import qualified Zeno.Elaboration.IR as IR
import Zeno.Execution.FST
import Zeno.Execution.Types
import Zeno.FST.FastLZ (compressFastLZ1, decompressFastLZ1)
import Zeno.FST.Varint
    ( decodeSVarint64
    , decodeVarint32
    , decodeVarint64
    , encodeSVarint64
    , encodeVarint32
    , encodeVarint64
    )

-- | Test FastLZ Level 1 roundtrip for a given ByteString.
testFastLZRoundtrip :: String -> BS.ByteString -> IO Bool
testFastLZRoundtrip label input = do
    let !comp = compressFastLZ1 input
        !mDecomp = decompressFastLZ1 comp (BS.length input)
    case mDecomp of
        Just decomp
            | decomp == input -> do
                putStrLn $
                    "  [PASS] FastLZ: "
                        ++ label
                        ++ " (orig: "
                        ++ show (BS.length input)
                        ++ " -> comp: "
                        ++ show (BS.length comp)
                        ++ ")"
                return True
            | otherwise -> do
                putStrLn $ "  [FAIL] FastLZ mismatch: " ++ label
                return False
        Nothing -> do
            putStrLn $ "  [FAIL] FastLZ decompress failed: " ++ label
            return False

-- | Test ULEB128 64-bit roundtrip.
testULEB128Roundtrip :: Word64 -> Bool
testULEB128Roundtrip v =
    let bs = encodeVarint64 v
     in case decodeVarint64 bs of
            Just (v', rest) -> v' == v && BS.null rest
            Nothing -> False

-- | Test SLEB128 64-bit roundtrip.
testSLEB128Roundtrip :: Int64 -> Bool
testSLEB128Roundtrip v =
    let bs = encodeSVarint64 v
     in case decodeSVarint64 bs of
            Just (v', rest) -> v' == v && BS.null rest
            Nothing -> False

-- | Run all FST unit and integration tests.
runFSTTests :: IO [Bool]
runFSTTests = do
    putStrLn "Running FST Tests..."

    -- 1. Varint Tests
    let testValsU64 =
            [ 0
            , 1
            , 63
            , 64
            , 127
            , 128
            , 255
            , 16383
            , 16384
            , 0x7FFFFFFF
            , 0xFFFFFFFF
            , 0x7FFFFFFFFFFFFFFF
            , 0xFFFFFFFFFFFFFFFF
            ]
        varintUOk = all testULEB128Roundtrip testValsU64
    putStrLn $
        if varintUOk
            then "  [PASS] ULEB128 64-bit roundtrip tests"
            else "  [FAIL] ULEB128 64-bit roundtrip tests"

    let testValsS64 =
            [ 0
            , 1
            , -1
            , 63
            , -64
            , 64
            , -65
            , 127
            , -128
            , 8191
            , -8192
            , 0x3FFFFFFF
            , -0x40000000
            , 0x3FFFFFFFFFFFFFFF
            , -0x4000000000000000
            ]
        varintSOk = all testSLEB128Roundtrip testValsS64
    putStrLn $
        if varintSOk
            then "  [PASS] SLEB128 64-bit roundtrip tests"
            else "  [FAIL] SLEB128 64-bit roundtrip tests"

    -- 2. FastLZ Roundtrip Tests
    rEmpty <- testFastLZRoundtrip "empty" BS.empty
    r1 <- testFastLZRoundtrip "1-byte" "x"
    r2 <- testFastLZRoundtrip "2-byte" "ab"
    r3 <- testFastLZRoundtrip "3-byte" "abc"
    r4 <- testFastLZRoundtrip "4-byte" "abcd"
    rSentence <-
        testFastLZRoundtrip
            "sentence"
            "The quick brown fox jumps over the lazy dog."
    rRle <- testFastLZRoundtrip "rle 5000 bytes" (BS.replicate 5000 0x55)
    rTraceVec <-
        testFastLZRoundtrip
            "vcd trace patterns"
            (BS.concat (replicate 200 "01001010111000101010101100110011"))

    -- 10KB pseudo-random data
    let prngBytes =
            BS.pack
                [ fromIntegral ((i * 1103515245 + 12345) `shiftR` 16 .&. 0xFF)
                | i <- [0 .. 10000 :: Int]
                ]
    rPrng <- testFastLZRoundtrip "10KB pseudorandom" prngBytes

    -- 3. FST Integration Test
    rInteg <- testFSTIntegration

    return
        [ varintUOk
        , varintSOk
        , rEmpty
        , r1
        , r2
        , r3
        , r4
        , rSentence
        , rRle
        , rTraceVec
        , rPrng
        , rInteg
        ]

testFSTIntegration :: IO Bool
testFSTIntegration = do
    let filename = "test_integrated.fst"
    let traceMap =
            [ IR.TraceSignal ["top", "s1"] 1 IR.TraceReal "real" 1
            , IR.TraceSignal ["top", "s2"] 2 (IR.TraceArray True (IR.TraceEnum [IR.TraceEnumChar '0', IR.TraceEnumChar '1']) 4 Nothing) "bit_vector" 4
            ]

    initFST filename traceMap

    mem <- newMemoryPool (0, 10)
    writeMemPool mem 1 (IR.VReal 3.14)
    writeMemPool mem 2 (IR.VLogicVector (BS.pack [2, 3, 2, 3])) -- "0101"
    dumpFST 1000 0 mem Nothing -- 1ps

    writeMemPool mem 1 (IR.VReal 6.28)
    writeMemPool mem 2 (IR.VLogicVector (BS.pack [3, 2, 3, 2])) -- "1010"
    dumpFST 2000 0 mem Nothing -- 2ps
    closeFST

    exists <- doesFileExist filename
    if exists
        then do
            putStrLn $ "  [PASS] FST file " ++ filename ++ " created successfully."
            return True
        else do
            putStrLn $ "  [FAIL] Failed to create FST file " ++ filename
            return False
