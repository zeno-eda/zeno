{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : CLITest
-- Description : Unit tests for CLI generic overrides and std.env exit codes
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
module CLITest
    ( runCLITests
    )
where

-- Standard libraries
import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft)
import qualified Data.Text as T

-- Zeno modules
import Zeno.Backend.C.Emit (CBackendResult (..), runCBackendWithResult)
import Zeno.Backend.C.Types (CConfig (..), defaultCConfig)
import Zeno.Elaboration
    ( TraceConfig (..)
    , elaborateWithGenerics
    , parseGenericOverrideArg
    )
import Zeno.Elaboration.IR (Value (..))
import Zeno.Execution.Types
    ( initMemoryPoolVecs
    , newMemoryPoolWithVecs
    , readMemPool
    , readSimAssertFailed
    , readSimExitCode
    )
import Zeno.Execution.VM
    ( buildLoweredDesignIO
    , compileSimStateFromLowered
    , initAMSStateFromLowered
    , runSimulation
    )
import Zeno.Frontend (assembleParsedDesign, parseSourceFile)
import Zeno.Lowering.Design (LoweredDesign (..), findSourceRegisterLowered)
import Zeno.Semantic (AnalyzedDesign, analyzeParsedDesign, defaultSymbolTable)

-- | Print pass/fail status for a single test check.
check :: String -> Bool -> IO Bool
check name ok = do
    putStrLn $ (if ok then "PASS: " else "FAIL: ") ++ name
    pure ok

-- | Parse and semantically analyze a single in-memory VHDL source string.
analyzeOne :: T.Text -> IO AnalyzedDesign
analyzeOne src = case parseSourceFile "<cli-test>" src of
    Left err -> error $ "Parse failed in CLITest: " ++ show err
    Right pu -> case analyzeParsedDesign (assembleParsedDesign [pu]) defaultSymbolTable of
        Left err -> error $ "Analyze failed in CLITest: " ++ show err
        Right ad -> pure ad

-- | Elaborate, lower, and run a design on the VM backend with optional CLI generics.
runVMSim
    :: T.Text
    -> T.Text
    -> [(T.Text, String)]
    -> Int
    -> IO (LoweredDesign, Maybe Int, Bool, Maybe Value)
runVMSim topName src generics stopFs = do
    ad <- analyzeOne src
    let ed = elaborateWithGenerics False TraceNone (Just topName) generics ad
    ld <- buildLoweredDesignIO ed
    mem <-
        newMemoryPoolWithVecs
            (0, ldStaticMemSize ld + 10000)
            (ldVecLayout ld)
    initMemoryPoolVecs mem (ldInitVecValues ld)
    ss0 <- compileSimStateFromLowered ld
    ss1 <- initAMSStateFromLowered mem ld ss0
    finalState <- runSimulation mem stopFs ss1
    mExit <- readSimExitCode finalState
    assertFailed <- readSimAssertFailed finalState
    mRes <- case findSourceRegisterLowered ld (T.toLower topName <> ".res") of
        Just idx -> Just <$> readMemPool mem idx
        Nothing -> pure Nothing
    pure (ld, mExit, assertFailed, mRes)

-- | Execute all CLI generic override and exit-code propagation tests.
runCLITests :: IO [Bool]
runCLITests = do
    putStrLn "\n=== Running CLI Generic & Exit-Code Tests ==="
    sequence
        [ testParseGenericArg
        , testVMGenericTypesAndDedup
        , testVMStringGenericUnquoted
        , testUnknownGenericError
        , testVMStopFinishExitCodes
        , testCBackendExitCodes
        , testCBackendGenericOverride
        ]

testParseGenericArg :: IO Bool
testParseGenericArg =
    check "parseGenericOverrideArg valid and invalid forms" $
        parseGenericOverrideArg "WIDTH=8" == Right ("WIDTH", "8")
            && parseGenericOverrideArg "runner_cfg=enabled_test_cases=foo:bar"
                == Right ("runner_cfg", "enabled_test_cases=foo:bar")
            && parseGenericOverrideArg "MSG=" == Right ("MSG", "")
            && isLeft (parseGenericOverrideArg "")
            && isLeft (parseGenericOverrideArg "=8")
            && isLeft (parseGenericOverrideArg "WIDTH")
            && isLeft (parseGenericOverrideArg "1BAD=8")
            && isLeft (parseGenericOverrideArg "A-B=8")

testVMGenericTypesAndDedup :: IO Bool
testVMGenericTypesAndDedup = do
    let src =
            T.unlines
                [ "library ieee;"
                , "use ieee.std_logic_1164.all;"
                , "entity gen_tb is"
                , "    generic ("
                , "        WIDTH : integer := 4;"
                , "        EN    : boolean := false;"
                , "        GAIN  : real := 1.0;"
                , "        PER   : time := 10 ns;"
                , "        MASK  : std_logic_vector(3 downto 0) := \"0000\""
                , "    );"
                , "end entity;"
                , "architecture tb of gen_tb is"
                , "    signal res : integer := 0;"
                , "begin"
                , "    process begin"
                , "        assert WIDTH = 16 report \"bad WIDTH\" severity failure;"
                , "        assert EN = true report \"bad EN\" severity failure;"
                , "        assert GAIN > 2.4 and GAIN < 2.6 report \"bad GAIN\" severity failure;"
                , "        assert PER = 25 ns report \"bad PER\" severity failure;"
                , "        assert MASK = \"1010\" report \"bad MASK\" severity failure;"
                , "        res <= WIDTH;"
                , "        wait for 1 ns;"
                , "        wait;"
                , "    end process;"
                , "end architecture;"
                ]
        gens =
            [ ("WIDTH", "8")
            , ("width", "16")
            , ("EN", "true")
            , ("GAIN", "2.5")
            , ("PER", "25 ns")
            , ("MASK", "\"1010\"")
            ]
    (_, _, failed, mRes) <- runVMSim "gen_tb" src gens 10000000
    check "VM generic overrides (int/bool/real/time/slv/dedup)" $
        not failed && mRes == Just (VInt 16)

testVMStringGenericUnquoted :: IO Bool
testVMStringGenericUnquoted = do
    let src =
            T.unlines
                [ "entity str_tb is"
                , "    generic ("
                , "        RUNNER_CFG : string := \"default\";"
                , "        TAG_NAME   : string := \"none\""
                , "    );"
                , "end entity;"
                , "architecture tb of str_tb is"
                , "    signal res : integer := 0;"
                , "begin"
                , "    process begin"
                , "        assert RUNNER_CFG = \"output_path=/tmp/out;seed=42\" severity failure;"
                , "        assert TAG_NAME = \"hello\" severity failure;"
                , "        res <= 99;"
                , "        wait for 1 ns;"
                , "        wait;"
                , "    end process;"
                , "end architecture;"
                ]
        gens =
            [ ("RUNNER_CFG", "output_path=/tmp/out;seed=42")
            , ("TAG_NAME", "\"hello\"")
            ]
    (_, _, failed, mRes) <- runVMSim "str_tb" src gens 10000000
    check "VM string generic overrides (unquoted VUnit-style & quoted)" $
        not failed && mRes == Just (VInt 99)

testUnknownGenericError :: IO Bool
testUnknownGenericError = do
    let src =
            T.unlines
                [ "entity unk_tb is"
                , "    generic (W : integer := 4);"
                , "end entity;"
                , "architecture tb of unk_tb is begin end architecture;"
                ]
    ad <- analyzeOne src
    res <-
        try $
            let ed = elaborateWithGenerics False TraceNone (Just "unk_tb") [("NOPE", "1")] ad
             in evaluate ed
    check "Unknown top-level generic raises elaboration error" $
        case res of
            Left (_ :: SomeException) -> True
            Right _ -> False

testVMStopFinishExitCodes :: IO Bool
testVMStopFinishExitCodes = do
    let mkSrc call =
            T.unlines
                [ "library std;"
                , "use std.env.all;"
                , "entity exit_tb is end entity;"
                , "architecture tb of exit_tb is begin"
                , "    process begin"
                , "        " <> call <> ";"
                , "        wait;"
                , "    end process;"
                , "end architecture;"
                ]
    (_, e0, f0, _) <- runVMSim "exit_tb" (mkSrc "stop(0)") [] 1000000
    (_, e7, f7, _) <- runVMSim "exit_tb" (mkSrc "stop(7)") [] 1000000
    (_, e3, f3, _) <- runVMSim "exit_tb" (mkSrc "finish(3)") [] 1000000
    (_, en, fn, _) <- runVMSim "exit_tb" (mkSrc "stop") [] 1000000
    check "VM std.env.stop/finish exit codes" $
        e0 == Just 0
            && not f0
            && e7 == Just 7
            && not f7
            && e3 == Just 3
            && not f3
            && en == Nothing
            && not fn

testCBackendExitCodes :: IO Bool
testCBackendExitCodes = do
    let mkSrc body =
            T.unlines
                [ "library std;"
                , "use std.env.all;"
                , "entity c_exit_tb is end entity;"
                , "architecture tb of c_exit_tb is begin"
                , "    process begin"
                , "        " <> body
                , "        wait;"
                , "    end process;"
                , "end architecture;"
                ]
        runC body = do
            ad <- analyzeOne (mkSrc body)
            let ed = elaborateWithGenerics False TraceNone (Just "c_exit_tb") [] ad
            ld <- buildLoweredDesignIO ed
            let cfg = defaultCConfig{ccTraceConfig = TraceNone}
            runCBackendWithResult (pure ()) cfg Nothing 1000000 ld
    r5 <- runC "stop(5);"
    r0 <- runC "finish(0);"
    rMask <- runC "assert false report \"boom\" severity error; stop(0);"
    check "C backend std.env.stop/finish exit codes & assert precedence" $
        case (r5, r0, rMask) of
            (CBackendSimExit 5, CBackendOk _, CBackendSimExit 1) -> True
            _ -> False

testCBackendGenericOverride :: IO Bool
testCBackendGenericOverride = do
    let src =
            T.unlines
                [ "entity c_gen_tb is"
                , "    generic (WIDTH : integer := 4);"
                , "end entity;"
                , "architecture tb of c_gen_tb is"
                , "    signal s : integer := 0;"
                , "begin"
                , "    process begin"
                , "        s <= WIDTH;"
                , "        wait for 1 ns;"
                , "        assert s = 42 report \"wrong generic\" severity failure;"
                , "        wait;"
                , "    end process;"
                , "end architecture;"
                ]
    ad <- analyzeOne src
    let ed = elaborateWithGenerics False TraceNone (Just "c_gen_tb") [("WIDTH", "42")] ad
    ld <- buildLoweredDesignIO ed
    let cfg = defaultCConfig{ccTraceConfig = TraceNone}
    res <- runCBackendWithResult (pure ()) cfg Nothing 10000000 ld
    check "C backend generic override (-gWIDTH=42)" $
        case res of
            CBackendOk _ -> True
            _ -> False
