{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : LibraryTest
-- Description : Unit and integration tests for VHDL library search paths
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Verifies search path parsing, @files.f@ manifests, intra-library unit
-- ordering, transitive external library loading, isolated library scopes,
-- and @--work@ compilation via "Zeno.Library" and "Zeno.Semantic".
module LibraryTest
    ( runLibraryTests
    )
where

-- Standard libraries
import Control.Exception (ErrorCall (..), bracket, evaluate, try)
import Data.Char (toLower)
import Data.List (isInfixOf)
-- External libraries
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
    ( createDirectoryIfMissing
    , getTemporaryDirectory
    , removePathForcibly
    )

-- Zeno modules
import Zeno
    ( AnalyzedDesign (..)
    , ElaboratedDesign (..)
    , LibSearchEntry (..)
    , LibraryLoadError (..)
    , ParsedDesign (..)
    , ParsedUnit (..)
    , TraceConfig (..)
    , analyzeDesignWithLibraries
    , analyzeMultiLibraryDesign
    , assembleParsedDesign
    , defaultSymbolTable
    , elaborate
    , loadReferencedLibraries
    , orderLibrarySegments
    , orderLibraryUnits
    , parseLibPathArg
    , parseSourceFile
    )
import Zeno.Elaboration.IR (Value (..))
import Zeno.Execution.Types (SimState (..), initMemoryPoolVecs, newMemoryPoolWithVecs, readMemPool)
import Zeno.Execution.VM
    ( buildLoweredDesignIO
    , compileSimStateFromLowered
    , initAMSStateFromLowered
    , runSimulation
    )
import Zeno.Library
    ( extractReferencedLibs
    , findLibraryDir
    )
import Zeno.Lowering.Design (LoweredDesign (..), findSourceRegisterLowered)
import Zeno.Semantic (hasDedicatedLibrary)

-- | Run all library search-path and multi-library semantic tests.
runLibraryTests :: IO [Bool]
runLibraryTests = do
    putStrLn "\n=== Running Library Search Path Tests ==="
    r1 <- testParseLibPathArg
    r2 <- testOrderLibraryUnits
    r3 <- testTransitiveLoadAndSim
    r4 <- testCaseInsensitiveAndExplicitMapping
    r5 <- testSearchPathPriority
    r6 <- testLibraryScopeIsolation
    r7 <- testCustomWorkLibrary
    r8 <- testInlineWorkFallback
    r9 <- testPositionalWorkSegments
    r10 <- testDirectQualifiedPkgDependency
    r11 <- testMultiUnitFileCycleBreak
    r12 <- testOrderLibrarySegmentsCrossLib
    r13 <- testQualifiedProtectedTypeLookup
    r14 <- testPkgFilePathsNoSpanCollision
    return [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14]

checkBool :: String -> Bool -> IO Bool
checkBool name True = putStrLn ("PASS: [" ++ name ++ "]") >> pure True
checkBool name False = putStrLn ("FAIL: [" ++ name ++ "]") >> pure False

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir tag =
    bracket acquire removePathForcibly
    where
        acquire = do
            tmpRoot <- getTemporaryDirectory
            let dir = tmpRoot ++ "/zeno-" ++ tag
            removePathForcibly dir
            createDirectoryIfMissing True dir
            pure dir

mustParse :: FilePath -> T.Text -> IO ParsedUnit
mustParse path src = case parseSourceFile path src of
    Left err -> fail ("Unexpected parse error in " ++ path ++ ": " ++ show err)
    Right pu -> pure pu

writeVhd :: FilePath -> T.Text -> IO ()
writeVhd path content = TIO.writeFile path content

testParseLibPathArg :: IO Bool
testParseLibPathArg =
    checkBool "parseLibPathArg" $
        parseLibPathArg "/opt/libs" == LibSearchDir "/opt/libs"
            && parseLibPathArg "MyLib=/opt/my=lib" == LibExplicitDir "mylib" "/opt/my=lib"
            && parseLibPathArg "/path/with=eq" == LibSearchDir "/path/with=eq"

testOrderLibraryUnits :: IO Bool
testOrderLibraryUnits = do
    uArch <- mustParse "arch.vhd" "architecture rtl of dut is begin end architecture;"
    uBody <- mustParse "body.vhd" "package body my_pkg is end package body;"
    uEnt <- mustParse "ent.vhd" "use work.my_pkg.all; entity dut is end entity;"
    uPkg <- mustParse "pkg.vhd" "package my_pkg is constant C : integer := 1; end package;"
    let ordered = map puFilePath (orderLibraryUnits "mylib" [uArch, uBody, uEnt, uPkg])
    checkBool "orderLibraryUnits" (ordered == ["pkg.vhd", "body.vhd", "ent.vhd", "arch.vhd"])

testTransitiveLoadAndSim :: IO Bool
testTransitiveLoadAndSim = withTempDir "lib-transitive" $ \rootDir -> do
    let libADir = rootDir ++ "/libs/liba"
        libBDir = rootDir ++ "/libs/libb"
        workFile = rootDir ++ "/top_tb.vhd"
    createDirectoryIfMissing True libADir
    createDirectoryIfMissing True libBDir

    -- Deliberately place body before decl in liba to test automatic ordering
    writeVhd
        (libADir ++ "/a_body.vhd")
        "package body pkg_a is\n\
        \  function add_two(x : integer) return integer is\n\
        \  begin\n\
        \    return x + 2;\n\
        \  end function;\n\
        \end package body;\n"
    writeVhd
        (libADir ++ "/pkg_a.vhd")
        "package pkg_a is\n\
        \  constant BASE_VAL : integer := 40;\n\
        \  function add_two(x : integer) return integer;\n\
        \end package;\n"

    writeVhd
        (libBDir ++ "/pkg_b.vhd")
        "library liba;\n\
        \use liba.pkg_a.all;\n\
        \package pkg_b is\n\
        \  constant FINAL_VAL : integer := add_two(BASE_VAL);\n\
        \end package;\n"
    writeVhd
        (libBDir ++ "/helper_ent.vhd")
        "library libb;\n\
        \use libb.pkg_b.all;\n\
        \entity helper_ent is\n\
        \  port (y : out integer);\n\
        \end entity;\n\
        \architecture rtl of helper_ent is\n\
        \begin\n\
        \  y <= FINAL_VAL;\n\
        \end architecture;\n"

    let tbSrc =
            "library libb;\n\
            \use libb.pkg_b.all;\n\
            \entity top_tb is\n\
            \end entity;\n\
            \architecture sim of top_tb is\n\
            \  signal res : integer := 0;\n\
            \begin\n\
            \  u0 : entity libb.helper_ent(rtl)\n\
            \    port map (y => res);\n\
            \end architecture;\n"
    uTb <- mustParse workFile tbSrc
    let entries = [LibSearchDir (rootDir ++ "/libs")]
    eLibs <- loadReferencedLibraries entries ["work"] [uTb]
    case eLibs of
        Left err -> do
            putStrLn $ "FAIL: [transitiveLoadAndSim] load error: " ++ show err
            pure False
        Right extLibs -> do
            let libOrder = map fst extLibs
                design = assembleParsedDesign [uTb]
            case analyzeDesignWithLibraries "work" extLibs design defaultSymbolTable of
                Left (_, _, err) -> do
                    putStrLn $ "FAIL: [transitiveLoadAndSim] semantic error: " ++ show err
                    pure False
                Right analyzed -> do
                    let ed = elaborate True TraceAll (Just "top_tb") analyzed
                    lowered <- buildLoweredDesignIO ed
                    mem <-
                        newMemoryPoolWithVecs
                            (0, fromIntegral (ldStaticMemSize lowered + 1000))
                            (ldVecLayout lowered)
                    initMemoryPoolVecs mem (ldInitVecValues lowered)
                    simState0 <- compileSimStateFromLowered lowered
                    simState1 <- initAMSStateFromLowered mem lowered simState0
                    let simState = simState1{simTracing = False}
                    _finalState <- runSimulation mem 1000 simState
                    resVal <- case findSourceRegisterLowered lowered "top_tb.res" of
                        Just idx -> Just <$> readMemPool mem idx
                        Nothing -> pure Nothing
                    checkBool "transitiveLoadAndSim" $
                        libOrder == ["liba", "libb"]
                            && elem "libb" (extractReferencedLibs [uTb])
                            && resVal == Just (VInt 42)

testCaseInsensitiveAndExplicitMapping :: IO Bool
testCaseInsensitiveAndExplicitMapping = withTempDir "lib-case-explicit" $ \rootDir -> do
    let libsDir = rootDir ++ "/search"
        caseDir = libsDir ++ "/MyCaseLib"
        explicitDir = rootDir ++ "/custom_repo/rtl"
    createDirectoryIfMissing True caseDir
    createDirectoryIfMissing True explicitDir
    writeVhd (caseDir ++ "/c_pkg.vhd") "package c_pkg is constant K : integer := 7; end package;\n"
    writeVhd
        (explicitDir ++ "/e_pkg.vhd")
        "package e_pkg is constant E : integer := 9; end package;\n"

    let entries =
            [ LibSearchDir libsDir
            , LibExplicitDir "alias_lib" explicitDir
            ]
    mCase <- findLibraryDir entries "MYCASELIB"
    mExplicit <- findLibraryDir entries "ALIAS_LIB"
    checkBool "caseInsensitiveAndExplicitMapping" $
        fmap (normPath True) mCase == Just (normPath True caseDir)
            && mExplicit == Just explicitDir

testSearchPathPriority :: IO Bool
testSearchPathPriority = withTempDir "lib-priority" $ \rootDir -> do
    let highDir = rootDir ++ "/high/priolib"
        lowDir = rootDir ++ "/low/priolib"
    createDirectoryIfMissing True highDir
    createDirectoryIfMissing True lowDir
    writeVhd (highDir ++ "/p.vhd") "package p is constant V : integer := 1; end package;\n"
    writeVhd (lowDir ++ "/p.vhd") "package p is constant V : integer := 2; end package;\n"
    mFound <-
        findLibraryDir
            [LibSearchDir (rootDir ++ "/high"), LibSearchDir (rootDir ++ "/low")]
            "priolib"
    checkBool "searchPathPriority" (fmap (normPath False) mFound == Just (normPath False highDir))

-- | Normalize path separators to @'/'@ (and optionally lowercase) for portable comparisons.
normPath :: Bool -> FilePath -> FilePath
normPath foldCase = map fixChar
    where
        fixChar '\\' = '/'
        fixChar c = if foldCase then toLower c else c

testLibraryScopeIsolation :: IO Bool
testLibraryScopeIsolation = do
    uIso <- mustParse "iso.vhd" "package iso_pkg is constant SECRET : integer := 99; end package;"
    uBadWork <-
        mustParse
            "bad.vhd"
            "library isolib; use work.iso_pkg.all; entity e is end entity;"
    let design = assembleParsedDesign [uBadWork]
    case analyzeDesignWithLibraries "work" [("isolib", [uIso])] design defaultSymbolTable of
        Left _ -> checkBool "libraryScopeIsolation" True
        Right _ -> checkBool "libraryScopeIsolation (expected failure)" False

testCustomWorkLibrary :: IO Bool
testCustomWorkLibrary = do
    u1 <- mustParse "u1.vhd" "package custom_pkg is constant V : integer := 5; end package;"
    u2 <-
        mustParse
            "u2.vhd"
            "library mywork; use mywork.custom_pkg.all;\n\
            \entity top_e is end entity;\n\
            \architecture rtl of top_e is constant X : integer := V; begin end architecture;"
    let design = assembleParsedDesign [u1, u2]
    case analyzeDesignWithLibraries "mywork" [] design defaultSymbolTable of
        Left err -> do
            putStrLn $ "FAIL: [customWorkLibrary] " ++ show err
            pure False
        Right ad ->
            checkBool "customWorkLibrary" (hasDedicatedLibrary "mywork" (adSymbolTable ad))

testInlineWorkFallback :: IO Bool
testInlineWorkFallback = do
    u1 <- mustParse "p.vhd" "package inline_pkg is constant V : integer := 3; end package;"
    u2 <-
        mustParse
            "e.vhd"
            "library inline_lib; use inline_lib.inline_pkg.all;\n\
            \entity top_inline is end entity;\n\
            \architecture rtl of top_inline is constant X : integer := V; begin end architecture;"
    let design = assembleParsedDesign [u1, u2]
    case analyzeDesignWithLibraries "work" [] design defaultSymbolTable of
        Left err -> do
            putStrLn $ "FAIL: [inlineWorkFallback] " ++ show err
            pure False
        Right _ -> checkBool "inlineWorkFallback" True

testPositionalWorkSegments :: IO Bool
testPositionalWorkSegments = do
    uW1 <- mustParse "w1.vhd" "package work_base is constant W0 : integer := 10; end package;"
    uA1 <- mustParse "a1.vhd" "package pkg_a1 is constant A1 : integer := 20; end package;"
    uB1 <-
        mustParse
            "b1.vhd"
            "library liba; use liba.pkg_a1.all;\n\
            \package pkg_b1 is constant B1 : integer := A1 + 5; end package;"
    uA2 <-
        mustParse
            "a2.vhd"
            "library liba; use liba.pkg_a1.all;\n\
            \package pkg_a2 is constant A2 : integer := A1 + 7; end package;"
    uW2 <-
        mustParse
            "w2.vhd"
            "library liba, libb;\n\
            \use work.work_base.all;\n\
            \use liba.pkg_a2.all;\n\
            \use libb.pkg_b1.all;\n\
            \entity pos_tb is end entity;\n\
            \architecture sim of pos_tb is\n\
            \  signal total : integer := 0;\n\
            \begin\n\
            \  total <= W0 + A2 + B1;\n\
            \end architecture;"
    let segments =
            [ ("work", [uW1])
            , ("liba", [uA1])
            , ("libb", [uB1])
            , ("liba", [uA2])
            , ("work", [uW2])
            ]
    case analyzeMultiLibraryDesign segments defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [positionalWorkSegments] " ++ show err
            pure False
        Right analyzed -> do
            let ed = elaborate True TraceAll (Just "pos_tb") analyzed
            lowered <- buildLoweredDesignIO ed
            mem <-
                newMemoryPoolWithVecs
                    (0, fromIntegral (ldStaticMemSize lowered + 1000))
                    (ldVecLayout lowered)
            initMemoryPoolVecs mem (ldInitVecValues lowered)
            simState0 <- compileSimStateFromLowered lowered
            simState1 <- initAMSStateFromLowered mem lowered simState0
            _finalState <- runSimulation mem 1000 (simState1{simTracing = False})
            resVal <- case findSourceRegisterLowered lowered "pos_tb.total" of
                Just idx -> Just <$> readMemPool mem idx
                Nothing -> pure Nothing
            checkBool "positionalWorkSegments" $
                hasDedicatedLibrary "liba" (adSymbolTable analyzed)
                    && hasDedicatedLibrary "libb" (adSymbolTable analyzed)
                    && resVal == Just (VInt 62)

testDirectQualifiedPkgDependency :: IO Bool
testDirectQualifiedPkgDependency = do
    uConsumer <-
        mustParse
            "consumer.vhd"
            "entity qual_tb is\n\
            \  port (p_in : in work.types_pkg.word_t := work.types_pkg.INIT_W);\n\
            \end entity;\n\
            \architecture rtl of qual_tb is\n\
            \  signal v : work.types_pkg.word_t := work.types_pkg.INIT_W;\n\
            \begin\n\
            \end architecture;"
    uPkg <-
        mustParse
            "types_pkg.vhd"
            "package types_pkg is\n\
            \  subtype word_t is integer;\n\
            \  constant INIT_W : integer := 7;\n\
            \end package;"
    let ordered = orderLibraryUnits "work" [uConsumer, uPkg]
    case analyzeMultiLibraryDesign [("work", ordered)] defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [directQualifiedPkgDependency] " ++ show err
            pure False
        Right _ ->
            checkBool
                "directQualifiedPkgDependency"
                (map puFilePath ordered == ["types_pkg.vhd", "consumer.vhd", "consumer.vhd"])

testMultiUnitFileCycleBreak :: IO Bool
testMultiUnitFileCycleBreak = do
    -- f1 has arch(ent_b) followed by pkg_a; f2 has ent_b(using pkg_a) and tb(instantiating ent_b)
    uF1 <-
        mustParse
            "f1.vhd"
            "architecture rtl of ent_b is begin y <= 13; end architecture;\n\
            \package pkg_a is constant VAL : integer := 13; end package;"
    uF2 <-
        mustParse
            "f2.vhd"
            "use work.pkg_a.all;\n\
            \entity ent_b is port (y : out integer := VAL); end entity;\n\
            \entity cyc_tb is end entity;\n\
            \architecture sim of cyc_tb is\n\
            \  signal s : integer := 0;\n\
            \begin\n\
            \  u0 : entity work.ent_b(rtl) port map (y => s);\n\
            \end architecture;"
    let ordered = orderLibraryUnits "work" [uF1, uF2]
    case analyzeMultiLibraryDesign [("work", ordered)] defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [multiUnitFileCycleBreak] " ++ show err
            pure False
        Right _ -> checkBool "multiUnitFileCycleBreak" True

testOrderLibrarySegmentsCrossLib :: IO Bool
testOrderLibrarySegmentsCrossLib = do
    uTb <-
        mustParse
            "tb.vhd"
            "library libb; use libb.pkg_b.all;\n\
            \entity cross_tb is end entity;\n\
            \architecture sim of cross_tb is\n\
            \  signal out_v : integer := 0;\n\
            \begin\n\
            \  out_v <= B_VAL;\n\
            \end architecture;"
    uB <-
        mustParse
            "b.vhd"
            "library liba; use liba.pkg_a.all;\n\
            \package pkg_b is constant B_VAL : integer := A_VAL + 2; end package;"
    uA <- mustParse "a.vhd" "package pkg_a is constant A_VAL : integer := 40; end package;"
    -- Passed completely backwards relative to dependencies: work -> libb -> liba
    let orderedSegs = orderLibrarySegments [("work", [uTb]), ("libb", [uB]), ("liba", [uA])]
        libOrder = map fst orderedSegs
    case analyzeMultiLibraryDesign orderedSegs defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [orderLibrarySegmentsCrossLib] " ++ show err
            pure False
        Right analyzed -> do
            let ed = elaborate True TraceAll (Just "cross_tb") analyzed
            lowered <- buildLoweredDesignIO ed
            mem <-
                newMemoryPoolWithVecs
                    (0, fromIntegral (ldStaticMemSize lowered + 1000))
                    (ldVecLayout lowered)
            initMemoryPoolVecs mem (ldInitVecValues lowered)
            simState0 <- compileSimStateFromLowered lowered
            simState1 <- initAMSStateFromLowered mem lowered simState0
            _finalState <- runSimulation mem 1000 (simState1{simTracing = False})
            resVal <- case findSourceRegisterLowered lowered "cross_tb.out_v" of
                Just idx -> Just <$> readMemPool mem idx
                Nothing -> pure Nothing
            checkBool "orderLibrarySegmentsCrossLib" $
                libOrder == ["liba", "libb", "work"]
                    && resVal == Just (VInt 42)

testQualifiedProtectedTypeLookup :: IO Bool
testQualifiedProtectedTypeLookup = do
    uGen <-
        mustParse
            "sb_gen.vhd"
            "package sb_gen_pkg is\n\
            \  generic (type item_t);\n\
            \  type sb_ptype is protected\n\
            \    procedure push(x : item_t);\n\
            \    impure function pop return item_t;\n\
            \  end protected;\n\
            \end package;\n\
            \package body sb_gen_pkg is\n\
            \  type sb_ptype is protected body\n\
            \    variable v : item_t;\n\
            \    procedure push(x : item_t) is begin v := x; end procedure;\n\
            \    impure function pop return item_t is begin return v; end function;\n\
            \  end protected body;\n\
            \end package body;"
    uInst <-
        mustParse
            "sb_int.vhd"
            "package sb_int_pkg is new work.sb_gen_pkg\n\
            \  generic map (item_t => integer);"
    uTb <-
        mustParse
            "tb.vhd"
            "library libpt;\n\
            \entity qual_pt_tb is end entity;\n\
            \architecture sim of qual_pt_tb is\n\
            \  signal out_v : integer := 0;\n\
            \begin\n\
            \  process\n\
            \    variable sb : libpt.sb_int_pkg.sb_ptype;\n\
            \  begin\n\
            \    sb.push(42);\n\
            \    out_v <= sb.pop;\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
    let orderedSegs = orderLibrarySegments [("libpt", [uGen, uInst]), ("work", [uTb])]
    case analyzeMultiLibraryDesign orderedSegs defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [qualifiedProtectedTypeLookup] " ++ show err
            pure False
        Right analyzed -> do
            let ed = elaborate True TraceAll (Just "qual_pt_tb") analyzed
            lowered <- buildLoweredDesignIO ed
            mem <-
                newMemoryPoolWithVecs
                    (0, fromIntegral (ldStaticMemSize lowered + 1000))
                    (ldVecLayout lowered)
            initMemoryPoolVecs mem (ldInitVecValues lowered)
            simState0 <- compileSimStateFromLowered lowered
            simState1 <- initAMSStateFromLowered mem lowered simState0
            _finalState <- runSimulation mem 1000 (simState1{simTracing = False})
            resVal <- case findSourceRegisterLowered lowered "qual_pt_tb.out_v" of
                Just idx -> Just <$> readMemPool mem idx
                Nothing -> pure Nothing
            checkBool "qualifiedProtectedTypeLookup" (resVal == Just (VInt 42))

testPkgFilePathsNoSpanCollision :: IO Bool
testPkgFilePathsNoSpanCollision = do
    uA <-
        mustParse
            "pt_a_file.vhd"
            "package pt_a_pkg is\n\
            \  type pt_a is protected\n\
            \    procedure boom;\n\
            \  end protected;\n\
            \end package;\n\
            \package body pt_a_pkg is\n\
            \  type pt_a is protected body\n\
            \    procedure boom is\n\
            \      variable s : string(1 to 4);\n\
            \    begin\n\
            \      s := to_string(3.14, \"bad\");\n\
            \    end procedure;\n\
            \  end protected body;\n\
            \end package body;"
    uB <-
        mustParse
            "pt_b_file.vhd"
            "package pt_b_pkg is\n\
            \  type pt_b is protected\n\
            \    procedure call_a;\n\
            \  end protected;\n\
            \end package;\n\
            \package body pt_b_pkg is\n\
            \  use work.pt_a_pkg.all;\n\
            \  shared variable a : pt_a;\n\
            \  type pt_b is protected body\n\
            \    procedure call_a is\n\
            \    begin\n\
            \      a.boom;\n\
            \    end procedure;\n\
            \  end protected body;\n\
            \end package body;"
    uTb <-
        mustParse
            "pt_tb.vhd"
            "use work.pt_b_pkg.all;\n\
            \entity pt_err_tb is end entity;\n\
            \architecture sim of pt_err_tb is\n\
            \  shared variable b : pt_b;\n\
            \begin\n\
            \  process begin\n\
            \    b.call_a;\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
    let pd = assembleParsedDesign [uA, uB, uTb]
        mapOk =
            Map.lookup "pt_a_pkg" (pdPkgFilePaths pd) == Just "pt_a_file.vhd"
                && Map.lookup "pt_b_pkg" (pdPkgFilePaths pd) == Just "pt_b_file.vhd"
    case analyzeMultiLibraryDesign [("work", [uA, uB, uTb])] defaultSymbolTable of
        Left (_, _, err) -> do
            putStrLn $ "FAIL: [pkgFilePathsNoSpanCollision] " ++ show err
            pure False
        Right analyzed -> do
            res <- try (evaluate (elaborate True TraceAll (Just "pt_err_tb") analyzed))
            let errOk = case res of
                    Left (ErrorCall msg) ->
                        "pt_a_file.vhd:11:" `isInfixOf` msg
                            && not ("pt_b_file.vhd" `isInfixOf` msg)
                    Right _ -> False
            checkBool "pkgFilePathsNoSpanCollision" (mapOk && errOk)
