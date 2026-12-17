{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : CTest
-- Description : Unit and compilation tests for the C simulation backend
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
module CTest
    ( runCTests
    )
where

import Control.Exception (bracket)
import Control.Monad (when)
import Data.Array (assocs, elems, listArray)
import qualified Data.ByteString as BS
import Data.Foldable (mapM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Lazy.IO as TLIO
import System.Directory
    ( createDirectoryIfMissing
    , findExecutable
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

-- Zeno Modules
import Zeno.Backend.C.Emit
    ( compileCFile
    , compileCShards
    , emitCDesign
    , emitCDesignSharded
    , findCCompiler
    , runCBackend
    , runCBackendWithTraj
    )
import Zeno.Backend.C.Types
    ( CConfig (..)
    , CRegBank (..)
    , CRegLoc (..)
    , CStoragePlan (..)
    , analyzeCStorage
    , defaultCConfig
    )
import Zeno.Elaboration.Elaborator (elaborateDesignWithMap)
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , CallTarget (..)
    , Instr (..)
    , Intrinsic (..)
    , Logic9 (..)
    , ParamMode (..)
    , ResolveKind (..)
    , SubprogId (..)
    , TraceConfig (..)
    , TraceEnumLit (..)
    , TraceRecordField (..)
    , TraceSignal (..)
    , TraceType (..)
    , TypeTag (..)
    , UnOpKind (..)
    , Value (..)
    , VecElemIndex (..)
    , VecRepKind (..)
    , VecSliceBounds (..)
    , VectorOp (..)
    )
import Zeno.Execution.Engine (compileSimStateFromLowered, runSimulation)
import Zeno.Execution.Types
    ( ParamInfo (..)
    , Process
    , ProcessG (..)
    , ProcessState (..)
    , Subprogram
    , SubprogramG (..)
    , initMemoryPoolVecs
    , newMemoryPoolWithVecs
    , readMemPool
    , writeMemPool
    )
import Zeno.Execution.VecOps (vecBoxIO, vecUnboxIO)
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Lexer (tokenize)
import Zeno.Frontend.Parser (parseDesignFile)
import Zeno.Lowering.Design
    ( LowerConfig (..)
    , LoweredAMS (..)
    , LoweredCombDAG (..)
    , LoweredCombNode (..)
    , LoweredDesign (..)
    , LoweredProcess (..)
    , LoweredSubprogram (..)
    , PureSubprogAnalysis (..)
    , VecLayout (..)
    , VecSlotInfo (..)
    , buildLoweredDesignFromParts
    , buildLoweredDesignIO
    , defaultLowerConfig
    , emptyLoweredAMS
    , emptyVecLayout
    , validateLoweredDesign
    )
import Zeno.Lowering.Vector
    ( packBytesToWords
    , unpackWordsToBytes
    , validateVecLayout
    )
import Zeno.Semantic.Analyzer (analyzeDecoratedUnits)
import Zeno.Semantic.Decorator (decorateDesignFile)
import Zeno.Semantic.StdLib (defaultSymbolTable)
import qualified Zeno.Semantic.Types as ST

-- | Execute all C backend unit, compilation, and runtime tests.
runCTests :: IO [Bool]
runCTests = do
    putStrLn "\n=== Running C Backend Tests ==="
    sequence
        [ testCStorageClassification
        , testCStrictCompileAndCli
        , testCEventSimAndCombDag
        , testCShardedCompile
        , testCGcCoroutineResolution
        , testCFstAndTrajExport
        , testCAmsSolverAndSanitizers
        , testVectorLoweringPass
        , testVecSplatAndMonomorph
        , testRecordFieldVecUnboxing
        , testVecArrayUnboxing
        , testCVhpiDirect
        ]

mkTestDesign :: LoweredDesign
mkTestDesign =
    buildLoweredDesignFromParts
        defaultLowerConfig
        24
        [seqProc]
        (Map.singleton "pure_add" pureSub)
        IM.empty
        IM.empty
        []
        emptyLoweredAMS
    where
        pureInsts =
            [ BinOp OpAddInt (-1) (-2) (-3)
            , Return
            ]
        pureSub =
            Subprogram
                (SubprogId 2)
                "pure_add"
                (listArray (0, length pureInsts - 1) pureInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                2
                [ParamInfo ParamIn False, ParamInfo ParamIn False]
                3
                (-3)
                1
                ""
                "pure_add"
                IM.empty
                IM.empty

        procInstsList =
            [ LoadConst (VInt 5) 1
            , LoadConst (VInt 7) 2
            , BinOp OpAddInt 1 2 3
            , LoadConst (VReal 1.5) 4
            , BinOp OpEqInt 1 2 5
            , CopyMem 10 12 2
            , LoadGCField 15 1 16
            , IntToEnum 1 19
            , Wait [1] Nothing
            , Jump (-9)
            ]
        seqProc =
            Process
                1
                ["top", "p"]
                ProcRunning
                0
                (listArray (0, length procInstsList - 1) procInstsList)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty

testCStorageClassification :: IO Bool
testCStorageClassification = do
    let ld = mkTestDesign
        plan = analyzeCStorage ld
        locMap = IM.fromList (assocs (cspLocations plan))
        checkBank reg expBank expTag = case IM.lookup reg locMap of
            Just loc -> crlBank loc == expBank && crlTypeTag loc == expTag
            Nothing -> False

        pureFrameOk =
            case IM.lookup 2 (psaById (ldPureSubprograms ld)) of
                Just (_, fBase) ->
                    fBase >= 24
                        && fBase + 2 < ldTotalMemSize ld
                        && checkBank (fBase + 2) BankI64 TyInt
                Nothing -> False

        intOk = checkBank 1 BankI64 TyInt && checkBank 3 BankI64 TyInt
        realOk = checkBank 4 BankF64 TyReal
        boolOk = checkBank 5 BankU8 TyBool
        enumWideOk = checkBank 19 BankI32 TyEnum
        contigOk =
            IS.isSubsetOf (IS.fromList [10, 11, 12, 13, 15, 16]) (cspContigProtected plan)
                && all (\r -> checkBank r BankSlot TyGeneric) [10, 11, 12, 13, 15, 16]

        passed = pureFrameOk && intOk && realOk && boolOk && enumWideOk && contigOk
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "C Backend Storage Classification & Contig Protection"
    when (not passed)
        $ putStrLn
        $ "  pureFrameOk="
            ++ show pureFrameOk
            ++ " intOk="
            ++ show intOk
            ++ " realOk="
            ++ show realOk
            ++ " boolOk="
            ++ show boolOk
            ++ " enumWideOk="
            ++ show enumWideOk
            ++ " contigOk="
            ++ show contigOk
    return passed

mkDigitalSimDesign :: LoweredDesign
mkDigitalSimDesign =
    buildLoweredDesignFromParts
        defaultLowerConfig
        24
        [combProc, seqProc]
        Map.empty
        IM.empty
        IM.empty
        []
        emptyLoweredAMS
    where
        combInsts =
            [ BinOp OpAddInt 1 2 20
            , ScheduleAssign 20 3 0
            , Wait [1, 2] Nothing
            , Jump (-3)
            ]
        combProc =
            Process
                1
                ["top", "comb_add"]
                ProcRunning
                0
                (listArray (0, length combInsts - 1) combInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                (IM.fromList [(1, TyInt), (2, TyInt), (3, TyInt)])
                IM.empty

        seqInsts =
            [ LoadConst (VInt 10) 10
            , ScheduleAssign 10 1 0
            , LoadConst (VInt 5) 11
            , ScheduleAssign 11 2 0
            , Wait [] (Just 10000000)
            , LoadConst (VInt 15) 12
            , BinOp OpEqInt 3 12 13
            , Assert 13 (Left "sum /= 15") 2
            , LoadConst (VInt 20) 14
            , ScheduleAssign 14 1 5000000
            , Wait [3] Nothing
            , LoadEvent 3 15
            , Assert 15 (Left "sum'event false") 2
            , LoadConst (VInt 25) 16
            , BinOp OpEqInt 3 16 17
            , Assert 17 (Left "sum /= 25") 2
            , Report (Left "PASSED") 0
            , Halt
            ]
        seqProc =
            Process
                2
                ["top", "tb"]
                ProcRunning
                0
                (listArray (0, length seqInsts - 1) seqInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty

testCStrictCompileAndCli :: IO Bool
testCStrictCompileAndCli = do
    let ld = mkDigitalSimDesign
    case emitCDesign defaultCConfig ld of
        Left err -> do
            putStrLn $ "FAIL: C Backend Strict C99 Emission: " ++ err
            return False
        Right cSrc -> do
            mCc <- findCCompiler Nothing
            case mCc of
                Left err -> do
                    putStrLn $ "FAIL: C Backend Compiler Lookup: " ++ err
                    return False
                Right ccPath -> do
                    tmpBase <- getTemporaryDirectory
                    let workDir = tmpBase ++ "/zeno-ctest-c99"
                    bracket
                        (createDirectoryIfMissing True workDir >> pure workDir)
                        removePathForcibly
                        $ \dir -> do
                            let cPath = dir ++ "/design.c"
                                exePath = dir ++ "/design_sim"
                            TLIO.writeFile cPath cSrc
                            compRes <- compileCFile ccPath 2 cPath exePath
                            case compRes of
                                Left err -> do
                                    putStrLn $
                                        "FAIL: C Backend Strict C99 Compile (-Wall -Wextra -Werror): "
                                            ++ err
                                    return False
                                Right () -> do
                                    (ecOk, _, _) <-
                                        readProcessWithExitCode exePath ["--stop-time", "50ns"] ""
                                    (ecBad, _, _) <-
                                        readProcessWithExitCode exePath ["--stop-time", "bad"] ""
                                    let passed = ecOk == ExitSuccess && ecBad /= ExitSuccess
                                    putStrLn $
                                        (if passed then "PASS: " else "FAIL: ")
                                            ++ "C Backend Strict C99 Compile (-Werror) & --stop-time CLI"
                                    return passed

testCEventSimAndCombDag :: IO Bool
testCEventSimAndCombDag = do
    let ld = mkDigitalSimDesign
    case emitCDesign defaultCConfig ld of
        Left err -> do
            putStrLn $ "FAIL: C Backend Event Sim Emission: " ++ err
            return False
        Right cSrc -> do
            mCc <- findCCompiler Nothing
            case mCc of
                Left err -> do
                    putStrLn $ "FAIL: C Backend Compiler Lookup: " ++ err
                    return False
                Right ccPath -> do
                    tmpBase <- getTemporaryDirectory
                    let workDir = tmpBase ++ "/zeno-ctest-events"
                    bracket
                        (createDirectoryIfMissing True workDir >> pure workDir)
                        removePathForcibly
                        $ \dir -> do
                            let cPath = dir ++ "/sim.c"
                                exePath = dir ++ "/sim_bin"
                            TLIO.writeFile cPath cSrc
                            compRes <- compileCFile ccPath 2 cPath exePath
                            case compRes of
                                Left err -> do
                                    putStrLn $ "FAIL: C Backend Event Sim Compile: " ++ err
                                    return False
                                Right () -> do
                                    (ec, out, errOut) <-
                                        readProcessWithExitCode exePath ["--stop-time", "50ns"] ""
                                    let passed =
                                            ec == ExitSuccess && ("NOTE: PASSED" `isInfixOf` out)
                                    putStrLn $
                                        (if passed then "PASS: " else "FAIL: ")
                                            ++ "C Backend CombDAG, TimedHeap, LoadEvent & Assert/Report"
                                    when (not passed)
                                        $ putStrLn
                                        $ "  ec=" ++ show ec ++ " out=" ++ out ++ " err=" ++ errOut
                                    return passed

testCShardedCompile :: IO Bool
testCShardedCompile = do
    let ld = mkDigitalSimDesign
    case emitCDesignSharded 3 defaultCConfig ld of
        Left err -> do
            putStrLn $ "FAIL: C Backend Sharded Emission: " ++ err
            return False
        Right (hdrTxt, rtTxt, shardTxts) -> do
            mCc <- findCCompiler Nothing
            case mCc of
                Left err -> do
                    putStrLn $ "FAIL: C Backend Compiler Lookup: " ++ err
                    return False
                Right ccPath -> do
                    tmpBase <- getTemporaryDirectory
                    let workDir = tmpBase ++ "/zeno-ctest-sharded"
                    bracket
                        (createDirectoryIfMissing True workDir >> pure workDir)
                        removePathForcibly
                        $ \dir -> do
                            let exePath = dir ++ "/sharded_sim"
                            compRes <- compileCShards ccPath 2 dir hdrTxt rtTxt shardTxts exePath
                            case compRes of
                                Left err -> do
                                    putStrLn $
                                        "FAIL: C Backend Multi-TU Sharded Compile (-Werror): "
                                            ++ err
                                    return False
                                Right () -> do
                                    (ec, out, errOut) <-
                                        readProcessWithExitCode exePath ["--stop-time", "50ns"] ""
                                    let passed =
                                            ec == ExitSuccess && ("NOTE: PASSED" `isInfixOf` out)
                                    putStrLn $
                                        (if passed then "PASS: " else "FAIL: ")
                                            ++ "C Backend Multi-TU Sharded Compile & Execution (-Wall -Wextra -Werror)"
                                    when (not passed)
                                        $ putStrLn
                                        $ "  ec=" ++ show ec ++ " out=" ++ out ++ " err=" ++ errOut
                                    return passed

mkCompositeSimDesign :: LoweredDesign
mkCompositeSimDesign =
    buildLoweredDesignFromParts
        defaultLowerConfig
        32
        [mainProc]
        (Map.singleton "rec_sum" coroRecSub)
        IM.empty
        IM.empty
        []
        emptyLoweredAMS
    where
        -- Recursive coroutine sum(n, sigref): waits 1ps per frame and adds *sigref when n == 0
        -- Params: -1 = n (value), -2 = sigref (PassBySignalRef)
        -- Locals: -3 = zero, -4 = isZero, -5 = one, -6 = n1, -7 = subRes, -8 = tmpSum
        coroInsts =
            [ LoadConst (VInt 0) (-3)
            , BinOp OpEqInt (-1) (-3) (-4)
            , JumpIf (-4) 8
            , Wait [] (Just 1000)
            , LoadConst (VInt 1) (-5)
            , BinOp OpSubInt (-1) (-5) (-6)
            , Call (UserSubprog (SubprogId 2) "rec_sum") [-6, -2] (-7)
            , BinOp OpAddInt (-1) (-7) (-8)
            , Move (-8) (-9)
            , Return
            , Move (-2) (-9)
            , Return
            ]
        coroRecSub =
            Subprogram
                (SubprogId 2)
                "rec_sum"
                (listArray (0, length coroInsts - 1) coroInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                2
                [ParamInfo ParamIn False, ParamInfo ParamIn True]
                9
                (-9)
                0
                ""
                "rec_sum"
                IM.empty
                IM.empty

        -- Loop 5500 iterations allocating/mutating VArrays to trigger GC & test CoW,
        -- call recursive coroutine on signal 1 (= 7), test record mutation & std_logic resolution.
        procInsts =
            [ LoadConst (VArray [VInt 10, VInt 20, VInt 30, VInt 40]) 2
            , LoadConst (VInt 0) 3
            , LoadConst (VInt 5500) 4
            , LoadConst (VInt 1) 5
            , LoadConst (VInt 2) 6
            , LoadConst (VInt 0) 9
              -- 6: loop header
            , BinOp OpLtInt 3 4 7
            , JumpIf 7 2
            , Jump 5
              -- 9: loop body (triggers >4096 allocs -> GC + in-place CoW array write)
            , ConstructArray [3, 5, 6] 8
            , StoreArray 2 6 9 False 3
            , BinOp OpAddInt 3 5 3
            , Jump (-6)
              -- 13: verify array[2] == 5499 from loop, then store 42 & reload
            , LoadArray 2 6 9 False 11
            , LoadConst (VInt 5499) 10
            , BinOp OpEqInt 11 10 12
            , Assert 12 (Left "loop array cow mismatch") 2
            , LoadConst (VInt 42) 10
            , StoreArray 2 6 9 False 10
            , LoadArray 2 6 9 False 11
            , BinOp OpEqInt 11 10 12
            , Assert 12 (Left "array store/load mismatch") 2
              -- 22: recursive coroutine sum(3, sigref 1) = 3 + 2 + 1 + 7 = 13
            , LoadConst (VInt 7) 1
            , LoadConst (VInt 3) 13
            , Call (UserSubprog (SubprogId 2) "rec_sum") [13, 1] 14
            , LoadConst (VInt 13) 15
            , BinOp OpEqInt 14 15 16
            , Assert 16 (Left "coro rec_sum /= 13") 2
              -- 27: record field load/store + resolution
            , LoadConst (VRecordVal (IM.fromList [(0, VInt 99), (1, VInt 100)])) 17
            , LoadConst (VInt 123) 18
            , StoreRecordField 17 0 18
            , LoadRecordField 17 0 19
            , BinOp OpEqInt 19 18 20
            , Assert 20 (Left "record field mismatch") 2
            , LoadConst (VLogic L_0) 21
            , LoadConst (VLogic L_1) 22
            , Resolve ResolveStdLogic [21, 22] 23
            , LoadConst (VLogic L_X) 24
            , BinOp OpEqInt 23 24 25
            , Assert 25 (Left "std_logic resolution /= X") 2
            , Report (Left "COMPOSITES_PASSED") 0
            , Halt
            ]
        mainProc =
            Process
                1
                ["top", "p2"]
                ProcRunning
                0
                (listArray (0, length procInsts - 1) procInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                (IM.fromList [(1, TyInt)])
                IM.empty

testCGcCoroutineResolution :: IO Bool
testCGcCoroutineResolution = do
    let ld = mkCompositeSimDesign
    case emitCDesign defaultCConfig ld of
        Left err -> do
            putStrLn $ "FAIL: C Backend Composite/Coro Emission: " ++ err
            return False
        Right cSrc -> do
            mCc <- findCCompiler Nothing
            case mCc of
                Left err -> do
                    putStrLn $ "FAIL: C Backend Compiler Lookup: " ++ err
                    return False
                Right ccPath -> do
                    tmpBase <- getTemporaryDirectory
                    let workDir = tmpBase ++ "/zeno-ctest-composites"
                    bracket
                        (createDirectoryIfMissing True workDir >> pure workDir)
                        removePathForcibly
                        $ \dir -> do
                            let cPath = dir ++ "/composites.c"
                                exePath = dir ++ "/composites_sim"
                                sanPath = dir ++ "/composites_san"
                            TLIO.writeFile cPath cSrc
                            compRes <- compileCFile ccPath 2 cPath exePath
                            case compRes of
                                Left err -> do
                                    putStrLn $
                                        "FAIL: C Backend Composite/Coro Compile (-O2 -Werror): "
                                            ++ err
                                    return False
                                Right () -> do
                                    (ec, out, errOut) <-
                                        readProcessWithExitCode exePath ["--stop-time", "1ms"] ""
                                    let o2Ok =
                                            ec == ExitSuccess
                                                && ("NOTE: COMPOSITES_PASSED" `isInfixOf` out)
                                    when (not o2Ok)
                                        $ putStrLn
                                        $ "FAIL: Composite/Coro -O2 run: ec="
                                            ++ show ec
                                            ++ " out="
                                            ++ out
                                            ++ " err="
                                            ++ errOut
                                    -- Run ASan + UBSan check on GC, CoW, Coroutines, Records, and Slices
                                    let sanArgs =
                                            [ "-O1"
                                            , "-g"
                                            , "-fno-omit-frame-pointer"
                                            , "-fsanitize=address,undefined"
                                            , "-std=c99"
                                            , "-Wall"
                                            , "-Wextra"
                                            , "-Werror"
                                            , cPath
                                            , "-o"
                                            , sanPath
                                            , "-lm"
                                            ]
                                    (secComp, _, sErrComp) <-
                                        readProcessWithExitCode ccPath sanArgs ""
                                    sanOk <- case secComp of
                                        ExitFailure _ -> do
                                            putStrLn $
                                                "FAIL: Composite/Coro ASan+UBSan Compile: "
                                                    ++ sErrComp
                                            return False
                                        ExitSuccess -> do
                                            (secRun, sOut, sErrRun) <-
                                                readProcessWithExitCode
                                                    sanPath
                                                    ["--stop-time", "1ms"]
                                                    ""
                                            let ok =
                                                    secRun == ExitSuccess
                                                        && ( "NOTE: COMPOSITES_PASSED"
                                                                `isInfixOf` sOut
                                                           )
                                            when (not ok)
                                                $ putStrLn
                                                $ "FAIL: Composite/Coro ASan+UBSan Run: ec="
                                                    ++ show secRun
                                                    ++ " out="
                                                    ++ sOut
                                                    ++ " err="
                                                    ++ sErrRun
                                            return ok
                                    shOk <- case emitCDesignSharded 3 defaultCConfig ld of
                                        Left sErr -> do
                                            putStrLn $
                                                "FAIL: Composite/Coro Sharded Emission: " ++ sErr
                                            return False
                                        Right (shHdr, shRt, shParts) -> do
                                            let shDir = dir ++ "/sharded"
                                                shExe = dir ++ "/composites_sharded"
                                            createDirectoryIfMissing True shDir
                                            shComp <-
                                                compileCShards
                                                    ccPath
                                                    2
                                                    shDir
                                                    shHdr
                                                    shRt
                                                    shParts
                                                    shExe
                                            case shComp of
                                                Left shErr -> do
                                                    putStrLn $
                                                        "FAIL: Composite/Coro Sharded Compile: "
                                                            ++ shErr
                                                    return False
                                                Right () -> do
                                                    (shEc, shOut, shErrRun) <-
                                                        readProcessWithExitCode
                                                            shExe
                                                            ["--stop-time", "1ms"]
                                                            ""
                                                    let ok =
                                                            shEc == ExitSuccess
                                                                && ( "NOTE: COMPOSITES_PASSED"
                                                                        `isInfixOf` shOut
                                                                   )
                                                    when (not ok)
                                                        $ putStrLn
                                                        $ "FAIL: Composite/Coro Sharded Run: ec="
                                                            ++ show shEc
                                                            ++ " out="
                                                            ++ shOut
                                                            ++ " err="
                                                            ++ shErrRun
                                                    return ok
                                    let passed = o2Ok && sanOk && shOk
                                    putStrLn $
                                        (if passed then "PASS: " else "FAIL: ")
                                            ++ "C Backend GC/CoW, Coroutine Subprograms, Records, Resolution & ASan+UBSan"
                                    return passed

-- | Direct binary FST emission (validated by fst2vcd) and --traj-out sampling test.
testCFstAndTrajExport :: IO Bool
testCFstAndTrajExport = do
    tmpBase <- getTemporaryDirectory
    let workDir = tmpBase ++ "/zeno-ctest-fst"
    createDirectoryIfMissing True workDir
    bracket
        (pure workDir)
        removePathForcibly
        $ \dir -> do
            let fstPath = dir ++ "/wave.fst"
                traceMap =
                    [ TraceSignal ["top", "clk"] 0 (TraceEnum [TraceEnumChar '0', TraceEnumChar '1']) "bit" 1
                    , TraceSignal ["top", "cnt"] 1 TraceInteger "integer" 32
                    ]
                initProc =
                    Process
                        { procID = 0
                        , procPath = ["initialization"]
                        , procState = ProcRunning
                        , procPC = 0
                        , procInsts =
                            listArray
                                (0, 2)
                                [ LoadConst (VBit 0) 0
                                , LoadConst (VInt 0) 1
                                , Wait [] Nothing
                                ]
                        , procSteps = listArray (0, -1) []
                        , procBlocks = listArray (0, -1) []
                        , procBlockSteps = listArray (0, -1) []
                        , procCallStack = []
                        , procFrameBase = 0
                        , procNextDynMem = 0
                        , procSubprog = Nothing
                        , procSignalParams = IS.empty
                        , procRegTypes = IM.empty
                        , procRegWidths = IM.empty
                        }
                clkProc =
                    Process
                        { procID = 1
                        , procPath = ["top", "clkgen"]
                        , procState = ProcRunning
                        , procPC = 0
                        , procInsts =
                            listArray
                                (0, 8)
                                [ LoadConst (VInt 1) 4
                                , LoadConst (VBit 1) 5
                                , BinOp OpXor 5 0 6
                                , ScheduleAssign 6 0 0
                                , Move 1 7
                                , BinOp OpAddInt 7 4 8
                                , ScheduleAssign 8 1 0
                                , Wait [] (Just 5000000)
                                , Jump (-8)
                                ]
                        , procSteps = listArray (0, -1) []
                        , procBlocks = listArray (0, -1) []
                        , procBlockSteps = listArray (0, -1) []
                        , procCallStack = []
                        , procFrameBase = 0
                        , procNextDynMem = 0
                        , procSubprog = Nothing
                        , procSignalParams = IS.empty
                        , procRegTypes = IM.empty
                        , procRegWidths = IM.empty
                        }
                ld =
                    buildLoweredDesignFromParts
                        defaultLowerConfig
                        16
                        [initProc, clkProc]
                        Map.empty
                        IM.empty
                        IM.empty
                        traceMap
                        emptyLoweredAMS
                cfg =
                    defaultCConfig
                        { ccTraceConfig = TraceAll
                        , ccWaveFile = fstPath
                        , ccTrajRegs = [0, 1]
                        }
            res <- runCBackendWithTraj cfg Nothing 25000000 ld
            case res of
                Left err -> do
                    putStrLn $ "FAIL: FST/Traj run error: " ++ err
                    return False
                Right trajMap -> do
                    let clkSamples = IM.findWithDefault [] 0 trajMap
                        cntSamples = IM.findWithDefault [] 1 trajMap
                        trajOk = length clkSamples >= 3 && length cntSamples >= 3
                    mFst2Vcd <- findExecutable "fst2vcd"
                    fstOk <- case mFst2Vcd of
                        Nothing -> return True
                        Just vcdTool -> do
                            (ec, vcdOut, vcdErr) <- readProcessWithExitCode vcdTool [fstPath] ""
                            let ok =
                                    ec == ExitSuccess
                                        && ("clk" `isInfixOf` vcdOut)
                                        && ("cnt" `isInfixOf` vcdOut)
                                        && ("#5000000" `isInfixOf` vcdOut)
                            when (not ok)
                                $ putStrLn
                                $ "FAIL: fst2vcd check failed: ec=" ++ show ec ++ " err=" ++ vcdErr
                            return ok
                    let passed = trajOk && fstOk
                    putStrLn $
                        (if passed then "PASS: " else "FAIL: ")
                            ++ "C Backend Binary FST Writer, fst2vcd Validation & --traj-out"
                    return passed

-- | Mixed-signal LoweredAMS TR-BDF2 RC step ODE solver (-O2 and ASan+UBSan) test.
testCAmsSolverAndSanitizers :: IO Bool
testCAmsSolverAndSanitizers = do
    mCc <- findCCompiler Nothing
    case mCc of
        Left err -> do
            putStrLn $ "FAIL: no C compiler: " ++ err
            return False
        Right ccPath -> do
            tmpBase <- getTemporaryDirectory
            let workDir = tmpBase ++ "/zeno-ctest-ams"
            createDirectoryIfMissing True workDir
            bracket
                (pure workDir)
                removePathForcibly
                $ \dir -> do
                    let amsInsts =
                            [ LoadConst (VReal 10.0) 10
                            , Equ 2 10 3
                            , BinOp OpSubReal 2 0 11
                            , LoadConst (VReal 1.0e8) 12
                            , BinOp OpMulReal 11 12 13
                            , Equ 1 13 4
                            ]
                        amsDesc =
                            emptyLoweredAMS
                                { lamsActive = True
                                , lamsFusedInsts = listArray (0, length amsInsts - 1) amsInsts
                                , lamsFusedRegTypes = IM.fromList [(r, TyReal) | r <- [0 .. 15]]
                                , lamsFusedRegWidths = IM.empty
                                , lamsStaticConsts = []
                                , lamsUniqueQuants = [0, 1, 2]
                                , lamsDotCanon = IM.singleton 0 1
                                , lamsAlgRegs = [2]
                                , lamsDiffPairs = [(0, 1)]
                                , lamsEquResRegs = [3, 4]
                                , lamsIntegPairs = []
                                , lamsDelayTriples = []
                                , lamsSlewDescs = []
                                , lamsRampDescs = []
                                , lamsZtfDescs = []
                                , lamsAboveTriples = []
                                , lamsLimitDescs = []
                                , lamsDomainReg = -1
                                , lamsFreqReg = -1
                                , lamsAcSources = []
                                }
                        tbProc =
                            Process
                                { procID = 1
                                , procPath = ["ams_tb", "check"]
                                , procState = ProcRunning
                                , procPC = 0
                                , procInsts =
                                    listArray
                                        (0, 8)
                                        [ Wait [] (Just 10000000)
                                        , LoadConst (VReal 6.3212) 17
                                        , BinOp OpSubReal 0 17 18
                                        , UnOp OpAbsReal 18 19
                                        , LoadConst (VReal 0.05) 20
                                        , BinOp OpLtReal 19 20 21
                                        , Assert 21 (Left "AMS tau voltage mismatch") 2
                                        , Report (Left "AMS_C_PASSED") 0
                                        , Wait [] Nothing
                                        ]
                                , procSteps = listArray (0, -1) []
                                , procBlocks = listArray (0, -1) []
                                , procBlockSteps = listArray (0, -1) []
                                , procCallStack = []
                                , procFrameBase = 0
                                , procNextDynMem = 0
                                , procSubprog = Nothing
                                , procSignalParams = IS.empty
                                , procRegTypes = IM.empty
                                , procRegWidths = IM.empty
                                }
                        ld =
                            buildLoweredDesignFromParts
                                defaultLowerConfig
                                24
                                [tbProc]
                                Map.empty
                                IM.empty
                                IM.empty
                                []
                                amsDesc
                        cfg = defaultCConfig{ccTraceConfig = TraceNone, ccTrajRegs = [0]}
                    o2Res <- runCBackendWithTraj cfg Nothing 12000000 ld
                    let cPath = dir ++ "/ams.c"
                        sanPath = dir ++ "/ams_san"
                    sanOk <- case emitCDesign cfg ld of
                        Left err -> do
                            putStrLn $ "FAIL: AMS emitCDesign: " ++ err
                            return False
                        Right cSrc -> do
                            TLIO.writeFile cPath cSrc
                            let sanArgs =
                                    [ "-O1"
                                    , "-g"
                                    , "-fno-omit-frame-pointer"
                                    , "-fsanitize=address,undefined"
                                    , "-std=c99"
                                    , cPath
                                    , "-o"
                                    , sanPath
                                    , "-lm"
                                    ]
                            (ecC, _, errC) <- readProcessWithExitCode ccPath sanArgs ""
                            case ecC of
                                ExitFailure _ -> do
                                    putStrLn $ "FAIL: AMS ASan+UBSan compile: " ++ errC
                                    return False
                                ExitSuccess -> do
                                    (ecR, outR, errR) <-
                                        readProcessWithExitCode sanPath ["--stop-time", "12ns"] ""
                                    let ok = ecR == ExitSuccess && ("AMS_C_PASSED" `isInfixOf` outR)
                                    when (not ok)
                                        $ putStrLn
                                        $ "FAIL: AMS ASan run: ec="
                                            ++ show ecR
                                            ++ " out="
                                            ++ outR
                                            ++ " err="
                                            ++ errR
                                    return ok
                    let o2Ok = case o2Res of
                            Left _ -> False
                            Right tm ->
                                let samples = IM.findWithDefault [] 0 tm
                                 in length samples >= 2 && case reverse samples of
                                        ((_, vLast) : _) -> abs (vLast - 6.3212) < 0.8
                                        [] -> False
                        passed = o2Ok && sanOk
                    when (not o2Ok)
                        $ putStrLn
                        $ "FAIL: AMS -O2 traj=" ++ show o2Res
                    putStrLn $
                        (if passed then "PASS: " else "FAIL: ")
                            ++ "C Backend Mixed-Signal LoweredAMS TR-BDF2 Solver & ASan+UBSan"
                    return passed

testVectorLoweringPass :: IO Bool
testVectorLoweringPass = do
    let bs70 = BS.pack [fromIntegral (i `mod` 2) | i <- [0 .. 69 :: Int]]
        ws70 = packBytesToWords VecBit 70 bs70
        rt70 = unpackWordsToBytes VecBit 70 ws70 == bs70 && length ws70 == 2
        bs32 = BS.pack [fromIntegral (i `mod` 9) | i <- [0 .. 31 :: Int]]
        ws32 = packBytesToWords VecLogic 32 bs32
        rt32 = unpackWordsToBytes VecLogic 32 ws32 == bs32 && length ws32 == 2
        -- Process with 32-bit logic vector ops, constant slice (31 downto 16),
        -- constant element load (7), schedule assign, cold Report boundary, and
        -- a conflicting-width register (reg 9) that must demote to boxed.
        v32 = VLogicVector (BS.replicate 32 3)
        v16 = VLogicVector (BS.replicate 16 2)
        v8 = VLogicVector (BS.replicate 8 2)
        insts =
            [ LoadConst v32 1
            , LoadConst v32 2
            , BinOp OpAndLogicVec 1 2 3
            , LoadConst (VInt 31) 10
            , LoadConst (VInt 16) 11
            , LoadSlice 3 10 11 10 True True 4
            , LoadConst (VInt 7) 12
            , LoadArray 3 12 10 True 5
            , ScheduleAssign 3 6 0
            , Report (Right 4) 0
            , LoadConst v16 9
            , LoadConst v8 9
            , Wait [] Nothing
            ]
        p =
            Process
                1
                ["top", "vec_p"]
                ProcRunning
                0
                (listArray (0, length insts - 1) insts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
        cfg = defaultLowerConfig{lcMaxUnboxedVecWidth = 1024}
        ld = buildLoweredDesignFromParts cfg 16 [p] Map.empty IM.empty IM.empty [] emptyLoweredAMS
        vl = ldVecLayout ld
        regs = vlRegs vl
        pInsts = concatMap (elems . lpInsts) (ldProcesses ld)
        loweredOk =
            IM.member 1 regs
                && IM.member 3 regs
                && IM.member 4 regs
                && IM.member 6 regs
                && not (IM.member 9 regs)
                && IM.member 6 (vlNextOff vl)
                && not (IM.member 1 (vlNextOff vl))
        foldOk =
            any
                (\case VecLoadSlice VecLogic 32 16 3 (SliceConst 0 16 False) 4 -> True; _ -> False)
                pInsts
                && any (\case VecLoadElem VecLogic 32 3 (ElemConst 24) 5 -> True; _ -> False) pInsts
                && any (\case BoxVec VecLogic 16 4 _ -> True; _ -> False) pInsts
                && any (\case ScheduleAssignVec VecLogic 32 3 6 0 -> True; _ -> False) pInsts
        validOk = null (validateLoweredDesign ld)
        -- Verify validator catches mismatched boxed instruction touching lowered reg 3
        rejectOk = not (null (validateVecLayout vl [(id, [Move 3 10])]))
        -- Extended coverage: scalar-vec concat, scalar-to-slice, mixed (Vec, Int) arith/cmp,
        -- and boxed->lowered ScheduleAssign UnboxVec wrapping.
        insts2 =
            [ LoadConst v8 1
            , LoadConst (VLogic L_1) 2
            , BinOp OpConcat 2 1 3
            , BinOp OpConcat 1 2 4
            , LoadConst (VInt 7) 10
            , LoadConst (VInt 4) 12
            , LoadConst (VInt 5) 13
            , LoadConst (VInt 1) 14
            , StoreSlice 1 12 12 10 True True 2
            , LoadConst v8 15
            , ScheduleSliceAssign 2 13 13 10 True True 15 0
            , Call (NativeIntrinsic (IntrinVectorPkg (VecAdd False False))) [1, 14] 16
            , Call (NativeIntrinsic (IntrinVectorPkg (VecSub False False))) [14, 1] 17
            , Call (NativeIntrinsic (IntrinVectorPkg (VecLt False))) [1, 14] 18
            , LoadConst v8 22
            , LoadRecordField 21 0 20
            , ScheduleAssign 20 22 0
            , LoadConst (VLogic L_0) 19
            , BinOp OpConcat 2 19 23
            , Wait [] Nothing
            ]
        p2 =
            Process
                2
                ["top", "vec_ext_p"]
                ProcRunning
                0
                (listArray (0, length insts2 - 1) insts2)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
        ld2 = buildLoweredDesignFromParts cfg 24 [p2] Map.empty IM.empty IM.empty [] emptyLoweredAMS
        vl2 = ldVecLayout ld2
        regs2 = vlRegs vl2
        p2Insts = concatMap (elems . lpInsts) (ldProcesses ld2)
        extRegsOk =
            IM.lookup 3 regs2 /= Nothing
                && IM.lookup 4 regs2 /= Nothing
                && IM.member 15 regs2
                && IM.member 16 regs2
                && IM.member 17 regs2
                && not (IM.member 22 regs2)
                && (vsiWidth <$> IM.lookup 3 regs2) == Just 9
                && (vsiWidth <$> IM.lookup 4 regs2) == Just 9
                && (vsiWidth <$> IM.lookup 23 regs2) == Just 2
        extOpsOk =
            any (\case VecBinOp OpConcatLogicVec VecLogic 0 8 2 1 3 -> True; _ -> False) p2Insts
                && any
                    (\case VecBinOp OpConcatLogicVec VecLogic 8 0 1 2 4 -> True; _ -> False)
                    p2Insts
                && any
                    (\case VecBinOp OpConcatLogicVec VecLogic 0 0 2 19 23 -> True; _ -> False)
                    p2Insts
                && any
                    ( \case
                        VecStoreSlice VecLogic 8 0 1 (SliceConst 3 1 False) 2 -> True
                        _ -> False
                    )
                    p2Insts
                && any
                    ( \case
                        ScheduleSliceAssignVec VecLogic 8 0 2 (SliceConst 2 1 False) 15 0 -> True
                        _ -> False
                    )
                    p2Insts
                && any
                    ( \case
                        VecArith (VecAdd False False) VecLogic 8 0 8 [1, 14] 16 -> True
                        _ -> False
                    )
                    p2Insts
                && any
                    ( \case
                        VecArith (VecSub False False) VecLogic 0 8 8 [14, 1] 17 -> True
                        _ -> False
                    )
                    p2Insts
                && any
                    (\case VecArith (VecLt False) VecLogic 8 0 0 [1, 14] 18 -> True; _ -> False)
                    p2Insts
                && any (\case ScheduleAssign 20 22 0 -> True; _ -> False) p2Insts
        extValidOk = null (validateLoweredDesign ld2)
    mCc <- findCCompiler Nothing
    cCompileOk <- case mCc of
        Left _ -> return True
        Right ccPath -> case emitCDesign defaultCConfig ld2 of
            Left err -> do
                putStrLn $ "FAIL: VectorLowering C emit error: " ++ err
                return False
            Right cCode -> do
                tmpDir <- getTemporaryDirectory
                let cPath = tmpDir ++ "/zeno_vec_ext_test.c"
                    binPath = tmpDir ++ "/zeno_vec_ext_test"
                TLIO.writeFile cPath cCode
                cres <- compileCFile ccPath 2 cPath binPath
                removePathForcibly cPath
                removePathForcibly binPath
                case cres of
                    Right () -> return True
                    Left err -> do
                        putStrLn $ "FAIL: VectorLowering C compile error: " ++ err
                        return False
    let passed =
            rt70
                && rt32
                && loweredOk
                && foldOk
                && validOk
                && rejectOk
                && extRegsOk
                && extOpsOk
                && extValidOk
                && cCompileOk
    when (not passed)
        $ putStrLn
        $ "FAIL: VectorLowering rt70="
            ++ show rt70
            ++ " rt32="
            ++ show rt32
            ++ " loweredOk="
            ++ show loweredOk
            ++ " foldOk="
            ++ show foldOk
            ++ " validOk="
            ++ show validOk
            ++ " rejectOk="
            ++ show rejectOk
            ++ " extRegsOk="
            ++ show extRegsOk
            ++ " extOpsOk="
            ++ show extOpsOk
            ++ " extValidOk="
            ++ show extValidOk
            ++ " cCompileOk="
            ++ show cCompileOk
            ++ " errs="
            ++ show (validateLoweredDesign ld ++ validateLoweredDesign ld2)
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "Whole-Design Unboxed Vector Lowering & Validation"
    return passed

-- | Test direct ByteString/Array unboxing roundtrip, constant-size
-- 'InitArrayDynamic' -> 'VecSplatElem' lowering, and pure-subprogram
-- monomorphization on constant integer arguments in both VM and C backends.
testVecSplatAndMonomorph :: IO Bool
testVecSplatAndMonomorph = do
    let rtLayout = emptyVecLayout{vlTotalWords = 8}
        bitIn = VBitVector (BS.pack (take 64 (cycle [0, 1, 1, 0, 1])))
        logicIn = VLogicVector (BS.pack (take 24 (cycle [0 .. 8])))
        arrIn = VArray [VLogic L_1, VLogic L_0, VLogic L_X, VLogic L_1]
    rtPool <- newMemoryPoolWithVecs (0, 7) rtLayout
    writeMemPool rtPool 0 bitIn
    vecUnboxIO rtPool VecBit 64 0 0
    vecBoxIO rtPool VecBit 64 0 1
    bitOut <- readMemPool rtPool 1
    writeMemPool rtPool 2 logicIn
    vecUnboxIO rtPool VecLogic 24 2 2
    vecBoxIO rtPool VecLogic 24 2 3
    logicOut <- readMemPool rtPool 3
    writeMemPool rtPool 4 arrIn
    vecUnboxIO rtPool VecLogic 4 4 5
    vecBoxIO rtPool VecLogic 4 5 5
    arrOut <- readMemPool rtPool 5
    let roundtripOk =
            bitOut == bitIn
                && logicOut == logicIn
                && arrOut == VLogicVector (BS.pack [3, 2, 1, 3])
        repSub =
            Subprogram
                (SubprogId 0)
                "rep_fn"
                ( listArray
                    (0, 4)
                    [ LoadConst (VInt 0) (-3)
                    , BinOp OpSubInt (-2) (-3) (-4)
                    , InitArrayDynamic (-5) (-4) (-1)
                    , Move (-5) (-6)
                    , Return
                    ]
                )
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                2
                [ParamInfo ParamIn False, ParamInfo ParamIn False]
                6
                (-6)
                1
                "function rep_fn"
                "rep_fn"
                (IM.fromList [(-1, TyLogic), (-2, TyInt)])
                IM.empty
        exp32 = VLogicVector (BS.replicate 32 3)
        exp4 = VLogicVector (BS.replicate 4 2)
        procInsts0 =
            [ LoadConst (VLogic L_1) 1
            , LoadConst (VInt 32) 2
            , Call (UserSubprog (SubprogId 0) "rep_fn") [1, 2] 10
            , LoadConst (VLogic L_0) 3
            , LoadConst (VInt 4) 4
            , Call (UserSubprog (SubprogId 0) "rep_fn") [3, 4] 11
            , LoadConst exp32 14
            , LoadConst exp4 15
            , BinOp OpEqLogicVec 10 14 16
            , BinOp OpEqLogicVec 11 15 17
            , BinOp OpAnd 16 17 18
            , Assert 18 (Left "vec_splat_mismatch") 2
            , ScheduleAssign 10 12 0
            , ScheduleAssign 11 13 0
            , Report (Left "SPLAT_MONO_PASS") 0
            , Wait [] Nothing
            ]
        pMain =
            Process
                0
                ["top", "splat_p"]
                ProcRunning
                0
                (listArray (0, length procInsts0 - 1) procInsts0)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
        cfg = defaultLowerConfig{lcMaxUnboxedVecWidth = 1024}
        ld =
            buildLoweredDesignFromParts
                cfg
                24
                [pMain]
                (Map.singleton "rep_fn" repSub)
                IM.empty
                IM.empty
                []
                emptyLoweredAMS
        subs = Map.elems (psaAllUnique (ldPureSubprograms ld))
        clones = filter (\s -> "__spec_" `isInfixOf` show (lsubRenderedName s)) subs
        splatWidths =
            [ w
            | s <- clones
            , VecSplatElem VecLogic w _ _ <- elems (lsubInsts s)
            ]
        hasBoxOnClone =
            any
                ( \s ->
                    any
                        (\case BoxVec{} -> True; UnboxVec{} -> True; _ -> False)
                        (elems (lsubInsts s))
                )
                clones
        vlRegsMap = vlRegs (ldVecLayout ld)
        structureOk =
            length clones == 2
                && 32 `elem` splatWidths
                && 4 `elem` splatWidths
                && not hasBoxOnClone
                && IM.member 10 vlRegsMap
                && IM.member 11 vlRegsMap
                && IM.member 12 vlRegsMap
                && IM.member 13 vlRegsMap
                && null (validateLoweredDesign ld)
    mem <- newMemoryPoolWithVecs (0, ldTotalMemSize ld - 1) (ldVecLayout ld)
    mapM_ (uncurry (writeMemPool mem)) (ldInitValues ld)
    initMemoryPoolVecs mem (ldInitVecValues ld)
    st0 <- compileSimStateFromLowered ld
    _ <- runSimulation mem 100 st0
    vmS12 <- readMemPool mem 12
    vmS13 <- readMemPool mem 13
    let vmOk = vmS12 == exp32 && vmS13 == exp4
    mCc <- findCCompiler Nothing
    cOk <- case mCc of
        Left _ -> return True
        Right ccPath -> case emitCDesign defaultCConfig ld of
            Left err -> do
                putStrLn $ "FAIL: VecSplat C emit error: " ++ err
                return False
            Right cSrc -> do
                tmpBase <- getTemporaryDirectory
                let workDir = tmpBase ++ "/zeno-ctest-splat-mono"
                bracket
                    (createDirectoryIfMissing True workDir >> pure workDir)
                    removePathForcibly
                    $ \dir -> do
                        let cPath = dir ++ "/splat.c"
                            exePath = dir ++ "/splat_sim"
                            sanPath = dir ++ "/splat_san"
                        TLIO.writeFile cPath cSrc
                        cres <- compileCFile ccPath 2 cPath exePath
                        case cres of
                            Left err -> do
                                putStrLn $ "FAIL: VecSplat C compile (-O2 -Werror): " ++ err
                                return False
                            Right () -> do
                                (ec, out, errOut) <-
                                    readProcessWithExitCode exePath ["--stop-time", "100fs"] ""
                                let o2Ok =
                                        ec == ExitSuccess
                                            && ("NOTE: SPLAT_MONO_PASS" `isInfixOf` out)
                                when (not o2Ok)
                                    $ putStrLn
                                    $ "FAIL: VecSplat -O2 run: ec="
                                        ++ show ec
                                        ++ " out="
                                        ++ out
                                        ++ " err="
                                        ++ errOut
                                let sanArgs =
                                        [ "-O1"
                                        , "-g"
                                        , "-fno-omit-frame-pointer"
                                        , "-fsanitize=address,undefined"
                                        , "-std=c99"
                                        , "-Wall"
                                        , "-Wextra"
                                        , "-Werror"
                                        , cPath
                                        , "-o"
                                        , sanPath
                                        , "-lm"
                                        ]
                                (secComp, _, sErrComp) <- readProcessWithExitCode ccPath sanArgs ""
                                sanOk <-
                                    if secComp == ExitSuccess
                                        then do
                                            (secRun, sout, serrRun) <-
                                                readProcessWithExitCode
                                                    sanPath
                                                    ["--stop-time", "100fs"]
                                                    ""
                                            let ok =
                                                    secRun == ExitSuccess
                                                        && ( "NOTE: SPLAT_MONO_PASS"
                                                                `isInfixOf` sout
                                                           )
                                            when (not ok)
                                                $ putStrLn
                                                $ "FAIL: VecSplat ASan+UBSan run: "
                                                    ++ sout
                                                    ++ serrRun
                                            return ok
                                        else do
                                            putStrLn $
                                                "FAIL: VecSplat ASan+UBSan compile: " ++ sErrComp
                                            return False
                                return (o2Ok && sanOk)
    let passed = roundtripOk && structureOk && vmOk && cOk
    when (not passed)
        $ putStrLn
        $ "FAIL: VecSplatAndMonomorph roundtripOk="
            ++ show roundtripOk
            ++ " structureOk="
            ++ show structureOk
            ++ " splatWidths="
            ++ show splatWidths
            ++ " clones="
            ++ show (length clones)
            ++ " hasBoxOnClone="
            ++ show hasBoxOnClone
            ++ " vmOk="
            ++ show vmOk
            ++ " cOk="
            ++ show cOk
            ++ " errs="
            ++ show (validateLoweredDesign ld)
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "VecSplatElem & Pure Subprogram Constant Monomorphization"
    return passed

-- | Verify Layer B1 record field unboxing: 'CopyMem' on mixed scalar+vector
-- flat records expands selectively so vector fields lower cleanly, and
-- 'LoadRecordField' from boxed records unboxes into vector ops without
-- poisoning downstream consumers or FST tracing.
testRecordFieldVecUnboxing :: IO Bool
testRecordFieldVecUnboxing = do
    let vecA = VLogicVector (BS.pack [3, 2, 3, 2, 3, 2, 3, 2])
        vecB = VLogicVector (BS.pack [3, 3, 3, 3, 2, 2, 2, 2])
        vecC = VLogicVector (BS.pack [3, 2, 2, 3, 3, 2, 2, 3])
        boxedRec = VRecordVal (IM.fromList [(0, VInt 7), (1, vecC)])
        -- Expected: (vecA & vecB) ^ vecC = [3,2,3,2,2,2,2,2] ^ [3,2,2,3,3,2,2,3] = [2,2,3,3,3,2,2,3]
        expVec = VLogicVector (BS.pack [2, 2, 3, 3, 3, 2, 2, 3])
        logicTrace = TraceEnum (map TraceEnumChar "UX01ZWLH-")
        vec8Trace = TraceArray True logicTrace 8 Nothing
        recTrace =
            TraceRecord
                [ TraceRecordField "tag" 0 TraceInteger
                , TraceRecordField "v0" 1 vec8Trace
                , TraceRecordField "v1" 2 vec8Trace
                ]
        pInsts =
            [ LoadConst (VInt 42) 0
            , LoadConst vecA 1
            , LoadConst vecB 2
            , CopyMem 0 3 3
            , BinOp OpAndLogicVec 4 5 6
            , LoadConst boxedRec 7
            , LoadRecordField 7 1 8
            , BinOp OpXorLogicVec 6 8 9
            , BinOp OpEqLogicVec 9 10 11
            , Assert 11 (Left "rec_b1_mismatch") 2
            , Report (Left "REC_B1_PASS") 0
            , Wait [] Nothing
            ]
        p =
            Process
                0
                ["rec_b1"]
                ProcRunning
                0
                (listArray (0, length pInsts - 1) pInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                (IM.fromList [(0, TyInt), (3, TyInt), (7, TyGeneric)])
                IM.empty
        initVecProc =
            Process
                0
                ["initialization"]
                ProcRunning
                0
                (listArray (0, 1) [LoadConst expVec 10, Wait [] Nothing])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
        traces = [TraceSignal ["top", "rec"] 3 recTrace "rec_t" 3]
        ld =
            buildLoweredDesignFromParts
                defaultLowerConfig
                14
                [initVecProc, p]
                Map.empty
                IM.empty
                IM.empty
                traces
                emptyLoweredAMS
        vlRegsMap = vlRegs (ldVecLayout ld)
        structureOk =
            null (validateLoweredDesign ld)
                && IM.member 1 vlRegsMap
                && IM.member 2 vlRegsMap
                && IM.member 4 vlRegsMap
                && IM.member 5 vlRegsMap
                && IM.member 6 vlRegsMap
                && IM.member 8 vlRegsMap
                && IM.member 9 vlRegsMap
                && not (IM.member 0 vlRegsMap)
                && not (IM.member 3 vlRegsMap)
                && not (IM.member 7 vlRegsMap)
    mem <- newMemoryPoolWithVecs (0, ldTotalMemSize ld - 1) (ldVecLayout ld)
    mapM_ (uncurry (writeMemPool mem)) (ldInitValues ld)
    initMemoryPoolVecs mem (ldInitVecValues ld)
    st0 <- compileSimStateFromLowered ld
    _ <- runSimulation mem 100 st0
    vmS9 <- readMemPool mem 9
    let vmOk = vmS9 == expVec
    mCc <- findCCompiler Nothing
    cOk <- case mCc of
        Left _ -> return True
        Right ccPath -> do
            tmpBase <- getTemporaryDirectory
            let workDir = tmpBase ++ "/zeno-ctest-rec-b1"
            bracket
                (createDirectoryIfMissing True workDir >> pure workDir)
                removePathForcibly
                $ \dir -> do
                    let cPath = dir ++ "/rec_b1.c"
                        exePath = dir ++ "/rec_b1_sim"
                        sanPath = dir ++ "/rec_b1_san"
                        fstPath = dir ++ "/wave.fst"
                        cCfg =
                            defaultCConfig
                                { ccTraceConfig = TraceAll
                                , ccWaveFile = fstPath
                                }
                    case emitCDesign cCfg ld of
                        Left err -> do
                            putStrLn $ "FAIL: RecordFieldVecUnboxing C emit error: " ++ err
                            return False
                        Right cSrc -> do
                            TLIO.writeFile cPath cSrc
                            cres <- compileCFile ccPath 2 cPath exePath
                            case cres of
                                Left err -> do
                                    putStrLn $ "FAIL: RecordFieldVecUnboxing C compile: " ++ err
                                    return False
                                Right () -> do
                                    (ec, out, errOut) <-
                                        readProcessWithExitCode exePath ["--stop-time", "100fs"] ""
                                    let o2Ok =
                                            ec == ExitSuccess
                                                && ("NOTE: REC_B1_PASS" `isInfixOf` out)
                                    when (not o2Ok)
                                        $ putStrLn
                                        $ "FAIL: RecordFieldVecUnboxing -O2 run: ec="
                                            ++ show ec
                                            ++ " out="
                                            ++ out
                                            ++ " err="
                                            ++ errOut
                                    mFst2Vcd <- findExecutable "fst2vcd"
                                    fstOk <- case mFst2Vcd of
                                        Nothing -> return True
                                        Just vcdTool -> do
                                            (fec, _, fErr) <-
                                                readProcessWithExitCode vcdTool [fstPath] ""
                                            when (fec /= ExitSuccess)
                                                $ putStrLn
                                                $ "FAIL: RecordFieldVecUnboxing fst2vcd: " ++ fErr
                                            return (fec == ExitSuccess)
                                    let sanArgs =
                                            [ "-O1"
                                            , "-g"
                                            , "-fno-omit-frame-pointer"
                                            , "-fsanitize=address,undefined"
                                            , "-std=c99"
                                            , "-Wall"
                                            , "-Wextra"
                                            , "-Werror"
                                            , cPath
                                            , "-o"
                                            , sanPath
                                            , "-lm"
                                            ]
                                    (secComp, _, sErrComp) <-
                                        readProcessWithExitCode ccPath sanArgs ""
                                    sanOk <-
                                        if secComp == ExitSuccess
                                            then do
                                                (secRun, sout, serrRun) <-
                                                    readProcessWithExitCode
                                                        sanPath
                                                        ["--stop-time", "100fs"]
                                                        ""
                                                let ok =
                                                        secRun == ExitSuccess
                                                            && ( "NOTE: REC_B1_PASS"
                                                                    `isInfixOf` sout
                                                               )
                                                when (not ok)
                                                    $ putStrLn
                                                    $ "FAIL: RecordFieldVecUnboxing ASan+UBSan run: "
                                                        ++ sout
                                                        ++ serrRun
                                                return ok
                                            else do
                                                putStrLn $
                                                    "FAIL: RecordFieldVecUnboxing ASan+UBSan compile: "
                                                        ++ sErrComp
                                                return False
                                    return (o2Ok && fstOk && sanOk)
    let passed = structureOk && vmOk && cOk
    when (not passed)
        $ putStrLn
        $ "FAIL: RecordFieldVecUnboxing structureOk="
            ++ show structureOk
            ++ " vmOk="
            ++ show vmOk
            ++ " cOk="
            ++ show cOk
            ++ " errs="
            ++ show (validateLoweredDesign ld)
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "Layer B1 Record CopyMem & LoadRecordField Vector Unboxing"
    return passed

-- | Layer B2 test: unboxed 1D fixed arrays of fixed-width vectors across
-- VM + C (-O2 + ASan/UBSan + FST/fst2vcd), covering multi-element delta updates,
-- scalar/slice array updates, dynamic & OOB element indexing, CombDAG targets,
-- and timed element scheduling.
testVecArrayUnboxing :: IO Bool
testVecArrayUnboxing = do
    let bsZero = BS.pack [2, 2, 2, 2, 2, 2, 2, 2]
        bsA5 = BS.pack [3, 2, 3, 2, 2, 3, 2, 3]
        bsNibble = BS.pack [3, 3, 2, 2]
        bs0C = BS.pack [2, 2, 2, 2, 3, 3, 2, 2]
        bs80 = BS.pack [3, 2, 2, 2, 2, 2, 2, 2]
        bs5A = BS.pack [2, 3, 2, 3, 3, 2, 3, 2]
        bsFF = BS.pack [3, 3, 3, 3, 3, 3, 3, 3]
        bsAD = BS.pack [3, 2, 3, 2, 3, 3, 2, 3]
        bs52 = BS.pack [2, 3, 2, 3, 2, 2, 3, 2]
        vZero = VLogicVector bsZero
        vA5 = VLogicVector bsA5
        vNibble = VLogicVector bsNibble
        v0C = VLogicVector bs0C
        v80 = VLogicVector bs80
        v5A = VLogicVector bs5A
        vFF = VLogicVector bsFF
        vAD = VLogicVector bsAD
        v52 = VLogicVector bs52
        logicTrace = TraceEnum (map TraceEnumChar "UX01ZWLH-")
        vec8Trace = TraceArray True logicTrace 8 Nothing
        arr4Trace = TraceArray True vec8Trace 4 Nothing
        initInsts =
            [ LoadConst (VInt 4) 10
            , LoadConst (VInt 0) 11
            , LoadConst (VInt 1) 12
            , LoadConst (VInt 2) 13
            , LoadConst (VInt 3) 14
            , LoadConst (VInt 5) 15
            , LoadConst (VInt (-1)) 16
            , LoadConst (VInt 7) 17
            , LoadConst (VLogic L_1) 18
            , LoadConst vA5 19
            , LoadConst vNibble 20
            , LoadConst v5A 21
            , LoadConst vFF 22
            , LoadConst v0C 23
            , LoadConst v80 24
            , LoadConst vAD 25
            , LoadConst v52 26
            , InitArray 0 10 vZero
            , InitArray 1 10 vZero
            , InitArray 2 10 vZero
            , LoadConst vZero 3
            , Wait [] Nothing
            ]
        writeInsts =
            [ ScheduleArrayAssign 19 11 0 0
            , ScheduleArraySliceAssign 20 12 14 11 17 True True 0 0
            , ScheduleArraySliceAssign 18 13 17 17 17 True True 0 0
            , ScheduleArrayAssign 21 14 0 10000
            , StoreArray 2 12 11 False 19
            , LoadArray 2 12 11 False 30
            , LoadArray 2 15 11 False 31
            , LoadArray 2 16 11 False 32
            , BinOp OpEqLogicVec 30 19 33
            , Assert 33 (Left "vec_arr_var_mismatch") 2
            , Wait [] Nothing
            ]
        comb1Insts =
            [ LoadArray 0 11 11 False 34
            , LoadArray 0 12 11 False 35
            , BinOp OpOrLogicVec 34 35 36
            , ScheduleArrayAssign 36 11 1 0
            , Wait [0] Nothing
            ]
        comb2Insts =
            [ LoadArray 1 11 11 False 37
            , BinOp OpXorLogicVec 37 22 38
            , ScheduleAssign 38 3 0
            , Wait [1] Nothing
            ]
        checkInsts =
            [ Wait [] (Just 15000)
            , LoadArray 0 11 11 False 39
            , BinOp OpEqLogicVec 39 19 40
            , Assert 40 (Left "sig_arr0_mismatch") 2
            , LoadArray 0 12 11 False 41
            , BinOp OpEqLogicVec 41 23 42
            , Assert 42 (Left "sig_arr1_mismatch") 2
            , LoadArray 0 13 11 False 43
            , BinOp OpEqLogicVec 43 24 44
            , Assert 44 (Left "sig_arr2_mismatch") 2
            , LoadArray 0 14 11 False 45
            , BinOp OpEqLogicVec 45 21 46
            , Assert 46 (Left "sig_arr3_mismatch") 2
            , LoadArray 1 11 11 False 47
            , BinOp OpEqLogicVec 47 25 48
            , Assert 48 (Left "comb_arr0_mismatch") 2
            , BinOp OpEqLogicVec 3 26 49
            , Assert 49 (Left "comb_out_mismatch") 2
            , Report (Left "VEC_ARRAY_B2_PASS") 0
            , Wait [] Nothing
            ]
        mkProc pid nm ins =
            Process
                pid
                [nm]
                ProcRunning
                0
                (listArray (0, length ins - 1) ins)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
        initVecProc = mkProc 0 "initialization" initInsts
        pWrite = mkProc 1 "p_write" writeInsts
        pComb1 = mkProc 2 "p_comb1" comb1Insts
        pComb2 = mkProc 3 "p_comb2" comb2Insts
        pCheck = mkProc 4 "p_check" checkInsts
        traces = [TraceSignal ["top", "sig_arr"] 0 arr4Trace "arr4_t" 4]
        ld =
            buildLoweredDesignFromParts
                defaultLowerConfig
                50
                [initVecProc, pWrite, pComb1, pComb2, pCheck]
                Map.empty
                IM.empty
                IM.empty
                traces
                emptyLoweredAMS
        vlArrs = vlVecArrays (ldVecLayout ld)
        vlRegsMap = vlRegs (ldVecLayout ld)
        allIns =
            maybe [] (elems . lpInsts) (ldInitProcess ld)
                ++ concatMap (elems . lpInsts) (ldProcesses ld)
                ++ concatMap lcnInstrs (elems (lcdNodes (ldCombDAG ld)))
        hasBoxUnbox = any (\case BoxVec{} -> True; UnboxVec{} -> True; _ -> False) allIns
        structureOk =
            null (validateLoweredDesign ld)
                && IM.member 0 vlArrs
                && IM.member 1 vlArrs
                && IM.member 2 vlArrs
                && IM.member 3 vlRegsMap
                && not hasBoxUnbox
    mem <- newMemoryPoolWithVecs (0, ldTotalMemSize ld - 1) (ldVecLayout ld)
    mapM_ (uncurry (writeMemPool mem)) (ldInitValues ld)
    initMemoryPoolVecs mem (ldInitVecValues ld)
    st0 <- compileSimStateFromLowered ld
    _ <- runSimulation mem 20000 st0
    vmS0 <- readMemPool mem 0
    vmS1 <- readMemPool mem 1
    vmS3 <- readMemPool mem 3
    let vmOk =
            vmS0 == VArray [vA5, v0C, v80, v5A]
                && vmS1 == VArray [vAD, vZero, vZero, vZero]
                && vmS3 == v52
    mCc <- findCCompiler Nothing
    cOk <- case mCc of
        Left _ -> return True
        Right ccPath -> do
            tmpBase <- getTemporaryDirectory
            let workDir = tmpBase ++ "/zeno-ctest-vec-arr-b2"
            bracket
                (createDirectoryIfMissing True workDir >> pure workDir)
                removePathForcibly
                $ \dir -> do
                    let cPath = dir ++ "/vec_arr_b2.c"
                        exePath = dir ++ "/vec_arr_b2_sim"
                        sanPath = dir ++ "/vec_arr_b2_san"
                        fstPath = dir ++ "/wave.fst"
                        cCfg =
                            defaultCConfig
                                { ccTraceConfig = TraceAll
                                , ccWaveFile = fstPath
                                }
                    case emitCDesign cCfg ld of
                        Left err -> do
                            putStrLn $ "FAIL: VecArrayUnboxing C emit error: " ++ err
                            return False
                        Right cSrc -> do
                            TLIO.writeFile cPath cSrc
                            cres <- compileCFile ccPath 2 cPath exePath
                            case cres of
                                Left err -> do
                                    putStrLn $ "FAIL: VecArrayUnboxing C compile: " ++ err
                                    return False
                                Right () -> do
                                    (ec, out, errOut) <-
                                        readProcessWithExitCode exePath ["--stop-time", "20ns"] ""
                                    let o2Ok =
                                            ec == ExitSuccess
                                                && ("NOTE: VEC_ARRAY_B2_PASS" `isInfixOf` out)
                                    when (not o2Ok)
                                        $ putStrLn
                                        $ "FAIL: VecArrayUnboxing -O2 run: ec="
                                            ++ show ec
                                            ++ " out="
                                            ++ out
                                            ++ " err="
                                            ++ errOut
                                    mFst2Vcd <- findExecutable "fst2vcd"
                                    fstOk <- case mFst2Vcd of
                                        Nothing -> return True
                                        Just vcdTool -> do
                                            (fec, _, fErr) <-
                                                readProcessWithExitCode vcdTool [fstPath] ""
                                            when (fec /= ExitSuccess)
                                                $ putStrLn
                                                $ "FAIL: VecArrayUnboxing fst2vcd: " ++ fErr
                                            return (fec == ExitSuccess)
                                    let sanArgs =
                                            [ "-O1"
                                            , "-g"
                                            , "-fno-omit-frame-pointer"
                                            , "-fsanitize=address,undefined"
                                            , "-std=c99"
                                            , "-Wall"
                                            , "-Wextra"
                                            , "-Werror"
                                            , cPath
                                            , "-o"
                                            , sanPath
                                            , "-lm"
                                            ]
                                    (secComp, _, sErrComp) <-
                                        readProcessWithExitCode ccPath sanArgs ""
                                    sanOk <-
                                        if secComp == ExitSuccess
                                            then do
                                                (secRun, sout, serrRun) <-
                                                    readProcessWithExitCode
                                                        sanPath
                                                        ["--stop-time", "20ns"]
                                                        ""
                                                let ok =
                                                        secRun == ExitSuccess
                                                            && ( "NOTE: VEC_ARRAY_B2_PASS"
                                                                    `isInfixOf` sout
                                                               )
                                                when (not ok)
                                                    $ putStrLn
                                                    $ "FAIL: VecArrayUnboxing ASan+UBSan run: "
                                                        ++ sout
                                                        ++ serrRun
                                                return ok
                                            else do
                                                putStrLn $
                                                    "FAIL: VecArrayUnboxing ASan+UBSan compile: "
                                                        ++ sErrComp
                                                return False
                                    return (o2Ok && fstOk && sanOk)
    let passed = structureOk && vmOk && cOk
    when (not passed)
        $ putStrLn
        $ "FAIL: VecArrayUnboxing structureOk="
            ++ show structureOk
            ++ " vmOk="
            ++ show vmOk
            ++ " cOk="
            ++ show cOk
            ++ " errs="
            ++ show (validateLoweredDesign ld)
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "Layer B2 Vector Array Unboxing"
    return passed

-- | End-to-end C backend test for VHPIDIRECT foreign subprograms,
-- covering signal default initialization, string fat pointers, integer and
-- std_ulogic scalars, and unboxed std_ulogic_vector in/out/inout parameters
-- under both -O2 and ASan+UBSan.
testCVhpiDirect :: IO Bool
testCVhpiDirect = do
    let vhdlSrc =
            T.unlines
                [ "library ieee;"
                , "use ieee.std_logic_1164.all;"
                , ""
                , "entity vhpi_tb is"
                , "end entity;"
                , ""
                , "architecture beh of vhpi_tb is"
                , "  function c_init_val return integer;"
                , "  attribute foreign of c_init_val : function is \"VHPIDIRECT c_init_val\";"
                , ""
                , "  function c_add_int(a : integer; b : integer) return integer;"
                , "  attribute foreign of c_add_int : function is \"VHPIDIRECT c_add_int\";"
                , ""
                , "  procedure c_inc_out(a : in integer; b : out integer; c : inout integer);"
                , "  attribute foreign of c_inc_out : procedure is \"VHPIDIRECT c_inc_out\";"
                , ""
                , "  procedure c_check_str(s : in string; ok : out integer);"
                , "  attribute foreign of c_check_str : procedure is \"VHPIDIRECT c_check_str\";"
                , ""
                , "  procedure c_toggle_bit(x : in std_ulogic; y : out std_ulogic);"
                , "  attribute foreign of c_toggle_bit : procedure is \"VHPIDIRECT c_toggle_bit\";"
                , ""
                , "  procedure c_xor_vec("
                , "    a : in std_ulogic_vector(7 downto 0);"
                , "    b : inout std_ulogic_vector(7 downto 0);"
                , "    c : out std_ulogic_vector(7 downto 0)"
                , "  );"
                , "  attribute foreign of c_xor_vec : procedure is \"VHPIDIRECT c_xor_vec\";"
                , ""
                , "  signal init_sig : integer := c_init_val;"
                , "  signal va : std_ulogic_vector(7 downto 0) := x\"A5\";"
                , "  signal vb : std_ulogic_vector(7 downto 0) := x\"3C\";"
                , "  signal vc : std_ulogic_vector(7 downto 0) := (others => '0');"
                , "begin"
                , "  process"
                , "    variable sum_v : integer := 0;"
                , "    variable out_v : integer := 0;"
                , "    variable io_v  : integer := 7;"
                , "    variable ok_v  : integer := 0;"
                , "    variable bit_v : std_ulogic := '0';"
                , "    variable loc_b : std_ulogic_vector(7 downto 0) := x\"3C\";"
                , "    variable loc_c : std_ulogic_vector(7 downto 0) := (others => '0');"
                , "  begin"
                , "    wait for 10 ns;"
                , "    assert init_sig = 42 report \"init_sig mismatch\" severity failure;"
                , "    sum_v := c_add_int(15, 27);"
                , "    assert sum_v = 42 report \"c_add_int mismatch\" severity failure;"
                , "    c_inc_out(30, out_v, io_v);"
                , "    assert out_v = 40 and io_v = 8 report \"c_inc_out mismatch\" severity failure;"
                , "    c_check_str(\"hello\", ok_v);"
                , "    assert ok_v = 1 report \"c_check_str mismatch\" severity failure;"
                , "    c_toggle_bit('1', bit_v);"
                , "    assert bit_v = '0' report \"c_toggle_bit mismatch\" severity failure;"
                , "    c_xor_vec(va, loc_b, loc_c);"
                , "    assert loc_b = x\"C3\" and loc_c = x\"99\" report \"c_xor_vec local mismatch\" severity failure;"
                , "    vb <= loc_b;"
                , "    vc <= loc_c;"
                , "    wait for 5 ns;"
                , "    assert vb = x\"C3\" and vc = x\"99\" report \"c_xor_vec signal mismatch\" severity failure;"
                , "    report \"VHPI_DIRECT_PASS\" severity note;"
                , "    wait;"
                , "  end process;"
                , "end architecture;"
                ]
        vhpiCSrc =
            unlines
                [ "#include <stdint.h>"
                , "#include <string.h>"
                , ""
                , "typedef struct {"
                , "  int32_t left;"
                , "  int32_t right;"
                , "  char dir;"
                , "  uint32_t len;"
                , "} test_vhpi_bounds;"
                , ""
                , "typedef struct {"
                , "  char *base;"
                , "  test_vhpi_bounds *bounds;"
                , "} test_vhpi_fat_ptr;"
                , ""
                , "int32_t c_init_val(void) { return 42; }"
                , ""
                , "int32_t c_add_int(int32_t a, int32_t b) { return a + b; }"
                , ""
                , "void c_inc_out(int32_t a, int32_t *b, int32_t *c) {"
                , "  *b = a + 10;"
                , "  *c = *c + 1;"
                , "}"
                , ""
                , "void c_check_str(test_vhpi_fat_ptr *s, int32_t *ok) {"
                , "  if (s && s->bounds && s->base && s->bounds->len == 5U && memcmp(s->base, \"hello\", 5) == 0) {"
                , "    *ok = 1;"
                , "  } else {"
                , "    *ok = 0;"
                , "  }"
                , "}"
                , ""
                , "void c_toggle_bit(uint8_t x, uint8_t *y) {"
                , "  *y = (x == 3U) ? 2U : 3U;"
                , "}"
                , ""
                , "void c_xor_vec(uint8_t *a, uint8_t *b, uint8_t *c) {"
                , "  for (int i = 0; i < 8; i++) {"
                , "    uint8_t ba = (a[i] == 3U) ? 1U : 0U;"
                , "    uint8_t bb = (b[i] == 3U) ? 1U : 0U;"
                , "    c[i] = (ba ^ bb) ? 3U : 2U;"
                , "    b[i] = bb ? 2U : 3U;"
                , "  }"
                , "}"
                ]
    case tokenize vhdlSrc of
        Left err -> do
            putStrLn $ "FAIL: VHPIDIRECT LexError: " ++ show err
            return False
        Right toks -> case parseDesignFile toks of
            Left err -> do
                putStrLn $ "FAIL: VHPIDIRECT ParseError: " ++ show err
                return False
            Right rawAst -> do
                let decAst@(AST.DesignFile decoratedUnits) = decorateDesignFile rawAst
                    unitInputs = [("<vhpi_ctest>", vhdlSrc, u) | u <- decoratedUnits]
                case analyzeDecoratedUnits unitInputs defaultSymbolTable of
                    Left (_, _, err) -> do
                        putStrLn $ "FAIL: VHPIDIRECT AnalyzeError: " ++ show err
                        return False
                    Right (_st, resMap) -> do
                        let ed =
                                elaborateDesignWithMap
                                    True
                                    TraceNone
                                    (Just "vhpi_tb")
                                    decAst
                                    resMap
                                    Map.empty
                        ld <- buildLoweredDesignIO ed
                        case emitCDesign defaultCConfig ld of
                            Left err -> do
                                putStrLn $ "FAIL: VHPIDIRECT EmitError: " ++ err
                                return False
                            Right cSrc -> do
                                mCc <- findCCompiler Nothing
                                case mCc of
                                    Left err -> do
                                        putStrLn $ "FAIL: VHPIDIRECT CC Lookup: " ++ err
                                        return False
                                    Right ccPath -> do
                                        tmpBase <- getTemporaryDirectory
                                        let workDir = tmpBase ++ "/zeno-ctest-vhpi"
                                        passed <-
                                            bracket
                                                ( createDirectoryIfMissing True workDir
                                                    >> pure workDir
                                                )
                                                removePathForcibly
                                                $ \dir -> do
                                                    let cPath = dir ++ "/design.c"
                                                        vhpiPath = dir ++ "/vhpi_helper.c"
                                                        exePath = dir ++ "/sim_vhpi"
                                                        sanPath = dir ++ "/sim_vhpi_san"
                                                    TLIO.writeFile cPath cSrc
                                                    writeFile vhpiPath vhpiCSrc
                                                    let vhpiCfg =
                                                            defaultCConfig{ccVhpiFiles = [vhpiPath]}
                                                    compRes <-
                                                        runCBackend
                                                            vhpiCfg
                                                            (Just exePath)
                                                            50000000
                                                            ld
                                                    o2Ok <- case compRes of
                                                        Left err -> do
                                                            putStrLn $
                                                                "FAIL: VHPIDIRECT -O2 Compile: "
                                                                    ++ err
                                                            return False
                                                        Right () -> do
                                                            (ec, out, errOut) <-
                                                                readProcessWithExitCode
                                                                    exePath
                                                                    ["--stop-time", "50ns"]
                                                                    ""
                                                            let ok =
                                                                    ec == ExitSuccess
                                                                        && ( "NOTE: VHPI_DIRECT_PASS"
                                                                                `isInfixOf` out
                                                                           )
                                                            when (not ok)
                                                                $ putStrLn
                                                                $ "FAIL: VHPIDIRECT -O2 Run: ec="
                                                                    ++ show ec
                                                                    ++ " out="
                                                                    ++ out
                                                                    ++ " err="
                                                                    ++ errOut
                                                            return ok
                                                    let sanArgs =
                                                            [ "-O1"
                                                            , "-g"
                                                            , "-fno-omit-frame-pointer"
                                                            , "-fsanitize=address,undefined"
                                                            , "-std=c99"
                                                            , cPath
                                                            , vhpiPath
                                                            , "-o"
                                                            , sanPath
                                                            , "-lm"
                                                            ]
                                                    (ecC, _, errC) <-
                                                        readProcessWithExitCode ccPath sanArgs ""
                                                    sanOk <- case ecC of
                                                        ExitFailure _ -> do
                                                            putStrLn $
                                                                "FAIL: VHPIDIRECT ASan+UBSan Compile: "
                                                                    ++ errC
                                                            return False
                                                        ExitSuccess -> do
                                                            (ecR, outR, errR) <-
                                                                readProcessWithExitCode
                                                                    sanPath
                                                                    ["--stop-time", "50ns"]
                                                                    ""
                                                            let ok =
                                                                    ecR == ExitSuccess
                                                                        && ( "NOTE: VHPI_DIRECT_PASS"
                                                                                `isInfixOf` outR
                                                                           )
                                                            when (not ok)
                                                                $ putStrLn
                                                                $ "FAIL: VHPIDIRECT ASan+UBSan Run: ec="
                                                                    ++ show ecR
                                                                    ++ " out="
                                                                    ++ outR
                                                                    ++ " err="
                                                                    ++ errR
                                                            return ok
                                                    return (o2Ok && sanOk)
                                        putStrLn $
                                            (if passed then "PASS: " else "FAIL: ")
                                                ++ "C Backend VHPIDIRECT Foreign Subprograms (-O2 & ASan+UBSan)"
                                        return passed
