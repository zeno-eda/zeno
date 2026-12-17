{-# LANGUAGE OverloadedStrings #-}

module VMTest where

import Control.Monad (when)
import Data.Array (bounds, elems, listArray, (!))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T

import Zeno.Elaboration.IR
import Zeno.Execution.AMS (initAMSStateFromLowered)
import Zeno.Execution.HostCall (HostCallOp (..), instrHostCall)
import Zeno.Execution.LoweredDesign
import Zeno.Execution.StepCompiler (compileCombSteps, compileSteps)
import Zeno.Execution.Types
import Zeno.Execution.VM

runVMTests :: IO [Bool]
runVMTests = do
    putStrLn "\n=== Running VM Tests ==="
    sequence
        [ testBasicArithmetic
        , testAdvancedArithmetic
        , testLogical
        , testRelational
        , testControlFlow
        , testScheduleAssign
        , testWaitTime
        , testWaitOn
        , testMathRealVM
        , testUniformVM
        , testPhase2CompiledSteps
        , testLoweredDesignInvariants
        , testSignalParamTracking
        ]

testBasicArithmetic :: IO Bool
testBasicArithmetic = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 5) 1
            , LoadConst (VInt 7) 2
            , BinOp OpAdd 1 2 3
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v3 <- readMemPool mem 3

    let passed = v3 == VInt 12
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Basic Arithmetic"
    when (not passed) $ putStrLn $ "  Expected VInt 12, got " ++ show v3
    return passed

testAdvancedArithmetic :: IO Bool
testAdvancedArithmetic = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 20) 1
            , LoadConst (VInt 4) 2
            , BinOp OpSub 1 2 3
            , BinOp OpMul 1 2 4
            , BinOp OpDiv 1 2 5
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v3 <- readMemPool mem 3
    v4 <- readMemPool mem 4
    v5 <- readMemPool mem 5

    let passed = v3 == VInt 16 && v4 == VInt 80 && v5 == VInt 5
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Advanced Arithmetic"
    when (not passed) $ putStrLn $ "  Got " ++ show [v3, v4, v5]
    return passed

testLogical :: IO Bool
testLogical = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 1) 1
            , LoadConst (VInt 0) 2
            , BinOp OpAnd 1 1 3
            , BinOp OpAnd 1 2 4
            , BinOp OpOr 1 2 5
            , BinOp OpOr 2 2 6
            , UnOp OpNot 1 7
            , UnOp OpNot 2 8
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v3 <- readMemPool mem 3
    v4 <- readMemPool mem 4
    v5 <- readMemPool mem 5
    v6 <- readMemPool mem 6
    v7 <- readMemPool mem 7
    v8 <- readMemPool mem 8

    let passed =
            v3 == VInt 1
                && v4 == VInt 0
                && v5 == VInt 1
                && v6 == VInt 0
                && v7 == VInt 0
                && v8 == VInt 1
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Logical"
    when (not passed) $ putStrLn $ "  Got results " ++ show [v3, v4, v5, v6, v7, v8]
    return passed

testRelational :: IO Bool
testRelational = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 5) 1
            , LoadConst (VInt 10) 2
            , BinOp OpEq 1 1 3
            , BinOp OpEq 1 2 4
            , BinOp OpLt 1 2 5
            , BinOp OpGt 1 2 6
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v3 <- readMemPool mem 3
    v4 <- readMemPool mem 4
    v5 <- readMemPool mem 5
    v6 <- readMemPool mem 6

    let passed = v3 == VBool True && v4 == VBool False && v5 == VBool True && v6 == VBool False
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Relational"
    when (not passed) $ putStrLn $ "  Got results " ++ show [v3, v4, v5, v6]
    return passed

testControlFlow :: IO Bool
testControlFlow = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 1) 1
            , JumpIfNot 1 3
            , LoadConst (VInt 100) 2
            , Jump 2
            , LoadConst (VInt 200) 2
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v2 <- readMemPool mem 2

    let passed = v2 == VInt 100
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Control Flow"
    when (not passed) $ putStrLn $ "  Expected VInt 100, got " ++ show v2
    return passed

testScheduleAssign :: IO Bool
testScheduleAssign = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 42) 1
            , ScheduleAssign 1 2 10
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    events <- lookupEventQueue (10, 0) (simEventQueue s')

    let passed = case events of
            Just [EventSignalUpdate 2 (VInt 42)] -> True
            _ -> False
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Schedule Assign"
    when (not passed) $ putStrLn $ "  Events: " ++ show events
    return passed

testWaitTime :: IO Bool
testWaitTime = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ Wait [] (Just 50)
            , LoadConst (VInt 1) 1
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runSimulation mem 100 state
    v1 <- readMemPool mem 1

    let passed = simTime s' == 50 && v1 == VInt 1
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Wait Time"
    when (not passed) $ putStrLn $ "  Time: " ++ show (simTime s') ++ ", v1: " ++ show v1
    return passed

testWaitOn :: IO Bool
testWaitOn = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ Wait [2] Nothing
            , LoadConst (VInt 99) 1
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    -- 1. Run until process hits Wait
    s1 <- runSimulation mem 1 state

    -- 2. Inject event at time 5
    let event = EventSignalUpdate 2 (VInt 1)
    insertEventsEventQueue (5, 0) [event] (simEventQueue s1)

    -- 3. Run until completion
    s3 <- runSimulation mem 100 s1

    v1 <- readMemPool mem 1
    let passed = v1 == VInt 99
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Wait On Signal"
    when (not passed) $ putStrLn $ "  v1: " ++ show v1
    return passed

-- Use a type alias for stop times to avoid large numbers in tests
type TimeUnits = Int

fs, ps, ns :: TimeUnits
fs = 1
ps = 1000
ns = 1000000

testMathRealVM :: IO Bool
testMathRealVM = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VReal 0.0) 1
            , Call "did \"sin\" [real return real]" [1] 2
            , LoadConst (VReal 9.0) 3
            , Call "did \"sqrt\" [real return real]" [3] 4
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    v2 <- readMemPool mem 2
    v4 <- readMemPool mem 4

    let passed = v2 == VReal 0.0 && v4 == VReal 3.0
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Math Real Functions"
    when (not passed) $ putStrLn $ "  Got: sin(0.0) = " ++ show v2 ++ ", sqrt(9.0) = " ++ show v4
    return passed

testUniformVM :: IO Bool
testUniformVM = do
    mem <- newMemoryPool (0, 10)
    let insts =
            [ LoadConst (VInt 12345) 1
            , LoadConst (VInt 67890) 2
            , Call "did \"uniform\"" [1, 2, 3] (-1)
            , Halt
            ]
    let proc =
            Process
                1
                []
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
    state <- initialSimState 10 [proc] Map.empty IM.empty

    s' <- runProcess mem state proc
    s1 <- readMemPool mem 1
    s2 <- readMemPool mem 2
    x <- readMemPool mem 3

    let expectedS1 = VInt 493972830
        expectedS2 = VInt 615096481

    let passed =
            s1 == expectedS1 && s2 == expectedS2 && case x of
                VReal vx -> abs (vx - 0.94359739) < 1e-6
                _ -> False
    putStrLn $ (if passed then "PASS: " else "FAIL: ") ++ "VM Uniform Procedure"
    when (not passed)
        $ putStrLn
        $ "  Got: seed1 = " ++ show s1 ++ ", seed2 = " ++ show s2 ++ ", x = " ++ show x
    return passed

testPhase2CompiledSteps :: IO Bool
testPhase2CompiledSteps = do
    mem <- newMemoryPool (0, 20)
    let combInsts =
            [ LoadConst (VInt 42) 1
            , Image FmtInt 1 2
            , Value FmtInt 2 3
            , LoadConst (VReal 1.5) 4
            , LoadConst (VInt 3) 5
            , LoadConst (VInt (-4)) 6
            , Call (NativeIntrinsic (IntrinFixedPkg (FixedToUFixed [(3, -4, True)]))) [4, 5, 6] 7
            , Halt
            ]
        combArr = listArray (0, length combInsts - 1) combInsts
        combSteps = compileCombSteps IM.empty 1 0 IM.empty combArr
    runCombStep (combSteps ! 0) mem
    v3 <- readMemPool mem 3
    v7 <- readMemPool mem 7

    let stepInsts =
            [ LoadConst (VBool True) 8
            , Assert 8 (Left "should not fail") 2
            , Report (Left "Host boundary note") 0
            , Halt
            ]
        stepArr = listArray (0, length stepInsts - 1) stepInsts
        steps = compileSteps IM.empty 2 IM.empty stepArr
        proc =
            Process
                2
                []
                ProcRunning
                0
                stepArr
                steps
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                []
                0
                0
                Nothing
                IS.empty
                IM.empty
                IM.empty
    st <- initialSimState 20 [proc] Map.empty IM.empty
    st' <- runStep (steps ! 0) mem st proc

    let hostOk =
            instrHostCall (Report (Left "ok") 0) == Just (HostReport (Left "ok") 0)
                && instrHostCall (Call (NativeIntrinsic (IntrinFixedPkg FixedToSlv)) [1] 2)
                    == Nothing
                && instrHostCall (BinOp OpAddInt 1 2 3) == Nothing
        fixedOk = case v7 of
            VArray items -> length items == 8
            _ -> False
    assertFailed <- readSimAssertFailed st'
    let passed = v3 == VInt 42 && fixedOk && not assertFailed && hostOk
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "Compiled FixedPkg, Image/Value, and HostCall Boundary"
    return passed

testLoweredDesignInvariants :: IO Bool
testLoweredDesignInvariants = do
    let pureInsts =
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
                T.empty
                "pure_add"
                IM.empty
                IM.empty

        recInsts =
            [ LoadConst (VInt 0) (-2)
            , BinOp OpLteInt (-1) (-2) (-3)
            , JumpIfNot (-3) 2
            , LoadConst (VInt 1) (-4)
            , Return
            , Call (UserSubprog (SubprogId 1) "rec_fn") [(-1)] (-4)
            , Return
            ]
        recSub =
            Subprogram
                (SubprogId 1)
                "rec_fn"
                (listArray (0, length recInsts - 1) recInsts)
                (listArray (0, -1) [])
                (listArray (0, -1) [])
                1
                [ParamInfo ParamIn False]
                4
                (-4)
                1
                T.empty
                "rec_fn"
                IM.empty
                IM.empty

        subMap = Map.fromList [("pure_add", pureSub), ("rec_fn", recSub)]

        seqInsts =
            [ Wait [1] Nothing
            , LoadConst (VInt 3) 2
            , Call (UserSubprog (SubprogId 1) "rec_fn") [2] 3
            , ScheduleAssign 3 4 0
            , Jump (-4)
            ]
        seqProc =
            Process
                1
                ["top", "seq_p"]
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

        initInsts =
            [ LoadConst (VInt 99) 29
            , Wait [] Nothing
            ]
        initProc =
            Process
                0
                ["initialization"]
                ProcRunning
                0
                (listArray (0, length initInsts - 1) initInsts)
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

        combInsts =
            [ LoadConst (VInt 5) 10
            , BinOp OpAdd 4 10 11
            , ScheduleAssign 11 12 0
            , Wait [4] Nothing
            , Jump (-4)
            ]
        combProc =
            Process
                2
                ["top", "comb_p"]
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
                (IM.singleton 4 TyInt)
                IM.empty

        amsEqus = [Equ 20 21 22]
        loweredAms =
            emptyLoweredAMS
                { lamsActive = True
                , lamsFusedInsts = listArray (0, length amsEqus - 1) amsEqus
                , lamsFusedRegTypes = inferTypes amsEqus
                , lamsUniqueQuants = [20]
                , lamsAlgRegs = [20]
                , lamsEquResRegs = [22]
                , lamsZtfDescs =
                    [ LoweredZtf
                        { lztfSrcReg = 20
                        , lztfDestReg = 21
                        , lztfPeriod = 1000
                        , lztfDelay = 0
                        , lztfNumCoeffs = [1.0]
                        , lztfDenCoeffs = [1.0, -0.5]
                        }
                    ]
                }

        lowered =
            buildLoweredDesignFromParts
                defaultLowerConfig
                32
                [initProc, seqProc, combProc]
                subMap
                IM.empty
                IM.empty
                []
                loweredAms

        isStraightLine inst = case inst of
            Jump{} -> False
            JumpIf{} -> False
            JumpIfNot{} -> False
            Wait{} -> False
            Halt -> False
            Stop -> False
            Return -> False
            _ -> True

        validTermBounds hi term = case term of
            TermWait _ _ r -> r >= 0 && r <= hi
            TermJump t -> t >= 0 && t <= hi
            TermBranch _ t f -> t >= 0 && t <= hi && f >= 0 && f <= hi
            TermHalt -> True
            TermStop -> True
            TermReturn -> True

        validCFG arr =
            let (lo, hi) = bounds arr
                blks = elems arr
             in lo == 0
                    && hi >= 0
                    && map bbId blks == [0 .. hi]
                    && all (all isStraightLine . bbInsts) blks
                    && all (validTermBounds hi . bbTerm) blks

        procsOk = all (validCFG . lpBlocks) (ldProcesses lowered)
        hasReturnBlock sub = any (\b -> bbTerm b == TermReturn) (elems (lsubBlocks sub))
        subsOk =
            not (IM.null (ldSubprogsById lowered))
                && all (validCFG . lsubBlocks) (IM.elems (ldSubprogsById lowered))
                && maybe False hasReturnBlock (IM.lookup 2 (ldSubprogsById lowered))
                && maybe
                    False
                    ( \s ->
                        map pssLocalOffset (lsubParamSpecs s) == [0, 1]
                            && lsubReturnSlot s == Just 2
                    )
                    (IM.lookup 2 (ldSubprogsById lowered))

        dagNodesList = elems (lcdNodes (ldCombDAG lowered))
        combOk =
            not (null dagNodesList)
                && any
                    (any (\i -> case i of BinOp OpAddInt 4 10 11 -> True; _ -> False) . lcnInstrs)
                    dagNodesList
                && all
                    ( \node ->
                        all
                            ( \inst ->
                                all (>= 0) (getUses inst ++ maybe [] (: []) (getDef inst))
                                    && instrHostCall inst == Nothing
                            )
                            (lcnInstrs node)
                    )
                    dagNodesList

        initOk =
            ldInitValues lowered == [(29, VInt 99)]
                && isNothing (ldInitProcess lowered)
                && null (validateLoweredDesign lowered)
                && findSourceRegisterLowered
                    (lowered{ldSymbolRegs = Map.fromList [(["top", "sig_x"], 4)]})
                    "top.sig_x"
                    == Just 4
                && findSourceRegisterLowered
                    (lowered{ldSymbolRegs = Map.fromList [(["top", "sig_x"], 4)]})
                    "sig_x"
                    == Just 4

        psa = ldPureSubprograms lowered
        pureFrameOk =
            ldTotalMemSize lowered > ldStaticMemSize lowered
                && IM.member 2 (psaById psa)
                && not (IM.member 1 (psaById psa))
                && maybe
                    False
                    (\(_, base) -> base >= ldStaticMemSize lowered && base < ldTotalMemSize lowered)
                    (IM.lookup 2 (psaById psa))

    mem <- newMemoryPoolWithVecs (0, ldTotalMemSize lowered + 64) (ldVecLayout lowered)
    initMemoryPoolVecs mem (ldInitVecValues lowered)
    simRaw <- compileSimStateFromLowered lowered
    simInit <- initAMSStateFromLowered mem lowered simRaw
    vInit <- readMemPool mem 29
    let backendOk = amsActive (simAMS simInit) && amsNumEqus (simAMS simInit) == 1

    let passed = procsOk && subsOk && combOk && initOk && pureFrameOk && backendOk
    putStrLn $
        (if passed then "PASS: " else "FAIL: ") ++ "LoweredDesign Backend Interface Invariants"
    when (not passed)
        $ putStrLn
        $ "  procsOk="
            ++ show procsOk
            ++ " subsOk="
            ++ show subsOk
            ++ " combOk="
            ++ show combOk
            ++ " initOk="
            ++ show initOk
            ++ " pureFrameOk="
            ++ show pureFrameOk
            ++ " backendOk="
            ++ show backendOk
            ++ " initReg29="
            ++ show vInit
    return passed

testSignalParamTracking :: IO Bool
testSignalParamTracking = do
    let innerInsts =
            [ LoadEvent (-1) (-2)
            , LoadLastValue (-1) (-3)
            , BinOp OpAnd (-2) (-3) (-4)
            , Return
            ]
        innerSub =
            Subprogram
                { subId = SubprogId 10
                , subName = "edge_inner"
                , subInsts = listArray (0, length innerInsts - 1) innerInsts
                , subBlocks = listArray (0, -1) []
                , subSteps = listArray (0, -1) []
                , subParamCount = 1
                , subParamInfos = [ParamInfo ParamIn True]
                , subLocalCount = 4
                , subReturnIdx = -4
                , subReturnCount = 1
                , subSpecText = "function"
                , subRenderedName = "edge_inner(signal)"
                , subRegTypes = IM.empty
                , subRegWidths = IM.empty
                }
        wrapInsts =
            [ Call (UserSubprog (SubprogId 10) "edge_inner(signal)") [-1] (-2)
            , Return
            ]
        wrapSub =
            Subprogram
                { subId = SubprogId 11
                , subName = "edge_wrap"
                , subInsts = listArray (0, length wrapInsts - 1) wrapInsts
                , subBlocks = listArray (0, -1) []
                , subSteps = listArray (0, -1) []
                , subParamCount = 1
                , subParamInfos = [ParamInfo ParamIn True]
                , subLocalCount = 2
                , subReturnIdx = -2
                , subReturnCount = 1
                , subSpecText = "function"
                , subRenderedName = "edge_wrap(signal)"
                , subRegTypes = IM.empty
                , subRegWidths = IM.empty
                }
        procInsts =
            [ Wait [5] Nothing
            , Call (UserSubprog (SubprogId 11) "edge_wrap(signal)") [5] 7
            , Jump (-3)
            ]
        seqProc =
            Process
                1
                ["seq_proc"]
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
                IM.empty
                IM.empty
        combInsts =
            [ Call (UserSubprog (SubprogId 10) "edge_inner(signal)") [6] 8
            , Wait [6] Nothing
            ]
        combProc =
            Process
                2
                ["comb_proc"]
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
                IM.empty
                IM.empty
        subMap =
            Map.fromList
                [ ("edge_inner(signal)", innerSub)
                , ("edge_wrap(signal)", wrapSub)
                ]
        lowered =
            buildLoweredDesignFromParts
                defaultLowerConfig
                16
                [seqProc, combProc]
                subMap
                IM.empty
                IM.empty
                []
                emptyLoweredAMS
        tracked = ldTrackedSignals lowered
        passed =
            IS.member 5 tracked
                && IS.member 6 tracked
                && ldHasLoadEvent lowered
    putStrLn $
        (if passed then "PASS: " else "FAIL: ")
            ++ "Tracked Signal Propagation Across Signal-Ref Subprograms"
    when (not passed)
        $ putStrLn
        $ "  tracked="
            ++ show (IS.toList tracked)
            ++ " hasLoadEvent="
            ++ show (ldHasLoadEvent lowered)
    return passed
