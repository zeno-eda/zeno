{-# LANGUAGE OverloadedStrings #-}

module ClockGatingTest where

import Data.Array (listArray)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map

import Zeno.Elaboration.IR
import Zeno.Elaboration.IR.ClockGating
import Zeno.Execution.Types
import Zeno.Execution.VM

-- | Helper to create a dummy process with given instructions and ID
makeProc :: ProcessID -> [Instr] -> Process
makeProc pid insts =
    Process
        { procID = pid
        , procPath = ["test_proc"]
        , procState = ProcRunning
        , procPC = 0
        , procInsts = listArray (0, length insts - 1) insts
        , procSteps = listArray (0, -1) []
        , procBlocks = listArray (0, -1) []
        , procBlockSteps = listArray (0, -1) []
        , procCallStack = []
        , procFrameBase = 0
        , procNextDynMem = 10
        , procSubprog = Nothing
        , procSignalParams = IS.empty
        , procRegTypes = IM.empty
        , procRegWidths = IM.empty
        }

-- | Test 1: Guard Detection on a standard synchronous process with enable
testGuardDetection :: IO Bool
testGuardDetection = do
    -- Process:
    -- if clk'event and clk = '1' then
    --   if enable = '1' then
    --     reg <= data;
    --   end if;
    -- end if;
    -- clk = sig0, enable = sig1, data = sig2, reg = sig3
    let insts =
            [ LoadEvent 0 10 -- 0: load event on clk
            , LoadConst (VEnum 1) 11 -- 1: load '1'
            , BinOp OpEq 0 11 12 -- 2: clk == '1'
            , BinOp OpAnd 10 12 13 -- 3: clk'event and clk = '1'
            , UnOp OpCondition 13 14 -- 4:
            , JumpIfNot 14 6 -- 5: jump to 11 if not rising_edge
            , LoadConst (VEnum 1) 15 -- 6: load '1' for enable
            , BinOp OpEq 1 15 16 -- 7: enable == '1'
            , JumpIfNot 16 3 -- 8: jump to 11 if enable == 0
            , ScheduleAssign 2 3 0 -- 9: reg <= data
            , Jump 1 -- 10: jump to 11
            , Wait [0] Nothing -- 11: wait on clk
            , Jump (-11) -- 12: loop
            ]
        proc = makeProc 1 insts
        cgi = analyzeClockGuards [proc]
        guards = cgiGuards cgi
        isDetected =
            length guards == 1
                && case guards of
                    [ClockGuard clk conds pid] -> clk == 0 && conds == [(1, VEnum 1)] && pid == 1
                    _ -> False
    if isDetected
        then do
            putStrLn "PASS: Clock Guard Detection"
            return True
        else do
            putStrLn $ "FAIL: Clock Guard Detection (guards=" ++ show guards ++ ")"
            return False

-- | Test 2: Un-gated process correctly classified as AlwaysActive
testUngatedProcess :: IO Bool
testUngatedProcess = do
    -- Free running clock toggle
    let insts =
            [ UnOp OpNot 0 1
            , ScheduleAssign 1 0 0
            , Wait [0] Nothing
            , Jump (-3)
            ]
        proc = makeProc 2 insts
        cgi = analyzeClockGuards [proc]
        alwaysActive = cgiAlwaysActive cgi
        isAlwaysActive = IM.lookup 0 alwaysActive == Just (IS.singleton 2)
    if isAlwaysActive && null (cgiGuards cgi)
        then do
            putStrLn "PASS: Ungated Process AlwaysActive Classification"
            return True
        else do
            putStrLn $
                "FAIL: Ungated Process AlwaysActive Classification (always="
                    ++ show alwaysActive
                    ++ ")"
            return False

-- | Test 3: Reactive Clock Active Set Update in Event Loop
testReactiveClockSubscription :: IO Bool
testReactiveClockSubscription = do
    let insts =
            [ LoadEvent 0 10
            , LoadConst (VEnum 1) 11
            , BinOp OpEq 0 11 12
            , BinOp OpAnd 10 12 13
            , UnOp OpCondition 13 14
            , JumpIfNot 14 6
            , LoadConst (VEnum 1) 15
            , BinOp OpEq 1 15 16
            , JumpIfNot 16 3
            , ScheduleAssign 2 3 0
            , Jump 1
            , Wait [0] Nothing
            , Jump (-11)
            ]
        proc = makeProc 1 insts
    initState <- initialSimState 50 [proc] Map.empty IM.empty

    mem <- newMemoryPool (0, 50)
    -- Initially enable (sig1) is 0
    writeMemPool mem 1 (VEnum 0)
    writeMemPool mem 0 (VEnum 0)

    -- First step initialization: proc is NOT active for clock 0 because enable == 0
    s1 <- initClockGuards mem initState
    let activeInit = IM.findWithDefault IS.empty 0 (simClockActiveProcs s1)
    let checkInit = IS.null activeInit

    -- Event: enable (sig1) transitions to '1'
    (s2, _) <- applyEvent mem (s1, IS.empty) (EventSignalUpdate 1 (VEnum 1))
    let activeAfterEn = IM.findWithDefault IS.empty 0 (simClockActiveProcs s2)
    let checkEn = activeAfterEn == IS.singleton 1

    -- Event: enable (sig1) transitions back to '0'
    (s3, _) <- applyEvent mem (s2, IS.empty) (EventSignalUpdate 1 (VEnum 0))
    let activeAfterDis = IM.findWithDefault IS.empty 0 (simClockActiveProcs s3)
    let checkDis = IS.null activeAfterDis

    if checkInit && checkEn && checkDis
        then do
            putStrLn "PASS: Reactive Clock Active Set Dynamic Subscription"
            return True
        else do
            putStrLn $
                "FAIL: Reactive Clock Subscription (init="
                    ++ show checkInit
                    ++ ", en="
                    ++ show checkEn
                    ++ ", dis="
                    ++ show checkDis
                    ++ ")"
            return False

-- | Test 4: Async Reset + Enable Multi-condition Guard
testAsyncResetGuard :: IO Bool
testAsyncResetGuard = do
    -- Process:
    -- if rstn = '0' then
    --   reg <= '0';
    -- elsif clk'event and clk = '1' then
    --   if enable = '1' then
    --     reg <= data;
    --   end if;
    -- end if;
    -- clk = sig0, rstn = sig1, enable = sig2, data = sig3, reg = sig4
    let insts =
            [ LoadConst (VEnum 0) 10 -- 0: load '0' for rstn
            , BinOp OpEq 1 10 11 -- 1: rstn == '0'
            , UnOp OpCondition 11 12 -- 2:
            , JumpIfNot 12 4 -- 3: jump to clk check if not reset
            , ScheduleAssign 10 4 0 -- 4: reg <= '0'
            , Jump 12 -- 5: jump to waitPos 17
            , LoadEvent 0 13 -- 6: clk'event
            , LoadConst (VEnum 1) 14 -- 7: '1'
            , BinOp OpEq 0 14 15 -- 8: clk == '1'
            , BinOp OpAnd 13 15 16 -- 9:
            , UnOp OpCondition 16 17 -- 10:
            , JumpIfNot 17 7 -- 11: jump to waitPos 18
            , LoadConst (VEnum 1) 18 -- 12: '1' for enable
            , BinOp OpEq 2 18 19 -- 13: enable == '1'
            , JumpIfNot 19 4 -- 14: jump to waitPos 18
            , ScheduleAssign 3 4 0 -- 15: reg <= data
            , Jump 1 -- 16: jump to 17
            , Wait [0, 1] Nothing -- 17: wait on clk, rstn
            , Jump (-17) -- 18: loop
            ]
        proc = makeProc 5 insts
        cgi = analyzeClockGuards [proc]
        guards = cgiGuards cgi
        isDetected =
            length guards == 1
                && case guards of
                    [ClockGuard clk conds pid] ->
                        clk == 0 && conds == [(1, VEnum 0), (2, VEnum 1)] && pid == 5
                    _ -> False
    if isDetected
        then do
            putStrLn "PASS: Async Reset + Enable Multi-condition Clock Guard Detection"
            return True
        else do
            putStrLn $ "FAIL: Async Reset + Enable Guard (guards=" ++ show guards ++ ")"
            return False

-- | Test 5: Flat Clock Bitmask Subscription & Query
testFlatClockBitmasks :: IO Bool
testFlatClockBitmasks = do
    let insts =
            [ LoadEvent 0 10
            , LoadConst (VEnum 1) 11
            , BinOp OpEq 0 11 12
            , BinOp OpAnd 10 12 13
            , UnOp OpCondition 13 14
            , JumpIfNot 14 6
            , LoadConst (VEnum 1) 15
            , BinOp OpEq 1 15 16
            , JumpIfNot 16 3
            , ScheduleAssign 2 3 0
            , Jump 1
            , Wait [0] Nothing
            , Jump (-11)
            ]
        proc = makeProc 1 insts
    initState <- initialSimState 50 [proc] Map.empty IM.empty
    mem <- newMemoryPool (0, 50)
    writeMemPool mem 1 (VEnum 0)
    writeMemPool mem 0 (VEnum 0)

    -- Init: enable (sig1) is 0 -> proc 1 bit in clock 0 active mask must be False
    s1 <- initClockGuards mem initState
    actInit <- isClockProcessActiveBitmask mem 0 1

    -- Enable transition to 1 -> proc 1 bit must become True
    (s2, _) <- applyEvent mem (s1, IS.empty) (EventSignalUpdate 1 (VEnum 1))
    actEn <- isClockProcessActiveBitmask mem 0 1

    -- Enable transition back to 0 -> proc 1 bit must become False
    (s3, _) <- applyEvent mem (s2, IS.empty) (EventSignalUpdate 1 (VEnum 0))
    actDis <- isClockProcessActiveBitmask mem 0 1

    let ok = not actInit && actEn && not actDis
    if ok
        then do
            putStrLn "PASS: Flat Clock Bitmask Direct Subscription & Query"
            return True
        else do
            putStrLn $
                "FAIL: Flat Clock Bitmask (init="
                    ++ show actInit
                    ++ ", en="
                    ++ show actEn
                    ++ ", dis="
                    ++ show actDis
                    ++ ")"
            return False

-- | Runner for Clock Gating Tests
runClockGatingTests :: IO [Bool]
runClockGatingTests = do
    putStrLn "\n=== Running Clock Gating (Activity-Gated Simulation) Tests ==="
    t1 <- testGuardDetection
    t2 <- testUngatedProcess
    t3 <- testReactiveClockSubscription
    t4 <- testAsyncResetGuard
    t5 <- testFlatClockBitmasks
    return [t1, t2, t3, t4, t5]
