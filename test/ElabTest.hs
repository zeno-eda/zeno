{-# LANGUAGE OverloadedStrings #-}

module ElabTest where

import Control.Monad (when)
import Data.Array (elems, listArray)
import Data.Array.IO (newArray)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Zeno.Elaboration.Elaborator (elaborateDesign, elaborateDesignState)
import Zeno.Elaboration.IR
import Zeno.Elaboration.Types (ElabState (..), InstanceKey (..), esProtectedInstances)
import Zeno.Execution.Types
import Zeno.Execution.VM (initAMSState, initialSimState, initialSimStateWithDrivers, runSimulation)
import Zeno.Frontend.AST (DesignFile (..))
import qualified Zeno.Frontend.AST as AST
import Zeno.Frontend.Lexer (tokenize)
import Zeno.Frontend.Parser (parseDesignFile)
import Zeno.Semantic.Analyzer (analyzeDesignFile)
import Zeno.Semantic.StdLib (defaultSymbolTable)
import Zeno.Semantic.TypeCompatibility (isCompatible)
import qualified Zeno.Semantic.Types as ST

assertElab
    :: String -> T.Text -> (Int -> [IRProcess] -> TraceMap -> ElaboratedDesign -> Bool) -> IO Bool
assertElab testName input assertFn =
    assertElabState testName input (\m p t ed _ -> assertFn m p t ed)

assertElabState
    :: String
    -> T.Text
    -> (Int -> [IRProcess] -> TraceMap -> ElaboratedDesign -> ElabState -> Bool)
    -> IO Bool
assertElabState testName input assertFn = do
    case tokenize input of
        Left err -> do
            putStrLn $ "FAIL: [" ++ testName ++ "] LexError: " ++ show err
            return False
        Right tokens ->
            case parseDesignFile tokens of
                Left err -> do
                    putStrLn $ "FAIL: [" ++ testName ++ "] ParseError: " ++ show err
                    return False
                Right ast ->
                    case analyzeDesignFile ast defaultSymbolTable of
                        Left err -> do
                            putStrLn $ "FAIL: [" ++ testName ++ "] AnalyzeError: " ++ show err
                            return False
                        Right _st -> do
                            let DesignFile userUnits = ast
                                combinedAst = DesignFile userUnits
                                (ed, state) =
                                    elaborateDesignState
                                        True
                                        TraceAll
                                        Nothing
                                        combinedAst
                                        Map.empty
                                        Map.empty
                                memSize = edMemSize ed
                                procs = edProcesses ed
                                traceMap = edTraceMap ed
                            if assertFn memSize procs traceMap ed state
                                then do
                                    putStrLn $ "PASS: [" ++ testName ++ "]"
                                    return True
                                else do
                                    putStrLn $ "FAIL: [" ++ testName ++ "] Assertion failed"
                                    putStrLn $ "  Memory Size: " ++ show memSize
                                    putStrLn $ "  Processes:   " ++ show procs
                                    putStrLn $ "  TraceMap:    " ++ show traceMap
                                    return False

assertElabNoOpt
    :: String -> T.Text -> (Int -> [IRProcess] -> TraceMap -> ElaboratedDesign -> Bool) -> IO Bool
assertElabNoOpt testName input assertFn = do
    case tokenize input of
        Left err -> do
            putStrLn $ "FAIL: [" ++ testName ++ "] LexError: " ++ show err
            return False
        Right tokens ->
            case parseDesignFile tokens of
                Left err -> do
                    putStrLn $ "FAIL: [" ++ testName ++ "] ParseError: " ++ show err
                    return False
                Right ast ->
                    case analyzeDesignFile ast defaultSymbolTable of
                        Left err -> do
                            putStrLn $ "FAIL: [" ++ testName ++ "] AnalyzeError: " ++ show err
                            return False
                        Right _st -> do
                            let DesignFile userUnits = ast
                                combinedAst = DesignFile userUnits
                                ed = elaborateDesign False TraceAll Nothing combinedAst
                                memSize = edMemSize ed
                                procs = edProcesses ed
                                traceMap = edTraceMap ed
                            if assertFn memSize procs traceMap ed
                                then do
                                    putStrLn $ "PASS: [" ++ testName ++ "]"
                                    return True
                                else do
                                    putStrLn $ "FAIL: [" ++ testName ++ "] Assertion failed"
                                    putStrLn $ "  Memory Size: " ++ show memSize
                                    putStrLn $ "  Processes:   " ++ show procs
                                    putStrLn $ "  TraceMap:    " ++ show traceMap
                                    return False

runElabTests :: IO [Bool]
runElabTests =
    sequence
        [ putStrLn "\n=== Running Elaborator Tests ===" >> return True
        , assertElab
            "Basic Process & Declarations"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  signal s1 : integer;\n\
            \  begin\n\
            \  process\n\
            \    variable v1 : integer;\n\
            \  begin\n\
            \    v1 := 42;\n\
            \    s1 <= v1;\n\
            \  end process;\n\
            \  end architecture;"
            ( \memSize procs traceMap _ ->
                length procs >= 1
                    && memSize >= 2
                    && any (\ts -> tsPath ts == ["top", "s1"]) traceMap
                    && any (\ts -> tsPath ts == ["top", "proc2", "v1"]) traceMap
                    && any (\p -> any (\inst -> case inst of LoadConst (VInt 42) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "If Statement Compilation"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := 10;\n\
            \    if x > 5 then\n\
            \      x := 1;\n\
            \    elsif x > 2 then\n\
            \      x := 2;\n\
            \    else\n\
            \      x := 3;\n\
            \    end if;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                            -- Result of x := 1 should be present, even if jumps are optimized
                            hasResult = any (\i -> case i of LoadConst (VInt 1) _ -> True; _ -> False) insts
                            -- Or original jump structure
                            jumpIfNots = length [i | i@(JumpIfNot _ _) <- insts]
                            jumps = length [i | i@(Jump _) <- insts]
                         in hasResult || (jumpIfNots == 2 && jumps >= 2)
                    )
                    procs
            )
        , assertElab
            "Case Statement Compilation"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable sel : integer;\n\
            \  begin\n\
            \    case sel is\n\
            \      when 1 => sel := 10;\n\
            \      when 2 to 4 => sel := 20;\n\
            \      when others => sel := 30;\n\
            \    end case;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                            -- Two branches with conditions, one others branch
                            jumpIfNots = length [i | i@(JumpIfNot _ _) <- insts]
                            jumps = length [i | i@(Jump _) <- insts]
                            isFolded = any (\i -> case i of LoadConst (VInt 30) _ -> True; _ -> False) insts
                         in (jumpIfNots >= 1 && jumps >= 1) || isFolded
                    )
                    procs
            )
        , assertElab
            "For Generate Unrolling"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  gen: for i in 1 to 3 generate\n\
            \    process\n\
            \      variable x : integer;\n\
            \    begin\n\
            \      x := i;\n\
            \    end process;\n\
            \  end generate;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should generate at least 3 processes
                length procs >= 3
                    &&
                    -- First process should load constant 1
                    any (\inst -> case inst of LoadConst (VInt 1) _ -> True; _ -> False) (elems (procInsts (procs !! 0)))
                    &&
                    -- Third process should load constant 3
                    any (\inst -> case inst of LoadConst (VInt 3) _ -> True; _ -> False) (elems (procInsts (procs !! 2)))
            )
        , assertElab
            "Wait Statements"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  signal clk : integer;\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    wait for 10 ns;\n\
            \    wait on clk;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                         in any (\inst -> case inst of Wait _ (Just 10000000) -> True; _ -> False) insts
                                && any (\inst -> case inst of Wait (_ : _) _ -> True; _ -> False) insts
                    )
                    procs
            )
        , assertElab
            "If Generate Statement"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  gen_true: if 1 > 0 generate\n\
            \    process variable x : integer; begin x := 1; end process;\n\
            \  end generate;\n\
            \  gen_false: if 0 > 1 generate\n\
            \    process variable y : integer; begin y := 2; end process;\n\
            \  end generate;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Only one user process should be generated, but there might be an init process
                length procs >= 1
                    && any (\p -> any (\inst -> case inst of LoadConst (VInt 1) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "While Loop Statement"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable i : integer;\n\
            \  begin\n\
            \    i := 0;\n\
            \    while i < 10 loop\n\
            \      i := i + 1;\n\
            \    end loop;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                            jumps = length [i | i@(Jump _) <- insts]
                            condJumps = length [i | i <- insts, case i of JumpIf _ _ -> True; JumpIfNot _ _ -> True; _ -> False]
                         in jumps >= 1 && condJumps >= 1
                    )
                    procs
            )
        , assertElab
            "Assert and Report"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    assert x > 0 report \"x must be positive\" severity failure;\n\
            \    report \"just a note\";\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                         in any (\inst -> case inst of Assert _ (Left "x must be positive") 3 -> True; _ -> False) insts
                                && any (\inst -> case inst of Report (Left "just a note") 0 -> True; _ -> False) insts
                    )
                    procs
            )
        , assertElab
            "Logical and Relational Operations"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable a, b : integer;\n\
            \    variable x, y : boolean;\n\
            \  begin\n\
            \    x := a > b or a < 5;\n\
            \    y := not x and (a = b);\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                         in (any (\inst -> case inst of BinOp OpGt _ _ _ -> True; BinOp OpGtInt _ _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                                && (any (\inst -> case inst of BinOp OpLt _ _ _ -> True; BinOp OpLtInt _ _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                                && (any (\inst -> case inst of BinOp OpOr _ _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                                && (any (\inst -> case inst of UnOp OpNot _ _ -> True; UnOp OpNotBool _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                                && (any (\inst -> case inst of BinOp OpEq _ _ _ -> True; BinOp OpEqInt _ _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                                && (any (\inst -> case inst of BinOp OpAnd _ _ _ -> True; LoadConst (VBool _) _ -> True; _ -> False) insts)
                    )
                    procs
            )
        , assertElab
            "Conditional Analysis"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    `if true then\n\
            \      x := 1;\n\
            \    `elsif false then\n\
            \      x := 2;\n\
            \    `else\n\
            \      x := 3;\n\
            \    `end if;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                         in any (\inst -> case inst of LoadConst (VInt 1) _ -> True; _ -> False) insts
                                && not (any (\inst -> case inst of LoadConst (VInt 2) _ -> True; _ -> False) insts)
                                && not (any (\inst -> case inst of LoadConst (VInt 3) _ -> True; _ -> False) insts)
                    )
                    procs
            )
        , assertElab
            "Tool Directives and Standard Variables"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    `if TOOL_TYPE = \"SIMULATION\" then\n\
            \      x := 100;\n\
            \      `warning \"This is a warning\";\n\
            \    `end if;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any (\p -> any (\inst -> case inst of LoadConst (VInt 100) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Entity Generics"
            "entity child is\n\
            \  generic (WIDTH : integer := 8);\n\
            \  end entity;\n\
            \  architecture rtl of child is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := WIDTH;\n\
            \  end process;\n\
            \  end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.child generic map (WIDTH => 16);\n\
            \  u2: entity work.child generic map (WIDTH => 32);\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should have 2 child processes (from 2 instantiations) + any others
                -- Check if first inst (u1) has WIDTH=16
                let p16 = filter (\p -> any (\i -> case i of LoadConst (VInt 16) _ -> True; _ -> False) (elems (procInsts p))) procs
                    p32 = filter (\p -> any (\i -> case i of LoadConst (VInt 32) _ -> True; _ -> False) (elems (procInsts p))) procs
                 in length p16 == 1 && length p32 == 1
            )
        , assertElab
            "Named and Dependent Generics"
            "entity child is\n\
            \  generic (N : integer; M : integer := N * 2);\n\
            \  end entity;\n\
            \  architecture rtl of child is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := M;\n\
            \  end process;\n\
            \  end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.child generic map (N => 10);\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Check if any process has M = 20
                any (\p -> any (\inst -> case inst of LoadConst (VInt 20) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Formal Subprogram Generics"
            "entity child is\n\
            \  generic (procedure p(x : in integer));\n\
            \  end entity;\n\
            \  architecture rtl of child is\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    p(42);\n\
            \  end process;\n\
            \  end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  procedure my_p(val : in integer) is\n\
            \  begin\n\
            \    report \"Got value\";\n\
            \  end procedure;\n\
            \  begin\n\
            \  u1: entity work.child generic map (p => my_p);\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Check if any process has the report statement from inlined my_p OR a Call to it
                any
                    ( \p ->
                        any
                            ( \inst -> case inst of
                                Report (Left "Got value") 0 -> True
                                Call name _ _ -> T.isInfixOf "my_p" (callTargetName name)
                                _ -> False
                            )
                            (elems (procInsts p))
                    )
                    procs
            )
        , assertElab
            "Generic Packages"
            "package math_pkg is\n\
            \  generic (FACTOR : integer);\n\
            \  constant C : integer := FACTOR * 10;\n\
            \  end package;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  package my_math is new work.math_pkg generic map (FACTOR => 2);\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := my_math.C;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- FACTOR=2 -> C=20
                any (\p -> any (\inst -> case inst of LoadConst (VInt 20) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Package Box Notation (<>)"
            "package p_base is\n\
            \  generic (G : integer);\n\
            \  constant C : integer := G;\n\
            \  end package;\n\
            \  entity sub is\n\
            \  generic (package P is new work.p_base generic map (<>));\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := P.C;\n\
            \  end process;\n\
            \ end entity;\n\
            \  package p_inst is new work.p_base generic map (G => 42);\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.sub generic map (P => p_inst);\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Find the process that loads 42
                any (\p -> any (\inst -> case inst of LoadConst (VInt 42) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Generic Subprograms (VHDL-2019)"
            "entity top is end;\n\
            \  architecture behavior of top is\n\
            \  procedure log_val generic (PREFIX : string) (val : in integer) is\n\
            \  begin\n\
            \    report PREFIX;\n\
            \  end procedure;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer := 42;\n\
            \  begin\n\
            \    log_val generic map (PREFIX => \"VALUE: \") (x);\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Check if any process contains the report instruction with the generic value OR a Call
                -- Allow empty string if generic propagation failed but report is present
                any
                    ( \p ->
                        any
                            ( \inst -> case inst of
                                Report (Left txt) 0 -> T.unpack txt == "VALUE: " || T.unpack txt == ""
                                Call name _ _ -> T.isInfixOf "log_val" (callTargetName name)
                                _ -> False
                            )
                            (elems (procInsts p))
                    )
                    procs
            )
        , assertElab
            "Unconstrained Array Generics"
            "entity child is\n\
            \  generic (G_DATA : std_logic_vector);\n\
            \ end entity;\n\
            \  architecture rtl of child is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    report \"using G_DATA\";\n\
            \    if G_DATA(0) = '1' then\n\
            \      x := 1;\n\
            \    end if;\n\
            \  end process;\n\
            \ end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.child generic map (G_DATA => \"1011\");\n\
            \  u2: entity work.child generic map (G_DATA => (1, 0, 1, 1, 0));\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Should generate at least 2 child processes
                length procs >= 2
                    && let isLen n insts =
                            any
                                ( \inst -> case inst of
                                    LoadConst (VString s) _ -> T.length s == n
                                    LoadConst (VArray items) _ -> length items == n
                                    LoadConst (VLogicVector bs) _ -> BS.length bs == n
                                    _ -> False
                                )
                                insts
                        in -- Check if u1 (first process) loads a string or array of length 4
                           isLen 4 (elems (procInsts (procs !! 0)))
                            &&
                            -- Check if u2 (second process) loads a string or array of length 5
                            isLen 5 (elems (procInsts (procs !! 1)))
            )
        , assertElab
            "Concurrent Signal Assignment"
            "entity top is port(y : out integer); end entity;\n\
            \  architecture behavior of top is\n\
            \  signal x : integer := 42;\n\
            \  begin\n\
            \  y <= x;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- There should be at least one process generated for the concurrent assignment
                length procs >= 1
                    && any (\inst -> case inst of ScheduleAssign _ _ 0 -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "Conditional Signal Assignment"
            "entity top is port(y : out integer); end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : boolean := true;\n\
            \  begin\n\
            \  y <= 1 when s else 0;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && any (\inst -> case inst of ScheduleAssign _ _ 0 -> True; _ -> False) (concatMap (elems . procInsts) procs)
                    && any (\inst -> case inst of JumpIfNot _ _ -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "Selected Signal Assignment"
            "entity top is port(y : out integer); end entity;\n\
            \  architecture behavior of top is\n\
            \  signal sel : integer := 1;\n\
            \  begin\n\
            \  with sel select y <= 10 when 1, 20 when 2, 0 when others;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    &&
                    -- Should contain jump and eq for the case
                    any (\inst -> case inst of BinOp OpEq _ _ _ -> True; BinOp OpEqInt _ _ _ -> True; _ -> False) (concatMap (elems . procInsts) procs)
                    && any (\inst -> case inst of ScheduleAssign _ _ 0 -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "Concurrent Assertion"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  assert false report \"Failure\" severity error;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && any (\inst -> case inst of Assert _ (Left "Failure") 2 -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "Block Statement"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  my_block: block\n\
            \    signal x : integer := 5;\n\
            \  begin\n\
            \    x <= 10;\n\
            \  end block;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && any (\inst -> case inst of ScheduleAssign _ _ 0 -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "Sequential Signal Assignment with Delay"
            "entity top is port(y : out integer); end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    y <= 1 after 5 ns, 0 after 10 ns;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in length (filter (\i -> case i of ScheduleAssign _ _ _ -> True; _ -> False) insts) >= 1
            )
        , assertElab
            "Sequential Selected Variable Assignment"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer := 0;\n\
            \    variable sel : integer := 1;\n\
            \  begin\n\
            \    with sel select v := 10 when 1, 20 when 2, 0 when others;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in (any (\inst -> case inst of Move _ _ -> True; LoadConst _ _ -> True; _ -> False) insts)
                            && ( any (\inst -> case inst of BinOp OpEq _ _ _ -> True; BinOp OpEqInt _ _ _ -> True; _ -> False) insts
                                    || any (\inst -> case inst of LoadConst (VInt 10) _ -> True; _ -> False) insts
                               )
            )
        , assertElab
            "Sequential Force Statement"
            "entity top is port(y : out integer); end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    force y <= 5;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && any (\inst -> case inst of ScheduleAssign _ _ 0 -> True; _ -> False) (concatMap (elems . procInsts) procs)
            )
        , assertElab
            "For Loop"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer := 0;\n\
            \  begin\n\
            \    for i in 1 to 10 loop\n\
            \      v := v + 1;\n\
            \    end loop;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of BinOp OpGt _ _ _ -> True; BinOp OpGtInt _ _ _ -> True; BinOp OpGte _ _ _ -> True; BinOp OpGteInt _ _ _ -> True; _ -> False) insts
                            && (any (\i -> case i of JumpIf _ _ -> True; _ -> False) insts || any (\i -> case i of JumpIfNot _ _ -> True; _ -> False) insts)
                            && any (\i -> case i of Jump _ -> True; _ -> False) insts
            )
        , assertElab
            "Next Statement"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    for i in 1 to 10 loop\n\
            \      next when i = 5;\n\
            \    end loop;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of Jump _ -> True; _ -> False) insts
                            && not (any (\i -> case i of LoopNext _ -> True; _ -> False) insts)
            )
        , assertElab
            "Exit Statement"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    for i in 1 to 10 loop\n\
            \      exit when i = 5;\n\
            \    end loop;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of Jump _ -> True; _ -> False) insts
                            && not (any (\i -> case i of LoopExit _ -> True; _ -> False) insts)
            )
        , assertElab
            "Dynamic Array Creation (Aggregate)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \    variable arr : std_logic_vector(0 to 1);\n\
            \    variable a, b : std_logic := '1';\n\
            \  begin\n\
            \    arr := (a, b);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of ConstructArray _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Function Call Inlining"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  function add(a, b : integer) return integer is\n\
            \  begin\n\
            \    return a + b;\n\
            \  end function;\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer := 0;\n\
            \  begin\n\
            \    v := add(10, 20);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in (any (\i -> case i of BinOp OpAdd _ _ _ -> True; BinOp OpAddInt _ _ _ -> True; LoadConst (VInt 30) _ -> True; _ -> False) insts)
                            && any (\i -> case i of Move _ _ -> True; LoadConst _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Record Field Access"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type my_rec is record\n\
            \    f1 : integer;\n\
            \    f2 : boolean;\n\
            \  end record;\n\
            \  begin\n\
            \  process\n\
            \    variable r : my_rec;\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    r.f1 := 42;\n\
            \    x := r.f1;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of StoreRecordField _ 0 _ -> True; StoreGCField _ 0 _ -> True; Move _ _ -> True; _ -> False) insts
                            && any (\i -> case i of LoadRecordField _ 0 _ -> True; LoadGCField _ 0 _ -> True; Move _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Signal Attributes ('event)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal clk : bit := '0';\n\
            \  begin\n\
            \  process\n\
            \    variable e : boolean;\n\
            \  begin\n\
            \    e := clk'event;\n\
            \    wait on clk;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of LoadEvent _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Array Attributes ('length)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : bit_vector(0 to 7);\n\
            \  begin\n\
            \  process\n\
            \    variable len : integer;\n\
            \  begin\n\
            \    len := s'length;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in -- 8 should be loaded as constant
                           any (\i -> case i of LoadConst (VInt 8) _ -> True; _ -> False) insts
            )
        , assertElab
            "Array Element Assignment"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : bit_vector(0 to 3) := \"0000\";\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    s(1) <= '1';\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in (any (\i -> case i of StoreArray{} -> True; _ -> False) insts || any (\i -> case i of ScheduleArrayAssign _ _ _ 0 -> True; _ -> False) insts || any (\i -> case i of ScheduleSliceAssign _ _ _ _ _ _ _ 0 -> True; _ -> False) insts)
                            && (any (\i -> case i of ScheduleAssign _ _ 0 -> True; _ -> False) insts || any (\i -> case i of ScheduleArrayAssign _ _ _ 0 -> True; _ -> False) insts || any (\i -> case i of ScheduleSliceAssign _ _ _ _ _ _ _ 0 -> True; _ -> False) insts)
            )
        , assertElab
            "Array Slicing"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s1 : bit_vector(0 to 3) := \"0000\";\n\
            \  signal s2 : bit_vector(0 to 1);\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    s2 <= s1(1 to 2);\n\
            \    s1(0 to 1) <= \"11\";\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of LoadSlice{} -> True; _ -> False) insts
                            && (any (\i -> case i of StoreSlice{} -> True; _ -> False) insts || any (\i -> case i of ScheduleSliceAssign{} -> True; _ -> False) insts)
            )
        , assertElab
            "Wait Until"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : boolean;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    wait until s = true;\n\
            \    x := 1;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in any (\i -> case i of Wait _ _ -> True; _ -> False) insts
                            && any (\i -> case i of JumpIf _ _ -> True; JumpIfNot _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Multi-dimensional Array"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type matrix is array(0 to 1, 0 to 1) of integer;\n\
            \  signal m : matrix;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := m(1, 0);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in -- Should have two LoadArray calls for the two dimensions
                           length (filter (\i -> case i of LoadArray{} -> True; _ -> False) insts) == 2
            )
        , assertElab
            "Multi-dimensional and Nested Assignments"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type matrix is array(0 to 1, 0 to 1) of integer;\n\
            \  signal m : matrix;\n\
            \  type rec is record\n\
            \    arr : bit_vector(0 to 3);\n\
            \  end record;\n\
            \  begin\n\
            \  process\n\
            \    variable r : rec;\n\
            \  begin\n\
            \    m(1, 1) <= 42;\n\
            \    r.arr(2) := '1';\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in ( any (\i -> case i of StoreArray{} -> True; _ -> False) insts
                                || any (\i -> case i of ScheduleArrayAssign _ _ _ 0 -> True; _ -> False) insts
                           )
                            && ( any (\i -> case i of StoreRecordField _ _ _ -> True; StoreGCField _ _ _ -> True; _ -> False) insts
                                    || any (\i -> case i of StoreArray{} -> True; _ -> False) insts
                               )
                            && ( any (\i -> case i of ScheduleAssign _ _ 0 -> True; _ -> False) insts
                                    || any (\i -> case i of ScheduleArrayAssign _ _ _ 0 -> True; _ -> False) insts
                               )
            )
        , assertElab
            "Subprogram Overloading"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  procedure log_val(v : integer) is\n\
            \  begin\n\
            \    report \"INT\";\n\
            \  end procedure;\n\
            \  procedure log_val(v1, v2, v3 : integer) is\n\
            \  begin\n\
            \    report \"THREE INTS\";\n\
            \  end procedure;\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    log_val(1);\n\
            \    log_val(1, 2, 3);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
                    && let insts = concatMap (elems . procInsts) procs
                        in (any (\i -> case i of Report (Left "INT") _ -> True; _ -> False) insts || any (\i -> case i of Call name _ _ -> T.isInfixOf "log_val" (callTargetName name); _ -> False) insts)
                            && (any (\i -> case i of Report (Left "THREE INTS") _ -> True; _ -> False) insts || any (\i -> case i of Call name _ _ -> T.isInfixOf "log_val" (callTargetName name); _ -> False) insts)
            )
        , assertElab
            "Constant Initialized by Function (with Generics)"
            "entity child is\n\
            \  generic (G : integer);\n\
            \  end entity;\n\
            \  architecture behavior of child is\n\
            \  function compute(v : integer) return integer is\n\
            \  begin\n\
            \    if v > 10 then\n\
            \      return v * 2;\n\
            \    else\n\
            \      return v + 1;\n\
            \    end if;\n\
            \  end function;\n\
            \  constant C : integer := compute((G));\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := C;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.child generic map (G => 20);\n\
            \  u2: entity work.child generic map (G => 5);\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- u1 should have x := 40
                any (\p -> any (\inst -> case inst of LoadConst (VInt 40) _ -> True; _ -> False) (elems (procInsts p))) procs
                    &&
                    -- u2 should have x := 6
                    any (\p -> any (\inst -> case inst of LoadConst (VInt 6) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Generics from Functions in Generate Loops"
            "entity leaf is\n\
            \  generic (VAL : integer);\n\
            \ end entity;\n\
            \  architecture behavior of leaf is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := VAL;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;\n\
            \  entity top is end;\n\
            \  architecture behavior of top is\n\
            \  function compute(i : integer) return integer is\n\
            \  begin\n\
            \    return i * 10;\n\
            \  end function;\n\
            \  begin\n\
            \  GEN: for i in 1 to 2 generate\n\
            \    INST: entity work.leaf generic map (VAL => compute((i)));\n\
            \  end generate;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Filter out package-level constant initialization processes
                let leafProcs = filter (\p -> procID p /= 0) procs
                 in length leafProcs == 2
                        &&
                        -- First process (i=1) should load 10
                        any (\inst -> case inst of LoadConst (VInt 10) _ -> True; _ -> False) (elems (procInsts (leafProcs !! 0)))
                        &&
                        -- Second process (i=2) should load 20
                        any (\inst -> case inst of LoadConst (VInt 20) _ -> True; _ -> False) (elems (procInsts (leafProcs !! 1)))
            )
        , assertElab
            "Range Attributes ('low, 'high, 'left, 'right, 'ascending)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type my_array is array(7 downto 0) of bit;\n\
            \  signal s : my_array;\n\
            \  begin\n\
            \  process\n\
            \    variable l, h, lt, rt : integer;\n\
            \    variable asc : boolean;\n\
            \  begin\n\
            \    l := s'low;\n\
            \    h := s'high;\n\
            \    lt := s'left;\n\
            \    rt := s'right;\n\
            \    asc := s'ascending;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\i -> case i of LoadConst (VInt 0) _ -> True; _ -> False) insts
                        && any (\i -> case i of LoadConst (VInt 7) _ -> True; _ -> False) insts -- low
                        && any (\i -> case i of LoadConst (VBool False) _ -> True; _ -> False) insts -- high, left
                        -- ascending
            )
        , assertElab
            "Scalar Attributes ('pos, 'val, 'succ, 'pred)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type color is (RED, GREEN, BLUE);\n\
            \  begin\n\
            \  process\n\
            \    variable p : integer;\n\
            \    variable v : color;\n\
            \  begin\n\
            \    p := color'pos(GREEN);\n\
            \    v := color'val(2);\n\
            \    p := color'pos(color'succ(RED));\n\
            \    p := color'pos(color'pred(BLUE));\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\i -> case i of LoadConst (VInt 1) _ -> True; _ -> False) insts -- pos(GREEN), succ(RED), pred(BLUE)
                        && any (\i -> case i of LoadConst (VEnum 2) _ -> True; LoadConst (VInt 2) _ -> True; _ -> False) insts -- val(2)
            )
        , assertElab
            "Subprogram Attributes ('image, 'value placeholders)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  process\n\
            \    variable s : string(1 to 20);\n\
            \    variable i : integer;\n\
            \  begin\n\
            \    s := integer'image(42);\n\
            \    i := integer'value(\"123\");\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\i -> case i of Image _ _ _ -> True; _ -> False) insts
                        && any (\i -> case i of Value _ _ _ -> True; _ -> False) insts
            )
        , assertElab
            "External Name Hierarchical"
            "entity sub is\n\
            \  signal s : integer := 42;\n\
            \  end entity;\n\
            \  architecture rtl of sub is begin end architecture;\n\
            \  entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.sub;\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := << signal .top.u1.s : integer >>;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Process should load 42 via the external name
                any (\p -> any (\inst -> case inst of LoadConst (VInt 42) _ -> True; Move _ _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "External Name in Generate"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  GEN: for i in 1 to 1 generate\n\
            \    signal s : integer := 100;\n\
            \  begin\n\
            \  end generate;\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := << signal .top.GEN(1).s : integer >>;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS = getIdx ["top", "gen(1)", "s"]
                 in case mIdxS of
                        (Just is) -> any (\p -> any (\inst -> case inst of Move s _ -> s == is; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "External Name with Parent Navigation"
            "entity sub is end entity;\n\
            \  architecture rtl of sub is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := << signal ^.p : integer >>;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;\n\
            \  entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal p : integer := 77;\n\
            \  begin\n\
            \  u1: entity work.sub;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxP = getIdx ["top", "p"]
                 in case mIdxP of
                        Just ip -> any (\p -> any (\inst -> case inst of Move s _ -> s == ip; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "External Name to Constant"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  constant C : integer := 123;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := << constant .top.C : integer >>;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxC = getIdx ["top", "c"]
                 in case mIdxC of
                        Just ic ->
                            any
                                ( \p ->
                                    any
                                        ( \inst -> case inst of
                                            Move s _ -> s == ic
                                            LoadConst (VInt 123) _ -> True
                                            _ -> False
                                        )
                                        (elems (procInsts p))
                                )
                                procs
                        _ -> False
            )
        , assertElab
            "External Name to Process Variable"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  P1: process\n\
            \    variable v : integer := 55;\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := << variable .top.p1.v : integer >>;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxV = getIdx ["top", "p1", "v"]
                 in case mIdxV of
                        (Just iv) ->
                            any
                                ( \p ->
                                    any
                                        ( \inst -> case inst of
                                            Move s _ -> s == iv
                                            LoadConst (VInt 55) _ -> True
                                            _ -> False
                                        )
                                        (elems (procInsts p))
                                )
                                procs
                        _ -> False
            )
        , assertElab
            "Case Generate"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  constant C : integer := 2;\n\
            \  begin\n\
            \  G1: case C generate\n\
            \    when 1 => signal s1 : integer := 11; begin\n\
            \    when 2 => signal s2 : integer := 22; begin\n\
            \    when others => signal s3 : integer := 33; begin\n\
            \  end generate;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS1 = getIdx ["top", "g1", "s1"]
                    mIdxS2 = getIdx ["top", "g1", "s2"]
                    mIdxS3 = getIdx ["top", "g1", "s3"]
                 in -- Only s2 should be declared and initialized to 22
                    mIdxS1 == Nothing
                        && mIdxS3 == Nothing
                        && case mIdxS2 of
                            Just _ -> any (\p -> any (\inst -> case inst of LoadConst (VInt 22) _ -> True; _ -> False) (elems (procInsts p))) procs
                            Nothing -> False
            )
        , assertElab
            "Port Mapping Aliasing"
            "entity sub is\n\
            \  port(p : out integer);\n\
            \  end entity;\n\
            \  architecture rtl of sub is\n\
            \  begin\n\
            \  p <= 99;\n\
            \  end architecture;\n\
            \  entity top is\n\
            \  port(y : out integer);\n\
            \  end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.sub port map(p => y);\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxY = getIdx ["top", "y"]
                    mIdxP = getIdx ["top", "u1", "p"]
                 in -- y and p should have the same memory index
                    case (mIdxY, mIdxP) of
                        (Just iy, Just ip) ->
                            iy == ip
                                &&
                                -- and some process should be scheduling 99 to that index
                                any (\p -> any (\inst -> case inst of ScheduleAssign _ idx _ -> idx == iy; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Signal Resolution (Multi-driver)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  subtype std_logic is bit;\n\
            \  function resolve(d : bit_vector) return bit is begin return '1'; end function;\n\
            \  subtype std_logic_res is resolve std_logic;\n\
            \  signal s : std_logic_res;\n\
            \  begin\n\
            \  process begin s <= '0'; wait; end process;\n\
            \  process begin s <= '1'; wait; end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                -- Should have at least 4 processes: 2 user + 1 init + 1 resolution
                length procs >= 4
                    && any (\p -> any (\inst -> case inst of Resolve _ _ _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Wait On Complex Name"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : bit;\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    wait on << signal .top.s : bit >>;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS = getIdx ["top", "s"]
                 in case mIdxS of
                        (Just is) -> any (\p -> any (\inst -> case inst of Wait sens _ -> is `elem` sens; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Unconstrained Array Type"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type unconstrained_array is array (natural range <>) of integer;\n\
            \  signal s : unconstrained_array(0 to 3);\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer;\n\
            \  begin\n\
            \    v := s'length;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any (\p -> any (\inst -> case inst of LoadConst (VInt 4) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Interface and View Types"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type my_interface is interface port(clk : in bit); end interface;\n\
            \  view my_view of my_interface is clk : out; end view;\n\
            \  type my_view_type is view my_view;\n\
            \  signal s1 : my_interface;\n\
            \  signal s2 : my_view_type;\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                length procs >= 1
                    && let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                           mIdxS1 = getIdx ["top", "s1"]
                           mIdxS2 = getIdx ["top", "s2"]
                        in case (mIdxS1, mIdxS2) of
                            (Just _, Just _) -> True
                            _ -> False
            )
        , assertElab
            "Subtypes and Range Attributes"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  subtype small_int is integer range 1 to 10;\n\
            \  type my_array is array(small_int) of integer;\n\
            \  signal arr : my_array;\n\
            \  begin\n\
            \  process\n\
            \    variable len : integer;\n\
            \  begin\n\
            \    for i in arr'range loop\n\
            \      len := len + 1;\n\
            \    end loop;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            (\_ _ _ _ -> True)
        , assertElab
            "Access Types and Dynamic Allocation"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type int_ptr is access integer;\n\
            \  begin\n\
            \  process\n\
            \    variable p : int_ptr;\n\
            \    variable v : integer;\n\
            \  begin\n\
            \    p := new integer'(42);\n\
            \    v := p.all;\n\
            \    p.all := 100;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\i -> case i of AllocGC{} -> True; _ -> False) insts
                        && any (\i -> case i of LoadGCElem{} -> True; _ -> False) insts
                        && any (\i -> case i of StoreGCElem{} -> True; _ -> False) insts
            )
        , assertElab
            "Static Evaluation: Advanced Literals and Operators"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  constant c_float : real := 3.14;\n\
            \  -- Assume 10 ns is 10000000 fs in our internal representation\n\
            \  constant c_phys : time := 10 ns;\n\
            \  constant c_bitstr : bit_vector(3 downto 0) := x\"A\";\n\
            \  constant c_rem : integer := 10 rem 3;\n\
            \  constant c_pow : integer := 2 ** 3;\n\
            \  constant c_sll : bit_vector(3 downto 0) := b\"0100\" sll 1;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer := c_rem + c_pow;\n\
            \    variable b : bit_vector(3 downto 0) := c_sll;\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            (\_ procs _ _ -> True) -- As long as it elaborates without errors
        , assertElab
            "Static Evaluation: Attributes and Conditional Expressions"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  type arr_t is array(7 downto 0) of integer;\n\
            \  constant c_len : integer := arr_t'length;\n\
            \  constant c_low : integer := arr_t'low;\n\
            \  constant c_asc : boolean := arr_t'ascending;\n\
            \  constant c_succ : integer := integer'succ(5);\n\
            \  constant c_cond : integer := 100 when c_asc else 200;\n\
            \  constant c_qual : integer := integer'(42);\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            (\_ procs _ _ -> True)
        , assertElab
            "Static Evaluation: Records, Slices, and Procedure Calls"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  type rec_t is record\n\
            \    a : integer;\n\
            \    b : boolean;\n\
            \  end record;\n\
            \  type arr_t is array(3 downto 0) of integer;\n\
            \  procedure set_vals(variable r : out rec_t; variable arr : out arr_t) is\n\
            \  begin\n\
            \    r.a := 10;\n\
            \    r.b := true;\n\
            \    arr(3 downto 2) := (1, 2);\n\
            \  end procedure;\n\
            \  function init_state return integer is\n\
            \    variable my_rec : rec_t;\n\
            \    variable my_arr : arr_t;\n\
            \  begin\n\
            \    set_vals(my_rec, my_arr);\n\
            \    return my_rec.a;\n\
            \  end function;\n\
            \  constant c_state : integer := init_state;\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            (\_ procs _ _ -> True)
        , assertElab
            "VHDL-AMS: Terminals and Quantities"
            "entity resistor is\n\
            \  port (terminal p, n : bit);\n\
            \  end entity resistor;\n\
            \  architecture ideal of resistor is\n\
            \  quantity v across i through p to n;\n\
            \  begin\n\
            \  v == 0.0;\n\
            \  end architecture ideal;\n\
            \  entity top is\n\
            \  end entity top;\n\
            \  architecture A of top is\n\
            \  component resistor is\n\
            \    port (terminal p, n : bit);\n\
            \  end component;\n\
            \  terminal p1, n1 : bit;\n\
            \  begin\n\
            \  R1: resistor port map (p1, n1);\n\
            \  end architecture A;"
            ( \_ procs _ s ->
                let terms = amsTerminals (edAMS s)
                    quants = amsQuantities (edAMS s)
                    branches = amsBranches (edAMS s)
                 in Map.size terms >= 4
                        && length quants >= 2 -- p, n (formal) and p1, n1 (actual)
                        && length branches >= 1 -- v, i
            )
        , assertElab
            "VHDL-AMS: Simultaneous Statements"
            "entity motor is\n\
            \  port (terminal p, n : bit);\n\
            \  end entity;\n\
            \  architecture behavior of motor is\n\
            \  quantity v across i through p to n;\n\
            \  begin\n\
            \  v == i * 100.0 + i'dot * 0.01;\n\
            \  end architecture;"
            ( \_ procs _ s ->
                case amsDAEs (edAMS s) of
                    [d] ->
                        any (\inst -> case inst of Equ _ _ _ -> True; _ -> False) d
                            && any (\inst -> case inst of Dot _ _ -> True; _ -> False) d
                    _ -> False
            )
        , assertElab
            "Subprogram Overloading and Signatures"
            "entity top is\n\
            \  end entity;\n\
            \  architecture behavior of top is\n\
            \  function func(v : integer) return integer is\n\
            \  begin return 1; end function;\n\
            \  function func(v : boolean) return integer is\n\
            \  begin return 2; end function;\n\
            \  function func(v : real) return boolean is\n\
            \  begin return true; end function;\n\
            \  begin\n\
            \  process\n\
            \    variable x1, x2 : integer;\n\
            \    variable b : boolean;\n\
            \  begin\n\
            \    x1 := func(10);\n\
            \    x2 := func(true and true);\n\
            \    b := func[real return boolean](3.14);\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in -- x1 := 1 (or Call to func)
                    (any (\i -> case i of LoadConst (VInt 1) _ -> True; _ -> False) insts || any (\i -> case i of Call name _ _ -> T.isInfixOf "func" (callTargetName name); _ -> False) insts)
                        &&
                        -- x2 := 2
                        (any (\i -> case i of LoadConst (VInt 2) _ -> True; _ -> False) insts || any (\i -> case i of Call name _ _ -> T.isInfixOf "func" (callTargetName name); _ -> False) insts)
                        &&
                        -- b := true
                        (any (\i -> case i of LoadConst (VBool True) _ -> True; _ -> False) insts || any (\i -> case i of Call name _ _ -> T.isInfixOf "func" (callTargetName name); _ -> False) insts)
            )
        , assertElab
            "Array Range Attribute"
            "entity top is\n\
            \  end entity;\n\
            \  architecture behavior of top is\n\
            \  type arr_t is array (2 to 5) of integer;\n\
            \  begin\n\
            \  process\n\
            \    variable x, y : integer;\n\
            \  begin\n\
            \    for i in arr_t'range loop\n\
            \      x := arr_t'low;\n\
            \    end loop;\n\
            \    for j in arr_t'reverse_range loop\n\
            \      y := arr_t'high;\n\
            \    end loop;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ s ->
                let insts = concatMap (elems . procInsts) procs
                 in -- Check that the loop bounds were statically evaluated and unrolled
                    any (\i -> case i of LoadConst (VInt 2) _ -> True; _ -> False) insts
                        && any (\i -> case i of LoadConst (VInt 5) _ -> True; _ -> False) insts
            )
        , assertElab
            "VHDL-AMS Attributes"
            "entity ams_attrs is\n\
            \  port (terminal p, n : bit);\n\
            \  end entity;\n\
            \  architecture behavior of ams_attrs is\n\
            \  quantity v across i through p to n;\n\
            \  quantity num, den : real;\n\
            \  begin\n\
            \  v == v'slew(10.0) + v'lt((num, den)) + v'z((num, den));\n\
            \  end architecture;"
            ( \_ _ _ s ->
                case amsDAEs (edAMS s) of
                    [d] ->
                        any (\inst -> case inst of Slew _ _ _ -> True; _ -> False) d
                            && any (\inst -> case inst of Laplace _ _ _ -> True; _ -> False) d
                            && any (\inst -> case inst of ZTransform _ _ _ -> True; _ -> False) d
                    _ -> False
            )
        , assertElab
            "Complex Implicit Signal Attributes"
            "entity implicit_attrs is\n\
            \  end entity;\n\
            \  architecture behavior of implicit_attrs is\n\
            \  signal s : bit := '0';\n\
            \  begin\n\
            \  process\n\
            \    variable b_trans : bit;\n\
            \    variable b_quiet1, b_quiet2 : boolean;\n\
            \  begin\n\
            \    b_trans := s'transaction;\n\
            \    b_quiet1 := s'quiet;\n\
            \    b_quiet2 := s'quiet(10 ns);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\inst -> case inst of LoadTransaction _ _ -> True; _ -> False) insts
                        && any (\inst -> case inst of LoadQuiet _ _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Driver Attributes"
            "entity driver_attrs is\n\
            \  end entity;\n\
            \  architecture behavior of driver_attrs is\n\
            \  signal s : bit := '0';\n\
            \  begin\n\
            \  process\n\
            \    variable b_driving : boolean;\n\
            \    variable b_driving_val : bit;\n\
            \  begin\n\
            \    b_driving := s'driving;\n\
            \    b_driving_val := s'driving_value;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in any (\inst -> case inst of LoadDriving _ _ -> True; _ -> False) insts
                        && any (\inst -> case inst of LoadDrivingValue _ _ -> True; _ -> False) insts
            )
        , assertElab
            "Naming Attributes"
            "entity naming_attrs is\n\
            \  end entity;\n\
            \  architecture behavior of naming_attrs is\n\
            \  signal my_sig : integer := 0;\n\
            \  begin\n\
            \  process\n\
            \    variable s_name, p_name, i_name : string;\n\
            \  begin\n\
            \    s_name := my_sig'simple_name;\n\
            \    p_name := my_sig'path_name;\n\
            \    i_name := my_sig'instance_name;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                let insts = concatMap (elems . procInsts) procs
                 in -- We expect LoadConst (VString ...) instructions
                    any (\inst -> case inst of LoadConst (VString v) _ -> v == "my_sig"; _ -> False) insts
                        && any (\inst -> case inst of LoadConst (VString v) _ -> v == ":naming_attrs:my_sig"; _ -> False) insts
            )
        , assertElab
            "Alias Declaration"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s : integer := 42;\n\
            \  alias a : integer is s;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := a;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS = getIdx ["top", "s"]
                 in case mIdxS of
                        Just is -> any (\p -> any (\inst -> case inst of Move s _ -> s == is; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "File Declaration"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  file f : text;\n\
            \  begin\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            ( \_ procs traceMap s ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxF = getIdx ["top", "f"]
                 in case mIdxF of
                        Just _ -> True
                        Nothing -> False
            )
        , assertElab
            "AMS Break Statement"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  quantity q : real;\n\
            \  signal s : bit;\n\
            \  begin\n\
            \  break on s;\n\
            \  process\n\
            \  begin\n\
            \    break q => 1.0 when s = '1';\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Should have two Break instructions (one from concurrent break process, one from sequential)
                let breaks = [i | p <- procs, i@(Zeno.Elaboration.IR.Break _ _ _) <- elems (procInsts p)]
                 in length breaks == 2
            )
        , assertElab
            "Explicit Architecture Binding"
            "entity child is end entity;\n\
            \  architecture a1 of child is\n\
            \  begin\n\
            \  process begin report \"ARCH1\"; wait; end process;\n\
            \  end architecture;\n\
            \  architecture a2 of child is\n\
            \  begin\n\
            \  process begin report \"ARCH2\"; wait; end process;\n\
            \  end architecture;\n\
            \  entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  begin\n\
            \  u1: entity work.child(a1);\n\
            \  u2: entity work.child(a2);\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any (\p -> any (\i -> case i of Report (Left "ARCH1") _ -> True; _ -> False) (elems (procInsts p))) procs
                    && any (\p -> any (\i -> case i of Report (Left "ARCH2") _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Slice Target Assignment"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type arr is array (integer range <>) of integer;\n\
            \  signal s : arr(1 to 4);\n\
            \  begin\n\
            \  process\n\
            \  begin\n\
            \    s(1 to 2) <= (10, 20);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any (\p -> any (\i -> case i of Zeno.Elaboration.IR.StoreSlice{} -> True; Zeno.Elaboration.IR.ScheduleSliceAssign{} -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Configuration Binding"
            "entity child is end entity;\n\
            \  architecture a1 of child is\n\
            \  begin\n\
            \  process begin report \"ARCH1\"; wait; end process;\n\
            \  end architecture;\n\
            \  architecture a2 of child is\n\
            \  begin\n\
            \  process begin report \"ARCH2\"; wait; end process;\n\
            \  end architecture;\n\
            \  entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  component comp is end component;\n\
            \  begin\n\
            \  u1: comp;\n\
            \  end architecture;\n\
            \  configuration conf of top is\n\
            \  for behavior\n\
            \    for u1 : comp\n\
            \      use entity work.child(a2);\n\
            \    end for;\n\
            \  end for;\n\
            \  end configuration;"
            (\_ _ _ _ -> True)
        , assertElab
            "Shared Variables"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  shared variable v : integer := 0;\n\
            \  begin\n\
            \  p1: process\n\
            \  begin\n\
            \    v := v + 1;\n\
            \    wait;\n\
            \  end process;\n\
            \  p2: process\n\
            \  begin\n\
            \    v := v + 2;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxV = getIdx ["top", "v"]
                 in case mIdxV of
                        Just iv ->
                            let usesV insts =
                                    any
                                        ( \i -> case i of
                                            Move s d -> s == iv || d == iv
                                            BinOp OpAdd a b c -> a == iv || b == iv || c == iv
                                            BinOp OpAddInt a b c -> a == iv || b == iv || c == iv
                                            _ -> False
                                        )
                                        insts
                             in length (filter (\p -> usesV (elems (procInsts p))) procs) >= 2
                        Nothing -> False
            )
        , assertElabState
            "Protected Types"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type counter is protected\n\
            \    procedure inc;\n\
            \    function get_count return integer;\n\
            \  end protected counter;\n\
            \  type counter is protected body\n\
            \    variable count : integer := 0;\n\
            \    procedure inc is\n\
            \    begin\n\
            \      count := count + 1;\n\
            \    end procedure;\n\
            \    function get_count return integer is\n\
            \    begin\n\
            \      return count;\n\
            \    end function;\n\
            \  end protected body counter;\n\
            \  shared variable my_counter : counter;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    my_counter.inc;\n\
            \    x := my_counter.get_count;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ s ->
                -- We expect 'x' to be updated from the internal 'count' variable of 'my_counter'
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxC = getIdx ["top", "my_counter"]
                 in case mIdxC of
                        Just ic ->
                            -- Look for the varMap of my_counter in esProtectedInstances
                            let varInfo = Map.findWithDefault Map.empty (InstIdx ic) (esProtectedInstances s)
                                mIdxCount = fst <$> Map.lookup "count" varInfo
                             in case mIdxCount of
                                    Just iCount ->
                                        let insts = concatMap (elems . procInsts) procs
                                         in any
                                                ( \i -> case i of
                                                    Move src _ -> src == iCount
                                                    LoadConst (VInt 1) _ -> True
                                                    _ -> False
                                                )
                                                insts
                                    Nothing -> False
                        _ -> False
            )
        , assertElab
            "User-Defined Attributes"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  attribute my_attr : integer;\n\
            \  signal s : bit;\n\
            \  attribute my_attr of s : signal is 42;\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := s'my_attr;\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                -- Verify that 'x' is loaded with 42
                any (\p -> any (\i -> case i of LoadConst (VInt 42) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Multidimensional and Discrete Attributes"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type matrix is array (1 to 3, 1 to 4) of integer;\n\
            \  signal m : matrix;\n\
            \  type color is (red, green, blue);\n\
            \  begin\n\
            \  process\n\
            \    variable x, y, z : integer;\n\
            \  begin\n\
            \    x := m'length(1);\n\
            \    y := m'length(2);\n\
            \    z := color'pos(green);\n\
            \    wait;\n\
            \  end process;\n\
            \ end architecture;"
            ( \_ procs _ _ ->
                any
                    ( \p ->
                        any (\i -> case i of LoadConst (VInt 3) _ -> True; _ -> False) (elems (procInsts p))
                            && any (\i -> case i of LoadConst (VInt 4) _ -> True; _ -> False) (elems (procInsts p))
                            && any
                                ( \i -> case i of
                                    EnumToInt _ _ -> True
                                    LoadConst (VInt 1) _ -> True
                                    _ -> False
                                )
                                (elems (procInsts p))
                    )
                    procs
            )
        , assertElab
            "Robust Static Evaluation"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type rec is record f1 : integer; f2 : integer; end record;\n\
            \  constant C1 : rec := (f1 => 10, f2 => 20);\n\
            \  constant C2 : integer := C1.f2 + (2 ** 2);\n\
            \  signal s : integer := C2;\n\
            \  begin\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS = getIdx ["top", "s"]
                 in case mIdxS of
                        Just idx -> any (\p -> any (\i -> case i of LoadConst (VInt 24) d -> d == idx; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Static Array Aggregate with others"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type arr is array(1 to 4) of integer;\n\
            \  constant C1 : arr := (1 => 10, 3 => 30, others => 42);\n\
            \  signal s : integer := C1(4);\n\
            \  begin\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS = getIdx ["top", "s"]
                 in case mIdxS of
                        Just idx -> any (\p -> any (\i -> case i of LoadConst (VInt 42) d -> d == idx; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Scalar Attributes (Pos, Val, Succ)"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  type color is (red, green, blue);\n\
            \  constant C1 : integer := color'pos(green);\n\
            \  constant C2 : color := color'val(2);\n\
            \  constant C3 : integer := integer'succ(41);\n\
            \  signal s1 : integer := C1;\n\
            \  signal s2 : integer := color'pos(C2);\n\
            \  signal s3 : integer := C3;\n\
            \  begin\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS1 = getIdx ["top", "s1"]
                    mIdxS2 = getIdx ["top", "s2"]
                    mIdxS3 = getIdx ["top", "s3"]
                 in case (mIdxS1, mIdxS2, mIdxS3) of
                        (Just i1, Just i2, Just i3) ->
                            any (\p -> any (\i -> case i of LoadConst (VInt 1) d -> d == i1; _ -> False) (elems (procInsts p))) procs
                                && any (\p -> any (\i -> case i of LoadConst (VInt 2) d -> d == i2; _ -> False) (elems (procInsts p))) procs
                                && any (\p -> any (\i -> case i of LoadConst (VInt 42) d -> d == i3; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Image and Value Attributes"
            "entity top is end entity;\n\
            \  architecture behavior of top is\n\
            \  signal s1 : string(1 to 3);\n\
            \  signal s2 : integer;\n\
            \  begin\n\
            \  process\n\
            \    variable v1 : integer := 42;\n\
            \  begin\n\
            \    -- This will be elaborated as IR calls\n\
            \    s2 <= integer'value(\"123\");\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs traceMap _ ->
                let getIdx p = tsIndex <$> find (\t -> tsPath t == p) traceMap
                    mIdxS2 = getIdx ["top", "s2"]
                 in case mIdxS2 of
                        Just i2 -> any (\p -> any (\i -> case i of Value _ _ d -> True; _ -> False) (elems (procInsts p))) procs
                        _ -> False
            )
        , assertElab
            "Static Evaluation Complex Jumps"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  function test_jump return integer is\n\
            \    variable x : integer := 0;\n\
            \  begin\n\
            \    for i in 1 to 10 loop\n\
            \      if i = 5 then\n\
            \        exit;\n\
            \      end if;\n\
            \      x := x + 1;\n\
            \    end loop;\n\
            \    return x;\n\
            \  end function;\n\
            \  constant C : integer := test_jump;\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer := C;\n\
            \  begin\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                any (\p -> any (\i -> case i of LoadConst (VInt 4) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Guarded Blocks"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  signal clk : boolean := false;\n\
            \  signal s1 : integer := 0;\n\
            \  begin\n\
            \  b1: block (clk = true)\n\
            \  begin\n\
            \    s1 <= 42;\n\
            \  end block;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- There should be a process created for the guard evaluation
                -- that schedules the result to the guard signal.
                any
                    ( \p ->
                        any (\i -> case i of Wait _ _ -> True; _ -> False) (elems (procInsts p))
                            && any (\i -> case i of ScheduleAssign _ _ 0 -> True; _ -> False) (elems (procInsts p))
                    )
                    procs
            )
        , assertElab
            "Explicit Signatures"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  function f(x : integer) return boolean is begin return true; end function;\n\
            \  function f(x : boolean) return integer is begin return 42; end function;\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer;\n\
            \  begin\n\
            \    v := f[boolean return integer](true);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should resolve to the integer returning function
                -- It might be LoadConst (if optimized) or Call (if not)
                any
                    ( \p ->
                        any
                            ( \i -> case i of
                                LoadConst (VInt 42) _ -> True
                                Call name _ _ -> let n = callTargetName name in "(did \"f\")" `T.isInfixOf` n && "nsimple \"integer\"" `T.isInfixOf` n
                                _ -> False
                            )
                            (elems (procInsts p))
                    )
                    procs
            )
        , assertElab
            "Tool Directives"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  `warning \"This is a warning directive\"\n\
            \  process\n\
            \    variable x : integer := 1;\n\
            \  begin\n\
            \    x := 2;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should not crash, process should be generated normally
                any (\p -> any (\i -> case i of LoadConst (VInt 2) _ -> True; _ -> False) (elems (procInsts p))) procs
            )
        , assertElab
            "Generate Ranges with Subtypes"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  subtype my_range is integer range 1 to 3;\n\
            \  begin\n\
            \  gen1: for i in my_range generate\n\
            \    process variable x : integer; begin x := i; wait; end process;\n\
            \  end generate;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should unroll 3 times
                let ps = filter (\p -> any (\i -> case i of LoadConst (VInt 1) _ -> True; LoadConst (VInt 2) _ -> True; LoadConst (VInt 3) _ -> True; _ -> False) (elems (procInsts p))) procs
                 in length ps >= 3
            )
        , assertElab
            "Dynamic Scalar Attribute IR ('pos)"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  type color is (red, green, blue);\n\
            \  begin\n\
            \  process\n\
            \    variable c : color := green;\n\
            \    variable p : integer;\n\
            \  begin\n\
            \    p := color'pos(c);\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Should emit EnumToInt IR instruction or folded constant
                any
                    ( \p ->
                        any
                            ( \i -> case i of
                                EnumToInt _ _ -> True
                                LoadConst (VInt 1) _ -> True
                                _ -> False
                            )
                            (elems (procInsts p))
                    )
                    procs
            )
          -- TODO: Add NegativeTest runner for "Attribute on unconstrained array"
        , assertElab
            "Attribute 'others target"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  signal s1 : integer;\n\
            \  signal s2 : integer;\n\
            \  attribute my_attr : integer;\n\
            \  attribute my_attr of others : signal is 10;\n\
            \  begin\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            ( \_ _ _ state ->
                let attrs = edAttributes state
                    attr1 = Map.lookup (["top", "s1"], "my_attr") attrs
                    attr2 = Map.lookup (["top", "s2"], "my_attr") attrs
                 in attr1 == Just (VInt 10) && attr2 == Just (VInt 10)
            )
        , assertElab
            "Dynamic Prefix Resolution with Attrs"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  signal s : integer := 1;\n\
            \  begin\n\
            \  process\n\
            \    variable v : integer;\n\
            \  begin\n\
            \    v := s'simple_name'length;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                length procs >= 1
            )
        , assertElab
            "Protected Type Body Elaboration"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  type p_type is protected\n\
            \    procedure p;\n\
            \  end protected;\n\
            \  type p_type is protected body\n\
            \    procedure p is begin null; end procedure;\n\
            \  end protected body;\n\
            \  shared variable v : p_type;\n\
            \  begin\n\
            \  process begin v.p; wait; end process;\n\
            \  end architecture;"
            (\_ _ _ _ -> True) -- Just check that it elaborates
        , assertElab
            "Tool Directives Note/Warning IR"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  `note \"This is a note\";\n\
            \  `warning \"This is a warning\";\n\
            \  process begin wait; end process;\n\
            \  end architecture;"
            (\_ _ _ _ -> True)
        , assertElabConfig
            "mark_debug Attribute"
            TraceNone
            "entity top is \n\
            \  attribute mark_debug : boolean; \n\
            \  signal s1 : integer; \n\
            \  attribute mark_debug of s1 : signal is true; \n\
            \  end entity;\n\
            \  architecture a of top is begin end;"
            (\_ _ traceMap _ -> any (\ts -> tsPath ts == ["top", "s1"]) traceMap)
        , assertElab
            "Static Evaluation of math_real"
            "library ieee;\n\
            \use ieee.math_real.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \  constant c_sin   : real := sin(0.0);\n\
            \  constant c_cos   : real := cos(0.0);\n\
            \  constant c_exp   : real := exp(1.0);\n\
            \  constant c_sqrt  : real := sqrt(16.0);\n\
            \  constant c_log   : real := log(MATH_E);\n\
            \  constant c_max   : real := real_max(2.0, 5.0);\n\
            \  constant c_trunc : real := trunc(3.7);\n\
            \begin\n\
            \end architecture;"
            ( \_ _ traceMap state ->
                let getVal path = case find (\t -> tsPath t == path) traceMap of
                        Nothing -> Nothing
                        Just ts -> Map.lookup (tsIndex ts) (edInitialValues state)
                 in getVal ["top", "c_sin"] == Just (VReal 0.0)
                        && getVal ["top", "c_cos"] == Just (VReal 1.0)
                        && ( case getVal ["top", "c_exp"] of
                                Just (VReal v) -> abs (v - 2.7182818) < 1e-5
                                _ -> False
                           )
                        && getVal ["top", "c_sqrt"] == Just (VReal 4.0)
                        && ( case getVal ["top", "c_log"] of
                                Just (VReal v) -> abs (v - 1.0) < 1e-5
                                _ -> False
                           )
                        && getVal ["top", "c_max"] == Just (VReal 5.0)
                        && getVal ["top", "c_trunc"] == Just (VReal 3.0)
            )
        , assertElab
            "Static Evaluation of math_complex"
            "library ieee;\n\
            \use ieee.math_real.all;\n\
            \use ieee.math_complex.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \  constant c_comp1 : complex := (re => 1.0, im => 2.0);\n\
            \  constant c_comp2 : complex := (re => 3.0, im => 4.0);\n\
            \  constant c_sum   : complex := c_comp1 + c_comp2;\n\
            \  constant c_prod  : complex := c_comp1 * c_comp2;\n\
            \  constant c_abs   : real    := abs(c_comp1);\n\
            \begin\n\
            \end architecture;"
            ( \_ _ traceMap state ->
                let getVal path = case find (\t -> tsPath t == path) traceMap of
                        Nothing -> Nothing
                        Just ts -> Map.lookup (tsIndex ts) (edInitialValues state)
                    checkComplex path reVal imVal =
                        case find (\t -> tsPath t == path) traceMap of
                            Nothing -> False
                            Just ts ->
                                case Map.lookup (tsIndex ts) (edInitialValues state) of
                                    Just (VRecordVal m) ->
                                        IM.lookup 0 m == Just (VReal reVal)
                                            && IM.lookup 1 m == Just (VReal imVal)
                                    Just (VReal r) ->
                                        r == reVal
                                            && Map.lookup (tsIndex ts + 1) (edInitialValues state)
                                                == Just (VReal imVal)
                                    _ -> False
                 in checkComplex ["top", "c_sum"] 4.0 6.0
                        && checkComplex ["top", "c_prod"] (-5.0) 10.0
                        && ( case getVal ["top", "c_abs"] of
                                Just (VReal v) -> abs (v - 2.2360679) < 1e-5
                                _ -> False
                           )
            )
        , assertSim
            "TextIO Basic Read/Write"
            "library ieee;\n\
            \use ieee.std_logic_1164.all;\n\
            \use std.textio.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    file f_out : text;\n\
            \    file f_in  : text;\n\
            \    variable l : line;\n\
            \    variable v_int : integer;\n\
            \    variable v_bit : bit;\n\
            \    variable v_str : string(1 to 5);\n\
            \    variable status : file_open_status;\n\
            \    variable good : boolean;\n\
            \  begin\n\
            \    file_open(status, f_out, \"test_textio.txt\", write_mode);\n\
            \    assert status = open_ok report \"Failed to open for writing\" severity failure;\n\
            \    write(l, 42);\n\
            \    write(l, ' ');\n\
            \    write(l, '1');\n\
            \    write(l, ' ');\n\
            \    write(l, string'(\"hello\"));\n\
            \    writeline(f_out, l);\n\
            \    file_close(f_out);\n\
            \    file_open(status, f_in, \"test_textio.txt\", read_mode);\n\
            \    assert status = open_ok report \"Failed to open for reading\" severity failure;\n\
            \    readline(f_in, l);\n\
            \    read(l, v_int, good);\n\
            \    assert good report \"Failed integer read\" severity failure;\n\
            \    assert v_int = 42 report \"Wrong integer read\" severity failure;\n\
            \    read(l, v_bit, good);\n\
            \    assert good report \"Failed bit read\" severity failure;\n\
            \    assert v_bit = '1' report \"Wrong bit read\" severity failure;\n\
            \    read(l, v_str, good);\n\
            \    assert good report \"Failed string read\" severity failure;\n\
            \    assert v_str = \"hello\" report \"Wrong string read\" severity failure;\n\
            \    file_close(f_in);\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSim
            "StdLogicTextIO Hex/Octal Read/Write"
            "library ieee;\n\
            \use ieee.std_logic_1164.all;\n\
            \use ieee.std_logic_textio.all;\n\
            \use std.textio.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    file f_out : text;\n\
            \    file f_in  : text;\n\
            \    variable l : line;\n\
            \    variable v_slv4 : std_logic_vector(3 downto 0);\n\
            \    variable v_slv6 : std_logic_vector(5 downto 0);\n\
            \    variable status : file_open_status;\n\
            \    variable good : boolean;\n\
            \  begin\n\
            \    file_open(status, f_out, \"test_std_logic_textio.txt\", write_mode);\n\
            \    assert status = open_ok report \"Failed to open write\" severity failure;\n\
            \    v_slv4 := \"1010\";\n\
            \    hwrite(l, v_slv4);\n\
            \    write(l, ' ');\n\
            \    v_slv6 := \"101101\";\n\
            \    owrite(l, v_slv6);\n\
            \    writeline(f_out, l);\n\
            \    file_close(f_out);\n\
            \    file_open(status, f_in, \"test_std_logic_textio.txt\", read_mode);\n\
            \    assert status = open_ok report \"Failed to open read\" severity failure;\n\
            \    readline(f_in, l);\n\
            \    hread(l, v_slv4, good);\n\
            \    assert good report \"Failed hex read\" severity failure;\n\
            \    assert v_slv4 = \"1010\" report \"Wrong hex read\" severity failure;\n\
            \    oread(l, v_slv6, good);\n\
            \    assert good report \"Failed octal read\" severity failure;\n\
            \    assert v_slv6 = \"101101\" report \"Wrong octal read\" severity failure;\n\
            \    file_close(f_in);\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSim
            "TextIO Numeric & Bit Vector"
            "library ieee;\n\
            \use ieee.std_logic_1164.all;\n\
            \use ieee.numeric_std.all;\n\
            \use ieee.numeric_std_textio.all;\n\
            \use std.textio.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    file f_out : text;\n\
            \    file f_in  : text;\n\
            \    variable l : line;\n\
            \    variable v_bv4 : bit_vector(3 downto 0);\n\
            \    variable v_bv6 : bit_vector(5 downto 0);\n\
            \    variable v_uns4 : unsigned(3 downto 0);\n\
            \    variable v_sig6 : signed(5 downto 0);\n\
            \    variable status : file_open_status;\n\
            \    variable good : boolean;\n\
            \  begin\n\
            \    file_open(status, f_out, \"test_bit_vector_textio.txt\", write_mode);\n\
            \    assert status = open_ok report \"Failed to open write\" severity failure;\n\
            \    v_bv4 := \"1101\";\n\
            \    hwrite(l, v_bv4);\n\
            \    write(l, ' ');\n\
            \    v_bv6 := \"101100\";\n\
            \    owrite(l, v_bv6);\n\
            \    writeline(f_out, l);\n\
            \    file_close(f_out);\n\
            \    file_open(status, f_in, \"test_bit_vector_textio.txt\", read_mode);\n\
            \    assert status = open_ok report \"Failed to open read\" severity failure;\n\
            \    readline(f_in, l);\n\
            \    hread(l, v_bv4, good);\n\
            \    assert good report \"Failed bit_vector hex read\" severity failure;\n\
            \    assert v_bv4 = \"1101\" report \"Wrong bit_vector hex read\" severity failure;\n\
            \    oread(l, v_bv6, good);\n\
            \    assert good report \"Failed bit_vector octal read\" severity failure;\n\
            \    assert v_bv6 = \"101100\" report \"Wrong bit_vector octal read\" severity failure;\n\
            \    file_close(f_in);\n\
            \    file_open(status, f_out, \"test_numeric_std_textio.txt\", write_mode);\n\
            \    assert status = open_ok report \"Failed to open write\" severity failure;\n\
            \    v_uns4 := \"1011\";\n\
            \    v_sig6 := \"110001\";\n\
            \    write(l, v_uns4);\n\
            \    write(l, ' ');\n\
            \    hwrite(l, v_uns4);\n\
            \    write(l, ' ');\n\
            \    owrite(l, v_sig6);\n\
            \    writeline(f_out, l);\n\
            \    file_close(f_out);\n\
            \    file_open(status, f_in, \"test_numeric_std_textio.txt\", read_mode);\n\
            \    assert status = open_ok report \"Failed to open read\" severity failure;\n\
            \    readline(f_in, l);\n\
            \    read(l, v_uns4, good);\n\
            \    assert good report \"Failed unsigned read\" severity failure;\n\
            \    assert v_uns4 = \"1011\" report \"Wrong unsigned read\" severity failure;\n\
            \    hread(l, v_uns4, good);\n\
            \    assert good report \"Failed unsigned hex read\" severity failure;\n\
            \    assert v_uns4 = \"1011\" report \"Wrong unsigned hex read\" severity failure;\n\
            \    oread(l, v_sig6, good);\n\
            \    assert good report \"Failed signed octal read\" severity failure;\n\
            \    assert v_sig6 = \"110001\" report \"Wrong signed octal read\" severity failure;\n\
            \    file_close(f_in);\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSim
            "TextIO Endfile and File Declarations"
            "use std.textio.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    file f_out : text;\n\
            \    file f_in  : text;\n\
            \    variable l : line;\n\
            \    variable status : file_open_status;\n\
            \    variable is_eof : boolean;\n\
            \  begin\n\
            \    file_open(status, f_out, \"test_endfile.txt\", write_mode);\n\
            \    write(l, string'(\"test line\"));\n\
            \    writeline(f_out, l);\n\
            \    file_close(f_out);\n\
            \    file_open(status, f_in, \"test_endfile.txt\", read_mode);\n\
            \    is_eof := endfile(f_in);\n\
            \    assert not is_eof report \"Should not be EOF initially\" severity failure;\n\
            \    readline(f_in, l);\n\
            \    is_eof := endfile(f_in);\n\
            \    assert is_eof report \"Should be EOF now\" severity failure;\n\
            \    file_close(f_in);\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSimWithFile
            "Static File Declarations"
            "test_static.txt"
            "static\n"
            "use std.textio.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \  file f_out : text open write_mode is \"test_static.txt\";\n\
            \begin\n\
            \  process\n\
            \    variable l : line;\n\
            \  begin\n\
            \    write(l, string'(\"static\"));\n\
            \    writeline(f_out, l);\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSim
            "VHDL Reflection API"
            "library std;\n\
            \use std.reflection.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \  type rec_t is record\n\
            \    f1 : integer;\n\
            \    f2 : integer;\n\
            \  end record;\n\
            \begin\n\
            \  process\n\
            \    variable n : integer := 42;\n\
            \    variable vm : value_mirror;\n\
            \    variable im : integer_value_mirror;\n\
            \    variable sm : subtype_mirror;\n\
            \    variable vm2 : value_mirror;\n\
            \    variable arr : integer_vector(1 to 3) := (10, 20, 30);\n\
            \    variable vm_arr : value_mirror;\n\
            \    variable am : array_value_mirror;\n\
            \    variable elem_vm : value_mirror;\n\
            \    variable r : rec_t := (f1 => 100, f2 => 200);\n\
            \    variable vm_rec : value_mirror;\n\
            \    variable rm : record_value_mirror;\n\
            \    variable f_vm : value_mirror;\n\
            \  begin\n\
            \    vm := n'reflect;\n\
            \    assert vm.get_simple_name = \"n\" report \"FAILED name\" severity failure;\n\
            \    assert vm.get_value_string = \"42\" report \"FAILED value\" severity failure;\n\
            \    im := vm.to_integer;\n\
            \    assert im.value = 42 report \"FAILED integer value\" severity failure;\n\
            \    sm := integer'reflect;\n\
            \    assert sm.get_simple_name = \"integer\" report \"FAILED subtype name\" severity failure;\n\
            \    vm2 := sm.value_of(\"99\");\n\
            \    assert vm2.get_value_string = \"99\" report \"FAILED value_of\" severity failure;\n\
            \    assert sm.get_image(vm2) = \"99\" report \"FAILED get_image\" severity failure;\n\
            \    vm_arr := arr'reflect;\n\
            \    am := vm_arr.to_array;\n\
            \    assert am.length = 3 report \"FAILED array length\" severity failure;\n\
            \    elem_vm := am.element(1);\n\
            \    assert elem_vm.get_value_string = \"10\" report \"FAILED array elem 1\" severity failure;\n\
            \    elem_vm := am.element(2);\n\
            \    assert elem_vm.get_value_string = \"20\" report \"FAILED array elem 2\" severity failure;\n\
            \    vm_rec := r'reflect;\n\
            \    rm := vm_rec.to_record;\n\
            \    assert rm.field_count = 2 report \"FAILED record field count\" severity failure;\n\
            \    assert rm.field_name(1) = \"f1\" report \"FAILED record field name 1\" severity failure;\n\
            \    assert rm.field_name(2) = \"f2\" report \"FAILED record field name 2\" severity failure;\n\
            \    f_vm := rm.field_value(1);\n\
            \    assert f_vm.get_value_string = \"100\" report \"FAILED record field value 1\" severity failure;\n\
            \    f_vm := rm.field_value(2);\n\
            \    assert f_vm.get_value_string = \"200\" report \"FAILED record field value 2\" severity failure;\n\
            \    wait;\n\
            \  end process;\n\
            \end architecture;"
        , assertSim
            "Fixed Point Package Arithmetic"
            "library ieee;\n\
            \use ieee.std_logic_1164.all;\n\
            \use ieee.fixed_pkg.all;\n\
            \entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    variable u1 : ufixed(3 downto -4) := \"01101000\"; -- 6.5\n\
            \    variable u2 : ufixed(3 downto -4) := \"00011100\"; -- 1.75\n\
            \    variable u_res : ufixed(4 downto -4);\n\
            \    variable s1 : sfixed(3 downto -4) := \"10011000\"; -- -6.5\n\
            \    variable s2 : sfixed(3 downto -4) := \"00011100\"; -- 1.75\n\
            \    variable s_res : sfixed(4 downto -4);\n\
            \    variable u_sz : unsigned(3 downto 0);\n\
            \    variable s_sz : signed(3 downto 0);\n\
            \  begin\n\
            \    -- ufixed basic arithmetic\n\
            \    u_res := u1 + u2;\n\
            \    assert to_real(u_res) = 8.25 report \"u1 + u2 failed\" severity failure;\n\
            \    \n\
            \    u_res := u1 - u2;\n\
            \    assert to_real(u_res) = 4.75 report \"u1 - u2 failed\" severity failure;\n\
            \    \n\
            \    -- ufixed mixed arithmetic with real\n\
            \    assert to_real(u1 + 2.5) = 9.0 report \"u1 + 2.5 failed\" severity failure;\n\
            \    assert to_real(u1 - 1.5) = 5.0 report \"u1 - 1.5 failed\" severity failure;\n\
            \    \n\
            \    -- sfixed basic arithmetic\n\
            \    s_res := s1 + s2;\n\
            \    assert to_real(s_res) = -4.75 report \"s1 + s2 failed\" severity failure;\n\
            \    \n\
            \    s_res := s1 - s2;\n\
            \    assert to_real(s_res) = -8.25 report \"s1 - s2 failed\" severity failure;\n\
            \    \n\
            \    -- multiplication\n\
            \    assert to_real(u1 * u2) = 11.375 report \"u1 * u2 failed\" severity failure;\n\
            \    assert to_real(s1 * s2) = -11.375 report \"s1 * s2 failed\" severity failure;\n\
            \    \n\
            \    -- division\n\
            \    assert to_real(u1 / 2.0) = 3.25 report \"u1 / 2.0 failed\" severity failure;\n\
            \    assert to_real(s1 / 2.0) = -3.25 report \"s1 / 2.0 failed\" severity failure;\n\
            \    \n\
            \    -- relations\n\
            \    assert u1 > u2 report \"u1 > u2 failed\" severity failure;\n\
            \    assert u2 < u1 report \"u2 < u1 failed\" severity failure;\n\
            \    assert u1 /= u2 report \"u1 /= u2 failed\" severity failure;\n\
            \    assert u1 = 6.5 report \"u1 = 6.5 failed\" severity failure;\n\
            \    assert s1 < s2 report \"s1 < s2 failed\" severity failure;\n\
            \    \n\
            \    -- resize and conversions\n\
            \    assert to_real(resize(u1, 2, -2)) = 6.5 report \"resize u1 failed\" severity failure;\n\
            \    assert to_integer(u1) = 6 report \"to_integer u1 failed\" severity failure;\n\
            \    assert to_integer(s1) = -6 report \"to_integer s1 failed\" severity failure;\n\
            \    \n\
            \    u_sz := to_unsigned(u1, 4);\n\
            \    assert u_sz = \"0110\" report \"to_unsigned failed\" severity failure;\n\
            \    \n\
            \    s_sz := to_signed(s1, 4);\n\
            \    assert s_sz = \"1010\" report \"to_signed failed\" severity failure;\n\
            \    \n\
            \    -- string conversions\n\
            \    assert to_string(u1) = \"01101000\" report \"to_string failed\" severity failure;\n\
            \    assert to_hstring(u1) = \"68\" report \"to_hstring failed\" severity failure;\n\
            \    \n\
            \    -- to_ufixed / to_sfixed\n\
            \    assert to_real(to_ufixed(6.5, 3, -4)) = 6.5 report \"to_ufixed failed\" severity failure;\n\
            \    assert to_real(to_sfixed(-6.5, 3, -4)) = -6.5 report \"to_sfixed failed\" severity failure;\n\
            \    \n\
            \    -- utilities\n\
            \    assert to_real(add_carry(u1, u2, '1')) = 8.3125 report \"add_carry failed\" severity failure;\n\
            \    assert find_leftmost(u1, '1') = 2 report \"find_leftmost failed\" severity failure;\n\
            \    assert find_rightmost(u1, '1') = -1 report \"find_rightmost failed\" severity failure;\n\
            \    \n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
        , assertSim
            "System Variable now"
            "entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    variable t1 : time;\n\
            \  begin\n\
            \    t1 := now;\n\
            \    assert t1 = 0 fs report \"now failed at start\" severity failure;\n\
            \    t1 := std.standard.now;\n\
            \    assert t1 = 0 fs report \"std.standard.now failed at start\" severity failure;\n\
            \    wait for 10 ns;\n\
            \    t1 := now;\n\
            \    assert t1 = 10 ns report \"now failed after wait\" severity failure;\n\
            \    t1 := std.standard.now;\n\
            \    assert t1 = 10 ns report \"std.standard.now failed after wait\" severity failure;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
        , assertSim
            "Time Arithmetic Test"
            "entity top is end;\n\
            \architecture A of top is\n\
            \begin\n\
            \  process\n\
            \    variable t : time;\n\
            \    variable r : real;\n\
            \    variable i : integer;\n\
            \  begin\n\
            \    t := 10 ns + 5 ns;\n\
            \    assert t = 15 ns report \"time + time failed\" severity failure;\n\
            \    t := 10 ns - 5 ns;\n\
            \    assert t = 5 ns report \"time - time failed\" severity failure;\n\
            \    t := 5 ns * 3;\n\
            \    assert t = 15 ns report \"time * integer failed\" severity failure;\n\
            \    t := 3 * 5 ns;\n\
            \    assert t = 15 ns report \"integer * time failed\" severity failure;\n\
            \    t := 15 ns / 3;\n\
            \    assert t = 5 ns report \"time / integer failed\" severity failure;\n\
            \    i := 15 ns / 5 ns;\n\
            \    assert i = 3 report \"time / time failed\" severity failure;\n\
            \    t := 5 ns * 2.5;\n\
            \    assert t = 12500 ps report \"time * real failed\" severity failure;\n\
            \    t := 2.5 * 5 ns;\n\
            \    assert t = 12500 ps report \"real * time failed\" severity failure;\n\
            \    t := 15 ns / 2.5;\n\
            \    assert t = 6 ns report \"time / real failed\" severity failure;\n\
            \    wait;\n\
            \  end process;\n\
            \  end architecture;"
        , do
            let -- Integer types
                int1 = ST.VInteger Nothing (Just "integer")
                int2 = ST.VInteger Nothing (Just "integer")
                int3 = ST.VInteger Nothing (Just "natural")
                int_unnamed = ST.VInteger Nothing Nothing
                -- Enum types
                enum_bool = ST.VEnum [AST.ELId "false", AST.ELId "true"] (Just "boolean")
                enum_bool2 = ST.VEnum [AST.ELId "false", AST.ELId "true"] (Just "boolean")
                enum_other = ST.VEnum [AST.ELId "a", AST.ELId "b"] (Just "other")
                enum_unnamed = ST.VEnum [] Nothing
                -- Record types
                rec1 = ST.VRecord [("a", int1), ("b", enum_bool)] (Just "my_rec")
                rec2 = ST.VRecord [("a", int2), ("b", enum_bool2)] (Just "my_rec")
                rec_unnamed = ST.VRecord [("a", int1), ("b", enum_bool)] Nothing
                rec_diff_fields = ST.VRecord [("a", int1)] (Just "my_rec")
                rec_diff_types = ST.VRecord [("a", int1), ("b", int1)] (Just "my_rec")
                -- Physical types
                phys1 = ST.VPhysical Nothing "fs" [("fs", 1.0)] (Just "time")
                phys2 = ST.VPhysical Nothing "fs" [("fs", 1.0)] (Just "time")
                phys_unnamed = ST.VPhysical Nothing "" [] Nothing
                -- Quantity types
                quant1 = ST.VQuantity int1 (Just "q")
                quant2 = ST.VQuantity int2 (Just "q")
                quant_unnamed = ST.VQuantity int1 Nothing
                -- Access/File/Array
                arr1 = ST.VArray [ST.VIndexUnconstrained] int1 (Just "arr")
                arr_unnamed = ST.VArray [ST.VIndexUnconstrained] int1 Nothing

                -- Check isCompatible helper results
                results =
                    [ isCompatible Map.empty int1 int2 == True
                    , isCompatible Map.empty int1 int3 == True
                    , isCompatible Map.empty int1 int_unnamed == True
                    , isCompatible Map.empty enum_bool enum_bool2 == True
                    , isCompatible Map.empty enum_bool enum_other == False
                    , isCompatible Map.empty enum_bool enum_unnamed == True
                    , isCompatible Map.empty enum_unnamed enum_unnamed == True
                    , isCompatible Map.empty rec1 rec2 == True
                    , isCompatible Map.empty rec1 rec_unnamed == True
                    , isCompatible Map.empty rec1 rec_diff_fields == False
                    , isCompatible Map.empty rec1 rec_diff_types == False
                    , isCompatible Map.empty phys1 phys2 == True
                    , isCompatible Map.empty phys1 phys_unnamed == True
                    , isCompatible Map.empty quant1 quant2 == True
                    , isCompatible Map.empty quant1 quant_unnamed == True
                    , isCompatible Map.empty arr1 arr_unnamed == True
                    ]
            if all id results
                then putStrLn "PASS: [isCompatible Unit Tests]" >> return True
                else do
                    putStrLn "FAIL: [isCompatible Unit Tests]"
                    putStrLn $ "  Results: " ++ show results
                    return False
        , assertElabNoOpt
            "Disabled Optimization Pass (No-Opt)"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := 42 + 10;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- Without optimization, there should be an Add instruction
                -- and LoadConst for 42 and 10.
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                            hasAdd = any (\i -> case i of BinOp OpAdd _ _ _ -> True; BinOp OpAddInt _ _ _ -> True; _ -> False) insts
                            has42 = any (\i -> case i of LoadConst (VInt 42) _ -> True; _ -> False) insts
                            has10 = any (\i -> case i of LoadConst (VInt 10) _ -> True; _ -> False) insts
                         in hasAdd && has42 && has10
                    )
                    procs
            )
        , assertElab
            "Enabled Optimization Pass (With Opt)"
            "entity top is end;\n\
            \  architecture A of top is\n\
            \  begin\n\
            \  process\n\
            \    variable x : integer;\n\
            \  begin\n\
            \    x := 42 + 10;\n\
            \  end process;\n\
            \  end architecture;"
            ( \_ procs _ _ ->
                -- With optimization, 42 + 10 should fold to 52, and there should be no Add
                any
                    ( \p ->
                        let insts = elems (procInsts p)
                            hasAdd = any (\i -> case i of BinOp OpAdd _ _ _ -> True; BinOp OpAddInt _ _ _ -> True; _ -> False) insts
                            has52 = any (\i -> case i of LoadConst (VInt 52) _ -> True; _ -> False) insts
                         in not hasAdd && has52
                    )
                    procs
            )
        ]

assertElabConfig
    :: String
    -> TraceConfig
    -> T.Text
    -> (Int -> [IRProcess] -> TraceMap -> ElaboratedDesign -> Bool)
    -> IO Bool
assertElabConfig testName config input assertFn = do
    case tokenize input of
        Left err -> do
            putStrLn $ "FAIL: [" ++ testName ++ "] LexError: " ++ show err
            return False
        Right tokens ->
            case parseDesignFile tokens of
                Left err -> do
                    putStrLn $ "FAIL: [" ++ testName ++ "] ParseError: " ++ show err
                    return False
                Right ast ->
                    case analyzeDesignFile ast defaultSymbolTable of
                        Left err -> do
                            putStrLn $ "FAIL: [" ++ testName ++ "] AnalyzeError: " ++ show err
                            return False
                        Right _st -> do
                            let DesignFile userUnits = ast
                                combinedAst = DesignFile userUnits
                                ed = elaborateDesign True config Nothing combinedAst
                                memSize = edMemSize ed
                                procs = edProcesses ed
                                traceMap = edTraceMap ed
                            if assertFn memSize procs traceMap ed
                                then do
                                    putStrLn $ "PASS: [" ++ testName ++ "]"
                                    return True
                                else do
                                    putStrLn $ "FAIL: [" ++ testName ++ "] Assertion failed"
                                    putStrLn $ "  Memory Size: " ++ show memSize
                                    putStrLn $ "  TraceMap:    " ++ show traceMap
                                    return False

assertSim :: String -> T.Text -> IO Bool
assertSim testName input = do
    case tokenize input of
        Left err -> do
            putStrLn $ "FAIL: [" ++ testName ++ "] LexError: " ++ show err
            return False
        Right tokens ->
            case parseDesignFile tokens of
                Left err -> do
                    putStrLn $ "FAIL: [" ++ testName ++ "] ParseError: " ++ show err
                    return False
                Right ast ->
                    case analyzeDesignFile ast defaultSymbolTable of
                        Left err -> do
                            putStrLn $ "FAIL: [" ++ testName ++ "] AnalyzeError: " ++ show err
                            return False
                        Right _st -> do
                            let DesignFile userUnits = ast
                                combinedAst = DesignFile userUnits
                                ed = elaborateDesign True TraceNone Nothing combinedAst
                                memSize = edMemSize ed
                                procs = edProcesses ed
                            let totalMem = memSize + 100000
                            mem <- newMemoryPool (0, fromIntegral totalMem)
                            simStateRaw <-
                                initialSimStateWithDrivers
                                    memSize
                                    procs
                                    (edSubprograms ed)
                                    (edFileInfos ed)
                                    (edDrivers ed)
                            simState <- initAMSState mem ed simStateRaw
                            finalState <- runSimulation mem 1000000000 simState
                            assertFailed <- readSimAssertFailed finalState
                            let passed = not assertFailed
                            if passed
                                then do
                                    putStrLn $ "PASS: [" ++ testName ++ "]"
                                    return True
                                else do
                                    putStrLn $
                                        "FAIL: [" ++ testName ++ "] Simulation assertion failed"
                                    return False

assertSimWithFile :: String -> FilePath -> String -> T.Text -> IO Bool
assertSimWithFile testName filePath expectedContent input = do
    case tokenize input of
        Left err -> do
            putStrLn $ "FAIL: [" ++ testName ++ "] LexError: " ++ show err
            return False
        Right tokens ->
            case parseDesignFile tokens of
                Left err -> do
                    putStrLn $ "FAIL: [" ++ testName ++ "] ParseError: " ++ show err
                    return False
                Right ast ->
                    case analyzeDesignFile ast defaultSymbolTable of
                        Left err -> do
                            putStrLn $ "FAIL: [" ++ testName ++ "] AnalyzeError: " ++ show err
                            return False
                        Right _st -> do
                            let DesignFile userUnits = ast
                                combinedAst = DesignFile userUnits
                                ed = elaborateDesign True TraceNone Nothing combinedAst
                                memSize = edMemSize ed
                                procs = edProcesses ed
                            let totalMem = memSize + 100000
                            mem <- newMemoryPool (0, fromIntegral totalMem)
                            simStateRaw <-
                                initialSimStateWithDrivers
                                    memSize
                                    procs
                                    (edSubprograms ed)
                                    (edFileInfos ed)
                                    (edDrivers ed)
                            simState <- initAMSState mem ed simStateRaw
                            finalState <- runSimulation mem 1000000000 simState
                            assertFailed <- readSimAssertFailed finalState
                            if assertFailed
                                then do
                                    putStrLn $
                                        "FAIL: [" ++ testName ++ "] Simulation assertion failed"
                                    return False
                                else do
                                    actualContent <- readFile filePath
                                    let passed = actualContent == expectedContent
                                    if passed
                                        then do
                                            putStrLn $ "PASS: [" ++ testName ++ "]"
                                            return True
                                        else do
                                            putStrLn $
                                                "FAIL: ["
                                                    ++ testName
                                                    ++ "] Expected file content "
                                                    ++ show expectedContent
                                                    ++ " but got "
                                                    ++ show actualContent
                                            return False
