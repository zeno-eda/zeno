# Zeno SSA & Inter-Process Optimization Pipeline Guide

This document provides a comprehensive technical guide to Zeno's ahead-of-time (AOT) Stage 3 optimization pipeline and Stage 4 lowering passes. Stage 3 IR optimizations reside in [`src/Zeno/Optimization.hs`](../src/Zeno/Optimization.hs) and [`src/Zeno/Optimization/`](../src/Zeno/Optimization/) (`SSA.hs`, `Allocator.hs`, `DeadSignalElimination.hs`, `ProcessCombining.hs`), while structural and vector lowering live in [`src/Zeno/Elaboration/IR/`](../src/Zeno/Elaboration/IR/) (`CombinatorialDAG.hs`, `ClockGating.hs`, `FSMLowering.hs`) and [`src/Zeno/Lowering/`](../src/Zeno/Lowering/) (`Design.hs`, `Vector.hs`).

---

## Table of Contents
1. [Optimization & Lowering Pipeline Architecture](#1-optimization--lowering-pipeline-architecture)
2. [Subprogram & Wait-Procedure Inlining](#2-subprogram--wait-procedure-inlining)
3. [Static Single Assignment (SSA) Framework](#3-static-single-assignment-ssa-framework)
   * [3.1 Control Flow Graph (CFG) Construction](#31-control-flow-graph-cfg-construction)
   * [3.2 Dominance Frontiers & $\phi$-Placement](#32-dominance-frontiers--phi-placement)
   * [3.3 Renaming & Version Management](#33-renaming--version-management)
4. [Intra-Process SSA Optimization Passes](#4-intra-process-ssa-optimization-passes)
   * [4.1 Constant Folding & Propagation](#41-constant-folding--propagation)
   * [4.2 Dominance-Based Common Subexpression Elimination (CSE)](#42-dominance-based-common-subexpression-elimination-cse)
   * [4.3 Loop Invariant Code Motion (LICM)](#43-loop-invariant-code-motion-licm)
   * [4.4 Dead Code Elimination (DCE)](#44-dead-code-elimination-dce)
   * [4.5 SSA Destruction & Parallel Copy Resolution](#45-ssa-destruction--parallel-copy-resolution)
5. [Inter-Process Global Optimizations & Stage 4 Lowering](#5-inter-process-global-optimizations--stage-4-lowering)
   * [5.1 Dead Signal & Dead Process Elimination](#51-dead-signal--dead-process-elimination)
   * [5.2 Combinational Process Combining](#52-combinational-process-combining)
   * [5.3 Combinatorial DAG Extraction & Levelization](#53-combinatorial-dag-extraction--levelization)
   * [5.4 Activity-Gated Simulation (Clock Gating Analysis)](#54-activity-gated-simulation-clock-gating-analysis)
   * [5.5 FSM Lowering & Basic Block Segmentation](#55-fsm-lowering--basic-block-segmentation)
   * [5.6 Vector Specialization (`Zeno.Lowering.Vector`)](#56-vector-specialization-zenoloweringvector)
6. [Disabling Optimizations (`--no-opt`)](#6-disabling-optimizations---no-opt)

---

## 1. Optimization & Lowering Pipeline Architecture

Stage 3 elaboration runs `optimizeSubprograms` and `optimizeElaboratedProcesses` immediately on raw elaborated processes, and Stage 4 lowering (`Zeno.Lowering.Design.buildLoweredDesign`) extracts combinational DAGs, clock gating metadata, basic-block FSMs, and packed vector instructions:

```mermaid
graph TD
    Raw["Raw Elaborated Processes"] --> WaitInl["Wait-Procedure Inlining (inlineWaitProceduresAll)"]
    WaitInl --> Inline["Subprogram Inlining (inlineSubprograms)"]
    Inline --> CFG["CFG Construction & Dominance (toCFG)"]
    CFG --> SSA["SSA Conversion & phi-Placement (toSSA)"]
    SSA --> Fold["Constant Folding & Propagation (constantFolding)"]
    Fold --> CSE["Dominance-Based CSE (commonSubexprElim)"]
    CSE --> LICM["Loop Invariant Code Motion (loopInvariantCodeMotion)"]
    LICM --> DCE["SSA Dead Code Elimination (deadCodeElimSSA)"]
    DCE --> Destruct["SSA Destruction & Copy Resolution (destructSSA)"]
    Destruct --> DeadSigs["Global Dead Signal & Process Elimination (DeadSignalElimination)"]
    DeadSigs --> Combine["Combinational Process Combining + Post-Combine Opt"]
    Combine --> DAG["Combinatorial DAG Levelization (CombinatorialDAG)"]
    DAG --> Gating["Clock Guard Analysis (ClockGating)"]
    Gating --> FSM["FSM Lowering & Basic Blocks (FSMLowering)"]
    FSM --> Vec["Vector Specialization & LoweredDesign (Zeno.Lowering)"]
```

### Main Pipeline Drivers: `optimizeElaboratedProcesses` & `optimizeProcessesFull`
In [`Zeno.Optimization`](../src/Zeno/Optimization.hs), `optimizeElaboratedProcesses` first runs `inlineWaitProceduresAll`, optionally runs `optimizeProcessesFull` (SSA passes, dead signal elimination, process combining, `optimizePostCombine`), and passes the resulting processes onward to Stage 4 (`LoweredDesign`):

```haskell
optimizeProcessesFull ::
  Int ->                              -- Initial next memory index
  Map.Map Text (SubprogramG step) ->  -- Elaborated subprogram map
  Set.Set MemIndex ->                 -- Fixed/live indices (ports, signals)
  TraceMap ->                         -- Signals requested by user for tracing
  [([Instr], ProcessID)] ->           -- Raw processes
  (Int, [([Instr], ProcessID)])       -- (Final next memory, optimized processes)
```

---

## 2. Subprogram & Wait-Procedure Inlining

**Module:** [`Zeno.Optimization`](../src/Zeno/Optimization.hs) (`inlineSubprograms`, `inlineWaitProceduresAll`)

### How It Works
* Examines all `Call` instructions in each process body.
* If the target is a non-recursive user function or procedure, the subprogram body is cloned and inlined directly at the call site.
* Formal parameter registers and local variables are remapped to fresh process-local temporary indices starting at `currMem`.
* The `Return` instruction is rewritten to store into the caller's destination register, jumping to the subsequent instruction.
* Recursive subprograms are detected via call-graph cycle analysis and preserved as standard stack-frame calls.

### Impact
Eliminates stack frame push/pop overhead, allows constants passed as subprogram arguments to propagate across call boundaries, and unlocks cross-statement subexpression elimination.

---

## 3. Static Single Assignment (SSA) Framework

**Module:** [`Zeno.Optimization.SSA`](../src/Zeno/Optimization/SSA.hs)

Before applying intra-process optimizations, each process's linear instruction sequence is lifted into SSA form, where every register is assigned exactly once.

### 3.1 Control Flow Graph (CFG) Construction
1. `toCFG` splits instructions into `RawBlock` leaders (entry block, targets of conditional/unconditional jumps, and instructions following a jump or `Wait`).
2. Converts block bodies and explicit transitions into `BasicBlock` CFG nodes representing direct branches, fallthroughs, or loopbacks (`findNaturalLoops`, `splitCriticalEdges`).

### 3.2 Dominance Frontiers & $\phi$-Placement
1. Computes the **Dominator Tree** (`computeDominators`): Block $A$ dominates block $B$ ($A \text{ dom } B$) if every path from the entry block to $B$ must pass through $A$.
2. Computes **Dominance Frontiers** ($DF$):
   $$DF(X) = \{ Y \mid X \text{ dominates a predecessor of } Y, \text{ but does not strictly dominate } Y \}$$
3. `toSSA` places $\phi$-nodes at the Iterated Dominance Frontier ($IDF$):
   $$\text{Phi } \text{dest } [(b_1, \text{src}_1), (b_2, \text{src}_2), \dots]$$

### 3.3 Renaming & Version Management
Walks the dominator tree in preorder, renaming variable definitions with monotonic version numbers ($v_0, v_1, \dots$). Register indices that represent external signals, entity ports, or traced objects are registered as **fixed indices** and are exempt from renaming to preserve external observability.

---

## 4. Intra-Process SSA Optimization Passes

Operating on the SSA CFG (`Zeno.Optimization`), Zeno executes four successive intra-process optimization passes (alongside subprogram-level passes via `optimizeSubprograms` and post-combine cleanup via `optimizePostCombine` / `compactFlatInstsWith`):

### 4.1 Constant Folding & Propagation
**Function:** `constantFolding`
* Statically evaluates constant expressions (e.g. `BinOp OpAddInt 5 10 r1` $\rightarrow$ `LoadConst (VInt 15) r1`).
* Propagates constants through $\phi$-nodes: if all incoming branches of a $\phi$-node carry identical constant values, the $\phi$-node is replaced with a single `LoadConst`.
* Eliminates conditional jumps whose conditions are statically known (`JumpIfBlock cond t f` with constant `cond` $\rightarrow$ unconditional `JumpBlock`).

### 4.2 Dominance-Based Common Subexpression Elimination (CSE)
**Function:** `commonSubexprElim`
* Maintains an available expression table along dominator tree paths.
* If a pure instruction $E = \text{BinOp } op\ a\ b$ has already been evaluated in a dominating block, subsequent occurrences are replaced with a direct `Move` from the earlier destination register.
* Operates on commutative operators (`isCommutativeBinOp`) by sorting operand registers into canonical order ($a \le b$).

### 4.3 Loop Invariant Code Motion (LICM)
**Function:** `loopInvariantCodeMotion`
* Identifies natural loops via back-edges ($B \rightarrow H$ where $H \text{ dom } B$).
* Determines instructions within the loop whose operands are either defined outside the loop or are loop-invariant themselves.
* Safely hoists invariant pure instructions into the loop's pre-header block, executing them once before loop entry.

### 4.4 Dead Code Elimination (DCE)
**Function:** `deadCodeElimSSA`
* Constructs a use-def graph starting from observable side-effecting roots:
  * Signal assignments (`ScheduleAssign`, `ScheduleArrayAssign`, `ScheduleSliceAssign`, `ScheduleArraySliceAssign`).
  * Process suspension (`Wait`).
  * Assertions and Reports (`Assert`, `Report`).
  * TextIO, Environment, Reflection, and Foreign operations (`IntrinTextio`, `IntrinEnv`, `IntrinReflection`, `IntrinForeign`).
* Prunes all unused definitions and eliminates unreachable basic blocks.

### 4.5 SSA Destruction & Parallel Copy Resolution
**Functions:** `destructSSA`, `resolveParallelCopies`
* Converts SSA form back into standard register bytecode.
* Replaces $\phi$-nodes with parallel copies in predecessor blocks.
* Uses topological sort with cycle-breaking temporary registers to resolve parallel copy hazards without corrupting register state.

---

## 5. Inter-Process Global Optimizations & Stage 4 Lowering

After individual processes are optimized in SSA form, Zeno runs Stage 3 inter-process passes (`Zeno.Optimization.*`), followed by Stage 4 structural and vector lowering (`Zeno.Elaboration.IR.*`, `Zeno.Lowering.*`):

### 5.1 Dead Signal & Dead Process Elimination
**Module:** [`Zeno.Optimization.DeadSignalElimination`](../src/Zeno/Optimization/DeadSignalElimination.hs)

```mermaid
graph LR
    Roots["Observable Roots<br/>(TraceMap, Ports, Assertions, TextIO)"] --> BackTrace["Backwards Reachability Graph"]
    BackTrace --> Live["Mark Live Processes & Driven Signals"]
    Live --> Prune["Prune Dead Processes & Unread Signals"]
```

* **Root Identification:** Registers all signals in `TraceMap`, top-level entity ports, assertions, reports, `VHPIDIRECT` calls, and file I/O as inherently live roots.
* **Reachability Analysis:** Performs backward reachability traversal. If a process drives signals that are never read by any other live process or observable root, the process and its driving channels are pruned.

---

### 5.2 Combinational Process Combining
**Module:** [`Zeno.Optimization.ProcessCombining`](../src/Zeno/Optimization/ProcessCombining.hs)

VHDL designs frequently contain many tiny concurrent signal assignments (`a <= b and c;`). Merging compatible processes cuts priority-heap and dispatch overhead:

* **Sensitivity Grouping:** Groups single-wait combinational processes sharing identical static sensitivity lists.
* **Merging:** Fuses sequential instruction bodies into a composite process sharing one sensitivity list, followed by `optimizePostCombine` (`compactFlatInstsWith`) cleanup.

---

### 5.3 Combinatorial DAG Extraction & Levelization
**Module:** [`Zeno.Elaboration.IR.CombinatorialDAG`](../src/Zeno/Elaboration/IR/CombinatorialDAG.hs)

Interconnected combinational logic networks can cause cascade re-evaluation across multiple delta cycles if evaluated out of order.

```mermaid
graph LR
    In["Inputs (A, B)"] --> N1["Node 1 (A AND B)"]
    N1 --> N2["Node 2 (N1 OR C)"]
    N2 --> N3["Node 3 (N2 XOR D)"]
    N3 --> Out["Output (Z)"]
```

1. **DAG Construction:** Analyzes signal dependencies across eligible combinational processes.
2. **Cycle Detection:** Identifies asynchronous feedback loops via Strongly Connected Components (`stronglyConnComp`).
3. **Levelization & Topological Sort:** Assigns execution levels (`ldCombDAG`) so acyclic combinational networks settle in topological order within a single delta cycle.

---

### 5.4 Activity-Gated Simulation (Clock Gating Analysis)
**Module:** [`Zeno.Elaboration.IR.ClockGating`](../src/Zeno/Elaboration/IR/ClockGating.hs)

* **Clock Guard Extraction:** Analyzes synchronous processes to detect conditional clock edge guards (`rising_edge(clk)` / `falling_edge(clk)` with enable/reset conditions).
* **Clock Metadata (`ClockGatingInfo`):** Extracts `ClockGuard` descriptors (`cgClockSig`, `cgActiveConds`, `cgProcID`) so backends (`Zeno.Execution`, `Zeno.Backend.C`) can skip waking guarded processes when clock edges or enables are inactive.

---

### 5.5 FSM Lowering & Basic Block Segmentation
**Module:** [`Zeno.Elaboration.IR.FSMLowering`](../src/Zeno/Elaboration/IR/FSMLowering.hs)

* Partitions process instruction streams into explicit `BasicBlock` CFGs demarcated by explicit terminators (`TermWait`, `TermJump`, `TermBranch`, `TermHalt`, `TermStop`, `TermReturn`).
* Preserves wait resumption points (`TermWait sigs mTimeout resumeBB`) as top-level block transitions consumable by both the VM and C99 backend.

---

### 5.6 Vector Specialization (`Zeno.Lowering.Vector`)
**Module:** [`Zeno.Lowering.Vector`](../src/Zeno/Lowering/Vector.hs)

* Identifies fixed-width `bit_vector`, `std_logic_vector`/`unsigned`/`signed`, and fixed arrays of bit/logic vectors whose elements fit packed `Word64` storage (`VecLayout`).
* Rewrites generic array/slice/arithmetic operations into unboxed `*Vec` and `*VecArray` IR opcodes (`LoadConstVec`, `VecBinOp`, `VecLoadSlice`, `ScheduleAssignVec`, etc.) executed over flat `mpVecWords` arrays (VM) or fixed-width word arrays (C99).

---

## 6. Disabling Optimizations (`--no-opt`)

For verification or debugging IR transformations, Stage 3 AOT optimizations can be bypassed with the `--no-opt` CLI flag:

```bash
zeno test_bench.vhd --top tb --no-opt
```

When `--no-opt` is active (`optimize = False`):
* `optimizeSubprograms` and `optimizeProcessesFull` (user subprogram inlining, SSA CFG passes, dead signal elimination, and process combining) are skipped.
* Wait-procedure inlining (`inlineWaitProceduresAll`) and Stage 4 structural/vector lowering (`Zeno.Lowering.Design` / `Vector` -> `LoweredDesign`) still run so processes remain in valid basic-block form for execution.
