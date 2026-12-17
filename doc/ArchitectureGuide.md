# Zeno Architecture Guide

This document provides a comprehensive overview of the architectural structure of the Zeno VHDL and VHDL-AMS simulator. It details how each compilation, optimization, and simulation phase operates internally, lists the primary API functions, and provides guidance on how developers should interact with or modify each module.

The project is structured as a four-stage compiler, lowering pipeline, and dual-backend simulator:
**Frontend (`ParsedDesign`) -> Semantic Analysis (`AnalyzedDesign`) -> Elaboration & Optimization (`ElaboratedDesign`) -> Lowering (`LoweredDesign`) -> Execution Kernels (VM + C99 Native Backend + Continuous DAE Solver) -> FST Waveform Output**.

```mermaid
graph TD
    VHDL["VHDL / VHDL-AMS Source Files (.vhd)"] --> Frontend["1. Frontend (Lexer & peek Parser)"]
    Frontend --> AST["Untyped AST (Frontend.AST)"]
    AST --> Semantics["2. Semantic Analyzer & Scope Tables"]
    Semantics --> RAST["Resolved RAST (Semantic.RAST)"]
    RAST --> Elaborator["3. Elaborator (Zeno.Elaboration)"]
    Elaborator --> SSAOpt["SSA & Inter-Proc Optimizers (Zeno.Optimization)"]
    SSAOpt --> Lowering["4. Stage 4 Lowering (Zeno.Lowering -> LoweredDesign)"]
    Lowering --> VM["Discrete-Event VM + DAE Solver (Zeno.Execution)"]
    Lowering --> C99["Compiled C99 Backend (Zeno.Backend.C)"]
    VM --> FST["Pure Haskell FST Writer (Zeno.Execution.FST / Zeno.FST.*)"]
    C99 --> CFST["Pure C99 FST Writer (Zeno.Backend.C.FST)"]
    VM --> Console["TextIO, Assertions & ASCII Waveform"]
```

---

## Architecture Concepts

### 1. Data Flow and State Management
Zeno transforms source code through four public compiler stages (`Zeno.hs`) down to backend execution:
1. **Stage 1 — Parsing (`Zeno.Frontend`):** Raw `Text` is tokenized by the Lexer and consumed by the `peek`-driven Parser to produce a `ParsedDesign` (`AST.DesignFile`).
2. **Stage 2 — Semantic Analysis (`Zeno.Semantic`):** Two-phase analysis (`decorateParsedDesign` followed by `analyzeDecoratedDesign`) validates types, resolves operator/subprogram overloads (`OverloadResolver`), builds a `SymbolTable` and `ResolutionMap`, and outputs an `AnalyzedDesign` containing resolved `RAST`.
3. **Stage 3 — Elaboration & Optimization (`Zeno.Elaboration`, `Zeno.Optimization`):** Hierarchical elaboration (`elaborate`) flattens components, generics, generate loops, and continuous-time DAE equations directly from `RAST` into register-based `Core` IR (`ElaboratedDesign`). The Stage 3 optimization pipeline converts processes to SSA (`toSSA`), applies inlining/folding/CSE/LICM/DCE, destroys SSA (`destructSSA`), eliminates dead signals/processes, and combines combinational processes.
4. **Stage 4 — Backend-Neutral Lowering (`Zeno.Lowering`):** Levels combinational DAGs (`CombinatorialDAG`), classifies synchronous clock guards (`ClockGating`), lowers wait-containing subprograms into FSM basic blocks (`FSMLowering`), specializes unboxed bit/logic vectors and vector arrays (`Zeno.Lowering.Vector`), and emits a closure-free `LoweredDesign`.
5. **Memory Pool & Execution:** At runtime, the VM allocates a zero-based `MemoryPool` (`mpInts`, `mpReals`, `mpCompos`, `mpTags`, `mpHeap :: !GCHeap`, and packed `Word64` vector pools `mpVecWords`/`mpVec*`), while `--backend c` compiles `LoweredDesign` into standalone C99 code.

### 2. Strictly Zero-Based MemoryPool Layout
The physical `MemoryPool` is allocated strictly with 0-based bounds (`newMemoryPool (0, totalMem)` or `newMemoryPoolWithVecs (0, totalMem) vl`). Every physical address is non-negative ($\text{idx} \ge 0$), eliminating bounds-checking overhead and enabling `unsafeReadArray` / `unsafeWriteArray` in VM inner loops.

Physical memory is partitioned into two linear regions:
* **Global Architectural Space ($0 \le \text{idx} < 100,000$):** Fixed memory allocations for architecture signals, quantities, terminals, top-level entity ports, package constants, and shared variables.
* **Process Dynamic Space ($\text{idx} \ge 100,000$):** Dedicated process-local execution memory and working registers. Each process is assigned an offset `procNextDynMem` so process temporaries and subprogram frames never overlap.
*(Note: Negative indices exist only as compile-time relative frame offsets inside un-inlined subprograms before Stage 4 lowering/runtime frame mapping).*

### 3. Compiler Compatibility Layer
A foundational constraint of Zeno is compiling cleanly under both **GHC** and **MicroHs**:
* **Minimal Dependencies & Shims:** Zeno relies on standard libraries (`array`, `bytestring`, `containers`, `directory`, `mtl`, `process`, `text`, `time`) and isolates compiler-specific IO, array unboxed primitives (`unsafeReadArray`/`unsafeWriteArray`), and OS process helpers in `src-compat/ghc/` and `src-compat/mhs/`.
* **Standard Language Features:** Core modules restrict extensions to widely supported features (`OverloadedStrings`, `BangPatterns`, `LambdaCase`, `RecordWildCards`, `ScopedTypeVariables`) without heavy GHC-only extensions.

### 4. Error Handling and Diagnostics
* **Source Locations:** The `Lexer` attaches `SrcSpan` and `SrcLoc` (file, line, column) to every token and located AST wrapper (`L !SrcSpan a`).
* **Parser Errors:** Fail-fast recursive-descent parsing reports unexpected tokens with caret source context (`parseDesignFile`).
* **Semantic Errors:** The semantic analyzer emits structured `AnalyzeError` diagnostics (`errSpan`, `errMessage`).

---

## 1. Frontend (`src/Zeno/Frontend`)

The Frontend ingests VHDL source text and produces an Abstract Syntax Tree (AST).

### Lexer (`Zeno.Frontend.Lexer`)
**How it works:** A high-performance state machine that tokenizes input `Text` into `LocatedToken`s without regular expressions. It categorizes tokens into keywords, identifiers, literals, and delimiters while tracking line and column numbers.

**Key API:**
* `tokenize :: Text -> Either LexError [LocatedToken]` - Converts source text into a token stream.
* `vhdlKeywords :: [Text]` - The definitive list of reserved VHDL keywords.

### Parser (`Zeno.Frontend.Parser`)
**How it works:** A recursive-descent parser with precedence climbing for binary expressions and explicit lookahead dispatch (`peek`) without speculative `try` backtracking.

**Key API:**
* `parseDesignFile :: [LocatedToken] -> Either ParseError DesignFile` - Parses an entire VHDL file into design units.
* `parseDesignUnit :: Parser (Located DesignUnit)` - Dispatches to entity, architecture, package, context, or configuration parsers.
* `parseEntityDecl :: Parser DesignUnit` - Parses entity interfaces (generics and ports).
* `parseArchBody :: Parser DesignUnit` - Parses architecture declarative items and concurrent statements.

---

## 2. Semantic Analysis (`src/Zeno/Semantic`)

The Semantic phase verifies ASTs against VHDL's strict typing and scoping rules, resolving identifiers to concrete declarations. (For complete specification of types, scope tables, overload resolution, and RAST structures, see [SemanticAPI.md](SemanticAPI.md)).

### Analyzer (`Zeno.Semantic.Analyzer`)
**How it works:** Runs two-phase analysis (`decorateParsedDesign` and `analyzeDecoratedDesign`), maintaining hierarchical `SymbolTable` environments, inferring expression types bottom-up, and resolving overloaded operators and subprograms (`OverloadResolver`) to produce an `AnalyzedDesign`.

**Key API:**
* `decorateParsedDesign :: ParsedDesign -> Either SemanticFileError (SymbolTable, [DecoratedUnit])` - Registers library/design-unit scope shells across all input units.
* `analyzeDecoratedDesign :: SymbolTable -> [DecoratedUnit] -> Either SemanticFileError AnalyzedDesign` - Type-checks declarations/statements and emits `RAST` + `ResolutionMap`.
* `analyzeDesignFile :: DesignFile -> SymbolTable -> Either AnalyzeError SymbolTable` - Validates a single AST design file and registers exported symbols.

### Standard Libraries (`Zeno.Semantic.StdLib`)
**How it works:** Embeds 29 standard library packages as VHDL source strings (`Zeno.Semantic.StdLib.Sources`): `std.standard` is parsed eagerly at startup, and the remaining 28 packages load lazily via `lazyPackageSymbol`:
* `std`: `standard`, `textio`, `env`, `reflection` (4 packages)
* `ieee`: `std_logic_1164`, `numeric_std`, `numeric_bit`, `numeric_std_unsigned`, `numeric_bit_unsigned`, `std_logic_arith`, `std_logic_unsigned`, `std_logic_signed`, `std_logic_misc`, `std_logic_textio`, `numeric_std_textio`, `fixed_float_types`, `fixed_generic_pkg`, `float_generic_pkg`, `fixed_pkg`, `float_pkg`, `math_real`, `math_complex`, and the 7 VHDL-AMS system/constant packages (`electrical_systems`, `mechanical_systems`, `energy_systems`, `thermal_systems`, `fluidic_systems`, `radiant_systems`, `fundamental_constants`)

---

## 3. Elaboration (`src/Zeno/Elaboration`)

Elaboration transforms the hierarchical, resolved design representation into flat, executable discrete-event processes and continuous DAE equations (`ElaboratedDesign`). (For the complete virtual machine instruction set and memory operand layout, see [IRSpecification.md](IRSpecification.md)).

### Unified RAST Lowering Pipeline
Zeno's elaboration engine operates directly on resolved **RAST** (`Zeno.Semantic.RAST`), strictly preserving VHDL late-binding semantics:
* **Canonical Lowering (`Zeno.Elaboration.Decl`, `Zeno.Elaboration.Expr`, `Zeno.Elaboration.Stmt`, `Zeno.Elaboration.Structure`):** Lower typed RAST directly into `Core` IR (`Zeno.Elaboration.IR.Core`).
* **Continuous DAE Generation (`Zeno.Elaboration.AMS.*`):** Simultaneous statements (`==`, simultaneous `if`, `case`, `procedural`, `null`) are compiled into residual evaluation instructions (`Equ`, `Above`, `Dot`, `Integ`, `Delayed`, `Tolerance`, `Slew`, `Laplace`, `ZTransform`).

### Elaborator Driver (`Zeno.Elaboration.Elaborator` & `Zeno.Elaboration`)
**How it works:** Recursively unrolls component hierarchies, port maps, generate loops (`for/if/case generate`), and package instantiations. Allocates global memory indices and produces `ElaboratedDesign`.

**Key API:**
* `elaborate :: Bool -> TraceConfig -> Maybe Ident -> AnalyzedDesign -> ElaboratedDesign` - Canonical Stage 3 entry point returning an `ElaboratedDesign` (invoking `Zeno.Optimization.optimizeElaboratedDesign` when optimization is enabled).

---

## 4. Optimization & Lowering (`src/Zeno/Optimization`, `src/Zeno/Lowering`)

Zeno employs an ahead-of-time optimization and lowering pipeline split between Stage 3 IR optimizations and Stage 4 structural lowering. (For a detailed technical walkthrough, see [OptimizerGuide.md](OptimizerGuide.md)):

```mermaid
graph TD
    RawProcs["Stage 3 Raw Processes"] --> Inline["1. Subprogram Inlining"]
    Inline --> SSA["2. CFG & SSA Conversion (toCFG / toSSA)"]
    SSA --> Fold["3. Constant Folding & Propagation"]
    Fold --> CSE["4. Dominance-Based CSE"]
    CSE --> LICM["5. Loop Invariant Code Motion"]
    LICM --> DCE["6. SSA Dead Code Elimination"]
    DCE --> Destruct["7. SSA Destruction (destructSSA)"]
    Destruct --> DeadSigs["8. Dead Signal Elimination & Process Combining"]
    DeadSigs --> Stage4["9. Stage 4 Lowering (CombDAG, ClockGating, FSMLowering, Vector)"]
    Stage4 --> Lowered["Backend-Neutral LoweredDesign"]
```

1. **Stage 3 SSA & Inter-Process Optimizations (`Zeno.Optimization`, `Zeno.Optimization.*`):** Subprogram inlining, CFG/SSA optimizations (`SSA.hs`), dominance-based CSE, LICM, SSA DCE, SSA destruction, inter-process dead signal/process elimination (`DeadSignalElimination.hs`), and combinational process combining (`ProcessCombining.hs`).
2. **Stage 4 Structural & Vector Lowering (`Zeno.Elaboration.IR.*`, `Zeno.Lowering.*`):**
   - **Combinatorial Levelization (`CombinatorialDAG.hs`):** Extracts stateless combinational processes into a levelized DAG so interconnected logic settles in topological order.
   - **Clock Gating (`ClockGating.hs`):** Classifies `rising_edge`/`falling_edge` guards to wake synchronous processes only on matching clock transitions.
   - **FSM Lowering (`FSMLowering.hs`):** Partitions instruction sequences into explicit `BasicBlock` CFGs demarcated by `TermWait`, `TermJump`, `TermBranch`, `TermHalt`, `TermStop`, and `TermReturn`.
   - **Vector Specialization (`Zeno.Lowering.Vector`) & Packaging (`Zeno.Lowering.Design`):** Promotes bit/logic vectors and arrays into unboxed `Word64` pool registers (`VecLayout`) and emits `LoweredDesign`.

---

## 5. Execution Kernels (`src/Zeno/Execution`)

Zeno features a dual-kernel architecture: a discrete-event engine for digital VHDL logic and an unboxed continuous DAE solver for VHDL-AMS.

### 5.1 Discrete-Event Kernel (`Engine.hs`, `VM.hs`, `Resolution.hs`)
* **Two-Phase Delta Cycle Loop:** 
  1. *Evaluation Phase*: Executes active processes for current $(T, \delta)$ until they suspend at `Wait` statements.
  2. *Update Phase*: Compacts sequential updates in $O(1)$ (`mergeSignalEvents`), commits memory in-place, updates history, and wakes target processes.
  3. *Time Advance*: Pops earliest timestamp from the min-priority heap `simEventQueue` and advances simulation time $T$.
* **Fast Inline Steps (`compileSteps`):** Intrinsics and pure instructions are compiled into unboxed continuation-passing steps (`Step $ \mem sState p -> ...`), eliminating monad allocation on hot simulation loops.
* **Flattened Multi-Driver Resolution (`Resolution.hs`):** In-place 9x9 lookup table for IEEE 1164 `std_logic` resolution.

---

### 5.2 Continuous-Time & Mixed-Signal DAE Solver (`Zeno.Execution.AMS`)
Implements the IEEE 1076.1-2017 analog and mixed-signal simulation kernel operating on unboxed `MemoryPool` registers and compiled `CombStep` residual continuations. (For user-facing modeling patterns and syntax examples, see the [VHDL-AMS Modeling Guide](VHDL-AMS-Guide.md)).

```mermaid
graph TD
    OpPoint["1. DC Operating Point Solve (h = 0, Damped Newton-Raphson)"] --> LoopStart["2. Enter Transient Time Loop"]
    LoopStart --> Stage1["3. TR-BDF2 Stage 1: Trapezoidal over gamma * h"]
    Stage1 --> Newton1["Newton-Raphson Solve (conv1)"]
    Newton1 --> Stage2["4. TR-BDF2 Stage 2: BDF2 over (1 - gamma) * h"]
    Stage2 --> Newton2["Newton-Raphson Solve (conv2)"]
    Newton2 --> LTE["5. Milne's LTE Error Estimation"]
    LTE --> Check{"Accepted? (conv1 && conv2 && LTE <= 1.0)"}
    Check -->|No| Bisect["Bisection: Roll back & retry with reduced h (retryCount < 6)"]
    Bisect --> Stage1
    Check -->|Yes| Commit["6. Commit State, Update Delays & Check 'above Crossings"]
    Commit --> Adapt["7. Adapt Step: h_new = h * factor (clamped [0.2, 2.0])"]
    Adapt --> Done{"tCurr >= targetTime?"}
    Done -->|No| Stage1
    Done -->|Yes| NextDigital["Return to Discrete-Event Engine"]
```

#### Key AMS Subsystems
1. **Operating Point / DC Quiescent Solve (`solveAMSOperatingPoint`)**: Solves the initial state at $h = 0$ where differential derivatives are treated as unknowns and initial values are enforced.
2. **Newton-Raphson Nonlinear Solver (`solveNewtonSystem`)**:
   - Damped Levenberg-Marquardt normal equations formulation: $(J^T J + \lambda I) dx = -J^T F$.
   - Finite-difference Jacobian evaluation over compiled residual continuations.
   - Backtracking line search with norm monitoring.
   - User step limiting (`applyStepLimits`): Scales displacement vector $dx$ if quantities define `'limit` attributes.
3. **TR-BDF2 Composite L-Stable Integration**:
   - Stage 1: Trapezoidal rule over $[t_n, t_n + \gamma h]$ with $\gamma = 2 - \sqrt{2} \approx 0.585786$:
     $$\dot{x}_\gamma = \frac{2}{\gamma h} (x_\gamma - x_0) - \dot{x}_0$$
   - Stage 2: 2nd-order BDF over $[t_n, t_n + h]$ using $(x_0, x_\gamma, x_1)$:
     $$\dot{x}_1 = \frac{2 - \gamma}{(1 - \gamma) h} x_1 - \frac{1}{\gamma (1 - \gamma) h} x_\gamma + \frac{1 - \gamma}{\gamma h} x_0$$
   - **L-Stability**: Numerical transfer function satisfies $|R(\infty)| = 0$. Stiff modes and high-frequency numerical artifacts are unconditionally damped out, eliminating trapezoidal ringing.
4. **Adaptive Time-Stepping via Milne's Divided-Difference LTE**:
   - Truncation error estimated via Bank et al.'s divided difference formula:
     $$\text{LTE} = C \left| \frac{x_1 - x_\gamma}{1 - \gamma} - \frac{x_\gamma - x_0}{\gamma} \right|, \quad C = \left| \frac{-3\gamma^2 + 4\gamma - 2}{12(2-\gamma)} \right| \approx 0.040402$$
   - Normalizes error against user tolerance: $\text{sc} = 10^{-3} \max(|x_1|, |x_0|) + 10^{-6}$.
   - Adapts step size dynamically: $h_{\text{new}} = h \cdot \min(2.0, \max(0.2, 0.9 \cdot (\text{errNorm} + 10^{-4})^{-1/3}))$.
   - Bounded fallback: Accepts step after 6 consecutive bisections or when $dt \le 1000\text{ fs}$, preventing infinite simulation stalls.
5. **Mixed-Signal Synchronization Kernel**:
   - **Threshold Crossings (`'above`)**: Monitors continuous variables crossing reference levels; clamps transient step size to `maxStepFs` (100 ps) when active to catch zero-crossings with sub-picosecond precision.
   - **Continuous Delay (`'delayed`)**: Circular history ring buffer with real-time linear interpolation.
   - **Ramp & Slew Limiting (`'ramp`, `'slew`)**: Time-integrated slope clamped outputs.
   - **Z-Transform Filters (`'ztf`)**: High-performance difference equation shift registers.
   - **Discontinuities (`break`)**: Re-evaluates quiescent derivatives across discrete delta cycle boundaries.

---

### 5.3 Sparse Matrix Factorization (`Zeno.Execution.Sparse`)
For small systems ($N \le 30$), Zeno uses dense Gaussian elimination with partial pivoting. For larger systems ($N > 30$), it dispatches to a dedicated **Threshold Markowitz Sparse LU** solver:
* **Markowitz Merit Metric**: Selects pivot $(r, c)$ in the active submatrix minimizing:
  $$M(r, c) = (r_i - 1)(c_j - 1)$$
  where $r_i$ and $c_j$ are non-zero element counts in row $i$ and column $j$.
* **Stability Threshold**: Enforces $|A_{r, c}| \ge \tau \cdot \max_k |A_{k, c}|$ with $\tau = 0.1$ to maintain numerical conditioning while minimizing fill-in.
* **In-Place Sparse Solve**: Unboxed forward elimination ($L y = b$) and back substitution ($U x = y$).

---

### 5.4 Compiled C99 Backend (`src/Zeno/Backend/C`)
When `--backend c` is passed, Zeno lowers `LoweredDesign` through a 13-module C99 code generator (`Zeno.Backend.C.*`) into a self-contained C99 source file and invokes `$CC` (`gcc`/`clang`/`cc`):
* Emits native unboxed scalar/vector operations, basic-block CFG execution, combinational DAG scheduling, DAE residuals + TR-BDF2 AMS solver (`Zeno.Backend.C.AMS`), pure-C FST tracing (`Zeno.Backend.C.FST`), `--log-level` severity filtering, and `VHPIDIRECT` external C function linking (`--vhpi`).

---

## 6. Waveform Output (`src/Zeno/FST`, `Zeno.Execution.FST`)

Records digital signal transitions and continuous analog trajectories for external viewing in GTKWave.

### Pure Haskell Fast Signal Trace Writer (`Zeno.Execution.FST` & `Zeno.FST.*`)
* **Zero C FFI Dependencies:** Implemented in 100% pure Haskell (`Zeno.Execution.FST` exporting `initFST`, `dumpFST`, `closeFST`, built atop `Zeno.FST.{Types,Varint,FastLZ,Header,Geometry,Hierarchy,VCDATA}`) with zero external C library requirements.
* **Compression:** Custom ULEB128 variable-length integer encoding, FastLZ signal value compression (`Zeno.FST.FastLZ`), and LZ4 hierarchy block packing (`Zeno.FST.Hierarchy`).
* **Continuous Quantity Tracing:** Emits intermediate analog sub-steps directly during TR-BDF2 transient execution, producing smooth, high-resolution continuous waveforms.

---

## 7. Ngspice Differential Verification Test-Bed (`spice/`)

Located in [`spice/`](../spice), this automated regression suite cross-validates Zeno's continuous waveforms against **Berkeley Ngspice 44.2**:
* Compares 1st-order RC step transients, 2nd-order underdamped LC resonators, nonlinear Shockley diodes, 8-stage transmission ladders, and multi-rate stiff systems.
* Interpolates trajectories onto uniform time grids and computes relative $L_2$ (RMS %) and $L_\infty$ (peak %) error norms.
* Verified to track golden SPICE trajectories to within **$< 0.2\%$** relative error across all benchmarks.

For step-by-step conventions on extending `Zeno.Execution` with new analog or post-processing analyses (such as `AC`, `DC`, `FFT`, `Meas`, or `TF`), see the [Adding Analog Analyses Playbook](AddingAnalogAnalyses.md).

For authoring new discrete/mixed-signal execution backends (such as C99 or WasmGC) over `Zeno.Lowering.Design` (`LoweredDesign`), see the [Adding a Simulation Backend Playbook](AddingABackend.md).
