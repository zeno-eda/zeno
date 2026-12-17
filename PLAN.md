# Zeno: VHDL-AMS Haskell Simulator - Phased Architecture Plan

## Overview
This document outlines the high-level phases for building "Zeno", a VHDL-AMS simulator rewritten from the legacy C codebase (`vams`) into Haskell.

**Core Constraints & Goals:**
*   **Target Compilers:** GHC and MicroHs compatibility. (Allowing for features like GADTs, mutable state, and container libraries where supported by both).
*   **Language Coverage:** Define the complete VHDL-2019 (and AMS) AST from the start. Features outside the MVP (Minimum Viable Product) will explicitly emit `NotImplemented` warnings rather than failing silently or causing parser errors.
*   **Modularity for Performance:** The architecture must abstract performance-critical sections (like Matrix operations) to allow for swapping out libraries and optimizing after the initial implementation is correct.

---

## Phase 0: Project Structure and Build System [COMPLETED]
Establish the foundational structure of the Haskell project to support both target compilers from day one.

*   **Tasks:**
    *   **Build System Configuration:** [DONE] Set up `zeno.cabal` for both `cabal` (GHC) and `mcabal` (MicroHs), isolating compiler-specific IO and process/system APIs inside `src-compat/ghc` and `src-compat/mhs`.
    *   **Directory Layout:** [DONE] Established modular four-stage pipeline layout (`Frontend`, `Semantic`, `Elaboration`, `Optimization`, `Lowering`, `Backend`, `Execution`, `FST`) and verification suites (`test/`, `spice/`, `examples/`).
*   **Documentation:**
    *   Initialized project `README.md`, developer rules (coding_style.txt), and `doc/` specifications.

## Phase 1: Frontend (Lexing, Parsing, and AST Definition) [COMPLETED]
The goal of this phase is to strictly define the language data structures and successfully ingest source files.

*   **Tasks:**
    *   **Complete AST Definition:** [DONE] Defined Algebraic Data Types (ADTs) representing the entirety of the VHDL-2019 specification and AMS extensions.
    *   **Diagnostics and Error Reporting Engine:** [DONE] Implemented location-aware parsing with caret error reporting (`L !SrcSpan a`).
    *   **Lexer and Parser Implementation:** [DONE] Built a zero-dependency recursive-descent pipeline (`Zeno.Frontend.*`) using precedence climbing and explicit lookahead dispatch (`peek`) without speculative `try` backtracking.
*   **Testing:** 
    *   **Unit & Grammar Tests:** [DONE] Lexer and core expression/statement parsing verified across the VHDL-2008 grammar suite (`vhdl2008_tests_of_pain.sh`).
    *   **Integration tests:** [DONE] Full VHDL-2019/AMS test suite (`test/vhdl_suite/`, 180 tests) passing at 100%, including NeoRV32, Microwatt, and 40 AMS models.
*   **Deliverable:** A Haskell frontend (`Zeno.Frontend`) that ingests VHDL-2019/AMS source and produces high-fidelity located ASTs.

## Phase 2: Semantic Analysis, Type System, and Elaboration [COMPLETED]
This phase bridges the raw parsed syntax tree and the executable simulation state, establishing the strict VHDL typing rules.

*   **Tasks:**
    *   **Semantic Diagnostics Engine:** [DONE] Implemented a location-aware semantic error reporting system (`AnalyzeError`).
    *   **VHDL Type System:** [DONE] Designed a comprehensive type system supporting scalars, arrays, records, access types, protected types, mode views, and physical types with constraint checking.
    *   **Symbol Tables & Name Resolution:** [DONE] Implemented hierarchical symbol resolution with case-insensitivity, `'use'` clause support, context clauses, and library management producing `RAST` and `ResolutionMap`.
    *   **Overload Resolution:** [DONE] Implemented subprogram/operator overload resolution (`OverloadResolver`) matching parameter and return types.
    *   **Two-Phase Analysis:** [DONE] `decorateParsedDesign` and `analyzeDecoratedDesign` (`AnalyzedDesign`) validate ASTs and prepare resolved `RAST` trees for elaboration.
*   **Testing:** 
    *   **Unit tests:** [DONE] Verified across semantic, elaboration, and end-to-end VM/C regression tests in `test/Spec.hs`.
*   **Deliverable:** A semantic analyzer (`Zeno.Semantic`) that validates ASTs and produces resolved `RAST` (`AnalyzedDesign`) for elaboration.

## Phase 3: Standard Libraries and Foundation [COMPLETED]
Before the simulation engines can run, the foundational types, functions, and resolution semantics defined in the standard libraries must be implemented.

*   **Tasks:**
    *   **Built-in Environment:** [DONE] Implemented `std.standard`, `std.textio`, `std.env`, and `std.reflection` (4 `std` packages).
    *   **IEEE Digital & Numeric Libraries:** [DONE] Integrated `ieee.std_logic_1164`, `numeric_std`, `numeric_bit`, `numeric_std_unsigned`, `numeric_bit_unsigned`, `std_logic_arith`, `std_logic_unsigned`, `std_logic_signed`, `std_logic_misc`, `std_logic_textio`, `numeric_std_textio`, `fixed_float_types`, `fixed_generic_pkg`, `float_generic_pkg`, `fixed_pkg`, `float_pkg`, `math_real`, and `math_complex`.
    *   **VHDL-AMS Systems:** [DONE] Implemented `ieee.electrical_systems`, `mechanical_systems`, `energy_systems`, `thermal_systems`, `fluidic_systems`, `radiant_systems`, and `fundamental_constants` (25 `ieee` packages total, 29 standard library packages overall).
    *   **Pre-compiled Scope Architecture:** [DONE] Built lazy package embedding (`Zeno.Semantic.StdLib.Sources`, `lazyPackageSymbol`) that parses `std.standard` at startup and compiles remaining packages on demand.
*   **Deliverable:** A loaded simulation environment providing all standard VHDL-2019 and VHDL-AMS types, operators, and resolution functions.

## Phase 4: Elaboration & Digital Simulation Engine [COMPLETED]
Implementation of standard digital VHDL simulation mechanics, ahead-of-time SSA optimizations, backend-agnostic lowering, and the discrete-event execution model.

*   **Tasks:**
    *   **Simulator CLI Construction:** [DONE] Built `zeno` CLI supporting `--backend`, `-o/--output`, `--top`, `--stop-time`, `--wave`, `--trace-all`, `--trace-sig`, `--trace-none`, `--vhpi`, `--log-level`, `--ascii-wave`, `--dasm`, `--no-opt`, `--help`, and analog analysis flags.
    *   **Hierarchical RAST Elaborator:** [DONE] Implemented recursive elaboration (`Zeno.Elaboration.*`) of components, port maps, generate loops, record/array aggregates, static attributes, and SSA/VM bytecode generation.
    *   **SSA Optimization Pipeline:** [DONE] Built AOT compiler pipeline (`Zeno.Optimization.*`): subprogram inlining, CFG construction (`toCFG`), SSA conversion (`toSSA`), constant folding (`constantFolding`), dominance-based CSE (`commonSubexprElim`), LICM (`loopInvariantCodeMotion`), SSA DCE (`deadCodeElimSSA`), and SSA destruction (`destructSSA`).
    *   **Inter-Process & Lowering Optimizations:** [DONE]
        - **Combinational Process Combining (`ProcessCombining`):** Merges processes sharing identical static sensitivities.
        - **Global Dead Signal Elimination (`DeadSignalElimination`):** Backward reachability pruning unobservable assignments.
        - **Activity-Gated Simulation (`ClockGating`):** Classifies synchronous clock edges (`rising_edge` / `falling_edge`).
        - **Stage 4 Lowering (`Zeno.Lowering.*`):** Combines combinational DAG scheduling (`CombinatorialDAG`), FSM lowering (`FSMLowering`), and vector register specialization (`Vector`) into backend-neutral `LoweredDesign`.
    *   **Event Queue & Two-Phase VM:** [DONE] Implemented discrete-event kernel (`Zeno.Execution.*`) with delta-cycle resolution, unboxed `MemoryPool` + vector pools, and multi-driver resolution.
    *   **Waveform Generation (FST):** [DONE] Implemented zero-dependency pure-Haskell Fast Signal Trace writer (`Zeno.FST.*` + `Zeno.Execution.FST`) with ULEB128 varints, FastLZ signal compression, and LZ4 hierarchy packing.
*   **Testing:**
    *   **Unit tests:** [DONE] 100% pass across 10 test modules in `test/Spec.hs` (`VMTest`, `CTest`, `ElabTest`, `OptimizerTest`, `Allocator`, `ClockGatingTest`, `FSTTest`, `FFTTest`, `MeasTest`, `TFTest`).
    *   **Integration tests:** [DONE] 100% pass rate on `run_tests.sh` (`180` VHDL tests in `test/vhdl_suite/`, including `40` AMS tests).
    *   **System tests:** [DONE] Dual-core NeoRV32 RISC-V SoC (`./neorv32sim.sh`) and Microwatt OpenPOWER SoC (`./microwattsim.sh`) with VHPIDIRECT (`--vhpi`) validated.
*   **Deliverable:** A complete, high-performance digital VHDL simulator and backend-neutral lowered IR pipeline.

---

## Phase 5: Analog Simulation Engine (Continuous Time & VHDL-AMS) [COMPLETED]
Implementation of the IEEE 1076.1-2017 continuous-time DAE engine, SPICE-class analyses, and mixed-signal synchronization.

*   **Tasks:**
    *   **Automatic Differentiation (AD):** [DONE] Implemented forward-mode AD (`Zeno.Execution.Dual`) and native Jacobian evaluation for non-linear equations and time derivatives (`'dot`, `'integ`).
    *   **MNA Matrix Formulation:** [DONE] Traversed elaborated analog components (conservative terminals, across/through quantities, free quantities) to formulate Modified Nodal Analysis equations $F(x, \dot{x}, t) = 0$.
    *   **Nonlinear & DAE Solvers:** [DONE] Implemented Damped Levenberg-Marquardt DC solver, composite L-stable TR-BDF2 integrator, Milne divided-difference LTE adaptive step controller, and Threshold Markowitz Sparse LU (`Zeno.Execution.Sparse`, $N > 30$).
    *   **Frequency, DC Sweep, & Post-Processing Analyses:** [DONE] Added Small-Signal AC (`--ac`), Homotopy DC Parameter Sweeps (`--dc`, `--dc2`), Small-Signal DC Transfer Function (`--tf`), Radix-2 DIT Transient FFT (`--fft`), and Automated Transient Measurements (`--meas-*`).
    *   **Sync Kernel (Analog-Digital Interface):** [DONE] Lockstep synchronization between the continuous solver and discrete event queue (`'above`, `'delayed`, `'slew`, `'ramp`, `'ltf`, `'ztf`, `'limit`, `break`).
*   **Deliverable:** Full IEEE 1076.1-2017 continuous-time and mixed-signal simulation engine across VM and C99 transient backends.

---

## Phase 6: Compiled C99 Backend, FFI, & Analog Validation [COMPLETED]
Compilation of lowered VHDL/VHDL-AMS designs to native executables alongside mixed-signal and SPICE cross-validation benchmarks.

*   **Tasks:**
    *   **C99 Code Generation Backend (`Zeno.Backend.C.*`):** [DONE] Built a 13-module C99 backend (`--backend c`, `-o <file>`) lowering IR, vectors, pure-C FST trace writing (`Zeno.Backend.C.FST`), TR-BDF2 AMS solver (`Zeno.Backend.C.AMS`), and diagnostic severity filtering (`--log-level`).
    *   **VHPIDIRECT Foreign Function Interface (`--vhpi`):** [DONE] Added C-backend `VHPIDIRECT` linking (`Zeno.Backend.C.Emit`) verified with unit tests (`CTest`) and Microwatt SoC external C helpers (`./microwattsim.sh`).
    *   **WasmGC Codegen Target Stub (`wasmgc`):** [DONE] Added CLI plumbing and `LoweredDesign` validation stub (`runCompiledBackendStub`) preparing for future WebAssembly GC emission.
    *   **Mixed-Signal Reference Examples & SPICE Differential Suite:** [DONE] Validated composite mixed-signal benchmarks in `examples/` (`01_buck_converter`, `02_pll_synthesizer`, `03_dc_motor_governor`) and 10 differential benchmarks against Berkeley Ngspice 44.2 (`./spice/run_comparison.py`).
*   **Deliverable:** A validated VHDL-2019 & VHDL-AMS simulator supporting both VM interpretation and native C99 execution.
