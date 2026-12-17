# Zeno: VHDL-AMS Simulator

Zeno is a pure-Haskell, high-performance VHDL-2019 and VHDL-AMS discrete-event and continuous-time simulator with zero external runtime dependencies.

For detailed architecture documentation, see [doc/ArchitectureGuide.md](doc/ArchitectureGuide.md).

## Compiler Constraints
Zeno is strictly designed to be compiled by both **GHC (Glasgow Haskell Compiler)** and **MicroHs**. 

* **Minimal Dependencies & Cross-Compiler Compatibility:** Zeno restricts itself to standard packages (`array`, `bytestring`, `containers`, `directory`, `mtl`, `process`, `text`, `time`) and standard Haskell extensions supported by both GHC and MicroHs. Compiler-specific shims live in `src-compat/ghc` and `src-compat/mhs`. Zero external runtime C libraries are required for simulation or FST compression (an optional C99 toolchain is used only when compiling `--backend c` executables).
* **Build System:** The `.cabal` file is formatted to be parsed by both `cabal` (for GHC) and `mcabal` (for MicroHs) natively.

## Build Instructions
To build with GHC:
```bash
cabal build
```

To build with MicroHs:
```bash
mcabal build
```

### Fast Development Builds
A full clean build takes several minutes when GHC's optimizer runs across all modules. For day-to-day development, the optimizer can be toggled:

| Command              | What it does                        |
|----------------------|-------------------------------------|
| `cabal build`        | Fast build, default settings        |
| `cabal repl`         | Load in GHCi for interactive dev    |
| `cabal test`         | Run complete unit test suite        |
| `./run_tests.sh`     | Run full VHDL integration tests     |
| `./neorv32sim.sh`    | Run full NeoRV32 RISC-V SoC system  |
| `./microwattsim.sh`  | Run Microwatt OpenPOWER SoC system  |

## CLI Usage

```bash
zeno <file1.vhd> <file2.vhd> ... [options]
```

### Options:
* `--help`: Show usage help message and exit.
* `-V, --version`: Show version information and exit.
* `-L, --lib-path <dir>`: Add a VHDL library search directory or explicit `<lib>=<dir>` mapping (repeatable; also checked via `ZENO_LIB_PATH`).
* `--work <lib>`: Switch the target VHDL library for subsequent input files on the command line (positional, default: `work`).
* `--no-auto-order`: Preserve exact CLI file and `--work` library order instead of automatically sorting design units by dependency.
* `--backend <target>`: Select execution or codegen backend: `vm` (default), `c` (C99 native executable), or `wasmgc` (currently a `LoweredDesign` validation stub).
* `-o, --output <file>`: Output path for compiled backend artifacts (infers `wasmgc` for `.wasm` paths and `c` otherwise).
* `--top <entity>`: Specify the top-level entity/configuration to simulate. If omitted, Zeno performs syntax and semantic checking only.
* `--stop-time <time>`: Specify simulation stop time (e.g. `10us`, `1ms`, `50ns`, `1000`). Default: `1ms`.
* `--wave <file>`: Custom output path for waveform dump (e.g. `--wave out.fst`). Default: `waveform.fst`.
* `--trace-all`: Trace all signals and quantities to the waveform file (default).
* `--trace-none`: Disable signal and quantity tracing entirely to maximize throughput.
* `--trace-sig <path>`: Trace specific signals by name or glob pattern (e.g. `'top.clk*'`).
* `--vhpi <file>`: Link C source, object, or shared library file for `VHPIDIRECT` FFI on `--backend c` (repeatable).
* `--log-level <level>`: Set minimum `report`/`assert` severity threshold: `note` (default), `warning` (`warn`), `error`, `failure`, `none` (`quiet`). Also accepts `--log-level=<level>`.
* `--ascii-wave`: Print a compact ASCII waveform diagram to stdout during simulation.
* `--dasm [target]`: Disassemble and display the IR instructions of processes/subprograms.
* `--no-opt`: Disable ahead-of-time optimization passes (subprogram inlining/IR optimizations; wait-procedure inlining and Stage 4 lowering still run).
* `--ac <fmt> <N> <f1> <f2>` or `--ac <f1> <f2>`: Run small-signal AC frequency analysis on `vm` (`dec`, `oct`, or `lin`; shorthand defaults to `dec 10`).
* `--ac-out <file>`: Output path for AC frequency response CSV (default: `ac_response.csv`).
* `--ac-in <quantity>`: Designate input stimulus quantity (or automatic via `spectrum`).
* `--ac-sig <quantity>`: Specify observed output quantity for metrics and Bode plot.
* `--dc [lin|dec|oct <N>] <src> <start> <stop> [step]`: Run DC parameter sweep analysis on `vm` (linear, decade, octave, or fixed step).
* `--dc2 <src> <start> <stop> <step>`: Specify secondary nested DC parameter sweep.
* `--dc-out <file>`: Output path for DC transfer curve CSV (default: `dc_sweep.csv`).
* `--dc-sig <quantity>`: Specify observed output quantity for DC transfer metrics and plot.
* `--fft <sig>`: Run transient waveform FFT analysis and harmonic distortion metrics on quantity `<sig>` (`vm` or `c`).
* `--fft-start <time>`: Specify start time for FFT analysis window (e.g. `10us`, `0.5ms`). Default: `0s`.
* `--fft-stop <time>`: Specify stop time for FFT analysis window. Default: end of simulation.
* `--fft-points <N>`: Number of sample points for FFT (must be power of 2, e.g. `2048`, `4096`). Default: `2048`.
* `--fft-window <win>`: FFT window function (`hann`, `hamming`, `blackman`, `flattop`, or `rect`). Default: `hann`.
* `--fft-out <file>`: Output path for FFT frequency spectrum CSV (default: `fft_spectrum.csv`).
* `--meas-delay <trig> <v1> <targ> <v2>`: Measure propagation delay between level crossings.
* `--meas-rise <sig> [vLo] [vHi]`: Measure waveform rise time (default: 10% to 90%).
* `--meas-fall <sig> [vHi] [vLo]`: Measure waveform fall time (default: 90% to 10%).
* `--meas-width <sig> <thresh>`: Measure pulse width at specified threshold.
* `--meas-period <sig> [thresh]`: Measure period between consecutive rising crossings.
* `--meas-freq <sig> [thresh]`: Measure oscillation frequency (1 / period).
* `--meas-max <sig>`: Measure peak maximum voltage.
* `--meas-min <sig>`: Measure peak minimum voltage.
* `--meas-pp <sig>`: Measure peak-to-peak amplitude.
* `--meas-avg <sig>`: Measure continuous non-uniform trapezoidal average voltage.
* `--meas-rms <sig>`: Measure true continuous piece-wise quadratic RMS voltage.
* `--meas-integ <sig>`: Measure definite continuous integral of signal trajectory.
* `--meas-settle <sig> [tol]`: Measure settling time to within +/-tol% tolerance band (default: 2%).
* `--meas-overshoot <sig>`: Measure percentage peak overshoot relative to step amplitude.
* `--meas-from <time>`: Specify start time for measurement evaluation window.
* `--meas-to <time>`: Specify stop time for measurement evaluation window.
* `--meas-out <file>`: Output path for measurement results table CSV.
* `--tf <out> <in>`: Run small-signal DC transfer function analysis ($\partial out/\partial in$, $R_{in}$, $R_{out}$).
* `--tf-out <file>`: Output path for DC transfer function metrics CSV.

## Documentation
* **[User Guide](doc/UserGuide.md)**: Setup, compilation, command-line usage, backends (`vm`, `c`, `wasmgc`), waveform viewing, and simulation workflows.
* **[Architecture Guide](doc/ArchitectureGuide.md)**: Four-stage compiler/simulator pipeline, memory architecture, SSA optimizer, lowering, C99 backend, discrete-event VM, continuous DAE solver, and pure-Haskell FST writer.
* **[Adding Analog Analyses Playbook](doc/AddingAnalogAnalyses.md)**: Developer blueprint and checklist for implementing new SPICE-like analog and post-processing features.
* **[Adding a Simulation Backend Playbook](doc/AddingABackend.md)**: Guide to `Zeno.Lowering.Design` (`LoweredDesign`), runtime ABI requirements, C99 backend conventions, and `wasmgc` bring-up.
* **[VHDL-AMS Modeling Guide](doc/VHDL-AMS-Guide.md)**: In-depth tutorial and reference for analog and mixed-signal modeling (IEEE 1076.1-2017).
* **[IR & ISA Specification](doc/IRSpecification.md)**: Formal specification of the register-based IR, `MemoryPool` & unboxed vector pools, instruction set, and native intrinsics.
* **[Optimizer Guide](doc/OptimizerGuide.md)**: In-depth guide to the Stage 3 SSA/inter-process optimization passes and Stage 4 lowering pipeline.
* **[Semantic Analysis & Type System API](doc/SemanticAPI.md)**: Specification of `Zeno.Semantic`, symbol tables, type checking, overload resolution (`OverloadResolver`), and resolved AST (`RAST`).
* **[Frontend & Parser API](doc/ParserAPI.md)**: Detailed specification of tokens, lexing, `peek`-dispatched parser combinators, and located AST structures.
* **[Feature Support Matrix](doc/SupportMatrix.md)**: Compliance checklist for VHDL-2019, VHDL-AMS, execution backends, and standard packages.
* **[Ngspice Verification Test-Bed](spice/README.md)**: Differential cross-validation benchmark suite comparing Zeno against Berkeley Ngspice.

## Directory Structure
* `app/`: CLI entry point (`Main.hs`).
* `doc/`: Architecture specifications, user guides, API references, and feature support matrices.
* `examples/`: Mixed-signal VHDL-AMS reference designs (`01_buck_converter`, `02_pll_synthesizer`, `03_dc_motor_governor`).
* `lib/`: Standard VHDL (`std/` — 4 packages) and IEEE (`ieee/` — 25 packages) source files.
* `microwatt/` & `neorv32/`: OpenPOWER (with VHPIDIRECT C helpers) and RISC-V SoC system verification harnesses (`./microwattsim.sh`, `./neorv32sim.sh`).
* `spice/`: Ngspice differential verification suite and benchmark circuits (`./spice/run_comparison.py`).
* `src-compat/`: GHC (`src-compat/ghc/`) and MicroHs (`src-compat/mhs/`) platform shims (`Zeno.Compat.IO`, `Zeno.Compat.System`).
* `src/Zeno/Frontend/`: Lexer, `peek`-driven Parser, located AST definitions, Combinators, and Pretty printer.
* `src/Zeno/Library.hs`: VHDL library search path discovery (`-L`, `ZENO_LIB_PATH`, unit ordering) and transitive external library loading.
* `src/Zeno/Semantic/`: Two-phase semantic checker (`decorateParsedDesign`, `analyzeDecoratedDesign`, `analyzeMultiLibraryDesign`), Type System, `SymbolTable`, `OverloadResolver`, `RAST`, and lazy 29-package `StdLib/`.
* `src/Zeno/Elaboration/`: Hierarchical RAST Elaborator, `Core` IR definitions, and IR lowering passes (`ClockGating`, `CombinatorialDAG`, `FSMLowering`).
* `src/Zeno/Optimization/`: SSA optimization pipeline (`SSA.hs`, `Allocator.hs`, `DeadSignalElimination.hs`, `ProcessCombining.hs`, `src/Zeno/Optimization.hs`).
* `src/Zeno/Lowering/`: Backend-neutral `LoweredDesign` & vector register specialization (`Design.hs`, `Vector.hs`, `src/Zeno/Lowering.hs`).
* `src/Zeno/Backend/C/`: 13-module compiled C99 backend (`--backend c`), pure-C FST writer, TR-BDF2 AMS runtime, and VHPIDIRECT linking.
* `src/Zeno/Execution/`: Discrete-Event VM simulation engine, continuous-time DAE solver (`AMS.hs`), Markowitz sparse solver (`Sparse.hs`), AC/DC/FFT/Meas/TF analyses, ASCII waveform viewer, and Disassembler.
* `src/Zeno/FST/`: Zero-dependency, pure Haskell Fast Signal Trace (FST) waveform writer with FastLZ and LZ4 compression.
* `test/`: Unit (`test/Spec.hs`, 11 test modules) and VHDL integration (`test/vhdl_suite/`, 180 tests) suites.

## Current Status
* **Phase 1: Frontend** [COMPLETED] - VHDL-2019 / AMS Lexer, `peek`-dispatched Parser (no backtracking `try`), and located AST.
* **Phase 2: Semantic Analysis** [COMPLETED] - Type system, hierarchical `SymbolTable`, `OverloadResolver`, and `RAST` generation.
* **Phase 3: Standard Libraries** [COMPLETED] - 29 lazily compiled embedded `std` (4) and `ieee` (25) packages (digital, fixed/float, and 7 physical/constant disciplines).
* **Phase 4: Digital Simulation & Lowering** [COMPLETED] - SSA optimizer pipeline, process combining, dead signal elimination, clock gating, Stage 4 `LoweredDesign`, VM engine, pure-Haskell FST writer, and `--log-level` severity filtering.
* **Phase 5: Analog & Mixed-Signal Simulation Engine (VHDL-AMS)** [COMPLETED] -
  IEEE 1076.1-2017 continuous DAE engine with TR-BDF2 composite L-stable
  integration, Milne adaptive LTE step control, Threshold Markowitz Sparse
  LU solver (`vm`, $N > 30$), damped Levenberg-Marquardt solver, mixed-signal synchronization
  (`'above`, `'delayed`, `'slew`, `'ramp`, `'ltf`, `'ztf`, `'limit`, `break`),
  Small-Signal AC Frequency Analysis (`vm`: $(G + j\omega C)\tilde{x} = \tilde{b}$,
  native `spectrum` sources, Bode metrics, CSV export, ASCII plots), DC Parameter
  Sweep Analysis (`vm`: natural homotopy continuation, adaptive step bisection,
  secondary sweeps, non-linear transfer metrics, `dc_sweep.csv`, ASCII plots),
  Transient Waveform FFT Analysis (`vm` & `c`: Radix-2 DIT FFT, linear resampling,
  coherent-gain normalized Hann/Hamming/Blackman/Flat-Top/Rect windows, THD/SINAD/ENOB/SFDR),
  Automated Transient Measurements (`--meas-*`), and Small-Signal DC Transfer Function
  (`vm`: `--tf <out> <in>`). Cross-validated against Berkeley Ngspice.
* **Phase 6: Compiled C99 Backend & FFI** [COMPLETED] -
  13-module C99 codegen backend (`--backend c`, `-o <file>`) lowering digital IR, vectors,
  TR-BDF2 AMS equations, pure-C FST tracing, `--log-level` filtering, and `VHPIDIRECT` FFI (`--vhpi`), alongside `wasmgc` lowering stub plumbing (`--backend wasmgc`).
