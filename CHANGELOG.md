# Changelog

All notable changes to Zeno are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/).

## [Unreleased] — 0.1.0.0

### Added
- **VHDL-2019 & VHDL-AMS Compiler Pipeline:**
  - `Frontend`: `peek`-dispatched lexer and parser with caret error reporting, block comments, and VHDL-2019 relaxed syntax.
  - `Semantic`: Two-phase semantic analyzer, overload resolver, resolved AST (`RAST`), and 29 lazily compiled embedded `std` (4) and `ieee` (25) packages (digital, fixed/float, and 7 AMS physical/constant disciplines).
  - `Elaboration` & `Optimization`: Hierarchical RAST elaboration, SSA optimization passes (constant folding, CSE, LICM, subprogram inlining, process combining, dead signal/process elimination), clock gating, combinatorial DAG levelization, and FSM lowering.
  - `Lowering`: Backend-neutral `LoweredDesign` IR with unboxed vector specialization.
- **Execution Backends:**
  - **Discrete-Event & AMS VM (`--backend vm`, default):** Unboxed discrete-event kernel, continuous TR-BDF2 composite DAE solver with adaptive LTE step control, and Threshold Markowitz sparse LU factorization for larger circuits ($N > 30$).
  - **Compiled C99 Backend (`--backend c`, `-o <file>`):** Standalone C99 code generator supporting digital execution, TR-BDF2 AMS simulation, pure-C FST tracing, and `VHPIDIRECT` C FFI (`--vhpi`).
- **SPICE-Style Analyses & Waveform Output:**
  - Zero-dependency pure-Haskell FST writer (`Zeno.FST`) and C99 FST writer with FastLZ/LZ4 compression (`--wave`, `--trace-all`, `--trace-none`, `--trace-sig`, `--ascii-wave`).
  - Transient FFT & distortion metrics (`--fft`), automated transient waveform measurements (`--meas-*`), small-signal AC sweeps (`--ac`), nested DC parameter sweeps (`--dc`, `--dc2`), and small-signal DC transfer function (`--tf`).
- **Library Management & CLI:**
  - VHDL library search paths (`-L`, `--lib-path`, `ZENO_LIB_PATH`), positional `--work <lib>`, and automatic cross-library/unit dependency ordering (`--no-auto-order` to preserve CLI order).
  - `-V` / `--version`, `--help`, `--log-level`, `--no-opt`, `--top`, `--stop-time`, and `--dasm`.
- **Portability & Packaging Hygiene:**
  - Boot-library-only dependencies compatible with both GHC and MicroHs (`mcabal`) via `src-compat/ghc` and `src-compat/mhs`.
  - Apache License 2.0 (`LICENSE`), PVP dependency bounds, and `cabal check` hygiene in `zeno.cabal`.

### Known Limitations
- `--backend wasmgc` is currently a `LoweredDesign` validation stub rather than a full WasmGC code generator.
- Small-signal and DC analyses (`--ac`, `--dc`, `--dc2`, `--tf`) are only supported on `--backend vm` (not `--backend c`).
- `VHPIDIRECT` foreign subprograms (`--vhpi`) are only supported on `--backend c` (not `--backend vm` or `wasmgc`).
- C99 backend currently targets POSIX toolchains (Windows native paths and `.dll` linking are not yet implemented; WSL2 is recommended on Windows).
