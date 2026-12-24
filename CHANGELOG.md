# Changelog

All notable changes to Zeno are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/).

## [0.4.0.0] — 2026-12-24

### Added
- **CLI Generic Overrides (`-g` / `--generic`):**
  - Added repeatable `-g NAME=VALUE`, `-gNAME=VALUE`, `-g=NAME=VALUE`, `--generic NAME=VALUE`, and `--generic=NAME=VALUE` flags to override top-level entity (or configuration target entity) generics on both `--backend vm` and `--backend c`.
  - Supports case-insensitive matching, last-override-wins deduplication, unknown-generic elaboration errors, full VHDL expression parsing via `parseExprText`, and unquoted values for `string` generics (e.g., VUnit `runner_cfg`).
- **`std.env.stop(status)` / `finish(status)` Exit-Code Propagation:**
  - Both `--backend vm` and `--backend c` now exit with the non-zero integer status supplied to `std.env.stop(status)` or `std.env.finish(status)`. Calling `stop(0)` / `finish(0)` preserves non-zero failure status if an assertion error/failure occurred.
- **OSVVM Compatibility & Standard Library Additions:**
  - Verified full 47-file OSVVM semantic analysis along with OSVVM demos and package smoke tests (`scripts/run_osvvm_tests.sh`, 17/17 passing on VM).
  - Added missing `std` and `ieee` declarations/bodies (`math_real`, `numeric_std`, `numeric_std_unsigned`, `std_logic_1164`, and `textio`).
  - Added 2-argument `to_string(value: real; digits: natural)` across `std.env`, implicit `std.standard` resolution, VM backend, and C99 backend.
- **Tests & Documentation:**
  - Updated `doc/zeno.1` and user documentation for `-g` / `--generic` flags.
  - Added `test/CLITest.hs`, `[pkgFilePathsNoSpanCollision]` in `test/LibraryTest.hs`, and VHDL regression tests covering OSVVM patterns, scoping, `deallocate`, `to_string`, character/enum comparisons, and protected types.

### Changed
- Standardized remaining source/test license headers to Apache-2.0 to remove BSD-3 ambiguities.
- Updated `AST.Concat` type inference to strip fixed LHS ranges so expressions like `s'reverse_range` do not bake in the left operand's length.

### Fixed
- **Scoping & Protected Types:**
  - Fixed ambiguous cross-package scoping and entity `use`-clause scoping.
  - Evaluated protected-type method actuals in the caller's subprogram/protected-type scope instead of the callee's sibling method scope.
  - Preserved `csNextSubprogId` across `speculate` rollbacks to prevent `SubprogId` collisions overwriting compiled subprograms.
  - Fixed package-body protected-type isolation, forward subprogram stubs, and shared-variable/parameter collisions.
  - Fixed `deallocate` dispatch when a protected type defines a method named `Deallocate`.
- **Enums, Strings & Literals:**
  - Fixed `piStaticEnv` leaking inherited `std.standard` enum literals and overwriting `AlertLogPkg.AlertType` (`FAILURE`, `ERROR`, `WARNING`) under `OsvvmContext`; propagated discrete enum index types as `eeExpectedType` during array indexing.
  - Fixed `to_string(slv)` emitting control characters instead of spaces, `to_string(std_logic)` formatting as `"true"`, and `concatValues` packing ASCII strings into `VLogicVector` when concatenated with logic literals like `"0"`.
  - Fixed relational literal type propagation and enabled unambiguous untyped character literal comparisons (`'A' < 'a'`, etc.) with `character` ordinal semantics on VM and C backends.
- **Diagnostics:**
  - Replaced `SrcSpan`-only package file lookups with a collision-free package-name-to-file map (`pdPkgFilePaths` / `adPkgFilePaths` / `uePkgFilePaths`), fixing misattributed file paths in cross-package protected-type method errors.
- **VM & C Backends:**
  - Fixed `mod`/`rem` on `VTime`, static `integer'high`/`integer'low`, null dynamic slices, `StoreSlice` on GC heap references, slice-on-access bounds/direction handling, SoA/AoS coercion, protected-method coroutine writebacks, `std.textio.write` overload selection, large runtime array allocation, premature stop in C backend, and C backend infinite recursion.
  - Fixed `--ascii-wave` missing `Value` constructors.

## [0.3.0.0] — 2026-12-21

### Added
- **macOS (`arm64`) & Windows (`x86_64`) Support:**
  - Both `--backend vm` and `--backend c` now build and pass the full test suites on Linux, macOS, and Windows.
  - Added `macos-latest` and `windows-latest` jobs to `.github/workflows/ci.yml` and `.github/workflows/release.yml` (producing `zeno-<version>-macos-arm64.tar.gz` and `zeno-<version>-windows-x86_64.zip`).
  - Added `.gitattributes` to preserve LF line endings for byte-exact VHDL file I/O test fixtures (`test/vhdl_suite/*.txt`) on Windows.

### Changed
- **Cross-Platform C Backend & Test Portability:**
  - Emitted C99 runtime now supports native Windows (`<io.h>`, `<windows.h>`, `_chsize_s`/`_fileno`, `GetSystemTimeAsFileTime`, `gmtime_s`/`localtime_s`) alongside POSIX.
  - `Zeno.Backend.C.Emit` now omits `-s` on macOS, adds `.dylib` `-Wl,-rpath` handling, accepts both `/` and `\` path separators in `splitDir`/`extOf`, omits `-fPIC` on Windows, and appends `.exe` to temporary Windows simulation binaries.
  - Updated `run_tests.sh` to use POSIX-compliant `grep -E` syntax for macOS BSD `grep`.
  - Updated `test/CTest.hs` to consolidate sanitizer checks into `runSanCheck` and skip ASan+UBSan on Windows MinGW-w64 (where `libasan`/`libubsan` are typically absent).

### Fixed
- Silenced Clang `-Werror,-Wunused-function` warnings on unused `static inline` helpers in single-TU C backend builds (`#pragma clang diagnostic ignored "-Wunused-function"`), fixing `--backend c` with Apple Clang.
- Replaced lazy `readFile` with strict `TIO.readFile` in `parseTrajFile` to prevent open-handle `DeleteFile` failures during temp-directory cleanup on Windows.
- Normalized path separators in `test/LibraryTest.hs` (`caseInsensitiveAndExplicitMapping` and `searchPathPriority`) for Windows.
- Omitted unused `g_reg_loc` declarations/definitions in the C backend when `compactLocs` is empty (fixing `-Werror=unused-const-variable=` on 0-signal designs).

## [0.2.0.0] — 2026-12-19

### Added
- **CLI & Backend Controls:**
  - Added `--c-opt <0|1|2|3>` flag to select the C compiler optimization tier for `--backend c` (default: `1`; `3` enables LTO).
  - Added backend compilation phase timing output.
- **Examples:**
  - Added 64-bit LFSR example project.
  - Added scripts to clone and run the Microwatt PowerPC 64-bit CPU and NeoRV32 RISC-V SoC examples.
- **CI & Release Automation:**
  - Added GitHub Actions `ci.yml` and `release.yml` workflows (building static Linux binaries and packages; migrated to Node.js 24 actions).

### Changed
- **C Backend Performance & Compile Time:**
  - Default C backend optimization level changed to `-O1` (faster compilation with comparable simulation speed).
  - Promoted hot intra-process registers to C stack locals instead of the shared memory pool (~30% simulation speedup on large designs).
  - Inlined static-wait fast path and optimized direct vector element scheduling.
  - Converted cold `static inline` runtime helpers to `ZENO_RT_FN` so they are compiled once per design instead of per shard.
  - Hoisted and coalesced repeated `LoadEvent` / `LoadLastValue` queries within C backend processes.
- **Documentation:**
  - Rewrote `README.md` to be user-facing and updated documentation for the new examples.
- **Packaging Hygiene:**
  - Removed non-portable `-optl-Wl,-s` from `zeno.cabal` to satisfy `cabal check` / Hackage portability rules.

### Fixed
- **FST Enumeration Table Compatibility with GTKWave (VM & C backends):**
  - Escape ASCII whitespace and NUL bytes inside FST enum table fields (fixing VHDL `character`'s literal `' '` breaking GTKWave's space-delimited token count check and triggering `nonsequential enum tables definition encountered`).
  - Emit enum table references (`TokEnumTableRef`) immediately before `TokVar` instead of after, matching GTKWave's expectation that refs apply to the next declared variable.
  - Deduplicate FST enum table definitions in the C backend (`fbsEnumTables`), matching the VM backend.
- **Elaboration & Optimization:**
  - Fixed concatenation of `VString` with `VArray` character enums failing to flatten to a `VString`.
  - Fixed dead-signal elimination when tracing is disabled (`--trace-none`).
- **Dependency Ordering:**
  - Fixed compiler unit ordering issue discovered when building the Microwatt example.

## [0.1.0.0]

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
