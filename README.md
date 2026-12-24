# Zeno

**Zeno** is a fast, self-contained **VHDL-2019** (IEEE 1076-2019) and **VHDL-AMS** (IEEE 1076.1-2017) discrete-event and mixed-signal simulator with zero external runtime library dependencies. It scales from small analog/mixed-signal circuits to **large-scale multi-file digital SoC designs**, including full dual-core RISC-V SMP (`NEORV32`) and 64-bit OpenPOWER (`Microwatt`) systems running firmware.

## Highlights

- **VHDL-2019 & VHDL-AMS in one tool:** Discrete-event digital simulation alongside continuous-time DAE simulation (`quantity`, `terminal`, simultaneous statements, `'dot`, `'integ`, `'above`, `'delayed`, `break`).
- **Built for large-scale digital projects:** Automatic cross-file/library dependency ordering (`-L`, `--work`), SSA & clock-gated optimization, and a native C99 backend capable of simulating full multi-core CPUs and SoCs at native speed (see [NEORV32](examples/04_neorv32/) and [Microwatt](examples/05_microwatt/)).
- **Two execution modes:**
  - **Bytecode VM (`--backend vm`, default):** Fast edit-compile-run turnaround with full mixed-signal and SPICE-class analysis support.
  - **Native C99 (`--backend c`):** Ahead-of-time C99 code generation compiled via your system C compiler (`gcc`/`clang`/`cc`) for high-throughput or standalone `-o` simulation executables, with `VHPIDIRECT` FFI (`--vhpi`).
- **Batteries included:** All 29 `std` and `ieee` packages (including `fixed_pkg`, `float_pkg`, and AMS physical disciplines) are built directly into the binary, with support for the [OSVVM](https://github.com/OSVVM/OSVVM) verification library.
- **Built-in FST waveforms:** Pure-Haskell/C99 Fast Signal Trace (`.fst`) waveform output compatible with GTKWave and Surfer (no external `zlib` needed).
- **SPICE-class analog & post-processing analyses:** Small-signal AC (`--ac`), DC sweep (`--dc`), DC transfer function (`--tf`), transient FFT (`--fft`), and automated waveform measurements (`--meas-*`), validated against Ngspice ([spice/README.md](spice/README.md)).

---

## Installation

### Pre-built Binaries & Packages

Download platform archives and packages from the [GitHub Releases](https://github.com/zeno-eda/zeno/releases) page:

- **Linux (x86_64 & arm64):**
  - **Debian / Ubuntu:** `sudo apt install ./zeno_<version>_<arch>.deb`
  - **Fedora / RHEL / Rocky / Alma:** `sudo dnf install ./zeno-<version>.<arch>.rpm`
  - **Static tarball:** Unpack the `.tar.gz` and place `zeno` anywhere on your `PATH`.
- **macOS (arm64):** Unpack `zeno-<version>-macos-arm64.tar.gz` and place `zeno` anywhere on your `PATH`.
- **Windows (x86_64):** Extract `zeno-<version>-windows-x86_64.zip` and add the folder containing `zeno.exe` to your `PATH`.

> **Note:** `--backend vm` has zero external dependencies. Install a C99 compiler (`gcc` or `clang` — e.g., Xcode Command Line Tools on macOS, MinGW-w64 on Windows) if you plan to use `--backend c`.

### Building from Source

Requires **GHC** (`cabal-install`) — all dependencies are standard GHC boot libraries (no third-party Hackage packages needed).

```bash
# Build and install to ~/.local/bin (or ~/.cabal/bin)
cabal install exe:zeno

# Or build locally and run via cabal
cabal build exe:zeno
```

*(Zeno also compiles with [MicroHs](https://github.com/augustss/MicroHs) via `mcabal build`.)*

---

## Quick Start

### 1. Check syntax and types (no simulation)

```bash
zeno my_design.vhd
```

### 2. Run a simulation (VM backend)

```bash
zeno design.vhd testbench.vhd --top tb --stop-time 10us
```

Signals and quantities are written to `waveform.fst` by default. Open it in GTKWave or Surfer, or inspect waveforms directly in your terminal with `--ascii-wave`.

### 3. Compile to a native executable (`--backend c`)

```bash
# Compile and run immediately (disable tracing for maximum speed)
zeno design.vhd testbench.vhd --top tb --backend c --trace-none --stop-time 1ms

# Emit a standalone simulator binary for repeated runs
zeno design.vhd testbench.vhd --top tb --backend c -o sim_bin
./sim_bin --stop-time 10ms
```

### 4. Multi-library projects

```bash
# Map external library search paths and target libraries positionally
zeno -L mylib=./build/mylib --work work_pkg pkg.vhd --work work top.vhd --top top_tb
```

Zeno automatically orders design units across input files by dependency unless `--no-auto-order` is passed.

### 5. Run the bundled examples

See [examples/README.md](examples/README.md) for runnable mixed-signal designs (`01_buck_converter`, `02_pll_synthesizer`, `03_dc_motor_governor`), a compact digital RTL starter (`06_lfsr_64bit`), and full-system SoC launchers (`04_neorv32` RISC-V SMP and `05_microwatt` OpenPOWER + MicroPython, fetched from upstream on first run):

```bash
./examples/01_buck_converter/run.sh
```

---

## Common CLI Options

Run `zeno --help` or `man zeno` ([doc/zeno.1](doc/zeno.1)) for the full list, or see the [User Guide](doc/UserGuide.md).

| Option | Purpose |
|---|---|
| `--top <entity>` | Top-level entity or configuration to simulate (omit for check-only mode) |
| `-g, --generic <K=V>` | Override a top-level entity generic (repeatable, e.g. `-gWIDTH=8`) |
| `--stop-time <time>` | Stop time (`50ns`, `10us`, `1ms`, etc.; default: `1ms`) |
| `--backend <vm\|c>` | Execution backend (`vm` default, or compiled `c`) |
| `-o, --output <file>` | Emit compiled executable or `.c` source (`--backend c`) |
| `-L, --lib-path <dir\|lib=dir>` | Add VHDL library search directory (or set `ZENO_LIB_PATH`) |
| `--work <lib>` | Target library for subsequent input files (default: `work`) |
| `--wave <file>` | FST waveform output file (default: `waveform.fst`) |
| `--trace-all` / `--trace-none` | Enable all signal tracing (default) or disable tracing for speed |
| `--trace-sig <pattern>` | Trace matching signal paths (supports `*` wildcards) |
| `--vhpi <file>` | Link C source, object, or shared library (`.so`/`.dylib`/`.dll`) for `VHPIDIRECT` FFI (`--backend c`) |
| `--log-level <level>` | Minimum severity to print (`note`, `warning`, `error`, `failure`, `none`) |
| `--ascii-wave` | Print compact ASCII waveforms to stdout |
| `--ac`, `--dc`, `--tf` | Small-signal AC, DC sweep, and DC transfer function analyses (`vm`) |
| `--fft`, `--meas-*` | Transient FFT/THD/ENOB and waveform measurements (`vm` & `c`) |
| `-V, --version` / `--help` | Print version or help |

---

## Documentation

### User & Modeling Guides
- **[User Guide](doc/UserGuide.md)** — Installation, workflows, library paths, backends, and waveform viewing.
- **[VHDL-AMS Modeling Guide](doc/VHDL-AMS-Guide.md)** — Analog and mixed-signal modeling tutorial and reference (IEEE 1076.1-2017).
- **[Feature Support Matrix](doc/SupportMatrix.md)** — Supported VHDL-2019, VHDL-AMS, standard packages, and backend features.
- **[Examples](examples/README.md)** — VHDL-AMS mixed-signal designs and upstream CPU/SoC launchers (`NEORV32`, `Microwatt`).
- **[Ngspice Comparison Suite](spice/README.md)** — Cross-validation benchmarks against Berkeley Ngspice (`./spice/run_comparison.py`).
- **[Changelog](CHANGELOG.md)** — Release history and known limitations.

### Developer & Architecture Docs
- **[Architecture Guide](doc/ArchitectureGuide.md)** — Compiler/simulator pipeline, SSA optimizer, C99 codegen, and DAE solver.
- **[IR & ISA Specification](doc/IRSpecification.md)** — Register-based IR and memory pool design.
- **[Optimizer Guide](doc/OptimizerGuide.md)** — SSA passes and Stage 4 lowering.
- **[Parser API](doc/ParserAPI.md)** & **[Semantic API](doc/SemanticAPI.md)** — Frontend lexing, parsing, symbol tables, and `RAST`.
- **[Adding a Backend](doc/AddingABackend.md)** & **[Adding Analog Analyses](doc/AddingAnalogAnalyses.md)** — Contributor extension guides.

### Running the Test Suites

```bash
cabal test                 # Unit, elaborator, optimizer, FST, C backend, and library tests
./run_tests.sh             # VHDL & VHDL-AMS integration test suite
./spice/run_comparison.py  # Differential verification against Ngspice (optional)
```

---

## License

Licensed under the **Apache License, Version 2.0**. See [LICENSE](LICENSE).
