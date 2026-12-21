# Zeno User Guide

Zeno is a high-performance VHDL-2019 and VHDL-AMS (IEEE 1076.1-2017) continuous-time simulator written in Haskell. It compiles under both the standard Glasgow Haskell Compiler (GHC) and the lightweight MicroHs.

---

## 1. Prerequisites

To build Zeno, you will need either:
*   **GHC and Cabal**: The standard Haskell toolchain (GHC 9.2+ recommended).
*   **MicroHs (`mhs` and `mcabal`)**: A lightweight Haskell compiler.

**Dependencies:**
No external C runtime libraries are required to build Zeno or write compressed FST waveforms (compression is implemented in pure Haskell). When using the compiled C99 backend (`--backend c`), a standard C99 compiler (`$CC`, `gcc`, `clang`, or `cc`) is invoked automatically at compile/run time.

---

## 2. Building Zeno

### Building with GHC (Recommended)
```bash
cabal build
```
The compiled executable will be located in `dist-newstyle/build/.../zeno` and can be invoked directly or via `cabal run zeno -- [args]`.

### Building with MicroHs
```bash
mcabal build
```

---

## 3. Running the Simulator

### Basic Usage
```bash
zeno <file1.vhd> <file2.vhd> ... [options]
```

### Command-Line Options

| Option | Description |
| :--- | :--- |
| `--help` | Show usage instructions and exit. |
| `-V, --version` | Show version information and exit. |
| `-L, --lib-path <dir>` | Add a VHDL library search directory or `<lib>=<dir>` mapping (repeatable; also read from `ZENO_LIB_PATH`). |
| `--work <lib>` | Switch target VHDL library for subsequent input files on the CLI (positional; default: `work`). |
| `--no-auto-order` | Preserve exact CLI file and `--work` library order instead of automatically sorting units by dependency. |
| `--backend <target>` | Select execution/codegen target: `vm` (default), `c` (compiled C99 native executable), or `wasmgc` (currently a `LoweredDesign` validation stub). |
| `-o, --output <file>` | Output path for compiled backend artifacts (infers `wasmgc` for `.wasm` files and `c` otherwise; cannot be combined with `--backend vm`). |
| `--top <entity>` | Specify the top-level entity or configuration to simulate. If omitted, Zeno performs lexical, syntax, and semantic checks without executing. |
| `-g, --generic <NAME=VALUE>` | Override a top-level entity generic (repeatable; also accepts `-gNAME=VALUE`, `-g=NAME=VALUE`, and `--generic=NAME=VALUE`). Matches case-insensitively with last-value-wins semantics. Values are parsed as VHDL expressions; unquoted values are accepted for `string` generics. |
| `--stop-time <time>` | Specify the simulation stop time using standard VHDL units (e.g. `100ns`, `50us`, `1ms`). Default: `1ms`. |
| `--wave <file>` | Custom output path for waveform dump (e.g. `--wave out.fst`). Default: `waveform.fst`. |
| `--trace-all` | Trace all signals and quantities (default). |
| `--trace-none` | Disable waveform tracing entirely to maximize simulation throughput. |
| `--trace-sig <path>` | Trace specific signals matching a hierarchical path (supports `*` wildcards, e.g. `--trace-sig 'top.clk*'`). |
| `--vhpi <file>` | Link C source, object, or shared library files for `VHPIDIRECT` foreign functions on `--backend c` (repeatable). |
| `--log-level <level>` | Filter `report` and `assert` output by minimum severity: `note` (default), `warning` (`warn`), `error`, `failure`, `none` (`quiet`). Also accepts `--log-level=<level>`. |
| `--ascii-wave` | Live timeline of traced signals (or ASCII plot in AC/DC/FFT mode). |
| `--no-opt` | Disable ahead-of-time optimization passes (subprogram inlining/IR opts; wait-procedure inlining and Stage 4 lowering still run). |
| `--dasm [target]` | Disassemble bytecode for processes/subprograms (`all`, ID, path, or name). |
| `--ac <fmt> <N> <f1> <f2>` | Run Small-Signal AC Frequency Analysis (`vm` only; `dec`, `oct`, `lin`, or shorthand `--ac <f1> <f2>` defaulting to `dec 10`). |
| `--ac-out <file.csv>` | Output path for AC frequency response CSV data (default: `ac_response.csv`). |
| `--ac-in <quantity>` | Designate input stimulus quantity (or automatic via `spectrum`). |
| `--ac-sig <quantity>` | Specify observed output quantity for metrics and Bode plot. |
| `--dc [mode] <src> <start> <stop> [step]` | Run DC Parameter Sweep Analysis (`vm` only; fixed step or `lin`/`dec`/`oct <N>`). |
| `--dc2 [mode] <src> <start> <stop> [step]` | Specify secondary nested DC parameter sweep. |
| `--dc-out <file.csv>` | Output path for DC parameter sweep CSV data (default: `dc_sweep.csv`). |
| `--dc-sig <quantity>` | Specify observed output quantity for DC metrics and transfer curve. |
| `--fft <quantity>` | Run Transient FFT and Harmonic Distortion Analysis on quantity (`vm` and `c`). |
| `--fft-start <time>` | Analysis window start time (e.g. `10us`, `0.5ms`). Default: `0s`. |
| `--fft-stop <time>` | Analysis window stop time. Default: end of simulation. |
| `--fft-points <N>` | FFT points (power of 2: 512, 1024, 2048, 4096). Default: `2048`. |
| `--fft-window <type>` | FFT window function (`hann`, `hamming`, `blackman`, `flattop`, `rect`). |
| `--fft-out <file.csv>` | Output path for FFT frequency spectrum CSV data. |
| `--meas-delay <trig> <v1> <targ> <v2>` | Measure propagation delay between level crossings. |
| `--meas-rise <sig> [vLo] [vHi]` | Measure waveform rise time (default: 10% to 90%). |
| `--meas-fall <sig> [vHi] [vLo]` | Measure waveform fall time (default: 90% to 10%). |
| `--meas-width <sig> <th >` | Measure pulse width at threshold voltage. |
| `--meas-period <sig> [th]` | Measure period between consecutive rising crossings. |
| `--meas-freq <sig> [th]` | Measure oscillation frequency (1 / period). |
| `--meas-max <sig>` | Measure peak maximum voltage. |
| `--meas-min <sig>` | Measure peak minimum voltage. |
| `--meas-pp <sig>` | Measure peak-to-peak amplitude ($V_{max} - V_{min}$). |
| `--meas-avg <sig>` | Measure continuous non-uniform trapezoidal average voltage. |
| `--meas-rms <sig>` | Measure true continuous piece-wise quadratic RMS voltage. |
| `--meas-integ <sig>` | Measure definite integral of continuous waveform. |
| `--meas-settle <sig> [tol]` | Measure settling time to tolerance band (default: +/-2%). |
| `--meas-overshoot <sig>` | Measure percentage peak overshoot relative to step amplitude. |
| `--meas-from <time>` | Measurement evaluation window start time. |
| `--meas-to <time>` | Measurement evaluation window stop time. |
| `--meas-out <file.csv>` | Output path for measurement results table CSV. |
| `--tf <out> <in>` | Perform Small-Signal DC Transfer Function analysis (`vm` only, equivalent to SPICE `.tf`), reporting gain, $R_{in}$, and $R_{out}$. |
| `--tf-out <file.csv>` | Output path for `.tf` results CSV (`output_qty,input_src,transfer_gain,gain_unit,input_resistance_ohms,output_resistance_ohms,status`). |

### Execution Backends & C99 Standalone Binaries
* **VM Backend (`--backend vm`, default):** Executes `LoweredDesign` directly in Haskell, supporting digital simulation, transient AMS, `--ac`, `--dc`, `--tf`, `--fft`, `--meas-*`, and `--log-level`. Both backends propagate non-zero exit codes from `std.env.stop(status)` / `std.env.finish(status)` (while keeping assertion failures non-zero if `status` is `0`).
* **C99 Backend (`--backend c`):** Lowers the design to C99 and compiles it via `$CC` (`gcc`/`clang`/`cc`). With `-o <out>`, emits a standalone executable; without `-o`, compiles to a temporary binary and runs it immediately. Supports digital simulation, transient AMS, `--fft`, `--meas-*`, `--wave`, `--log-level`, and `VHPIDIRECT` FFI (`--vhpi`). Compiled binaries also accept `--stop-time <time>`, `--traj-out <file>`, and `--log-level <level>`.
* **WasmGC Target (`--backend wasmgc`):** Currently parses CLI routing and validates `LoweredDesign` lowering via `runCompiledBackendStub`.

### Working with VHDL Libraries (`-L`, `ZENO_LIB_PATH`, `--work`)

Zeno compiles VHDL libraries directly from source during a single invocation (no separate pre-compiled library database files are written to disk). Two complementary workflows are supported:

#### 1. Library Search Paths (`-L`, `--lib-path`, `ZENO_LIB_PATH`)
Organize reusable pure-VHDL libraries as directories under a shared root, or map a logical library name directly to a directory:

```text
my_libs/
  lib_a/
    pkg_a.vhd
    pkg_a_body.vhd
  lib_b/
    pkg_b.vhd      # may reference: library lib_a; use lib_a.pkg_a.all;
    helper.vhd
```

When your design writes `library lib_b; use lib_b.pkg_b.all;`, Zeno automatically discovers `lib_b` and any libraries it transitively depends on (`lib_a`):

```bash
# Search a directory containing <libname>/ subdirectories, plus an explicit <lib>=<dir> mapping:
zeno -L ./my_libs --lib-path=uart=./vendor/uart/rtl top_tb.vhd --top top_tb

# Or set ZENO_LIB_PATH (':' separated on Linux/macOS, ';' separated on Windows):
export ZENO_LIB_PATH="./my_libs:uart=./vendor/uart/rtl"
zeno top_tb.vhd --top top_tb
```

* **Search order:** (1) `-L` / `--lib-path` flags in CLI order, (2) `./.zeno/libs`, (3) `ZENO_LIB_PATH`, (4) `$XDG_DATA_HOME/zeno/libs` (or `~/.local/share/zeno/libs`), (5) `/usr/local/share/zeno/libs` and `/usr/share/zeno/libs`, alongside the embedded `std` and `ieee` packages.
* **Directory matching & ordering:** Subdirectory names are matched case-insensitively. Zeno collects all `.vhd` and `.vhdl` files under a matched library directory and topologically sorts design units so packages and entities precede bodies and architectures.

#### 2. Positional `--work` on the Command Line
You can also assign files directly on the CLI into distinct logical libraries by switching `--work <lib>` between file groups:

```bash
zeno w_helper.vhd --work=liba a1.vhd --work=libb b1.vhd --work=work tb.vhd --top tb
```

* Files before any `--work` go into `work`.
* Each `--work <lib>` (or `--work=<lib>`) switches the target library for subsequent positional files; switching back to an earlier library merges into that library.
* By default Zeno automatically coalesces `--work` libraries and topologically sorts design units both within and across libraries, so files can be passed in any order (`zeno tb.vhd rtl.vhd pkg.vhd`). Pass `--no-auto-order` to force strict CLI compilation order.
* Libraries supplied via `--work` take precedence over on-disk `-L` lookups with the same name. External libraries referenced by those files (via `library ...;`) are still resolved automatically from the search path first.
* During semantic analysis each named library has an isolated scope (`use work.pkg.all` cannot see packages declared only in `liba`). Note that during elaboration, entity and package names are currently looked up in a shared flat table, so avoid reusing identical unit names across different libraries in the same simulation.

---

## 4. Waveform Output & Visualization

When tracing is enabled (the default), Zeno generates a compressed Fast Signal Trace (`waveform.fst`) file containing both discrete-event digital signals and continuous-time analog quantities.

### Viewing in GTKWave
You can inspect analog quantities, buses, and digital logic simultaneously:
```bash
gtkwave waveform.fst
```

### Converting to VCD
If an external tool requires standard Value Change Dump (VCD) format, use the bundled `fst2vcd` utility:
```bash
fst2vcd waveform.fst > waveform.vcd
```
Continuous real quantities are exported as 64-bit IEEE double-precision floats (`$var real 64 <id> <name> $end`).

---

## 5. ASCII Waveform Viewer (`--ascii-wave`)

For terminal-only or remote SSH debugging without a GUI, Zeno provides live terminal waveform visualization:

```bash
zeno test_alu.vhd --top alu_tb --ascii-wave --trace-sig alu_tb.clk --trace-sig alu_tb.op
```

```text
ASCII Waveform Viewer - Traced Signals Legend:
  [0] alu_tb.clk (resolved)
  [1] alu_tb.op (std_logic_vector)
  [2] alu_tb.result (std_logic_vector)

              Time (s) | [0]   | [1]        | [2]       
----------------------+-------+------------+------------
        0.000000000000 | 0     | 0x00000000 | 0x00000000 
        0.000000005000 | 1     | 0x00000002 | 0x00000010 
        0.000000010000 | 0     | 0x00000002 | 0x00000010 
```

---

## 6. Simulating VHDL-AMS (Analog & Mixed-Signal)

Zeno includes a production-grade continuous Differential-Algebraic Equation (DAE) solver conforming to **IEEE 1076.1-2017**. For an in-depth guide covering physical disciplines, non-linear modeling, continuous attributes (`'dot`, `'integ`, `'delayed`, `'slew`, `'ramp`), and mixed-signal domain bridging, see the **[VHDL-AMS Modeling Guide](VHDL-AMS-Guide.md)**.

### Core AMS Constructs
* **Terminals & Natures**: Conservative physical terminals (`terminal p_in, p_out : electrical;`) supporting Kirchhoff's Laws (KCL/KVL, torque balance, heat flow).
* **Quantities**: Continuous unknowns:
  * Across quantities (potentials/voltages): `quantity v across i through p_in to ground;`
  * Through quantities (flows/currents): `i` in the declaration above.
  * Free quantities (system state variables): `quantity x_state : real := 0.0;`
* **Simultaneous Statements (`==`)**: Continuous mathematical equations solved at every time step:
  * Resistor: `v == i * 1000.0;`
  * Capacitor: `i == 10.0e-12 * v'dot;`
  * Inductor: `v == 100.0e-9 * i'dot;`
  * Nonlinear Diode: `i == 1.0e-14 * (exp(v / 0.026) - 1.0);`
* **Mixed-Signal Events (`'above`)**: Continuous threshold crossing detection:
  * `comp_out <= v'above(2.5);` (triggers a discrete digital event when $v$ crosses 2.5 V).

### Example 1: 1st-Order RC Step Response
```vhdl
library ieee;
use ieee.electrical_systems.all;

entity rc_step is
end entity;

architecture sim of rc_step is
    terminal p_in, node_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to node_out;
    quantity v_c across i_c through node_out to ground;
begin
    v_in == 10.0;
    v_r == i_r * 1000.0;       -- R = 1000 Ohm
    i_c == 10.0e-12 * v_c'dot; -- C = 10 pF (tau = 10 ns)

    process
    begin
        wait for 50 ns;
        assert abs(v_c - 9.9326) < 0.1
            report "FAIL: RC 5-tau voltage mismatch" severity error;
        wait;
    end process;
end architecture;
```

Run simulation:
```bash
zeno rc_step.vhd --top rc_step --stop-time 50ns
```

### Example 2: 2nd-Order Underdamped Resonant Tank (RLC)
```vhdl
library ieee;
use ieee.electrical_systems.all;

entity rlc_tank is
end entity;

architecture sim of rlc_tank is
    terminal p_in, n1, n_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to n1;
    quantity v_l across i_l through n1 to n_out;
    quantity v_c across i_c through n_out to ground;
begin
    v_in == 5.0;
    v_r == i_r * 20.0;         -- R = 20 Ohm
    v_l == 100.0e-9 * i_l'dot; -- L = 100 nH
    i_c == 10.0e-12 * v_c'dot; -- C = 10 pF (f0 = 159 MHz, Q = 5)

    process
    begin
        wait for 40 ns;
        wait;
    end process;
end architecture;
```

### Continuous Numerical Engine Architecture
* **TR-BDF2 Integration**: Uses composite two-stage trapezoidal / backward-differentiation formula ($\gamma = 2 - \sqrt{2}$). It is unconditionally **L-stable**, completely eliminating the artificial trapezoidal ringing common in SPICE simulators.
* **Adaptive Time-Stepping (LTE)**: The time step $h$ expands automatically during smooth settling and contracts down to sub-picoseconds during steep switching edges.
* **Sparse Matrix Factorization**: Systems with $N > 30$ active unknowns are solved with threshold Markowitz LU decomposition.

---

## 7. Small-Signal AC Frequency Analysis (`--ac`)

Zeno provides native small-signal AC frequency-domain analysis conforming to
**IEEE 1076.1-2017**. It solves the quiescent DC operating point at $t = 0$,
linearizes the continuous DAE system into static conductance $G$ and dynamic $C$
matrices, and solves the complex linear system over a swept frequency range:

$$(G + j\omega C)\tilde{x} = \tilde{b}$$

### 7.1 Running an AC Sweep
Trigger AC analysis using the `--ac` flag:
```bash
zeno <file.vhd> --top <entity> --ac <sweep_type> <points> <f_start> <f_stop> [options]
```

* **Sweep Types:**
  * `dec`: Logarithmic decade sweep (points per decade).
  * `oct`: Logarithmic octave sweep (points per octave).
  * `lin`: Linear frequency sweep (total points).
* **Frequency Units:** `Hz`, `kHz`, `MHz`, `GHz` (case-insensitive, e.g. `10Hz`, `100kHz`, `10MHz`).

### 7.2 AC Stimulus & Output Selection
* **Stimulus Specification:**
  * **Native IEEE 1076.1:** Declare a source quantity with spectrum:
    ```vhdl
    quantity v_src : real spectrum 1.0, 0.0; -- Mag = 1.0 V, Phase = 0.0 rad
    ```
  * **CLI Override:** Designate any existing quantity as the AC input:
    ```bash
    --ac-in v_in
    ```
* **Output Quantity Selection (`--ac-sig`):**
  Specify the observed output quantity:
  ```bash
  --ac-sig v_out
  ```
  If omitted, all non-internal quantities are included.

### 7.3 Output Formats & ASCII Bode Plots
* **CSV Data Export (`--ac-out`):**
  Exports full frequency response columns: `freq_hz`, `<sig>_mag_db`,
  `<sig>_phase_deg`, and `<sig>_mag`.
* **Terminal Summary Table:** Automatically extracts key control metrics:
  * DC Gain ($A_0$ in dB)
  * $-3\text{ dB}$ Bandwidth Cutoff Frequency ($f_c$)
  * High-Frequency Roll-Off Slope (dB/decade)
  * Unity-Gain Frequency ($f_{0\text{dB}}$), Phase Margin (PM), Gain Margin (GM)
* **ASCII Terminal Bode Plot (`--ascii-wave`):**
  Renders interactive Bode magnitude plots directly to stdout without GUI tools:
  ```bash
  zeno rc_filter.vhd --top rc_filter --ac dec 10 10Hz 10MHz --ac-sig v_out --ascii-wave
  ```

```text
--- ASCII Bode Magnitude Plot [dB vs Freq]: rc_filter.v_out ---
    1.0e1 Hz |   -0.0 dB | **************************************************
    3.2e1 Hz |   -0.0 dB | **************************************************
    1.0e2 Hz |   -0.0 dB | **************************************************
    3.2e2 Hz |   -0.0 dB | **************************************************
    1.0e3 Hz |   -0.0 dB | **************************************************
    3.2e3 Hz |   -0.2 dB | **************************************************
    1.0e4 Hz |   -1.4 dB | *************************************************
    3.2e4 Hz |   -6.9 dB | ********************************************
    1.0e5 Hz |  -16.1 dB | ************************************
    3.2e5 Hz |  -26.0 dB | ***************************
    1.0e6 Hz |  -36.0 dB | ******************
    3.2e6 Hz |  -46.0 dB | *********
    1.0e7 Hz |  -56.0 dB | *
```

---

## 8. DC Parameter Sweep Analysis (`--dc`)

Zeno supports non-linear DC transfer characteristic and parameter sweep analysis using natural homotopy continuation with adaptive step bisection.

### 8.1 Running a DC Sweep
Trigger DC sweep analysis using the `--dc` flag:
```bash
zeno <file.vhd> --top <entity> --dc <src> <start> <stop> <step> [options]
```

* **Modes:**
  * Fixed Step: `--dc v_in -2.0 1.5 0.05`
  * Linear: `--dc lin 100 v_in 0.0 5.0`
  * Decade: `--dc dec 20 r_load 1.0 1.0e6`
  * Octave: `--dc oct 10 freq 1.0 1024.0`
* **Nested Secondary Sweeps (`--dc2`):**
  Sweep a secondary parameter (e.g. gate voltage or temperature) across each primary point:
  ```bash
  zeno mosfet.vhd --top mosfet --dc v_ds 0.0 5.0 0.1 --dc2 v_gs 1.0 4.0 1.0 --dc-sig i_d
  ```

### 8.2 DC Stimulus & Output Selection
* **Swept Parameter (`<src>`):** Name of the independent voltage, current, or parameter quantity in the model.
* **Observed Quantity (`--dc-sig`):**
  Specify the dependent output quantity to track and analyze:
  ```bash
  --dc-sig v_out
  ```
* **CSV Data Export (`--dc-out`):**
  Exports columns `<src>`, optional `<src2>`, and all observed quantity values (default: `dc_sweep.csv`).

### 8.3 Extracted Non-Linear Metrics & ASCII Transfer Curves
Zeno automatically computes transfer characteristics for the swept device:
* Dynamic Range ($V_{min}$, $V_{max}$, $\Delta V$)
* Maximum Transfer Slope ($\max |dV_{out}/dV_{in}|$)
* Threshold / Zero-Crossing Voltage ($V_{th}$)
* Turn-On Knee Voltage ($V_{on}$)
* Small-Signal Incremental Resistance / Conductance ($R_{on} = \Delta V / \Delta I$)

With `--ascii-wave`, Zeno renders an interactive ASCII transfer curve directly in the terminal:
```bash
zeno diode.vhd --top diode --dc v_in -2.0 1.5 0.05 --dc-sig v_out --ascii-wave
```

```text
--- ASCII DC Transfer Curve [v_out vs v_in] ---
 -2.000e+00 | -2.000e+00 | *
 -1.500e+00 | -1.500e+00 | *********
 -1.000e+00 | -1.000e+00 | ******************
 -5.000e-01 | -5.000e-01 | ***************************
  0.000e+00 |  0.000e+00 | ************************************
  5.000e-01 |  4.999e-01 | *************************************************
  7.000e-01 |  6.565e-01 | **************************************************
  1.000e+00 |  6.973e-01 | **************************************************
  1.500e+00 |  7.108e-01 | **************************************************
```

---

## 9. Transient Waveform Post-Processing & FFT Analysis (`--fft`)

Zeno includes a pure-Haskell, zero-dependency Cooley-Tukey radix-2 Decimation-In-Time (DIT) Fast Fourier Transform (FFT) post-processing engine. It enables high-resolution spectral analysis, harmonic distortion quantification (THD), and dynamic range profiling directly from continuous-time transient simulation trajectories.

### 9.1 Running FFT & Spectral Analysis
Trigger FFT post-processing using the `--fft` flag:
```bash
zeno <file.vhd> --top <entity> --stop-time <time> --fft <quantity> [options]
```

* **Target Quantity (`--fft <sig>`):** The continuous quantity to record and transform into the frequency domain.
* **Analysis Time Window (`--fft-start`, `--fft-stop`):**
  Specify the interval over which the transient signal is analyzed:
  * `--fft-start 10us`: Exclude initial circuit turn-on transients. Default: `0s`.
  * `--fft-stop 50us`: End of the analysis window. Default: end of simulation.
* **Transform Length (`--fft-points <N>`):**
  Number of sample points (must be a power of 2, e.g. `1024`, `2048`, `4096`, `8192`). Default: `2048`.
* **Windowing Function (`--fft-window <win>`):**
  Reduces spectral leakage and sidelobes with coherent-gain normalization ($S_1 = \sum w_i$):
  * `hann` (default): General-purpose harmonic and audio analysis.
  * `hamming`: Narrower main lobe for closely spaced tones.
  * `blackman`: Deep sidelobe attenuation ($> 58\text{ dB}$).
  * `flattop`: Precise amplitude calibration for harmonic peaks.
  * `rect`: No windowing ($w_i = 1.0$), ideal for periodic waveforms coherent with the FFT bin grid.
* **Harmonic Distortion Metrics:**
  Automatically computes THD %, THD dB, fundamental $f_0$, harmonics $H_2$ through $H_5$, SINAD, ENOB, and SFDR.
* **CSV Export (`--fft-out <file>`):**
  Exports the single-sided power spectrum with columns: `freq_hz`, `mag_v`, `mag_db`, and `phase_rad` (default: `fft_spectrum.csv`).

### 9.2 Resampling & Numerical Implementation
Because Zeno's native TR-BDF2 integrator uses adaptive time-stepping, continuous waveforms are sampled on non-uniform time grids. The FFT engine automatically:
1. Resamples the non-uniform trajectory onto a uniform time grid with $N$ points via piece-wise linear interpolation.
2. Applies the selected window function $w[n]$ and normalizes the coherent gain $S_1$.
3. Evaluates the single-sided amplitude spectrum $|X[k]|$ and power in dBV:
   $$|X[k]| = \begin{cases} \frac{|Y[0]|}{S_1}, & k = 0 \text{ (DC)} \\ \frac{2 \cdot |Y[k]|}{S_1}, & 0 < k < N/2 \\ \frac{|Y[N/2]|}{S_1}, & k = N/2 \text{ (Nyquist)} \end{cases}$$
4. Computes Total Harmonic Distortion (THD):
   $$\text{THD} = \frac{\sqrt{\sum_{k=2}^5 V_k^2}}{V_1} \times 100\%$$
   $$\text{SINAD} = 10 \log_{10}\left(\frac{P_{total} - P_{DC}}{P_{noise+distortion}}\right), \quad \text{ENOB} = \frac{\text{SINAD} - 1.76}{6.02}$$

### 9.3 ASCII Terminal Power Spectrum
When `--ascii-wave` is enabled, Zeno prints an interactive ASCII power spectrum plot directly to the console:
```bash
zeno diode_fft.vhd --top diode_fft --stop-time 250ns --fft v_out --fft-points 2048 --ascii-wave
```

```text
================================================================================
 FFT & HARMONIC DISTORTION ANALYSIS: diode_fft.v_out
================================================================================
 Time Window:      0.000000000000 s to 0.000000250000 s (dt = 1.2207e-10 s)
 FFT Points:       2048 (Window: Hann, Sampling Rate: 8.1920 GHz)
 Resolution (df):  4.0000 MHz (Nyquist: 4.0960 GHz)
--------------------------------------------------------------------------------
 TIME-DOMAIN METRICS:
 Peak-to-Peak (Vpp):  1.5621 V
 RMS Voltage (Vrms):  0.5312 V
 DC Offset (Vdc):     0.0421 V
 Crest Factor:        1.6210
--------------------------------------------------------------------------------
 SPECTRAL & DISTORTION METRICS:
 Fundamental (f0):    20.0000 MHz (Mag: 0.7562 V / -2.43 dBV)
 Harmonic H2 (2*f0):  40.0000 MHz (Mag: 0.1245 V / -18.10 dBc)
 Harmonic H3 (3*f0):  60.0000 MHz (Mag: 0.0412 V / -27.68 dBc)
 Harmonic H4 (4*f0):  80.0000 MHz (Mag: 0.0153 V / -36.29 dBc)
 Harmonic H5 (5*f0):  100.000 MHz (Mag: 0.0062 V / -44.13 dBc)
 Total Harmonic Distortion (THD): 17.52 % (-15.13 dB)
 Signal-to-Noise & Distortion (SINAD): 14.85 dB
 Effective Number of Bits (ENOB):      2.17 bits
 Spurious-Free Dynamic Range (SFDR):   18.10 dB
================================================================================
--- ASCII FFT Power Spectrum [dBV vs Freq]: diode_fft.v_out ---
     0.000 MHz |  -27.5 dB | *********************************
     4.000 MHz |  -62.1 dB | ***************
     8.000 MHz |  -78.4 dB | *******
    12.000 MHz |  -82.0 dB | *****
    16.000 MHz |  -48.2 dB | **********************
    20.000 MHz |   -2.4 dB | **************************************************
    24.000 MHz |  -51.0 dB | *********************
    40.000 MHz |  -20.5 dB | ************************************
    60.000 MHz |  -30.1 dB | *******************************
    80.000 MHz |  -38.7 dB | ***************************
   100.000 MHz |  -46.5 dB | ***********************
```

---

## 10. Automated Transient Waveform Measurements (`--meas-*`)

Zeno provides built-in automated post-processing measurement routines equivalent to SPICE `.meas tran`. These routines extract key timing, frequency, amplitude, and integration metrics directly from recorded continuous signal trajectories with sub-step interpolation accuracy.

### Available Measurement Flags

*   **Timing & Delays**:
    *   `--meas-delay <trig> <v1> <targ> <v2>`: Measure propagation delay ($t_{target} - t_{trigger}$) between level crossings.
    *   `--meas-rise <sig> [vLo] [vHi]`: Measure 10%-to-90% (or custom $V_{lo} \to V_{hi}$) rise time.
    *   `--meas-fall <sig> [vHi] [vLo]`: Measure 90%-to-10% (or custom $V_{hi} \to V_{lo}$) fall time.
    *   `--meas-width <sig> <thresh>`: Measure pulse width between rising and falling threshold crossings.
    *   `--meas-period <sig> [thresh]`: Measure signal period between consecutive rising crossings.
    *   `--meas-freq <sig> [thresh]`: Measure fundamental oscillation frequency ($1 / \text{period}$).
*   **Amplitude & Extrema**:
    *   `--meas-max <sig>`: Extract maximum peak value.
    *   `--meas-min <sig>`: Extract minimum trough value.
    *   `--meas-pp <sig>`: Measure peak-to-peak swing ($V_{max} - V_{min}$).
*   **Continuous Integrations**:
    *   `--meas-avg <sig>`: Non-uniform trapezoidal continuous average:
        $$\bar{y} = \frac{1}{t_{stop} - t_{start}} \int_{t_{start}}^{t_{stop}} y(t) dt$$
    *   `--meas-rms <sig>`: Exact piece-wise quadratic continuous true RMS:
        $$y_{rms} = \sqrt{\frac{1}{t_{stop} - t_{start}} \sum_{k} \frac{y_k^2 + y_k y_{k+1} + y_{k+1}^2}{3} (t_{k+1} - t_k)}$$
    *   `--meas-integ <sig>`: Definite continuous integral $\int y(t) dt$ in $\text{V}\cdot\text{s}$.
*   **Control & Step Response**:
    *   `--meas-settle <sig> [tolPct]`: Exact interpolated time at which signal enters and remains within $\pm \text{tolPct}\%$ of steady-state (default: 2.0%).
    *   `--meas-overshoot <sig>`: Percentage overshoot relative to steady-state step:
        $$\text{Overshoot} = \frac{V_{max} - V_{final}}{|V_{final} - V_{start}|} \times 100\%$$
*   **Window & Output Control**:
    *   `--meas-from <time>`: Window start time (e.g. `10ns`).
    *   `--meas-to <time>`: Window stop time (e.g. `60ns`).
    *   `--meas-out <file.csv>`: Export measurement results table to CSV.

### Sample Usage

```bash
zeno spice/test_09_transient_meas/buffer_meas.vhd \
  --top buffer_meas \
  --stop-time 80ns \
  --meas-delay v_c1 2.5 v_c2 2.5 \
  --meas-rise v_c2 0.5 4.5 \
  --meas-max v_c2 \
  --meas-avg v_c2 \
  --meas-rms v_c2 \
  --meas-out meas_results.csv
```

### Sample ASCII Output

```text
================================================================================
 TRANSIENT WAVEFORM MEASUREMENTS
================================================================================
 Measurement                | Target             | Value              | Raw / Status
--------------------------------------------------------------------------------
 Propagation Delay          | v_c1 -> v_c2       | 11.7279 ns         | 1.1728e-8 s
 Rise Time (0.50V-4.50V)    | v_c2               | 58.9322 ns         | 5.8932e-8 s
 Maximum (Vmax)             | v_c2               | 4.7279 V           | 4.7279e0 V
 Average (Vavg)             | v_c2               | 3.2108 V           | 3.2108e0 V
 Root-Mean-Square (Vrms)    | v_c2               | 3.5095 V           | 3.5095e0 V
================================================================================
```

---

## 11. Small-Signal DC Transfer Function (`--tf`)

Zeno supports small-signal linearized DC transfer function analysis (`--tf <out> <in>`), directly analogous to SPICE `.tf`. It solves the nonlinear DC operating point ($t = 0$), extracts the static Jacobian conductance matrix $G = \partial F / \partial x|_{\dot{x}=0}$, and computes three port characteristics:

* **DC Transfer Gain** ($\partial \text{out} / \partial \text{in}$): Small-signal ratio (in `V/V`, `A/A`, `V/A`, or `A/V`).
* **Input Resistance ($R_{in}$)**: Small-signal input resistance looking into the specified independent source branch (reported in $\Omega$, or `Open Circuit (> 1.0e20 Ohms)` when effectively open-circuit).
* **Thévenin Output Resistance ($R_{out}$)**: Small-signal output resistance obtained by injecting a test current at the output branch terminals with independent sources deactivated.

### Example Usage
```bash
zeno diode_tf.vhd --top diode_tf --tf v_out v_in
```

### Exporting Results to CSV
```bash
zeno diode_tf.vhd --top diode_tf --tf v_out v_in --tf-out tf_results.csv
```

### Example Terminal Output
```text
================================================================================
 SMALL-SIGNAL DC TRANSFER FUNCTION (.tf)
================================================================================
 Output Quantity      : v_out
 Input Stimulus       : v_in
--------------------------------------------------------------------------------
 DC Transfer Gain     : 2.450535e-2 V/V  (-32.21 dB)
 Input Resistance     : 1.025121e3 Ohms  (1.0251 kOhms)
 Output Resistance    : 2.450535e1 Ohms  (24.5053 Ohms)
================================================================================
```

---

## 12. Ngspice Differential Verification Test-Bed (`spice/`)

To guarantee commercial-grade numerical fidelity, Zeno includes an automated cross-validation suite comparing continuous-time waveforms against **Berkeley Ngspice 44.2**.

### Running the Suite
```bash
./spice/run_comparison.py
```

### Sample Output
```text
======================================================================================
 ZENO vs. NGSPICE DIFFERENTIAL VERIFICATION SUITE
 Native IEEE 1076.1-2017 TR-BDF2 Engine vs. Berkeley Ngspice 44.2
======================================================================================
Benchmark Name             | Rel L2     | Rel Linf   | Max Error    | Status
--------------------------------------------------------------------------------------
01_rc_step                 |  0.093%    |  0.182%    | 1.804e-02 V  | PASS
02_rlc_resonance           |  0.205%    |  0.413%    | 3.569e-02 V  | PASS
03_nonlinear_diode         |  0.036%    |  0.173%    | 6.777e-03 V  | PASS
04_rc_ladder_sparse        |  0.151%    |  0.287%    | 2.397e-02 V  | PASS
05_stiff_system            |  0.140%    |  0.265%    | 2.517e-02 V  | PASS
06_ac_rc_filter            |  0.001%    |  0.000%    | 3.553e-04 V  | PASS
07_dc_diode_sweep          |  0.002%    |  0.009%    | 2.415e-04 V  | PASS
08_transient_fft           |  0.044%    |  1.151%    | 8.704e-03 V  | PASS
09_transient_meas          |  0.124%    |  0.227%    | 1.071e-02 V  | PASS
10_dc_transfer_function    |  0.000%    |  0.000%    | 5.000e-05    | PASS
--------------------------------------------------------------------------------------
Results: 10 / 10 benchmarks passed (100.0%)
```

Waveform comparison plots are generated in each benchmark directory as `waveform_comparison.png`.

---

## 13. Debugging with the Disassembler (`--dasm`)

Zeno compiles VHDL processes, concurrent statements, and DAE continuations down to register-based bytecode executed on an unboxed virtual machine.

### Inspecting Bytecode
```bash
zeno my_design.vhd --top my_top --dasm all
```
* **Process Directory**: Prints every compiled process, generated process ID, and source hierarchical path.
* **Local Registers (`r0`, `r1`)**: Unboxed stack-frame registers.
* **Global Signals (`sig0`, `sig1`)**: Global memory pool indices for signals and quantities.
* **Structured Intrinsics**: Displays typed vector, math, and TextIO calls directly.

---

## 14. Troubleshooting

*   **Syntax & Parse Errors**: Zeno prints source line, column, and a caret (`^`) pointing to the unexpected token.
*   **Type & Overload Errors**: Strict VHDL typing ensures ambiguities and missing operator overloads are reported with full profile signatures.
*   **DAE Non-Convergence**: If a continuous system fails to converge, ensure initial values satisfy Kirchhoff's laws at $t = 0$, or use `'limit` to clamp exponential branch updates.
