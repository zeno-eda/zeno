# Zeno VHDL-AMS vs. Ngspice Differential Verification Suite

This test-bed provides an automated, high-precision differential validation framework comparing Zeno's native continuous-time DAE solver (IEEE 1076.1-2017 VHDL-AMS) against **Berkeley Ngspice (version 44.2)**.

---

## 1. Overview & Architecture

While simple unit tests only check coarse thresholds (e.g. `assert v > 2.0`), this test-bed validates entire continuous trajectories against SPICE golden models:

1. **VHDL-AMS Simulation**: Zeno compiles and executes the VHDL-AMS model using its native **TR-BDF2** L-stable composite integrator with adaptive Local Truncation Error (LTE) step control and threshold Markowitz sparse matrix LU factorization.
2. **Ngspice Golden Simulation**: Ngspice executes an equivalent SPICE netlist in batch mode using fine transient time-stepping.
3. **Continuous Trajectory Alignment**: Signals are parsed directly from Zeno's native FST waveform traces (via `fst2vcd`) and aligned with Ngspice's `wrdata` output.
4. **Interpolation & Error Norm Calculation**: Both waveforms are interpolated onto a common uniform time grid (1000 points) to compute:
   - **Relative $L_2$ Error (RMS %)**: Normalized root-mean-square error over the signal dynamic range.
   - **Relative $L_\infty$ Error (Peak %)**: Maximum point-wise absolute error normalized by dynamic range.
   - **Peak Absolute Residual Error**: Maximum voltage error (in Volts / mV).
5. **Waveform Plot Generation**: Dual-panel PNG plots comparing the waveforms and plotting the residual difference over time.

---

## 2. Test Suite Benchmarks

| Benchmark Directory | Physical Mechanism Tested | Observable | Allowed Rel $L_2$ | Measured Rel $L_2$ | Status |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `test_01_rc_step/` | 1st-order RC exponential charging ($\tau = 10\text{ ns}$) | $v_c$ | $\le 0.2\%$ | **0.093%** | **PASS** |
| `test_02_rlc_resonance/` | 2nd-order underdamped LC oscillation ($Q = 5.0, f_0 = 159\text{ MHz}$) | $v_c$ | $\le 0.5\%$ | **0.205%** | **PASS** |
| `test_03_nonlinear_diode/` | Shockley exponential diode ($I_s = 10^{-14}\text{ A}$) charging RC filter | $v_{out}$ | $\le 0.3\%$ | **0.036%** | **PASS** |
| `test_04_rc_ladder_sparse/` | 8-stage distributed transmission ladder (sparse Markowitz LU) | $v_{c8}$ | $\le 0.4\%$ | **0.151%** | **PASS** |
| `test_05_stiff_system/` | Multi-rate stiff coupled DAE ($100:1$ eigenvalue ratio, $\tau_{fast} = 0.2\text{ ns}$) | $y_{slow}$ | $\le 0.5\%$ | **0.140%** | **PASS** |
| `test_06_ac_rc_filter/` | Small-signal AC frequency response ($f_c = 15.91\text{ kHz}$) | $v_{out}$ | $\le 0.05\%$ | **0.001%** | **PASS** |
| `test_07_dc_diode_sweep/` | Nonlinear Shockley exponential diode DC sweep ($-2.0\text{V}$ to $+1.5\text{V}$) | $v_{out}$ | $\le 0.05\%$ | **0.002%** | **PASS** |
| `test_08_transient_fft/` | Nonlinear Diode Clipper Transient Waveform & FFT Spectrum (2048-pt Hann) | $v_{out}$ | $\le 0.2\%$ | **0.044%** | **PASS** |
| `test_09_transient_meas/` | 2-stage RC delay network with automated measurements (`.meas tran`) | $v_{c2}$ | $\le 0.5\%$ | **0.124%** | **PASS** |
| `test_10_dc_transfer_function/` | Nonlinear diode attenuator small-signal DC transfer function (`.tf`) | Gain, $R_{in}$, $R_{out}$ | $\le 0.5\%$ | **0.0001%** | **PASS** |

---

## 3. How to Run

### Run All Benchmarks
From the project root:
```bash
./spice/run_comparison.py
```

### Run a Specific Benchmark
Filter by substring or folder name:
```bash
./spice/run_comparison.py --test rlc
./spice/run_comparison.py --test diode
```

### Skip Plot Generation
```bash
./spice/run_comparison.py --no-plot
```

---

## 4. How to Add a New Benchmark

To add a new circuit:
1. Create a directory `spice/test_<name>/`.
2. Add the VHDL-AMS model `<name>.vhd`.
3. Add the equivalent Ngspice netlist `<name>.cir` with a `.control` block saving data with `wrdata output.dat <var>`.
4. Add `test.json` defining metadata:
   ```json
   {
       "name": "my_circuit",
       "description": "Brief description of the circuit",
       "vhd_file": "my_circuit.vhd",
       "top_entity": "my_circuit",
       "cir_file": "my_circuit.cir",
       "stop_time": "100ns",
       "t_start_sec": 1.0e-10,
       "t_end_sec": 1.0e-7,
       "zeno_var": "v_out",
       "spice_dat": "output.dat",
       "max_rel_l2_pct": 0.5,
       "max_rel_linf_pct": 1.0
   }
   ```
5. Run `./spice/run_comparison.py` — it will automatically discover and execute your new benchmark!
