# Example 06: 64-Bit Maximal-Length Fibonacci LFSR

A small, self-contained digital RTL example implementing a **64-bit maximal-length Linear Feedback Shift Register (LFSR)** with synchronous reset, clock enable, and a self-checking testbench.

---

## Architecture

- **Polynomial:** $x^{64} + x^{63} + x^{61} + x^{60} + 1$ (zero-based taps `63`, `62`, `60`, `59` for `63 downto 0`), giving a maximal period of $2^{64} - 1$ states.
- **Files:**
  - `lfsr64.vhd` — Parameterizable 64-bit LFSR (`SEED` generic, `clk`, `rst`, `en`, `q`).
  - `tb_lfsr64.vhd` — Self-checking testbench verifying reset loading, hold behavior when `en = '0'`, and 1,000 active cycles using VHDL-2008 `to_hstring`.
  - `run.sh` — One-command launcher forwarding extra CLI flags.

---

## Quick Start

```bash
./run.sh
```

Other handy runs:

```bash
# Inspect clock/enable/state transitions directly in the terminal
./run.sh --ascii-wave

# Run with the compiled C99 backend (without FST overhead)
./run.sh --backend c --trace-none
```

Open the generated `waveform.fst` in GTKWave or Surfer to view the 64-bit `q` sequence in hex.
