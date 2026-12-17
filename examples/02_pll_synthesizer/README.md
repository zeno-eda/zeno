# Example 02: Mixed-Signal Phase-Locked Loop (PLL) Synthesizer

A clean, behavioral mixed-signal model of a **Phase-Locked Loop (PLL) Clock Multiplier** in VHDL-AMS (IEEE 1076.1).

---

## 1. Overview & Architecture

Phase-Locked Loops are ubiquitous in modern SoCs, FPGAs, and microprocessors for generating high-frequency internal clocks from lower-frequency crystal references.

Simulating full PLL locking in traditional transistor-level SPICE takes hours due to small time steps across thousands of clock edges. VHDL-AMS allows fast, multi-level mixed-signal simulation by combining digital logic with continuous analog DAEs.

### Block Diagram

```text
               +--------------------------------------------------------------+
               |                                                              |
               |       +----------+    UP     +-------------+                 |
  clk_ref ------>----->|  Phase-  |---------->|   Switched  |                 |
  (100 MHz)    |       | Frequency|           | Charge Pump |                 |
               |  +--->| Detector |---------->|  (+/-500uA) |                 |
               |  |    +----------+   DOWN    +-------------+                 |
               |  |                                  |                        |
               |  |                                  v V_ctrl                 |
               |  |                           +---------------+               |
               |  |                           |  Loop Filter  |               |
               |  |                           | (10pF || 50k) |               |
               |  |                           +---------------+               |
               |  |                                  |                        |
               |  |                                  v V_ctrl                 |
               |  |    +----------+           +---------------+               |
               |  |    | Feedback |  clk_vco  |    Voltage-   |               |
               |  +----| Divider  |<----------|   Controlled  |------> clk_out
               |       |  (/ 2)   |           |   Oscillator  |        (200 MHz)
               |       +----------+           +---------------+               |
               |                                                              |
               +--------------------------------------------------------------+
```

---

## 2. Key VHDL-AMS Concepts Demonstrated

* **Phase-Frequency Detector (PFD):**
  Digital edge-triggered processes detect phase lead/lag between the reference clock `clk_ref` and the feedback clock `clk_fb`, generating `UP` and `DOWN` pulses with an instantaneous reset:
  ```vhdl
  rst_pfd <= '1' when (up = '1' and down = '1') else '0';
  ```

* **Switched Charge Pump:**
  Converts discrete digital pulses into continuous analog current injections into the loop filter node:
  ```vhdl
  if (enable = '1' and up = '1' and down = '0') use
      i_cp == -500.0e-6; -- Inject current (raises V_ctrl)
  elsif (enable = '1' and up = '0' and down = '1') use
      i_cp == 500.0e-6;  -- Extract current (lowers V_ctrl)
  else use
      v_cp == i_cp * 1.0e6; -- High-impedance tri-state
  end use;
  ```

* **Passive Loop Filter:**
  Continuous differential equation integrating charge pump pulses into smooth tuning voltage $V_{ctrl}$:
  ```vhdl
  i_ctrl == c_lf_val * v_ctrl'dot + (v_ctrl / r_lf_val);
  ```

* **Voltage-Controlled Oscillator (VCO):**
  Continuous charging current is modulated by $V_{ctrl}$. When timing capacitor voltage crosses the upper threshold, comparator trips to initiate fast discharge:
  ```vhdl
  trip_high <= v_vco_cap'above(1.2);
  trip_low  <= v_vco_cap'above(0.3);
  ```

---

## 3. How to Run the Simulation

Run the automated simulation script:
```bash
./run.sh
```

Or invoke `zeno` directly:
```bash
zeno pll.vhd tb_pll.vhd \
    --top tb_pll \
    --stop-time 80ns
```

### Inspecting Waveforms

Open the generated FST waveform in GTKWave:
```bash
gtkwave waveform.fst
```

**Recommended signals to inspect:**
* `dut.v_ctrl`: Continuous loop filter control voltage showing acquisition and settling.
* `dut.clk_ref`: 100 MHz reference clock.
* `dut.clk_out`: 200 MHz synthesized output clock ($2\times$ reference frequency).
* `dut.up` / `dut.down`: PFD error pulses.
* `dut.locked`: Lock detection status flag asserted once the loop enters stable tracking.
