# Example 01: Closed-Loop Synchronous Buck Converter

A clean, self-contained educational model of a **Step-Down (Buck) DC-DC Converter** in VHDL-AMS (IEEE 1076.1).

---

## 1. Overview & Circuit Architecture

A buck converter steps down a higher DC input voltage ($V_{in} = 5.0\,\text{V}$) to a regulated lower output voltage ($V_{out} = 2.5\,\text{V}$) with high efficiency using switched-mode inductor energy storage.

### Circuit Topology

```text
                  +------------- [High-Side Switch] ------------+
                  |               (Ron = 50 mOhm)               |
                  |                                             v
  Vin (5.0V) ---- o                                          sw_node
                                                                |
                  +------------- [Low-Side Switch] -------------+
                  |               (Ron = 50 mOhm)               |
                  v                                             |
                Ground                                          |
                                                                |
                                              L_ind (100 nH)    v
                                              +---/\/\/\/-------o---> Vout (2.5V)
                                              |                 |
                                              |               +---+
                                              |               |   | C_cap (2 nF)
                                              |               +---+
                                              |                 |
                                              |                 v
                                              |               Ground
                                              |
                     [Digital Controller] <---+ (Analog Sensing: Vout'above(2.5))
```

---

## 2. Key VHDL-AMS Concepts Demonstrated

* **Electrical Nature & Conservative Terminals:**
  Uses the IEEE standard package `ieee.electrical_systems.all` to declare terminals (`vin`, `vout`, `sw_node`) and branch quantities (`across` for voltage, `through` for current).

* **Constitutive Differential Algebraic Equations (DAEs):**
  Continuous-time reactive laws are expressed directly using the derivative attribute `'dot`:
  ```vhdl
  -- Inductor constitutive law: V_L = L * di/dt
  v_inductor == l_ind * i_inductor'dot;

  -- Capacitor constitutive law: I_C = C * dv/dt
  i_capacitor == c_cap * v_capacitor'dot;
  ```

* **Simultaneous Statements & Switched Resistances:**
  MOSFET switches are modeled as branch resistances modulated by digital gate control signals:
  ```vhdl
  if (enable = '1' and gate_hi = '1') use
      v_sw_hi == i_sw_hi * r_on;
  else use
      v_sw_hi == i_sw_hi * r_off;
  end use;
  ```

* **Mixed-Signal Threshold Crossing (`'above`):**
  Continuous output voltage is compared against a reference threshold to generate discrete digital events:
  ```vhdl
  vout_above_target <= v_out_sense'above(v_target);
  ```

---

## 3. How to Run the Simulation

Run the automated simulation script:
```bash
./run.sh
```

Or invoke `zeno` directly:
```bash
zeno buck_converter.vhd tb_buck_converter.vhd \
    --top tb_buck_converter \
    --stop-time 200ns
```

### Inspecting Waveforms

Open the generated FST waveform in GTKWave:
```bash
gtkwave waveform.fst
```

**Recommended signals to inspect:**
* `dut.v_out_sense`: Continuous regulated output voltage ($2.5\,\text{V}$).
* `dut.i_inductor`: Continuous inductor triangular ripple current.
* `dut.gate_hi` / `dut.gate_lo`: Complementary 50 MHz switching gate signals.
* `dut.pgood`: Power Good digital indicator asserted upon reaching regulation.
* `load_step`: Digital trigger applying a sudden 2x dynamic load increase at 100 ns.
