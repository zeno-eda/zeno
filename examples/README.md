# Zeno VHDL-AMS Examples Suite

Welcome to the **Zeno VHDL-AMS Examples** collection!

These examples are designed for newcomers and experienced engineers alike to learn the fundamentals of **IEEE 1076.1 (VHDL-AMS)** modeling and simulation in Zeno. Each project is clean, self-contained, heavily documented, and runnable in seconds.

---

## Example Projects Overview

| # | Project | Domain | Key Concepts | Simulation Time |
|---|---|---|---|---|
| **01** | [Buck Converter](01_buck_converter/) | Power Electronics & PMIC | Switched MOSFETs, $L \frac{di}{dt}$, $C \frac{dv}{dt}$, mixed-signal voltage sensing (`'above`), PWM controller, dynamic load step | ~ 0.5 s (200 ns transient) |
| **02** | [PLL Synthesizer](02_pll_synthesizer/) | Mixed-Signal SoC & Clocking | Edge-triggered PFD, switched charge pump, continuous loop filter, relaxation VCO, feedback divider, lock detection | ~ 0.3 s (80 ns transient) |
| **03** | [DC Motor Governor](03_dc_motor_governor/) | Cyber-Physical Mechatronics | Custom rotational nature, coupled electromechanical DAEs, back-EMF, Lorentz torque, digital PI speed governor, torque disturbance rejection | ~ 0.2 s (100 ns transient) |

---

## Quickstart: Running All Examples

You can run any individual example by navigating to its directory and running `./run.sh`:

```bash
cd examples/01_buck_converter && ./run.sh
cd ../02_pll_synthesizer      && ./run.sh
cd ../03_dc_motor_governor    && ./run.sh
```

Each run produces an IEEE standard FST waveform file (`waveform.fst`) that can be viewed immediately in [GTKWave](http://gtkwave.sourceforge.net/):

```bash
gtkwave waveform.fst
```

---

## Directory Structure

```text
examples/
├── README.md
├── 01_buck_converter/
│   ├── buck_converter.vhd     # Synchronous buck converter entity & architecture
│   ├── tb_buck_converter.vhd  # Self-checking testbench with step-load response
│   ├── run.sh                 # One-click execution script
│   └── README.md              # Detailed architecture, theory & waveform guide
├── 02_pll_synthesizer/
│   ├── pll.vhd                # PFD, charge pump, loop filter, VCO, divider
│   ├── tb_pll.vhd             # Testbench verifying frequency multiplication & lock
│   ├── run.sh
│   └── README.md
└── 03_dc_motor_governor/
    ├── dc_motor_governor.vhd  # Coupled electrical & rotational mechanical DAEs + PI governor
    ├── run.sh
    └── README.md
```

---

## Key VHDL-AMS Modeling Principles Demonstrated

1. **Conservative Networks & Kirchhoff's Laws (KCL / KVL):**
   Declared using `terminal` and branch `quantity ... across ... through ... to ...;`. Zeno automatically forms and solves the sparse system of nodal conservation equations.

2. **Constitutive Continuous Differential Equations:**
   Expressed declaratively using simultaneous statements (`==`) and the time derivative attribute `'dot`:
   ```vhdl
   v_inductor == l_ind * i_inductor'dot;
   ```

3. **Switched Systems & Variable Resistances:**
   Modeled with conditional simultaneous statements:
   ```vhdl
   if switch_closed = '1' use
       v_sw == i_sw * r_on;
   else use
       v_sw == i_sw * r_off;
   end use;
   ```

4. **Mixed-Signal Bidirectional Coupling:**
   - **Continuous-to-Discrete:** Quantities drive discrete signals using the threshold crossing attribute `'above`:
     ```vhdl
     vout_above_ref <= v_out'above(2.5);
     ```
   - **Discrete-to-Continuous:** Discrete signals modulate analog voltage/current sources:
     ```vhdl
     v_supply == v_drive_signal;
     ```

5. **Multi-Physics Nature Definitions:**
   VHDL-AMS allows defining any continuous physical discipline beyond electronics:
   ```vhdl
   nature rotational_velocity is
       angular_velocity across
       torque_val through
       mech_ground reference;
   ```
