# Zeno VHDL-AMS Modeling & Simulation Guide

This guide provides a comprehensive tutorial and technical reference for modeling analog and mixed-signal hardware using **VHDL-AMS (IEEE 1076.1-2017)** in the Zeno simulator.

Zeno incorporates a native continuous-time Differential-Algebraic Equation (DAE) solver directly alongside its discrete-event digital kernel, eliminating co-simulation overhead and boundary synchronization errors between digital logic and physical domains.

---

## Table of Contents
1. [Introduction to VHDL-AMS](#1-introduction-to-vhdl-ams)
2. [Physical Disciplines & Natures](#2-physical-disciplines--natures)
3. [Continuous Quantities & Attributes](#3-continuous-quantities--attributes)
4. [Simultaneous Statements & Equations](#4-simultaneous-statements--equations)
5. [Mixed-Signal Synchronization & Bridging](#5-mixed-signal-synchronization--bridging)
6. [Continuous Solver Architecture](#6-continuous-solver-architecture)
7. [Practical Modeling Examples](#7-practical-modeling-examples)
   * [1. Passive RC Low-Pass Filter](#example-1-passive-rc-low-pass-filter)
   * [2. 2nd-Order Underdamped RLC Resonator](#example-2-2nd-order-underdamped-rlc-resonator)
   * [3. Nonlinear Shockley Diode](#example-3-nonlinear-shockley-diode)
   * [4. Op-Amp with Gain, Bandwidth & Slew-Rate](#example-4-op-amp-with-gain-bandwidth--slew-rate)
   * [5. Mixed-Signal Flash ADC with Digital Register](#example-5-mixed-signal-flash-adc-with-digital-register)
8. [Small-Signal AC Frequency-Domain Analysis](#8-small-signal-ac-frequency-domain-analysis)
9. [Nonlinear DC Parameter Sweep Analysis](#9-nonlinear-dc-parameter-sweep-analysis)
10. [Transient Waveform Post-Processing, FFT & Harmonic Distortion Analysis](#10-transient-waveform-post-processing-fft--harmonic-distortion-analysis)
11. [Automated Transient Waveform Measurements](#11-automated-transient-waveform-measurements)
12. [Small-Signal DC Transfer Function Analysis](#12-small-signal-dc-transfer-function-analysis)
13. [Simulation, Waveforms & SPICE Verification](#13-simulation-waveforms--spice-verification)
14. [Best Practices & Troubleshooting](#14-best-practices--troubleshooting)

---

## 1. Introduction to VHDL-AMS

Standard digital VHDL (IEEE 1076) is built around a discrete-event execution model: time advances in discrete jumps from one scheduled transaction to the next, with zero-time delta cycles resolving instantaneous combinational propagation.

Real physical systems—circuits, sensors, actuators, transmission lines, and MEMS—are governed by continuous-time differential equations:
$$F(x, \dot{x}, t) = 0$$

**VHDL-AMS (IEEE 1076.1-2017)** extends VHDL to seamlessly express both paradigms in the same language and entity-architecture hierarchy:
* **Digital Domain:** Signals, processes, delta cycles, wait statements, drivers, and standard logic.
* **Continuous Domain:** Terminals, natures, across/through quantities, simultaneous equations (`==`), and continuous-time integration.
* **Mixed-Signal Interface:** Threshold crossings (`'above`), re-initialization breaks (`break`), and digital control of continuous parameters.

```mermaid
graph LR
    subgraph Digital Domain
        DProc["Processes & Logic"]
        DSig["Digital Signals"]
    end
    subgraph Mixed-Signal Interface
        Above["'above (Analog -> Digital Event)"]
        Break["break (Digital -> Analog Reinit)"]
    end
    subgraph Continuous Domain
        DAE["DAE Solver (TR-BDF2)"]
        Quant["Across & Through Quantities"]
    end

    DProc -->|Drive| DSig
    DSig -->|Parameter Control| DAE
    DAE -->|Continuous State| Above
    Above -->|Wakeup Event| DProc
    DProc -->|Delta Event| Break
    Break -->|Recompute DC| DAE
```

---

## 2. Physical Disciplines & Natures

In physical modeling, components are connected via **terminals** belonging to physical **natures**. Each nature defines two conjugate variables:
1. **Across Variable (Effort / Potential):** Measured across two nodes (e.g. Voltage, Temperature, Pressure, Velocity).
2. **Through Variable (Flow):** Flows through a branch into a node (e.g. Current, Heat Flow, Fluid Flow, Force).

### Standard Physical Packages
Zeno embeds all standard IEEE VHDL-AMS physical packages:

| Library Package | Domain | Across Type | Through Type | Reference |
| :--- | :--- | :--- | :--- | :--- |
| `ieee.electrical_systems.all` | Electrical | Voltage ($V$) | Current ($A$) | `ground` |
| `ieee.mechanical_systems.all` | Translational Mech. | Velocity ($m/s$) | Force ($N$) | `anchor` |
| `ieee.mechanical_systems.all` | Rotational Mech. | Ang. Velocity ($rad/s$) | Torque ($N\cdot m$) | `rot_anchor` |
| `ieee.thermal_systems.all` | Thermal | Temperature ($K$) | Heat Flow ($W$) | `thermal_ground` |
| `ieee.fluidic_systems.all` | Fluidic | Pressure ($Pa$) | Flow Rate ($m^3/s$) | `fluid_ground` |
| `ieee.radiant_systems.all` | Radiant / Optical | Illuminance ($lx$) | Luminous Flux ($lm$) | `radiant_ground` |

### Declaring Terminals & References
```vhdl
library ieee;
use ieee.electrical_systems.all;

entity circuit_node is
    port (
        terminal input_pin  : electrical;
        terminal output_pin : electrical
    );
end entity circuit_node;
```

Within an architecture, you can declare local conservative terminals:
```vhdl
terminal internal_node : electrical;
```

**Automated Kirchhoff Balance:** For every conservative terminal node, Zeno automatically enforces:
* **Kirchhoff's Voltage Law (KVL):** The potential difference between two terminals is single-valued and path-independent.
* **Kirchhoff's Current Law (KCL):** The algebraic sum of all through quantities incident to a conservative node equals zero ($\sum I_k = 0$).

---

## 3. Continuous Quantities & Attributes

Quantities represent the unknown state variables solved by the continuous DAE solver at each time step.

### 3.1 Quantity Declarations

1. **Branch Quantities (Across & Through):**
   Associated with two terminals:
   ```vhdl
   -- Measures voltage across p_in to p_out, and current flowing from p_in to p_out:
   quantity v across i through p_in to p_out;

   -- Potential relative to global ground:
   quantity v_node across node to ground;
   ```

2. **Free Quantities:**
   Unconstrained continuous state variables not tied to terminals:
   ```vhdl
   quantity state_var : real := 0.0;
   quantity internal_charge : real;
   ```

3. **Source Quantities:**
   Independent continuous excitation variables:
   ```vhdl
   quantity v_source : real;
   ```

---

### 3.2 Continuous Implicit Attributes

Zeno provides native implementations of all IEEE 1076.1 mathematical and behavioral quantity attributes:

| Attribute | Syntax | Description |
| :--- | :--- | :--- |
| **Derivative** | `x'dot` | First-order time derivative: $\frac{dx}{dt}$. |
| **Integral** | `x'integ` | Continuous definite time integral: $\int_0^t x(\tau) d\tau$. |
| **Continuous Delay** | `x'delayed(T)` | Fixed-time analog history delay: $x(t - T)$ with linear interpolation. |
| **Slew Limiter** | `x'slew(max_rise, max_fall)` | Dynamic slope limiter clamping maximum positive and negative rates of change. |
| **Piecewise Ramp** | `sig'ramp(trise, tfall)` | Generates smooth continuous piecewise ramps from discrete digital signal transitions. |
| **Step Limiter** | `x'limit(step_limit)` | Restricts the maximum displacement $|dx|$ per Newton-Raphson iteration. |
| **Laplace Filter** | `x'ltf(num, den)` | Continuous s-domain linear transfer function. |
| **Z-Transform Filter** | `x'ztf(num, den, T)` | Sampled z-domain discrete difference equation. |

---

## 4. Simultaneous Statements & Equations

Continuous behavior in VHDL-AMS is defined by **simultaneous statements**, denoted by the `==` operator. Unlike digital assignments (`<=` or `:=`), `==` denotes a mathematical equality that must hold true at every point in time.

### 4.1 Simple Simultaneous Statements
```vhdl
-- Ohm's Law (Resistor):
v == i * 1000.0;

-- Capacitor Constitutive Law:
i == 10.0e-12 * v'dot;

-- Inductor Constitutive Law:
v == 100.0e-9 * i'dot;

-- Independent Voltage Source:
v_src == 5.0;
```

### 4.2 Simultaneous Conditionals (`if use`)
Used to model piece-wise continuous circuits, such as ideal switches or piecewise diodes:
```vhdl
if switch_closed use
    v == 0.0;          -- Zero voltage drop when closed
else
    i == 0.0;          -- Zero current when open
end use;
```

### 4.3 Simultaneous Selection (`case use`)
Models multi-state analog characteristics:
```vhdl
case mode use
    when linear =>
        v == i * 50.0;
    when saturated =>
        v == 3.3;
    when cutoff =>
        i == 0.0;
end use;
```

### 4.4 Procedural Blocks
When an analog constitutive relationship is too complex for closed-form algebraic expressions, use a `procedural` block. It executes sequential algorithms inside the continuous Newton-Raphson residual loop:
```vhdl
procedural is
    variable temp_r : real;
begin
    if temp > 300.0 then
        temp_r := 1000.0 * (1.0 + 0.004 * (temp - 300.0));
    else
        temp_r := 1000.0;
    end if;
    v == i * temp_r;
end procedural;
```

---

## 5. Mixed-Signal Synchronization & Bridging

Zeno seamlessly couples discrete digital events with continuous analog trajectories.

### 5.1 Analog-to-Digital: Threshold Crossings (`'above`)
The `'above` attribute produces a standard digital `boolean` signal that changes value whenever a continuous expression crosses a specified threshold:
```vhdl
signal comparator_out : boolean;
quantity v_in : real;
...
comparator_out <= v_in'above(2.5);
```

**Zero-Crossing Precision:**
When `'above` attributes are present in a design (`amsNumAboves ams > 0`), Zeno's transient step controller automatically clamps `maxStepFs` (`min maxStepFs rawHCurFs`, down to `100 ps` = `100000 fs` for intervals $> 20\text{ ns}$ and finer bounds on shorter windows) so crossing transitions are localized accurately. This helps ensure digital events trigger closely at the instant the analog signal crosses the threshold.

### 5.2 Digital-to-Analog: Digital Parameter Control
Continuous equations can directly read digital signals. For example, a digital control bit can switch analog branch equations:
```vhdl
if enable = '1' use
    v_out == v_in * 2.0;
else
    v_out == 0.0;
end use;
```

### 5.3 Discontinuities & Initial Conditions (`break`)
When a sudden discrete event alters the structure of the analog system (e.g. closing an ideal switch), a continuous discontinuity occurs. The `break` statement instructs the analog solver to compute a new DC operating point at the current time:
```vhdl
process(clk)
begin
    if rising_edge(clk) then
        state <= not state;
        break; -- Invalidate continuous derivatives and re-solve operating point
    end if;
end process;
```
You can also assign instantaneous initial conditions across a break:
```vhdl
break v_cap => 0.0; -- Resets capacitor voltage to 0.0 V immediately
```

---

## 6. Continuous Solver Architecture

Zeno's continuous engine is designed for numerical stability, high simulation speed, and zero external dependencies:

```mermaid
graph TD
    DC["1. DC Operating Point (h = 0)<br/>Damped Levenberg-Marquardt"] --> Start["2. Begin Transient Integration"]
    Start --> S1["3. TR-BDF2 Stage 1 (Trapezoidal)<br/>t_1 = t_n + gamma * h"]
    S1 --> N1["Newton-Raphson Solve"]
    N1 --> S2["4. TR-BDF2 Stage 2 (BDF2)<br/>t_2 = t_n + h"]
    S2 --> N2["Newton-Raphson Solve"]
    N2 --> LTE["5. Milne's Divided-Difference LTE Estimator"]
    LTE --> Accept{"LTE <= 1.0?"}
    Accept -->|Reject| Retry["Roll Back & Bisect (h = h * 0.5)"]
    Retry --> S1
    Accept -->|Accept| Commit["6. Commit State & Check 'above Crossings"]
    Commit --> StepAdapt["7. Adapt Step: h_new = h * factor"]
    StepAdapt --> Done{"t >= t_stop?"}
    Done -->|No| S1
    Done -->|Yes| Finish["Simulation Complete"]
```

### 6.1 TR-BDF2 Composite L-Stable Integration
Standard SPICE simulators use the trapezoidal rule, which is prone to artificial high-frequency oscillations ("trapezoidal ringing") on inductive/capacitive circuits.

Zeno implements the composite **TR-BDF2** method ($\gamma = 2 - \sqrt{2} \approx 0.585786$):
1. **Stage 1 (Trapezoidal Step over $\gamma h$):**
   $$\dot{x}_\gamma = \frac{2}{\gamma h} (x_\gamma - x_0) - \dot{x}_0$$
2. **Stage 2 (BDF2 Step over $(1 - \gamma) h$):**
   $$\dot{x}_1 = \frac{2 - \gamma}{(1 - \gamma) h} x_1 - \frac{1}{\gamma (1 - \gamma) h} x_\gamma + \frac{1 - \gamma}{\gamma h} x_0$$

**L-Stability:** Because the numerical transfer function at infinity $|R(\infty)| = 0$, TR-BDF2 unconditionally damps out stiff high-frequency transients while preserving second-order accuracy.

### 6.2 Adaptive Local Truncation Error (LTE)
Time steps are dynamically adjusted using Bank et al.'s divided-difference LTE estimator:
$$\text{LTE} = C \left| \frac{x_1 - x_\gamma}{1 - \gamma} - \frac{x_\gamma - x_0}{\gamma} \right|, \quad C = \left| \frac{-3\gamma^2 + 4\gamma - 2}{12(2 - \gamma)} \right| \approx 0.040402$$

* If $\text{LTE} \le 1.0$, the step is accepted and expanded by up to $2.0\times$.
* If $\text{LTE} > 1.0$, the step is rolled back and retried with $h / 2$.

### 6.3 Threshold Markowitz Sparse LU Solver
For circuits with more than 30 active unknowns ($N > 30$), Zeno's VM backend automatically switches from dense Gaussian elimination to its unboxed **Threshold Markowitz Sparse LU** solver (`Zeno.Execution.Sparse`), reducing factorization overhead from $O(N^3)$ down to nearly $O(N^{1.4})$ on sparse networks. The C99 backend (`Zeno.Backend.C.AMS`) currently solves linear systems with dense Gaussian elimination and damped Levenberg-Marquardt fallback.

---

## 7. Practical Modeling Examples

### Example 1: Passive RC Low-Pass Filter
A 1st-order RC circuit subjected to a 10 V step with $R = 1\text{ k}\Omega$ and $C = 10\text{ pF}$ ($\tau = 10\text{ ns}$).

```vhdl
library ieee;
use ieee.electrical_systems.all;

entity rc_filter is
end entity rc_filter;

architecture sim of rc_filter is
    terminal p_in, p_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to p_out;
    quantity v_c across i_c through p_out to ground;
begin
    -- 10 V Step input
    v_in == 10.0;

    -- Resistor: R = 1000 Ohm
    v_r == i_r * 1000.0;

    -- Capacitor: C = 10 pF
    i_c == 10.0e-12 * v_c'dot;

    -- Self-checking test process
    process
    begin
        wait for 50 ns;
        -- After 5 time constants, V_C = 10 * (1 - exp(-5)) = 9.9326 V
        assert abs(v_c - 9.9326) < 0.05
            report "RC Filter 5-tau voltage error!" severity error;
        wait;
    end process;
end architecture sim;
```

---

### Example 2: 2nd-Order Underdamped RLC Resonator
A tank circuit with $R = 20\,\Omega$, $L = 100\text{ nH}$, and $C = 10\text{ pF}$ ($f_0 \approx 159.15\text{ MHz}$, $Q = 5.0$).

```vhdl
library ieee;
use ieee.electrical_systems.all;

entity rlc_resonator is
end entity rlc_resonator;

architecture sim of rlc_resonator is
    terminal p_in, n_mid, p_out : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to n_mid;
    quantity v_l across i_l through n_mid to p_out;
    quantity v_c across i_c through p_out to ground;
begin
    v_in == 5.0;
    v_r == i_r * 20.0;         -- R = 20 Ohm
    v_l == 100.0e-9 * i_l'dot; -- L = 100 nH
    i_c == 10.0e-12 * v_c'dot; -- C = 10 pF

    process
    begin
        wait for 40 ns;
        wait;
    end process;
end architecture sim;
```

---

### Example 3: Nonlinear Shockley Diode
Models an exponential P-N junction diode: $I = I_s (\exp(V_d / V_t) - 1)$. Uses `'limit` to ensure smooth Newton-Raphson convergence.

```vhdl
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity diode_limiter is
end entity diode_limiter;

architecture sim of diode_limiter is
    terminal p_in, n_node : electrical;
    quantity v_in across i_in through p_in to ground;
    quantity v_r across i_r through p_in to n_node;
    quantity v_d across i_d through n_node to ground;

    constant IS : real := 1.0e-14;  -- Saturation current (A)
    constant VT : real := 0.026;    -- Thermal voltage (V)
begin
    v_in == 5.0;
    v_r == i_r * 1000.0;            -- R = 1 kOhm

    -- Shockley diode with step displacement limiting:
    i_d == IS * (exp(v_d'limit(0.1) / VT) - 1.0);

    process
    begin
        wait for 20 ns;
        assert v_d > 0.6 and v_d < 0.8
            report "Diode forward bias voltage out of expected range!" severity error;
        wait;
    end process;
end architecture sim;
```

---

### Example 4: Op-Amp with Gain, Bandwidth & Slew-Rate
An operational amplifier behavioral macromodel featuring finite DC open-loop gain ($A_{OL} = 100\text{ dB}$), single-pole dominant bandwidth ($\tau = 1\text{ ms}$), output saturation limits, and slew rate limiting.

```vhdl
library ieee;
use ieee.math_real.all;
use ieee.electrical_systems.all;

entity opamp is
    generic (
        A_OL     : real := 100000.0; -- 100 dB
        TAU      : real := 1.0e-3;   -- 1 kHz dominant pole
        V_SAT_P  : real := 12.0;     -- Positive rail
        V_SAT_N  : real := -12.0;    -- Negative rail
        SLEW_MAX : real := 1.0e6     -- 1 V/us slew rate
    );
    port (
        terminal in_p, in_n, out_pin : electrical
    );
end entity opamp;

architecture behavioral of opamp is
    quantity v_diff across in_p to in_n;
    quantity v_out across i_out through out_pin to ground;
    quantity v_linear : real;
begin
    -- First-order low-pass transfer function:
    v_linear == A_OL * v_diff - TAU * v_linear'dot;

    -- Apply output voltage saturation and slew limiting:
    -- (Note: simultaneous 'if use' reconfigures continuous branch equations;
    -- prefer 'above for sharp comparator switching thresholds into digital logic.)
    if v_linear > V_SAT_P use
        v_out == V_SAT_P;
    elsif v_linear < V_SAT_N use
        v_out == V_SAT_N;
    else
        v_out == v_linear'slew(SLEW_MAX, SLEW_MAX);
    end use;
end architecture behavioral;
```

---

### Example 5: Mixed-Signal Flash ADC with Digital Register
Demonstrates complete analog-to-digital bridging: an analog voltage ramp is sampled by a 3-level flash comparator bank and latched into a 2-bit digital register on each clock rising edge.

```vhdl
library ieee;
use ieee.std_logic_1164.all;
use ieee.electrical_systems.all;

entity flash_adc is
    port (
        clk      : in  std_logic;
        terminal analog_in : electrical;
        data_out : out std_logic_vector(1 downto 0)
    );
end entity flash_adc;

architecture mixed of flash_adc is
    quantity v_in across analog_in to ground;

    -- Intermediate threshold boolean signals:
    signal cmp0 : boolean;
    signal cmp1 : boolean;
    signal cmp2 : boolean;
begin
    -- Continuous threshold detectors:
    cmp0 <= v_in'above(1.0);
    cmp1 <= v_in'above(2.0);
    cmp2 <= v_in'above(3.0);

    -- Synchronous digital priority encoder:
    process(clk)
    begin
        if rising_edge(clk) then
            if cmp2 then
                data_out <= "11";
            elsif cmp1 then
                data_out <= "10";
            elsif cmp0 then
                data_out <= "01";
            else
                data_out <= "00";
            end if;
        end if;
    end process;
end architecture mixed;
```

---

## 8. Small-Signal AC Frequency-Domain Analysis

Continuous systems often require frequency-domain characterization—analyzing
transfer functions, -3 dB bandwidths, resonance peaks, and stability margins
(gain and phase margin) in response to small-signal sinusoidal perturbations.

In **IEEE 1076.1-2017**, small-signal frequency-domain analysis proceeds in two
distinct stages:
1. **Quiescent DC Bias Solve**: At $t = 0$, the non-linear DAE system
   $F(x_0, 0) = 0$ is solved to determine the steady-state operating point.
   Digital time is frozen ($t = 0$), discrete processes do not run, and digital
   signal states remain constant.
2. **Harmonic Linearization & Complex Solve**: The non-linear equations are
   linearized around $x_0$, yielding static conductance $G$ and dynamic $C$
   matrices ($G = J(0)$, $C = J(1) - J(0)$). For each angular frequency
   $\omega = 2\pi f$, Zeno solves the unboxed complex linear equation system:

$$(G + j\omega C)\tilde{x} = \tilde{b}$$

### 8.1 Source Quantities with `spectrum`
Small-signal AC excitation is defined natively using source quantities:
```vhdl
quantity v_src : real spectrum 1.0, 0.0; -- 1.0 V magnitude, 0.0 rad phase
```
According to IEEE 1076.1 section 4.3.1.6:
* In the time domain (quiescent DC and transient), the value of a source
  quantity is zero.
* In small-signal frequency-domain analysis, it acts as an independent harmonic
  source $\tilde{V}_{ac} = \text{mag} \cdot e^{j \cdot \text{phase}}$.

Zeno automatically identifies all active `spectrum` sources and formulates the
RHS stimulus vector $\tilde{b}$ using exact sensitivity evaluation:
$$b_i = -\frac{\partial F_i}{\partial V_{src}} \tilde{V}_{ac}$$

### 8.2 Command-Line AC Sweeps
Run an AC frequency sweep using the `--ac` flag:
```bash
zeno filter.vhd --top filter --ac dec 10 10Hz 10MHz --ac-sig v_out
```
* **Sweep Formats**: `dec` (decade), `oct` (octave), or `lin` (linear).
* **CLI Excitation Override**: `--ac-in <quantity>` enables small-signal sweeps
  on circuits without explicit `spectrum` declarations.
* **Output CSV**: Generates a standard CSV response file containing `freq_hz`,
  `<sig>_mag_db`, `<sig>_phase_deg`, and `<sig>_mag`.

### 8.3 Automated Control Metrics Extraction
Zeno automatically computes key control and filter metrics:
* **DC Gain ($A_0$)**: Low-frequency asymptotic gain in dB.
* **-3 dB Cutoff Bandwidth ($f_c$)**: Frequency where magnitude drops by 3.01 dB from $A_0$.
* **Roll-Off Slope**: High-frequency asymptotic slope (e.g. -20 dB/dec per pole).
* **Unity-Gain Frequency ($f_{0\text{dB}}$)**: Frequency where $|H(j\omega)| = 0\text{ dB}$.
* **Phase Margin (PM)** & **Gain Margin (GM)**: Feedback stability margins.

### 8.4 Terminal ASCII Bode Plots (`--ascii-wave`)
Passing `--ascii-wave` renders live ASCII Bode magnitude curves directly in your terminal:
```bash
zeno rc_filter.vhd --top rc_filter --ac dec 10 10Hz 10MHz --ac-sig v_out --ascii-wave
```
```text
--- ASCII Bode Magnitude Plot [dB vs Freq]: rc_filter.v_out ---
    1.0e1 Hz |   -0.0 dB | **************************************************
    1.0e2 Hz |   -0.0 dB | **************************************************
    1.0e3 Hz |   -0.0 dB | **************************************************
    1.0e4 Hz |   -1.4 dB | *************************************************
    3.2e4 Hz |   -6.9 dB | ********************************************
    1.0e5 Hz |  -16.1 dB | ************************************
    1.0e6 Hz |  -36.0 dB | ******************
    1.0e7 Hz |  -56.0 dB | *
```

---

## 9. Nonlinear DC Parameter Sweep Analysis

In addition to transient and small-signal frequency-domain analysis, IEEE 1076.1
models frequently require DC parameter sweeping—computing static transfer curves
($V_{out}$ vs. $V_{in}$), current-voltage (I-V) characteristics, and operating
point sensitivity across a range of input voltages, currents, or model parameters.

### 9.1 Natural Homotopy Continuation
For strongly nonlinear devices (such as exponential diodes or saturation MOSFETs),
solving each sweep point from a cold starting guess ($x = 0$) often fails to
converge due to steep exponential gradients.

Zeno implements **Natural Homotopy Continuation**:
1. At the initial sweep point $p_0$, the system solves the full DC operating point
   $F(x_0; p_0) = 0$ using damped Levenberg-Marquardt.
2. For each successive sweep point $p_{k+1}$, the converged solution vector
   $x_k$ serves as the warm starting point $x^{(0)}_{k+1}$.
3. Newton-Raphson iterations converge rapidly (typically in 2–3 iterations)
   because $\|x_{k+1} - x_k\| = O(\Delta p)$.

### 9.2 Adaptive Step Bisection
When a circuit encounters an extremely steep nonlinearity (such as diode turn-on
or snapback breakdown) where standard Newton-Raphson fails to converge within
the iteration budget:
* The solver dynamically bisects the parameter step: $p_{mid} = (p_k + p_{k+1}) / 2$.
* The intermediate point is solved using $x_k$ as initial guess.
* The sweep resumes from $p_{mid}$ to $p_{k+1}$, guaranteeing convergence even
  for stiff transitions.

### 9.3 Command-Line DC Sweeps
Run a DC parameter sweep using the `--dc` flag:
```bash
zeno diode.vhd --top diode --dc v_in -2.0 1.5 0.05 --dc-sig v_out
```

* **Linear Sweep**: `--dc lin <nPts> <src> <start> <stop>`
* **Decade Sweep**: `--dc dec <ptsPerDec> <src> <start> <stop>`
* **Octave Sweep**: `--dc oct <ptsPerOct> <src> <start> <stop>`
* **Fixed Step**: `--dc <src> <start> <stop> <step>`
* **Nested Secondary Sweep (`--dc2`)**:
  Sweep a second source across each primary point (e.g. generating transistor family curves):
  ```bash
  zeno nmos.vhd --top nmos --dc v_ds 0.0 5.0 0.1 --dc2 v_gs 1.0 4.0 1.0 --dc-sig i_d
  ```

### 9.4 Automated Transfer Metrics Extraction
Zeno automatically computes transfer characteristics for the observed output:
* **Transfer Dynamic Range**: Min, max, and span ($V_{min}$, $V_{max}$).
* **Max Transfer Slope ($\max |dV/dV|$)**: Peak small-signal gain or transconductance.
* **Threshold Voltage ($V_{th}$)**: Zero-crossing point or inflection voltage.
* **Turn-On Knee Voltage ($V_{on}$)**: Point where exponential current or voltage turns on ($5\%$ of dynamic range).
* **Incremental Resistance ($R_{on}$)**: Small-signal dynamic resistance $R_{on} = \Delta V / \Delta I$ evaluated at the steepest conduction slope.

### 9.5 Terminal ASCII Transfer Curves (`--ascii-wave`)
With `--ascii-wave`, Zeno renders the transfer characteristic directly into stdout:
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

## 10. Transient Waveform Post-Processing, FFT & Harmonic Distortion Analysis

In RF, mixed-signal, and audio modeling, characterizing transient signals in the
frequency domain is vital for measuring distortion, dynamic range, and spurious
tones.

Zeno includes an integrated, pure Cooley-Tukey radix-2 Decimation-In-Time (DIT)
FFT post-processing engine. It resamples non-uniform adaptive TR-BDF2 continuous
trajectories onto a uniform grid, applies coherent-gain normalized windows, and
evaluates spectral metrics directly after transient execution.

### 10.1 Numerical Implementation
1. **Non-Uniform Resampling**: Continuous-time trajectories $(t_i, y_i)$ are
   resampled onto a strictly uniform grid of $N$ points over $[t_{start}, t_{stop}]$
   using linear interpolation:
   $$t_k = t_{start} + k \cdot \Delta t, \quad \Delta t = \frac{t_{stop} - t_{start}}{N - 1}$$
2. **Coherent Gain Normalized Windowing**: To eliminate spectral leakage from
   non-periodic window boundaries, the time-domain signal is multiplied by a
   window sequence $w[n]$ and normalized by the coherent gain $S_1 = \sum w[n]$:
   * **Hann**: $w[n] = 0.5 - 0.5 \cos(2\pi n / (N-1))$
   * **Hamming**: $w[n] = 0.54 - 0.46 \cos(2\pi n / (N-1))$
   * **Blackman**: $w[n] = 0.42 - 0.5 \cos(2\pi n / (N-1)) + 0.08 \cos(4\pi n / (N-1))$
   * **Flat-Top**: High-precision amplitude calibration ($\pm 0.01\text{ dB}$)
   * **Rectangular** (`--fft-window rect`): $w[n] = 1.0$ (coherent frequency bin alignment)
3. **Cooley-Tukey Radix-2 DIT FFT**:
   Evaluated in unboxed double-precision memory buffers with bit-reversal
   permutations and $O(N \log_2 N)$ complex butterfly stages.
4. **Distortion & Dynamic Range Metrics**:
   * **Fundamental Detection ($f_0$, $V_1$)**: Identified by maximum peak search above DC.
   * **Harmonics ($H_2$ through $H_5$)**: Detected at integer multiples $k \cdot f_0$ with local peak refinement.
   * **Total Harmonic Distortion (THD)**:
     $$\text{THD} = \frac{\sqrt{V_2^2 + V_3^2 + V_4^2 + V_5^2}}{V_1} \times 100\%$$
   * **SINAD, ENOB, SFDR**:
     $$\text{SINAD} = 10 \log_{10}\left(\frac{P_{signal}}{P_{noise+distortion}}\right), \quad \text{ENOB} = \frac{\text{SINAD} - 1.76}{6.02}$$

### 10.2 Command-Line Usage
```bash
zeno diode_fft.vhd --top diode_fft --stop-time 250ns --fft v_out --fft-points 2048 --fft-window hann --ascii-wave
```
Supports `--fft-start <time>`, `--fft-stop <time>`, `--fft-points <N>`, `--fft-window <hann|hamming|blackman|flattop|rect>`, and `--fft-out <file.csv>` on both `--backend vm` and `--backend c`.

---

## 11. Automated Transient Waveform Measurements

Zeno provides native post-simulation measurement extraction equivalent to SPICE `.meas tran`. These routines compute timing, frequency, amplitude, and integration metrics directly from recorded continuous signal trajectories with sub-step linear interpolation.

### 11.1 Mathematical Formulations

*   **Sub-Step Crossing Interpolation**:
    Given adaptive time-step samples $(t_k, y_k)$ and $(t_{k+1}, y_{k+1})$ where $y_k \le V_{th} < y_{k+1}$ (rising edge) or $y_k \ge V_{th} > y_{k+1}$ (falling edge), the exact level crossing timestamp is computed by:
    $$t_{cross} = t_k + (t_{k+1} - t_k) \cdot \frac{V_{th} - y_k}{y_{k+1} - y_k}$$
*   **Exact Continuous RMS Integration**:
    Continuous RMS over non-uniform time-steps is calculated without numerical quadrature loss by analytically integrating the piece-wise linear segments:
    $$\int_{t_k}^{t_{k+1}} y(t)^2 dt = \frac{y_k^2 + y_k y_{k+1} + y_{k+1}^2}{3} (t_{k+1} - t_k)$$
    $$y_{rms} = \sqrt{\frac{1}{t_{stop} - t_{start}} \sum_{k} \int_{t_k}^{t_{k+1}} y(t)^2 dt}$$
*   **Settling Time & Overshoot**:
    Settling time $t_s$ identifies the exact interpolated timestamp after which the signal enters and never leaves the specified $\pm \text{tol}\%$ error band around steady-state.

### 11.2 Command-Line Flags
*   `--meas-delay <trig> <v1> <targ> <v2>`: Measure propagation delay.
*   `--meas-rise <sig> [vLo] [vHi]`: Measure 10%-90% rise time.
*   `--meas-fall <sig> [vHi] [vLo]`: Measure 90%-10% fall time.
*   `--meas-width <sig> <thresh>`: Measure pulse width.
*   `--meas-period <sig> [thresh]`: Measure signal period.
*   `--meas-freq <sig> [thresh]`: Measure oscillation frequency.
*   `--meas-max <sig>`, `--meas-min <sig>`, `--meas-pp <sig>`: Extrema.
*   `--meas-avg <sig>`, `--meas-rms <sig>`, `--meas-integ <sig>`: Integrals.
*   `--meas-settle <sig> [tol]`: Settling time.
*   `--meas-overshoot <sig>`: Percentage overshoot.
*   `--meas-from <time>`: Measurement window start time.
*   `--meas-to <time>`: Measurement window end time.
*   `--meas-out <file.csv>`: Export measurement table to CSV.
(Supported on both `--backend vm` and `--backend c`.)

---

## 12. Small-Signal DC Transfer Function Analysis

Zeno includes a small-signal linearized DC transfer function solver (`--tf <out> <in>`), equivalent to SPICE `.tf`. Starting from the quiescent nonlinear DC operating point ($t = 0$), Zeno extracts the static conductance matrix $G = \partial F / \partial x|_{\dot{x}=0}$ and solves two linear perturbations:

$$G \cdot \Delta x_{in} = b_{in}, \qquad G \cdot \Delta x_{out} = b_{out}$$

*   **Transfer Gain ($\partial \text{out} / \partial \text{in}$)**: Evaluates the linearized ratio from independent source perturbation (`V/V`, `A/A`, `V/A`, or `A/V`).
*   **Input Resistance ($R_{in}$)**: Computes $R_{in} = -\Delta V_{src} / \Delta I_{src}$ looking into the independent voltage or current source branch (capped at $1.0\times 10^{20}\,\Omega$ when open-circuit).
*   **Thévenin Output Resistance ($R_{out}$)**: Injects a $1\text{ A}$ differential test current into the output port KCL equations (handling grounded, floating differential bridge, and current-output branches) to extract the Thévenin output impedance.

### Example Invocation
```bash
zeno diode_tf.vhd --top diode_tf --tf v_out v_in --tf-out tf_results.csv
```

---

## 13. Simulation, Waveforms & SPICE Verification

### 13.1 Compiling & Simulating
Run Zeno directly using either the VM interpreter (`--backend vm`, default) or the compiled C99 backend (`--backend c`):
```bash
# VM interpreter
zeno my_circuit.vhd --top my_circuit --stop-time 100ns --wave waveform.fst

# Native compiled C99 execution (supports transient AMS, FST, --fft, --meas-*, --vhpi)
zeno my_circuit.vhd --top my_circuit --backend c --stop-time 100ns --wave waveform.fst
```

Standalone composite examples live in `examples/` (`01_buck_converter`, `02_pll_synthesizer`, `03_dc_motor_governor`), alongside 40 VHDL-AMS regression tests (`test/vhdl_suite/test_ams_*.vhd`).

### 13.2 Inspecting Waveforms
View analog voltage and current trajectories alongside digital signals using **GTKWave**:
```bash
gtkwave waveform.fst
```
* Analog quantities are rendered with full double-precision floating-point resolution.
* Analog values can be formatted as Analog Step or Interpolated Curves under *Data Formats -> Analog*.

Alternatively, print a live terminal ASCII waveform:
```bash
zeno my_circuit.vhd --top my_circuit --stop-time 50ns --ascii-wave --trace-sig 'v_c'
```

### 13.3 Ngspice Cross-Validation Test-Bed
To guarantee simulation fidelity against industrial SPICE engines, run Zeno's differential verification suite:
```bash
./spice/run_comparison.py
```
This suite automatically simulates 10 representative circuits in both Zeno and
Berkeley Ngspice 44.2, computing relative $L_2$ (RMS) and $L_\infty$ (peak)
error metrics across transient, AC frequency, nonlinear DC sweeps, transient
FFT power spectra, automated transient measurements (.meas tran), and small-signal
DC transfer functions (.tf). All benchmarks achieve **$< 0.2\%$** relative transient
error, **$< 0.001\%$** relative AC error, **$< 0.01\%$** relative DC error,
**$< 0.0002\text{ dB}$** FFT spectral error, **$< 0.7\%$** measurement error, and
**$< 0.001\%$** `.tf` error against Ngspice.

---

## 14. Best Practices & Troubleshooting

### Best Practices
1. **Always Establish a Ground Reference:**
   Every independent electrical circuit mesh must have at least one terminal connected to `ground`. Without a reference node, the conductance matrix is singular (floating circuit).
2. **Use `'limit` on Exponential Equations:**
   Nonlinear devices with steep exponential slopes (such as diodes and BJTs) can cause Newton-Raphson divergence if large steps are taken. Always use `v'limit(0.1)` on diode junction voltages.
3. **Declare Sensible Initial Guesses for Free Quantities:**
   For high-order systems, provide realistic initial values (e.g. `quantity v : real := 0.0;`) to assist the DC operating point solver.
4. **Use `'above` for Analog-to-Digital Crossing Events & `break` for Discrete Switching:**
   Use `'above` when continuous quantities cross thresholds that wake digital processes so `stepAMSTransient` clamps step sizes (`maxStepFs`) near transitions. When a discrete process changes switch state abruptly, execute `break` so derivatives are invalidated and the DC operating point is re-initialized (whereas continuous piecewise branches such as `if v > V_SAT use ...` keep continuous evaluation consistent).

### Common Convergence & Singularity Issues
* **Nonlinear / Newton-Raphson Divergence:**
  If the solver fails to converge within iteration limits, check for:
  - Floating or unconnected conservative terminals (singular Jacobian).
  - Unbounded exponential expressions lacking `'limit`.
  - Inconsistent initial conditions across a `break`.
* **Zero / Singular Jacobian Pivot:**
  A conservative node has no path to ground (`ground`), or an ideal inductor loop has zero series resistance. Ensure every independent physical mesh contains a reference terminal.
