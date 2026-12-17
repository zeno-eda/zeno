# Example 03: Cyber-Physical DC Motor with Closed-Loop Speed Governor

A clean, self-contained multi-physics model of a **DC Motor and Closed-Loop Digital Speed Governor** in VHDL-AMS (IEEE 1076.1).

---

## 1. Overview & Multi-Physics Architecture

A defining strength of VHDL-AMS over standard circuit SPICE simulators is its native support for **non-electrical physical disciplines** (mechanics, thermal, fluidic, magnetic) coupled through conservation of energy.

This example models a permanent-magnet DC motor where the electrical armature circuit is bi-directionally coupled to a mechanical rotating shaft with inertia, damping, and external disturbance torque.

### System Diagram

```text
               ELECTRICAL DOMAIN                     ROTATIONAL MECHANICAL DOMAIN
     +-----------------------------------+        +----------------------------------+
     |                                   |        |                                  |
     |   +---/\/\/\/----+---((((((---+   |        |           J_m (Inertia)          |
     |   |   R_a (2 Ohm)|   L_a(10nH)|   |        |             +-----+              |
     o---+              +            +---o        o             |  O  |              |
   V_drive                               |        |             +--+--+              |
  (from PI)                   Back-EMF   |        |                |                 |
     o                        (V_emf)    | Torque |                |   B_m (Friction)|
     |                           |       | (Tau_e)|                v     +---+       |
     |                           +---v---+=======>+-------------> shaft -+   |       |
     |                               |       |    |                      +---+       |
     |                               v       |    |                        |         |
     |                            Ground     |    |                        v         |
     |                                       |    |                   mech_ground    |
     +---------------------------------------+    +----------------------------------+
                         ^                                         |
                         |        [Digital PI Governor]            |
                         +-----------------------------------------+
                                 (Speed error: 100 - omega)
```

---

## 2. Key VHDL-AMS Concepts Demonstrated

* **Custom Nature Definition:**
  Declares the rotational mechanical discipline with angular velocity $\omega$ across and torque $\tau$ through:
  ```vhdl
  subtype angular_velocity is real;
  subtype torque_val is real;
  nature rotational_velocity is
      angular_velocity across
      torque_val through
      mech_ground reference;
  ```

* **Cross-Nature Electromechanical Coupling:**
  Couples the electrical domain to the mechanical domain using motor constant $K_m$:
  - **Back-EMF (Electrical):** $V_{emf} = K_m \cdot \omega$
  - **Electromagnetic Torque (Mechanical):** $\tau_e = K_m \cdot I_{arm}$
  - **Power Conservation:** $P_{elec} = V_{emf} \cdot I_{arm} = \tau_e \cdot \omega = P_{mech}$

* **Newton-Euler Rotational Dynamics DAE:**
  ```vhdl
  K_m * i_emf == J_m * omega'dot + B_m * omega + tau_load;
  ```

* **Digital PI Speed Governor:**
  Sampled digital control process reading continuous angular velocity `omega` and adjusting armature voltage `v_drive` to maintain a target $100.0\,\text{rad/s}$ speed against load torque disturbances.

---

## 3. How to Run the Simulation

Run the automated simulation script:
```bash
./run.sh
```

Or invoke `zeno` directly:
```bash
zeno dc_motor_governor.vhd \
    --top dc_motor_governor \
    --stop-time 100ns
```

### Inspecting Waveforms

Open the generated FST waveform in GTKWave:
```bash
gtkwave waveform.fst
```

**Recommended signals to inspect:**
* `omega`: Continuous rotor angular velocity ($\text{rad/s}$), showing acceleration to $100\,\text{rad/s}$ and recovery after load disturbance.
* `v_drive`: Armature drive voltage modulated by the digital PI governor.
* `i_arm`: Armature current showing the inrush spike during startup and increased steady-state current under torque load.
* `tau_load`: Opposing mechanical torque disturbance step applied at 50 ns.
* `speed_locked`: Digital status flag asserted once shaft speed exceeds $90\,\text{rad/s}$.
