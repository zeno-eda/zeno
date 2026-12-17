# Zeno Feature Support Matrix

This document outlines the implementation status of VHDL-2019 and VHDL-AMS (IEEE 1076.1-2017) features in the Zeno simulator.

---

## Legend
*   ✔️ **Supported**: Fully parsed, semantically verified, elaborated, and executable in the simulation kernel.
*   🧠 **Analyzed Only**: Fully parsed and type-checked (no syntax or semantic errors), but execution/elaboration is incomplete.
*   🟡 **Partial**: Working with some known limitations.
*   ⏳ **Planned**: On the roadmap for a future phase.

---

## 1. Core Simulation & Tooling
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **VHDL-2019 Parsing** | ✔️ | Recursive-descent parsing with explicit `peek` lookahead dispatch and caret error locations. |
| **Block Comments (`/* */`)** | ✔️ | Standard multi-line and inline block comments. |
| **Optional Semicolons** | ✔️ | VHDL-2019 relaxed trailing semicolon rules in interface lists. |
| **Semantic Overload Resolution** | ✔️ | Resolves complex subprogram and operator overloading (`OverloadResolver`). |
| **Discrete Event (VM) Engine** | ✔️ | Delta-cycle time wheel, min-priority heap, and unboxed process execution (`Zeno.Execution`). |
| **Compiled C99 Backend (`--backend c`)** | ✔️ | Lowers `LoweredDesign` to standalone C99 binaries with native digital + TR-BDF2 AMS execution (`Zeno.Backend.C`). |
| **WasmGC Target (`--backend wasmgc`)** | 🟡 | CLI routing and `LoweredDesign` lowering validation stub (`runCompiledBackendStub`). |
| **Waveform Output (FST)** | ✔️ | Zero-dependency pure-Haskell FST writer (`Zeno.FST.*` with FastLZ/LZ4 packing) and C99 FST writer (`Zeno.Backend.C.FST`). |
| **Continuous Time (Analog) Engine** | ✔️ | IEEE 1076.1-2017 unboxed DAE solver with TR-BDF2 and adaptive time-stepping (VM & C99 transient). |
| **Sparse Matrix Solver** | ✔️ | Threshold Markowitz LU factorization (`Zeno.Execution.Sparse`) for $N > 30$ unknowns on VM (`Zeno.Backend.C.AMS` uses dense Gaussian elimination with LM fallback). |
| **Diagnostic Filtering (`--log-level`)** | ✔️ | Runtime severity thresholding (`note`, `warning`, `error`, `failure`, `none`) for `report`/`assert` in VM and C99 backends. |
| **Differential Verification Test-Bed** | ✔️ | Automated cross-validation suite against Berkeley Ngspice (`spice/`). |
| **VHPIDIRECT (Foreign Programming)** | 🟡 | Supported in C99 backend via `--vhpi <file>` (`HostForeign`, validated in `CTest` and Microwatt); unsupported on `vm` and `wasmgc`. |

---

## 2. Types, Data & Declarations
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Scalar Types** (Integer, Real, Enum) | ✔️ | Native support for standard scalars. |
| **Physical Types** (Time, Voltage, etc.) | ✔️ | Full physical type unit resolution. |
| **Long Integers & Extended Ranges** | ✔️ | Supports 64-bit integer ranges and extended real limits. |
| **Arrays (Constrained & Unconstrained)** | ✔️ | Includes multi-dimensional arrays. |
| **Records** | ✔️ | Including closely-related and empty records. |
| **Access Types (Pointers)** | ✔️ | Includes dynamic allocation and garbage collection. |
| **Protected Types** | ✔️ | Methods, compositions, and access types to Protected Types. |
| **Anonymous Types** | ✔️ | Fully resolves anonymous enum and array types. |
| **File Types (TextIO)** | ✔️ | Reading/writing files during simulation. |
| **Subtypes & Constraints** | ✔️ | Range constraints, index constraints, and resolution functions. |
| **Aliases** | ✔️ | Full support for object and non-object aliases. |
| **Shared Variables** | ✔️ | Standard VHDL-93 shared variables across processes. |
| **Predefined Attributes** | ✔️ | `'event`, `'active`, `'length`, `'range`, `'index`, `'designated_type`, etc. |
| **User-defined Attributes** | ✔️ | Attribute declarations and specifications. |
| **Type Reflection (VHDL-2019)** | ✔️ | Support for `’reflect` attributes. |
| **Bit String Literals** | ✔️ | Extended VHDL-2008 syntax (e.g., `10UB"010"`, `16#FF#`). |

---

## 3. Design Units & Hierarchy
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Entities & Architectures** | ✔️ | Full elaboration and port mapping. |
| **Mode Views (VHDL-2019)** | ✔️ | Interfaces and converse views. |
| **Packages (Declarations & Bodies)** | ✔️ | Includes generic packages. |
| **Configurations** | ✔️ | Explicit component binding and relaxed library configs. |
| **Context Declarations** | ✔️ | Context clauses (`context ... is`) and items (`use ...`). |
| **Visibility (`use` and `library`)** | ✔️ | Proper hierarchical symbol visibility and shadowing. |
| **Generics** | ✔️ | Constants, Types, Subprograms, and Packages as generics. |
| **Conditional Compilation** | ✔️ | VHDL-2019 conditional analysis directives. |
| **Direct Instantiation** | ✔️ | Instantiating an entity directly without a component declaration. |
| **External Names (Hierarchical)** | ✔️ | Reaching into internal signals via `<<signal ...>>`. |

---

## 4. Expressions & Operators
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Condition Operator (`??`)** | ✔️ | Implicit condition conversion for non-boolean types. |
| **Conditional Expressions (`when/else`)** | ✔️ | Used in sequential assignments and variable initialization. |
| **Matching Operators (`?=`, `?/=`)** | ✔️ | VHDL-2008 standard vector matching. |
| **Shift & Rotate Operators** | ✔️ | `sll`, `srl`, `sla`, `sra`, `rol`, `ror`. |
| **String Conversion** | ✔️ | `to_string`, `'image`, and `'value` (including composites). |
| **Minimum / Maximum** | ✔️ | VHDL-2008 built-in `minimum` and `maximum` functions. |

---

## 5. Digital Execution (Sequential Statements)
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Signal Assignments** | ✔️ | Projected waveforms with delays (Inertial and Transport). |
| **Variable Assignments** | ✔️ | Immediate state updates. |
| **Force / Release** | ✔️ | Sequential force and release with value restoration. |
| **Control Flow (If, Case, Loop)** | ✔️ | `while`, `for`, and VHDL-2008 matching `case?`. |
| **Subprogram Calls** | ✔️ | Functions and Procedures with full scoping and inlining. |
| **Generic Subprograms** | ✔️ | Subprograms instantiated with their own generics. |
| **Wait Statements** | ✔️ | Varieties of `wait on`, `wait until`, `wait for` (Timeouts and events). |
| **Assert & Report** | ✔️ | API integration for failure halting and severity reporting. |
| **Return, Next & Exit** | ✔️ | Including VHDL-2019 conditional return. |
| **Null Statement** | ✔️ | Fully supported placeholder. |
| **Environment Introspection** | ✔️ | Calling path and current file info APIs. |

---

## 6. Digital Execution (Concurrent Statements)
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Processes** | ✔️ | Both `process` and `process(all)`. |
| **Postponed Processes** | ✔️ | Executed at the end of simulation time steps before advance. |
| **Concurrent Assignments** | ✔️ | Conditional (`when/else`) and Selected (`with select`). |
| **Component Instantiations** | ✔️ | Unconnected ports (`open`) and named default associations. |
| **Expression Port Maps** | ✔️ | VHDL-2008 mapping expressions directly to inputs. |
| **Reading `out` Ports** | ✔️ | VHDL-2008 ability to read driven output ports internally. |
| **Generate Statements** | ✔️ | `for...generate`, `if...generate`, and `case...generate`. |
| **Block Statements** | ✔️ | Guarded blocks and local declarative regions. |
| **Concurrent Procedure Calls** | ✔️ | Unwinds into an equivalent process. |
| **Concurrent Assertions** | ✔️ | Unwinds into an equivalent process. |

---

## 7. VHDL-AMS Extensions (IEEE 1076.1-2017 Analog & Mixed-Signal)
| Feature | Status | Notes |
| :--- | :---: | :--- |
| **Natures & Subnatures** | ✔️ | Scalar and record composite natures across physical domains. |
| **Terminals** | ✔️ | Conservative terminals, reference terminals (`reference`, `ground`). |
| **Branch Quantities** | ✔️ | Across (potential) and through (flow) quantities with automatic KCL. |
| **Free & Source Quantities** | ✔️ | Unconstrained continuous state variables and physical sources. |
| **Simultaneous Statements (`==`)** | ✔️ | Algebraic and differential equation formulation. |
| **Simultaneous Conditionals** | ✔️ | Simultaneous `if use` and simultaneous `case use` statements. |
| **Simultaneous Procedural** | ✔️ | `procedural` blocks executing sequential assignments inside DAEs. |
| **Simultaneous Null** | ✔️ | `null` simultaneous statement for floating or inactive branches. |
| **Implicit Derivative (`'dot`)** | ✔️ | First-order and higher-order continuous derivatives. |
| **Implicit Integral (`'integ`)** | ✔️ | Continuous integral quantity tracking over time. |
| **Continuous Delay (`'delayed`)** | ✔️ | Fixed-time pipeline analog history delay with linear interpolation. |
| **Analog Slew (`'slew`)** | ✔️ | Continuous rising and falling slew-rate limiters. |
| **Analog Ramp (`'ramp`)** | ✔️ | Continuous signal transition interpolation with specified rise/fall times. |
| **Threshold Crossing (`'above`)** | ✔️ | Analog-to-digital event generation and zero-crossing detection. |
| **Step Limiting (`'limit` / `step_limit`)** | ✔️ | Newton-Raphson update displacement clamp for nonlinear quantities. |
| **Transfer Functions (`'ltf`, `'ztf`)** | ✔️ | Continuous Laplace and discrete Z-transform filter primitives. |
| **Discontinuity Handling (`break`)** | ✔️ | DC re-initialization and initial condition assignment across breaks. |
| **TR-BDF2 Composite Integration** | ✔️ | L-stable composite integration eliminating trapezoidal ringing. |
| **Adaptive Time-Stepping (LTE)** | ✔️ | Milne's divided-difference second-order truncation error step control. |
| **Sparse Matrix Factorization** | ✔️ | Markowitz threshold LU factorization for systems with $N > 30$ unknowns (`vm` backend; C99 backend uses dense Gaussian elimination). |
| **AC Small-Signal Frequency Sweep** | ✔️ | IEEE 1076.1 linearized harmonic sweep around DC bias on `vm` ($(G + j\omega C)\tilde{x} = \tilde{b}$), Bode metrics ($A_0, f_c$, roll-off, PM, GM), CSV export, ASCII plots. |
| **DC Parameter Sweep Analysis** | ✔️ | IEEE 1076.1 nonlinear DC transfer sweeps on `vm` (`--dc`, `--dc2`), natural homotopy continuation, adaptive step bisection, transfer metrics ($V_{th}, V_{on}, \max |dV/dV|, R_{on}$), CSV (`dc_sweep.csv`), ASCII transfer curves. |
| **Transient FFT & Distortion Analysis** | ✔️ | Cooley-Tukey Radix-2 DIT FFT engine (`--fft`), non-uniform resampling, coherent-gain normalized Hann/Hamming/Blackman/Flat-Top windows, spectral and harmonic distortion metrics (THD %, THD dB, SINAD, ENOB, SFDR), CSV spectrum export, ASCII power spectrum curves. |
| **Automated Transient Measurements** | ✔️ | Built-in waveform measurement engine (`--meas-*`, equivalent to SPICE `.meas tran`), sub-step linear crossing interpolation, continuous trapezoidal average and exact quadratic RMS integration, timing metrics (`tpd`, `rise`, `fall`, `width`, `period`, `freq`), extrema (`max`, `min`, `pp`), settling time, overshoot, CSV export, terminal ASCII summary table. |
| **Small-Signal DC Transfer Function** | ✔️ | Linearized DC operating point transfer analysis (`--tf <out> <in>`, equivalent to SPICE `.tf`), computes DC small-signal transfer gain, input resistance ($R_{in}$), and Thévenin output resistance ($R_{out}$), supports voltage/current sources, grounded & floating differential output branches, CSV export (`--tf-out`), and terminal summary report. |

---

## 8. Standard Libraries
29 standard packages (`4` in `std`, `25` in `ieee`) are embedded as sources in `Zeno.Semantic.StdLib.Sources`: `std.standard` is parsed at startup, and the remaining 28 packages are lazily compiled on demand (`lazyPackageSymbol`).

| Library | Status | Notes |
| :--- | :---: | :--- |
| `std.standard` | ✔️ | Base language types, operators, and physical literals (eagerly loaded). |
| `std.textio` | ✔️ | Standard file and line I/O primitives. |
| `std.env` | ✔️ | Stop/Finish API, environment variables, and Date/Time functions. |
| `std.reflection` | ✔️ | VHDL-2019 runtime type reflection API (`VALUE_MIRROR`, `'reflect`). |
| `ieee.std_logic_1164` | ✔️ | 9-value logic and multi-driver resolution functions. |
| `ieee.numeric_std` / `numeric_bit` | ✔️ | Signed/unsigned arithmetic and vector conversions (plus `_unsigned` variants `numeric_std_unsigned`, `numeric_bit_unsigned`). |
| `ieee.std_logic_arith` / `_unsigned` / `_signed` / `_misc` | ✔️ | Legacy Synopsys arithmetic, comparison, and fanout helper packages. |
| `ieee.std_logic_textio` / `numeric_std_textio` | ✔️ | Formatted logic vector and signed/unsigned TextIO read/write procedures. |
| `ieee.math_real` / `math_complex` | ✔️ | Mathematical transcendental functions (`exp`, `sin`, `sqrt`, complex math). |
| `ieee.fixed_float_types` / `fixed_generic_pkg` / `fixed_pkg` / `float_generic_pkg` / `float_pkg` | ✔️ | IEEE fixed-point and IEEE-754 floating-point generic & instantiated packages. |
| `ieee.electrical_systems` (AMS) | ✔️ | Electrical voltage/current natures, `ground`. |
| `ieee.mechanical_systems` (AMS) | ✔️ | Translational and rotational mechanical natures and references. |
| `ieee.energy_systems` (AMS) | ✔️ | Generalized energy/power physical discipline. |
| `ieee.thermal_systems` (AMS) | ✔️ | Temperature across heat-flow natures. |
| `ieee.fluidic_systems` (AMS) | ✔️ | Pressure across volume-flow natures. |
| `ieee.radiant_systems` (AMS) | ✔️ | Illuminance across luminous-flux natures. |
| `ieee.fundamental_constants` (AMS) | ✔️ | Physical constants ($e, k, \epsilon_0, \mu_0, c$, etc.). |
