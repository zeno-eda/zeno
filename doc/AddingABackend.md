# Developer Playbook: Adding a Simulation Backend

This guide documents Zeno's backend handoff interface (`Zeno.Lowering.Design`, re-exported via `Zeno.Lowering` and `Zeno.Execution.LoweredDesign`), the execution lifecycle and runtime ABI a backend must implement (using the Haskell VM and C99 backend as references), and the remaining interface rough edges discovered during its design.

---

## 1. Pipeline Overview & Execution Hook

Every simulation backend sits behind the Stage 4 lowering boundary in [`src/Zeno/Lowering/Design.hs`](../src/Zeno/Lowering/Design.hs) (re-exported by [`Zeno.Lowering`](../src/Zeno/Lowering.hs) and [`Zeno.Execution.LoweredDesign`](../src/Zeno/Execution/LoweredDesign.hs)):

```text
RAST -> Elaborator -> Optimization (Zeno.Optimization) -> lowerDesignIO -> LoweredDesign
                                                                                 │
                                     ┌───────────────────────┬───────────────────┴───────────────────┐
                                     ▼                       ▼                                       ▼
                         Haskell VM Backend            C99 Backend                           WasmGC Emitter
                    (Zeno.Execution / Engine)    (Zeno.Backend.C.* [Complete])                 (Stub)
```

In [`app/Main.hs`](../app/Main.hs), CLI flags select the execution or code-generation backend (`--backend vm|c|wasmgc`, `-o`/`--output`), run the four-stage pipeline (`Frontend -> Semantic -> Elaboration -> lowerDesignIO`), and dispatch:

```haskell
lowered <- lowerDesignIO elaboratedDesign
case target of
  BackendVM     -> runVMBackend opts traceMap elabStartTime lowered
  BackendC      -> runCBackend opts traceMap elabStartTime mOut lowered
  BackendWasmGC -> runCompiledBackendStub "WasmGC" outPath lowered
```

When `-o <path>` is passed without `--backend`, Zeno infers `BackendWasmGC` for `.wasm` outputs and `BackendC` otherwise. Specifying `--backend vm` with `-o` is rejected.

The reference compiled target lives under `src/Zeno/Backend/C/` (13 modules: `AMS`, `ConstPool`, `ControlFlow`, `Emit`, `Expr`, `FST`, `RegAccess`, `Runtime`, `RuntimeHost`, `RuntimeOps`, `RuntimeVec`, `Types`, `VectorExpr`). To add another backend `<Backend>` (e.g., `WasmGC`):

1. Add modules under `src/Zeno/Backend/<Backend>/` and register them under `exposed-modules` in [`zeno.cabal`](../zeno.cabal).
2. Expose a pure entry point `emit<Backend> :: ... -> LoweredDesign -> ...` (kept separate from file/compiler invocation IO so unit tests remain quiet and deterministic).
3. Run `validateLoweredDesign lowered` during bring-up/testing to verify the backend contract, and wire the emitter into [`app/Main.hs`](../app/Main.hs) under `BackendWasmGC`.

---

## 2. The `LoweredDesign` Interface Contract

`LoweredDesign` packages everything needed to simulate a digital + VHDL-AMS design without inspecting `AST`, `RAST`, or `ElabState`:

### 2.1 Memory & Slot Layout

| Field | Range / Meaning |
|---|---|
| `ldStaticMemSize` | Base size returned by elaboration (`[0 .. memSize - 1]`), covering global signals/constants/variables and per-process dynamic call-stack arenas (`procNextDynMem`). |
| `ldTotalMemSize` | Total static memory (`>= ldStaticMemSize`) after allocating disjoint static scratch frames for non-recursive pure subprograms (`ldPureSubprograms`). |
| `SlotRef` | Classifies operand indices via `classifySlot`: `StaticSlot idx` (`idx >= 0`), `FrameSlot off` (0-based offset into caller/callee dynamic frame), `SignalParamSlot off` (stores a target `MemIndex` in the frame slot). |
| `lpRegTypes`, `lsubRegTypes` | Static `TypeTag` inference (`RegTypeMap`) on `LoweredProcess` and `LoweredSubprogram`. Process maps are keyed by static indices (`>= 0`); subprogram maps may include negative virtual frame indices (`< 0`). |
| `lpRegWidths`, `lsubRegWidths` | Optional bit widths (`RegWidthMap`) for integers/vectors where known statically. |
| `lsubParamSpecs`, `lsubReturnSlot` | Explicit calling-convention metadata on `LoweredSubprogram`: `ParamSlotSpec` (`pssLocalOffset`, `pssMode`, `pssPassKind` = `PassByValue \| PassBySignalRef`, `pssTypeTag`, `pssBitWidth`) and `Maybe Int` 0-based return frame slot (`lsubReturnSlot`). |
| `ldUsesDynamicArrays`, `ldUsesProtectedTypes` | Precomputed feature flags indicating whether any instruction uses dynamic array allocation (`InitArrayDynamic`/`ConstructArray`) or protected objects (`VProtectedVal`). |
| **GC Heap (`HeapRef`)** | Separate reference space (`0` = `null`) backing `AllocGC`, `LoadGCElem`, `StoreGCElem`, `LoadGCField`, `StoreGCField`, and `FreeGC` (for VHDL `access` types, TextIO `line` buffers, and `std.reflection` mirrors). |

> **Important ABI rule for `SignalParamSlot` / `PassBySignalRef`:** When calling a user subprogram whose `ParamSlotSpec` has `pssPassKind == PassBySignalRef`, the caller passes the resolved physical signal `MemIndex` as an integer into the frame slot at `pssLocalOffset`. Reads/writes against that `SignalParamSlot` inside the callee dereference that `MemIndex`. For `ModeOut` / `ModeInOut` non-signal parameters (`PassByValue`), copy back from the frame slot at `pssLocalOffset` to the caller's slot upon `TermReturn` / `Return`.

### 2.2 Control Flow (`BasicBlock` CFGs & Closure-Free Records)

`LoweredDesign` uses strictly closure-free descriptors: `ldProcesses :: [LoweredProcess]`, `ldSubprogsById :: IM.IntMap LoweredSubprogram`, and `ldCombDAG :: LoweredCombDAG` (`lcdNodes :: Array Int LoweredCombNode`) contain zero Haskell `Step` / `CombStep` functions. The Haskell VM materializes its closures lazily via `toVMProcess`, `toVMSubprogram`, and `toVMCombDAG`. Both `LoweredProcess` (`lpBlocks`) and `LoweredSubprogram` (`lsubBlocks`) carry lowered CFGs:

* **Straight-line bodies:** `bbInsts :: [Instr]` contains no control-flow instructions (`Jump`, `JumpIf`, `JumpIfNot`, `Wait`, `Halt`, `Stop`, `Return` are stripped into `bbTerm`) and has been type-specialized via `specializeOps`.
* **Explicit terminators (`BBTerminator`):**
  * `TermWait sigs mTimeout resumeBB` (only appears in `ldProcesses`; `Wait`-containing procedures have already been inlined by `FSMLowering`).
  * `TermJump targetBB` / `TermBranch condReg trueBB falseBB`.
  * `TermHalt` (process finished), `TermStop` (stop entire simulation), `TermReturn` (subprogram exit; copies `ModeOut`/`ModeInOut` params and `[0 .. lsubReturnCount - 1]` from `lsubReturnSlot` back to caller).
* **Declarative Initialization (`ldInitValues` & `ldInitProcess`):** Leading constant writes (`LoadConst val reg`) from Process `0` (`["initialization"]`) are extracted into `ldInitValues :: [(MemIndex, Value)]` so compiled backends can emit static initializers instead of startup bytecode. Any remaining dynamic initialization instructions live in `ldInitProcess :: Maybe LoweredProcess`, which must run to suspension/termination **before** initial combinational evaluation (`ldCombDAG`) and delta 0.

### 2.3 Combinational DAG, Scheduling & Fanout

* **`ldCombDAG :: LoweredCombDAG`:** Topologically levelized pure combinational signal assignments (`lcdLevels`, `lcdNodes`, `lcdMaxLevel`). Every `LoweredCombNode` reads/writes only `StaticSlot` registers and executes no `Wait`, GC, or host calls.
  * Initial settling evaluates all DAG levels before delta 0.
  * During delta cycles, only levels whose input signals experienced an event (`lcdSignalDepsArray`) need re-evaluation.
* **`ldSignalFanout :: Array MemIndex SignalFanout`:** For each signal `s`, distinguishes:
  * `sfStatic`: Processes whose only wait is `Wait [..] Nothing` on `s` -> wake unconditionally on any event on `s`.
  * `sfDynamic`: Processes with multi-wait / `Wait .. for timeout` / `Wait until ..` -> evaluate wake condition/timeout before waking.
  * `sfIsClock`: Whether `s` participates in clock gating.
* **`ldClockGuards :: ClockGatingInfo`:** Optional optimization allowing a backend to gate synchronous processes behind enable/reset guard conditions (`cgiGuards`) and rising-edge masks (`cgiRisingEdge`), or subscribe unconditionally to `sfStatic`/`sfDynamic` if clock gating is not implemented initially.
* **`ldDrivers :: SignalDriverMap` & `Resolve`:** Multi-driver signals map `(sigIdx, procID) -> driverSlot`. Assignments write to the process's driver slot; a synthesized resolution process executes `Resolve !ResolveKind ![MemIndex] !MemIndex` (`ResolveStdLogic` / `ResolveBit` / `ResolveCustom !Text`) to resolve drivers onto `sigIdx`.
* **`ldInitVecValues :: ![(MemIndex, [Word64])]` & `ldVecLayout :: !VecLayout`:** Static pre-packed 64-bit word initializers and packed vector layout descriptors for unboxed bit/logic vectors and vector arrays (`mpVecWords`).
* **`ldSubprogsByName :: !(Map.Map T.Text LoweredSubprogram)`:** Name-indexed lookup table of lowered subprograms alongside ID-indexed `ldSubprogsById`.
* **`ldCombinedFanout :: !(IM.IntMap [ProcessID])`:** Signal-to-process fanout index mapping signal registers to dependent processes.
* **`ldSymbolRegs :: Map [Text] MemIndex`:** Hierarchical symbol-path to register table (searchable via `findSourceRegisterLowered`), enabling waveform queries, FFT target resolution, and transient measurements without `ElabState`.
* **`ldTrackedSignals` / `ldHasLoadEvent`:** Indicates which signals need `'last_value`, `'last_event`, `'last_active`, `'active`, `'transaction`, `'quiet`, or `'stable` history buffers, and whether `'event` tracking is needed at all.

### 2.4 Host Call Boundary (`Zeno.Execution.HostCall`)

All side effects outside the simulation state go through `HostCallOp` (`instrHostCall`):

* `HostAssert` (when condition is false) / `HostReport` -> runtime assertion counter + formatting + `--log-level` severity threshold (`simAssertEnabled` in VM / runtime threshold in C99).
* `HostTextio` (`std.textio` / `ieee.std_logic_textio` using `ldFileInfos`).
* `HostEnv` (`EnvStop`, `EnvFinish`, `EnvResolutionLimit`, `EnvGetEnv`, `EnvGetCallPath`, assert control).
* `HostReflection` (`std.reflection` mirrors on `GCHeap`).
* `HostForeign !ForeignCallSpec`: `VHPIDIRECT` foreign C function calls — supported in the C99 backend via `--vhpi <file>` (`Zeno.Backend.C.Emit`) and unsupported in the VM backend.

### 2.5 VHDL-AMS Kernel (`ldAMS :: LoweredAMS`)

When `lamsActive (ldAMS lowered)` is `True`, the backend must couple discrete delta cycles with a continuous DAE solver:

1. **Pre-load constants & tags:** Write `lamsStaticConsts` into registers before operating-point solve; initialize `lamsUniqueQuants` and `lamsDotCanon` derivative slots as `Real`, and `lamsDomainReg` (`0` = quiescent/DC, time-domain in transient).
2. **Residual evaluator:** Compile `lamsFusedInsts` (straight-line pure numeric instructions ending in `Equ lhs rhs resReg`, storing residual values into `lamsEquResRegs`).
3. **Unknowns & attributes:**
   * Algebraic quantities (`lamsAlgRegs`) and differential pairs `(qReg, dotReg)` (`lamsDiffPairs`).
   * Integrators (`lamsIntegPairs`), transport delays (`lamsDelayTriples`), `'slew` (`lamsSlewDescs`), `'ramp` (`lamsRampDescs`), normalized Z-transform filters (`lamsZtfDescs :: [LoweredZtf]`), step limits (`lamsLimitDescs`), and threshold crossings (`lamsAboveTriples`).
   * Linear/sparse solver for Newton operating point (`Equ` Jacobian finite differences) and trapezoidal / TR-BDF2 transient stepping with adaptive `h` clamped by `StepLimitDesc`, `lamsAboveTriples` root finding, `LoweredZtf` sample instants, and discrete `Break` discontinuities (`Break sensList assignments mCond`).
   * Optional AC metadata: `lamsAcSources`, `lamsFreqReg`.

---

## 3. Minimal Backend Bring-Up Order

For bringing up a new backend (e.g., C or WasmGC), implement support incrementally in four milestones:

1. **Milestone 1 (Digital Scalar Core):** `LoadConst`, `Move`, typed `BinOpKind`/`UnOpKind`, `TermWait`/`TermJump`/`TermBranch`/`TermHalt`/`TermStop`, `ScheduleAssign`, `LoadEvent`, `Assert`/`Report`, `ldCombDAG`, delta-cycle event queue, and `ldSignalFanout`.
2. **Milestone 2 (Subprograms & Vectors):** `ldPureSubprograms` static frames, general `Call`/`TermReturn` frames (`FrameSlot`/`SignalParamSlot`), `VBitVector`/`VLogicVector` slices & `LoadArray`/`StoreArray`, `ResolveStdLogic`/`ResolveBit`, `IntrinVectorPkg`, and `IntrinFixedPkg`.
3. **Milestone 3 (Records, Heap & Host ABI):** Fixed-ordinal `VRecordVal`, `GCHeap` (`AllocGC`, `LoadGC*`, `StoreGC*`, `FreeGC`), `TextIO`, `Env`, `Reflection`, and FST waveform callback hooks.
4. **Milestone 4 (VHDL-AMS):** Residual compilation of `lamsFusedInsts`, dense/sparse linear solver, Newton DC operating point, transient integrator, `Above`/`Break`/`Delayed`/`Slew`/`Ramp`/`LoweredZtf`.

---

## 4. Contract Enforcement & Remaining Edge Cases

The lowering pipeline enforces most backend invariants up front via `specializeOps` and `validateLoweredDesign`:

* **Typed Ops Guaranteed When Types Are Known:** Elaboration (`Expr`, `Stmt`, `Decl`, `StaticEval`, `BranchEquations`) emits typed `BinOpKind`/`UnOpKind` variants directly (including `OpAndBool`/`OpOrBool`/`OpXorBool`/`OpNotBool`), and `specializeOps` lowers any remaining generic ops (`OpAdd`, `OpEq`, `OpLt`, etc. from generic loops) using `RegTypeMap`.
* **Closure-Free Interface:** `LoweredProcess`, `LoweredSubprogram`, and `LoweredCombDAG` contain zero Haskell VM closures; `lsubParamSpecs`, `lsubReturnSlot`, `ldInitValues`, `ldInitProcess`, and `ldSymbolRegs` are explicit data fields.
* **`validateLoweredDesign :: LoweredDesign -> [String]`:** Verifies closed basic-block CFGs, absence of raw jump/wait/phi instructions inside `bbInsts`, static slot constraints in `ldCombDAG` and `ldPureSubprograms`, valid frame slots, and consistency of `lsubReturnSlot`.

Two optional / advanced areas remain under backend control:

1. **Untyped Ops in Polymorphic / Unknown-Type Registers:**
   If `RegTypeMap` cannot determine an operand's static `TypeTag` (for instance, an unannotated dynamic frame slot), `specializeOps` leaves the generic `BinOp`/`UnOp` intact so the backend must handle runtime tag dispatch or emit a compile-time diagnostic.
2. **Legacy Dynamic Arrays & Protected Types (`ldUsesDynamicArrays`, `ldUsesProtectedTypes`):**
   Most designs only use fixed-size arrays or `GCHeap` references (`VHeapRef`); compiled backends can reject designs where `ldUsesDynamicArrays` or `ldUsesProtectedTypes` is `True` until heap-backed lowering is added. Small-signal `--ac`, `--dc`, and `--tf` analyses also continue to run exclusively on the VM path.

---

## 5. Verification Checklist for Any New Backend

1. **Unit & Invariant Tests:** Register `<Backend>Test` in [`zeno.cabal`](../zeno.cabal) and [`test/Spec.hs`](../test/Spec.hs), comparing register outputs and assertion counts against the Haskell VM backend (as done by [`test/CTest.hs`](../test/CTest.hs)).
2. **VHDL/VHDL-AMS Integration Suite:** Run `./run_tests.sh` targeting the backend via `ZENO_CMD` (`180` tests in `test/vhdl_suite/`, including `40` AMS tests) and compare pass counts and FST waveforms against the reference Haskell VM.
3. **Ngspice Differential Suite (if AMS supported):** Run `python3 spice/run_comparison.py` verifying `< 0.2%` relative transient error against Ngspice.
4. **System Benchmarks:** Verify SoC system simulations via `./neorv32sim.sh` and `./microwattsim.sh` (`--vhpi`).
