# Zeno Intermediate Representation (IR) & ISA Specification

This document provides a formal, comprehensive specification of Zeno's register-based Intermediate Representation (IR) and Virtual Machine Instruction Set Architecture (ISA). It covers memory layouts, value representations, instruction semantics, native intrinsics, and continuation-passing compilation.

The source definitions reside primarily in [`src/Zeno/Elaboration/IR/Core.hs`](../src/Zeno/Elaboration/IR/Core.hs) (re-exported via [`Zeno.Elaboration.IR`](../src/Zeno/Elaboration/IR.hs)), [`src/Zeno/Lowering/Design.hs`](../src/Zeno/Lowering/Design.hs), and [`src/Zeno/Execution/Types.hs`](../src/Zeno/Execution/Types.hs).

---

## Table of Contents
1. [Memory Architecture & Operand Addressing](#1-memory-architecture--operand-addressing)
2. [Runtime Value Representation (`Value`)](#2-runtime-value-representation-value)
3. [IEEE 1164 9-State Logic Representation](#3-ieee-1164-9-state-logic-representation)
4. [Instruction Set Reference (`Instr`)](#4-instruction-set-reference-instr)
   * [4.1 Arithmetic, Logic & Relational (`BinOp`, `UnOp`)](#41-arithmetic-logic--relational)
   * [4.2 Data Movement & Constants (`LoadConst`, `Move`)](#42-data-movement--constants)
   * [4.3 Signal Scheduling & Resolution](#43-signal-scheduling--resolution)
   * [4.4 Array, Composite & Conversion Operations](#44-array-composite--conversion-operations)
   * [4.5 Record & Garbage-Collected Heap Operations](#45-record--garbage-collected-heap-operations)
   * [4.6 Unboxed Vector & Vector-Array Lowered Instructions](#46-unboxed-vector--vector-array-lowered-instructions)
   * [4.7 Continuous-Time & VHDL-AMS Equations](#47-continuous-time--vhdl-ams-equations)
   * [4.8 Signal Attributes](#48-signal-attributes)
   * [4.9 Control Flow, SSA/CFG & Subprograms](#49-control-flow-ssacfg--subprograms)
   * [4.10 Process Suspension & Side Effects](#410-process-suspension--side-effects)
5. [Native Intrinsics & Call Targets](#5-native-intrinsics--call-targets)
6. [Compilation to Unboxed Fast Steps (`StepCompiler`)](#6-compilation-to-unboxed-fast-steps-stepcompiler)

---

## 1. Memory Architecture & Operand Addressing

Zeno executes on an unboxed, partitioned linear memory pool called [`MemoryPool`](../src/Zeno/Execution/Types.hs). 

### 100% Zero-Based MemoryPool
The physical `MemoryPool` is allocated strictly with 0-based bounds (`newMemoryPool (0, totalMem)`). **There are no negative indices in the physical memory pool.**

By enforcing strictly non-negative physical addresses, Zeno enables unconditional `unsafeReadArray` and `unsafeWriteArray` across all inner execution loops, completely bypassing array bounds-checking overhead:

```mermaid
graph LR
    subgraph Zero-Based Linear MemoryPool Space (bounds: 0 .. totalMem)
        G["0 .. 99,999<br/>Global Memory Space<br/>(Signals, Quantities, Constants, Top Ports)"]
        D["100,000 .. +inf<br/>Process Dynamic Execution Memory<br/>(Local Working Registers & Subprogram Frames)"]
    end
```

### Operand Address Partitions

1. **Global Architectural Space (`0 <= idx < 100,000`):**
   * Pre-allocated during hierarchical elaboration and SSA register packing ([`Zeno.Optimization.Allocator`](../src/Zeno/Optimization/Allocator.hs)).
   * Dedicated to architecture signals, continuous quantities, entity ports, package constants, and shared variables.
   * In disassembly (`--dasm`), global memory locations are displayed with the prefix `sig` (e.g. `sig5`, `sig102`).

2. **Process-Local Execution Space (`idx >= 100,000`):**
   * Flat working registers and process-local variables allocated per process.
   * Each process has a designated base offset (`procNextDynMem`) to guarantee process isolation.
   * Once subprograms are inlined by the SSA optimization pipeline, all local variables and scratch registers reside directly in this flat positive range, executing via direct `unsafeReadArray` / `unsafeWriteArray`.

3. **Subprogram Relative Offsets (Compile-Time / Template Only):**
   * Inside un-inlined subprogram templates, formal parameters and local variables are assigned relative negative offsets (`-1, -2, \dots`).
   * **These negative numbers are never used to index into `MemoryPool`.**
   * When an un-inlined subprogram is called at runtime, the VM instantiates a stack frame base `procFrameBase >= 100,000`, resolving the relative offset to a strictly positive physical address:
     $$\text{physIdx} = \text{procFrameBase} + |\text{idx}| - 1 \ge 100,000$$
   * In disassembly, stack registers are displayed with the prefix `r` (e.g. `r1`, `r9`).

### Parallel Unboxed Storage Arrays
To achieve high throughput with zero heap allocation, `MemoryPool` maintains parallel unboxed arrays indexed by `MemIndex >= 0`, a garbage-collected heap (`mpHeap :: !GCHeap`), and packed 64-bit word pools (`VecLayout`, `mpVecWords`, `mpNextVecWords`, `mpLastVecWords`, `mpVecWidth`, `mpVecKind`, `mpVecWordOff`, `mpVecWordCnt`, etc.) for unboxed bit/logic vectors and vector arrays:
* `mpInts :: !(IOUArray MemIndex Int)` — Stores integers, booleans (0/1), bit scalars, enumeration tags, and time values.
* `mpReals :: !(IOUArray MemIndex Double)` — Stores real numbers and continuous quantity values.
* `mpCompos :: !(IOArray MemIndex Value)` — Stores composite values (boxed arrays, records, strings, mirrors, dynamic vectors).
* `mpTags :: !(IOUArray MemIndex Word8)` — Stores value type classification tags (including `TagVecBit`, `TagVecLogic`, `TagVecArrayBit`, `TagVecArrayLogic`, `TagMirror`, `TagHeapRef`) for fast runtime dispatch.
* `mpNextVals`, `mpNextInts`, `mpNextTags`, `mpHasPending` — Fast next-delta cycle update buffers.

---

## 2. Runtime Value Representation (`Value`)

Scalar and composite values are represented by the [`Value`](../src/Zeno/Elaboration/IR/Core.hs#L1819) algebraic data type:

```haskell
data Value
  = VInt !Int                              -- ^ Integer value
  | VBool !Bool                            -- ^ Boolean value
  | VReal !Double                          -- ^ Real (floating-point) value
  | VEnum !Int                             -- ^ Enumeration value
  | VBit !Word8                            -- ^ 2-state Bit value (0 or 1)
  | VLogic !Logic9                         -- ^ 9-state IEEE 1164 Logic value
  | VTime !Time                            -- ^ Physical time value (femtoseconds)
  | VString !Text                          -- ^ String value
  | VArray ![Value]                        -- ^ Array value
  | VRecordVal !(IM.IntMap Value)          -- ^ Record value (0-based field ordinal map)
  | VMirrorVal !(Map.Map Text Value)       -- ^ Reflection mirror or named static metadata record
  | VHeapRef !HeapRef                      -- ^ Garbage-collected heap reference (0 denotes null)
  | VFile !Int                             -- ^ File descriptor handle
  | VProtectedVal !(Map.Map Text MemIndex) -- ^ Protected type internal state
  | VNull                                  -- ^ Null value
  | VBitVector !BS.ByteString              -- ^ Packed 2-state bit vector (0 or 1)
  | VLogicVector !BS.ByteString            -- ^ Packed 9-state logic vector
  deriving (Show, Eq, Ord)
```

### Packed Vector Optimization
Logic vectors (`std_logic_vector`, `unsigned`, `signed`) and bit vectors (`bit_vector`) are packed into contiguous `ByteString`s (`VLogicVector` and `VBitVector`). Each byte directly encodes the `Word8` representation of the element, enabling vector slice operations, bitwise transformations, and FastLZ waveform dumps with $O(1)$ allocation overhead.

---

## 3. IEEE 1164 9-State Logic Representation

Zeno encodes IEEE 1164 standard logic directly as an enumeration and corresponding `Word8` value:

```haskell
data Logic9
  = L_U   -- 0: Uninitialized ('U')
  | L_X   -- 1: Forcing Unknown ('X')
  | L_0   -- 2: Forcing 0 ('0')
  | L_1   -- 3: Forcing 1 ('1')
  | L_Z   -- 4: High Impedance ('Z')
  | L_W   -- 5: Weak Unknown ('W')
  | L_L   -- 6: Weak 0 ('L')
  | L_H   -- 7: Weak 1 ('H')
  | L_DC  -- 8: Don't Care ('-')
  deriving (Eq, Ord, Enum, Bounded, Show)
```

### Inlined Bitwise Logic Table
For 2-state logic (`'0'` and `'1'`), Zeno evaluates `and`, `or`, and `xor` in a single CPU cycle via bitwise arithmetic:
```haskell
andLogicWord8 !w1 !w2
  | (w1 .&. 0xFE) == 2 && (w2 .&. 0xFE) == 2 = 2 .|. (w1 .&. w2 .&. 1)
  | otherwise = fromIntegral (andEnumVal (fromIntegral w1) (fromIntegral w2))
```
When values deviate from 2-state into weak or high-impedance states (`'Z'`, `'W'`, `'L'`, `'H'`), Zeno falls back to full 9x9 table lookups.

---

## 4. Instruction Set Reference (`Instr`)

Instructions are 3-address or 2-address operations operating exclusively on `MemIndex` registers:

```haskell
data Instr = ...
```

### 4.1 Arithmetic, Logic & Relational

| Instruction | Signature | Operational Semantics |
| :--- | :--- | :--- |
| `BinOp op src1 src2 dest` | `BinOpKind -> MemIndex -> MemIndex -> MemIndex` | Evaluates binary operator over `src1` and `src2`, storing the result in `dest`. |
| `UnOp op src dest` | `UnOpKind -> MemIndex -> MemIndex` | Evaluates unary operator over `src`, storing the result in `dest`. |
| `EnumToInt src dest` | `MemIndex -> MemIndex` | Converts an enumeration position into a scalar integer. |
| `IntToEnum src dest` | `MemIndex -> MemIndex` | Casts a scalar integer position to an enumeration tag. |

#### Supported Binary Operators (`BinOpKind`)
In addition to generic/untyped variants (lowered by `specializeOps`), Zeno emits type-specialized opcodes:
* **Untyped:** `OpAdd`, `OpSub`, `OpMul`, `OpDiv`, `OpMod`, `OpRem`, `OpPow`, `OpConcat`, `OpSll`, `OpSrl`, `OpSla`, `OpSra`, `OpRol`, `OpRor`, `OpAnd`, `OpOr`, `OpXor`, `OpEq`, `OpNeq`, `OpLt`, `OpLte`, `OpGt`, `OpGte`, `OpMatchEq`, `OpMatchNeq`, `OpMatchLt`, `OpMatchLte`, `OpMatchGt`, `OpMatchGte`.
* **Typed Arithmetic:** `OpAdd{Int,Real,Time}`, `OpSub{Int,Real,Time}`, `OpMul{Int,Real,TimeInt,IntTime,TimeReal,RealTime}`, `OpDiv{Int,Real,TimeInt,Time,TimeReal}`, `OpMod{Int,Real}`, `OpRemInt`, `OpPow{Int,Real,RealInt}`.
* **Typed Bitwise, Logic & Shift:** `OpAnd{Bool,Bit,Logic,BitVec,LogicVec}`, `OpOr{Bool,Bit,Logic,BitVec,LogicVec}`, `OpXor{Bool,Bit,Logic,BitVec,LogicVec}`, `{OpSll,OpSrl,OpSla,OpSra,OpRol,OpRor}{LogicVec,BitVec}`.
* **Typed Relational, Matching & Concat:** `{OpEq,OpNeq}{Int,Real,Time,Bit,Logic,BitVec,LogicVec,String,Bool}`, `{OpLt,OpLte,OpGt,OpGte}{Int,Real,Time,Bit,Logic,BitVec,LogicVec,String}`, `OpMatch{Eq,Neq}{Logic,Bit,BitVec,LogicVec}`, `OpMatch{Lt,Lte,Gt,Gte}{Logic,LogicVec}`, `OpConcat{String,LogicVec,BitVec}`.

#### Supported Unary Operators (`UnOpKind`)
* `OpNeg` / `OpNegInt` / `OpNegReal` / `OpNegTime` (arithmetic negation), `OpAbs` / `OpAbsInt` / `OpAbsReal` / `OpAbsTime` (absolute value)
* `OpNot` / `OpNotBool` / `OpNotBit` / `OpNotLogic` / `OpNotBitVec` / `OpNotLogicVec` (logical/bitwise negation)
* `OpCondition` / `OpConditionLogic` / `OpConditionBit` (VHDL-2019 implicit condition reduction: `??`)
* Reduction Operators: `OpReduceAnd`, `OpReduceOr`, `OpReduceXor` (and `*BitVec` / `*LogicVec` specialized forms)

---

### 4.2 Data Movement & Constants

| Instruction | Description |
| :--- | :--- |
| `LoadConst val dest` | Loads literal `val` directly into register `dest`. |
| `Move src dest` | Copies the scalar or composite value from `src` to `dest`. |
| `CopyMem src dest count` | Block-copies `count` sequential memory registers starting at `src` into `dest`. |

---

### 4.3 Signal Scheduling & Resolution

| Instruction | Description |
| :--- | :--- |
| `ScheduleAssign src target delay` | Posts a projected transaction to update `target` with the value of `src` after `delay` femtoseconds. If `delay == 0`, schedules for the next delta cycle $(T, \delta + 1)$. |
| `ScheduleArrayAssign src arrIdx target delay` | Posts an update to a specific array element `target(arrIdx)`. |
| `ScheduleSliceAssign src sIdx eIdx bIdx isArrayDownto isSliceDownto target delay` | Posts an update targeting an array sub-slice. |
| `ScheduleArraySliceAssign src arrIdx sIdx eIdx bIdx isArrayDownto isSliceDownto target delay` | Posts an update to a sub-slice inside an array element. |
| `Resolve kind [drivers] dest` | Evaluates multi-driver resolution (`ResolveKind`) across `[drivers]` and writes the resolved value to `dest`. |

---

### 4.4 Array, Composite & Conversion Operations

| Instruction | Description |
| :--- | :--- |
| `LoadArray arr idx base isDown dest` | Reads element at index `idx` from array `arr` with base offset `base` and direction `isDown` (`downto` vs `to`), writing to `dest`. |
| `StoreArray arr idx base isDown src` | Writes value `src` into array `arr` at element position `idx`. |
| `LoadArrayAttr arr attr isDown dest` | Reads dynamic array attribute (`ArrayAttrKind`) into `dest`. |
| `LoadSlice arr s e b isDown isSliceDown dest` | Extracts sub-array slice `arr(s to/downto e)` into `dest`. |
| `StoreSlice arr s e b isDown isSliceDown src` | Replaces slice in `arr` with elements from `src`. |
| `ConstructArray [srcs] dest` | Bundles individual registers `[srcs]` into a unified `VArray` or packed vector in `dest`. |
| `InitArray arr size defaultVal` | Initializes `size` elements of array `arr` to `defaultVal`. |
| `InitArrayDynamic arr sizeReg elemReg` | Allocates/initializes a dynamic-length array of `sizeReg` elements seeded from `elemReg`. |
| `Image fmt src dest` / `Value fmt src dest` / `Cast kind src dest` | Formats scalar values to strings (`'image`), parses strings (`'value`), or converts scalar representations (`CastKind`). |

---

### 4.5 Record & Garbage-Collected Heap Operations

| Instruction | Description |
| :--- | :--- |
| `LoadRecordField rec fieldOrd dest` | Reads 0-based ordinal field `fieldOrd` from `VRecordVal` `rec` into `dest`. |
| `StoreRecordField rec fieldOrd src` | Writes `src` into 0-based ordinal field `fieldOrd` of `VRecordVal` `rec`. |
| `AllocGC initSrc slotCount destHref` | Allocates a `GCHeap` object of `slotCount` words initialized from `initSrc` and returns `VHeapRef` in `destHref`. |
| `LoadGCElem href offset dest` | Reads element at `offset` from GC heap object `href` into `dest`. |
| `StoreGCElem href offset src` | Writes `src` into GC heap object `href` at element `offset`. |
| `LoadGCField href fieldOffset dest` | Reads record field at `fieldOffset` from GC heap object `href` into `dest`. |
| `StoreGCField href fieldOffset src` | Writes `src` into GC heap object `href` at field `fieldOffset`. |
| `FreeGC href` | Frees GC heap reference `href` (`deallocate`). |

---

### 4.6 Unboxed Vector & Vector-Array Lowered Instructions
Produced by `Zeno.Lowering.Vector` for packed `Word64` pools (`VecRepKind` = `VecBit` | `VecLogic`, `VecSliceBounds`, `VecElemIndex`):
* **Packed Vectors:** `LoadConstVec`, `MoveVec`, `ScheduleAssignVec`, `ScheduleSliceAssignVec`, `ScheduleVecElem`, `VecBinOp`, `VecUnOp`, `VecLoadElem`, `VecStoreElem`, `VecLoadSlice`, `VecReduceSlice`, `VecStoreSlice`, `VecArith`, `ResolveVec`, `LoadLastValueVec`, `LoadDrivingValueVec`, `VecSplatElem`, `BoxVec`, `UnboxVec`.
* **Packed Vector Arrays:** `LoadConstVecArray`, `InitVecArrayConst`, `InitVecArraySplat`, `ConstructVecArray`, `MoveVecArray`, `ScheduleAssignVecArray`, `ScheduleVecArrayElem`, `ScheduleVecArraySlice`, `LoadVecArrayElem`, `StoreVecArrayElem`, `LoadLastValueVecArray`, `LoadDrivingValueVecArray`.

---

### 4.7 Continuous-Time & VHDL-AMS Equations

These instructions form the compiled residual evaluation continuations for the continuous DAE solver ([`Zeno.Execution.AMS`](../src/Zeno/Execution/AMS.hs)):

| Instruction | Description |
| :--- | :--- |
| `Equ lhs rhs dest` | Computes algebraic residual $F = \text{lhs} - \text{rhs}$ and stores in `dest`. |
| `Above qty threshold dest` | Threshold crossing comparator: sets `dest` to `True` if `qty > threshold`, monitoring for zero-crossings. |
| `Dot qty dest` | Reads or allocates the continuous first-order time derivative $\dot{x}$ of quantity `qty`. |
| `Integ qty dest` | Reads the continuous time integral $\int x\,dt$ of quantity `qty`. |
| `Delayed qty time dest` | Reads historical ring buffer of `qty` delayed by `time`, linearly interpolating between samples. |
| `Tolerance qty dest` | Reads quantity tolerance metadata / annotation into `dest`. |
| `Slew qty maxSlew dest` | Evaluates dynamic slew-rate limit on quantity `qty`. |
| `Laplace qty params dest` | Evaluates Laplace transfer function filter (`'ltf`). |
| `ZTransform qty params dest` | Evaluates sampled Z-transform filter (`'ztf`). |

---

### 4.8 Signal Attributes

| Instruction | Description |
| :--- | :--- |
| `LoadEvent sig dest` | Sets `dest` to `True` if `sig` transitioned during the current delta cycle (`'event`). |
| `LoadActive sig dest` | Sets `dest` to `True` if a transaction was posted to `sig` in current cycle (`'active`). |
| `LoadTransaction sig dest` | Reads the toggling `'transaction` signal counter/bit on `sig`. |
| `LoadLastValue sig dest` | Reads previous value of `sig` before the most recent event (`'last_value`). |
| `LoadLastEvent sig dest` | Reads elapsed simulation time since the last event on `sig` (`'last_event`). |
| `LoadLastActive sig dest` | Reads elapsed simulation time since `sig` was last active (`'last_active`). |
| `LoadDriving sig dest` | Checks if current process is driving signal `sig` (`'driving`). |
| `LoadDrivingValue sig dest` | Reads value currently driven onto `sig` by this process (`'driving_value`). |
| `LoadQuiet sig time dest` | Evaluates `'quiet(time)` boolean attribute. |
| `LoadStable sig time dest` | Evaluates `'stable(time)` boolean attribute. |

---

### 4.9 Control Flow, SSA/CFG & Subprograms

| Instruction | Description |
| :--- | :--- |
| `Jump offset` | Relative unconditional jump by `offset` instructions ($PC \leftarrow PC + \text{offset}$). |
| `JumpIf cond offset` | Branch to $PC + \text{offset}$ if register `cond` evaluates to `True`. |
| `JumpIfNot cond offset` | Branch to $PC + \text{offset}$ if register `cond` evaluates to `False`. |
| `Phi dest [(blockId, src)]` | SSA $\phi$-node selecting incoming value from predecessor block (eliminated by `destructSSA`). |
| `JumpBlock blockId` / `JumpIfBlock cond t f` / `JumpIfBlockOnly cond t` / `JumpIfNotBlock cond f` | Explicit block-ID jumps used during CFG/SSA passes before linearization. |
| `LoopNext label` / `LoopExit label` | Pre-lowered VHDL `next`/`exit` control-flow pseudo-instructions. |
| `Call target [actuals] dest` | Invokes subprogram `target` passing arguments `[actuals]`, placing return value in `dest`. |
| `Return` | Returns from current subprogram to caller. |
| `Halt` | Halts execution of the current process for the current delta cycle. |
| `Stop` | Terminates simulation immediately (equivalent to `std.env.stop`). |

*(Scalar enum conversions `EnumToInt src dest` and `IntToEnum src dest` also map between enumeration ordinals and integers.)*

---

### 4.10 Process Suspension & Side Effects

| Instruction | Description |
| :--- | :--- |
| `Wait [sens] (Maybe Time)` | Suspends process execution. Wakes up when an event occurs on any signal in `sens`, or after timeout `Time`. |
| `Assert cond msg severity` | Halts simulation or prints diagnostic (filtered by `--log-level`) if boolean register `cond` is `False`. `msg` is either static `Text` or dynamic string register. |
| `Report msg severity` | Prints informational/warning report string (filtered by `--log-level`). |
| `Break [sens] [(qty, val)] cond` | Re-initializes analog quiescent operating point when `cond` (or unconditional) fires, optionally overriding quantities `qty` with `val`. |

---

## 5. Native Intrinsics & Call Targets

Subprogram calls in Zeno are represented by [`CallTarget`](../src/Zeno/Elaboration/IR/Core.hs#L825):
```haskell
data Intrinsic
  = IntrinNow
  | IntrinMath1 !MathOp1
  | IntrinMath2 !MathOp2
  | IntrinUniform
  | IntrinTextio !TextioOp
  | IntrinEnv !EnvOp
  | IntrinReflection !ReflectionOp
  | IntrinFixedPkg !FixedOp
  | IntrinVectorPkg !VectorOp
  | IntrinMinMax !MinMaxOp
  | IntrinForeign !ForeignCallSpec
  deriving (Eq, Ord, Show)

data CallTarget
  = UserSubprog !SubprogId !Text
  | NativeIntrinsic !Intrinsic
  deriving (Show, Eq, Ord)
```

Instead of interpreting standard library procedures in bytecode, Zeno compiles them directly into high-speed native intrinsics (or links C targets for `IntrinForeign` under `--backend c`):

```mermaid
graph TD
    Call["Call Target"] --> User["UserSubprog (User Subprogram Frame)"]
    Call --> Native["NativeIntrinsic"]
    Native --> Math["IntrinNow / IntrinMath1 / IntrinMath2 / IntrinUniform / IntrinMinMax"]
    Native --> TextIO["IntrinTextio (File I/O Primitives)"]
    Native --> Env["IntrinEnv (Stop, Finish, Epoch, CallPath)"]
    Native --> Vec["IntrinVectorPkg (Unboxed Vector Conversions & Math)"]
    Native --> Fix["IntrinFixedPkg (Fixed-Point Arithmetic & Formatting)"]
    Native --> Refl["IntrinReflection (VHDL-2019 Introspection)"]
    Native --> Foreign["IntrinForeign (VHPIDIRECT C FFI on C99 Backend)"]
```

### Intrinsic Categories
1. **Math, Time & Random (`IntrinMath1`, `IntrinMath2`, `IntrinNow`, `IntrinUniform`, `IntrinMinMax`):** Direct evaluation of `sin`, `cos`, `tan`, `exp`, `log`, `sqrt`, `ceil`, `floor`, `atan2`, simulation `now`, PRNG `uniform`, and `minimum`/`maximum`.
2. **Standard TextIO (`IntrinTextio`):** Native stream reads and writes (`readline`, `writeline`, `read`, `write`, `hread`, `hwrite`, `file_open`, `file_close`, etc.).
3. **Environment & Assertions (`IntrinEnv`):** `std.env` primitives (`stop`, `finish`, `resolution_limit`, `getenv`, call-path introspection, and assertion counters).
4. **Numeric Vector (`IntrinVectorPkg`):** Fast vector-to-integer, signed/unsigned arithmetic, and vector comparisons executing directly on packed vectors.
5. **Fixed Point (`IntrinFixedPkg`):** Bit-accurate fixed-point additions, multiplications, and resizes (`to_ufixed`, `to_sfixed`, `add_carry`, `mac`).
6. **Reflection (`IntrinReflection`):** VHDL-2019 introspection APIs (`VALUE_MIRROR`, `'reflect`).
7. **Foreign C Interface (`IntrinForeign`):** `VHPIDIRECT` C FFI (`ForeignCallSpec`), linked via `--vhpi <file>` in the C99 backend.

---

## 6. Compilation to Unboxed Fast Steps (`StepCompiler`)

To avoid monadic interpreter overhead in inner simulation loops, Zeno's VM execution engine compiles pure instruction sequences into continuation-passing unboxed step closures (`Zeno.Execution.Types`):

```haskell
newtype Step = Step { runStep :: MemoryPool -> SimState -> Process -> IO SimState }

newtype CombStep = CombStep { runCombStep :: MemoryPool -> IO () }
```

When a process is executed:
* Sequential arithmetic, moves, and logic instructions execute as direct in-place array writes to `mpInts`, `mpReals`, and `mpVecWords`.
* No Haskell heap memory or state monads are allocated during normal combinational evaluation (`CombStep`).
* The instruction stream only falls back to the full monadic interpreter (`SimM`) when handling process suspension (`TermWait`), dynamic GC allocation, or mixed-signal `Break` events.
