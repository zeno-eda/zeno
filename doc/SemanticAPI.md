# Zeno Semantic Analysis & Type System API Specification

This document provides a comprehensive technical specification of Zeno's semantic analysis engine (exposed via the [`Zeno.Semantic`](../src/Zeno/Semantic.hs) facade), type system, symbol scoping, overload resolution, and the Resolved Abstract Syntax Tree (`RAST`).

The implementation resides under [`src/Zeno/Semantic/`](../src/Zeno/Semantic/):
* [`Zeno.Semantic`](../src/Zeno/Semantic.hs): Public Stage 2 API (`AnalyzedDesign`, `decorateParsedDesign`, `analyzeDecoratedDesign`, `analyzeParsedDesign`, `analyzeMultiLibraryDesign`, `analyzeDesignWithLibraries`, `hasDedicatedLibrary`, `defaultSymbolTable`).
* [`Zeno.Semantic.Decorator`](../src/Zeno/Semantic/Decorator.hs): Assigns unique annotation IDs (`EAnnotated`, `NAnnotated`) across expressions and names.
* [`Zeno.Semantic.Analyzer`](../src/Zeno/Semantic/Analyzer.hs), [`Decl`](../src/Zeno/Semantic/Decl.hs), [`Stmt`](../src/Zeno/Semantic/Stmt.hs), [`Expr`](../src/Zeno/Semantic/Expr.hs), [`NameResolve`](../src/Zeno/Semantic/NameResolve.hs), [`BitStrings`](../src/Zeno/Semantic/BitStrings.hs): Two-phase analysis and statement/expression/declaration validation.
* [`Zeno.Semantic.Types`](../src/Zeno/Semantic/Types.hs) & [`TypeCompatibility`](../src/Zeno/Semantic/TypeCompatibility.hs): Resolved type system (`VType`), scopes, symbol records, and compatibility checks.
* [`Zeno.Semantic.Env`](../src/Zeno/Semantic/Env.hs) & [`SymbolTable`](../src/Zeno/Semantic/SymbolTable.hs): Analysis environment, structured `AnalyzeError`, and hierarchical symbol table.
* [`Zeno.Semantic.OverloadResolver`](../src/Zeno/Semantic/OverloadResolver.hs) & [`Overload`](../src/Zeno/Semantic/Overload.hs): Subprogram and operator overload resolution.
* [`Zeno.Semantic.RAST`](../src/Zeno/Semantic/RAST.hs): Resolved AST structures (`RDesignFile`, `RExpr`, `RSeqStmt`, `RConcStmt`, `RDecl`).
* [`Zeno.Semantic.StdLib`](../src/Zeno/Semantic/StdLib.hs) & `StdLib/*`: Embedded 29-package standard library repository with lazy compilation.

---

## Table of Contents
1. [Semantic Pipeline Architecture](#1-semantic-pipeline-architecture)
2. [VHDL Type System (`VType`)](#2-vhdl-type-system-vtype)
   * [2.1 Scalar & Discrete Types](#21-scalar--discrete-types)
   * [2.2 Composite Types (Arrays & Records)](#22-composite-types-arrays--records)
   * [2.3 Physical Types & Unit Maps](#23-physical-types--unit-maps)
   * [2.4 VHDL-AMS Physical Natures & Terminals](#24-vhdl-ams-physical-natures--terminals)
   * [2.5 Access & Protected Types](#25-access--protected-types)
3. [Scopes & Symbol Resolution](#3-scopes--symbol-resolution)
   * [3.1 The Scope Stack](#31-the-scope-stack)
   * [3.2 Symbol Records (`SymbolInfo`, `SymbolKind`)](#32-symbol-records-symbolinfo-symbolkind)
   * [3.3 Visibility & `use` Clause Resolution](#33-visibility--use-clause-resolution)
4. [Subprogram & Operator Overload Resolution](#4-subprogram--operator-overload-resolution)
5. [The Resolved AST (`RAST`)](#5-the-resolved-ast-rast)
   * [5.1 RExpr & Expression Bindings](#51-rexpr--expression-bindings)
   * [5.2 Resolved Statements & Declarations](#52-resolved-statements--declarations)
   * [5.3 ResolutionMap](#53-resolutionmap)
6. [Pre-Compiled Standard Libraries](#6-pre-compiled-standard-libraries)
7. [Semantic Diagnostics & Error Reporting](#7-semantic-diagnostics--error-reporting)

---

## 1. Semantic Pipeline Architecture

Semantic analysis transforms an untyped AST ([`Zeno.Frontend.AST`](../src/Zeno/Frontend/AST.hs)) into a statically validated, type-annotated Resolved AST ([`Zeno.Semantic.RAST`](../src/Zeno/Semantic/RAST.hs)):

```mermaid
graph TD
    PD["ParsedDesign (Frontend)"] --> Decorate["1. decorateParsedDesign<br/>(Zeno.Semantic.Decorator)"]
    Decorate --> SymShells["Pre-registered Library & Unit Scopes"]
    SymShells --> Analyze["2. analyzeDecoratedDesign<br/>(Zeno.Semantic.Analyzer)"]
    Analyze <--> SymTable["Hierarchical SymbolTable & Scope Stack"]
    Analyze <--> Overload["OverloadResolver & TypeCompatibility"]
    Analyze --> AD["3. AnalyzedDesign<br/>(RDesignFile + ResolutionMap + FileMap)"]
    AD --> Elab["To Stage 3 Elaboration"]
```

### Key Entry Points
```haskell
-- | Two-phase multi-file entry points (Zeno.Semantic):
decorateParsedDesign   :: ParsedDesign -> Either SemanticFileError (SymbolTable, [DecoratedUnit])
analyzeDecoratedDesign :: SymbolTable -> [DecoratedUnit] -> Either SemanticFileError AnalyzedDesign
analyzeParsedDesign    :: ParsedDesign -> SymbolTable -> Either SemanticFileError AnalyzedDesign

-- | Single-file validation entry points (Zeno.Semantic.Analyzer):
analyzeDesignFile        :: DesignFile -> SymbolTable -> Either AnalyzeError SymbolTable
analyzeDesignFileWithMap :: DesignFile -> SymbolTable -> Either AnalyzeError (SymbolTable, ResolutionMap)
```

---

## 2. VHDL Type System (`VType`)

The core semantic type is represented by [`VType`](../src/Zeno/Semantic/Types.hs#L131):

```haskell
data VType
  = VInteger (Maybe VRange) (Maybe Ident)
  | VReal (Maybe VRange) (Maybe Ident)
  | VPhysical (Maybe VRange) Ident [(Ident, Double)] (Maybe Ident)
  | VEnum [EnumLiteral] (Maybe Ident)
  | VArray [VIndexConstraint] VType (Maybe Ident)
  | VRecord [(Ident, VType)] (Maybe Ident)
  | VAccess VType (Maybe Ident)
  | VFile VType (Maybe Ident)
  | VString (Maybe VRange) (Maybe Ident)
  | VInterface (Maybe Ident)
  | VSubprogram [VType] (Maybe VType) (Maybe Ident)
  | VNature (Maybe Ident)
  | VTerminal (Maybe Ident)
  | VQuantity VType (Maybe Ident)
  | VProtected Ident (Maybe Ident)
  | VIncomplete Ident
  | VUndefined
  deriving (Show, Eq, Ord)
```
*(Ranges inside `VType` use resolved expressions: `data VRange = VRangeTo !RExpr !RExpr | VRangeDownto !RExpr !RExpr`.)*

### 2.1 Scalar & Discrete Types
* **Integers (`VInteger`):** 64-bit signed ranges with optional subtype bounds.
* **Enumerations (`VEnum`):** Ordered list of `EnumLiteral`s (characters `'0'`..`'9'` or identifiers). Includes `boolean`, `bit`, `std_ulogic`, and user enums.
* **Reals (`VReal`):** 64-bit IEEE double-precision floating-point numbers.

### 2.2 Composite Types (Arrays & Records)
* **Arrays (`VArray`):**
  * `[VIndexConstraint]`: Supports multidimensional indexing. Index constraints can be constrained ranges (`VIndexDiscrete`), unconstrained (`VIndexUnconstrained`), or unconstrained with known subtype bounds (`VIndexUnconstrainedSubtype`).
  * `elemType`: Homogeneous element type.
* **Records (`VRecord`):** Named list of field types `[(Ident, VType)]`. Supports closely-related records and empty records (VHDL-2019).

### 2.3 Physical Types & Unit Maps
Physical types (`VPhysical`) represent quantities with dimensional units (such as `time`, `voltage`, `current`, `capacitance`):
```vhdl
type time is range -9223372036854775807 to 9223372036854775807
    units
        fs;
        ps = 1000 fs;
        ns = 1000 ps;
        us = 1000 ns;
        ms = 1000 us;
        sec = 1000 ms;
        min = 60 sec;
        hr = 60 min;
    end units;
```
Encoded in `VType` as:
* Primary base unit: `Ident` (e.g. `"fs"`).
* Unit scaling map: `[(Ident, Double)]` storing conversion factors relative to the primary unit.

### 2.4 VHDL-AMS Physical Natures & Terminals
* **`VNature`:** Represents physical energy domains (e.g. `electrical`, `thermal`). Stores conjugate across and through types.
* **`VTerminal`:** Conservative node bound to a nature.
* **`VQuantity`:** Continuous state variable unknown solved by the continuous DAE solver.

### 2.5 Access & Protected Types
* **Access Types (`VAccess`):** Strongly typed pointers to dynamically allocated objects.
* **Protected Types (`VProtected`):** Encapsulated concurrent objects containing private variables, procedures, and functions.

---

## 3. Scopes & Symbol Resolution

**Module:** [`Zeno.Semantic.SymbolTable`](../src/Zeno/Semantic/SymbolTable.hs) & [`Zeno.Semantic.Types`](../src/Zeno/Semantic/Types.hs)

### 3.1 The Scope Stack
Declarations exist in hierarchical lexical regions ([`Scope`](../src/Zeno/Semantic/Types.hs#L187)):
```haskell
data Scope = Scope
  { scSymbols :: !(Map Ident [SymbolInfo]),
    scUsed    :: ![Scope]
  }
```

The symbol table (`SymbolTable`) maintains:
1. `stStack`: Stack of active lexical scopes (`[Scope]`, head is innermost).
2. `stLibraries`: Map from lowercased library identifier to its top-level `Scope` (e.g. `std`, `ieee`, search-path libraries, or `--work` libraries).
3. `stDedicatedLibs`: Set of lowercased library names backed by isolated `stLibraries` scopes rather than aliasing the active `work` root scope.
4. `stStandard`: The `std.standard` built-in scope.
5. `stResolutions`: Accumulated `ResolutionMap` mapping annotated IDs to `(VType, ResolvedBinding)`.
6. `stSubtypes`: Mapping from lowercased subtype name to parent base type name.
7. `stPendingSubprogs`: Forward subprogram declarations awaiting matching bodies.

### 3.2 Symbol Records (`SymbolInfo`, `SymbolKind`)
Every identifier in the symbol table is mapped to one or more `SymbolInfo` records:

```haskell
data SymbolInfo = SymbolInfo
  { symIdent :: !Ident,
    symType  :: !VType,
    symKind  :: !SymbolKind,
    symScope :: Maybe Scope,
    symMode  :: !(Maybe Mode)
  }
```

#### Symbol Kinds (`SymbolKind`)
* `SKObject ObjectClass`: Constants (`ObjConstant`), variables (`ObjVariable`), signals (`ObjSignal`), files (`ObjFile`).
* `SKDeferredConstant`: Deferred constant in package declarations.
* `SKType`: Type or subtype definition.
* `SKSubprogram Designator [FormalSpec] (Maybe VType)`: Overloadable functions, operators, and procedures.
* `SKPackage [FormalSpec]`, `SKEntity [FormalSpec] [FormalSpec]`, `SKComponent [FormalSpec] [FormalSpec]`, `SKLibrary`, `SKGroupTemplate [EntityClass]`: Structural and declarative scopes/templates.
* `SKNature`, `SKTerminal`, `SKQuantity`: VHDL-AMS physical disciplines, conservative terminals, and quantities.
* `SKEnumLiteral`: Overloadable enumeration literals.

### 3.3 Visibility & `use` Clause Resolution
When an identifier is looked up:
1. **Direct Visibility:** Searches `stStack` from top (innermost lexical scope) to bottom (outermost architecture/entity scope).
2. **Potentially Visible (`use` clauses):** Searches scopes in `scUsed`.
3. **Ambiguity Detection:** If two different non-overloadable symbols with identical names become visible via separate `use` clauses, neither is visible without full library qualification (e.g. `work.my_pkg.sig`).

---

## 4. Subprogram & Operator Overload Resolution

**Modules:** [`Zeno.Semantic.OverloadResolver`](../src/Zeno/Semantic/OverloadResolver.hs) & [`Zeno.Semantic.Overload`](../src/Zeno/Semantic/Overload.hs)

VHDL permits extensive overloading of functions, procedures, operators, and enumeration literals (e.g. `+` defined across `integer`, `real`, `signed`, `unsigned`, and `std_logic_vector`).

### Overload Matching Algorithm
When resolving a subprogram call `fn(a, b)`:
1. **Candidate Gathering:** Collects all subprogram symbols matching designator `fn` visible in the current scope.
2. **Parameter Profile Matching:**
   * Maps actual parameters to formal parameters using positional and named associations (`=>`).
   * Evaluates type compatibility for each argument (`isCompatible`).
   * Checks default value eligibility for unmapped formal parameters.
3. **Contextual Return Type Filtering:** For function calls inside expressions, filters candidates by the expected return type (`eeExpectedType`) inferred from the enclosing expression.
4. **Disambiguation:**
   * Exactly 1 candidate matches $\rightarrow$ Successful resolution.
   * 0 candidates match $\rightarrow$ Emits `AnalyzeError` reporting no matching signature.
   * $>1$ candidates match $\rightarrow$ Emits `AnalyzeError` reporting an ambiguous call.

---

## 5. The Resolved AST (`RAST`)

**Module:** [`Zeno.Semantic.RAST`](../src/Zeno/Semantic/RAST.hs)

Zeno's elaboration and lowering passes consume the typed **RAST** directly (`RDesignFile`).

### 5.1 RExpr & Expression Bindings
```haskell
data RExpr = RExpr
  { rExprType    :: !VType,
    rExprBinding :: !ResolvedBinding,
    rExprDesc    :: !RExprDesc
  }
```

#### Expression Bindings (`ResolvedBinding`)
Every expression carries an explicit binding tag:
* `BindNone`: Unbound / literals / anonymous aggregates.
* `BindSymbol SymbolInfo`: Bound directly to a resolved symbol record (variables, signals, ports, terminals, quantities, types, subprograms).
* `BindOverload !Int`: Bound via annotated expression ID into `ResolutionMap`.

### 5.2 Resolved Statements & Declarations
* `RSeqStmtDesc`: `RWaitStmt`, `RAssertStmt`, `RReportStmt`, `RSigAssign`, `RSeqCondAssign`, `RSeqSelectAssign`, `RSeqSelectVarAssign`, `RForceStmt`, `RReleaseStmt`, `RVarAssign`, `RCallStmt`, `RIfStmt`, `RCaseStmt`, `RLoopStmt`, `RNextStmt`, `RExitStmt`, `RReturnStmt`, `RSeqNull`, `RCondAnalyzeSeq`, `RToolDirectiveSeq`, `RBreakStmt`.
* `RConcStmtDesc`: `RProcessStmt`, `RConcSigAssign`, `RCondSigAssign`, `RSelectSigAssign`, `RInstStmt`, `RGenerateStmt`, `RBlockStmt`, `RConcAssertStmt`, `RConcCallStmt`, `RConcNull`, `RCondAnalyzeConc`, `RToolDirectiveConc`, `RConcBreakStmt`, `RSimultaneousStmt`, `RConcLDecl`.
* `RDeclDesc`: `RSigDecl`, `RVarDecl`, `RSharedVarDecl`, `RConstDecl`, `RFileDecl`, `RAliasDecl`, `RAttributeDecl`, `RAttributeSpec`, `RGenericTypeDecl`, `RGenericSubprogDecl`, `RGenericPkgDecl`, `RTypeDecl`, `RIncompleteTypeDecl`, `RSubtypeDecl`, `RSubprogDecl`, `RSubprogBody`, `RCompDecl`, `RNatureDecl`, `RSubnatureDecl`, `RTermDecl`, `RQuantDecl`, `RGroupDecl`, `RGroupTemplateDecl`, `RUseDecl`, `RConfigSpec`, `RDisconnSpec`, `RModeViewDecl`, `RToolDirectiveDecl`.

### 5.3 ResolutionMap
`ResolutionMap = Map Int (VType, ResolvedBinding)` maps decorator-assigned integer IDs (`EAnnotated` / `NAnnotated`) directly to their resolved `VType` and `ResolvedBinding`, allowing instant lookup during `RAST` conversion.

---

## 6. Embedded Standard Libraries

**Modules:** [`Zeno.Semantic.StdLib`](../src/Zeno/Semantic/StdLib.hs) & `Zeno.Semantic.StdLib.*`

Standard VHDL packages (29 total: 4 in `std` and 25 in `ieee`) are embedded as VHDL source strings in `Zeno.Semantic.StdLib.Sources`. `std.standard` is parsed eagerly when initializing `defaultSymbolTable`, while the remaining 28 packages are lazily compiled on demand (`lazyPackageSymbol`):

| Library | Embedded Packages |
| :--- | :--- |
| `std` (4) | `standard`, `textio`, `env`, `reflection` |
| `ieee` Digital & Numeric (18) | `std_logic_1164`, `numeric_std`, `numeric_bit`, `numeric_std_unsigned`, `numeric_bit_unsigned`, `std_logic_arith`, `std_logic_unsigned`, `std_logic_signed`, `std_logic_misc`, `std_logic_textio`, `numeric_std_textio`, `fixed_float_types`, `fixed_generic_pkg`, `float_generic_pkg`, `fixed_pkg`, `float_pkg`, `math_real`, `math_complex` |
| `ieee` VHDL-AMS & Constants (7) | `electrical_systems`, `mechanical_systems`, `energy_systems`, `thermal_systems`, `fluidic_systems`, `radiant_systems`, `fundamental_constants` |

---

## 7. Semantic Diagnostics & Error Reporting

**Module:** [`Zeno.Semantic.Env`](../src/Zeno/Semantic/Env.hs)

Semantic failures produce structured `AnalyzeError` records:
```haskell
data AnalyzeError = AnalyzeError
  { errSpan    :: !(Maybe SrcSpan),
    errMessage :: String
  }
```

The analyzer attaches `SrcSpan` coordinates to errors (`errSpan`) alongside diagnostic descriptions (`errMessage`), which `app/Main.hs` renders with source-line caret formatting (`formatErrorWithCaret`).
