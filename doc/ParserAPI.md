# Zeno Frontend & Parser API Specification

This document provides a comprehensive technical specification of the Zeno frontend compiler pipeline (`src/Zeno/Frontend/`, exposed via [`Zeno.Frontend`](../src/Zeno/Frontend.hs)). Designed for fast parsing of standard VHDL-2019 and VHDL-AMS (IEEE 1076.1-2017) source code, the pipeline is written in pure Haskell with zero external parser generator or runtime dependencies, ensuring compatibility with both GHC and MicroHs.

---

## Architecture Overview

```mermaid
graph LR
    Src["VHDL Source (Text)"] --> Lexer["Zeno.Frontend.Lexer"]
    Lexer --> Tokens["[LocatedToken]"]
    Tokens --> Parser["Zeno.Frontend.Parser<br/>(peek Dispatch + Precedence)"]
    Parser --> AST["Zeno.Frontend.AST (DesignFile)"]
    AST --> Facade["Zeno.Frontend (ParsedDesign)"]
    AST --> Pretty["Zeno.Frontend.Pretty<br/>(Formatted Text & ANSI)"]
```

The frontend operates in two distinct phases behind the `Zeno.Frontend` Stage 1 facade (`parseSourceFile`, `parseSourceFiles`, `assembleParsedDesign`, `parseVHDLText`):
1. **Lexical Analysis (`Zeno.Frontend.Lexer`):** Scans a raw `Data.Text` buffer into an array of located tokens (`LocatedToken`). Normalizes case-insensitive keywords and identifiers, resolves based integers and bit-string literals, strips comments (`--` and `/* ... */`), and tracks exact line and column source spans (`SrcSpan`).
2. **Syntactic Parsing (`Zeno.Frontend.Parser`):** A fail-fast recursive-descent parser powered by custom parser combinators (`Zeno.Frontend.Combinators`). It uses operator precedence climbing for binary/unary expressions and explicit multi-token lookahead (`peek`) rather than broad backtracking (`try`) or multi-error recovery.

---

## 1. Lexical Tokens (`Zeno.Frontend.Token`)

The token vocabulary encapsulates all language features across VHDL-1987 through VHDL-2019, including VHDL-AMS extensions.

### Token Types

```haskell
module Zeno.Frontend.Token
  ( Token (..),
    LocatedToken (..),
  )
where

import Data.Text (Text)
import Zeno.Frontend.AST (SrcSpan)

-- | The distinct token categories in VHDL
data Token
  = -- | Identifiers (e.g. "clk", "\extended ident\")
    TIdent !Text
  | -- | Reserved keywords (normalized to lowercase, e.g. "entity", "terminal")
    TKeyword !Text
  | -- | Operators and punctuation (e.g. "<=", "=>", ":=", ";", "??", "==")
    TSymbol !Text
  | -- | String literals (preserving exact case and escapes)
    TString !Text
  | -- | Character literals (e.g. '0', '1', 'Z')
    TChar !Char
  | -- | Bit string literals: (Optional Length, Optional Sign, Raw String)
    -- e.g. 8x"FF" -> TBitString (Just 8) (Just 'x') "FF"
    TBitString !(Maybe Integer) !(Maybe Char) !Text
  | -- | Integer literals: (Value, Optional Base)
    -- e.g. 16#FF# -> TInt 255 (Just 16)
    TInt !Integer !(Maybe Int)
  | -- | Floating-point literals: (Value, Optional Base)
    -- e.g. 3.14159 -> TFloat 3.14159 Nothing
    TFloat !Double !(Maybe Int)
  | -- | VHDL-2019 Tool/Preprocessor Directives (e.g. "`warning", "`if")
    TDirective !Text
  | -- | End of file marker
    TEOF
  deriving (Show, Eq)

-- | A Token paired with its exact location in the source code
data LocatedToken = LToken !SrcSpan !Token
  deriving (Show, Eq)
```

All token constructors feature strict fields (`!`) to guarantee unboxed evaluation and prevent space leaks during long lexical passes.

---

## 2. Lexical Analyzer (`Zeno.Frontend.Lexer`)

The lexer converts `Data.Text` source code into `[LocatedToken]` without relying on regular expressions or heavy third-party parsing libraries.

### Key API

```haskell
module Zeno.Frontend.Lexer
  ( LexError (..),
    tokenize,
  )
where

-- | Represents a lexical scanning failure with source coordinates
data LexError = LexError
  { leLine :: !Int,    -- ^ 1-based line number
    leCol  :: !Int,    -- ^ 1-based column number
    leMsg  :: !Text    -- ^ Descriptive error diagnosis
  } deriving (Show, Eq)

-- | Tokenize a complete VHDL source file
tokenize :: Text -> Either LexError [LocatedToken]
```

### Lexer Features
* **MicroHs Compatibility:** Implements custom character classification and string slicing routines instead of GHC-specialized regex libraries.
* **Block & Inline Comments:** Supports single-line comments (`-- ...`) and VHDL-2008 nested block comments (`/* ... */`).
* **VHDL-2008 Bit Strings:** Handles signed, unsigned, and length-specified hexadecimal, octal, and binary literals (e.g. `12sb"0011_1100_0101"`).
* **Extended Identifiers:** Safely escapes and parses backslash identifiers (e.g. `\data bus 1\`), preserving internal whitespace and symbols.
* **Pre-processor Directives:** `lexDirective` captures both backtick (`` `protect ``, `` `if ``) and `#`-prefixed directives (`TDirective`).

---

## 3. Parser Combinators (`Zeno.Frontend.Combinators`)

A pure functional parser combinator library built specifically for the Zeno grammar pipeline.

### Core Types

```haskell
module Zeno.Frontend.Combinators
  ( ParseError (..),
    Parser (..),
    deepestError,
    try,
    spanFromTokens,
    mergeErrors,
    eof,
    peek,
    anyToken,
    matchToken,
    identifier,
    keyword,
    keywordOrIdent,
    failParser,
    symbol,
    directive,
    withSpan,
    located,
    (<?>),
  )
where

import Data.Text (Text)
import Zeno.Frontend.AST (Located (..), SrcLoc (..), SrcSpan (..))
import Zeno.Frontend.Token (LocatedToken (..), Token (..))

-- | Represents a parsing failure
data ParseError = ParseError
  { peSpan     :: !SrcSpan,  -- ^ Location of failure
    peExpected :: [Text],    -- ^ Expected tokens/constructs
    peFound    :: Text       -- ^ Actual token encountered
  } deriving (Show, Eq)

-- | The core parser type
newtype Parser a = Parser
  { runParser :: [LocatedToken] -> Either ParseError (a, [LocatedToken])
  }
```

### Combinator Semantics
* **Deepest-Error Tracking:** When alternate parse branches fail, `Combinators` tracks the furthest token consumed (`deepestError`). This produces human-readable compiler errors with precise source spans rather than superficial backtracking messages.
* **Predictive `Alternative` & Lookahead Dispatch (`peek`):** The `<|>` operator is non-backtracking by default (only trying the second branch if the first consumed zero tokens). Rather than wrapping ambiguous productions in speculative `try`, the parser inspects upcoming tokens explicitly with `peek` (`peek` + `tokenAt`) for LL(k) disambiguation (`try` remains exported only for isolated local ambiguities such as `parseQualSuffix`).
* **Source Annotation (`located` / `withSpan`):** Automatically wraps parsed nodes in `Located a`, attaching exact start and end `SrcSpan` coordinates to the AST.

---

## 4. Abstract Syntax Tree (`Zeno.Frontend.AST`)

The Abstract Syntax Tree captures the full syntactic structure of VHDL-2019 and VHDL-AMS.

### Key Types

* **Source Spans:**
  ```haskell
  data SrcLoc = SrcLoc !Int !Int  -- Line, Column
  data SrcSpan = SrcSpan !SrcLoc !SrcLoc
  data Located a = L !SrcSpan a
  ```
* **Design Hierarchy:**
  ```haskell
  newtype DesignFile = DesignFile [Located DesignUnit]

  data DesignUnit
    = EntityDecl Ident [Located InterfaceDecl] [Located InterfaceDecl] [Located Decl] [Located ConcurrentStmt]
    | ArchBody Ident Ident [Located Decl] [Located ConcurrentStmt]
    | PackageDecl Ident (Maybe [Located InterfaceDecl]) [Located Decl]
    | PackageBody Ident [Located Decl]
    | PackageInst Ident Name [AssocElem]
    | ContextDecl Ident [Located ContextItem]
    | ConfigurationDecl Ident Name [Located Decl] [Located ConfigItem]
    | CtxItem (Located ContextItem)
    | LDecl (Located Decl)
  ```
* **Declarations & Annotation Nodes:**
  Includes signals, variables, shared variables, constants, terminals, quantities, natures, subnatures, types, subtypes, files, components, attributes, aliases, groups, and mode views, plus decorator annotation wrappers (`EAnnotated`, `NAnnotated`) used by semantic analysis.
* **Sequential Statements (`SeqStmt`):**
  Signal/variable/conditional/selected assignments (`<=`, `:=`), `force`/`release`, `if`, `case`/`case?`, `loop`, `wait`, `assert`, `report`, `next`, `exit`, `return`, `null`, procedure calls, tool directives, and VHDL-AMS `break`.
* **Concurrent Statements (`ConcurrentStmt`):**
  Processes (`postponed` / `all`), blocks, concurrent signal/conditional/selected assignments, instantiations, `for/if/case generate`, concurrent assertions/calls, conditional analysis, tool directives, concurrent `break`, and simultaneous blocks.
* **Simultaneous Statements (`SimultaneousStmt` - VHDL-AMS):**
  Simple equations (`==`), simultaneous `if use` and `case use`, `procedural`, and simultaneous `null`.

---

## 5. Parser Implementation (`Zeno.Frontend.Parser`)

### Grammar Entry Point

```haskell
module Zeno.Frontend.Parser
  ( parseDesignFile,
  )
where

import Zeno.Frontend.AST (DesignFile)
import Zeno.Frontend.Combinators (ParseError)
import Zeno.Frontend.Token (LocatedToken)

-- | Fail-fast parse of a token stream into a complete VHDL DesignFile
parseDesignFile :: [LocatedToken] -> Either ParseError DesignFile
```

### Expression Parsing & Precedence Climbing
Expressions are parsed using precedence climbing (`binOpPrec` / `unOpPrec`) matching IEEE 1076/2019 binding strengths (weakest to strongest):

1. **Logical (`10`):** `and`, `or`, `nand`, `nor`, `xor`, `xnor`
2. **Relational & Matching (`20`):** `=`, `/=`, `<`, `<=`, `>`, `>=`, `?=`, `?/=`, `?<`, `?<=`, `?>`, `?>=`
3. **Shift & Rotate (`30`):** `sll`, `srl`, `sla`, `sra`, `rol`, `ror`
4. **Adding & Concatenation (`40`):** binary `+`, `-`, `&`
5. **Sign (`45`):** unary `+`, `-`
6. **Multiplying (`50`):** `*`, `/`, `mod`, `rem`
7. **Exponentiation (`60`, right-associative):** `**`
8. **Miscellaneous & Condition (`65`):** unary `abs`, `not`, unary reductions (`and`, `or`, `nand`, `nor`, `xor`, `xnor`), and VHDL-2008 condition operator (`??`)
9. **Primary Expressions:** Literals, names, aggregates, function calls, qualified expressions, type conversions, allocators.

---

## 6. AST Pretty Printer (`Zeno.Frontend.Pretty`)

The `Pretty` module provides canonical re-formatting of AST nodes into clean, indented VHDL code with optional ANSI terminal colorization.

### Key API

```haskell
module Zeno.Frontend.Pretty
  ( Pretty (..),
    prettyStr,
    unLoc,
    bold,
    red,
    green,
    yellow,
    reset,
    colorize,
    errorHeader,
    warningHeader,
  )
where

class Pretty a where
  pretty :: a -> Text

-- | Convert any AST element to a formatted String
prettyStr :: Pretty a => a -> String
```

Used by `--dasm`, compiler error diagnostics, and syntax-tree debugging tools.
