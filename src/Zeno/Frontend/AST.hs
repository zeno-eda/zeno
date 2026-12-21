{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Frontend.AST
-- Description : Abstract Syntax Tree (AST) definitions for Zeno VHDL frontend.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module contains the AST definitions representing the structured
-- components of VHDL source files, including AMS extensions and VHDL-2008/2019
-- features.
module Zeno.Frontend.AST
    ( SrcLoc (..)
    , SrcSpan (..)
    , Located (..)
    , spanContains
    , Ident
    , EnumLiteral (..)
    , Designator (..)
    , DesignFile (..)
    , DesignUnit (..)
    , ContextItem (..)
    , ConfigItem (..)
    , ObjectClass (..)
    , InterfaceMode (..)
    , InterfaceDecl (..)
    , SignalKind (..)
    , EntityNameList (..)
    , EntityClass (..)
    , SignalList (..)
    , Decl (..)
    , InstList (..)
    , BranchList (..)
    , ToleranceGroupElem (..)
    , QuantitySource (..)
    , ViewMode (..)
    , ModeViewElement (..)
    , Mode (..)
    , Purity (..)
    , SubprogSpec (..)
    , Signature (..)
    , NatureMark (..)
    , NatureDef (..)
    , SubnatureInd (..)
    , TypeDef (..)
    , RecordElement (..)
    , RecordGenerateAlt (..)
    , TypeMark (..)
    , ResolutionIndication (..)
    , SubtypeInd (..)
    , Constraint (..)
    , DiscreteRange (..)
    , IndexConstraint (..)
    , Range (..)
    , Postponed
    , IsMatching
    , SensitivityList (..)
    , BlockHeader (..)
    , InstUnit (..)
    , DelayMechanism (..)
    , WaveformElement (..)
    , ConcurrentStmt (..)
    , CondWaveform (..)
    , SelectWaveform (..)
    , GenerateBody (..)
    , GenerateAlternative (..)
    , SimultaneousStmt (..)
    , SimCaseAlternative (..)
    , AssocElem (..)
    , SeqStmt (..)
    , SelectVarExpr (..)
    , BreakElement (..)
    , ForceMode (..)
    , CaseAlternative (..)
    , Choice (..)
    , IterationScheme (..)
    , SeverityLevel (..)
    , Expr (..)
    , CondExprPart (..)
    , ElementAssociation (..)
    , Literal (..)
    , ExternalClass (..)
    , Name (..)
    , BinaryOp (..)
    , UnaryOp (..)
    , designatorToIdent
    , nameToHeadIdent
    , nameToIdent
    , simpleNameToIdent
    , stripExprAnnot
    , stripExprAnnotRec
    , stripNameAnnot
    , stripNameAnnotRec
    , designUnitInstUnits
    , foldDesignUnitSelectedNames
    )
where

import Data.List (foldl')
import Data.Text (Text)

-- | Represents a location in the source code.
data SrcLoc = SrcLoc
    { slLine :: !Int
      -- ^ Line number
    , slCol :: !Int
      -- ^ Column number
    }
    deriving (Show, Eq, Ord)

-- | Represents a span of text.
data SrcSpan = SrcSpan
    { spanStart :: !SrcLoc
      -- ^ Start location
    , spanEnd :: !SrcLoc
      -- ^ End location
    }
    deriving (Show, Eq, Ord)

-- | A wrapper to attach source locations to AST nodes.
data Located a = L !SrcSpan a
    deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

-- | Whether the first span fully encloses the second, inclusive of the
-- start/end boundaries. Used to attribute an error at a deeply-nested source
-- span (e.g. a statement inside a subprogram body) to its owning design unit's
-- file.
spanContains :: SrcSpan -> SrcSpan -> Bool
spanContains outer inner =
    spanStart outer <= spanStart inner && spanEnd inner <= spanEnd outer

-- | An identifier.
type Ident = Text

-- | Enumeration literal: identifier or character literal.
data EnumLiteral
    = -- | Identifier
      ELId Ident
    | -- | Character literal
      ELChar Char
    deriving (Show, Eq, Ord)

-- | Subprogram designator: identifier or operator string.
data Designator
    = -- | Identifier
      DId Ident
    | -- | Operator string
      DString Text
    deriving (Show, Eq, Ord)

-- | Top-level file containing multiple design units.
data DesignFile = DesignFile [Located DesignUnit]
    deriving (Show, Eq, Ord)

-- | A unit of VHDL design.
data DesignUnit
    = -- | Entity declaration: name, generics, ports, decls, stmts
      EntityDecl
        Ident
        [Located InterfaceDecl]
        [Located InterfaceDecl]
        [Located Decl]
        [Located ConcurrentStmt]
    | -- | Architecture body: arch_name, entity_name, decls, stmts
      ArchBody
        Ident
        Ident
        [Located Decl]
        [Located ConcurrentStmt]
    | -- | Package declaration: name, generics, decls
      PackageDecl
        Ident
        (Maybe [Located InterfaceDecl])
        [Located Decl]
    | -- | Package body: name, decls
      PackageBody Ident [Located Decl]
    | -- | Package instantiation: name, instantiated package, generic map
      PackageInst Ident Name [AssocElem]
    | -- | Context declaration: name, items
      ContextDecl Ident [Located ContextItem]
    | -- | Configuration declaration: name, entity name, decls, configs
      ConfigurationDecl Ident Name [Located Decl] [Located ConfigItem]
    | -- | Context items preceding a design unit
      CtxItem (Located ContextItem)
    | -- | Top-level declarations
      LDecl (Located Decl)
    deriving (Show, Eq, Ord)

-- | Context item.
data ContextItem
    = -- | Library clause
      LibraryClause [Ident]
    | -- | Use clause
      UseClause [Name]
    | -- | Context reference
      ContextRef [Name]
    deriving (Show, Eq, Ord)

-- | Configuration item.
data ConfigItem
    = -- | Block configuration: block name, use clauses, nested configs
      BlockConfig Name [Located Decl] [Located ConfigItem]
    | -- | Component configuration: inst list, comp name, binding, generics,
      -- ports, nested
      CompConfig
        InstList
        Name
        (Maybe InstUnit)
        [AssocElem]
        [AssocElem]
        [Located ConfigItem]
    deriving (Show, Eq, Ord)

-- | Object class.
data ObjectClass
    = ObjConstant
    | ObjVariable
    | ObjSignal
    | ObjFile
    | ObjType
    | ObjSubprogram
    | ObjPackage
    | ObjTerminal
    | ObjQuantity
    deriving (Show, Eq, Ord)

-- | Interface mode.
data InterfaceMode
    = -- | Mode and subtype indication
      IntfMode (Maybe Mode) SubtypeInd
    | -- | VHDL-2019 View
      IntfView Name
    | -- | AMS Nature
      IntfNature SubnatureInd
    deriving (Show, Eq, Ord)

-- | Interface declaration.
data InterfaceDecl
    = -- | Interface object declaration
      IObjDecl (Maybe ObjectClass) [Ident] InterfaceMode (Maybe Expr)
    | -- | Interface type declaration with optional generic type definition
      ITypeDecl Ident (Maybe TypeDef)
    | -- | Interface subprogram declaration
      ISubprogDecl SubprogSpec (Maybe Name)
    | -- | Interface package declaration
      IPkgDecl Ident Name [AssocElem]
    deriving (Show, Eq, Ord)

-- | Signal kind.
data SignalKind
    = Register
    | Bus
    deriving (Show, Eq, Ord)

-- | Entity name list.
data EntityNameList
    = EntityNameList [Name]
    | EntityOthers
    | EntityAll
    deriving (Show, Eq, Ord)

-- | Entity class.
data EntityClass
    = ECEntity
    | ECArchitecture
    | ECConfiguration
    | ECProcedure
    | ECFunction
    | ECPackage
    | ECType
    | ECSubtype
    | ECConstant
    | ECSignal
    | ECVariable
    | ECComponent
    | ECLabel
    | ECLiteral
    | ECUnits
    | ECGroup
    | ECFile
    | ECProperty
    | ECSequence
    deriving (Show, Eq, Ord)

-- | Signal list.
data SignalList
    = SigList [Name]
    | SigOthers
    | SigAll
    deriving (Show, Eq, Ord)

-- | Declarations.
data Decl
    = -- | Signal declaration: names, subtype, kind, initial expr
      SigDecl [Ident] SubtypeInd (Maybe SignalKind) (Maybe Expr)
    | -- | Variable declaration: names, subtype, initial expr
      VarDecl [Ident] SubtypeInd (Maybe Expr)
    | -- | Shared variable declaration: names, subtype, initial expr
      SharedVarDecl [Ident] SubtypeInd (Maybe Expr)
    | -- | Constant declaration: names, subtype, initial expr
      ConstDecl [Ident] SubtypeInd (Maybe Expr)
    | -- | File declaration: names, subtype, open mode, file string
      FileDecl [Ident] SubtypeInd (Maybe Expr) (Maybe Expr)
    | -- | Alias declaration: designator, optional subtype, target name
      AliasDecl Name (Maybe SubtypeInd) Name
    | -- | Attribute declaration: attribute name, type mark
      AttributeDecl Ident TypeMark
    | -- | Attribute specification: name, entity list, class, expression
      AttributeSpec Ident EntityNameList EntityClass Expr
    | -- | Generic type declaration
      GenericTypeDecl Ident
    | -- | Generic subprogram declaration
      GenericSubprogDecl SubprogSpec (Maybe Name)
    | -- | Generic package declaration
      GenericPkgDecl Ident Name [AssocElem]
    | -- | Type declaration
      TypeDecl Ident TypeDef
    | -- | Incomplete type declaration
      IncompleteTypeDecl Ident
    | -- | Subtype declaration
      SubtypeDecl Ident SubtypeInd
    | -- | Subprogram declaration
      SubprogDecl SubprogSpec
    | -- | Subprogram body
      SubprogBody SubprogSpec [Located Decl] [Located SeqStmt]
    | -- | Subprogram instantiation
      SubprogInst Ident Name [AssocElem]
    | -- | Local package declaration
      PkgDecl Ident (Maybe [Located InterfaceDecl]) [Located Decl]
    | -- | Local package body
      PkgBody Ident [Located Decl]
    | -- | Local package instantiation
      PkgInst Ident Name [AssocElem]
    | -- | Component declaration
      CompDecl Ident [Located InterfaceDecl] [Located InterfaceDecl]
    | -- | Configuration specification
      ConfigurationSpec InstList Name InstUnit [AssocElem] [AssocElem]
    | -- | Use clause in declarative part
      UseDecl [Name]
    | -- | VHDL-2019 Interfaces/Views
      ModeViewDecl Ident Name [ModeViewElement]
    | -- | Group template declaration (entity classes and optional trailing <>)
      GroupTemplateDecl Ident [EntityClass] Bool
    | -- | Group declaration
      GroupDecl Ident Name [Name]
    | -- | Disconnect specification
      DisconnectSpec SignalList TypeMark Expr
    | -- | VHDL-2019 conditional analysis
      CondAnalyzeDecl
        Expr
        [Located Decl]
        [(Expr, [Located Decl])]
        (Maybe [Located Decl])
    | -- | VHDL-2019 tool directives (`warning, `error, `protect)
      ToolDirectiveDecl Ident (Maybe Text)
    | -- AMS Extensions

      -- | AMS terminal declaration
      TerminalDecl [Ident] SubnatureInd
    | -- | AMS free quantity declaration: init, tolerance, limit
      FreeQuantityDecl
        [Ident]
        SubtypeInd
        (Maybe Expr)
        (Maybe Expr)
        (Maybe Expr)
    | -- | AMS branch quantity: across_list, through_list, plus, minus
      BranchQuantityDecl
        (Maybe BranchList)
        (Maybe BranchList)
        Name
        (Maybe Name)
    | -- | AMS source quantity
      SourceQuantityDecl [Ident] SubtypeInd QuantitySource
    | -- | AMS nature declaration
      NatureDecl Ident NatureDef
    | -- | AMS subnature declaration
      SubnatureDecl Ident SubnatureInd
    | -- | AMS tolerance group
      ToleranceGroupDecl Ident [ToleranceGroupElem]
    | -- | AMS step limit
      StepLimitDecl Name Expr
    | -- | PSL Property stub
      PropertyDecl Ident
    | -- | PSL Sequence stub
      SequenceDecl Ident
    deriving (Show, Eq, Ord)

-- | Instance list.
data InstList
    = InstList [Ident]
    | InstOthers
    | InstAll
    deriving (Show, Eq, Ord)

-- | AMS Branch list.
data BranchList = BranchList [Ident] (Maybe Expr) (Maybe Expr)
    deriving (Show, Eq, Ord)

-- | AMS Tolerance group element.
data ToleranceGroupElem
    = TGESubtype SubtypeInd
    | TGEName Name
    deriving (Show, Eq, Ord)

-- | AMS Quantity source.
data QuantitySource
    = QSpectrum Expr (Maybe Expr)
    | QNoise Expr
    deriving (Show, Eq, Ord)

-- | View mode.
data ViewMode
    = VMode Mode
    | VView Name
    deriving (Show, Eq, Ord)

-- | Mode view element.
data ModeViewElement = ModeViewElement Ident ViewMode
    deriving (Show, Eq, Ord)

-- | Interface mode.
data Mode
    = ModeIn
    | ModeOut
    | ModeInOut
    | ModeBuffer
    | ModeLinkage
    deriving (Show, Eq, Ord)

-- | Subprogram purity.
data Purity
    = Pure
    | Impure
    deriving (Show, Eq, Ord)

-- | Subprogram specification.
data SubprogSpec
    = -- | Procedure specification: name, generics, parameters
      ProcSpec
        Designator
        (Maybe [Located InterfaceDecl])
        [Located InterfaceDecl]
    | -- | Function specification: purity, name, generics, params, rv, retType
      FuncSpec
        Purity
        Designator
        (Maybe [Located InterfaceDecl])
        [Located InterfaceDecl]
        (Maybe Ident)
        SubtypeInd
    deriving (Show, Eq, Ord)

-- | Explicit signature for overload resolution.
data Signature = Signature [TypeMark] (Maybe TypeMark)
    deriving (Show, Eq, Ord)

-- | AMS Nature mark.
data NatureMark = NatureMark Name
    deriving (Show, Eq, Ord)

-- | AMS Nature definition.
data NatureDef
    = -- | Base nature: across type, through type, ref terminal
      NBase TypeMark TypeMark (Maybe Ident)
    | -- | Array nature
      NArray [IndexConstraint] SubnatureInd
    | -- | Record nature
      NRecord [([Ident], SubnatureInd)]
    deriving (Show, Eq, Ord)

-- | AMS Subnature indication.
data SubnatureInd = SubnatureInd Name (Maybe Constraint)
    deriving (Show, Eq, Ord)

-- | Type definition.
data TypeDef
    = TEnum [EnumLiteral]
    | TInteger Range
    | -- | Physical type: range, primary, secondary units
      TPhysical Range Ident [(Ident, Literal)]
    | TFloat Range
    | -- | Array type: index constraints, element subtype
      TArray [IndexConstraint] SubtypeInd
    | -- | Record type
      TRecord [RecordElement]
    | -- | Interface type: generics, ports
      TInterface [Located InterfaceDecl] [Located InterfaceDecl]
    | -- | VHDL-2019 interface view
      TView Name [AssocElem]
    | TAccess SubtypeInd
    | TFile TypeMark
    | -- | Protected type definition
      TProtected [Located InterfaceDecl] [Located Decl]
    | -- | Protected type body
      TProtectedBody [Located Decl]
    | -- | Instantiated type (new type generic map)
      TInstantiated Name [AssocElem]
    deriving (Show, Eq, Ord)

-- | Record element.
data RecordElement
    = RElem [Ident] SubtypeInd (Maybe Expr)
    | RGen Expr [RecordGenerateAlt]
    | RIf [(Expr, [RecordElement])] (Maybe [RecordElement])
    deriving (Show, Eq, Ord)

-- | Record generate alternative.
data RecordGenerateAlt = RecordGenerateAlt [Choice] [RecordElement]
    deriving (Show, Eq, Ord)

-- | Type mark.
data TypeMark = TypeMark Name
    deriving (Show, Eq, Ord)

-- | Resolution indication in a subtype indication.
data ResolutionIndication
    = ResFunc Name
    | ResRecord [(Ident, ResolutionIndication)]
    | ResArray ResolutionIndication
    deriving (Show, Eq, Ord)

-- | Subtype indication: resolution indication, name, constraint.
data SubtypeInd = SubtypeInd (Maybe ResolutionIndication) Name (Maybe Constraint)
    deriving (Show, Eq, Ord)

-- | Constraint.
data Constraint
    = CRange Range
    | CIndex [DiscreteRange] (Maybe Constraint)
    | -- | Record constraint (VHDL-2008)
      CRecord [(Ident, Constraint)]
    | -- | Element constraint (VHDL-2008)
      CElement Constraint
    deriving (Show, Eq, Ord)

-- | Discrete range.
data DiscreteRange
    = DiscreteSubtype SubtypeInd
    | DiscreteRange Range
    deriving (Show, Eq, Ord)

-- | Index constraint.
data IndexConstraint
    = IndexDiscrete DiscreteRange
    | IndexUnconstrained Name
    deriving (Show, Eq, Ord)

-- | Range.
data Range
    = RangeTo Expr Expr
    | RangeDownto Expr Expr
    | RangeAttr Name
    deriving (Show, Eq, Ord)

-- | Postponed statement flag.
type Postponed = Bool

-- | Matching statement flag (e.g. VHDL-2008 matching case/select).
type IsMatching = Bool

-- | Sensitivity list.
data SensitivityList
    = SensAll
    | SensList [Name]
    deriving (Show, Eq, Ord)

-- | Block header: generics, generic map, ports, port map.
data BlockHeader
    = BlockHeader
        [Located InterfaceDecl]
        [AssocElem]
        [Located InterfaceDecl]
        [AssocElem]
    deriving (Show, Eq, Ord)

-- | Instantiation unit.
data InstUnit
    = InstComponent Name
    | -- | Entity name, optional architecture name
      InstEntity Name (Maybe Ident)
    | InstConfiguration Name
    | InstOpen
    deriving (Show, Eq, Ord)

-- | Delay mechanism.
data DelayMechanism
    = Transport
    | Inertial (Maybe Expr)
    deriving (Show, Eq, Ord)

-- | Waveform element: value, optional delay, or unaffected.
data WaveformElement
    = WFElem Expr (Maybe Expr)
    | WFElemUnaffected
    deriving (Show, Eq, Ord)

-- | Concurrent statement.
data ConcurrentStmt
    = -- | Process statement: label, sensitivity, decls, stmts
      ProcessStmt
        Postponed
        (Maybe Ident)
        (Maybe SensitivityList)
        [Located Decl]
        [Located SeqStmt]
    | -- | Concurrent signal assignment: target, delay mechanism, waveforms
      ConcSigAssign
        Postponed
        (Maybe Ident)
        Expr
        (Maybe DelayMechanism)
        [WaveformElement]
    | -- | Conditional signal assignment: target, delay mechanism, cond waveforms
      CondSigAssign
        Postponed
        (Maybe Ident)
        Expr
        (Maybe DelayMechanism)
        [CondWaveform]
    | -- | Selected signal assignment: matching, label, sel, target, mechanism, select waveforms
      SelectSigAssign
        Postponed
        IsMatching
        (Maybe Ident)
        Expr
        Expr
        (Maybe DelayMechanism)
        [SelectWaveform]
    | -- | Instantiation statement: label, unit, generics, ports
      InstStmt (Maybe Ident) InstUnit [AssocElem] [AssocElem]
    | -- | Generate statement: label, body
      GenerateStmt (Maybe Ident) GenerateBody
    | -- | Block statement: label, guard, header, decls, stmts
      BlockStmt
        (Maybe Ident)
        (Maybe Expr)
        BlockHeader
        [Located Decl]
        [Located ConcurrentStmt]
    | -- | Concurrent assertion: postponed, label, condition, message, severity
      ConcAssertStmt Postponed (Maybe Ident) Expr (Maybe Expr) (Maybe Expr)
    | -- | Concurrent procedure call: postponed, label, name, generics, params
      ConcCallStmt Postponed (Maybe Ident) Name [AssocElem] [AssocElem]
    | -- | Concurrent null
      ConcNull (Maybe Ident)
    | -- | VHDL-2019 conditional analysis
      CondAnalyzeConc
        Expr
        [Located ConcurrentStmt]
        [(Expr, [Located ConcurrentStmt])]
        (Maybe [Located ConcurrentStmt])
    | -- | VHDL-2019 tool directives
      ToolDirectiveConc Ident (Maybe Text)
    | -- | AMS concurrent break: label, on, use, when
      ConcBreakStmt
        (Maybe Ident)
        (Maybe [Name])
        (Maybe [BreakElement])
        (Maybe Expr)
    | -- AMS specific

      -- | AMS simultaneous statements
      SimultaneousStmt [SimultaneousStmt]
    | -- | AMS local declarations in concurrent part
      ConcLDecl (Located Decl)
    deriving (Show, Eq, Ord)

-- | Conditional waveform.
data CondWaveform = CondWaveform [WaveformElement] (Maybe Expr)
    deriving (Show, Eq, Ord)

-- | Selected waveform.
data SelectWaveform = SelectWaveform [WaveformElement] [Choice]
    deriving (Show, Eq, Ord)

-- | Generate body.
data GenerateBody
    = GenFor Ident DiscreteRange [Located Decl] [Located ConcurrentStmt]
    | -- | Cond generate: (cond, decls, stmts), optional else
      GenIf
        [(Expr, [Located Decl], [Located ConcurrentStmt])]
        (Maybe ([Located Decl], [Located ConcurrentStmt]))
    | GenCase IsMatching Expr [GenerateAlternative]
    deriving (Show, Eq, Ord)

-- | Generate alternative.
data GenerateAlternative
    = GenerateAlternative [Choice] [Located Decl] [Located ConcurrentStmt]
    deriving (Show, Eq, Ord)

-- | AMS Simultaneous statement.
data SimultaneousStmt
    = -- | Equality: label, lhs, rhs, tolerance
      SimEquExpr (Maybe Ident) Expr Expr (Maybe Expr)
    | -- | Procedural: label, sensitivity, decls, stmts
      SimProcedural
        (Maybe Ident)
        (Maybe SensitivityList)
        [Located Decl]
        [Located SeqStmt]
    | -- | Conditional: label, matching, cond, then, elsifs, else
      SimIf
        (Maybe Ident)
        IsMatching
        Expr
        [SimultaneousStmt]
        [(Expr, [SimultaneousStmt])]
        (Maybe [SimultaneousStmt])
    | -- | Case: label, matching, expr, alternatives
      SimCase (Maybe Ident) IsMatching Expr [SimCaseAlternative]
    | -- | Limit: label, quantity, limit expr
      SimLimit (Maybe Ident) Expr Expr
    | SimNull (Maybe Ident)
    deriving (Show, Eq, Ord)

-- | AMS Simultaneous case alternative.
data SimCaseAlternative = SimCaseAlternative [Choice] [SimultaneousStmt]
    deriving (Show, Eq, Ord)

-- | Association element: formal, actual.
data AssocElem = AssocElem (Maybe Expr) Expr
    deriving (Show, Eq, Ord)

-- | Sequential statement.
data SeqStmt
    = -- | Wait: label, sensitivity list, condition, timeout
      WaitStmt
        (Maybe Ident)
        (Maybe SensitivityList)
        (Maybe Expr)
        (Maybe Expr)
    | -- | Assert: label, condition, message, severity
      AssertStmt (Maybe Ident) Expr (Maybe Expr) (Maybe Expr)
    | -- | Report: label, message, severity
      ReportStmt (Maybe Ident) Expr (Maybe Expr)
    | -- | Signal assignment: label, target, delay mechanism, waveforms
      SigAssign
        (Maybe Ident)
        Expr
        (Maybe DelayMechanism)
        [WaveformElement]
    | -- | Sequential conditional signal assignment
      SeqCondAssign (Maybe Ident) Expr (Maybe DelayMechanism) [CondWaveform]
    | -- | Sequential selected assignment
      SeqSelectAssign
        (Maybe Ident)
        IsMatching
        Expr
        Expr
        (Maybe DelayMechanism)
        [SelectWaveform]
    | -- | Selected variable assignment
      SeqSelectVarAssign (Maybe Ident) IsMatching Expr Expr [SelectVarExpr]
    | -- | Force assignment
      ForceStmt (Maybe Ident) Expr Expr (Maybe ForceMode)
    | -- | Release assignment
      ReleaseStmt (Maybe Ident) Expr (Maybe ForceMode)
    | -- | Variable assignment: label, target, expression
      VarAssign (Maybe Ident) Expr Expr
    | -- | Procedure call: label, name, generics, params
      CallStmt (Maybe Ident) Name [AssocElem] [AssocElem]
    | -- | If statement: label, matching, cond, then, elsifs, else
      IfStmt
        (Maybe Ident)
        IsMatching
        Expr
        [Located SeqStmt]
        [(Expr, [Located SeqStmt])]
        (Maybe [Located SeqStmt])
    | -- | Case statement
      CaseStmt (Maybe Ident) IsMatching Expr [CaseAlternative]
    | LoopStmt (Maybe Ident) (Maybe IterationScheme) [Located SeqStmt]
    | NextStmt (Maybe Ident) (Maybe Ident) (Maybe Expr)
    | ExitStmt (Maybe Ident) (Maybe Ident) (Maybe Expr)
    | ReturnStmt (Maybe Ident) (Maybe Expr)
    | -- | AMS break statement: label, on, use, when
      BreakStmt (Maybe Ident) (Maybe [Name]) (Maybe [BreakElement]) (Maybe Expr)
    | -- | AMS sequential simultaneous assignment
      SeqSimAssign (Maybe Ident) Expr Expr (Maybe Expr)
    | -- | Sequential block: label, decls, stmts
      SeqBlockStmt (Maybe Ident) [Located Decl] [Located SeqStmt]
    | DeallocateStmt (Maybe Ident) Name
    | NullStmt (Maybe Ident)
    | -- | VHDL-2019 conditional analysis
      CondAnalyzeSeq
        Expr
        [Located SeqStmt]
        [(Expr, [Located SeqStmt])]
        (Maybe [Located SeqStmt])
    | -- | VHDL-2019 tool directives
      ToolDirectiveSeq Ident (Maybe Text)
    deriving (Show, Eq, Ord)

-- | Selected variable expression.
data SelectVarExpr = SelectVarExpr Expr [Choice]
    deriving (Show, Eq, Ord)

-- | AMS break element: quantity name, new value expression.
data BreakElement = BreakElement Name Expr
    deriving (Show, Eq, Ord)

-- | Force mode: in, out.
data ForceMode
    = ForceIn
    | ForceOut
    deriving (Show, Eq, Ord)

-- | Case alternative.
data CaseAlternative = CaseAlternative [Choice] [Located SeqStmt]
    deriving (Show, Eq, Ord)

-- | Choice.
data Choice
    = ChoiceExpr Expr
    | ChoiceDiscrete DiscreteRange
    | ChoiceOthers
    deriving (Show, Eq, Ord)

-- | Iteration scheme.
data IterationScheme
    = ForLoop Ident DiscreteRange
    | WhileLoop Expr
    deriving (Show, Eq, Ord)

-- | Severity level.
data SeverityLevel
    = Note
    | Warning
    | Error
    | Failure
    deriving (Show, Eq, Ord)

-- | Expression.
data Expr
    = ELit Literal
    | EName Name
    | EBinary BinaryOp Expr Expr
    | EUnary UnaryOp Expr
    | EAggregate [ElementAssociation]
    | -- | Function call: name, generics, params
      EFuncCall Name [AssocElem] [AssocElem]
    | -- | Qualified expression Type'(Expr)
      EQual Name Expr
    | -- | Allocator: new Type'(Expr)
      EAlloc Expr
    | -- | Subtype allocator: new Subtype
      ESubtypeAlloc SubtypeInd
    | -- | Conditional expression (VHDL-2008)
      ECond [CondExprPart]
    | EOpen
    | EDefault
    | EBox
    | EAnnotated !Int Expr
    deriving (Show, Eq, Ord)

-- | Conditional expression part: value, optional condition.
data CondExprPart = CondExprPart Expr (Maybe Expr)
    deriving (Show, Eq, Ord)

-- | Element association: optional choices, expression.
data ElementAssociation = ElemAssoc (Maybe [Choice]) Expr
    deriving (Show, Eq, Ord)

-- | Literal values.
data Literal
    = LInt Integer (Maybe Int)
    | LFloat Double (Maybe Int)
    | LChar Char
    | LString Text
    | -- | Bit string literal: length, optional sign, raw string
      LBitString (Maybe Integer) (Maybe Char) Text
    | -- | Physical literal: value, unit name
      LPhysical Double Name
    | LNull
    deriving (Show, Eq, Ord)

-- | External name class.
data ExternalClass
    = ExtSignal
    | ExtVariable
    | ExtConstant
    deriving (Show, Eq, Ord)

-- | Name.
data Name
    = NSimple Ident
    | -- | Record.Field or Pkg.Item
      NSelected Name Ident
    | -- | Array(Index, ...)
      NIndexed Name [Expr]
    | -- | Array(Range)
      NSlice Name Range
    | -- | Attribute name: prefix, attribute designator, optional expression
      NAttr Name Ident (Maybe Expr)
    | -- | Signature name: name, signature
      NSignature Name Signature
    | -- | External name: class, path, subtype
      NExternal ExternalClass Name SubtypeInd
    | NAnnotated !Int Name
    deriving (Show, Eq, Ord)

-- | Binary operators.
data BinaryOp
    = Add
    | Sub
    | Mul
    | Div
    | Mod
    | Rem
    | Pow
    | Concat
    | And
    | Or
    | Nand
    | Nor
    | Xor
    | Xnor
    | EqOp
    | Neq
    | Lt
    | Le
    | Gt
    | Ge
    | MatchEq
    | MatchNeq
    | MatchLt
    | MatchLe
    | MatchGt
    | MatchGe
    | Sll
    | Srl
    | Sla
    | Sra
    | Rol
    | Ror
    deriving (Show, Eq, Ord)

-- | Unary operators.
data UnaryOp
    = UPlus
    | UMinus
    | Not
    | Abs
    | UAnd
    | UOr
    | UNand
    | UNor
    | UXor
    | UXnor
    | UCondition
    deriving (Show, Eq, Ord)

-- | Convert a subprogram 'Designator' to its 'Ident' text.
designatorToIdent :: Designator -> Ident
designatorToIdent (DId i) = i
designatorToIdent (DString t) = t

-- | Extract the rightmost simple identifier from a 'Name', peeling index,
-- slice, attribute, and signature suffixes.
nameToIdent :: Name -> Ident
nameToIdent (NAnnotated _ n) = nameToIdent n
nameToIdent (NSimple i) = i
nameToIdent (NSelected _ i) = i
nameToIdent (NIndexed n _) = nameToIdent n
nameToIdent (NSlice n _) = nameToIdent n
nameToIdent (NAttr n _ _) = nameToIdent n
nameToIdent (NSignature n _) = nameToIdent n
nameToIdent _ = "complex_name"

-- | Extract the identifier only from simple, selected, or annotated names,
-- returning @\"complex_name\"@ for indexed/sliced/attribute names.
simpleNameToIdent :: Name -> Ident
simpleNameToIdent (NAnnotated _ n) = simpleNameToIdent n
simpleNameToIdent (NSimple i) = i
simpleNameToIdent (NSelected _ i) = i
simpleNameToIdent _ = "complex_name"

-- | Extract the head (leftmost) identifier from a 'Name'.
nameToHeadIdent :: Name -> Ident
nameToHeadIdent (NAnnotated _ inner) = nameToHeadIdent inner
nameToHeadIdent (NSimple i) = i
nameToHeadIdent (NSelected prefix _) = nameToHeadIdent prefix
nameToHeadIdent (NIndexed prefix _) = nameToHeadIdent prefix
nameToHeadIdent (NSlice prefix _) = nameToHeadIdent prefix
nameToHeadIdent (NAttr prefix _ _) = nameToHeadIdent prefix
nameToHeadIdent (NSignature bn _) = nameToHeadIdent bn
nameToHeadIdent (NExternal _ _ _) = "external"

-- | Strip outer 'NAnnotated' wrappers from a 'Name'.
stripNameAnnot :: Name -> Name
stripNameAnnot (NAnnotated _ n) = stripNameAnnot n
stripNameAnnot n = n

-- | Recursively strip all 'NAnnotated' wrappers from a 'Name' and its
-- sub-names.
stripNameAnnotRec :: Name -> Name
stripNameAnnotRec (NAnnotated _ n) = stripNameAnnotRec n
stripNameAnnotRec (NSimple i) = NSimple i
stripNameAnnotRec (NSelected n s) = NSelected (stripNameAnnotRec n) s
stripNameAnnotRec (NIndexed n exprs) = NIndexed (stripNameAnnotRec n) exprs
stripNameAnnotRec (NSlice n rng) = NSlice (stripNameAnnotRec n) rng
stripNameAnnotRec (NAttr n attr expr) = NAttr (stripNameAnnotRec n) attr expr
stripNameAnnotRec (NSignature n sig) = NSignature (stripNameAnnotRec n) sig
stripNameAnnotRec (NExternal cls n sub) = NExternal cls (stripNameAnnotRec n) sub

-- | Strip outer 'EAnnotated' wrappers from an 'Expr'.
stripExprAnnot :: Expr -> Expr
stripExprAnnot (EAnnotated _ e) = stripExprAnnot e
stripExprAnnot e = e

-- | Recursively strip all 'EAnnotated' and 'NAnnotated' wrappers from an
-- 'Expr'.
stripExprAnnotRec :: Expr -> Expr
stripExprAnnotRec (EAnnotated _ e) = stripExprAnnotRec e
stripExprAnnotRec (EName n) = EName (stripNameAnnotRec n)
stripExprAnnotRec (EBinary op l r) =
    EBinary op (stripExprAnnotRec l) (stripExprAnnotRec r)
stripExprAnnotRec (EUnary op e) = EUnary op (stripExprAnnotRec e)
stripExprAnnotRec (ECond parts) =
    ECond
        ( map
            (\(CondExprPart v mc) -> CondExprPart (stripExprAnnotRec v) (fmap stripExprAnnotRec mc))
            parts
        )
stripExprAnnotRec (EAggregate elems) =
    EAggregate (map (\(ElemAssoc c e) -> ElemAssoc c (stripExprAnnotRec e)) elems)
stripExprAnnotRec (EFuncCall name gargs args) =
    EFuncCall
        (stripNameAnnotRec name)
        (map (\(AssocElem f e) -> AssocElem f (stripExprAnnotRec e)) gargs)
        (map (\(AssocElem f e) -> AssocElem f (stripExprAnnotRec e)) args)
stripExprAnnotRec e = e

-- | Collect all 'InstUnit' targets embedded anywhere inside a 'DesignUnit'
-- (including inside block, generate, conditional analysis, and configuration blocks).
designUnitInstUnits :: DesignUnit -> [InstUnit]
designUnitInstUnits (EntityDecl _ _ _ _ stmts) = concatMap concInstUnits (unLocList stmts)
designUnitInstUnits (ArchBody _ _ _ stmts) = concatMap concInstUnits (unLocList stmts)
designUnitInstUnits (ConfigurationDecl _ _ _ items) = concatMap cfgInstUnits (unLocList items)
designUnitInstUnits _ = []

-- | Strictly fold over every qualified ('NSelected') 'Name' anywhere inside
-- a 'DesignUnit'\'s interfaces, declarations, statements, or expressions,
-- skipping simple identifiers and literals without intermediate list allocation.
foldDesignUnitSelectedNames :: (a -> Name -> a) -> a -> DesignUnit -> a
foldDesignUnitSelectedNames f !acc (EntityDecl _ gens ports decls stmts) =
    foldLocList
        (foldConc f)
        ( foldLocList
            (foldDecl f)
            (foldLocList (foldIntf f) (foldLocList (foldIntf f) acc gens) ports)
            decls
        )
        stmts
foldDesignUnitSelectedNames f !acc (ArchBody _ _ decls stmts) =
    foldLocList (foldConc f) (foldLocList (foldDecl f) acc decls) stmts
foldDesignUnitSelectedNames f !acc (PackageDecl _ mGens decls) =
    foldLocList (foldDecl f) (foldMaybe (foldLocList (foldIntf f)) acc mGens) decls
foldDesignUnitSelectedNames f !acc (PackageBody _ decls) =
    foldLocList (foldDecl f) acc decls
foldDesignUnitSelectedNames f !acc (PackageInst _ _ assocs) =
    foldl' (foldAssoc f) acc assocs
foldDesignUnitSelectedNames f !acc (ConfigurationDecl _ _ decls items) =
    foldLocList (foldCfg f) (foldLocList (foldDecl f) acc decls) items
foldDesignUnitSelectedNames f !acc (LDecl (L _ d)) = foldDecl f acc d
foldDesignUnitSelectedNames _ !acc _ = acc

unLocList :: [Located a] -> [a]
unLocList = map (\(L _ x) -> x)

foldLocList :: (a -> b -> a) -> a -> [Located b] -> a
foldLocList g = foldl' (\ !a (L _ x) -> g a x)

foldMaybe :: (a -> b -> a) -> a -> Maybe b -> a
foldMaybe _ !a Nothing = a
foldMaybe g !a (Just x) = g a x

concInstUnits :: ConcurrentStmt -> [InstUnit]
concInstUnits (InstStmt _ unit _ _) = [unit]
concInstUnits (BlockStmt _ _ _ _ ss) = concatMap concInstUnits (unLocList ss)
concInstUnits (GenerateStmt _ body) = case body of
    GenFor _ _ _ ss -> concatMap concInstUnits (unLocList ss)
    GenIf conds mElse ->
        concatMap (\(_, _, ss) -> concatMap concInstUnits (unLocList ss)) conds
            ++ maybe [] (concatMap concInstUnits . unLocList . snd) mElse
    GenCase _ _ alts ->
        concatMap (\(GenerateAlternative _ _ ss) -> concatMap concInstUnits (unLocList ss)) alts
concInstUnits (CondAnalyzeConc _ s1 elsifs mElse) =
    concatMap concInstUnits (unLocList s1)
        ++ concatMap (concatMap concInstUnits . unLocList . snd) elsifs
        ++ maybe [] (concatMap concInstUnits . unLocList) mElse
concInstUnits _ = []

cfgInstUnits :: ConfigItem -> [InstUnit]
cfgInstUnits (BlockConfig _ _ nested) = concatMap cfgInstUnits (unLocList nested)
cfgInstUnits (CompConfig _ _ mUnit _ _ nested) =
    maybe [] (: []) mUnit ++ concatMap cfgInstUnits (unLocList nested)

foldName :: (a -> Name -> a) -> a -> Name -> a
foldName f !acc n = case n of
    NAnnotated _ inner -> foldName f acc inner
    NSimple _ -> acc
    NSelected _ _ -> foldNamePrefix f (f acc n) n
    NIndexed p es -> foldl' (foldExpr f) (foldName f acc p) es
    NSlice p rng -> foldRange f (foldName f acc p) rng
    NAttr p _ me -> foldMaybe (foldExpr f) (foldName f acc p) me
    NSignature p _ -> foldName f acc p
    NExternal _ p sub -> foldSubtype f (foldName f acc p) sub

foldNamePrefix :: (a -> Name -> a) -> a -> Name -> a
foldNamePrefix f !acc (NSelected p _) = foldNamePrefix f acc p
foldNamePrefix f !acc (NAnnotated _ inner) = foldNamePrefix f acc inner
foldNamePrefix f !acc (NIndexed p es) = foldl' (foldExpr f) (foldName f acc p) es
foldNamePrefix f !acc (NSlice p rng) = foldRange f (foldName f acc p) rng
foldNamePrefix f !acc (NAttr p _ me) = foldMaybe (foldExpr f) (foldName f acc p) me
foldNamePrefix f !acc (NSignature p _) = foldName f acc p
foldNamePrefix f !acc (NExternal _ p sub) = foldSubtype f (foldName f acc p) sub
foldNamePrefix _ !acc _ = acc

foldCfg :: (a -> Name -> a) -> a -> ConfigItem -> a
foldCfg f !acc (BlockConfig _ decls nested) =
    foldLocList (foldCfg f) (foldLocList (foldDecl f) acc decls) nested
foldCfg f !acc (CompConfig _ _ _ gs ps nested) =
    foldLocList (foldCfg f) (foldl' (foldAssoc f) (foldl' (foldAssoc f) acc gs) ps) nested

foldAssoc :: (a -> Name -> a) -> a -> AssocElem -> a
foldAssoc f !acc (AssocElem mf a) = foldExpr f (foldMaybe (foldExpr f) acc mf) a

foldExpr :: (a -> Name -> a) -> a -> Expr -> a
foldExpr f !acc expr = case expr of
    EName n -> foldName f acc n
    ELit (LPhysical _ n) -> foldName f acc n
    ELit _ -> acc
    EBinary _ l r -> foldExpr f (foldExpr f acc l) r
    EUnary _ e -> foldExpr f acc e
    EAggregate eas ->
        foldl'
            (\ !a (ElemAssoc mcs e) -> foldExpr f (foldMaybe (foldl' (foldChoice f)) a mcs) e)
            acc
            eas
    EFuncCall n gs ps ->
        foldl' (foldAssoc f) (foldl' (foldAssoc f) (foldName f acc n) gs) ps
    EQual n e -> foldExpr f (foldName f acc n) e
    EAlloc e -> foldExpr f acc e
    ESubtypeAlloc sub -> foldSubtype f acc sub
    ECond parts ->
        foldl'
            (\ !a (CondExprPart v mc) -> foldMaybe (foldExpr f) (foldExpr f a v) mc)
            acc
            parts
    EAnnotated _ e -> foldExpr f acc e
    _ -> acc

foldSubtype :: (a -> Name -> a) -> a -> SubtypeInd -> a
foldSubtype f !acc (SubtypeInd mRes n mCon) =
    foldMaybe (foldConstraint f) (foldName f (foldMaybe foldRes acc mRes) n) mCon
    where
        foldRes !a (ResFunc fn) = foldName f a fn
        foldRes !a (ResRecord fs) = foldl' (\ !a' (_, r) -> foldRes a' r) a fs
        foldRes !a (ResArray r) = foldRes a r

foldConstraint :: (a -> Name -> a) -> a -> Constraint -> a
foldConstraint f !acc (CRange r) = foldRange f acc r
foldConstraint f !acc (CIndex drs mc) =
    foldMaybe (foldConstraint f) (foldl' (foldDiscreteRange f) acc drs) mc
foldConstraint f !acc (CRecord fs) =
    foldl' (\ !a (_, c) -> foldConstraint f a c) acc fs
foldConstraint f !acc (CElement c) = foldConstraint f acc c

foldDiscreteRange :: (a -> Name -> a) -> a -> DiscreteRange -> a
foldDiscreteRange f !acc (DiscreteSubtype sub) = foldSubtype f acc sub
foldDiscreteRange f !acc (DiscreteRange r) = foldRange f acc r

foldRange :: (a -> Name -> a) -> a -> Range -> a
foldRange f !acc (RangeTo l r) = foldExpr f (foldExpr f acc l) r
foldRange f !acc (RangeDownto l r) = foldExpr f (foldExpr f acc l) r
foldRange f !acc (RangeAttr n) = foldName f acc n

foldChoice :: (a -> Name -> a) -> a -> Choice -> a
foldChoice f !acc (ChoiceExpr e) = foldExpr f acc e
foldChoice f !acc (ChoiceDiscrete dr) = foldDiscreteRange f acc dr
foldChoice _ !acc ChoiceOthers = acc

foldIntf :: (a -> Name -> a) -> a -> InterfaceDecl -> a
foldIntf f !acc (IObjDecl _ _ mode mExpr) =
    foldMaybe (foldExpr f) (foldMode acc mode) mExpr
    where
        foldMode !a (IntfMode _ sub) = foldSubtype f a sub
        foldMode !a (IntfView n) = foldName f a n
        foldMode !a (IntfNature (SubnatureInd n mc)) =
            foldMaybe (foldConstraint f) (foldName f a n) mc
foldIntf f !acc (ISubprogDecl spec mNm) = foldMaybe (foldName f) (foldSpec f acc spec) mNm
foldIntf f !acc (IPkgDecl _ n assocs) = foldl' (foldAssoc f) (foldName f acc n) assocs
foldIntf _ !acc _ = acc

foldSpec :: (a -> Name -> a) -> a -> SubprogSpec -> a
foldSpec f !acc (ProcSpec _ mGens params) =
    foldLocList (foldIntf f) (foldMaybe (foldLocList (foldIntf f)) acc mGens) params
foldSpec f !acc (FuncSpec _ _ mGens params _ ret) =
    foldSubtype
        f
        (foldLocList (foldIntf f) (foldMaybe (foldLocList (foldIntf f)) acc mGens) params)
        ret

foldBlockHeader :: (a -> Name -> a) -> a -> BlockHeader -> a
foldBlockHeader f !acc (BlockHeader gs gMap ps pMap) =
    foldl'
        (foldAssoc f)
        (foldl' (foldAssoc f) (foldLocList (foldIntf f) (foldLocList (foldIntf f) acc gs) ps) gMap)
        pMap

foldDecl :: (a -> Name -> a) -> a -> Decl -> a
foldDecl f !acc decl = case decl of
    SigDecl _ sub _ me -> foldMaybe (foldExpr f) (foldSubtype f acc sub) me
    VarDecl _ sub me -> foldMaybe (foldExpr f) (foldSubtype f acc sub) me
    SharedVarDecl _ sub me -> foldMaybe (foldExpr f) (foldSubtype f acc sub) me
    ConstDecl _ sub me -> foldMaybe (foldExpr f) (foldSubtype f acc sub) me
    FileDecl _ sub mo mf ->
        foldMaybe (foldExpr f) (foldMaybe (foldExpr f) (foldSubtype f acc sub) mo) mf
    AliasDecl _ mSub tgt -> foldName f (foldMaybe (foldSubtype f) acc mSub) tgt
    AttributeDecl _ (TypeMark n) -> foldName f acc n
    AttributeSpec _ enl _ e -> foldExpr f (foldEnl acc enl) e
        where
            foldEnl !a (EntityNameList ns) = foldl' (foldName f) a ns
            foldEnl !a _ = a
    GenericSubprogDecl spec mNm -> foldMaybe (foldName f) (foldSpec f acc spec) mNm
    GenericPkgDecl _ n assocs -> foldl' (foldAssoc f) (foldName f acc n) assocs
    TypeDecl _ td -> foldTypeDef f acc td
    SubtypeDecl _ sub -> foldSubtype f acc sub
    SubprogDecl spec -> foldSpec f acc spec
    SubprogBody spec ds ss ->
        foldLocList (foldSeq f) (foldLocList (foldDecl f) (foldSpec f acc spec) ds) ss
    SubprogInst _ n assocs -> foldl' (foldAssoc f) (foldName f acc n) assocs
    PkgDecl _ mGens ds ->
        foldLocList (foldDecl f) (foldMaybe (foldLocList (foldIntf f)) acc mGens) ds
    PkgBody _ ds -> foldLocList (foldDecl f) acc ds
    PkgInst _ n assocs -> foldl' (foldAssoc f) (foldName f acc n) assocs
    CompDecl _ gs ps -> foldLocList (foldIntf f) (foldLocList (foldIntf f) acc gs) ps
    ConfigurationSpec _ cn unit gs ps ->
        foldl' (foldAssoc f) (foldl' (foldAssoc f) (foldInst (foldName f acc cn) unit) gs) ps
        where
            foldInst !a (InstEntity n _) = foldName f a n
            foldInst !a (InstComponent n) = foldName f a n
            foldInst !a (InstConfiguration n) = foldName f a n
            foldInst !a InstOpen = a
    UseDecl ns -> foldl' (foldName f) acc ns
    ModeViewDecl _ n elems ->
        foldl' (\ !a (ModeViewElement _ vm) -> foldVm a vm) (foldName f acc n) elems
        where
            foldVm !a (VView vn) = foldName f a vn
            foldVm !a _ = a
    GroupDecl _ n ns -> foldl' (foldName f) (foldName f acc n) ns
    DisconnectSpec sl (TypeMark n) e ->
        foldExpr f (foldName f (foldSl acc sl) n) e
        where
            foldSl !a (SigList ns) = foldl' (foldName f) a ns
            foldSl !a _ = a
    CondAnalyzeDecl e d1 elsifs mElse ->
        foldMaybe
            (foldLocList (foldDecl f))
            ( foldl'
                (\ !a (c, ds) -> foldLocList (foldDecl f) (foldExpr f a c) ds)
                (foldLocList (foldDecl f) (foldExpr f acc e) d1)
                elsifs
            )
            mElse
    TerminalDecl _ (SubnatureInd n mc) -> foldMaybe (foldConstraint f) (foldName f acc n) mc
    FreeQuantityDecl _ sub me1 me2 me3 ->
        foldMaybe
            (foldExpr f)
            (foldMaybe (foldExpr f) (foldMaybe (foldExpr f) (foldSubtype f acc sub) me1) me2)
            me3
    BranchQuantityDecl mA mT n mMinus ->
        foldMaybe (foldName f) (foldName f (foldMaybe foldBr (foldMaybe foldBr acc mA) mT) n) mMinus
        where
            foldBr !a (BranchList _ me1 me2) =
                foldMaybe (foldExpr f) (foldMaybe (foldExpr f) a me1) me2
    SourceQuantityDecl _ sub qsrc ->
        let !a1 = foldSubtype f acc sub
         in case qsrc of
                QSpectrum e1 me2 -> foldMaybe (foldExpr f) (foldExpr f a1 e1) me2
                QNoise e -> foldExpr f a1 e
    NatureDecl _ nd -> case nd of
        NBase (TypeMark n1) (TypeMark n2) _ -> foldName f (foldName f acc n1) n2
        NArray ics (SubnatureInd sn mc) ->
            foldMaybe (foldConstraint f) (foldName f (foldl' foldIc acc ics) sn) mc
        NRecord elems ->
            foldl'
                (\ !a (_, SubnatureInd sn mc) -> foldMaybe (foldConstraint f) (foldName f a sn) mc)
                acc
                elems
        where
            foldIc !a (IndexDiscrete dr) = foldDiscreteRange f a dr
            foldIc !a (IndexUnconstrained n) = foldName f a n
    SubnatureDecl _ (SubnatureInd n mc) -> foldMaybe (foldConstraint f) (foldName f acc n) mc
    ToleranceGroupDecl _ elems -> foldl' foldTge acc elems
        where
            foldTge !a (TGESubtype sub) = foldSubtype f a sub
            foldTge !a (TGEName n) = foldName f a n
    StepLimitDecl n e -> foldExpr f (foldName f acc n) e
    _ -> acc

foldTypeDef :: (a -> Name -> a) -> a -> TypeDef -> a
foldTypeDef f !acc td = case td of
    TInteger r -> foldRange f acc r
    TPhysical r _ _ -> foldRange f acc r
    TFloat r -> foldRange f acc r
    TArray ics sub -> foldSubtype f (foldl' foldIc acc ics) sub
        where
            foldIc !a (IndexDiscrete dr) = foldDiscreteRange f a dr
            foldIc !a (IndexUnconstrained n) = foldName f a n
    TRecord elems -> foldl' foldRecElem acc elems
        where
            foldRecElem !a (RElem _ sub me) = foldMaybe (foldExpr f) (foldSubtype f a sub) me
            foldRecElem !a (RGen e alts) =
                foldl'
                    ( \ !a' (RecordGenerateAlt chs es) ->
                        foldl' foldRecElem (foldl' (foldChoice f) a' chs) es
                    )
                    (foldExpr f a e)
                    alts
            foldRecElem !a (RIf bs mElse) =
                foldMaybe
                    (foldl' foldRecElem)
                    (foldl' (\ !a' (c, es) -> foldl' foldRecElem (foldExpr f a' c) es) a bs)
                    mElse
    TInterface gs ps -> foldLocList (foldIntf f) (foldLocList (foldIntf f) acc gs) ps
    TView n assocs -> foldl' (foldAssoc f) (foldName f acc n) assocs
    TAccess sub -> foldSubtype f acc sub
    TFile (TypeMark n) -> foldName f acc n
    TProtected is ds -> foldLocList (foldDecl f) (foldLocList (foldIntf f) acc is) ds
    TProtectedBody ds -> foldLocList (foldDecl f) acc ds
    TInstantiated n assocs -> foldl' (foldAssoc f) (foldName f acc n) assocs
    _ -> acc

foldConc :: (a -> Name -> a) -> a -> ConcurrentStmt -> a
foldConc f !acc stmt = case stmt of
    ProcessStmt _ _ mSens ds ss ->
        foldLocList (foldSeq f) (foldLocList (foldDecl f) (foldMaybe (foldSens f) acc mSens) ds) ss
    ConcSigAssign _ _ e _ wfs ->
        foldl' (foldWf f) (foldExpr f acc e) wfs
    CondSigAssign _ _ e _ cws ->
        foldl'
            (\ !a (CondWaveform wfs mc) -> foldMaybe (foldExpr f) (foldl' (foldWf f) a wfs) mc)
            (foldExpr f acc e)
            cws
    SelectSigAssign _ _ _ s tgt _ sws ->
        foldl'
            (\ !a (SelectWaveform wfs chs) -> foldl' (foldChoice f) (foldl' (foldWf f) a wfs) chs)
            (foldExpr f (foldExpr f acc s) tgt)
            sws
    InstStmt _ _ gs ps -> foldl' (foldAssoc f) (foldl' (foldAssoc f) acc gs) ps
    GenerateStmt _ body -> case body of
        GenFor _ dr decls ss ->
            foldLocList
                (foldConc f)
                (foldLocList (foldDecl f) (foldDiscreteRange f acc dr) decls)
                ss
        GenIf conds mElse ->
            foldMaybe
                (\ !a (ds, ss) -> foldLocList (foldConc f) (foldLocList (foldDecl f) a ds) ss)
                ( foldl'
                    ( \ !a (c, ds, ss) ->
                        foldLocList (foldConc f) (foldLocList (foldDecl f) (foldExpr f a c) ds) ss
                    )
                    acc
                    conds
                )
                mElse
        GenCase _ e alts ->
            foldl'
                ( \ !a (GenerateAlternative chs ds ss) ->
                    foldLocList
                        (foldConc f)
                        (foldLocList (foldDecl f) (foldl' (foldChoice f) a chs) ds)
                        ss
                )
                (foldExpr f acc e)
                alts
    BlockStmt _ mGuard hdr decls ss ->
        foldLocList
            (foldConc f)
            ( foldLocList
                (foldDecl f)
                (foldBlockHeader f (foldMaybe (foldExpr f) acc mGuard) hdr)
                decls
            )
            ss
    ConcAssertStmt _ _ c mm ms ->
        foldMaybe (foldExpr f) (foldMaybe (foldExpr f) (foldExpr f acc c) mm) ms
    ConcCallStmt _ _ n gs ps ->
        foldl' (foldAssoc f) (foldl' (foldAssoc f) (foldName f acc n) gs) ps
    CondAnalyzeConc e s1 elsifs mElse ->
        foldMaybe
            (foldLocList (foldConc f))
            ( foldl'
                (\ !a (c, ss) -> foldLocList (foldConc f) (foldExpr f a c) ss)
                (foldLocList (foldConc f) (foldExpr f acc e) s1)
                elsifs
            )
            mElse
    ConcBreakStmt _ mOn mUse mWhen ->
        foldMaybe
            (foldExpr f)
            ( foldMaybe
                (foldl' (\ !a (BreakElement n e) -> foldExpr f (foldName f a n) e))
                (foldMaybe (foldl' (foldName f)) acc mOn)
                mUse
            )
            mWhen
    SimultaneousStmt sims -> foldl' (foldSim f) acc sims
    ConcLDecl (L _ d) -> foldDecl f acc d
    _ -> acc

foldSim :: (a -> Name -> a) -> a -> SimultaneousStmt -> a
foldSim f !acc sim = case sim of
    SimEquExpr _ l r mt -> foldMaybe (foldExpr f) (foldExpr f (foldExpr f acc l) r) mt
    SimProcedural _ mSens ds ss ->
        foldLocList (foldSeq f) (foldLocList (foldDecl f) (foldMaybe (foldSens f) acc mSens) ds) ss
    SimIf _ _ c s1 elsifs mElse ->
        foldMaybe
            (foldl' (foldSim f))
            ( foldl'
                (\ !a (ec, ss) -> foldl' (foldSim f) (foldExpr f a ec) ss)
                (foldl' (foldSim f) (foldExpr f acc c) s1)
                elsifs
            )
            mElse
    SimCase _ _ e alts ->
        foldl'
            ( \ !a (SimCaseAlternative chs ss) ->
                foldl' (foldSim f) (foldl' (foldChoice f) a chs) ss
            )
            (foldExpr f acc e)
            alts
    SimLimit _ q e -> foldExpr f (foldExpr f acc q) e
    SimNull _ -> acc

foldSeq :: (a -> Name -> a) -> a -> SeqStmt -> a
foldSeq f !acc stmt = case stmt of
    WaitStmt _ mSens mc mt ->
        foldMaybe (foldExpr f) (foldMaybe (foldExpr f) (foldMaybe (foldSens f) acc mSens) mc) mt
    AssertStmt _ c mm ms ->
        foldMaybe (foldExpr f) (foldMaybe (foldExpr f) (foldExpr f acc c) mm) ms
    ReportStmt _ m ms -> foldMaybe (foldExpr f) (foldExpr f acc m) ms
    SigAssign _ e _ wfs -> foldl' (foldWf f) (foldExpr f acc e) wfs
    SeqCondAssign _ e _ cws ->
        foldl'
            (\ !a (CondWaveform wfs mc) -> foldMaybe (foldExpr f) (foldl' (foldWf f) a wfs) mc)
            (foldExpr f acc e)
            cws
    SeqSelectAssign _ _ s tgt _ sws ->
        foldl'
            (\ !a (SelectWaveform wfs chs) -> foldl' (foldChoice f) (foldl' (foldWf f) a wfs) chs)
            (foldExpr f (foldExpr f acc s) tgt)
            sws
    SeqSelectVarAssign _ _ s tgt svs ->
        foldl'
            (\ !a (SelectVarExpr e chs) -> foldl' (foldChoice f) (foldExpr f a e) chs)
            (foldExpr f (foldExpr f acc s) tgt)
            svs
    ForceStmt _ l r _ -> foldExpr f (foldExpr f acc l) r
    ReleaseStmt _ e _ -> foldExpr f acc e
    VarAssign _ l r -> foldExpr f (foldExpr f acc l) r
    CallStmt _ n gs ps ->
        foldl' (foldAssoc f) (foldl' (foldAssoc f) (foldName f acc n) gs) ps
    IfStmt _ _ c s1 elsifs mElse ->
        foldMaybe
            (foldLocList (foldSeq f))
            ( foldl'
                (\ !a (ec, ss) -> foldLocList (foldSeq f) (foldExpr f a ec) ss)
                (foldLocList (foldSeq f) (foldExpr f acc c) s1)
                elsifs
            )
            mElse
    CaseStmt _ _ e alts ->
        foldl'
            ( \ !a (CaseAlternative chs ss) ->
                foldLocList (foldSeq f) (foldl' (foldChoice f) a chs) ss
            )
            (foldExpr f acc e)
            alts
    LoopStmt _ mScheme ss ->
        foldLocList (foldSeq f) (foldMaybe foldScheme acc mScheme) ss
        where
            foldScheme !a (ForLoop _ dr) = foldDiscreteRange f a dr
            foldScheme !a (WhileLoop e) = foldExpr f a e
    NextStmt _ _ me -> foldMaybe (foldExpr f) acc me
    ExitStmt _ _ me -> foldMaybe (foldExpr f) acc me
    ReturnStmt _ me -> foldMaybe (foldExpr f) acc me
    BreakStmt _ mOn mUse mWhen ->
        foldMaybe
            (foldExpr f)
            ( foldMaybe
                (foldl' (\ !a (BreakElement n e) -> foldExpr f (foldName f a n) e))
                (foldMaybe (foldl' (foldName f)) acc mOn)
                mUse
            )
            mWhen
    SeqSimAssign _ l r mt -> foldMaybe (foldExpr f) (foldExpr f (foldExpr f acc l) r) mt
    SeqBlockStmt _ ds ss -> foldLocList (foldSeq f) (foldLocList (foldDecl f) acc ds) ss
    DeallocateStmt _ n -> foldName f acc n
    CondAnalyzeSeq e s1 elsifs mElse ->
        foldMaybe
            (foldLocList (foldSeq f))
            ( foldl'
                (\ !a (ec, ss) -> foldLocList (foldSeq f) (foldExpr f a ec) ss)
                (foldLocList (foldSeq f) (foldExpr f acc e) s1)
                elsifs
            )
            mElse
    _ -> acc

foldSens :: (a -> Name -> a) -> a -> SensitivityList -> a
foldSens f !acc (SensList ns) = foldl' (foldName f) acc ns
foldSens _ !acc SensAll = acc

foldWf :: (a -> Name -> a) -> a -> WaveformElement -> a
foldWf f !acc (WFElem ve ma) = foldMaybe (foldExpr f) (foldExpr f acc ve) ma
foldWf _ !acc WFElemUnaffected = acc
