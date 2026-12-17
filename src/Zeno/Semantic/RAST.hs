{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.RAST
-- Description : Resolved Abstract Syntax Tree (RAST) representation
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the resolved expression structures (RExpr) used during semantic
-- analysis and directly propagated to the elaboration pipeline.
module Zeno.Semantic.RAST
    ( -- * Resolved Expression Data Types
      RExpr (..)
    , RExprDesc (..)
    , RElementAssociation (..)
    , RCondExprPart (..)
    , RWaveformElement (..)
    , RCondWaveform (..)
    , RSelectWaveform (..)
    , RAssocElem (..)

      -- * Resolved Sequential Statement Data Types
    , RSeqStmt (..)
    , RSeqStmtDesc (..)
    , RCaseAlternative (..)

      -- * Resolved Declaration Data Types
    , RDecl (..)
    , RDeclDesc (..)

      -- * Resolved Concurrent Statement Data Types
    , RConcStmt (..)
    , RConcStmtDesc (..)
    , RSimultaneousStmt (..)
    , RSimCaseAlternative (..)
    , RGenerateBody (..)
    , RGenerateAlternative (..)

      -- * Resolved Design Unit & File Data Types
    , RDesignUnit (..)
    , RDesignFile (..)

      -- * Conversion Combinators
    , exprToRExpr
    , rExprToExpr
    , waveformElementToRWaveformElement
    , rWaveformElementToWaveformElement
    , condWaveformToRCondWaveform
    , rCondWaveformToCondWaveform
    , selectWaveformToRSelectWaveform
    , rSelectWaveformToSelectWaveform
    , assocElemToRAssocElem
    , rAssocElemToAssocElem
    , seqStmtToRSeqStmt
    , rSeqStmtToSeqStmt
    , declToRDecl
    , rDeclToDecl
    , concStmtToRConcStmt
    , rConcStmtToConcStmt
    , designUnitToRDesignUnit
    , rDesignUnitToDesignUnit
    , designFileToRDesignFile
    , rDesignFileToDesignFile
    , untypedRExpr
    )
where

import qualified Data.Map as Map
import qualified Data.Text as T

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp (..)
    , BlockHeader (..)
    , BranchList (..)
    , BreakElement (..)
    , CaseAlternative (..)
    , Choice (..)
    , ConcurrentStmt (..)
    , CondExprPart (..)
    , CondWaveform (..)
    , ConfigItem (..)
    , ContextItem (..)
    , Decl (..)
    , DelayMechanism (..)
    , DesignFile (..)
    , DesignUnit (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , EntityClass (..)
    , EntityNameList (..)
    , EnumLiteral (..)
    , Expr (..)
    , ForceMode (..)
    , GenerateAlternative (..)
    , GenerateBody (..)
    , Ident
    , InstList (..)
    , InstUnit (..)
    , InterfaceDecl (..)
    , IsMatching (..)
    , IterationScheme (..)
    , Literal (..)
    , Located (..)
    , ModeViewElement (..)
    , Name (..)
    , NatureDef (..)
    , Postponed
    , QuantitySource (..)
    , SelectVarExpr (..)
    , SelectWaveform (..)
    , SensitivityList (..)
    , SeqStmt (..)
    , SignalKind (..)
    , SignalList (..)
    , SimCaseAlternative (..)
    , SimultaneousStmt (..)
    , SubnatureInd (..)
    , SubprogSpec (..)
    , SubtypeInd (..)
    , ToleranceGroupElem (..)
    , TypeDef (..)
    , TypeMark (..)
    , UnaryOp (..)
    , WaveformElement (..)
    )
import Zeno.Semantic.Types
    ( RAssocElem (..)
    , RCondExprPart (..)
    , RElementAssociation (..)
    , RExpr (..)
    , RExprDesc (..)
    , ResolutionMap
    , ResolvedBinding (..)
    , VRange (..)
    , VType (..)
    , assocElemToRAssocElem
    , exprToRExpr
    , rAssocElemToAssocElem
    , rExprToExpr
    , untypedRExpr
    )

-- | A resolved waveform element: value, optional delay, or unaffected.
data RWaveformElement
    = RWFElem !RExpr !(Maybe RExpr)
    | RWFElemUnaffected
    deriving (Show, Eq, Ord)

-- | A resolved conditional waveform with waveforms and optional condition expression.
data RCondWaveform = RCondWaveform ![RWaveformElement] !(Maybe RExpr)
    deriving (Show, Eq, Ord)

-- | A resolved selected waveform with waveforms and choices.
data RSelectWaveform = RSelectWaveform ![RWaveformElement] ![Choice]
    deriving (Show, Eq, Ord)

-- | Convert an AST 'WaveformElement' into a resolved 'RWaveformElement'.
waveformElementToRWaveformElement :: ResolutionMap -> WaveformElement -> RWaveformElement
waveformElementToRWaveformElement resMap (WFElem val mDelay) =
    RWFElem (exprToRExpr resMap val) (fmap (exprToRExpr resMap) mDelay)
waveformElementToRWaveformElement _ WFElemUnaffected =
    RWFElemUnaffected

-- | Convert a resolved 'RWaveformElement' back to an AST 'WaveformElement'.
rWaveformElementToWaveformElement :: RWaveformElement -> WaveformElement
rWaveformElementToWaveformElement (RWFElem val mDelay) =
    WFElem (rExprToExpr val) (fmap rExprToExpr mDelay)
rWaveformElementToWaveformElement RWFElemUnaffected =
    WFElemUnaffected

-- | Convert an AST 'CondWaveform' into a resolved 'RCondWaveform'.
condWaveformToRCondWaveform :: ResolutionMap -> CondWaveform -> RCondWaveform
condWaveformToRCondWaveform resMap (CondWaveform wfs mCond) =
    RCondWaveform
        (map (waveformElementToRWaveformElement resMap) wfs)
        (fmap (exprToRExpr resMap) mCond)

-- | Convert a resolved 'RCondWaveform' back to an AST 'CondWaveform'.
rCondWaveformToCondWaveform :: RCondWaveform -> CondWaveform
rCondWaveformToCondWaveform (RCondWaveform wfs mCond) =
    CondWaveform (map rWaveformElementToWaveformElement wfs) (fmap rExprToExpr mCond)

-- | Convert an AST 'SelectWaveform' into a resolved 'RSelectWaveform'.
selectWaveformToRSelectWaveform :: ResolutionMap -> SelectWaveform -> RSelectWaveform
selectWaveformToRSelectWaveform resMap (SelectWaveform wfs chs) =
    RSelectWaveform (map (waveformElementToRWaveformElement resMap) wfs) chs

-- | Convert a resolved 'RSelectWaveform' back to an AST 'SelectWaveform'.
rSelectWaveformToSelectWaveform :: RSelectWaveform -> SelectWaveform
rSelectWaveformToSelectWaveform (RSelectWaveform wfs chs) =
    SelectWaveform (map rWaveformElementToWaveformElement wfs) chs

-- | A resolved sequential statement with its structural description.
data RSeqStmt = RSeqStmt
    { rSeqStmtDesc :: !RSeqStmtDesc
    }
    deriving (Show, Eq, Ord)

-- | A resolved case alternative with typed statements.
data RCaseAlternative = RCaseAlternative ![Choice] ![Located RSeqStmt]
    deriving (Show, Eq, Ord)

-- | Description of a resolved sequential statement.
data RSeqStmtDesc
    = RWaitStmt !(Maybe Ident) !(Maybe SensitivityList) !(Maybe RExpr) !(Maybe RExpr)
    | RAssertStmt !(Maybe Ident) !RExpr !(Maybe RExpr) !(Maybe RExpr)
    | RReportStmt !(Maybe Ident) !RExpr !(Maybe RExpr)
    | RSigAssign !(Maybe Ident) !RExpr !(Maybe DelayMechanism) ![RWaveformElement]
    | RSeqCondAssign !(Maybe Ident) !RExpr !(Maybe DelayMechanism) ![RCondWaveform]
    | RSeqSelectAssign
        !(Maybe Ident)
        !IsMatching
        !RExpr
        !RExpr
        !(Maybe DelayMechanism)
        ![RSelectWaveform]
    | RSeqSelectVarAssign !(Maybe Ident) !IsMatching !RExpr !RExpr ![SelectVarExpr]
    | RForceStmt !(Maybe Ident) !RExpr !RExpr !(Maybe ForceMode)
    | RReleaseStmt !(Maybe Ident) !RExpr !(Maybe ForceMode)
    | RVarAssign !(Maybe Ident) !RExpr !RExpr
    | RCallStmt !(Maybe Ident) !Name ![RAssocElem] ![RAssocElem]
    | RIfStmt
        !(Maybe Ident)
        !IsMatching
        !RExpr
        ![Located RSeqStmt]
        ![(RExpr, [Located RSeqStmt])]
        !(Maybe [Located RSeqStmt])
    | RCaseStmt !(Maybe Ident) !IsMatching !RExpr ![RCaseAlternative]
    | RLoopStmt !(Maybe Ident) !(Maybe IterationScheme) ![Located RSeqStmt]
    | RNextStmt !(Maybe Ident) !(Maybe Ident) !(Maybe RExpr)
    | RExitStmt !(Maybe Ident) !(Maybe Ident) !(Maybe RExpr)
    | RReturnStmt !(Maybe Ident) !(Maybe RExpr)
    | RBreakStmt !(Maybe Ident) !(Maybe [Name]) !(Maybe [BreakElement]) !(Maybe RExpr)
    | RNullStmt !(Maybe Ident)
    | RSeqSimAssign !(Maybe Ident) !RExpr !RExpr !(Maybe RExpr)
    | RSeqBlockStmt !(Maybe Ident) ![Located Decl] ![Located RSeqStmt]
    | RDeallocateStmt !(Maybe Ident) !Name
    | RCondAnalyzeSeq
        !RExpr
        ![Located RSeqStmt]
        ![(RExpr, [Located RSeqStmt])]
        !(Maybe [Located RSeqStmt])
    | RToolDirectiveSeq !Ident !(Maybe T.Text)
    deriving (Show, Eq, Ord)

-- | Convert an AST 'SeqStmt' into a resolved 'RSeqStmt' using the 'ResolutionMap'.
seqStmtToRSeqStmt :: ResolutionMap -> SeqStmt -> RSeqStmt
seqStmtToRSeqStmt resMap stmt = RSeqStmt $ case stmt of
    WaitStmt lbl sens until' for' ->
        RWaitStmt lbl sens (fmap (exprToRExpr resMap) until') (fmap (exprToRExpr resMap) for')
    AssertStmt lbl cond rep sev ->
        RAssertStmt
            lbl
            (exprToRExpr resMap cond)
            (fmap (exprToRExpr resMap) rep)
            (fmap (exprToRExpr resMap) sev)
    ReportStmt lbl rep sev ->
        RReportStmt lbl (exprToRExpr resMap rep) (fmap (exprToRExpr resMap) sev)
    SigAssign lbl target delay wfs ->
        RSigAssign
            lbl
            (exprToRExpr resMap target)
            delay
            (map (waveformElementToRWaveformElement resMap) wfs)
    SeqCondAssign lbl target delay wfs ->
        RSeqCondAssign
            lbl
            (exprToRExpr resMap target)
            delay
            (map (condWaveformToRCondWaveform resMap) wfs)
    SeqSelectAssign lbl match sel target delay wfs ->
        RSeqSelectAssign
            lbl
            match
            (exprToRExpr resMap sel)
            (exprToRExpr resMap target)
            delay
            (map (selectWaveformToRSelectWaveform resMap) wfs)
    SeqSelectVarAssign lbl match sel target exprs ->
        RSeqSelectVarAssign lbl match (exprToRExpr resMap sel) (exprToRExpr resMap target) exprs
    ForceStmt lbl target val mode ->
        RForceStmt lbl (exprToRExpr resMap target) (exprToRExpr resMap val) mode
    ReleaseStmt lbl target mode ->
        RReleaseStmt lbl (exprToRExpr resMap target) mode
    VarAssign lbl target expr ->
        RVarAssign lbl (exprToRExpr resMap target) (exprToRExpr resMap expr)
    CallStmt lbl name gargs args ->
        RCallStmt
            lbl
            name
            (map (assocElemToRAssocElem resMap) gargs)
            (map (assocElemToRAssocElem resMap) args)
    IfStmt lbl match cond thens elsifs elses ->
        RIfStmt
            lbl
            match
            (exprToRExpr resMap cond)
            (map (fmap (seqStmtToRSeqStmt resMap)) thens)
            [ (exprToRExpr resMap c, map (fmap (seqStmtToRSeqStmt resMap)) stmts)
            | (c, stmts) <- elsifs
            ]
            (fmap (map (fmap (seqStmtToRSeqStmt resMap))) elses)
    CaseStmt lbl match expr alts ->
        RCaseStmt
            lbl
            match
            (exprToRExpr resMap expr)
            [ RCaseAlternative chs (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
            | CaseAlternative chs stmts <- alts
            ]
    LoopStmt lbl scheme stmts ->
        RLoopStmt lbl scheme (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
    NextStmt lbl target cond ->
        RNextStmt lbl target (fmap (exprToRExpr resMap) cond)
    ExitStmt lbl target cond ->
        RExitStmt lbl target (fmap (exprToRExpr resMap) cond)
    ReturnStmt lbl expr ->
        RReturnStmt lbl (fmap (exprToRExpr resMap) expr)
    BreakStmt lbl on use when ->
        RBreakStmt lbl on use (fmap (exprToRExpr resMap) when)
    NullStmt lbl ->
        RNullStmt lbl
    SeqSimAssign lbl e1 e2 e3 ->
        RSeqSimAssign
            lbl
            (exprToRExpr resMap e1)
            (exprToRExpr resMap e2)
            (fmap (exprToRExpr resMap) e3)
    SeqBlockStmt lbl decls stmts ->
        RSeqBlockStmt lbl decls (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
    DeallocateStmt lbl name ->
        RDeallocateStmt lbl name
    CondAnalyzeSeq cond thens elsifs elses ->
        RCondAnalyzeSeq
            (exprToRExpr resMap cond)
            (map (fmap (seqStmtToRSeqStmt resMap)) thens)
            [ (exprToRExpr resMap c, map (fmap (seqStmtToRSeqStmt resMap)) stmts)
            | (c, stmts) <- elsifs
            ]
            (fmap (map (fmap (seqStmtToRSeqStmt resMap))) elses)
    ToolDirectiveSeq dir txt ->
        RToolDirectiveSeq dir txt

-- | Convert a resolved 'RSeqStmt' back to an AST 'SeqStmt'.
rSeqStmtToSeqStmt :: RSeqStmt -> SeqStmt
rSeqStmtToSeqStmt (RSeqStmt desc) = case desc of
    RWaitStmt lbl sens until' for' ->
        WaitStmt lbl sens (fmap rExprToExpr until') (fmap rExprToExpr for')
    RAssertStmt lbl cond rep sev ->
        AssertStmt lbl (rExprToExpr cond) (fmap rExprToExpr rep) (fmap rExprToExpr sev)
    RReportStmt lbl rep sev ->
        ReportStmt lbl (rExprToExpr rep) (fmap rExprToExpr sev)
    RSigAssign lbl target delay wfs ->
        SigAssign lbl (rExprToExpr target) delay (map rWaveformElementToWaveformElement wfs)
    RSeqCondAssign lbl target delay wfs ->
        SeqCondAssign lbl (rExprToExpr target) delay (map rCondWaveformToCondWaveform wfs)
    RSeqSelectAssign lbl match sel target delay wfs ->
        SeqSelectAssign
            lbl
            match
            (rExprToExpr sel)
            (rExprToExpr target)
            delay
            (map rSelectWaveformToSelectWaveform wfs)
    RSeqSelectVarAssign lbl match sel target exprs ->
        SeqSelectVarAssign lbl match (rExprToExpr sel) (rExprToExpr target) exprs
    RForceStmt lbl target val mode ->
        ForceStmt lbl (rExprToExpr target) (rExprToExpr val) mode
    RReleaseStmt lbl target mode ->
        ReleaseStmt lbl (rExprToExpr target) mode
    RVarAssign lbl target expr ->
        VarAssign lbl (rExprToExpr target) (rExprToExpr expr)
    RCallStmt lbl name gargs args ->
        CallStmt lbl name (map rAssocElemToAssocElem gargs) (map rAssocElemToAssocElem args)
    RIfStmt lbl match cond thens elsifs elses ->
        IfStmt
            lbl
            match
            (rExprToExpr cond)
            (map (fmap rSeqStmtToSeqStmt) thens)
            [(rExprToExpr c, map (fmap rSeqStmtToSeqStmt) stmts) | (c, stmts) <- elsifs]
            (fmap (map (fmap rSeqStmtToSeqStmt)) elses)
    RCaseStmt lbl match expr alts ->
        CaseStmt
            lbl
            match
            (rExprToExpr expr)
            [ CaseAlternative chs (map (fmap rSeqStmtToSeqStmt) stmts)
            | RCaseAlternative chs stmts <- alts
            ]
    RLoopStmt lbl scheme stmts ->
        LoopStmt lbl scheme (map (fmap rSeqStmtToSeqStmt) stmts)
    RNextStmt lbl target cond ->
        NextStmt lbl target (fmap rExprToExpr cond)
    RExitStmt lbl target cond ->
        ExitStmt lbl target (fmap rExprToExpr cond)
    RReturnStmt lbl expr ->
        ReturnStmt lbl (fmap rExprToExpr expr)
    RBreakStmt lbl on use when ->
        BreakStmt lbl on use (fmap rExprToExpr when)
    RNullStmt lbl ->
        NullStmt lbl
    RSeqSimAssign lbl e1 e2 e3 ->
        SeqSimAssign lbl (rExprToExpr e1) (rExprToExpr e2) (fmap rExprToExpr e3)
    RSeqBlockStmt lbl decls stmts ->
        SeqBlockStmt lbl decls (map (fmap rSeqStmtToSeqStmt) stmts)
    RDeallocateStmt lbl name ->
        DeallocateStmt lbl name
    RCondAnalyzeSeq cond thens elsifs elses ->
        CondAnalyzeSeq
            (rExprToExpr cond)
            (map (fmap rSeqStmtToSeqStmt) thens)
            [(rExprToExpr c, map (fmap rSeqStmtToSeqStmt) stmts) | (c, stmts) <- elsifs]
            (fmap (map (fmap rSeqStmtToSeqStmt)) elses)
    RToolDirectiveSeq dir txt ->
        ToolDirectiveSeq dir txt

-- | A resolved declaration with its structural description.
data RDecl = RDecl
    { rDeclDesc :: !RDeclDesc
    }
    deriving (Show, Eq, Ord)

-- | Description of a resolved declaration.
data RDeclDesc
    = RSigDecl ![Ident] !SubtypeInd !(Maybe SignalKind) !(Maybe RExpr)
    | RVarDecl ![Ident] !SubtypeInd !(Maybe RExpr)
    | RSharedVarDecl ![Ident] !SubtypeInd !(Maybe RExpr)
    | RConstDecl ![Ident] !SubtypeInd !(Maybe RExpr)
    | RFileDecl ![Ident] !SubtypeInd !(Maybe RExpr) !(Maybe RExpr)
    | RAliasDecl !Name !(Maybe SubtypeInd) !Name
    | RAttributeDecl !Ident !TypeMark
    | RAttributeSpec !Ident !EntityNameList !EntityClass !RExpr
    | RGenericTypeDecl !Ident
    | RGenericSubprogDecl !SubprogSpec !(Maybe Name)
    | RGenericPkgDecl !Ident !Name ![RAssocElem]
    | RTypeDecl !Ident !TypeDef
    | RIncompleteTypeDecl !Ident
    | RSubtypeDecl !Ident !SubtypeInd
    | RSubprogDecl !SubprogSpec
    | RSubprogBody !SubprogSpec ![Located RDecl] ![Located RSeqStmt]
    | RSubprogInst !Ident !Name ![RAssocElem]
    | RPkgDecl !Ident !(Maybe [Located InterfaceDecl]) ![Located RDecl]
    | RPkgBody !Ident ![Located RDecl]
    | RPkgInst !Ident !Name ![RAssocElem]
    | RCompDecl !Ident ![Located InterfaceDecl] ![Located InterfaceDecl]
    | RConfigurationSpec !InstList !Name !InstUnit ![RAssocElem] ![RAssocElem]
    | RUseDecl ![Name]
    | RModeViewDecl !Ident !Name ![ModeViewElement]
    | RGroupTemplateDecl !Ident ![EntityClass] !Bool
    | RGroupDecl !Ident !Name ![Name]
    | RDisconnectSpec !SignalList !TypeMark !RExpr
    | RCondAnalyzeDecl !RExpr ![Located RDecl] ![(RExpr, [Located RDecl])] !(Maybe [Located RDecl])
    | RToolDirectiveDecl !Ident !(Maybe T.Text)
    | RTerminalDecl ![Ident] !SubnatureInd
    | RFreeQuantityDecl ![Ident] !SubtypeInd !(Maybe RExpr) !(Maybe RExpr) !(Maybe RExpr)
    | RBranchQuantityDecl !(Maybe BranchList) !(Maybe BranchList) !Name !(Maybe Name)
    | RSourceQuantityDecl ![Ident] !SubtypeInd !QuantitySource
    | RNatureDecl !Ident !NatureDef
    | RSubnatureDecl !Ident !SubnatureInd
    | RToleranceGroupDecl !Ident ![ToleranceGroupElem]
    | RStepLimitDecl !Name !RExpr
    | RPropertyDecl !Ident
    | RSequenceDecl !Ident
    deriving (Show, Eq, Ord)

-- | Convert an AST 'Decl' into a resolved 'RDecl' using the 'ResolutionMap'.
declToRDecl :: ResolutionMap -> Decl -> RDecl
declToRDecl resMap decl = RDecl $ case decl of
    SigDecl ids st k me -> RSigDecl ids st k (fmap (exprToRExpr resMap) me)
    VarDecl ids st me -> RVarDecl ids st (fmap (exprToRExpr resMap) me)
    SharedVarDecl ids st me -> RSharedVarDecl ids st (fmap (exprToRExpr resMap) me)
    ConstDecl ids st me -> RConstDecl ids st (fmap (exprToRExpr resMap) me)
    FileDecl ids st me1 me2 ->
        RFileDecl ids st (fmap (exprToRExpr resMap) me1) (fmap (exprToRExpr resMap) me2)
    AliasDecl n mst tn -> RAliasDecl n mst tn
    AttributeDecl id' tm -> RAttributeDecl id' tm
    AttributeSpec id' enl ec e -> RAttributeSpec id' enl ec (exprToRExpr resMap e)
    GenericTypeDecl id' -> RGenericTypeDecl id'
    GenericSubprogDecl spec mn -> RGenericSubprogDecl spec mn
    GenericPkgDecl id' n args -> RGenericPkgDecl id' n (map (assocElemToRAssocElem resMap) args)
    TypeDecl id' td -> RTypeDecl id' td
    IncompleteTypeDecl id' -> RIncompleteTypeDecl id'
    SubtypeDecl id' st -> RSubtypeDecl id' st
    SubprogDecl spec -> RSubprogDecl spec
    SubprogBody spec decls stmts ->
        RSubprogBody
            spec
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
    SubprogInst id' n args -> RSubprogInst id' n (map (assocElemToRAssocElem resMap) args)
    PkgDecl id' mides decls ->
        RPkgDecl id' mides (map (fmap (declToRDecl resMap)) decls)
    PkgBody id' decls ->
        RPkgBody id' (map (fmap (declToRDecl resMap)) decls)
    PkgInst id' n args -> RPkgInst id' n (map (assocElemToRAssocElem resMap) args)
    CompDecl id' gports pports -> RCompDecl id' gports pports
    ConfigurationSpec il n u g p ->
        RConfigurationSpec
            il
            n
            u
            (map (assocElemToRAssocElem resMap) g)
            (map (assocElemToRAssocElem resMap) p)
    UseDecl names -> RUseDecl names
    ModeViewDecl id' n mve -> RModeViewDecl id' n mve
    GroupTemplateDecl id' ecs hasBox -> RGroupTemplateDecl id' ecs hasBox
    GroupDecl id' n names -> RGroupDecl id' n names
    DisconnectSpec sl tm e -> RDisconnectSpec sl tm (exprToRExpr resMap e)
    CondAnalyzeDecl cond decls elsifs mel ->
        RCondAnalyzeDecl
            (exprToRExpr resMap cond)
            (map (fmap (declToRDecl resMap)) decls)
            [(exprToRExpr resMap c, map (fmap (declToRDecl resMap)) ds) | (c, ds) <- elsifs]
            (fmap (map (fmap (declToRDecl resMap))) mel)
    ToolDirectiveDecl id' mt -> RToolDirectiveDecl id' mt
    TerminalDecl ids sn -> RTerminalDecl ids sn
    FreeQuantityDecl ids st me1 me2 me3 ->
        RFreeQuantityDecl
            ids
            st
            (fmap (exprToRExpr resMap) me1)
            (fmap (exprToRExpr resMap) me2)
            (fmap (exprToRExpr resMap) me3)
    BranchQuantityDecl ma mt p mm -> RBranchQuantityDecl ma mt p mm
    SourceQuantityDecl ids st qs -> RSourceQuantityDecl ids st qs
    NatureDecl id' ndef -> RNatureDecl id' ndef
    SubnatureDecl id' sn -> RSubnatureDecl id' sn
    ToleranceGroupDecl id' tgs -> RToleranceGroupDecl id' tgs
    StepLimitDecl n e -> RStepLimitDecl n (exprToRExpr resMap e)
    PropertyDecl id' -> RPropertyDecl id'
    SequenceDecl id' -> RSequenceDecl id'

-- | Convert a resolved 'RDecl' back to an AST 'Decl'.
rDeclToDecl :: RDecl -> Decl
rDeclToDecl (RDecl desc) = case desc of
    RSigDecl ids st k me -> SigDecl ids st k (fmap rExprToExpr me)
    RVarDecl ids st me -> VarDecl ids st (fmap rExprToExpr me)
    RSharedVarDecl ids st me -> SharedVarDecl ids st (fmap rExprToExpr me)
    RConstDecl ids st me -> ConstDecl ids st (fmap rExprToExpr me)
    RFileDecl ids st me1 me2 -> FileDecl ids st (fmap rExprToExpr me1) (fmap rExprToExpr me2)
    RAliasDecl n mst tn -> AliasDecl n mst tn
    RAttributeDecl id' tm -> AttributeDecl id' tm
    RAttributeSpec id' enl ec e -> AttributeSpec id' enl ec (rExprToExpr e)
    RGenericTypeDecl id' -> GenericTypeDecl id'
    RGenericSubprogDecl spec mn -> GenericSubprogDecl spec mn
    RGenericPkgDecl id' n args -> GenericPkgDecl id' n (map rAssocElemToAssocElem args)
    RTypeDecl id' td -> TypeDecl id' td
    RIncompleteTypeDecl id' -> IncompleteTypeDecl id'
    RSubtypeDecl id' st -> SubtypeDecl id' st
    RSubprogDecl spec -> SubprogDecl spec
    RSubprogBody spec decls stmts ->
        SubprogBody
            spec
            (map (fmap rDeclToDecl) decls)
            (map (fmap rSeqStmtToSeqStmt) stmts)
    RSubprogInst id' n args -> SubprogInst id' n (map rAssocElemToAssocElem args)
    RPkgDecl id' mides decls ->
        PkgDecl id' mides (map (fmap rDeclToDecl) decls)
    RPkgBody id' decls ->
        PkgBody id' (map (fmap rDeclToDecl) decls)
    RPkgInst id' n args -> PkgInst id' n (map rAssocElemToAssocElem args)
    RCompDecl id' gports pports -> CompDecl id' gports pports
    RConfigurationSpec il n u g p ->
        ConfigurationSpec il n u (map rAssocElemToAssocElem g) (map rAssocElemToAssocElem p)
    RUseDecl names -> UseDecl names
    RModeViewDecl id' n mve -> ModeViewDecl id' n mve
    RGroupTemplateDecl id' ecs hasBox -> GroupTemplateDecl id' ecs hasBox
    RGroupDecl id' n names -> GroupDecl id' n names
    RDisconnectSpec sl tm e -> DisconnectSpec sl tm (rExprToExpr e)
    RCondAnalyzeDecl cond decls elsifs mel ->
        CondAnalyzeDecl
            (rExprToExpr cond)
            (map (fmap rDeclToDecl) decls)
            [(rExprToExpr c, map (fmap rDeclToDecl) ds) | (c, ds) <- elsifs]
            (fmap (map (fmap rDeclToDecl)) mel)
    RToolDirectiveDecl id' mt -> ToolDirectiveDecl id' mt
    RTerminalDecl ids sn -> TerminalDecl ids sn
    RFreeQuantityDecl ids st me1 me2 me3 ->
        FreeQuantityDecl ids st (fmap rExprToExpr me1) (fmap rExprToExpr me2) (fmap rExprToExpr me3)
    RBranchQuantityDecl ma mt p mm -> BranchQuantityDecl ma mt p mm
    RSourceQuantityDecl ids st qs -> SourceQuantityDecl ids st qs
    RNatureDecl id' ndef -> NatureDecl id' ndef
    RSubnatureDecl id' sn -> SubnatureDecl id' sn
    RToleranceGroupDecl id' tgs -> ToleranceGroupDecl id' tgs
    RStepLimitDecl n e -> StepLimitDecl n (rExprToExpr e)
    RPropertyDecl id' -> PropertyDecl id'
    RSequenceDecl id' -> SequenceDecl id'

-- | A resolved concurrent statement with its structural description.
data RConcStmt = RConcStmt
    { rConcStmtDesc :: !RConcStmtDesc
    }
    deriving (Show, Eq, Ord)

-- | Description of a resolved generate body.
data RGenerateBody
    = RGenFor !Ident !DiscreteRange ![Located RDecl] ![Located RConcStmt]
    | RGenIf
        ![(RExpr, [Located RDecl], [Located RConcStmt])]
        !(Maybe ([Located RDecl], [Located RConcStmt]))
    | RGenCase !IsMatching !RExpr ![RGenerateAlternative]
    deriving (Show, Eq, Ord)

-- | Description of a resolved generate alternative.
data RGenerateAlternative
    = RGenerateAlternative ![Choice] ![Located RDecl] ![Located RConcStmt]
    deriving (Show, Eq, Ord)

-- | Description of a resolved concurrent statement.
data RConcStmtDesc
    = RProcessStmt
        !Postponed
        !(Maybe Ident)
        !(Maybe SensitivityList)
        ![Located RDecl]
        ![Located RSeqStmt]
    | RConcSigAssign !Postponed !(Maybe Ident) !RExpr !(Maybe DelayMechanism) ![RWaveformElement]
    | RCondSigAssign !Postponed !(Maybe Ident) !RExpr !(Maybe DelayMechanism) ![RCondWaveform]
    | RSelectSigAssign
        !Postponed
        !IsMatching
        !(Maybe Ident)
        !RExpr
        !RExpr
        !(Maybe DelayMechanism)
        ![RSelectWaveform]
    | RInstStmt !(Maybe Ident) !InstUnit ![RAssocElem] ![RAssocElem]
    | RGenerateStmt !(Maybe Ident) !RGenerateBody
    | RBlockStmt !(Maybe Ident) !(Maybe RExpr) !BlockHeader ![Located RDecl] ![Located RConcStmt]
    | RConcAssertStmt !Postponed !(Maybe Ident) !RExpr !(Maybe RExpr) !(Maybe RExpr)
    | RConcCallStmt !Postponed !(Maybe Ident) !Name ![RAssocElem] ![RAssocElem]
    | RConcNull !(Maybe Ident)
    | RCondAnalyzeConc
        !RExpr
        ![Located RConcStmt]
        ![(RExpr, [Located RConcStmt])]
        !(Maybe [Located RConcStmt])
    | RToolDirectiveConc !Ident !(Maybe T.Text)
    | RConcBreakStmt !(Maybe Ident) !(Maybe [Name]) !(Maybe [BreakElement]) !(Maybe RExpr)
    | RSimultaneousStmt ![RSimultaneousStmt]
    | RConcLDecl !(Located RDecl)
    deriving (Show, Eq, Ord)

-- | A resolved VHDL-AMS simultaneous case alternative.
data RSimCaseAlternative = RSimCaseAlternative ![Choice] ![RSimultaneousStmt]
    deriving (Show, Eq, Ord)

-- | A resolved VHDL-AMS simultaneous statement.
data RSimultaneousStmt
    = RSimEquExpr !(Maybe Ident) !RExpr !RExpr !(Maybe RExpr)
    | RSimProcedural !(Maybe Ident) !(Maybe SensitivityList) ![Located RDecl] ![Located RSeqStmt]
    | RSimIf
        !(Maybe Ident)
        !IsMatching
        !RExpr
        ![RSimultaneousStmt]
        ![(RExpr, [RSimultaneousStmt])]
        !(Maybe [RSimultaneousStmt])
    | RSimCase !(Maybe Ident) !IsMatching !RExpr ![RSimCaseAlternative]
    | RSimLimit !(Maybe Ident) !RExpr !RExpr
    | RSimNull !(Maybe Ident)
    deriving (Show, Eq, Ord)

-- | Convert an AST 'SimultaneousStmt' into a resolved 'RSimultaneousStmt'.
simStmtToRSimStmt :: ResolutionMap -> SimultaneousStmt -> RSimultaneousStmt
simStmtToRSimStmt resMap stmt = case stmt of
    SimEquExpr lbl lhs rhs mtol ->
        RSimEquExpr
            lbl
            (exprToRExpr resMap lhs)
            (exprToRExpr resMap rhs)
            (fmap (exprToRExpr resMap) mtol)
    SimProcedural lbl msens decls stmts ->
        RSimProcedural
            lbl
            msens
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
    SimIf lbl im cond tStmts elsifs mElse ->
        RSimIf
            lbl
            im
            (exprToRExpr resMap cond)
            (map (simStmtToRSimStmt resMap) tStmts)
            [(exprToRExpr resMap c, map (simStmtToRSimStmt resMap) ss) | (c, ss) <- elsifs]
            (fmap (map (simStmtToRSimStmt resMap)) mElse)
    SimCase lbl im expr alts ->
        RSimCase
            lbl
            im
            (exprToRExpr resMap expr)
            [ RSimCaseAlternative cs (map (simStmtToRSimStmt resMap) ss)
            | SimCaseAlternative cs ss <- alts
            ]
    SimLimit lbl qExpr limExpr ->
        RSimLimit lbl (exprToRExpr resMap qExpr) (exprToRExpr resMap limExpr)
    SimNull lbl -> RSimNull lbl

-- | Convert a resolved 'RSimultaneousStmt' back to an AST 'SimultaneousStmt'.
rSimStmtToSimStmt :: RSimultaneousStmt -> SimultaneousStmt
rSimStmtToSimStmt stmt = case stmt of
    RSimEquExpr lbl lhs rhs mtol ->
        SimEquExpr lbl (rExprToExpr lhs) (rExprToExpr rhs) (fmap rExprToExpr mtol)
    RSimProcedural lbl msens decls stmts ->
        SimProcedural lbl msens (map (fmap rDeclToDecl) decls) (map (fmap rSeqStmtToSeqStmt) stmts)
    RSimIf lbl im cond tStmts elsifs mElse ->
        SimIf
            lbl
            im
            (rExprToExpr cond)
            (map rSimStmtToSimStmt tStmts)
            [(rExprToExpr c, map rSimStmtToSimStmt ss) | (c, ss) <- elsifs]
            (fmap (map rSimStmtToSimStmt) mElse)
    RSimCase lbl im expr alts ->
        SimCase
            lbl
            im
            (rExprToExpr expr)
            [SimCaseAlternative cs (map rSimStmtToSimStmt ss) | RSimCaseAlternative cs ss <- alts]
    RSimLimit lbl qExpr limExpr ->
        SimLimit lbl (rExprToExpr qExpr) (rExprToExpr limExpr)
    RSimNull lbl -> SimNull lbl

-- | Convert an AST 'GenerateBody' into a resolved 'RGenerateBody'.
genBodyToRGenBody :: ResolutionMap -> GenerateBody -> RGenerateBody
genBodyToRGenBody resMap body = case body of
    GenFor id' dr decls stmts ->
        RGenFor
            id'
            dr
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (concStmtToRConcStmt resMap)) stmts)
    GenIf branches melse ->
        RGenIf
            [ ( exprToRExpr resMap c
              , map (fmap (declToRDecl resMap)) ds
              , map (fmap (concStmtToRConcStmt resMap)) ss
              )
            | (c, ds, ss) <- branches
            ]
            ( fmap
                ( \(ds, ss) ->
                    (map (fmap (declToRDecl resMap)) ds, map (fmap (concStmtToRConcStmt resMap)) ss)
                )
                melse
            )
    GenCase isMatch expr alts ->
        RGenCase
            isMatch
            (exprToRExpr resMap expr)
            [ RGenerateAlternative
                chs
                (map (fmap (declToRDecl resMap)) ds)
                (map (fmap (concStmtToRConcStmt resMap)) ss)
            | GenerateAlternative chs ds ss <- alts
            ]

-- | Convert a resolved 'RGenerateBody' back to an AST 'GenerateBody'.
rGenBodyToGenBody :: RGenerateBody -> GenerateBody
rGenBodyToGenBody body = case body of
    RGenFor id' dr decls stmts ->
        GenFor id' dr (map (fmap rDeclToDecl) decls) (map (fmap rConcStmtToConcStmt) stmts)
    RGenIf branches melse ->
        GenIf
            [ (rExprToExpr c, map (fmap rDeclToDecl) ds, map (fmap rConcStmtToConcStmt) ss)
            | (c, ds, ss) <- branches
            ]
            ( fmap
                (\(ds, ss) -> (map (fmap rDeclToDecl) ds, map (fmap rConcStmtToConcStmt) ss))
                melse
            )
    RGenCase isMatch expr alts ->
        GenCase
            isMatch
            (rExprToExpr expr)
            [ GenerateAlternative
                chs
                (map (fmap rDeclToDecl) ds)
                (map (fmap rConcStmtToConcStmt) ss)
            | RGenerateAlternative chs ds ss <- alts
            ]

-- | Convert an AST 'ConcurrentStmt' into a resolved 'RConcStmt' using the 'ResolutionMap'.
concStmtToRConcStmt :: ResolutionMap -> ConcurrentStmt -> RConcStmt
concStmtToRConcStmt resMap stmt = RConcStmt $ case stmt of
    ProcessStmt p lbl sens decls stmts ->
        RProcessStmt
            p
            lbl
            sens
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (seqStmtToRSeqStmt resMap)) stmts)
    ConcSigAssign p lbl tgt dm wfs ->
        RConcSigAssign
            p
            lbl
            (exprToRExpr resMap tgt)
            dm
            (map (waveformElementToRWaveformElement resMap) wfs)
    CondSigAssign p lbl tgt dm cwfs ->
        RCondSigAssign
            p
            lbl
            (exprToRExpr resMap tgt)
            dm
            (map (condWaveformToRCondWaveform resMap) cwfs)
    SelectSigAssign p m lbl sel tgt dm swfs ->
        RSelectSigAssign
            p
            m
            lbl
            (exprToRExpr resMap sel)
            (exprToRExpr resMap tgt)
            dm
            (map (selectWaveformToRSelectWaveform resMap) swfs)
    InstStmt lbl u g p ->
        RInstStmt
            lbl
            u
            (map (assocElemToRAssocElem resMap) g)
            (map (assocElemToRAssocElem resMap) p)
    GenerateStmt lbl body ->
        RGenerateStmt lbl (genBodyToRGenBody resMap body)
    BlockStmt lbl mg bh decls stmts ->
        RBlockStmt
            lbl
            (fmap (exprToRExpr resMap) mg)
            bh
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (concStmtToRConcStmt resMap)) stmts)
    ConcAssertStmt p lbl cond msg sev ->
        RConcAssertStmt
            p
            lbl
            (exprToRExpr resMap cond)
            (fmap (exprToRExpr resMap) msg)
            (fmap (exprToRExpr resMap) sev)
    ConcCallStmt p lbl n g a ->
        RConcCallStmt
            p
            lbl
            n
            (map (assocElemToRAssocElem resMap) g)
            (map (assocElemToRAssocElem resMap) a)
    ConcNull lbl ->
        RConcNull lbl
    CondAnalyzeConc cond stmts elsifs mel ->
        RCondAnalyzeConc
            (exprToRExpr resMap cond)
            (map (fmap (concStmtToRConcStmt resMap)) stmts)
            [(exprToRExpr resMap c, map (fmap (concStmtToRConcStmt resMap)) ss) | (c, ss) <- elsifs]
            (fmap (map (fmap (concStmtToRConcStmt resMap))) mel)
    ToolDirectiveConc id' mt ->
        RToolDirectiveConc id' mt
    ConcBreakStmt lbl on use when ->
        RConcBreakStmt lbl on use (fmap (exprToRExpr resMap) when)
    SimultaneousStmt stmts ->
        RSimultaneousStmt (map (simStmtToRSimStmt resMap) stmts)
    ConcLDecl d ->
        RConcLDecl (fmap (declToRDecl resMap) d)

-- | Convert a resolved 'RConcStmt' back to an AST 'ConcurrentStmt'.
rConcStmtToConcStmt :: RConcStmt -> ConcurrentStmt
rConcStmtToConcStmt (RConcStmt desc) = case desc of
    RProcessStmt p lbl sens decls stmts ->
        ProcessStmt
            p
            lbl
            sens
            (map (fmap rDeclToDecl) decls)
            (map (fmap rSeqStmtToSeqStmt) stmts)
    RConcSigAssign p lbl tgt dm wfs ->
        ConcSigAssign p lbl (rExprToExpr tgt) dm (map rWaveformElementToWaveformElement wfs)
    RCondSigAssign p lbl tgt dm cwfs ->
        CondSigAssign p lbl (rExprToExpr tgt) dm (map rCondWaveformToCondWaveform cwfs)
    RSelectSigAssign p m lbl sel tgt dm swfs ->
        SelectSigAssign
            p
            m
            lbl
            (rExprToExpr sel)
            (rExprToExpr tgt)
            dm
            (map rSelectWaveformToSelectWaveform swfs)
    RInstStmt lbl u g p ->
        InstStmt lbl u (map rAssocElemToAssocElem g) (map rAssocElemToAssocElem p)
    RGenerateStmt lbl body ->
        GenerateStmt lbl (rGenBodyToGenBody body)
    RBlockStmt lbl mg bh decls stmts ->
        BlockStmt
            lbl
            (fmap rExprToExpr mg)
            bh
            (map (fmap rDeclToDecl) decls)
            (map (fmap rConcStmtToConcStmt) stmts)
    RConcAssertStmt p lbl cond msg sev ->
        ConcAssertStmt
            p
            lbl
            (rExprToExpr cond)
            (fmap rExprToExpr msg)
            (fmap rExprToExpr sev)
    RConcCallStmt p lbl n g a ->
        ConcCallStmt p lbl n (map rAssocElemToAssocElem g) (map rAssocElemToAssocElem a)
    RConcNull lbl ->
        ConcNull lbl
    RCondAnalyzeConc cond stmts elsifs mel ->
        CondAnalyzeConc
            (rExprToExpr cond)
            (map (fmap rConcStmtToConcStmt) stmts)
            [(rExprToExpr c, map (fmap rConcStmtToConcStmt) ss) | (c, ss) <- elsifs]
            (fmap (map (fmap rConcStmtToConcStmt)) mel)
    RToolDirectiveConc id' mt ->
        ToolDirectiveConc id' mt
    RConcBreakStmt lbl on use when ->
        ConcBreakStmt lbl on use (fmap rExprToExpr when)
    RSimultaneousStmt stmts ->
        SimultaneousStmt (map rSimStmtToSimStmt stmts)
    RConcLDecl d ->
        ConcLDecl (fmap rDeclToDecl d)

-- | A resolved design unit.
data RDesignUnit
    = REntityDecl
        !Ident
        ![Located InterfaceDecl]
        ![Located InterfaceDecl]
        ![Located RDecl]
        ![Located RConcStmt]
    | RArchBody !Ident !Ident ![Located RDecl] ![Located RConcStmt]
    | RPackageDecl !Ident !(Maybe [Located InterfaceDecl]) ![Located RDecl]
    | RPackageBody !Ident ![Located RDecl]
    | RPackageInst !Ident !Name ![RAssocElem]
    | RContextDecl !Ident ![Located ContextItem]
    | RConfigurationDecl !Ident !Name ![Located RDecl] ![Located ConfigItem]
    | RCtxItem !(Located ContextItem)
    | RLDecl !(Located RDecl)
    deriving (Show, Eq, Ord)

-- | Top-level file containing multiple resolved design units.
data RDesignFile = RDesignFile ![Located RDesignUnit]
    deriving (Show, Eq, Ord)

-- | Convert an AST 'DesignUnit' into a resolved 'RDesignUnit' using the 'ResolutionMap'.
designUnitToRDesignUnit :: ResolutionMap -> DesignUnit -> RDesignUnit
designUnitToRDesignUnit resMap unit = case unit of
    EntityDecl id' g p decls stmts ->
        REntityDecl
            id'
            g
            p
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (concStmtToRConcStmt resMap)) stmts)
    ArchBody aid eid decls stmts ->
        RArchBody
            aid
            eid
            (map (fmap (declToRDecl resMap)) decls)
            (map (fmap (concStmtToRConcStmt resMap)) stmts)
    PackageDecl id' mg decls ->
        RPackageDecl id' mg (map (fmap (declToRDecl resMap)) decls)
    PackageBody id' decls ->
        RPackageBody id' (map (fmap (declToRDecl resMap)) decls)
    PackageInst id' n g ->
        RPackageInst id' n (map (assocElemToRAssocElem resMap) g)
    ContextDecl id' items ->
        RContextDecl id' items
    ConfigurationDecl id' n decls configs ->
        RConfigurationDecl id' n (map (fmap (declToRDecl resMap)) decls) configs
    CtxItem item ->
        RCtxItem item
    LDecl d ->
        RLDecl (fmap (declToRDecl resMap) d)

-- | Convert a resolved 'RDesignUnit' back to an AST 'DesignUnit'.
rDesignUnitToDesignUnit :: RDesignUnit -> DesignUnit
rDesignUnitToDesignUnit unit = case unit of
    REntityDecl id' g p decls stmts ->
        EntityDecl
            id'
            g
            p
            (map (fmap rDeclToDecl) decls)
            (map (fmap rConcStmtToConcStmt) stmts)
    RArchBody aid eid decls stmts ->
        ArchBody
            aid
            eid
            (map (fmap rDeclToDecl) decls)
            (map (fmap rConcStmtToConcStmt) stmts)
    RPackageDecl id' mg decls ->
        PackageDecl id' mg (map (fmap rDeclToDecl) decls)
    RPackageBody id' decls ->
        PackageBody id' (map (fmap rDeclToDecl) decls)
    RPackageInst id' n g ->
        PackageInst id' n (map rAssocElemToAssocElem g)
    RContextDecl id' items ->
        ContextDecl id' items
    RConfigurationDecl id' n decls configs ->
        ConfigurationDecl id' n (map (fmap rDeclToDecl) decls) configs
    RCtxItem item ->
        CtxItem item
    RLDecl d ->
        LDecl (fmap rDeclToDecl d)

-- | Convert an AST 'DesignFile' into a resolved 'RDesignFile' using the 'ResolutionMap'.
designFileToRDesignFile :: ResolutionMap -> DesignFile -> RDesignFile
designFileToRDesignFile resMap (DesignFile units) =
    RDesignFile (map (fmap (designUnitToRDesignUnit resMap)) units)

-- | Convert a resolved 'RDesignFile' back to an AST 'DesignFile'.
rDesignFileToDesignFile :: RDesignFile -> DesignFile
rDesignFileToDesignFile (RDesignFile units) =
    DesignFile (map (fmap rDesignUnitToDesignUnit) units)
