{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Zeno.Semantic.Decorator
-- Description : Decorator for VHDL AST nodes with fresh annotations.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module decorates expression and name nodes in the VHDL AST with unique,
-- auto-incremented integer identifiers to support semantic analysis.
module Zeno.Semantic.Decorator
    ( decorateDesignFile
    )
where

import Control.Monad.State (State, get, put, runState)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM)

import Zeno.Frontend.AST
    ( DesignFile (..)
    , DesignUnit (..)
    , Located (..)
    )
import qualified Zeno.Frontend.AST as AST

-- | Decorate a design file by annotating all expressions and names with
-- unique identifiers starting from 1.
decorateDesignFile :: DesignFile -> DesignFile
decorateDesignFile (DesignFile units) = DesignFile units'
    where
        (units', _) = runState (mapM decorateLocatedUnit units) 1

-- | The decorator monad.
type Decorator a = State Int a

-- | Generates a fresh unique identifier.
freshId :: Decorator Int
freshId = do
    i <- get
    put (i + 1)
    return i

-- | Recursively decorate an expression.
decExpr :: AST.Expr -> Decorator AST.Expr
decExpr (AST.EAnnotated _ e) = decExpr e
decExpr e = do
    e' <- decExprDesc e
    i <- freshId
    return (AST.EAnnotated i e')

-- | Recursively decorate a name.
decName :: AST.Name -> Decorator AST.Name
decName (AST.NAnnotated _ n) = decName n
decName n = do
    n' <- decNameDesc n
    i <- freshId
    return (AST.NAnnotated i n')

-- | Decorates the description of an expression.
decExprDesc :: AST.Expr -> Decorator AST.Expr
decExprDesc (AST.ELit l) =
    AST.ELit <$> decLit l
decExprDesc (AST.EName n) =
    AST.EName <$> decName n
decExprDesc (AST.EBinary op e1 e2) =
    AST.EBinary op <$> decExpr e1 <*> decExpr e2
decExprDesc (AST.EUnary op e) =
    AST.EUnary op <$> decExpr e
decExprDesc (AST.EAggregate elems) =
    AST.EAggregate <$> mapM decElemAssoc elems
decExprDesc (AST.EFuncCall n gargs args) =
    AST.EFuncCall
        <$> decName n
        <*> mapM decAssocElem gargs
        <*> mapM decAssocElem args
decExprDesc (AST.EQual n e) =
    AST.EQual <$> decName n <*> decExpr e
decExprDesc (AST.EAlloc e) =
    AST.EAlloc <$> decExpr e
decExprDesc (AST.ESubtypeAlloc sub) =
    AST.ESubtypeAlloc <$> decSubtypeInd sub
decExprDesc (AST.ECond parts) =
    AST.ECond <$> mapM decCondExprPart parts
decExprDesc e =
    return e

-- | Decorates the description of a name.
decNameDesc :: AST.Name -> Decorator AST.Name
decNameDesc (AST.NSimple i) =
    return (AST.NSimple i)
decNameDesc (AST.NSelected n i) =
    AST.NSelected <$> decName n <*> pure i
decNameDesc (AST.NIndexed n exprs) = do
    let isRangeAttrExpr (AST.EAnnotated _ e) = isRangeAttrExpr e
        isRangeAttrExpr (AST.EName name) = checkName name
            where
                checkName (AST.NAnnotated _ inner) = checkName inner
                checkName nameVal@(AST.NAttr _ attr _)
                    | T.toLower attr `elem` [T.pack "range", T.pack "reverse_range"] = Just nameVal
                checkName _ = Nothing
        isRangeAttrExpr _ = Nothing
    case exprs of
        [e] | Just rangeName <- isRangeAttrExpr e -> do
            n' <- decName n
            rangeName' <- decName rangeName
            return (AST.NSlice n' (AST.RangeAttr rangeName'))
        _ -> AST.NIndexed <$> decName n <*> mapM decExpr exprs
decNameDesc (AST.NSlice n rng) =
    AST.NSlice <$> decName n <*> decRange rng
decNameDesc (AST.NAttr n i mExpr) =
    AST.NAttr <$> decName n <*> pure i <*> mapM decExpr mExpr
decNameDesc (AST.NSignature n sig) =
    AST.NSignature <$> decName n <*> decSignature sig
decNameDesc (AST.NExternal cls n sub) =
    AST.NExternal cls <$> decName n <*> decSubtypeInd sub
decNameDesc (AST.NAnnotated _ n) =
    decNameDesc n

-- | Decorates a literal.
decLit :: AST.Literal -> Decorator AST.Literal
decLit (AST.LPhysical d n) =
    AST.LPhysical d <$> decName n
decLit l =
    return l

-- | Decorates an element association.
decElemAssoc :: AST.ElementAssociation -> Decorator AST.ElementAssociation
decElemAssoc (AST.ElemAssoc mChoices e) =
    AST.ElemAssoc <$> mapM (mapM decChoice) mChoices <*> decExpr e

-- | Decorates a choice.
decChoice :: AST.Choice -> Decorator AST.Choice
decChoice (AST.ChoiceExpr e) =
    AST.ChoiceExpr <$> decExpr e
decChoice (AST.ChoiceDiscrete dr) =
    AST.ChoiceDiscrete <$> decDiscreteRange dr
decChoice c =
    return c

-- | Decorates an association element.
decAssocElem :: AST.AssocElem -> Decorator AST.AssocElem
decAssocElem (AST.AssocElem mFormal actual) =
    AST.AssocElem <$> mapM decExpr mFormal <*> decExpr actual

-- | Decorates a conditional expression part.
decCondExprPart :: AST.CondExprPart -> Decorator AST.CondExprPart
decCondExprPart (AST.CondExprPart e mCond) =
    AST.CondExprPart <$> decExpr e <*> mapM decExpr mCond

-- | Decorates a range.
decRange :: AST.Range -> Decorator AST.Range
decRange (AST.RangeTo e1 e2) =
    AST.RangeTo <$> decExpr e1 <*> decExpr e2
decRange (AST.RangeDownto e1 e2) =
    AST.RangeDownto <$> decExpr e1 <*> decExpr e2
decRange (AST.RangeAttr n) =
    AST.RangeAttr <$> decName n

-- | Decorates a resolution indication.
decResolutionIndication :: AST.ResolutionIndication -> Decorator AST.ResolutionIndication
decResolutionIndication (AST.ResFunc n) = AST.ResFunc <$> decName n
decResolutionIndication (AST.ResRecord elems) =
    AST.ResRecord <$> mapM (\(i, r) -> (i,) <$> decResolutionIndication r) elems
decResolutionIndication (AST.ResArray r) = AST.ResArray <$> decResolutionIndication r

-- | Decorates a subtype indication.
decSubtypeInd :: AST.SubtypeInd -> Decorator AST.SubtypeInd
decSubtypeInd (AST.SubtypeInd mRes n mConstr) =
    AST.SubtypeInd
        <$> mapM decResolutionIndication mRes
        <*> decName n
        <*> mapM decConstraint mConstr

-- | Decorates a constraint.
decConstraint :: AST.Constraint -> Decorator AST.Constraint
decConstraint (AST.CRange r) =
    AST.CRange <$> decRange r
decConstraint (AST.CIndex drs mElem) =
    AST.CIndex <$> mapM decDiscreteRange drs <*> mapM decConstraint mElem
decConstraint (AST.CRecord fldConstrs) =
    AST.CRecord <$> mapM decFldConstr fldConstrs
    where
        decFldConstr (i, c) = (i,) <$> decConstraint c
decConstraint (AST.CElement c) =
    AST.CElement <$> decConstraint c

-- | Decorates a discrete range.
decDiscreteRange :: AST.DiscreteRange -> Decorator AST.DiscreteRange
decDiscreteRange (AST.DiscreteSubtype sub) =
    AST.DiscreteSubtype <$> decSubtypeInd sub
decDiscreteRange (AST.DiscreteRange r) =
    AST.DiscreteRange <$> decRange r

-- | Decorates a signature.
decSignature :: AST.Signature -> Decorator AST.Signature
decSignature (AST.Signature tms mTm) =
    AST.Signature <$> mapM decTypeMark tms <*> mapM decTypeMark mTm

-- | Decorates a type mark.
decTypeMark :: AST.TypeMark -> Decorator AST.TypeMark
decTypeMark (AST.TypeMark n) =
    AST.TypeMark <$> decName n

-- | Decorates a located item.
decLocated :: (a -> Decorator a) -> Located a -> Decorator (Located a)
decLocated f (L sp x) =
    L sp <$> f x

-- | Decorates a located design unit.
decorateLocatedUnit :: Located DesignUnit -> Decorator (Located DesignUnit)
decorateLocatedUnit =
    decLocated decUnit

-- | Decorates a design unit.
decUnit :: DesignUnit -> Decorator DesignUnit
decUnit (EntityDecl name generics ports decls stmts) =
    EntityDecl name
        <$> mapM (decLocated decInterfaceDecl) generics
        <*> mapM (decLocated decInterfaceDecl) ports
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConcurrentStmt) stmts
decUnit (ArchBody name ent decls stmts) =
    ArchBody name ent
        <$> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConcurrentStmt) stmts
decUnit (PackageDecl name generics decls) =
    PackageDecl name
        <$> mapM (mapM (decLocated decInterfaceDecl)) generics
        <*> mapM (decLocated decDecl) decls
decUnit (PackageBody name decls) =
    PackageBody name <$> mapM (decLocated decDecl) decls
decUnit (PackageInst name templ args) =
    PackageInst name <$> decName templ <*> mapM decAssocElem args
decUnit (ConfigurationDecl name ent decls items) =
    ConfigurationDecl name ent
        <$> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConfigItem) items
decUnit (ContextDecl name items) =
    ContextDecl name <$> mapM (decLocated decContextItem) items
decUnit (CtxItem item) =
    CtxItem <$> decLocated decContextItem item
decUnit (LDecl decl) =
    LDecl <$> decLocated decDecl decl

-- | Decorates a context item.
decContextItem :: AST.ContextItem -> Decorator AST.ContextItem
decContextItem (AST.UseClause names) =
    AST.UseClause <$> mapM decName names
decContextItem (AST.ContextRef names) =
    AST.ContextRef <$> mapM decName names
decContextItem ci =
    return ci

-- | Decorates a configuration item.
decConfigItem :: AST.ConfigItem -> Decorator AST.ConfigItem
decConfigItem (AST.BlockConfig n decls items) =
    AST.BlockConfig
        <$> decName n
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConfigItem) items
decConfigItem (AST.CompConfig insts n mUnit genMap portMap items) =
    AST.CompConfig insts
        <$> decName n
        <*> mapM decInstUnit mUnit
        <*> mapM decAssocElem genMap
        <*> mapM decAssocElem portMap
        <*> mapM (decLocated decConfigItem) items

-- | Decorates an instance unit.
decInstUnit :: AST.InstUnit -> Decorator AST.InstUnit
decInstUnit (AST.InstComponent n) =
    AST.InstComponent <$> decName n
decInstUnit (AST.InstEntity n mId) =
    AST.InstEntity <$> decName n <*> pure mId
decInstUnit (AST.InstConfiguration n) =
    AST.InstConfiguration <$> decName n
decInstUnit AST.InstOpen = pure AST.InstOpen

-- | Decorates an interface declaration.
decInterfaceDecl :: AST.InterfaceDecl -> Decorator AST.InterfaceDecl
decInterfaceDecl (AST.IObjDecl cls idents mode mExpr) =
    AST.IObjDecl cls idents <$> decInterfaceMode mode <*> mapM decExpr mExpr
decInterfaceDecl (AST.IPkgDecl i n args) =
    AST.IPkgDecl i <$> decName n <*> mapM decAssocElem args
decInterfaceDecl (AST.ISubprogDecl spec mName) =
    AST.ISubprogDecl <$> decSubprogSpec spec <*> mapM decName mName
decInterfaceDecl x =
    return x

-- | Decorates an interface mode.
decInterfaceMode :: AST.InterfaceMode -> Decorator AST.InterfaceMode
decInterfaceMode (AST.IntfMode m sub) =
    AST.IntfMode m <$> decSubtypeInd sub
decInterfaceMode m =
    return m

-- | Decorates a subprogram specification.
decSubprogSpec :: AST.SubprogSpec -> Decorator AST.SubprogSpec
decSubprogSpec (AST.ProcSpec des mGen params) =
    AST.ProcSpec des
        <$> mapM (mapM (decLocated decInterfaceDecl)) mGen
        <*> mapM (decLocated decInterfaceDecl) params
decSubprogSpec (AST.FuncSpec purity des mGen params mRv sub) =
    AST.FuncSpec purity des
        <$> mapM (mapM (decLocated decInterfaceDecl)) mGen
        <*> mapM (decLocated decInterfaceDecl) params
        <*> pure mRv
        <*> decSubtypeInd sub

-- | Decorates a declaration.
decDecl :: AST.Decl -> Decorator AST.Decl
decDecl (AST.SigDecl idents sub mKind mExpr) =
    AST.SigDecl idents
        <$> decSubtypeInd sub
        <*> pure mKind
        <*> mapM decExpr mExpr
decDecl (AST.VarDecl idents sub mExpr) =
    AST.VarDecl idents <$> decSubtypeInd sub <*> mapM decExpr mExpr
decDecl (AST.SharedVarDecl idents sub mExpr) =
    AST.SharedVarDecl idents <$> decSubtypeInd sub <*> mapM decExpr mExpr
decDecl (AST.ConstDecl idents sub mExpr) =
    AST.ConstDecl idents <$> decSubtypeInd sub <*> mapM decExpr mExpr
decDecl (AST.FileDecl idents sub mOpen mExpr) =
    AST.FileDecl idents
        <$> decSubtypeInd sub
        <*> mapM decExpr mOpen
        <*> mapM decExpr mExpr
decDecl (AST.AliasDecl des mSub target) =
    AST.AliasDecl des <$> mapM decSubtypeInd mSub <*> decName target
decDecl (AST.AttributeDecl i tm) =
    AST.AttributeDecl i <$> decTypeMark tm
decDecl (AST.AttributeSpec i list cls e) =
    AST.AttributeSpec i
        <$> decEntityNameList list
        <*> pure cls
        <*> decExpr e
decDecl (AST.GenericSubprogDecl spec mName) =
    AST.GenericSubprogDecl <$> decSubprogSpec spec <*> mapM decName mName
decDecl (AST.GenericPkgDecl i n args) =
    AST.GenericPkgDecl i <$> decName n <*> mapM decAssocElem args
decDecl (AST.TypeDecl i def) =
    AST.TypeDecl i <$> decTypeDef def
decDecl (AST.SubtypeDecl i sub) =
    AST.SubtypeDecl i <$> decSubtypeInd sub
decDecl (AST.SubprogDecl spec) =
    AST.SubprogDecl <$> decSubprogSpec spec
decDecl (AST.SubprogBody spec decls stmts) =
    AST.SubprogBody
        <$> decSubprogSpec spec
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decSeqStmt) stmts
decDecl (AST.SubprogInst i n args) =
    AST.SubprogInst i <$> decName n <*> mapM decAssocElem args
decDecl (AST.PkgDecl i mGen decls) =
    AST.PkgDecl i
        <$> mapM (mapM (decLocated decInterfaceDecl)) mGen
        <*> mapM (decLocated decDecl) decls
decDecl (AST.PkgBody i decls) =
    AST.PkgBody i <$> mapM (decLocated decDecl) decls
decDecl (AST.PkgInst i n args) =
    AST.PkgInst i <$> decName n <*> mapM decAssocElem args
decDecl (AST.CompDecl i gen ports) =
    AST.CompDecl i
        <$> mapM (decLocated decInterfaceDecl) gen
        <*> mapM (decLocated decInterfaceDecl) ports
decDecl (AST.ConfigurationSpec insts n unit genMap portMap) =
    AST.ConfigurationSpec insts
        <$> decName n
        <*> decInstUnit unit
        <*> mapM decAssocElem genMap
        <*> mapM decAssocElem portMap
decDecl (AST.UseDecl names) =
    AST.UseDecl <$> mapM decName names
decDecl (AST.ModeViewDecl i n elems) =
    AST.ModeViewDecl i <$> decName n <*> mapM decModeViewElement elems
decDecl (AST.GroupDecl i n names) =
    AST.GroupDecl i <$> decName n <*> mapM decName names
decDecl (AST.DisconnectSpec sigs tm e) =
    AST.DisconnectSpec sigs <$> decTypeMark tm <*> decExpr e
decDecl (AST.CondAnalyzeDecl cond decls elsifAlts mElse) =
    AST.CondAnalyzeDecl
        <$> decExpr cond
        <*> mapM (decLocated decDecl) decls
        <*> mapM decElsif elsifAlts
        <*> mapM (mapM (decLocated decDecl)) mElse
    where
        decElsif (c, ds) = (,) <$> decExpr c <*> mapM (decLocated decDecl) ds
decDecl (AST.ToolDirectiveDecl i text) =
    return (AST.ToolDirectiveDecl i text)
-- AMS decls
decDecl (AST.TerminalDecl idents subnat) =
    AST.TerminalDecl idents <$> decSubnatureInd subnat
decDecl (AST.FreeQuantityDecl idents sub m1 m2 m3) =
    AST.FreeQuantityDecl idents
        <$> decSubtypeInd sub
        <*> mapM decExpr m1
        <*> mapM decExpr m2
        <*> mapM decExpr m3
decDecl (AST.BranchQuantityDecl mB1 mB2 p mN) =
    AST.BranchQuantityDecl
        <$> mapM decBranchList mB1
        <*> mapM decBranchList mB2
        <*> decName p
        <*> mapM decName mN
decDecl (AST.SourceQuantityDecl idents sub src) =
    AST.SourceQuantityDecl idents
        <$> decSubtypeInd sub
        <*> decQuantitySource src
decDecl (AST.NatureDecl i def) =
    AST.NatureDecl i <$> decNatureDef def
decDecl (AST.SubnatureDecl i subnat) =
    AST.SubnatureDecl i <$> decSubnatureInd subnat
decDecl (AST.StepLimitDecl n e) =
    AST.StepLimitDecl <$> decName n <*> decExpr e
decDecl d =
    return d

-- | Decorates an entity name list.
decEntityNameList :: AST.EntityNameList -> Decorator AST.EntityNameList
decEntityNameList (AST.EntityNameList names) =
    AST.EntityNameList <$> mapM decName names
decEntityNameList x =
    return x

-- | Decorates a mode view element.
decModeViewElement :: AST.ModeViewElement -> Decorator AST.ModeViewElement
decModeViewElement (AST.ModeViewElement i (AST.VView n)) =
    AST.ModeViewElement i . AST.VView <$> decName n
decModeViewElement x =
    return x

-- | Decorates a branch list.
decBranchList :: AST.BranchList -> Decorator AST.BranchList
decBranchList (AST.BranchList idents mTol mInit) =
    AST.BranchList idents <$> mapM decExpr mTol <*> mapM decExpr mInit

-- | Decorates a quantity source.
decQuantitySource :: AST.QuantitySource -> Decorator AST.QuantitySource
decQuantitySource (AST.QSpectrum e1 m2) =
    AST.QSpectrum <$> decExpr e1 <*> mapM decExpr m2
decQuantitySource (AST.QNoise e) =
    AST.QNoise <$> decExpr e

-- | Decorates a nature definition.
decNatureDef :: AST.NatureDef -> Decorator AST.NatureDef
decNatureDef (AST.NBase tm1 tm2 mId) =
    AST.NBase <$> decTypeMark tm1 <*> decTypeMark tm2 <*> pure mId
decNatureDef (AST.NArray idxs subnat) =
    AST.NArray idxs <$> decSubnatureInd subnat
decNatureDef (AST.NRecord fields) =
    AST.NRecord <$> mapM decField fields
    where
        decField (idents, subnat) = (idents,) <$> decSubnatureInd subnat

-- | Decorates a subnature indication.
decSubnatureInd :: AST.SubnatureInd -> Decorator AST.SubnatureInd
decSubnatureInd (AST.SubnatureInd n mConstr) =
    AST.SubnatureInd <$> decName n <*> mapM decConstraint mConstr

-- | Decorates a type definition.
decTypeDef :: AST.TypeDef -> Decorator AST.TypeDef
decTypeDef (AST.TPhysical r primary units) =
    AST.TPhysical
        <$> decRange r
        <*> pure primary
        <*> mapM decUnitLit units
    where
        decUnitLit (i, l) = (i,) <$> decLit l
decTypeDef (AST.TArray constraints sub) =
    AST.TArray constraints <$> decSubtypeInd sub
decTypeDef (AST.TRecord elements) =
    AST.TRecord <$> mapM decRecordElement elements
decTypeDef (AST.TInterface gen ports) =
    AST.TInterface
        <$> mapM (decLocated decInterfaceDecl) gen
        <*> mapM (decLocated decInterfaceDecl) ports
decTypeDef (AST.TView n args) =
    AST.TView <$> decName n <*> mapM decAssocElem args
decTypeDef (AST.TAccess sub) =
    AST.TAccess <$> decSubtypeInd sub
decTypeDef (AST.TFile tm) =
    AST.TFile <$> decTypeMark tm
decTypeDef (AST.TProtected generics decls) =
    AST.TProtected
        <$> mapM (decLocated decInterfaceDecl) generics
        <*> mapM (decLocated decDecl) decls
decTypeDef (AST.TProtectedBody decls) =
    AST.TProtectedBody <$> mapM (decLocated decDecl) decls
decTypeDef (AST.TInstantiated parent generics) =
    AST.TInstantiated <$> decName parent <*> mapM decAssocElem generics
decTypeDef x =
    return x

-- | Decorates a record element.
decRecordElement :: AST.RecordElement -> Decorator AST.RecordElement
decRecordElement (AST.RElem idents sub mExpr) =
    AST.RElem idents <$> decSubtypeInd sub <*> mapM decExpr mExpr
decRecordElement (AST.RGen e alts) =
    AST.RGen <$> decExpr e <*> mapM decRecordGenerateAlt alts
decRecordElement (AST.RIf conds mElse) =
    AST.RIf
        <$> mapM decCond conds
        <*> mapM (mapM decRecordElement) mElse
    where
        decCond (c, elems) = (,) <$> decExpr c <*> mapM decRecordElement elems

-- | Decorates a record generate alternative.
decRecordGenerateAlt
    :: AST.RecordGenerateAlt
    -> Decorator AST.RecordGenerateAlt
decRecordGenerateAlt (AST.RecordGenerateAlt choices elems) =
    AST.RecordGenerateAlt
        <$> mapM decChoice choices
        <*> mapM decRecordElement elems

-- | Decorates a concurrent statement.
decConcurrentStmt :: AST.ConcurrentStmt -> Decorator AST.ConcurrentStmt
decConcurrentStmt (AST.ProcessStmt post label sens decls stmts) =
    AST.ProcessStmt post label
        <$> mapM decSensitivityList sens
        <*> mapM (decLocated decDecl) decls
        <*> mapM locatedSeqStmt stmts
decConcurrentStmt (AST.ConcSigAssign post label e mMech elements) =
    AST.ConcSigAssign post label
        <$> decExpr e
        <*> mapM decDelayMechanism mMech
        <*> mapM decWaveformElement elements
decConcurrentStmt (AST.CondSigAssign post label e mMech conds) =
    AST.CondSigAssign post label
        <$> decExpr e
        <*> mapM decDelayMechanism mMech
        <*> mapM decCondWaveform conds
decConcurrentStmt (AST.SelectSigAssign post matching label sel target mMech sels) =
    AST.SelectSigAssign post matching label
        <$> decExpr sel
        <*> decExpr target
        <*> mapM decDelayMechanism mMech
        <*> mapM decSelectWaveform sels
decConcurrentStmt (AST.InstStmt label unit genMap portMap) =
    AST.InstStmt label
        <$> decInstUnit unit
        <*> mapM decAssocElem genMap
        <*> mapM decAssocElem portMap
decConcurrentStmt (AST.GenerateStmt label body) =
    AST.GenerateStmt label <$> decGenerateBody body
decConcurrentStmt (AST.BlockStmt label mGuard header decls stmts) =
    AST.BlockStmt label
        <$> mapM decExpr mGuard
        <*> decBlockHeader header
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConcurrentStmt) stmts
decConcurrentStmt (AST.ConcAssertStmt post label cond mVal mSeverity) =
    AST.ConcAssertStmt post label
        <$> decExpr cond
        <*> mapM decExpr mVal
        <*> mapM decExpr mSeverity
decConcurrentStmt (AST.ConcCallStmt post label name genMap portMap) =
    AST.ConcCallStmt post label
        <$> decName name
        <*> mapM decAssocElem genMap
        <*> mapM decAssocElem portMap
decConcurrentStmt (AST.CondAnalyzeConc cond stmts elsifAlts mElse) =
    AST.CondAnalyzeConc
        <$> decExpr cond
        <*> mapM (decLocated decConcurrentStmt) stmts
        <*> mapM decElsif elsifAlts
        <*> mapM (mapM (decLocated decConcurrentStmt)) mElse
    where
        decElsif (c, ss) =
            (,) <$> decExpr c <*> mapM (decLocated decConcurrentStmt) ss
decConcurrentStmt (AST.ConcBreakStmt label mOn mUse mCond) =
    AST.ConcBreakStmt label
        <$> mapM (mapM decName) mOn
        <*> mapM (mapM decBreakElement) mUse
        <*> mapM decExpr mCond
decConcurrentStmt (AST.SimultaneousStmt stmts) =
    AST.SimultaneousStmt <$> mapM decSimultaneousStmt stmts
decConcurrentStmt (AST.ConcLDecl ldecl) =
    AST.ConcLDecl <$> decLocated decDecl ldecl
decConcurrentStmt x =
    return x

-- | Decorates a sensitivity list.
decSensitivityList
    :: AST.SensitivityList
    -> Decorator AST.SensitivityList
decSensitivityList (AST.SensList names) =
    AST.SensList <$> mapM decName names
decSensitivityList x =
    return x

-- | Decorates a delay mechanism.
decDelayMechanism :: AST.DelayMechanism -> Decorator AST.DelayMechanism
decDelayMechanism (AST.Inertial mExpr) =
    AST.Inertial <$> mapM decExpr mExpr
decDelayMechanism x =
    return x

-- | Decorates a waveform element.
decWaveformElement :: AST.WaveformElement -> Decorator AST.WaveformElement
decWaveformElement (AST.WFElem e mDelay) =
    AST.WFElem <$> decExpr e <*> mapM decExpr mDelay
decWaveformElement x =
    return x

-- | Decorates a conditional waveform.
decCondWaveform :: AST.CondWaveform -> Decorator AST.CondWaveform
decCondWaveform (AST.CondWaveform elements mCond) =
    AST.CondWaveform <$> mapM decWaveformElement elements <*> mapM decExpr mCond

-- | Decorates a select waveform.
decSelectWaveform :: AST.SelectWaveform -> Decorator AST.SelectWaveform
decSelectWaveform (AST.SelectWaveform elements choices) =
    AST.SelectWaveform
        <$> mapM decWaveformElement elements
        <*> mapM decChoice choices

-- | Decorates a generate body.
decGenerateBody :: AST.GenerateBody -> Decorator AST.GenerateBody
decGenerateBody (AST.GenFor i dr decls stmts) =
    AST.GenFor i
        <$> decDiscreteRange dr
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConcurrentStmt) stmts
decGenerateBody (AST.GenIf conds mElse) =
    AST.GenIf
        <$> mapM decCond conds
        <*> mapM decElse mElse
    where
        decCond (c, ds, ss) =
            (,,)
                <$> decExpr c
                <*> mapM (decLocated decDecl) ds
                <*> mapM (decLocated decConcurrentStmt) ss
        decElse (ds, ss) =
            (,)
                <$> mapM (decLocated decDecl) ds
                <*> mapM (decLocated decConcurrentStmt) ss
decGenerateBody (AST.GenCase matching e alts) =
    AST.GenCase matching
        <$> decExpr e
        <*> mapM decGenerateAlternative alts

-- | Decorates a generate alternative.
decGenerateAlternative
    :: AST.GenerateAlternative
    -> Decorator AST.GenerateAlternative
decGenerateAlternative (AST.GenerateAlternative choices decls stmts) =
    AST.GenerateAlternative
        <$> mapM decChoice choices
        <*> mapM (decLocated decDecl) decls
        <*> mapM (decLocated decConcurrentStmt) stmts

-- | Decorates a block header.
decBlockHeader :: AST.BlockHeader -> Decorator AST.BlockHeader
decBlockHeader (AST.BlockHeader gen genMap ports portMap) =
    AST.BlockHeader
        <$> mapM (decLocated decInterfaceDecl) gen
        <*> mapM decAssocElem genMap
        <*> mapM (decLocated decInterfaceDecl) ports
        <*> mapM decAssocElem portMap

-- | Decorates a break element.
decBreakElement :: AST.BreakElement -> Decorator AST.BreakElement
decBreakElement (AST.BreakElement i e) =
    AST.BreakElement i <$> decExpr e

-- | Decorates a simultaneous statement.
decSimultaneousStmt :: AST.SimultaneousStmt -> Decorator AST.SimultaneousStmt
decSimultaneousStmt (AST.SimEquExpr label e1 e2 mTol) =
    AST.SimEquExpr label
        <$> decExpr e1
        <*> decExpr e2
        <*> mapM decExpr mTol
decSimultaneousStmt (AST.SimProcedural label mSens decls stmts) =
    AST.SimProcedural label
        <$> mapM decSensitivityList mSens
        <*> mapM (decLocated decDecl) decls
        <*> mapM locatedSeqStmt stmts
decSimultaneousStmt (AST.SimIf label matching cond stmts elsifAlts mElse) =
    AST.SimIf label matching
        <$> decExpr cond
        <*> mapM decSimultaneousStmt stmts
        <*> mapM decElsif elsifAlts
        <*> mapM (mapM decSimultaneousStmt) mElse
    where
        decElsif (c, ss) =
            (,) <$> decExpr c <*> mapM decSimultaneousStmt ss
decSimultaneousStmt (AST.SimCase label matching e alts) =
    AST.SimCase label matching
        <$> decExpr e
        <*> mapM decSimCaseAlternative alts
decSimultaneousStmt (AST.SimLimit label e1 e2) =
    AST.SimLimit label <$> decExpr e1 <*> decExpr e2
decSimultaneousStmt x =
    return x

-- | Decorates a simultaneous case alternative.
decSimCaseAlternative
    :: AST.SimCaseAlternative
    -> Decorator AST.SimCaseAlternative
decSimCaseAlternative (AST.SimCaseAlternative choices stmts) =
    AST.SimCaseAlternative
        <$> mapM decChoice choices
        <*> mapM decSimultaneousStmt stmts

-- | Decorates a located sequential statement.
locatedSeqStmt :: Located AST.SeqStmt -> Decorator (Located AST.SeqStmt)
locatedSeqStmt =
    decLocated decSeqStmt

-- | Decorates a sequential statement.
decSeqStmt :: AST.SeqStmt -> Decorator AST.SeqStmt
decSeqStmt (AST.WaitStmt label mSens mCond mTime) =
    AST.WaitStmt label
        <$> mapM decSensitivityList mSens
        <*> mapM decExpr mCond
        <*> mapM decExpr mTime
decSeqStmt (AST.AssertStmt label cond mVal mSeverity) =
    AST.AssertStmt label
        <$> decExpr cond
        <*> mapM decExpr mVal
        <*> mapM decExpr mSeverity
decSeqStmt (AST.ReportStmt label e mSeverity) =
    AST.ReportStmt label <$> decExpr e <*> mapM decExpr mSeverity
decSeqStmt (AST.SigAssign label target mMech elements) =
    AST.SigAssign label
        <$> decExpr target
        <*> mapM decDelayMechanism mMech
        <*> mapM decWaveformElement elements
decSeqStmt (AST.SeqCondAssign label target mMech conds) =
    AST.SeqCondAssign label
        <$> decExpr target
        <*> mapM decDelayMechanism mMech
        <*> mapM decCondWaveform conds
decSeqStmt (AST.SeqSelectAssign label matching sel target mMech sels) =
    AST.SeqSelectAssign label matching
        <$> decExpr sel
        <*> decExpr target
        <*> mapM decDelayMechanism mMech
        <*> mapM decSelectWaveform sels
decSeqStmt (AST.SeqSelectVarAssign label matching sel target sels) =
    AST.SeqSelectVarAssign label matching
        <$> decExpr sel
        <*> decExpr target
        <*> mapM decSelectVarExpr sels
decSeqStmt (AST.ForceStmt label target e mMode) =
    AST.ForceStmt label <$> decExpr target <*> decExpr e <*> pure mMode
decSeqStmt (AST.ReleaseStmt label target mMode) =
    AST.ReleaseStmt label <$> decExpr target <*> pure mMode
decSeqStmt (AST.VarAssign label target e) =
    AST.VarAssign label <$> decExpr target <*> decExpr e
decSeqStmt (AST.CallStmt label name genMap portMap) =
    AST.CallStmt label
        <$> decName name
        <*> mapM decAssocElem genMap
        <*> mapM decAssocElem portMap
decSeqStmt (AST.DeallocateStmt label target) =
    AST.DeallocateStmt label <$> decName target
decSeqStmt (AST.BreakStmt label mOn mUse mCond) =
    AST.BreakStmt label
        <$> mapM (mapM decName) mOn
        <*> mapM (mapM decBreakElement) mUse
        <*> mapM decExpr mCond
decSeqStmt (AST.SeqSimAssign label e1 e2 mTol) =
    AST.SeqSimAssign label
        <$> decExpr e1
        <*> decExpr e2
        <*> mapM decExpr mTol
decSeqStmt (AST.IfStmt label matching cond thenStmts elsifAlts mElse) =
    AST.IfStmt label matching
        <$> decExpr cond
        <*> mapM locatedSeqStmt thenStmts
        <*> mapM decElsif elsifAlts
        <*> mapM (mapM locatedSeqStmt) mElse
    where
        decElsif (c, ss) = (,) <$> decExpr c <*> mapM locatedSeqStmt ss
decSeqStmt (AST.CaseStmt label matching e alts) =
    AST.CaseStmt label matching
        <$> decExpr e
        <*> mapM decCaseAlternative alts
decSeqStmt (AST.LoopStmt label mScheme stmts) =
    AST.LoopStmt label
        <$> mapM decIterationScheme mScheme
        <*> mapM locatedSeqStmt stmts
decSeqStmt (AST.NextStmt label mLoopLabel mCond) =
    AST.NextStmt label mLoopLabel <$> mapM decExpr mCond
decSeqStmt (AST.ExitStmt label mLoopLabel mCond) =
    AST.ExitStmt label mLoopLabel <$> mapM decExpr mCond
decSeqStmt (AST.ReturnStmt label mExpr) =
    AST.ReturnStmt label <$> mapM decExpr mExpr
decSeqStmt (AST.SeqBlockStmt label decls stmts) =
    AST.SeqBlockStmt label
        <$> mapM (decLocated decDecl) decls
        <*> mapM locatedSeqStmt stmts
decSeqStmt (AST.CondAnalyzeSeq cond stmts elsifAlts mElse) =
    AST.CondAnalyzeSeq
        <$> decExpr cond
        <*> mapM locatedSeqStmt stmts
        <*> mapM decElsif elsifAlts
        <*> mapM (mapM locatedSeqStmt) mElse
    where
        decElsif (c, ss) = (,) <$> decExpr c <*> mapM locatedSeqStmt ss
decSeqStmt x =
    return x

-- | Decorates an iteration scheme.
decIterationScheme :: AST.IterationScheme -> Decorator AST.IterationScheme
decIterationScheme (AST.WhileLoop e) =
    AST.WhileLoop <$> decExpr e
decIterationScheme (AST.ForLoop i dr) =
    AST.ForLoop i <$> decDiscreteRange dr

-- | Decorates a select variable expression.
decSelectVarExpr :: AST.SelectVarExpr -> Decorator AST.SelectVarExpr
decSelectVarExpr (AST.SelectVarExpr e choices) =
    AST.SelectVarExpr <$> decExpr e <*> mapM decChoice choices

-- | Decorates a case alternative.
decCaseAlternative :: AST.CaseAlternative -> Decorator AST.CaseAlternative
decCaseAlternative (AST.CaseAlternative choices stmts) =
    AST.CaseAlternative <$> mapM decChoice choices <*> mapM locatedSeqStmt stmts
