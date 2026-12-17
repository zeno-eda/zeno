{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Types
-- Description : Resolved VHDL type system and scopes
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the types, ranges, scopes, and symbol table
-- entries used during semantic analysis of VHDL code.
module Zeno.Semantic.Types
    ( EnumLiteral (..)
    , VType (..)
    , VRange (..)
    , VIndexConstraint (..)
    , Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , FormalSpec
    , BoundParam
    , ResolvedSubprogSpec
    , ResolvedBinding (..)
    , ResolutionMap
    , RExpr (..)
    , RExprDesc (..)
    , RElementAssociation (..)
    , RCondExprPart (..)
    , RAssocElem (..)
    , untypedRExpr
    , exprToRExpr
    , rExprToExpr
    , assocElemToRAssocElem
    , rAssocElemToAssocElem
    , setTypeId
    , astRangeToVRange
    , astRangeToVRangeWith
    , extractLitInt
    , extractLitFloat
    , extractRLitInt
    , extractRLitFloat
    , extractRangeBounds
    , isDiscreteType
    , isSubprogSymbol
    , isOverloadableSymbol
    )
where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp
    , Choice
    , CondExprPart (..)
    , Designator
    , ElementAssociation (..)
    , EntityClass
    , EnumLiteral (..)
    , Expr (..)
    , Ident
    , Literal (..)
    , Mode
    , Name
    , ObjectClass
    , Range (..)
    , SubtypeInd
    , UnaryOp (..)
    )
import Zeno.Frontend.Pretty (Pretty (..))

-- | Check if a VType is a discrete type (integer, enumeration, or undefined placeholder).
isDiscreteType :: VType -> Bool
isDiscreteType (VInteger{}) = True
isDiscreteType (VEnum{}) = True
isDiscreteType VUndefined = True
isDiscreteType _ = False

-- | Extract integer value from an expression if it is a statically known integer literal.
extractLitInt :: Expr -> Maybe Integer
extractLitInt (ELit (LInt v _)) = Just v
extractLitInt (EAnnotated _ inner) = extractLitInt inner
extractLitInt (EUnary UMinus inner) = negate <$> extractLitInt inner
extractLitInt (EUnary UPlus inner) = extractLitInt inner
extractLitInt _ = Nothing

-- | Extract float value from an expression if it is a statically known float literal.
extractLitFloat :: Expr -> Maybe Double
extractLitFloat (ELit (LFloat v _)) = Just v
extractLitFloat (EAnnotated _ inner) = extractLitFloat inner
extractLitFloat (EUnary UMinus inner) = negate <$> extractLitFloat inner
extractLitFloat (EUnary UPlus inner) = extractLitFloat inner
extractLitFloat _ = Nothing

-- | Extract integer value from a resolved 'RExpr' if statically an integer literal.
extractRLitInt :: RExpr -> Maybe Integer
extractRLitInt (RExpr _ _ (RLit (LInt v _))) = Just v
extractRLitInt (RExpr _ _ (RUnary UMinus inner)) = negate <$> extractRLitInt inner
extractRLitInt (RExpr _ _ (RUnary UPlus inner)) = extractRLitInt inner
extractRLitInt _ = Nothing

-- | Extract float value from a resolved 'RExpr' if statically a float literal.
extractRLitFloat :: RExpr -> Maybe Double
extractRLitFloat (RExpr _ _ (RLit (LFloat v _))) = Just v
extractRLitFloat (RExpr _ _ (RUnary UMinus inner)) = negate <$> extractRLitFloat inner
extractRLitFloat (RExpr _ _ (RUnary UPlus inner)) = extractRLitFloat inner
extractRLitFloat _ = Nothing

-- | Convert an AST Range into a VRange using empty resolution context.
astRangeToVRange :: Range -> VRange
astRangeToVRange = astRangeToVRangeWith Map.empty

-- | Convert an AST Range into a VRange using a 'ResolutionMap'.
astRangeToVRangeWith :: ResolutionMap -> Range -> VRange
astRangeToVRangeWith resMap (RangeTo e1 e2) =
    VRangeTo (exprToRExpr resMap e1) (exprToRExpr resMap e2)
astRangeToVRangeWith resMap (RangeDownto e1 e2) =
    VRangeDownto (exprToRExpr resMap e1) (exprToRExpr resMap e2)
astRangeToVRangeWith _ (RangeAttr _) =
    VRangeTo (untypedRExpr ROpen) (untypedRExpr ROpen)

-- | Extract statically known integer bounds @(low, high)@ from a 'VRange'.
extractRangeBounds :: VRange -> Maybe (Integer, Integer)
extractRangeBounds (VRangeTo e1 e2) = (,) <$> extractRLitInt e1 <*> extractRLitInt e2
extractRangeBounds (VRangeDownto e1 e2) = flip (,) <$> extractRLitInt e1 <*> extractRLitInt e2

-- | Represents a resolved VHDL type
data VType
    = -- | Integer type with optional range and name
      VInteger (Maybe VRange) (Maybe Ident)
    | -- | Real type with optional range and name
      VReal (Maybe VRange) (Maybe Ident)
    | -- | Physical type (range, primary unit, unit map, name)
      VPhysical (Maybe VRange) Ident [(Ident, Double)] (Maybe Ident)
    | -- | Enumeration type with literals and optional name
      VEnum [EnumLiteral] (Maybe Ident)
    | -- | Array type with index constraints, element type, and optional name
      VArray [VIndexConstraint] VType (Maybe Ident)
    | -- | Record type with fields and optional name
      VRecord [(Ident, VType)] (Maybe Ident)
    | -- | Access (pointer) type and optional name
      VAccess VType (Maybe Ident)
    | -- | File type and optional name
      VFile VType (Maybe Ident)
    | -- | String type and optional name
      VString (Maybe VRange) (Maybe Ident)
    | -- | Interface type and optional name
      VInterface (Maybe Ident)
    | -- | Subprogram signature and optional name
      VSubprogram [VType] (Maybe VType) (Maybe Ident)
    | -- | Nature type (AMS) and optional name
      VNature (Maybe Ident)
    | -- | Terminal type (AMS) and optional name
      VTerminal (Maybe Ident)
    | -- | Quantity type (AMS) and optional name
      VQuantity VType (Maybe Ident)
    | -- | Protected type (TypeName, Resolution/Name)
      VProtected Ident (Maybe Ident)
    | -- | Incomplete type placeholder
      VIncomplete Ident
    | -- | Undefined or error type
      VUndefined
    deriving (Show, Eq, Ord)

-- | Represents a VHDL range using resolved expressions.
data VRange
    = -- | Ascending range (to)
      VRangeTo !RExpr !RExpr
    | -- | Descending range (downto)
      VRangeDownto !RExpr !RExpr
    deriving (Show, Eq, Ord)

-- | Represents a VHDL array index constraint
data VIndexConstraint
    = -- | Discrete range constraint
      VIndexDiscrete VRange
    | -- | Unconstrained index (*)
      VIndexUnconstrained
    | -- | Unconstrained index with known subtype bounds
      VIndexUnconstrainedSubtype VRange
    deriving (Show, Eq, Ord)

-- | A single declarative region
data Scope = Scope
    { scSymbols :: !(Map Ident [SymbolInfo])
      -- ^ Map of identifiers to symbol information lists (for overloads)
    , scUsed :: ![Scope]
      -- ^ Scopes made visible via 'use' clauses
    }
    deriving (Show, Eq, Ord)

-- | Information about a symbol in the symbol table
data SymbolInfo = SymbolInfo
    { symIdent :: !Ident
      -- ^ Identifier name of the symbol
    , symType :: !VType
      -- ^ Resolved type of the symbol
    , symKind :: !SymbolKind
      -- ^ Kind of the symbol
    , symScope :: Maybe Scope
      -- ^ Associated scope (for packages, components, entities)
    , symMode :: !(Maybe Mode)
      -- ^ Port or parameter mode (if applicable)
    }
    deriving (Show, Eq, Ord)

-- | Formal parameter/generic/port specification: @(name, type, hasDefault)@.
type FormalSpec = (Ident, VType, Bool)

-- | Bound parameter entry: @(formalType, hasDefault, maybeActualExpr)@.
type BoundParam = (VType, Bool, Maybe Expr)

-- | Resolved subprogram specification: @(lowerName, formals, returnType, designator)@.
type ResolvedSubprogSpec = (Ident, [FormalSpec], Maybe VType, Designator)

-- | The kind of a symbol in the symbol table
data SymbolKind
    = -- | Constant, Variable, Signal, or File object
      SKObject ObjectClass
    | -- | Deferred constant in package declaration
      SKDeferredConstant
    | -- | A type or subtype definition
      SKType
    | -- | Subprogram: designator, formals (name, type, default), return type
      SKSubprogram Designator [FormalSpec] (Maybe VType)
    | -- | Package declaration: generic list
      SKPackage [FormalSpec]
    | -- | Group template declaration: entity classes and trailing box flag (<>)
      SKGroupTemplate [EntityClass] Bool
    | -- | Group declaration
      SKGroup
    | -- | Entity: generic list, port list
      SKEntity [FormalSpec] [FormalSpec]
    | -- | Architecture body
      SKArchitecture
    | -- | Configuration declaration
      SKConfiguration
    | -- | Context declaration
      SKContext
    | -- | Component: generic list, port list
      SKComponent [FormalSpec] [FormalSpec]
    | -- | Library reference
      SKLibrary
    | -- | Nature (AMS)
      SKNature
    | -- | Terminal (AMS)
      SKTerminal
    | -- | Quantity (AMS)
      SKQuantity
    | -- | Enumeration literal (overloadable)
      SKEnumLiteral
    deriving (Show, Eq, Ord)

-- | Check if a symbol represents a subprogram.
isSubprogSymbol :: SymbolInfo -> Bool
isSubprogSymbol s = case symKind s of
    SKSubprogram{} -> True
    _ -> False

-- | Check if a symbol can participate in VHDL overloading
-- (subprograms and enumeration literals).
isOverloadableSymbol :: SymbolInfo -> Bool
isOverloadableSymbol s = case symKind s of
    SKSubprogram{} -> True
    SKEnumLiteral -> True
    _ -> False

-- | Resolved binding of an identifier
data ResolvedBinding
    = -- | Unbound
      BindNone
    | -- | Bound to a specific symbol
      BindSymbol SymbolInfo
    | -- | Bound to an annotated expression ID
      BindOverload !Int
    deriving (Show, Eq, Ord)

-- | Map from unique expression/name ID to its resolved type and binding
type ResolutionMap = Map Int (VType, ResolvedBinding)

-- | A resolved expression containing its determined 'VType', resolved symbol binding,
-- and structural expression description.
data RExpr = RExpr
    { rExprType :: !VType
    , rExprBinding :: !ResolvedBinding
    , rExprDesc :: !RExprDesc
    }
    deriving (Show, Eq, Ord)

-- | A resolved element association in an aggregate.
data RElementAssociation = RElemAssoc !(Maybe [Choice]) !RExpr
    deriving (Show, Eq, Ord)

-- | A resolved conditional expression part.
data RCondExprPart = RCondExprPart !RExpr !(Maybe RExpr)
    deriving (Show, Eq, Ord)

-- | A resolved association element for subprogram, component, or package parameter mapping.
data RAssocElem = RAssocElem !(Maybe RExpr) !RExpr
    deriving (Show, Eq, Ord)

-- | Description of a resolved expression's operation or value.
data RExprDesc
    = RLit !Literal
    | RName !Name
    | RBinary !BinaryOp !RExpr !RExpr
    | RUnary !UnaryOp !RExpr
    | RFuncCall !Name ![RAssocElem] ![RAssocElem]
    | RQual !Name !RExpr
    | RAggregate ![RElementAssociation]
    | RAlloc !RExpr
    | RSubtypeAlloc !SubtypeInd
    | RCond ![RCondExprPart]
    | ROpen
    | RDefault
    | RBox
    deriving (Show, Eq, Ord)

-- | Construct an untyped/unbound RExpr from a description.
untypedRExpr :: RExprDesc -> RExpr
untypedRExpr = RExpr VUndefined BindNone

-- | Convert an untyped/decorated AST 'Expr' into a typed 'RExpr' using the 'ResolutionMap'.
exprToRExpr :: ResolutionMap -> Expr -> RExpr
exprToRExpr resMap (EAnnotated exprId inner) =
    case Map.lookup exprId resMap of
        Just (ty, binding) ->
            let (RExpr _ _ desc) = exprToRExpr resMap inner
             in RExpr ty binding desc
        Nothing ->
            let (RExpr ty _ desc) = exprToRExpr resMap inner
             in RExpr ty (BindOverload exprId) desc
exprToRExpr _ (ELit lit) =
    RExpr (litType lit) BindNone (RLit lit)
    where
        litType (LInt _ _) = VInteger Nothing Nothing
        litType (LFloat _ _) = VReal Nothing Nothing
        litType (LChar c) = VEnum [ELChar c] Nothing
        litType (LString s) =
            let len = T.length s
                one = untypedRExpr (RLit (LInt 1 Nothing))
                high = untypedRExpr (RLit (LInt (fromIntegral len) Nothing))
                rng = VRangeTo one high
             in VString (Just rng) Nothing
        litType (LPhysical _ _) = VPhysical Nothing "" [] Nothing
        litType _ = VUndefined
exprToRExpr _ (EName name) =
    RExpr VUndefined BindNone (RName name)
exprToRExpr resMap (EBinary op e1 e2) =
    RExpr VUndefined BindNone (RBinary op (exprToRExpr resMap e1) (exprToRExpr resMap e2))
exprToRExpr resMap (EUnary op e1) =
    RExpr VUndefined BindNone (RUnary op (exprToRExpr resMap e1))
exprToRExpr resMap (EFuncCall name gargs args) =
    RExpr
        VUndefined
        BindNone
        ( RFuncCall
            name
            (map (assocElemToRAssocElem resMap) gargs)
            (map (assocElemToRAssocElem resMap) args)
        )
exprToRExpr resMap (EQual name e) =
    RExpr VUndefined BindNone (RQual name (exprToRExpr resMap e))
exprToRExpr resMap (EAggregate agg) =
    RExpr
        VUndefined
        BindNone
        (RAggregate (map (\(ElemAssoc mcs e) -> RElemAssoc mcs (exprToRExpr resMap e)) agg))
exprToRExpr resMap (EAlloc e) =
    RExpr VUndefined BindNone (RAlloc (exprToRExpr resMap e))
exprToRExpr _ (ESubtypeAlloc subtype) =
    RExpr VUndefined BindNone (RSubtypeAlloc subtype)
exprToRExpr resMap (ECond parts) =
    RExpr
        VUndefined
        BindNone
        ( RCond
            ( map
                ( \(CondExprPart val mcond) ->
                    RCondExprPart (exprToRExpr resMap val) (fmap (exprToRExpr resMap) mcond)
                )
                parts
            )
        )
exprToRExpr _ EOpen = RExpr VUndefined BindNone ROpen
exprToRExpr _ EDefault = RExpr VUndefined BindNone RDefault
exprToRExpr _ EBox = RExpr VUndefined BindNone RBox

-- | Convert an AST 'AssocElem' into a resolved 'RAssocElem'.
assocElemToRAssocElem :: ResolutionMap -> AssocElem -> RAssocElem
assocElemToRAssocElem resMap (AssocElem mFormal actual) =
    RAssocElem (fmap (exprToRExpr resMap) mFormal) (exprToRExpr resMap actual)

-- | Convert a resolved 'RAssocElem' back to an AST 'AssocElem'.
rAssocElemToAssocElem :: RAssocElem -> AssocElem
rAssocElemToAssocElem (RAssocElem mFormal actual) =
    AssocElem (fmap rExprToExpr mFormal) (rExprToExpr actual)

-- | Convert a typed 'RExpr' back to an AST 'Expr'.
rExprToExpr :: RExpr -> Expr
rExprToExpr (RExpr _ binding desc) =
    let base = case desc of
            RLit lit -> ELit lit
            RName name -> EName name
            RBinary op re1 re2 -> EBinary op (rExprToExpr re1) (rExprToExpr re2)
            RUnary op re1 -> EUnary op (rExprToExpr re1)
            RFuncCall name gargs args ->
                EFuncCall name (map rAssocElemToAssocElem gargs) (map rAssocElemToAssocElem args)
            RQual name re -> EQual name (rExprToExpr re)
            RAggregate agg ->
                EAggregate (map (\(RElemAssoc mcs re) -> ElemAssoc mcs (rExprToExpr re)) agg)
            RAlloc re -> EAlloc (rExprToExpr re)
            RSubtypeAlloc subtype -> ESubtypeAlloc subtype
            RCond parts ->
                ECond
                    ( map
                        ( \(RCondExprPart rval mrcond) ->
                            CondExprPart (rExprToExpr rval) (fmap rExprToExpr mrcond)
                        )
                        parts
                    )
            ROpen -> EOpen
            RDefault -> EDefault
            RBox -> EBox
     in case binding of
            BindOverload exprId -> EAnnotated exprId base
            _ -> base

-- | Helper to set or update the name of a VType
setTypeId :: Maybe Ident -> VType -> VType
setTypeId nid (VInteger r _) = VInteger r nid
setTypeId nid (VReal r _) = VReal r nid
setTypeId nid (VPhysical r u us _) = VPhysical r u us nid
setTypeId nid (VEnum l _) = VEnum l nid
setTypeId nid (VArray i t _) = VArray i t nid
setTypeId nid (VRecord f _) = VRecord f nid
setTypeId nid (VAccess t _) = VAccess t nid
setTypeId nid (VFile t _) = VFile t nid
setTypeId nid (VString r _) = VString r nid
setTypeId nid (VInterface _) = VInterface nid
setTypeId nid (VSubprogram p r _) = VSubprogram p r nid
setTypeId nid (VNature _) = VNature nid
setTypeId nid (VTerminal _) = VTerminal nid
setTypeId nid (VQuantity t _) = VQuantity t nid
setTypeId nid (VProtected t _) = VProtected t nid
setTypeId _ (VIncomplete name) = VIncomplete name
setTypeId _ VUndefined = VUndefined

instance Pretty VType where
    pretty (VInteger _ (Just n)) = n
    pretty (VInteger _ Nothing) = "integer"
    pretty (VReal _ (Just n)) = n
    pretty (VReal _ Nothing) = "real"
    pretty (VPhysical _ n _ _) = n
    pretty (VEnum _ (Just n)) = n
    pretty (VEnum _ Nothing) = "enumeration"
    pretty (VArray _ _ (Just n)) = n
    pretty (VArray _ t Nothing) = "array of " <> pretty t
    pretty (VRecord _ (Just n)) = n
    pretty (VRecord _ Nothing) = "record"
    pretty (VAccess _ (Just n)) = n
    pretty (VAccess t Nothing) = "access to " <> pretty t
    pretty (VFile _ (Just n)) = n
    pretty (VFile t Nothing) = "file of " <> pretty t
    pretty (VString _ (Just n)) = n
    pretty (VString _ Nothing) = "string"
    pretty (VInterface (Just n)) = n
    pretty (VInterface Nothing) = "interface"
    pretty (VSubprogram _ _ (Just n)) = n
    pretty (VSubprogram _ _ Nothing) = "subprogram"
    pretty (VNature (Just n)) = n
    pretty (VNature Nothing) = "nature"
    pretty (VTerminal (Just n)) = n
    pretty (VTerminal Nothing) = "terminal"
    pretty (VQuantity _ (Just n)) = n
    pretty (VQuantity _ Nothing) = "quantity"
    pretty (VProtected n _) = n
    pretty (VIncomplete name) = "incomplete " <> name
    pretty VUndefined = "undefined"
