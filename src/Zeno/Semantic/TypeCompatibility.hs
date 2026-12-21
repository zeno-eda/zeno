{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.TypeCompatibility
-- Description : Unified type compatibility and implicit conversion cost model
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
--
-- This module provides a single, unified type compatibility model that
-- replaces the two divergent implementations previously found in
-- "Zeno.Semantic.Analyzer" (@isTypeCompatible@) and
-- "Zeno.Elaboration.Utils" (@isCompatible@).
--
-- The key innovation is the 'ConversionCost' type: instead of returning a
-- simple 'Bool', 'typeConversionCost' returns a ranked cost that enables
-- proper best-match overload selection (VHDL LRM §12.3).
module Zeno.Semantic.TypeCompatibility
    ( -- * Conversion Cost
      ConversionCost (..)

      -- * Pure Type Compatibility
    , typeConversionCost
    , isCompatible

      -- * Helpers
    , Subtypes
    , bindActualsPure
    , bindActualsPureR
    , RBoundParam
    )
where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T

import Zeno.Frontend.AST
    ( AssocElem (..)
    , EnumLiteral (..)
    , Expr (..)
    , Ident
    , Name (..)
    , stripExprAnnot
    , stripNameAnnot
    )
import Zeno.Semantic.Types
    ( BoundParam
    , FormalSpec
    , RAssocElem (..)
    , RExpr (..)
    , RExprDesc (..)
    , VIndexConstraint (..)
    , VType (..)
    )

-- | Bound parameter entry carrying a resolved 'RExpr' actual:
-- @(formalType, hasDefault, maybeActualRExpr)@.
type RBoundParam = (VType, Bool, Maybe RExpr)

-- | Mapping from subtype name to its parent base type name (both lowercased).
type Subtypes = Map Ident Ident

------------------------------------------------------------------------
-- Actual-to-Formal Binding
------------------------------------------------------------------------

-- | Bind actual association elements to formal parameters — a single pure
-- implementation shared by both the semantic analysis phase (Analyzer) and
-- the elaboration phase (Utils).  Handles positional association, named
-- association, the VHDL-2008 ``"others"`` extension, and annotation stripping.
--
-- The result is a list of triples in the same order as /formals/, each
-- containing:
--
-- * the formal's type
-- * whether the formal has a default value
-- * the actual expression provided by the caller (or 'Nothing' if not supplied)
--
-- Returns 'Nothing' if the actuals cannot be bound to the formals
-- (too many positionals, or an unrecognised named association).
bindActualsPure :: [FormalSpec] -> [AssocElem] -> Maybe [BoundParam]
bindActualsPure = bindActualsWith assocFormal actualExpr assocFormalName
    where
        assocFormal (AssocElem f _) = f
        actualExpr (AssocElem _ e) = e
        assocFormalName e = case stripExprAnnot e of
            EName n -> Just n
            _ -> Nothing

-- | Resolved-expression counterpart to 'bindActualsPure' for @[RAssocElem]@.
bindActualsPureR :: [FormalSpec] -> [RAssocElem] -> Maybe [RBoundParam]
bindActualsPureR = bindActualsWith assocFormal actualExpr assocFormalName
    where
        assocFormal (RAssocElem f _) = f
        actualExpr (RAssocElem _ e) = e
        assocFormalName (RExpr _ _ (RName n)) = Just n
        assocFormalName _ = Nothing

-- | Shared polymorphic core for positional/named/@others@ parameter binding.
bindActualsWith
    :: (a -> Maybe f)
    -> (a -> e)
    -> (f -> Maybe Name)
    -> [FormalSpec]
    -> [a]
    -> Maybe [(VType, Bool, Maybe e)]
bindActualsWith getFormal getActual toFormalName formals actuals
    | length positional > length formals = Nothing
    | otherwise = do
        namedMap <- processNamed Map.empty named
        let finalMap = Map.union namedMap posMap
        pure
            [ (formalTy, hasDefault, Map.lookup (T.toLower ident) finalMap)
            | (ident, formalTy, hasDefault) <- formals
            ]
    where
        (positional, named) = span (isNothing . getFormal) actuals
        posFormals = take (length positional) formals
        posNames = [T.toLower i | (i, _, _) <- posFormals]
        allNames = [T.toLower i | (i, _, _) <- formals]
        posMap = Map.fromList $ zip posNames (map getActual positional)
        resolveFormalName fn = case stripNameAnnot fn of
            NSimple n -> Just n
            NIndexed _ [arg]
                | EName inner <- stripExprAnnot arg -> resolveFormalName inner
            _ -> Nothing
        processNamed acc [] = Just acc
        processNamed acc (item : rest)
            | Just fExpr <- getFormal item
            , Just formalName <- toFormalName fExpr =
                case stripNameAnnot formalName of
                    NSimple "others" ->
                        let provided = Map.keys acc ++ posNames
                            remaining = filter (`notElem` provided) allNames
                            e = getActual item
                            acc' = foldl' (\curr n -> Map.insert n e curr) acc remaining
                         in processNamed acc' rest
                    _ -> do
                        n <- resolveFormalName formalName
                        let lowerN = T.toLower n
                        if lowerN `elem` allNames
                            then processNamed (Map.insert lowerN (getActual item) acc) rest
                            else Nothing
            | otherwise = Nothing

-- | The cost of an implicit type conversion from one VHDL type to another.
--
-- Ordering (best → worst):
--   'CostExact'      — types are structurally identical
--   'CostSubtype'     — subtype relation (different constraint/name, same base type)
--   'CostUniversal'   — universal type conversion (e.g. universal_integer → integer)
--   'CostImplicit'    — implicit value conversion (e.g. string ↔ array, physical units)
--   'CostIncompatible'— no valid conversion exists
--
-- The 'Ord' instance orders by specificity, so 'maximum' yields the worst
-- conversion in a set — useful for ranking overload candidates.
data ConversionCost
    = CostExact
    | CostSubtype
    | CostUniversal
    | CostImplicit
    | CostIncompatible
    deriving (Eq, Ord, Show)

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | Resolve a subtype name to its ultimate base type name via the subtypes map.
resolveBaseType :: Subtypes -> Ident -> Ident
resolveBaseType subtypes name =
    maybe name (resolveBaseType subtypes) (Map.lookup (T.toLower name) subtypes)

-- | Check whether two type names are compatible after base-type resolution.
-- This handles the special equivalences required by VHDL:
--   * std_logic and std_ulogic share the same base type
--   * std_logic_vector and std_ulogic_vector share the same base type
--   * integer, natural, and positive share the same base type
--   * Otherwise, base type names must match (after subtype resolution)
namesCompatible :: Subtypes -> Maybe Ident -> Maybe Ident -> Bool
namesCompatible subtypes n1 n2 =
    case (fmap (resolveBaseType subtypes) n1, fmap (resolveBaseType subtypes) n2) of
        (Just i1, Just i2) ->
            b1 == b2
                || bothIn ["std_logic", "std_ulogic"]
                || bothIn ["std_logic_vector", "std_ulogic_vector"]
                || bothIn ["unsigned", "unresolved_unsigned", "u_unsigned"]
                || bothIn ["signed", "unresolved_signed", "u_signed"]
                || bothIn ["integer", "natural", "positive", "width"]
                || bothIn ["time", "delay_length"]
            where
                b1 = T.toLower i1
                b2 = T.toLower i2
                bothIn grp = b1 `elem` grp && b2 `elem` grp
        _ -> True

-- | Check if a type is a character type (represented as enum).
isCharType :: VType -> Bool
isCharType (VEnum _ _) = True
isCharType _ = False

-- | Check if a VType is composite (array, record, access, or file type).
isComposite :: VType -> Bool
isComposite (VArray{}) = True
isComposite (VRecord{}) = True
isComposite (VAccess{}) = True
isComposite (VFile{}) = True
isComposite _ = False

-- | Get the unconstrained base type by stripping range constraints and names.
getBaseType :: VType -> VType
getBaseType (VInteger _ _) = VInteger Nothing Nothing
getBaseType (VReal _ _) = VReal Nothing Nothing
getBaseType (VPhysical _ u us _) = VPhysical Nothing u us Nothing
getBaseType (VString _ _) = VString Nothing Nothing
getBaseType ty = ty

-- | Get the type name from a VType (stripping annotations for comparison).
getTypeNameSimple :: VType -> Maybe Ident
getTypeNameSimple (VInteger _ n) = n
getTypeNameSimple (VReal _ n) = n
getTypeNameSimple (VPhysical _ _ _ n) = n
getTypeNameSimple (VEnum _ n) = n
getTypeNameSimple (VArray _ _ n) = n
getTypeNameSimple (VRecord _ n) = n
getTypeNameSimple (VAccess _ n) = n
getTypeNameSimple (VFile _ n) = n
getTypeNameSimple (VString _ n) = n
getTypeNameSimple (VInterface n) = n
getTypeNameSimple (VSubprogram _ _ n) = n
getTypeNameSimple (VNature n) = n
getTypeNameSimple (VTerminal n) = n
getTypeNameSimple (VQuantity _ n) = n
getTypeNameSimple (VProtected t n) = if T.null t then n else Just t
getTypeNameSimple _ = Nothing

------------------------------------------------------------------------
-- Core: Type Conversion Cost
------------------------------------------------------------------------

-- | Compute the cost of converting a value of type 'actual' to type 'expected'.
--
-- This unifies the behavior of both 'Zeno.Semantic.Analyzer.isTypeCompatible'
-- and 'Zeno.Elaboration.Utils.isCompatible', adding a ranking dimension
-- that enables proper best-match overload selection.
typeConversionCost :: Subtypes -> VType -> VType -> ConversionCost
typeConversionCost _ expected actual
    | expected == actual = CostExact

-- Undefined types are always compatible but not exact.
typeConversionCost _ _ VUndefined = CostSubtype
typeConversionCost _ VUndefined _ = CostSubtype

-- Incomplete types: resolve via base type name matching.
typeConversionCost subtypes (VIncomplete n1) t2
    | Just n2 <- getTypeNameSimple t2
    , T.toLower (resolveBaseType subtypes n1) == T.toLower (resolveBaseType subtypes n2) =
        CostSubtype
    | otherwise = CostIncompatible
typeConversionCost subtypes t1 (VIncomplete n2)
    | Just n1 <- getTypeNameSimple t1
    , T.toLower (resolveBaseType subtypes n1) == T.toLower (resolveBaseType subtypes n2) =
        CostSubtype
    | otherwise = CostIncompatible

-- Array vs Array: both constraints and element types must be compatible.
typeConversionCost subtypes (VArray _ e1 n1) (VArray _ e2 n2)
    | namesCompatible subtypes n1 n2 = typeConversionCost subtypes e1 e2
    | otherwise = CostIncompatible

-- String vs String: check name compatibility.
typeConversionCost subtypes (VString _ n1) (VString _ n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible

-- String ↔ Array cross-compatibility (implicit conversion).
typeConversionCost subtypes (VString _ n1) (VArray _ elemType n2)
    | isCharacterElem elemType
        || (isNothing n1 && (isCharType elemType || elemType == VUndefined))
        || (isJust n1 && isJust n2 && namesCompatible subtypes n1 n2) =
        CostImplicit
    | otherwise = CostIncompatible
    where
        isCharacterElem (VEnum _ (Just nm)) = T.toLower nm == "character"
        isCharacterElem _ = False
typeConversionCost subtypes (VArray _ elemType n1) (VString _ n2)
    | isNothing n2 && (isCharType elemType || elemType == VUndefined) = CostImplicit
    | isJust n1 && isJust n2 && namesCompatible subtypes n1 n2 = CostImplicit
    | otherwise = CostIncompatible

-- Integer vs Integer
typeConversionCost subtypes (VInteger _ n1) (VInteger _ n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible

-- Real vs Real
typeConversionCost subtypes (VReal _ n1) (VReal _ n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible

-- Enum vs Enum
typeConversionCost subtypes (VEnum l1 n1) (VEnum l2 n2) =
    case (n1, n2) of
        (Just i1, Just i2)
            | T.toLower i2 == "enumeration" || null l2 -> CostUniversal
            | T.toLower i1 == "enumeration" || null l1 -> CostUniversal
            | namesCompatible subtypes (Just i1) (Just i2) -> CostSubtype
            | otherwise -> CostIncompatible
        (Nothing, Nothing)
            | null l1 || null l2 -> CostUniversal
            | length l1 == length l2 && and (zipWith enumLiteralEq l1 l2) -> CostExact
            | otherwise -> CostIncompatible
        (Nothing, Just _)
            | null l1 || all (\x -> any (enumLiteralEq x) l2) l1 -> CostSubtype
            | otherwise -> CostIncompatible
        (Just _, Nothing)
            | null l2 || all (\x -> any (enumLiteralEq x) l1) l2 -> CostSubtype
            | otherwise -> CostIncompatible
    where
        enumLiteralEq (ELId a) (ELId b) = T.toLower a == T.toLower b
        enumLiteralEq (ELChar a) (ELChar b) = a == b
        enumLiteralEq _ _ = False

-- Physical vs Physical — base physical types, subtypes, or overlapping units match
typeConversionCost subtypes (VPhysical _ p1 u1 n1) (VPhysical _ p2 u2 n2)
    | namesCompatible subtypes n1 n2
        || T.null p1
        || T.null p2
        || not (Set.null (Set.intersection (unitSet p1 u1) (unitSet p2 u2))) =
        CostSubtype
    | otherwise = CostIncompatible
    where
        unitSet p us = Set.fromList (map T.toLower (p : map fst us))

-- Record vs Record (recursive field matching)
typeConversionCost subtypes (VRecord f1 n1) (VRecord f2 n2)
    | length f1 /= length f2 || not (namesCompatible subtypes n1 n2) = CostIncompatible
    | length fieldCosts /= length f1 = CostIncompatible
    | CostIncompatible `elem` fieldCosts = CostIncompatible
    | null fieldCosts = CostExact
    | otherwise = maximum fieldCosts
    where
        fieldCosts =
            [ typeConversionCost subtypes v1 v2
            | ((k1, v1), (k2, v2)) <- zip f1 f2
            , T.toLower k1 == T.toLower k2
            ]

-- Quantity vs Quantity (unwraps to base type)
typeConversionCost subtypes (VQuantity t1 _) t2 = typeConversionCost subtypes t1 t2
typeConversionCost subtypes t1 (VQuantity t2 _) = typeConversionCost subtypes t1 t2

-- Protected type vs Protected type
typeConversionCost subtypes (VProtected t1 _) (VProtected t2 _)
    | namesCompatible subtypes (Just t1) (Just t2) = CostSubtype
    | otherwise = CostIncompatible

-- Nature, Terminal, Interface — name-based compatibility
typeConversionCost subtypes (VNature n1) (VNature n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible
typeConversionCost subtypes (VTerminal n1) (VTerminal n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible
typeConversionCost subtypes (VInterface n1) (VInterface n2)
    | namesCompatible subtypes n1 n2 = CostSubtype
    | otherwise = CostIncompatible

-- Access, File — recursive element matching
typeConversionCost subtypes (VAccess e1 n1) (VAccess e2 n2)
    | namesCompatible subtypes n1 n2 = typeConversionCost subtypes e1 e2
    | otherwise = CostIncompatible
typeConversionCost subtypes (VFile e1 n1) (VFile e2 n2)
    | namesCompatible subtypes n1 n2 = typeConversionCost subtypes e1 e2
    | otherwise = CostIncompatible

-- Subprogram — recursive argument and return matching
typeConversionCost subtypes (VSubprogram a1 r1 n1) (VSubprogram a2 r2 n2)
    | length a1 /= length a2 || not (namesCompatible subtypes n1 n2) = CostIncompatible
    | CostIncompatible `elem` paramCosts = CostIncompatible
    | null paramCosts = retCost
    | otherwise = max (maximum paramCosts) retCost
    where
        paramCosts = zipWith (typeConversionCost subtypes) a1 a2
        retCost = case (r1, r2) of
            (Just r1', Just r2') -> typeConversionCost subtypes r1' r2'
            (Nothing, Nothing) -> CostExact
            _ -> CostIncompatible

-- Catch-all: try base-type compatibility for scalars and names
typeConversionCost subtypes expected actual
    | expected == actual = CostExact
    | sameBase && isScalar expBase && not (isComposite expected) = CostSubtype
    | isUniversalCharCase actual expected || isUniversalCharCase expected actual = CostUniversal
    | nameOk = CostSubtype
    | otherwise = CostIncompatible
    where
        expBase = getBaseType expected
        actBase = getBaseType actual
        sameBase = expBase == actBase
        isScalar (VInteger{}) = True
        isScalar (VReal{}) = True
        isScalar (VPhysical{}) = True
        isScalar _ = False
        nameOk = case (getTypeNameSimple expected, getTypeNameSimple actual) of
            (Just n1, Just n2) -> namesCompatible subtypes (Just n1) (Just n2)
            _ -> False
        isUniversalCharCase (VEnum [] _) (VEnum _ _) = True
        isUniversalCharCase _ _ = False

------------------------------------------------------------------------
-- Derived: Boolean compatibility
------------------------------------------------------------------------

-- | Check if a value of type 'actual' is compatible with type 'expected'.
-- This is derived from 'typeConversionCost' — any cost other than
-- 'CostIncompatible' means compatible.
--
-- This replaces both 'Zeno.Semantic.Analyzer.isTypeCompatible' and
-- 'Zeno.Elaboration.Utils.isCompatible'.
isCompatible :: Subtypes -> VType -> VType -> Bool
isCompatible subtypes expected actual =
    typeConversionCost subtypes expected actual /= CostIncompatible
