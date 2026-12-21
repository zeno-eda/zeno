{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.NameResolve
-- Description : Name and symbol resolution during semantic analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements name resolution, selected name traversal, library prefix
-- handling, protected type member lookup, and symbol table lookup during semantic analysis.
module Zeno.Semantic.NameResolve
    ( -- * Name Normalization & Extraction
      stripNameAnnot
    , nameToHeadIdent
    , nameToIdent
    , baseTypeName
    , designatorToIdent
    , getProtectedTypeName
    , extractIfSubprogram
    , symTypeFromRExpr

      -- * Name Resolution
    , isScalarType
    , resolveName
    , resolveNameAndTypeWith
    , walkUseClause
    )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when, zipWithM_)
import Control.Monad.State (get, modify')
import Data.Foldable (forM_, mapM_, traverse_)
import Data.List (find)
import qualified Data.Map as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import Prelude hiding (mapM, mapM_)

import Zeno.Frontend.AST
    ( AssocElem (..)
    , Designator (..)
    , EnumLiteral (..)
    , Expr (..)
    , Ident
    , Literal (..)
    , Name (..)
    , ObjectClass (..)
    , Range (..)
    , Signature (..)
    , SubtypeInd (..)
    , designatorToIdent
    , nameToHeadIdent
    , simpleNameToIdent
    , stripExprAnnot
    , stripNameAnnot
    )
import Zeno.Semantic.Env (Analyzer, recordExprResolution, throwError)
import Zeno.Semantic.RAST (RExpr (..), RExprDesc (..))
import Zeno.Semantic.SymbolTable (SymbolTable (..), lookupSymbol, rootScope, useScope)
import Zeno.Semantic.Types
    ( FormalSpec
    , ResolvedBinding (..)
    , Scope (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VRange (..)
    , VType (..)
    , astRangeToVRange
    , extractLitInt
    , extractRangeBounds
    , isOverloadableSymbol
    , isSubprogSymbol
    )

-- | Alias for 'simpleNameToIdent', kept for semantic call-site compatibility.
nameToIdent :: Name -> Ident
nameToIdent = simpleNameToIdent

-- | Helper to get the base type identifier from a Name.
baseTypeName :: Name -> Ident
baseTypeName (NAnnotated _ inner) = baseTypeName inner
baseTypeName (NSimple i) = i
baseTypeName (NSelected _ i) = i
baseTypeName (NSlice prefix _) = baseTypeName prefix
baseTypeName (NIndexed prefix _) = baseTypeName prefix
baseTypeName (NAttr prefix _ _) = baseTypeName prefix
baseTypeName _ = "complex_name"

-- | Extract protected type name from VType if present.
getProtectedTypeName :: VType -> Maybe Ident
getProtectedTypeName (VProtected name mId)
    | not (T.null name) = Just name
    | otherwise = mId
getProtectedTypeName (VAccess t _) = getProtectedTypeName t
getProtectedTypeName _ = Nothing

-- | Check if all formal parameters have default expressions (callable with 0 args).
allHaveDefaults :: [FormalSpec] -> Bool
allHaveDefaults = all (\(_, _, hasDef) -> hasDef)

-- | Extract return type if symbol is a subprogram callable with 0 arguments.
extractIfSubprogram :: SymbolInfo -> VType
extractIfSubprogram s
    | SKSubprogram _ ps (Just ret) <- symKind s, allHaveDefaults ps = ret
    | VSubprogram [] (Just ret) _ <- symType s = ret
    | otherwise = symType s

-- | Extract type from RExpr.
symTypeFromRExpr :: RExpr -> VType
symTypeFromRExpr (RExpr ty _ _) = ty

-- | Check if a symbol is a subprogram.
isSubprog :: SymbolInfo -> Bool
isSubprog = isSubprogSymbol

-- | Reorder symbols to prioritize nullary subprograms returning string or non-access types.
orderNullarySyms :: [SymbolInfo] -> [SymbolInfo]
orderNullarySyms symList = case bestNullary of
    Just s -> s : filter (\x -> symIdent x /= symIdent s || symKind x /= symKind s) symList
    Nothing -> symList
    where
        getNullaryRet s
            | SKSubprogram _ ps (Just r) <- symKind s, allHaveDefaults ps = Just r
            | VSubprogram [] (Just r) _ <- symType s = Just r
            | otherwise = Nothing
        isStringRet (Just (VString{})) = True
        isStringRet (Just (VEnum _ (Just n))) | T.toLower n == "character" = True
        isStringRet _ = False
        isNonAccessRet (Just (VAccess{})) = False
        isNonAccessRet (Just _) = True
        isNonAccessRet Nothing = False
        bestNullary =
            find (isStringRet . getNullaryRet) symList
                <|> find (isNonAccessRet . getNullaryRet) symList
                <|> find (isJust . getNullaryRet) symList

-- | Check if a symbol is an entity declaration.
isEntitySym :: SymbolInfo -> Bool
isEntitySym s = case symKind s of
    SKEntity{} -> True
    _ -> False

-- | Resolve a Name in the current symbol table context.
resolveName :: (SubtypeInd -> Analyzer VType) -> Name -> Analyzer [SymbolInfo]
resolveName resolveSubtypeFn (NAnnotated _ inner) = resolveName resolveSubtypeFn inner
resolveName _ (NSimple ident)
    | T.toLower ident == "work" = do
        st <- get
        pure [SymbolInfo "work" VUndefined SKLibrary (Just (rootScope st)) Nothing]
    | otherwise = do
        st <- get
        let rawSyms = lookupSymbol ident st
            syms
                | any (not . isIncomplete) rawSyms = filter (not . isIncomplete) rawSyms
                | otherwise = rawSyms
        handleLookup st syms
    where
        isIncomplete s = case symType s of
            VIncomplete _ -> True
            _ -> False
        isEntOrComp s = case symKind s of
            SKEntity{} -> True
            SKComponent{} -> True
            _ -> False
        handleLookup st [] =
            pure $ case Map.lookup lowerIdent (stLibraries st) of
                Just sc
                    | Set.member lowerIdent (stDedicatedLibs st) ->
                        [SymbolInfo ident VUndefined SKLibrary (Just sc) Nothing]
                    | otherwise ->
                        [SymbolInfo ident VUndefined SKLibrary (Just (rootScope st)) Nothing]
                Nothing -> []
            where
                lowerIdent = T.toLower ident
        handleLookup _ xs@(_ : _ : _)
            | all isOverloadableSymbol xs
                || all isEntOrComp xs
                || (not (null nonEnts) && (length nonEnts == 1 || all isOverloadableSymbol nonEnts)) =
                pure xs
            | otherwise = throwError $ "Ambiguous name: " ++ T.unpack ident
            where
                nonEnts = filter (not . isEntitySym) xs
        handleLookup _ xs = pure xs
resolveName resolveSubtypeFn (NSignature name (Signature ps _)) =
    filter matchSig <$> resolveName resolveSubtypeFn name
    where
        matchSig sym = case symKind sym of
            SKSubprogram _ formals _ -> length formals == length ps
            _ -> False
resolveName resolveSubtypeFn (NSelected name ident)
    | NSimple libIdent <- stripNameAnnot name = do
        st <- get
        let lowerLib = T.toLower libIdent
            isWorkAlias =
                lowerLib == "work"
                    || ( Map.member lowerLib (stLibraries st)
                            && not (Set.member lowerLib (stDedicatedLibs st))
                       )
        if isWorkAlias
            then pure (lookupSymbol ident st)
            else fallbackSelected
    | otherwise = fallbackSelected
    where
        fallbackSelected = do
            st <- get
            parents <- resolveName resolveSubtypeFn name
            case parents of
                (p : _)
                    | T.toLower ident == "all"
                    , VAccess targetTy _ <- symType p ->
                        pure [SymbolInfo "all" targetTy (symKind p) Nothing (symMode p)]
                    | Just sc <- symScope p -> returnSyms p sc
                    | Just fields <- lookupRecordFields st (symType p) ->
                        pure $ case find (\(n, _) -> T.toLower n == T.toLower ident) fields of
                            Just (_, fTy) -> [SymbolInfo ident fTy (symKind p) Nothing (symMode p)]
                            Nothing -> []
                    | Just ptName <- getProtectedTypeName (symType p) -> do
                        let visMatches =
                                [tSym | tSym <- lookupSymbol ptName st, isJust (symScope tSym)]
                            pkgMatches =
                                [ tSym
                                | searchScope <- rootScope st : Map.elems (stLibraries st)
                                , syms <- Map.elems (scSymbols searchScope)
                                , pSym <- syms
                                , SKPackage{} <- [symKind pSym]
                                , Just pSc <- [symScope pSym]
                                , tSym <- Map.findWithDefault [] (T.toLower ptName) (scSymbols pSc)
                                , isJust (symScope tSym)
                                ]
                        case visMatches ++ pkgMatches of
                            (tSym : _) | Just sc' <- symScope tSym -> returnSyms p sc'
                            _ -> pure []
                    | otherwise -> pure []
                [] -> case stripNameAnnot name of
                    NIndexed inner _ -> do
                        if null (lookupSymbol (nameToHeadIdent inner) st)
                            then pure []
                            else pure (lookupSymbol ident st)
                    _ -> pure (lookupSymbol ident st)
        lookupRecordFields _ (VRecord fields _) = Just fields
        lookupRecordFields st (VAccess target _) = lookupRecordFields st target
        lookupRecordFields st (VIncomplete rName) =
            case [fields | s <- lookupSymbol rName st, symKind s == SKType, VRecord fields _ <- [symType s]] of
                (fields : _) -> Just fields
                [] -> Nothing
        lookupRecordFields _ _ = Nothing
        returnSyms parentSym sc = case syms of
            []
                | T.toLower (symIdent parentSym) == "standard" -> lookupSymbol ident <$> get
                | otherwise -> pure []
            xs@(_ : _ : _)
                | all isOverloadableSymbol xs -> pure xs
                | otherwise ->
                    throwError $
                        "Ambiguous selected name: "
                            ++ T.unpack ident
                            ++ " with "
                            ++ show (length syms)
                            ++ " symbols of kinds: "
                            ++ show (map symKind syms)
            xs -> pure xs
            where
                lowerId = T.toLower ident
                cleanId = T.dropAround (== '"') lowerId
                quotedId = "\"" <> cleanId <> "\""
                keys
                    | cleanId == lowerId = [cleanId, quotedId]
                    | otherwise = [lowerId, cleanId]
                syms = concatMap (\k -> Map.findWithDefault [] k (scSymbols sc)) keys
resolveName resolveSubtypeFn (NIndexed prefix _) =
    map unwrapIndexed <$> resolveName resolveSubtypeFn prefix
    where
        unwrapIndexed sym = case symType sym of
            VArray (_ : rest) elemTy _ ->
                sym
                    { symType = if null rest then elemTy else VArray rest elemTy Nothing
                    , symScope = Nothing
                    }
            VAccess (VArray (_ : rest) elemTy _) _ ->
                sym
                    { symType = if null rest then elemTy else VArray rest elemTy Nothing
                    , symScope = Nothing
                    }
            _ -> sym
resolveName resolveSubtypeFn (NSlice prefix _) = resolveName resolveSubtypeFn prefix
resolveName resolveSubtypeFn (NExternal _ _ subtype) = do
    ty <- resolveSubtypeFn subtype
    pure [SymbolInfo "external" ty (SKObject ObjSignal) Nothing Nothing]
resolveName _ _ = pure []

-- | Check that the leading library prefix of a use clause name has been made
-- visible via a preceding library clause (when it is not a local scope symbol).
checkUseLibVisible :: Name -> Analyzer ()
checkUseLibVisible (NAnnotated _ inner) = checkUseLibVisible inner
checkUseLibVisible (NSelected prefix _) = case stripNameAnnot prefix of
    NSimple libIdent -> do
        st <- get
        let lowerLib = T.toLower libIdent
        unless (Set.member lowerLib (stVisibleLibs st) || not (null (lookupSymbol libIdent st)))
            $ throwError
            $ "Library '" ++ T.unpack libIdent ++ "' is not declared by a library clause"
    other -> checkUseLibVisible other
checkUseLibVisible _ = pure ()

-- | Analyze VHDL use clauses, resolving made-visible scopes.
walkUseClause :: (SubtypeInd -> Analyzer VType) -> Name -> Analyzer ()
walkUseClause resolveSubtypeFn (NAnnotated _ inner) = walkUseClause resolveSubtypeFn inner
walkUseClause _ (NSimple _) =
    throwError "Use clause requires a selected name (e.g., library.package.all), not a simple name"
walkUseClause _ (NSelected (NSimple "std") "standard") = pure ()
walkUseClause _ (NSelected (NSelected (NSimple "std") "standard") "all") = pure ()
walkUseClause resolveSubtypeFn (NSelected prefix "all") = do
    checkUseLibVisible prefix
    parents <- resolveName resolveSubtypeFn prefix
    when (null parents)
        $ throwError
        $ "Cannot find package or library in use clause: " ++ show prefix
    mapM_ (traverse_ (modify' . useScope) . symScope) parents
walkUseClause resolveSubtypeFn name = do
    checkUseLibVisible name
    syms <- resolveName resolveSubtypeFn name
    when (null syms)
        $ throwError
        $ "Cannot find item in use clause: " ++ show name
    let allScope = Scope (Map.fromListWith (++) [(T.toLower (symIdent s), [s]) | s <- syms]) []
    modify' (useScope allScope)

-- | Resolve a Name and return its resolved expression using provided sub-evaluators.
resolveNameAndTypeWith
    :: (SubtypeInd -> Analyzer VType)
    -> (Expr -> Analyzer RExpr)
    -> (Maybe VType -> Name -> [AssocElem] -> Analyzer (Either String SymbolInfo))
    -> Name
    -> Analyzer RExpr
resolveNameAndTypeWith resolveSubtypeFn inferExprFn resolveOverloadFn = go
    where
        resolveOrderedName n = do
            syms <- resolveName resolveSubtypeFn n
            let exprSyms = case filter (not . isEntitySym) syms of
                    [] -> syms
                    ys -> ys
            case orderNullarySyms exprSyms of
                (s : _) -> pure $ RExpr (extractIfSubprogram s) (BindSymbol s) (RName n)
                [] -> do
                    case stripNameAnnot n of
                        NSimple ident
                            | T.toLower ident `notElem` ["all", "others", "open"]
                                && not (isCharTok ident) ->
                                throwError $ "Undeclared identifier: " ++ T.unpack ident
                        _ -> pure ()
                    pure $ RExpr VUndefined BindNone (RName n)
            where
                isCharTok t = T.length t >= 2 && T.isPrefixOf "'" t && T.isSuffixOf "'" t

        checkArrayIndexing allowScalarErr ident prefix exprs = do
            mapM_ (void . inferExprFn) exprs
            RExpr prefTy prefBind _ <- go prefix
            let name' = NIndexed prefix exprs
            case prefTy of
                VArray indices elemTy _ -> do
                    when (not (null exprs) && length exprs /= length indices)
                        $ throwError
                        $ "Array index count mismatch: expected "
                            ++ show (length indices)
                            ++ ", got "
                            ++ show (length exprs)
                    when (length exprs == length indices) $
                        zipWithM_ checkDim indices exprs
                    pure (RExpr elemTy prefBind (RName name'))
                ty
                    | allowScalarErr
                    , NSimple _ <- stripNameAnnot prefix
                    , isScalarType ty ->
                        throwError $ "Cannot index scalar object '" ++ T.unpack ident ++ "'"
                    | otherwise ->
                        pure (RExpr VUndefined prefBind (RName name'))

        checkDim (VIndexDiscrete vr) e
            | Just (low, high) <- extractRangeBounds vr
            , Just val <- extractLitInt e
            , val < low || val > high =
                throwError $
                    "Array index "
                        ++ show val
                        ++ " is outside bounds "
                        ++ show low
                        ++ " to "
                        ++ show high
        checkDim _ _ = pure ()

        go (NAnnotated id' inner) = do
            re@(RExpr ty binding _) <- go inner
            recordExprResolution id' ty binding
            pure re
        go (NSimple ident) = resolveOrderedName (NSimple ident)
        go (NSelected prefix ident) = do
            RExpr t _ _ <- go prefix
            let name' = NSelected prefix ident
            case t of
                VArray _ elemTy _ ->
                    pure (RExpr elemTy BindNone (RName name'))
                VRecord fields _ ->
                    case find (\(n, _) -> T.toLower n == T.toLower ident) fields of
                        Just (_, fieldTy) -> pure (RExpr fieldTy BindNone (RName name'))
                        Nothing ->
                            throwError $ "Record type has no field named '" ++ T.unpack ident ++ "'"
                VInterface _ -> resolveOrderedName name'
                t'
                    | isScalarType t' ->
                        throwError $
                            "Cannot access field '" ++ T.unpack ident ++ "' on non-composite type"
                _ -> resolveOrderedName name'
        go (NIndexed prefix exprs) = do
            let ident = nameToIdent prefix
                name' = NIndexed prefix exprs
            syms <- case stripNameAnnot prefix of
                NSimple _ -> lookupSymbol ident <$> get
                NSelected{} -> resolveName resolveSubtypeFn prefix
                _ -> pure []
            case syms of
                (s : _) -> case symKind s of
                    SKType -> case exprs of
                        [e] -> do
                            when (stripExprAnnot e == EOpen) $
                                throwError "Actual designator in type conversion cannot be 'open'"
                            when (isAggExpr (stripExprAnnot e)) $
                                throwError "Type conversion argument cannot be an aggregate"
                            when (isStrLitExpr (stripExprAnnot e)) $
                                throwError "Type conversion argument cannot be a string literal"
                            RExpr argTy _ _ <- inferExprFn e
                            checkTypeConversion (symType s) argTy
                            pure (RExpr (symType s) (BindSymbol s) (RName name'))
                        _ -> throwError "Type conversion requires exactly one argument"
                    SKSubprogram _ _ Nothing
                        | all isProcSymbol syms ->
                            throwError $
                                "Procedure call '"
                                    ++ T.unpack ident
                                    ++ "' cannot be used as an expression or prefix"
                    SKSubprogram _ _ (Just _) -> do
                        forM_ exprs $ \e ->
                            when (stripExprAnnot e == EOpen) $
                                throwError "Actual designator in subprogram call cannot be 'open'"
                        res <- resolveOverloadFn Nothing prefix (map (AssocElem Nothing) exprs)
                        case res of
                            Right m
                                | SKSubprogram _ _ (Just r) <- symKind m ->
                                    pure (RExpr r (BindSymbol m) (RName name'))
                            Left err
                                | err /= "Ambiguous overload"
                                , all isSubprogSymbol syms && not (any isNullaryArrayFn syms) ->
                                    throwError err
                            _ -> pure (RExpr VUndefined BindNone (RName name'))
                    SKObject _ -> checkArrayIndexing True ident prefix exprs
                    SKNature -> pure (RExpr (VTerminal Nothing) (BindSymbol s) (RName name'))
                    SKTerminal -> pure (RExpr (VTerminal Nothing) (BindSymbol s) (RName name'))
                    _ -> pure (RExpr VUndefined BindNone (RName name'))
                [] -> checkArrayIndexing False ident prefix exprs
            where
                isAggExpr (EAggregate _) = True
                isAggExpr _ = False
                isStrLitExpr (ELit (LString _)) = True
                isStrLitExpr _ = False
                isProcSymbol sym = case symKind sym of
                    SKSubprogram _ _ Nothing -> True
                    _ -> False
                isNullaryArrayFn sym = case symKind sym of
                    SKSubprogram _ ps (Just (VArray{})) | allHaveDefaults ps -> True
                    SKSubprogram _ ps (Just (VString{})) | allHaveDefaults ps -> True
                    _ -> False
                isNumericVTy (VInteger{}) = True
                isNumericVTy (VReal{}) = True
                isNumericVTy (VPhysical{}) = True
                isNumericVTy _ = False
                checkTypeConversion _ VUndefined = pure ()
                checkTypeConversion targetTy argTy
                    | isNumericVTy targetTy && not (isNumericVTy argTy) =
                        throwError
                            "Invalid type conversion: cannot convert non-numeric type to numeric type"
                    | VEnum{} <- targetTy
                    , isNumericVTy argTy || isArrVTy argTy =
                        throwError "Invalid type conversion to enumeration type"
                    | VArray dims1 _ _ <- targetTy
                    , VArray dims2 _ _ <- argTy
                    , length dims1 /= length dims2 =
                        throwError "Invalid array type conversion: dimension count mismatch"
                    | VArray{} <- targetTy
                    , not (isArrVTy argTy) =
                        throwError
                            "Invalid type conversion: cannot convert non-array type to array type"
                    | otherwise = pure ()
                isArrVTy (VArray{}) = True
                isArrVTy (VString{}) = True
                isArrVTy _ = False
        go (NSlice prefix rng) = do
            RExpr t b _ <- go prefix
            let vr = astRangeToVRange rng
                name' = NSlice prefix rng
            case (stripNameAnnot prefix, t) of
                (NSlice{}, _) -> pure ()
                (_, VArray (VIndexDiscrete declVr : _) _ _) -> checkSliceBounds declVr vr
                _ -> pure ()
            pure $ case t of
                VArray constrs elemTy nameOpt ->
                    RExpr
                        (VArray (VIndexDiscrete vr : drop 1 constrs) elemTy nameOpt)
                        b
                        (RName name')
                VString _ nameOpt ->
                    RExpr (VString (Just vr) nameOpt) b (RName name')
                _ -> RExpr VUndefined BindNone (RName name')
            where
                checkSliceBounds declVr sliceVr =
                    case (extractRangeBounds declVr, extractRangeBounds sliceVr) of
                        (Just (dLo, dHi), Just (sLo, sHi))
                            | sLo <= sHi && (sLo < dLo || sHi > dHi) ->
                                throwError $
                                    "Slice bounds "
                                        ++ show sLo
                                        ++ ".."
                                        ++ show sHi
                                        ++ " exceed array bounds "
                                        ++ show dLo
                                        ++ ".."
                                        ++ show dHi
                        _ -> pure ()
        go (NAttr prefix attr mexpr) = do
            RExpr t _ _ <- go prefix
            let name' = NAttr prefix attr mexpr
                val = T.toLower attr
                amsArgAttrs =
                    ["slew", "ramp", "lt", "ltf", "z", "ztf", "delayed", "above"]
                predefinedAttrs =
                    [ "base"
                    , "left"
                    , "right"
                    , "high"
                    , "low"
                    , "ascending"
                    , "image"
                    , "value"
                    , "pos"
                    , "val"
                    , "succ"
                    , "pred"
                    , "leftof"
                    , "rightof"
                    , "range"
                    , "reverse_range"
                    , "length"
                    , "delayed"
                    , "stable"
                    , "quiet"
                    , "transaction"
                    , "event"
                    , "active"
                    , "last_event"
                    , "last_active"
                    , "last_value"
                    , "driving"
                    , "driving_value"
                    , "simple_name"
                    , "instance_name"
                    , "path_name"
                    , "element"
                    , "subtype"
                    , "index"
                    , "designated_subtype"
                    , "reflect"
                    , "converse"
                    , "record"
                    , "dot"
                    , "integ"
                    , "slew"
                    , "ramp"
                    , "lt"
                    , "ltf"
                    , "z"
                    , "ztf"
                    , "above"
                    , "across"
                    , "through"
                    , "contribution"
                    , "reference"
                    ]
            st <- get
            when (val `notElem` predefinedAttrs && null (lookupSymbol attr st))
                $ throwError
                $ "Undefined attribute: '" ++ T.unpack attr
            let isScalarRangeAttr = val `elem` ["range", "reverse_range"]
                isScalarLenAttr = val == "length" && case t of VEnum{} -> False; _ -> True
            when ((isScalarRangeAttr || isScalarLenAttr) && isScalarType t)
                $ throwError
                $ "Attribute '" ++ T.unpack attr ++ "' cannot be applied to scalar type"
            when (val `elem` amsArgAttrs) $
                traverse_ (void . inferExprFn) mexpr
            let resTy
                    | val == "dot" = VQuantity t Nothing
                    | val `elem` ["left", "right", "low", "high"] = attrType t
                    | val `elem` ["range", "reverse_range"] = VUndefined
                    | val == "length" = VInteger Nothing Nothing
                    | val `elem` ["event", "stable", "above"] =
                        VEnum [ELId "false", ELId "true"] Nothing
                    | val `elem` ["last_value", "base", "integ", "delayed", "slew"] = t
                    | val `elem` ["ramp", "lt", "ltf", "z", "ztf"] =
                        VQuantity (VReal Nothing Nothing) Nothing
                    | val `elem` ["across", "through", "contribution", "reference"] =
                        VQuantity (VReal Nothing Nothing) Nothing
                    | otherwise = VUndefined
            pure (RExpr resTy BindNone (RName name'))
            where
                attrType (VArray _ _ _) = VInteger Nothing Nothing
                attrType (VString _ _) = VInteger Nothing Nothing
                attrType (VAccess inner _) = attrType inner
                attrType ty = baseType ty
                baseType (VInteger _ _) = VInteger Nothing Nothing
                baseType (VReal _ _) = VReal Nothing Nothing
                baseType (VPhysical _ u us _) = VPhysical Nothing u us Nothing
                baseType ty = ty
        go name@(NExternal _ _ subtype) = do
            ty <- resolveSubtypeFn subtype
            pure (RExpr ty BindNone (RName name))
        go name = pure (RExpr VUndefined BindNone (RName name))

isScalarType :: VType -> Bool
isScalarType (VInteger{}) = True
isScalarType (VReal{}) = True
isScalarType (VEnum{}) = True
isScalarType (VPhysical{}) = True
isScalarType _ = False
