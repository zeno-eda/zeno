{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Elaboration.TypeInference
-- Description : Type inference, type resolution, and signal extraction for expressions
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements type inference and resolution for VHDL expressions during elaboration,
-- as well as type conversion helper functions and signal extraction combinators.
module Zeno.Elaboration.TypeInference
    ( -- * Type Resolution & Inference Entry Points
      resolveExprTypeImpl
    , inferExprTypeImpl
    , shouldCallNullaryOverEnum
    , convertExprType
    , extractSignalsRImpl

      -- * Fixed-Point Type Calculations
    , isFixedType
    , computeFixedBinOpType
    , getFixedBounds
    , rExprToInt
    , nameToHeadIdent
    )
where

import Control.Monad (unless, when, zipWithM, (>=>))
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask)
import Control.Monad.State.Strict (get, gets, modify', put)
import Data.Array (listArray)
import Data.Foldable (forM_)
import Data.List (findIndex, foldl', null, replicate, reverse, splitAt, zip, zipWith)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM)

import Zeno.Elaboration.IR
import Zeno.Elaboration.StaticEval (isTypeName)
import Zeno.Elaboration.Types
import Zeno.Elaboration.Utils
    ( derefTypeM
    , ensurePackageElaborated
    , getProtectedTypeName
    , is1DVectorType
    , isFlatRecordTarget
    , mkRAssoc
    , mkRExpr
    , nameToIdent
    , recordFieldOffset
    , resolveElabType
    , speculate
    , stripLibraryPrefix
    , stripNameAnnot
    , stripNameAnnotRec
    , typeSlotCount
    , withPackageContext
    )
import Zeno.Frontend.AST
    ( EnumLiteral (..)
    , Ident
    , Literal (..)
    , Name (..)
    , SubprogSpec (..)
    , nameToHeadIdent
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import Zeno.Semantic.TypeCompatibility (Subtypes, isCompatible)
import qualified Zeno.Semantic.Types as ST

-- | Return the return types of all parameterless functions named @name@.
nullaryFuncRetTypes :: ElabState -> Ident -> [ST.VType]
nullaryFuncRetTypes s name =
    [ rt
    | def <- Map.findWithDefault [] actualName (esSubprogDefs s)
    , null (rsdFormals def)
    , Just rt <- [rsdRetType def]
    ]
  where
    lower = T.toLower name
    actualName = Map.findWithDefault lower lower (esSubprogEnv s)

-- | Return 'True' when a simple name has a static enum literal binding in
-- 'esStaticEnv' that does not match 'esExpectedType', while a parameterless
-- function with the same name in 'esSubprogDefs' does match 'esExpectedType'.
-- Handles VHDL overloading of enum literals and parameterless functions
-- (e.g. @RandomDistType.UNIFORM@ vs @RandomPType.Uniform return real@).
shouldCallNullaryOverEnum :: ElabState -> Ident -> Bool
shouldCallNullaryOverEnum s name =
    case (esExpectedType s, Map.lookup lower (esStaticEnv s)) of
        (Just expTy, Just (VEnum _))
            | not (Map.member lower (esEnv s)) ->
                let enumMatches =
                        maybe
                            False
                            (isCompatible (esSubtypes s) expTy)
                            (Map.lookup lower (esObjTypes s))
                    retTypes = nullaryFuncRetTypes s lower
                 in not enumMatches && any (isCompatible (esSubtypes s) expTy) retTypes
        _ -> False
  where
    lower = T.toLower name

-- | Resolves the VType of a resolved expression during elaboration.
resolveExprTypeImpl :: MonadElaborate m => RAST.RExpr -> m ST.VType
resolveExprTypeImpl re = do
    s <- get
    case RAST.rExprDesc re of
        RAST.RName n
            | NSimple name <- stripNameAnnotRec n
            , shouldCallNullaryOverEnum s name ->
                resolveDesc (RAST.RFuncCall (NSimple name) [] [])
        _
            | ty /= ST.VUndefined -> return ty
            | otherwise -> resolveDesc (RAST.rExprDesc re)
    where
        ty = RAST.rExprType re

        resolveDesc (RAST.RLit (LInt _ _)) = return (ST.VInteger Nothing Nothing)
        resolveDesc (RAST.RLit (LFloat _ _)) = return (ST.VReal Nothing Nothing)
        resolveDesc (RAST.RLit (LPhysical _ name)) =
            return (ST.VPhysical Nothing (nameToIdent name) [] Nothing)
        resolveDesc (RAST.RLit (LChar c)) = return (ST.VEnum [ELChar c] Nothing)
        resolveDesc (RAST.RLit (LString s)) = do
            let len = T.length s
                one = RAST.untypedRExpr (RAST.RLit (LInt 1 Nothing))
                high = RAST.untypedRExpr (RAST.RLit (LInt (fromIntegral len) Nothing))
                rng = ST.VRangeTo one high
            return (ST.VString (Just rng) Nothing)
        resolveDesc (RAST.RLit (LBitString _ _ _)) =
            return
                ( ST.VArray
                    [ST.VIndexUnconstrained]
                    (ST.VEnum [ELChar '0', ELChar '1'] Nothing)
                    Nothing
                )
        resolveDesc (RAST.RLit LNull) = return (ST.VAccess ST.VUndefined Nothing)
        resolveDesc (RAST.RName name)
            | name /= stripLibraryPrefix name = resolveDesc (RAST.RName (stripLibraryPrefix name))
        resolveDesc (RAST.RName n) = do
            s <- get
            let n' = stripNameAnnot n
            case n' of
                NAnnotated _ _ -> error "stripNameAnnot should remove NAnnotated"
                NIndexed base exprs -> do
                    isTypeNameVal <- isTypeName base
                    if isTypeNameVal
                        then resolveElabType base
                        else do
                            let name = T.toLower $ nameToIdent base
                                actualName = Map.findWithDefault name name (esSubprogEnv s)
                                isNonEnumStatic = case Map.lookup name (esStaticEnv s) of
                                    Just (VEnum _) -> False
                                    Just _ -> True
                                    Nothing -> False
                                isLocalObj =
                                    Map.member name (esEnv s) || isNonEnumStatic
                                checkIsSubprog =
                                    ( Map.member (T.toLower name) (esSubprogDefs s)
                                        || Map.member (T.toLower actualName) (esSubprogDefs s)
                                        || T.toLower actualName == "to_string"
                                    )
                                        && not isLocalObj
                                cleanBase = stripNameAnnotRec base
                            isSubprogram <- case cleanBase of
                                AST.NSelected prefix selector -> do
                                    let prefix' = stripNameAnnotRec prefix
                                        pkgName = T.toLower (nameToIdent prefix')
                                    if Map.member pkgName (esPkgInsts s)
                                        then case Map.lookup pkgName (esPkgInsts s) of
                                            Just inst ->
                                                return $
                                                    Map.member
                                                        (T.toLower selector)
                                                        (piSubprogDefs inst)
                                            Nothing -> return False
                                        else do
                                            resPt <-
                                                speculate
                                                    ( resolveExprType
                                                        (RAST.untypedRExpr (RAST.RName prefix'))
                                                    )
                                            case resPt of
                                                Right vt -> do
                                                    actualType <- derefTypeM vt
                                                    case getProtectedTypeName s actualType of
                                                        Just typeName ->
                                                            case Map.lookup
                                                                (T.toLower typeName)
                                                                (esProtectedSubprogs s) of
                                                                Just subprogMap ->
                                                                    return $
                                                                        Map.member
                                                                            (T.toLower selector)
                                                                            subprogMap
                                                                Nothing -> return False
                                                        Nothing -> return checkIsSubprog
                                                _ -> return checkIsSubprog
                                _ -> return checkIsSubprog
                            if isSubprogram
                                then do
                                    rArgs <- mapM (fmap (RAST.RAssocElem Nothing) . mkRExpr) exprs
                                    resolveDesc (RAST.RFuncCall base [] rArgs)
                                else resolvePrefixType n
                NSimple name -> do
                    let actualName =
                            Map.findWithDefault (T.toLower name) (T.toLower name) (esSubprogEnv s)
                        isLocalObj =
                            Map.member (T.toLower name) (esEnv s)
                                || Map.member (T.toLower name) (esStaticEnv s)
                    if ( (Map.member (T.toLower actualName) (esSubprogDefs s) || actualName == "now")
                            && not isLocalObj
                       )
                        || shouldCallNullaryOverEnum s name
                        then resolveDesc (RAST.RFuncCall (NSimple name) [] [])
                        else resolvePrefixType n
                NSelected prefix field -> do
                    let prefix' = stripNameAnnotRec prefix
                    resPt <- speculate (resolveExprType (RAST.untypedRExpr (RAST.RName prefix')))
                    isProtectedMethod <- case resPt of
                        Right vt -> do
                            actualType <- derefTypeM vt
                            case getProtectedTypeName s actualType of
                                Just typeName ->
                                    case Map.lookup (T.toLower typeName) (esProtectedSubprogs s) of
                                        Just subprogMap ->
                                            return $ Map.member (T.toLower field) subprogMap
                                        Nothing -> return False
                                Nothing -> return False
                        _ -> return False
                    let pkgName = T.toLower (nameToIdent prefix')
                    isPkgSubprog <-
                        if Map.member pkgName (esPkgInsts s) || Map.member pkgName (esPackages s)
                            then do
                                ensurePackageElaborated prefix'
                                s' <- get
                                case Map.lookup pkgName (esPkgInsts s') of
                                    Just inst ->
                                        return $
                                            Map.member (T.toLower field) (piSubprogDefs inst)
                                                || ( pkgName == "standard"
                                                        && T.toLower field
                                                            `elem` [ "now"
                                                                   , "to_string"
                                                                   , "minimum"
                                                                   , "maximum"
                                                                   ]
                                                   )
                                    _ -> return False
                            else return False
                    if isProtectedMethod || isPkgSubprog
                        then resolveDesc (RAST.RFuncCall (NSelected prefix' field) [] [])
                        else resolvePrefixType n
                _ -> resolvePrefixType n
        resolveDesc (RAST.RBinary op l r) = do
            s <- get
            let opStr = case op of
                    AST.MatchEq -> "?="
                    AST.MatchNeq -> "?/="
                    AST.MatchLt -> "?<"
                    AST.MatchLe -> "?<="
                    AST.MatchGt -> "?>"
                    AST.MatchGe -> "?>="
                    _ -> ""
            if not (T.null opStr) && Map.member (T.toLower opStr) (esSubprogDefs s)
                then do
                    mMatch <-
                        speculate
                            ( resolveSubprog
                                (NSimple opStr)
                                [RAST.RAssocElem Nothing l, RAST.RAssocElem Nothing r]
                                (Just Nothing)
                            )
                    case mMatch of
                        Right resolvedDef -> case rsdSpec resolvedDef of
                            AST.FuncSpec _ _ _ _ _ retInd -> elabSubtypeInd retInd
                            _ -> return ulogicType
                        Left _ -> return ulogicType
                else do
                    (lt, rt) <-
                        withExpectedType Nothing $ (,) <$> resolveExprType l <*> resolveExprType r
                    case op of
                        AST.EqOp -> return boolType
                        AST.Neq -> return boolType
                        AST.Lt -> return boolType
                        AST.Le -> return boolType
                        AST.Gt -> return boolType
                        AST.Ge -> return boolType
                        AST.MatchEq -> return ulogicType
                        AST.MatchNeq -> return ulogicType
                        AST.MatchLt -> return ulogicType
                        AST.MatchLe -> return ulogicType
                        AST.MatchGt -> return ulogicType
                        AST.MatchGe -> return ulogicType
                        AST.And -> return lt
                        AST.Or -> return lt
                        AST.Xor -> return lt
                        AST.Concat -> case (lt, rt) of
                            (ST.VString _ Nothing, ST.VString _ (Just nm)) ->
                                return (ST.VString Nothing (Just nm))
                            (ST.VString _ Nothing, ST.VArray dims el nm) ->
                                return
                                    ( ST.VArray
                                        (map (const ST.VIndexUnconstrained) dims)
                                        el
                                        nm
                                    )
                            (ST.VArray dims el nm, _) ->
                                return
                                    ( ST.VArray
                                        (map (const ST.VIndexUnconstrained) dims)
                                        el
                                        nm
                                    )
                            (ST.VString _ nm, _) -> return (ST.VString Nothing nm)
                            (_, ST.VArray dims el nm) ->
                                return
                                    ( ST.VArray
                                        (map (const ST.VIndexUnconstrained) dims)
                                        el
                                        nm
                                    )
                            (_, ST.VString _ nm) -> return (ST.VString Nothing nm)
                            (ST.VEnum _ (Just n1), ST.VEnum _ (Just n2))
                                | T.toLower n1 == "character" && T.toLower n2 == "character" ->
                                    return (ST.VString Nothing (Just "string"))
                            _ -> do
                                expTy <- gets esExpectedType
                                return $ fromMaybe ulogicVecType expTy
                                where
                                    ulogicVecType =
                                        ST.VArray
                                            [ST.VIndexUnconstrained]
                                            ulogicType
                                            (Just "std_ulogic_vector")
                        _
                            | isFixedType lt -> return $ computeFixedBinOpType op lt rt
                            | otherwise -> return lt
            where
                boolType = ST.VEnum [AST.ELId "false", AST.ELId "true"] Nothing
                ulogicType =
                    ST.VEnum
                        [ AST.ELId "u"
                        , AST.ELId "x"
                        , AST.ELId "0"
                        , AST.ELId "1"
                        , AST.ELId "z"
                        , AST.ELId "w"
                        , AST.ELId "l"
                        , AST.ELId "h"
                        , AST.ELId "-"
                        ]
                        (Just "std_ulogic")
        resolveDesc (RAST.RUnary op e)
            | op `elem` [AST.UAnd, AST.UOr, AST.UNand, AST.UNor, AST.UXor, AST.UXnor] = do
                t <- withExpectedType Nothing (resolveExprType e)
                t' <- derefTypeM t
                case t' of
                    ST.VArray _ elemTy _ -> return elemTy
                    _ -> return t
            | op == AST.UCondition =
                return (ST.VEnum [AST.ELId "false", AST.ELId "true"] (Just "boolean"))
            | otherwise =
                withExpectedType Nothing (resolveExprType e)
        resolveDesc (RAST.RFuncCall subprogName gActuals pActuals)
            | subprogName /= stripLibraryPrefix subprogName =
                resolveDesc (RAST.RFuncCall (stripLibraryPrefix subprogName) gActuals pActuals)
        resolveDesc (RAST.RFuncCall name _ actuals) =
            withPackageContext name $ do
                s <- get
                let cleanSubprogName = stripNameAnnotRec name
                mProtectedRetType <- lookupProtectedRetType s cleanSubprogName
                case mProtectedRetType of
                    Just rt -> return rt
                    Nothing -> do
                        resolvedDef <- resolveSubprog name actuals (Just (esExpectedType s))
                        let baseTypeM = case rsdSpec resolvedDef of
                                FuncSpec _ _ _ _ _ rt -> elabSubtypeInd rt
                                _ -> throwError "Subprogram is not a function"
                            nLower = T.toLower (nameToHeadIdent name)
                        inferIntrinsicCallType nLower actuals baseTypeM
            where
                lookupProtectedRetType s (AST.NSelected prefix field) = do
                    resPt <- speculate (resolveExprType (RAST.untypedRExpr (RAST.RName prefix)))
                    case resPt of
                        Right vt -> do
                            actualType <- derefTypeM vt
                            return $ do
                                typeName <- getProtectedTypeName s actualType
                                subprogMap <-
                                    Map.lookup (T.toLower typeName) (esProtectedSubprogs s)
                                case Map.lookup (T.toLower field) subprogMap of
                                    Just [def] -> rsdRetType def
                                    _ -> Nothing
                        Left _ -> return Nothing
                lookupProtectedRetType _ _ = return Nothing

                inferIntrinsicCallType nLower args baseTypeM
                    | nLower `elem` ["resize", "to_ufixed", "to_sfixed"]
                    , (_ : RAST.RAssocElem _ leftExpr : RAST.RAssocElem _ rightExpr : _) <- args = do
                        baseType <- baseTypeM
                        return $ withDowntoBounds leftExpr rightExpr baseType
                    | nLower `elem` ["resize", "to_unsigned", "to_signed"]
                    , [_, RAST.RAssocElem _ sizeExpr] <- args = do
                        baseType <- baseTypeM
                        let one = RAST.untypedRExpr (RAST.RLit (LInt 1 Nothing))
                            leftExpr = RAST.untypedRExpr (RAST.RBinary AST.Sub sizeExpr one)
                            rightExpr = RAST.untypedRExpr (RAST.RLit (LInt 0 Nothing))
                        return $ withDowntoBounds leftExpr rightExpr baseType
                    | nLower
                        `elem` [ "shift_right"
                               , "shift_left"
                               , "sll"
                               , "srl"
                               , "sla"
                               , "sra"
                               , "rol"
                               , "ror"
                               , "+"
                               , "-"
                               , "*"
                               , "/"
                               , "rem"
                               , "mod"
                               , "add_carry"
                               , "mac"
                               ]
                    , (RAST.RAssocElem _ firstExpr : _) <- args = do
                        baseType <- baseTypeM
                        firstType <- resolveExprType firstExpr
                        return $ case (baseType, firstType) of
                            (ST.VArray _ elemType typeName, ST.VArray [ST.VIndexDiscrete rng] _ _) ->
                                ST.VArray [ST.VIndexDiscrete rng] elemType typeName
                            _ -> baseType
                    | otherwise = baseTypeM

                withDowntoBounds leftExpr rightExpr (ST.VArray _ elemType typeName) =
                    ST.VArray
                        [ST.VIndexDiscrete (ST.VRangeDownto leftExpr rightExpr)]
                        elemType
                        typeName
                withDowntoBounds _ _ baseType = baseType
        resolveDesc (RAST.RQual name _) = resolveElabType name
        resolveDesc (RAST.RCond (RAST.RCondExprPart v _ : _)) = resolveExprType v
        resolveDesc (RAST.RAggregate _) = do
            s <- get
            case esExpectedType s of
                Just t -> do
                    actual <- derefTypeM t
                    case actual of
                        ST.VArray{} -> return t
                        ST.VRecord{} -> return t
                        ST.VString{} -> return t
                        ST.VUndefined -> return t
                        _ ->
                            throwError $
                                "Aggregate expression cannot have non-composite type: "
                                    ++ show actual
                Nothing -> return ST.VUndefined
        resolveDesc _ = return (ST.VInteger Nothing Nothing)

-- | Filter viable return types from candidate subprogram definitions against actual argument types.
filterViableReturnTypes
    :: [ResolvedSubprogDef]
    -> [[ST.VType]]
    -> Subtypes
    -> [ST.VType]
filterViableReturnTypes defs argTypesList subtypes =
    Set.toList . Set.fromList $
        [ rt
        | def <- defs
        , Just rt <- [rsdRetType def]
        , let formals = rsdFormals def
        , length formals == length argTypesList
        , and
            ( zipWith
                ( \(_, ft, _) actualTypes ->
                    null actualTypes || any (isCompatible subtypes ft) actualTypes
                )
                formals
                argTypesList
            )
        ]

-- | Infer all possible types of a resolved expression without expected-type context.
inferExprTypeImpl :: MonadElaborate m => RAST.RExpr -> m [ST.VType]
inferExprTypeImpl rawExpr = case RAST.rExprDesc rawExpr of
    RAST.RAggregate _ -> do
        s <- get
        return $ maybeToList (esExpectedType s)
    RAST.RName n -> do
        s <- get
        let cleanName = stripNameAnnotRec n
        case cleanName of
            NSimple i -> do
                let lower = T.toLower i
                    isVarOrConst = Map.member lower (esEnv s)
                    staticEntry = Map.lookup lower (esStaticEnv s)
                    isEnumLit = case staticEntry of
                        Just (VEnum _) -> True
                        _ -> False
                    hasNonEnumStatic = case staticEntry of
                        Just (VEnum _) -> False
                        Just _ -> True
                        Nothing -> False
                    retTypes = nullaryFuncRetTypes s lower
                if isVarOrConst || hasNonEnumStatic
                    then fallback
                    else if isEnumLit && not (null retTypes)
                        then do
                            fbTypes <- fallback
                            return (Set.toList (Set.fromList (fbTypes ++ retTypes)))
                        else if null retTypes || isEnumLit
                            then fallback
                            else return (Set.toList (Set.fromList retTypes))
            NIndexed base exprs -> do
                isTypeNameVal <- isTypeName base
                if isTypeNameVal
                    then fallback
                    else do
                        let baseIdent = T.toLower (nameToIdent (stripNameAnnotRec base))
                            actualName = Map.findWithDefault baseIdent baseIdent (esSubprogEnv s)
                            defs = Map.findWithDefault [] actualName (esSubprogDefs s)
                        if null defs
                            then fallback
                            else do
                                argTypesList <- mapM (mkRExpr >=> inferExprType) exprs
                                let viable =
                                        filterViableReturnTypes defs argTypesList (esSubtypes s)
                                if null viable then fallback else return viable
            NSelected prefix selector -> do
                let pkgName = T.toLower (nameToIdent (stripNameAnnotRec prefix))
                case Map.lookup pkgName (esPkgInsts s) of
                    Just inst -> do
                        let defs = Map.findWithDefault [] (T.toLower selector) (piSubprogDefs inst)
                            retTypes =
                                [ rt
                                | def <- defs
                                , null (rsdFormals def)
                                , Just rt <- [rsdRetType def]
                                ]
                        if null retTypes
                            then fallback
                            else return (Set.toList (Set.fromList retTypes))
                    Nothing -> fallback
            _ -> fallback
    RAST.RFuncCall fn gargs args -> do
        s <- get
        let defs = case stripNameAnnotRec fn of
                NSelected prefix selector ->
                    let pkgName = T.toLower (nameToIdent (stripNameAnnotRec prefix))
                     in case Map.lookup pkgName (esPkgInsts s) of
                            Just inst ->
                                Map.findWithDefault [] (T.toLower selector) (piSubprogDefs inst)
                            Nothing -> Map.findWithDefault [] (T.toLower selector) (esSubprogDefs s)
                _ ->
                    let baseIdent = T.toLower (nameToIdent (stripNameAnnotRec fn))
                        actualName = Map.findWithDefault baseIdent baseIdent (esSubprogEnv s)
                     in Map.findWithDefault [] actualName (esSubprogDefs s)
            exprs = [e | RAST.RAssocElem _ e <- gargs ++ args]
        if null defs
            then fallback
            else do
                argTypesList <- mapM inferExprType exprs
                let viable = filterViableReturnTypes defs argTypesList (esSubtypes s)
                if null viable then fallback else return viable
    _ -> fallback
    where
        fallback = (: []) <$> resolveExprType rawExpr

-- | Check if a type is a fixed-point type (ufixed or sfixed).
isFixedType :: ST.VType -> Bool
isFixedType (ST.VArray _ _ (Just name))
    | n == "ufixed" || n == "sfixed" = True
    | otherwise = False
    where
        n = T.toLower name
isFixedType _ = False

-- | Statically evaluate a resolved expression literal to an integer, returning Nothing on failure.
rExprToInt :: RAST.RExpr -> Maybe Integer
rExprToInt (RAST.RExpr _ _ (RAST.RLit (AST.LInt v _))) = Just v
rExprToInt (RAST.RExpr _ _ (RAST.RUnary AST.UMinus e)) = negate <$> rExprToInt e
rExprToInt _ = Nothing

-- | Extract bounds of a fixed-point type, returning (left, right, isDownto) if successful.
getFixedBounds :: ST.VType -> Maybe (Integer, Integer, Bool)
getFixedBounds (ST.VArray [ST.VIndexDiscrete (ST.VRangeDownto el er)] _ _) =
    (\l r -> (l, r, True)) <$> rExprToInt el <*> rExprToInt er
getFixedBounds (ST.VArray [ST.VIndexDiscrete (ST.VRangeTo el er)] _ _) =
    (\l r -> (l, r, False)) <$> rExprToInt el <*> rExprToInt er
getFixedBounds _ = Nothing

-- | Compute the resulting fixed-point type of a binary operation.
computeFixedBinOpType :: AST.BinaryOp -> ST.VType -> ST.VType -> ST.VType
computeFixedBinOpType op lt rt = fromMaybe lt $ do
    (l1, r1, downto) <- getFixedBounds lt
    (l2, r2, _) <- getFixedBounds rt
    let (lRes, rRes) = case op of
            AST.Add -> (max l1 l2 + 1, min r1 r2)
            AST.Sub -> (max l1 l2 + 1, min r1 r2)
            AST.Mul -> (l1 + l2 + 1, r1 + r2)
            AST.Div -> (l1 - r2 + 1, r1 - l2 - 1)
            _ -> (l1, r1)
        mkBound v
            | v >= 0 = RAST.untypedRExpr (RAST.RLit (AST.LInt v Nothing))
            | otherwise =
                RAST.untypedRExpr
                    ( RAST.RUnary
                        AST.UMinus
                        (RAST.untypedRExpr (RAST.RLit (AST.LInt (negate v) Nothing)))
                    )
        el = mkBound lRes
        er = mkBound rRes
        range = if downto then ST.VRangeDownto el er else ST.VRangeTo el er
    case lt of
        ST.VArray _ elemType name -> return $ ST.VArray [ST.VIndexDiscrete range] elemType name
        _ -> Nothing

-- | Extract memory indices of signals referenced in a VHDL name.
extractSignalsFromName :: MonadElaborate m => Name -> m [MemIndex]
extractSignalsFromName (NAnnotated _ inner) = extractSignalsFromName inner
extractSignalsFromName (NSimple i) = do
    s <- get
    let lowerName = T.toLower i
    case Map.lookup lowerName (esEnv s) of
        Just idx -> do
            mType <- speculate (resolvePrefixType (NSimple i))
            actualType <- case mType of
                Right vt -> derefTypeM vt
                Left _ -> do
                    let vt =
                            Map.findWithDefault
                                (ST.VInteger Nothing Nothing)
                                lowerName
                                (esObjTypes s)
                    derefTypeM vt
            let slots = typeSlotCount actualType
            return [idx .. idx + slots - 1]
        Nothing
            | lowerName == "domain" -> do
                if esDomainReg s >= 0
                    then return [esDomainReg s]
                    else do
                        dIdx <- allocMem
                        modify' $ \s' ->
                            setEsDomainReg dIdx $
                                setEsInitialValues
                                    (Map.insert dIdx (VEnum 0) (esInitialValues s'))
                                    s'
                        return [dIdx]
            | otherwise -> return []
extractSignalsFromName (NSelected p field)
    | T.toLower field == "domain" = extractSignalsFromName (NSimple "domain")
extractSignalsFromName (NSelected p field) = do
    mType <- speculate (resolvePrefixType p)
    case mType of
        Right pType -> do
            actualPType <- derefTypeM pType
            case actualPType of
                ST.VRecord fields _
                    | isFlatRecordTarget p
                    , Just (off, fType) <- recordFieldOffset fields field -> do
                        pIdxs <- extractSignalsFromName p
                        case pIdxs of
                            (baseIdx : _) -> do
                                actualFType <- derefTypeM fType
                                let fSlots = typeSlotCount actualFType
                                return [baseIdx + off .. baseIdx + off + fSlots - 1]
                            [] -> return []
                _ -> extractSignalsFromName p
        Left _ -> extractSignalsFromName p
extractSignalsFromName (NIndexed b es) =
    (++) <$> extractSignalsFromName b <*> (concat <$> mapM (mkRExpr >=> extractSignalsR) es)
extractSignalsFromName (NSlice b _) = extractSignalsFromName b
extractSignalsFromName (NAttr p _ _) = extractSignalsFromName p
extractSignalsFromName (NExternal _ path _) = do
    hpath <- resolveHierarchicalName path
    s <- get
    case Map.lookup hpath (esGlobalEnv s) of
        Just (idx, vtype, _) -> do
            actualType <- derefTypeM vtype
            let slots = typeSlotCount actualType
            return [idx .. idx + slots - 1]
        Nothing -> return []
extractSignalsFromName _ = return []

-- | Extract signal dependencies directly from a resolved expression.
extractSignalsRImpl :: MonadElaborate m => RAST.RExpr -> m [MemIndex]
extractSignalsRImpl (RAST.RExpr _ _ desc) = case desc of
    RAST.RName n -> extractSignalsFromName n
    RAST.RBinary _ l r -> (++) <$> extractSignalsR l <*> extractSignalsR r
    RAST.RUnary _ e -> extractSignalsR e
    RAST.RCond parts ->
        concat
            <$> mapM
                ( \(RAST.RCondExprPart v mc) ->
                    (++) <$> extractSignalsR v <*> maybe (pure []) extractSignalsR mc
                )
                parts
    RAST.RAggregate elems ->
        concat <$> mapM (\(RAST.RElemAssoc _ e) -> extractSignalsR e) elems
    RAST.RFuncCall _ gargs args ->
        concat <$> mapM (\(RAST.RAssocElem _ e) -> extractSignalsR e) (gargs ++ args)
    _ -> return []

-- | Convert a memory index of one type to another type, emitting appropriate cast/conversion IR.
convertExprType :: MonadElaborate m => MemIndex -> ST.VType -> ST.VType -> m MemIndex
convertExprType srcIdx srcType targetType = do
    srcDeref <- derefTypeM srcType
    targetDeref <- derefTypeM targetType
    go srcDeref targetDeref
    where
        emitCast kind = do
            destIdx <- allocMem
            emit (Cast kind srcIdx destIdx)
            return destIdx

        go srcDeref targetDeref
            | srcDeref == targetDeref = return srcIdx
        go (ST.VRecord srcFields _) (ST.VRecord targetFields _)
            | length srcFields /= length targetFields =
                throwError
                    "Record type conversion error: record types do not have the same number of elements"
            | otherwise = do
                let targetSlots = typeSlotCount (ST.VRecord targetFields Nothing)
                destIdx <- allocMemN targetSlots
                forM_ (zip srcFields targetFields) $
                    \((srcFieldName, srcFieldType), (targetFieldName, targetFieldType)) -> do
                        let mSrcOff = recordFieldOffset srcFields srcFieldName
                            mTgtOff = recordFieldOffset targetFields targetFieldName
                        case (mSrcOff, mTgtOff) of
                            (Just (srcOff, _), Just (targetOff, _)) -> do
                                let srcFieldBase = slotOffset srcIdx srcOff
                                    targetFieldBase = slotOffset destIdx targetOff
                                fieldDestIdx <-
                                    convertExprType srcFieldBase srcFieldType targetFieldType
                                let fSlots = typeSlotCount targetFieldType
                                if fSlots == 1
                                    then emit (Move fieldDestIdx targetFieldBase)
                                    else forM_ [0 .. fSlots - 1] $ \i ->
                                        emit
                                            ( Move
                                                (slotOffset fieldDestIdx i)
                                                (slotOffset targetFieldBase i)
                                            )
                            _ -> throwError "Record field offset calculation failed"
                return destIdx
        go (ST.VInteger _ _) (ST.VReal _ _) = emitCast CastToReal
        go (ST.VReal _ _) (ST.VInteger _ _) = emitCast CastToInt
        go (ST.VPhysical _ _ _ _) (ST.VInteger _ _) = emitCast CastToInt
        go (ST.VInteger _ _) (ST.VPhysical _ _ _ _) = emitCast CastToTime
        go (ST.VReal _ _) (ST.VPhysical _ _ _ _) = emitCast CastToTime
        go (ST.VPhysical _ _ _ _) (ST.VReal _ _) = emitCast CastToReal
        go (ST.VEnum _ _) (ST.VInteger _ _) = do
            destIdx <- allocMem
            emit (EnumToInt srcIdx destIdx)
            return destIdx
        go (ST.VInteger _ _) (ST.VEnum _ _) = do
            destIdx <- allocMem
            emit (IntToEnum srcIdx destIdx)
            return destIdx
        go _ _ = return srcIdx
