{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Expr
-- Description : Combinator-style expression type inference and type checking
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements type inference and type checking combinators for VHDL-AMS
-- expressions during semantic analysis.
module Zeno.Semantic.Expr
    ( -- * Main Expression Typing Entry Points
      inferExpr
    , checkType
    , checkCondition
    , hasConditionOperator
    , walkWaveformElement
    , checkMap
    , checkNoPositionalAfterNamed

      -- * Expression Inference Combinators
    , inferLiteral
    , inferNameExpr
    , inferQualExpr
    , inferAggregateExpr
    , inferCallExpr
    , inferBinaryExpr
    , inferUnaryExpr
    , inferAllocExpr
    , inferSubtypeAllocExpr
    , inferCondExpr
    )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when, zipWithM_)
import Control.Monad.State (get, gets)
import Data.Foldable (forM_, traverse_)
import Data.List (find, nub, sortOn)
import qualified Data.Map as Map
import Data.Maybe (isNothing, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM)

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp (..)
    , Choice (..)
    , CondExprPart (..)
    , DiscreteRange (..)
    , ElementAssociation (..)
    , EnumLiteral (..)
    , Expr (..)
    , Ident
    , Literal (..)
    , Name (..)
    , SubtypeInd (..)
    , UnaryOp (..)
    , WaveformElement (..)
    , stripExprAnnot
    )
import Zeno.Frontend.Pretty (prettyStr)
import Zeno.Semantic.BitStrings (expandBitString)
import Zeno.Semantic.Decl (findFormalIdx, resolveSubtype)
import Zeno.Semantic.Env (Analyzer, recordExprResolution, throwError)
import Zeno.Semantic.NameResolve
    ( nameToHeadIdent
    , nameToIdent
    , resolveName
    , resolveNameAndTypeWith
    , stripNameAnnot
    )
import Zeno.Semantic.Overload
    ( moreSpecificType
    , opToIdent
    , resolveOverloadBest
    , resolveOverloadByTypes
    , unOpToIdent
    )
import Zeno.Semantic.RAST
    ( RCondExprPart (..)
    , RElementAssociation (..)
    , RExpr (..)
    , RExprDesc (..)
    , assocElemToRAssocElem
    )
import Zeno.Semantic.SymbolTable (SymbolTable (..), lookupSymbol)
import Zeno.Semantic.TypeCompatibility (isCompatible, typeConversionCost)
import Zeno.Semantic.Types
    ( FormalSpec
    , ResolvedBinding (..)
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VRange (..)
    , VType (..)
    , exprToRExpr
    , extractLitFloat
    , extractLitInt
    , extractRLitFloat
    , extractRLitInt
    , extractRangeBounds
    , isSubprogSymbol
    , untypedRExpr
    )

-- | Infer literal expression type.
inferLiteral :: Literal -> RExpr
inferLiteral lit = RExpr (litType lit) BindNone (RLit lit)
    where
        litType (LInt _ _) = VInteger Nothing Nothing
        litType (LFloat _ _) = VReal Nothing Nothing
        litType (LChar c) = VEnum [ELChar c] Nothing
        litType (LString s) = VString (Just (VRangeTo one high)) Nothing
            where
                one = untypedRExpr (RLit (LInt 1 Nothing))
                high = untypedRExpr (RLit (LInt (fromIntegral (T.length s)) Nothing))
        litType (LPhysical _ _) = VPhysical Nothing "" [] Nothing
        litType _ = VUndefined

-- | Infer name expression type.
inferNameExpr :: Name -> Analyzer RExpr
inferNameExpr n = do
    re <-
        resolveNameAndTypeWith
            resolveSubtype
            inferExpr
            (resolveOverloadBest (resolveName resolveSubtype) checkType)
            n
    case stripNameAnnot n of
        NSimple ident -> do
            syms <- lookupSymbol ident <$> get
            when (not (null syms) && all (\s -> symKind s == SKType) syms)
                $ throwError
                $ "Type name '" ++ T.unpack ident ++ "' cannot be used as an expression"
        _ -> pure ()
    pure re

-- | Infer qualified expression type.
inferQualExpr :: Name -> Expr -> Analyzer RExpr
inferQualExpr name expr = do
    syms <- resolveName resolveSubtype name
    case [s | s <- syms, symKind s == SKType] of
        (s : _) -> do
            _ <- checkType (symType s) expr
            resMap <- gets stResolutions
            let re = exprToRExpr resMap expr
            pure (RExpr (symType s) (BindSymbol s) (RQual name re))
        [] -> throwError $ "Qualified expression prefix must be a declared type: " ++ show name

-- | Infer aggregate expression type.
inferAggregateExpr :: [ElementAssociation] -> Analyzer RExpr
inferAggregateExpr agg = do
    validateAggregateOthers agg
    raggs <- mapM (\(ElemAssoc mcs e) -> RElemAssoc mcs <$> inferExpr e) agg
    pure (RExpr VUndefined BindNone (RAggregate raggs))

-- | Validate positional/named argument order in subprogram calls.
checkNoPositionalAfterNamed :: [AssocElem] -> Analyzer ()
checkNoPositionalAfterNamed args =
    let (_, rest) = span (\(AssocElem f _) -> isNothing f) args
     in when (any (\(AssocElem f _) -> isNothing f) rest) $
            throwError "Positional argument cannot follow named argument in subprogram call"

-- | Infer function call expression type.
inferCallExpr :: Name -> [AssocElem] -> Analyzer RExpr
inferCallExpr name args = do
    checkNoPositionalAfterNamed args
    res <- resolveOverloadBest (resolveName resolveSubtype) checkType Nothing name args
    let rargs = map (assocElemToRAssocElem Map.empty) args
    case res of
        Right m
            | SKSubprogram _ _ (Just ret) <- symKind m ->
                pure $ RExpr ret (BindSymbol m) (RFuncCall name [] rargs)
        Left err -> do
            syms <- resolveName resolveSubtype name
            if null syms
                then throwError $ "Undeclared function: " ++ show name
                else
                    if all isSubprogSymbol syms
                        then throwError err
                        else pure $ RExpr VUndefined BindNone (RFuncCall name [] rargs)
        _ -> pure $ RExpr VUndefined BindNone (RFuncCall name [] rargs)

-- | Refine an ambiguous operand in a binary expression using the peer's type.
refineRelOperand :: VType -> Expr -> RExpr -> Analyzer RExpr
refineRelOperand VUndefined _ re = pure re
refineRelOperand peerTy targetE re = case stripExprAnnot targetE of
    EName name -> do
        syms <- resolveName resolveSubtype name
        st <- get
        let candType s = case symKind s of
                SKSubprogram _ ps (Just r) | all (\(_, _, hd) -> hd) ps -> r
                _ -> symType s
            hasMatch =
                length syms > 1
                    && any (isCompatible (stSubtypes st) peerTy . candType) syms
        if hasMatch
            then do
                ty' <- checkType peerTy targetE
                pure (RExpr ty' (rExprBinding re) (rExprDesc re))
            else pure re
    _ -> pure re

-- | Infer binary operation expression type.
inferBinaryExpr :: BinaryOp -> Expr -> Expr -> Analyzer RExpr
inferBinaryExpr op e1 e2 = do
    re1Raw <- inferExpr e1
    re2Raw <- inferExpr e2
    let isRelOp =
            op
                `elem` [ EqOp
                       , Neq
                       , Lt
                       , Le
                       , Gt
                       , Ge
                       , MatchEq
                       , MatchNeq
                       , MatchLt
                       , MatchLe
                       , MatchGt
                       , MatchGe
                       ]
    (re1, re2) <-
        if isRelOp
            then do
                r2 <- refineRelOperand (rExprType re1Raw) e2 re2Raw
                r1 <- refineRelOperand (rExprType r2) e1 re1Raw
                pure (r1, r2)
            else pure (re1Raw, re2Raw)
    let opIdent = opToIdent op
        t1 = rExprType re1
        t2 = rExprType re2
        isNullLit e = stripExprAnnot e == ELit LNull
    when
        ( (isNullLit e1 || isNullLit e2)
            && op `elem` [Add, Sub, Mul, Div, Mod, Rem, Pow, Sll, Srl, Sla, Sra, Rol, Ror]
        )
        $ throwError "Null literal cannot be used with arithmetic or shift operators"
    res0 <- resolveOverloadByTypes (resolveName resolveSubtype) Nothing (NSimple opIdent) [t1, t2]
    (re1Final, re2Final, res) <- case res0 of
        Right _ -> pure (re1, re2, res0)
        Left _
            | not isRelOp && op /= Concat -> do
                r2' <- refineRelOperand t1 e2 re2
                r1' <- refineRelOperand (rExprType r2') e1 re1
                let t1' = rExprType r1'
                    t2' = rExprType r2'
                if (t1', t2') /= (t1, t2)
                    then do
                        res' <-
                            resolveOverloadByTypes
                                (resolveName resolveSubtype)
                                Nothing
                                (NSimple opIdent)
                                [t1', t2']
                        pure (r1', r2', res')
                    else pure (re1, re2, res0)
            | otherwise -> pure (re1, re2, res0)
    let tf1 = rExprType re1Final
        tf2 = rExprType re2Final
    case res of
        Right m
            | SKSubprogram _ _ (Just ret) <- symKind m ->
                pure (RExpr ret (BindSymbol m) (RBinary op re1Final re2Final))
        _
            | op
                `elem` [ EqOp
                       , Neq
                       , Lt
                       , Le
                       , Gt
                       , Ge
                       , MatchEq
                       , MatchNeq
                       , MatchLt
                       , MatchLe
                       , MatchGt
                       , MatchGe
                       ] -> do
                st <- get
                let isMatchOp = op `elem` [MatchEq, MatchNeq, MatchLt, MatchLe, MatchGt, MatchGe]
                when (tf1 /= VUndefined && tf2 /= VUndefined) $ do
                    let charLitEnumNames expr = case stripExprAnnot expr of
                            ELit (LChar ch) ->
                                let key = T.pack ['\'', ch, '\'']
                                 in nub
                                        [ nm
                                        | s <- lookupSymbol key st
                                        , symKind s == SKEnumLiteral
                                        , VEnum _ nm <- [symType s]
                                        ]
                            _ -> []
                        commonCharEnums
                            | not isMatchOp && isCharLitExpr e1 && isCharLitExpr e2 =
                                [nm | nm <- charLitEnumNames e1, nm `elem` charLitEnumNames e2]
                            | otherwise = []
                    when (length commonCharEnums > 1)
                        $ throwError
                        $ "Ambiguous character literal comparison"
                    when (isMatchOp && (isNumericType t1 || isNumericType t2))
                        $ throwError
                        $ "Matching relational operator "
                            ++ show op
                            ++ " is not defined for numeric operands"
                    let compat =
                            isCompatible (stSubtypes st) t1 t2
                                || isCompatible (stSubtypes st) t2 t1
                                || ( not isMatchOp
                                        && isCharLitTy t1
                                        && isCharLitTy t2
                                        && not (null commonCharEnums)
                                   )
                                || ( isMatchOp
                                        && isCharLitTy t1
                                        && isCharLitTy t2
                                        && hasLogicOperand t1
                                        && hasLogicOperand t2
                                   )
                    unless compat
                        $ throwError
                        $ "Type mismatch in relational operator "
                            ++ show op
                            ++ ": "
                            ++ prettyStr t1
                            ++ " and "
                            ++ prettyStr t2
                let boolTy = VEnum [ELId "false", ELId "true"] (Just "boolean")
                    resTy
                        | isMatchOp = matchRelResultType st t1 t2 boolTy
                        | otherwise = boolTy
                pure (RExpr resTy BindNone (RBinary op re1 re2))
            | t1 /= VUndefined && t2 /= VUndefined -> do
                st <- get
                let subs = stSubtypes st
                when (op `elem` [And, Or, Nand, Nor, Xor, Xnor]) $ do
                    when (isNumericType t1 || isNumericType t2)
                        $ throwError
                        $ "Logical operator " ++ show op ++ " is not defined for numeric operands"
                    let isArrScalarCompat (VArray _ el _) sc =
                            isCompatible subs el sc || isCompatible subs sc el
                        isArrScalarCompat _ _ = False
                    unless
                        ( isCompatible subs t1 t2
                            || isCompatible subs t2 t1
                            || isArrScalarCompat t1 t2
                            || isArrScalarCompat t2 t1
                            || ( isCharLitTy t1
                                    && isCharLitTy t2
                                    && hasLogicOperand t1
                                    && hasLogicOperand t2
                               )
                        )
                        $ throwError
                        $ "Type mismatch in logical operator "
                            ++ show op
                            ++ ": "
                            ++ prettyStr t1
                            ++ " and "
                            ++ prettyStr t2
                when (op `elem` [Add, Sub, Div] && isDisallowedArith t1 t2)
                    $ throwError
                    $ "Arithmetic operator " ++ show op ++ " is not defined for operand types"
                when (op == Mul) $ do
                    when (isPhysTy t1 && isPhysTy t2) $
                        throwError "Multiplication of two physical types is not allowed"
                    when (isDisallowedArith t1 t2) $
                        throwError "Arithmetic operator Mul is not defined for operand types"
                when (op == Pow && not (isIntLike t2)) $
                    throwError "Exponent of '**' operator must be an integer"
                when
                    ( op `elem` [Mod, Rem]
                        && not ((isIntLike t1 && isIntLike t2) || (isPhysTy t1 && isPhysTy t2))
                    )
                    $ throwError
                    $ "Operator " ++ show op ++ " requires integer or physical operands"
                when
                    ( op `elem` [Sll, Srl, Sla, Sra, Rol, Ror]
                        && (not (isArrOrStr t1) || not (isIntLike t2))
                    )
                    $ throwError
                    $ "Shift operator "
                        ++ show op
                        ++ " requires a 1-D array and an integer shift count"
                when (op == Concat && isConcatIncompatible subs t1 t2) $
                    throwError "Incompatible types for '&' concatenation operator"
                let resTy
                        | op == Concat = case (t1, t2) of
                            (VArray{}, _) -> t1
                            (_, VArray{}) -> t2
                            (VString{}, VString{}) -> VString Nothing Nothing
                            (VString{}, VEnum{}) -> VString Nothing Nothing
                            (VEnum{}, VString{}) -> VString Nothing Nothing
                            _ -> VUndefined
                        | op `elem` [And, Or, Nand, Nor, Xor, Xnor] = case (t1, t2) of
                            (VArray{}, _) -> t1
                            (_, VArray{}) -> t2
                            _ -> if isCharLitTy t1 then t2 else t1
                        | op `elem` [Mod, Rem] && isPhysTy t1 && isPhysTy t2 = t1
                        | otherwise = VUndefined
                pure (RExpr resTy BindNone (RBinary op re1 re2))
            | otherwise -> pure (RExpr VUndefined BindNone (RBinary op re1 re2))
    where
        isNumericType (VInteger{}) = True
        isNumericType (VReal{}) = True
        isNumericType (VPhysical{}) = True
        isNumericType _ = False
        isPhysTy (VPhysical{}) = True
        isPhysTy _ = False
        isIntLike (VInteger{}) = True
        isIntLike _ = False
        isArrOrStr (VArray{}) = True
        isArrOrStr (VString{}) = True
        isArrOrStr _ = False
        isNonArith (VEnum{}) = True
        isNonArith (VString{}) = True
        isNonArith (VArray{}) = True
        isNonArith (VRecord{}) = True
        isNonArith (VAccess{}) = True
        isNonArith (VFile{}) = True
        isNonArith _ = False
        isCharLitExpr e = case stripExprAnnot e of
            ELit (LChar _) -> True
            _ -> False
        isDisallowedArith a b =
            isNonArith a
                || isNonArith b
                || (isNumericType a && not (isNumericType b))
                || (isNumericType b && not (isNumericType a))
        isCharLitTy (VEnum [_] Nothing) = True
        isCharLitTy _ = False
        isConcatIncompatible subs a b = case (a, b) of
            (VArray _ e1 _, VArray _ e2 _) ->
                not (isCompatible subs e1 e2 || isCompatible subs e2 e1)
            (VArray _ e1 _, VString{}) -> not (isCharLitOrEnum e1)
            (VString{}, VArray _ e2 _) -> not (isCharLitOrEnum e2)
            (VArray _ elemTy _, other)
                | not (isArrOrStr other) ->
                    not (isCompatible subs elemTy other || isCompatible subs other elemTy)
            (other, VArray _ elemTy _)
                | not (isArrOrStr other) ->
                    not (isCompatible subs elemTy other || isCompatible subs other elemTy)
            (VString{}, other)
                | isNumericType other -> True
            (other, VString{})
                | isNumericType other -> True
            (x, y)
                | isNumericType x || isNumericType y -> True
            _ -> False
            where
                isCharLitOrEnum (VEnum{}) = True
                isCharLitOrEnum _ = False
        isLogicCharLit (ELChar c) = c `elem` ("UX01ZWLH-" :: String)
        isLogicCharLit _ = False
        hasLogicOperand (VEnum lits _) = not (null lits) && all isLogicCharLit lits
        hasLogicOperand (VArray _ (VEnum lits _) _) = not (null lits) && all isLogicCharLit lits
        hasLogicOperand _ = False
        isExplicitBit (VEnum _ (Just n)) = T.toLower n == "bit"
        isExplicitBit (VArray _ (VEnum _ (Just n)) _) = T.toLower n == "bit"
        isExplicitBit _ = False
        matchRelResultType st ta tb fallbackTy
            | isArrayVal ta || isArrayVal tb = VUndefined
            | (isExplicitBit ta || isExplicitBit tb)
            , not (hasNonBitLogic ta || hasNonBitLogic tb) =
                lookupOr "bit" fallbackTy st
            | hasLogicOperand ta || hasLogicOperand tb =
                lookupOr "std_ulogic" (lookupOr "bit" fallbackTy st) st
            | otherwise = fallbackTy
        isArrayVal (VArray{}) = True
        isArrayVal _ = False
        hasNonBitLogic (VEnum lits _) = any (`elem` map ELChar ("UXZWLH-" :: String)) lits
        hasNonBitLogic (VArray _ (VEnum lits _) _) =
            any (`elem` map ELChar ("UXZWLH-" :: String)) lits
        hasNonBitLogic _ = False
        lookupOr nm fb st = case lookupSymbol nm st of
            (s : _) -> symType s
            [] -> fb

-- | Infer unary operation expression type.
inferUnaryExpr :: UnaryOp -> Expr -> Analyzer RExpr
inferUnaryExpr op e1 = do
    re1 <- inferExpr e1
    let opIdent = unOpToIdent op
        t1 = rExprType re1
        isReduction = op `elem` [UAnd, UOr, UNand, UNor, UXor, UXnor]
        fallbackTy
            | op == UCondition = VEnum [ELId "false", ELId "true"] (Just "boolean")
            | isReduction, VArray _ elemTy _ <- t1 = elemTy
            | otherwise = VUndefined
    res <- resolveOverloadByTypes (resolveName resolveSubtype) Nothing (NSimple opIdent) [t1]
    case res of
        Right m
            | SKSubprogram _ _ (Just ret) <- symKind m ->
                pure $ RExpr ret (BindSymbol m) (RUnary op re1)
        _ -> do
            when (t1 /= VUndefined) $ do
                when (isReduction && not (isArrayType t1)) $
                    throwError "Unary reduction operator requires a 1-D array operand"
                when (op `elem` [UPlus, UMinus] && not (isNumTy t1)) $
                    throwError "Unary sign operator requires a numeric operand"
                when (op == UCondition && (isNumTy t1 || isCompositeCondInvalid t1)) $
                    throwError "Condition operator '??' cannot be applied to this type"
                when (op == Not && isNumTy t1) $
                    throwError "Operator 'not' is not defined for numeric type"
                when (op == Abs && not (isNumTy t1)) $
                    throwError "Operator 'abs' requires a numeric operand"
            pure $ RExpr fallbackTy BindNone (RUnary op re1)
    where
        isCompositeCondInvalid (VRecord{}) = True
        isCompositeCondInvalid (VArray _ elemTy _) = not (hasConditionOperator elemTy)
        isCompositeCondInvalid (VString{}) = True
        isCompositeCondInvalid _ = False
        isArrayType (VArray{}) = True
        isArrayType (VString{}) = True
        isArrayType _ = False
        isNumTy (VInteger{}) = True
        isNumTy (VReal{}) = True
        isNumTy (VPhysical{}) = True
        isNumTy _ = False

-- | Infer dynamic allocator expression type.
inferAllocExpr :: Expr -> Analyzer RExpr
inferAllocExpr expr = do
    re@(RExpr t _ _) <- inferExpr expr
    pure (RExpr (VAccess t Nothing) BindNone (RAlloc re))

-- | Infer subtype allocator expression type.
inferSubtypeAllocExpr :: SubtypeInd -> Analyzer RExpr
inferSubtypeAllocExpr subtype = do
    ty <- resolveSubtype subtype
    pure (RExpr (VAccess ty Nothing) BindNone (RSubtypeAlloc subtype))

-- | Infer conditional expression type.
inferCondExpr :: [CondExprPart] -> Analyzer RExpr
inferCondExpr parts = do
    rparts <-
        mapM
            ( \(CondExprPart val mcond) -> do
                traverse_ checkCondition mcond
                RCondExprPart <$> inferExpr val <*> mapM inferExpr mcond
            )
            parts
    st <- get
    let subs = stSubtypes st
        branchTys = [ty | RCondExprPart (RExpr ty _ _) _ <- rparts, ty /= VUndefined]
        isCharLit (VEnum [_] Nothing) = True
        isCharLit _ = False
    case branchTys of
        (t0 : rest) ->
            forM_ rest $ \ti ->
                unless
                    ( isCompatible subs t0 ti
                        || isCompatible subs ti t0
                        || (isCharLit t0 && isCharLit ti)
                    )
                    $ throwError
                    $ "Incompatible branch types in conditional expression: "
                        ++ prettyStr t0
                        ++ " and "
                        ++ prettyStr ti
        [] -> pure ()
    let t = case rparts of
            (RCondExprPart (RExpr ty _ _) _ : _) -> ty
            [] -> VUndefined
    pure (RExpr t BindNone (RCond rparts))

-- | Infer literal expression type with validation.
inferLiteralM :: Literal -> Analyzer RExpr
inferLiteralM lit@(LPhysical _ name) = do
    syms <- lookupSymbol unitIdent <$> get
    case filter isPhysUnit syms of
        (s : _) -> pure (RExpr (symType s) BindNone (RLit lit))
        []
            | T.toLower unitIdent `elem` stdTimeUnits ->
                pure
                    ( RExpr
                        (VPhysical Nothing "fs" [(u, 1) | u <- drop 1 stdTimeUnits] (Just "time"))
                        BindNone
                        (RLit lit)
                    )
            | otherwise -> throwError $ "Undefined physical unit: " ++ T.unpack unitIdent
    where
        unitIdent = nameToHeadIdent name
        stdTimeUnits = ["fs", "ps", "ns", "us", "ms", "sec", "min", "hr"]
        isPhysUnit s = case symType s of
            VPhysical{} -> True
            _ -> False
inferLiteralM lit@(LInt val _)
    | val < -9223372036854775808 || val > 9223372036854775807 =
        throwError $ "Integer literal " ++ show val ++ " overflows 64-bit signed integer range"
    | otherwise = pure (inferLiteral lit)
inferLiteralM lit = pure (inferLiteral lit)

-- | Main expression type inference entry point.
inferExpr :: Expr -> Analyzer RExpr
inferExpr (EAnnotated id' inner) = do
    re@(RExpr ty binding _) <- inferExpr inner
    recordExprResolution id' ty binding
    pure re
inferExpr (ELit lit) = inferLiteralM lit
inferExpr (EName name) = inferNameExpr name
inferExpr (EQual name expr) = inferQualExpr name expr
inferExpr (EAggregate agg) = inferAggregateExpr agg
inferExpr (EFuncCall name _ args) = inferCallExpr name args
inferExpr (EBinary op e1 e2) = inferBinaryExpr op e1 e2
inferExpr (EUnary UMinus inner)
    | ELit (LInt 9223372036854775808 raw) <- stripExprAnnot inner =
        pure $
            RExpr
                (VInteger Nothing Nothing)
                BindNone
                ( RUnary
                    UMinus
                    ( RExpr
                        (VInteger Nothing Nothing)
                        BindNone
                        (RLit (LInt 9223372036854775808 raw))
                    )
                )
inferExpr (EUnary op e1) = inferUnaryExpr op e1
inferExpr (EAlloc expr) = inferAllocExpr expr
inferExpr (ESubtypeAlloc subtype) = inferSubtypeAllocExpr subtype
inferExpr (ECond parts) = inferCondExpr parts
inferExpr _ = pure (RExpr VUndefined BindNone (RLit LNull))

-- | Check if an expression is a valid boolean condition.
checkCondition :: Expr -> Analyzer ()
checkCondition cond = do
    RExpr actual _ _ <- inferExpr cond
    st <- get
    let isBool = isCompatible (stSubtypes st) (VEnum [ELId "false", ELId "true"] Nothing) actual
    unless (isBool || hasConditionOperator actual)
        $ throwError
        $ "Type mismatch: expected boolean or type with "
            ++ "condition operator, got "
            ++ prettyStr actual

-- | Check if a VType has implicit condition operator capability.
hasConditionOperator :: VType -> Bool
hasConditionOperator (VEnum els _) =
    ELChar '1' `elem` els || ELId "1" `elem` els
hasConditionOperator _ = False

-- | Resolve an overloaded non-subprogram symbol (e.g., enumeration literal)
-- using the expected type context.
resolveOverloadedNonSubprog :: VType -> Name -> Analyzer (Maybe (SymbolInfo, VType))
resolveOverloadedNonSubprog expected name = do
    syms <- resolveName resolveSubtype name
    st <- get
    let subtypes = stSubtypes st
        candidates =
            [ s
            | s <- syms
            , not (isSubprogSymbol s)
            , isCompatible subtypes expected (symType s)
            ]
    pure $ case sortOn (typeConversionCost subtypes expected . symType) candidates of
        (best : _) -> Just (best, symType best)
        [] -> Nothing

-- | Record semantic resolutions on all nested @NAnnotated@ wrappers of a 'Name'.
recordNameAnnotResolutions :: Name -> VType -> ResolvedBinding -> Analyzer ()
recordNameAnnotResolutions (NAnnotated idNum inner) ty binding = do
    recordExprResolution idNum ty binding
    recordNameAnnotResolutions inner ty binding
recordNameAnnotResolutions _ _ _ = pure ()

-- | Check if an expression matches the expected type.
checkType :: VType -> Expr -> Analyzer VType
checkType expected (EAnnotated id' inner) = resolveAnnotated id' inner
    where
        resolveAnnotated idNum (EFuncCall name _ args) = do
            checkNoPositionalAfterNamed args
            resolveSubprogCall idNum name name args inner
        resolveAnnotated idNum (EName name) =
            resolveAnnotatedName idNum name (stripNameAnnot name)
        resolveAnnotated idNum innerVal = do
            actual <- checkType expected innerVal
            let specTy = moreSpecificType expected actual
            recordExprResolution idNum specTy BindNone
            pure actual
        resolveAnnotatedName idNum origName (NIndexed name' args) =
            resolveSubprogCall idNum origName name' (map (AssocElem Nothing) args) inner
        resolveAnnotatedName idNum origName n@(NSimple _) =
            resolveSubprogCall idNum origName n [] inner
        resolveAnnotatedName idNum origName n@(NSelected _ _) =
            resolveSubprogCall idNum origName n [] inner
        resolveAnnotatedName idNum _ _ = fallback idNum inner
        fallback idNum innerVal = do
            RExpr actual _ _ <- inferExpr innerVal
            let specTy = moreSpecificType expected actual
            st <- get
            if isCompatible (stSubtypes st) expected actual
                then recordExprResolution idNum specTy BindNone >> pure actual
                else
                    throwError $
                        "Type mismatch: expected "
                            ++ prettyStr expected
                            ++ ", got "
                            ++ prettyStr actual
        resolveSubprogCall idNum origName name args innerVal = do
            res <-
                resolveOverloadBest (resolveName resolveSubtype) checkType (Just expected) name args
            case res of
                Right m -> do
                    let rt = case symKind m of
                            SKSubprogram _ _ (Just r) -> r
                            _ -> expected
                        specTy = moreSpecificType expected rt
                    recordExprResolution idNum specTy (BindSymbol m) >> pure rt
                Left err
                    | null args -> do
                        mLit <- resolveOverloadedNonSubprog expected name
                        case mLit of
                            Just (sym, lt) -> do
                                let specTy = moreSpecificType expected lt
                                recordExprResolution idNum specTy (BindSymbol sym)
                                recordNameAnnotResolutions origName specTy (BindSymbol sym)
                                pure lt
                            Nothing -> fallbackOrCallErr err
                    | otherwise -> fallbackOrCallErr err
            where
                fallbackOrCallErr err = case stripExprAnnot innerVal of
                    EFuncCall{} -> do
                        syms <- resolveName resolveSubtype name
                        if null syms
                            then throwError $ "Undeclared function: " ++ show name
                            else
                                if all isSubprogSymbol syms
                                    then throwError err
                                    else fallback idNum innerVal
                    _ -> fallback idNum innerVal
checkType (VRecord fields _) (EAggregate elems) = do
    validateAggregateOthers elems
    checkRecordAggregate fields elems
    pure (VRecord fields Nothing)
checkType vt@(VArray indices elemTy _) (EAggregate elems) = do
    validateAggregateOthers elems
    let mFirstBounds = case indices of
            (VIndexDiscrete vr : _) -> extractRangeBounds vr
            _ -> Nothing
    checkNamedArrayChoices mFirstBounds elems
    when (not (null elems) && not (any isNamed elems) && not hasOthers) $
        case indices of
            [VIndexDiscrete vr]
                | Just (low, high) <- extractRangeBounds vr -> do
                    let expectedLen = high - low + 1
                        actualLen = fromIntegral (length elems)
                    when (actualLen /= expectedLen)
                        $ throwError
                        $ "Array aggregate length mismatch: expected "
                            ++ show expectedLen
                            ++ ", got "
                            ++ show actualLen
            _ -> pure ()
    forM_ elems $ \(ElemAssoc mChoices expr) ->
        case extractLitInt expr of
            Just v | (v == 0 || v == 1) && isLogicEnum subElemTy -> pure ()
            _ -> case mChoices of
                Just cs
                    | any isRangeChoice cs
                    , length indices == 1 -> do
                        RExpr actual _ _ <- inferExpr expr
                        st <- get
                        let sliceTy = VArray [VIndexUnconstrained] subElemTy Nothing
                        if actual /= VUndefined && isCompatible (stSubtypes st) sliceTy actual
                            then void (checkType sliceTy expr)
                            else void (checkType subElemTy expr)
                _ -> void (checkType subElemTy expr)
    pure vt
    where
        isNamed (ElemAssoc (Just _) _) = True
        isNamed _ = False
        isRangeChoice (ChoiceDiscrete _) = True
        isRangeChoice _ = False
        hasOthers =
            any (\case ElemAssoc (Just choices) _ -> ChoiceOthers `elem` choices; _ -> False) elems
        isLogicEnum (VEnum _ (Just n)) = T.toLower n `elem` ["std_logic", "std_ulogic"]
        isLogicEnum _ = False
        subElemTy = case indices of
            (_ : rest@(_ : _)) -> VArray rest elemTy Nothing
            _ -> elemTy
        checkNamedArrayChoices mBounds = goChoices Set.empty
            where
                goChoices _ [] = pure ()
                goChoices seen (ElemAssoc (Just cs) _ : rest) = do
                    seen' <- foldMCheck seen cs
                    goChoices seen' rest
                goChoices seen (_ : rest) = goChoices seen rest
                foldMCheck s [] = pure s
                foldMCheck s (ChoiceExpr e : cs)
                    | Just idx <- extractLitInt e = do
                        forM_ mBounds $ \(lo, hi) ->
                            when (idx < lo || idx > hi)
                                $ throwError
                                $ "Array aggregate index "
                                    ++ show idx
                                    ++ " is outside bounds "
                                    ++ show lo
                                    ++ " to "
                                    ++ show hi
                        when (Set.member idx s)
                            $ throwError
                            $ "Duplicate index " ++ show idx ++ " in array aggregate"
                        foldMCheck (Set.insert idx s) cs
                foldMCheck s (_ : cs) = foldMCheck s cs
checkType vt@(VInteger (Just vr) typeId) expr
    | Just val <- extractLitInt expr = do
        checkIntRange typeId vr val
        pure vt
checkType vt@(VPhysical (Just vr) primary _ _) expr = do
    case expr of
        ELit (LPhysical val unitName) -> do
            let uIdent = nameToIdent unitName
            when (T.toLower uIdent == T.toLower primary) $
                checkPhysRange vr val
            fallback' vt expr
        _ -> fallback' vt expr
checkType expected@(VEnum lits _) (ELit (LChar ch))
    | null lits = pure (VEnum [ELChar ch] Nothing)
    | ELChar ch `elem` lits = pure expected
    | otherwise =
        throwError $
            "Character literal '" ++ [ch] ++ "' is not a valid literal of enumeration type"
checkType expected (ELit (LBitString mLen mSign raw)) = case expected of
    VInteger{} ->
        throwError "Bit string literal cannot be assigned to integer type"
    VReal{} ->
        throwError "Bit string literal cannot be assigned to real type"
    VPhysical{} ->
        throwError "Bit string literal cannot be assigned to physical type"
    VEnum{} ->
        throwError "Bit string literal cannot be assigned to scalar enumeration type"
    VArray indices elemTy _ -> do
        let bits = expandBitString mLen mSign raw
        case indices of
            [VIndexDiscrete vr]
                | Just (low, high) <- extractRangeBounds vr -> do
                    let expLen = fromIntegral (max 0 (high - low + 1)) :: Int
                    when (length bits /= expLen)
                        $ throwError
                        $ "Bit string literal length mismatch: expected "
                            ++ show expLen
                            ++ ", got "
                            ++ show (length bits)
            _ -> pure ()
        case elemTy of
            VEnum lits _
                | not (null lits) ->
                    forM_ bits $ \ch ->
                        unless (ELChar ch `elem` lits)
                            $ throwError
                            $ "Invalid character '"
                                ++ [ch]
                                ++ "' in bit string literal for element type"
            _ -> pure ()
        pure expected
    _ -> fallback' expected (ELit (LBitString mLen mSign raw))
checkType expected@(VString (Just vr) _) (ELit (LString s)) = do
    case extractRangeBounds vr of
        Just (low, high) -> do
            let expLen = fromIntegral (max 0 (high - low + 1)) :: Int
            when (T.length s /= expLen)
                $ throwError
                $ "String literal length mismatch: expected "
                    ++ show expLen
                    ++ ", got "
                    ++ show (T.length s)
        Nothing -> pure ()
    pure expected
checkType expected@(VArray indices (VEnum lits _) _) (ELit (LString s)) = do
    when (not (null lits)) $
        forM_ (T.unpack s) $ \ch ->
            unless (ELChar ch `elem` lits)
                $ throwError
                $ "Invalid character '" ++ [ch] ++ "' in string literal for array element type"
    case indices of
        [VIndexDiscrete vr] -> case extractRangeBounds vr of
            Just (low, high) -> do
                let expLen = fromIntegral (max 0 (high - low + 1)) :: Int
                when (T.length s /= expLen)
                    $ throwError
                    $ "String literal length mismatch: expected "
                        ++ show expLen
                        ++ ", got "
                        ++ show (T.length s)
            Nothing -> pure ()
        _ -> pure ()
    pure expected
checkType expected expr@(EFuncCall name _ args) = do
    checkNoPositionalAfterNamed args
    resolveSubprogCall' name args expected expr
checkType expected expr@(EName name) = case stripNameAnnot name of
    NSimple ident -> do
        syms <- lookupSymbol ident <$> get
        when (not (null syms) && all (\s -> symKind s == SKType) syms)
            $ throwError
            $ "Type name '" ++ T.unpack ident ++ "' cannot be used as an expression"
        resolveNameExpr (NSimple ident)
    stripped -> resolveNameExpr stripped
    where
        resolveNameExpr (NIndexed name' args) =
            resolveSubprogCall' name' (map (AssocElem Nothing) args) expected expr
        resolveNameExpr (NSimple _) = resolveSubprogCall' name [] expected expr
        resolveNameExpr (NSelected _ _) = resolveSubprogCall' name [] expected expr
        resolveNameExpr _ = fallback' expected expr
checkType expected expr = fallback' expected expr

checkIntRange :: Maybe Ident -> VRange -> Integer -> Analyzer ()
checkIntRange _ _ val
    | val < -9223372036854775808 || val > 9223372036854775807 =
        throwError $ "Integer literal " ++ show val ++ " overflows 64-bit signed integer range"
checkIntRange (Just "integer") vr val
    | Just (lo, hi) <- extractRangeBounds vr
    , (lo == -2147483648 || lo == -2147483647) && hi == 2147483647 =
        pure ()
    | Just (0, 2147483647) <- extractRangeBounds vr
    , val >= 0 =
        pure ()
    | Just (1, 2147483647) <- extractRangeBounds vr
    , val > 0 =
        pure ()
checkIntRange (Just "natural") _ val
    | val < 0 = throwError $ "Integer value " ++ show val ++ " is negative, outside natural range"
    | otherwise = pure ()
checkIntRange (Just "positive") _ val
    | val <= 0 = throwError $ "Integer value " ++ show val ++ " is not positive"
    | otherwise = pure ()
checkIntRange _ (VRangeTo e1 e2) val
    | Just low <- extractRLitInt e1
    , Just high <- extractRLitInt e2
    , val < low || val > high =
        throwError $
            "Integer value " ++ show val ++ " is outside range " ++ show low ++ " to " ++ show high
checkIntRange _ (VRangeDownto e1 e2) val
    | Just high <- extractRLitInt e1
    , Just low <- extractRLitInt e2
    , val < low || val > high =
        throwError $
            "Integer value "
                ++ show val
                ++ " is outside range "
                ++ show high
                ++ " downto "
                ++ show low
checkIntRange _ _ _ = pure ()

checkPhysRange :: VRange -> Double -> Analyzer ()
checkPhysRange (VRangeTo e1 e2) val
    | Just low <- getVal e1
    , Just high <- getVal e2
    , val < low || val > high =
        throwError $
            "Physical value " ++ show val ++ " is outside range " ++ show low ++ " to " ++ show high
    | otherwise = pure ()
    where
        getVal e = fromIntegral <$> extractRLitInt e <|> extractRLitFloat e
checkPhysRange (VRangeDownto e1 e2) val
    | Just high <- getVal e1
    , Just low <- getVal e2
    , val < low || val > high =
        throwError $
            "Physical value "
                ++ show val
                ++ " is outside range "
                ++ show high
                ++ " downto "
                ++ show low
    | otherwise = pure ()
    where
        getVal e = fromIntegral <$> extractRLitInt e <|> extractRLitFloat e

-- | Validate that any 'others' choice appears only as the sole choice in the final association.
validateAggregateOthers :: [ElementAssociation] -> Analyzer ()
validateAggregateOthers elems = case reverse elems of
    [] -> pure ()
    (lastElem : earlierElems) -> do
        when (any hasAnyOthers earlierElems) $
            throwError "Choice 'others' must be the last association in an aggregate"
        case lastElem of
            ElemAssoc (Just cs) _
                | ChoiceOthers `elem` cs
                , cs /= [ChoiceOthers] ->
                    throwError "Choice 'others' must appear alone in aggregate association"
            _ -> pure ()
    where
        hasAnyOthers (ElemAssoc (Just cs) _) = ChoiceOthers `elem` cs
        hasAnyOthers _ = False

-- | Type-check positional, named, and mixed record aggregates.
checkRecordAggregate :: [(Ident, VType)] -> [ElementAssociation] -> Analyzer ()
checkRecordAggregate fields elems = do
    when (any (not . isNamed) restElems) $
        throwError "Positional association cannot follow named association in record aggregate"
    when (length posElems > length fields)
        $ throwError
        $ "Record aggregate has "
            ++ show (length elems)
            ++ " elements, but record has "
            ++ show (length fields)
    zipWithM_ (\(ElemAssoc _ e) (_, fTy) -> checkType fTy e) posElems posFields
    forM_ assocFields $ \(fId, _) -> do
        let lId = T.toLower fId
        unless (any (\(n, _) -> T.toLower n == lId) fields)
            $ throwError
            $ "Field '" ++ T.unpack fId ++ "' does not exist in record type"
        when (lId `elem` posNames)
            $ throwError
            $ "Duplicate association for record field '" ++ T.unpack fId ++ "'"
    checkDuplicateNamed [] (map (T.toLower . fst) assocFields)
    unless hasOthers $
        forM_ fields $ \(fName, _) ->
            unless (T.toLower fName `elem` providedNames)
                $ throwError
                $ "Missing field '" ++ T.unpack fName ++ "' in record aggregate"
    forM_ assocFields $ \(fId, expr) ->
        case find (\(n, _) -> T.toLower n == T.toLower fId) fields of
            Just (_, fTy) -> void (checkType fTy expr)
            Nothing -> pure ()
    forM_ othersExprs $ \expr ->
        forM_ uncoveredFields $ \(_, fTy) ->
            void (checkType fTy expr)
    where
        isNamed (ElemAssoc (Just _) _) = True
        isNamed _ = False
        (posElems, restElems) = span (not . isNamed) elems
        posFields = take (length posElems) fields
        posNames = map (T.toLower . fst) posFields
        isOthers ChoiceOthers = True
        isOthers _ = False
        hasOthers = any (\case ElemAssoc (Just cs) _ -> any isOthers cs; _ -> False) elems
        othersExprs = [e | ElemAssoc (Just cs) e <- elems, any isOthers cs]
        extractChoiceField (ChoiceExpr expr) = case stripExprAnnot expr of
            EName name -> Just (nameToIdent (stripNameAnnot name))
            _ -> Nothing
        extractChoiceField (ChoiceDiscrete (DiscreteSubtype (SubtypeInd _ name Nothing))) =
            Just (nameToIdent (stripNameAnnot name))
        extractChoiceField _ = Nothing
        assocFields =
            [ (fId, e)
            | ElemAssoc (Just cs) e <- restElems
            , c <- cs
            , Just fId <- [extractChoiceField c]
            ]
        checkDuplicateNamed _ [] = pure ()
        checkDuplicateNamed seen (x : xs)
            | x `elem` seen =
                throwError $ "Duplicate named association for field '" ++ T.unpack x ++ "'"
            | otherwise = checkDuplicateNamed (x : seen) xs
        providedNames = posNames ++ map (T.toLower . fst) assocFields
        uncoveredFields = filter (\(fName, _) -> T.toLower fName `notElem` providedNames) fields

-- | Fallback type mismatch check.
fallback' :: VType -> Expr -> Analyzer VType
fallback' expected e = do
    RExpr actual _ _ <- inferExpr e
    st <- get
    if isCompatible (stSubtypes st) expected actual
        then pure actual
        else
            throwError $
                "Type mismatch: expected " ++ prettyStr expected ++ ", got " ++ prettyStr actual

-- | Resolve type checks on subprogram calls.
resolveSubprogCall' :: Name -> [AssocElem] -> VType -> Expr -> Analyzer VType
resolveSubprogCall' name args expected expr = do
    res <- resolveOverloadBest (resolveName resolveSubtype) checkType (Just expected) name args
    case res of
        Right m -> case symKind m of
            SKSubprogram _ _ (Just r) -> pure r
            _ -> pure expected
        Left err
            | null args -> do
                mLit <- resolveOverloadedNonSubprog expected name
                case mLit of
                    Just (sym, lt) -> do
                        recordNameAnnotResolutions
                            name
                            (moreSpecificType expected lt)
                            (BindSymbol sym)
                        pure lt
                    Nothing -> checkUnresolvedCall err
            | otherwise -> checkUnresolvedCall err
    where
        checkUnresolvedCall err = case stripExprAnnot expr of
            EFuncCall{} -> do
                syms <- resolveName resolveSubtype name
                if null syms
                    then throwError $ "Undeclared function: " ++ show name
                    else
                        if all isSubprogSymbol syms
                            then throwError err
                            else fallback' expected expr
            _ -> fallback' expected expr

-- | Walk waveform element and check its value and optional delay expression.
walkWaveformElement :: VType -> WaveformElement -> Analyzer VType
walkWaveformElement expected (WFElem val mDelay) = do
    forM_ mDelay $ \dExpr -> do
        RExpr dTy _ _ <- inferExpr dExpr
        case dTy of
            VPhysical{} -> pure ()
            VUndefined -> pure ()
            _ ->
                throwError $
                    "Waveform delay expression must be of physical type TIME, got " ++ prettyStr dTy
    checkType expected val
walkWaveformElement _ WFElemUnaffected = pure VUndefined

-- | Validate generic or port maps.
checkMap :: [FormalSpec] -> [AssocElem] -> Analyzer ()
checkMap formals actuals
    | length positional > length formals =
        throwError $
            "Too many positional arguments: expected "
                ++ show (length formals)
                ++ ", got "
                ++ show (length positional)
    | otherwise = do
        mNamedMap <- processNamed Map.empty named
        case mNamedMap of
            Nothing ->
                throwError "Invalid named association or formal not found"
            Just namedMap -> do
                let finalMap = Map.union namedMap posMap
                mapM_ (checkFormal finalMap) (zip [0 ..] formals)
    where
        (positional, named) = span (\(AssocElem f _) -> isNothing f) actuals
        posMap = Map.fromList $ zip [0 .. length positional - 1] (map Just positional)
        isOpenExpr e = stripExprAnnot e == EOpen
        isNum (VInteger{}) = True
        isNum (VReal{}) = True
        isNum _ = False
        isArr (VArray{}) = True
        isArr (VString{}) = True
        isArr _ = False
        checkFormalConversion formal formalTy = case stripNameAnnot formal of
            NIndexed convName _ -> do
                syms <- resolveName resolveSubtype convName
                case syms of
                    (s : _) | SKType <- symKind s -> do
                        let convTy = symType s
                        when ((isNum convTy && isArr formalTy) || (isArr convTy && isNum formalTy))
                            $ throwError
                            $ "Invalid type conversion on formal port: cannot convert "
                                ++ prettyStr formalTy
                                ++ " to "
                                ++ prettyStr convTy
                    _ -> pure ()
            _ -> pure ()
        getFormalExpectedType fn formalType = case stripNameAnnot fn of
            NIndexed convOrArray indices -> do
                syms <- resolveName resolveSubtype convOrArray
                case syms of
                    (s : _) | SKType <- symKind s -> pure (symType s)
                    _ -> case formalType of
                        VArray constrs elemTy _
                            | length indices >= length constrs -> pure elemTy
                            | otherwise ->
                                pure (VArray (drop (length indices) constrs) elemTy Nothing)
                        VString _ _ -> pure (VEnum [] (Just "character"))
                        _ -> pure formalType
            _ -> pure formalType
        processNamed acc [] = pure (Just acc)
        processNamed acc (AssocElem mFormal e : rest) = case fmap stripExprAnnot mFormal of
            Just (EName formal)
                | Just idx <- findFormalIdx formal formals
                , Just (fName, formalTy, hasDefault) <- listToMaybe (drop idx formals) -> do
                    let isWholePort = case stripNameAnnot formal of
                            NSimple _ -> True
                            _ -> False
                    when (idx < length positional || (isWholePort && Map.member idx acc))
                        $ throwError
                        $ "Formal parameter '"
                            ++ T.unpack fName
                            ++ "' already associated in association list"
                    checkFormalConversion formal formalTy
                    expectedTy <- getFormalExpectedType formal formalTy
                    if isOpenExpr e
                        then unless hasDefault $ throwError "Mandatory parameter cannot be open"
                        else do
                            void (checkType expectedTy e)
                            when isWholePort $
                                checkStaticArrayWidth formalTy e
                    processNamed (Map.insert idx (Just (AssocElem mFormal e)) acc) rest
            _ -> pure Nothing
        checkFormal finalMap (idx, (_, formalTy, hasDefault)) =
            case Map.lookup idx finalMap of
                Just (Just (AssocElem Nothing actualExpr))
                    | isOpenExpr actualExpr ->
                        unless hasDefault $ throwError "Mandatory parameter cannot be open"
                    | otherwise -> do
                        void (checkType formalTy actualExpr)
                        checkStaticArrayWidth formalTy actualExpr
                Just _ -> pure ()
                Nothing ->
                    unless hasDefault $ throwError "Mandatory parameter not provided"
        checkStaticArrayWidth (VArray [VIndexDiscrete vrF] elemTy _) actualExpr
            | Just (loF, hiF) <- extractRangeBounds vrF
            , loF <= hiF = do
                let wF = fromIntegral (hiF - loF + 1) :: Int
                    isCharElem (VEnum lits nm) =
                        any (== Just "character") [fmap T.toLower nm]
                            || (not (null lits) && all (\case ELChar _ -> True; _ -> False) lits)
                    isCharElem _ = False
                case stripExprAnnot actualExpr of
                    EName _ -> do
                        RExpr actualTy _ _ <- inferExpr actualExpr
                        case actualTy of
                            VArray [VIndexDiscrete vrA] _ _
                                | Just (loA, hiA) <- extractRangeBounds vrA
                                , loA <= hiA -> do
                                    let wA = fromIntegral (hiA - loA + 1) :: Int
                                    when (wF /= wA)
                                        $ throwError
                                        $ "Port map array width mismatch: expected "
                                            ++ show wF
                                            ++ ", got "
                                            ++ show wA
                            _ -> pure ()
                    ELit (LString s)
                        | isCharElem elemTy && T.length s /= wF ->
                            throwError $
                                "Port map string literal width mismatch: expected "
                                    ++ show wF
                                    ++ ", got "
                                    ++ show (T.length s)
                    _ -> pure ()
        checkStaticArrayWidth _ _ = pure ()
