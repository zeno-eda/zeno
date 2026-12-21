{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Overload
-- Description : Semantic analysis overload resolution and candidate ranking
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements subprogram overload resolution, viability checking,
-- parameter binding, and candidate scoring during semantic analysis.
module Zeno.Semantic.Overload
    ( -- * Types
      ViableCandidate

      -- * Operator Name Mappings
    , opToIdent
    , unOpToIdent

      -- * Type Specificity & Constraints
    , isUnconstrained
    , isUnconstrainedType
    , moreSpecificType

      -- * Parameter Binding
    , bindActualsToFormals

      -- * Overload Resolution Combinators
    , checkViable
    , resolveOverloadBest
    , resolveOverloadByTypes
    )
where

import Control.Monad (zipWithM)
import Control.Monad.State (get)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Frontend.AST
    ( AssocElem (..)
    , BinaryOp (..)
    , Expr (..)
    , Ident
    , Name (..)
    , UnaryOp (..)
    )
import Zeno.Semantic.Env (Analyzer, speculate)
import Zeno.Semantic.OverloadResolver
    ( CandidateScore (..)
    , ResolutionResult (OverloadAmbiguous, OverloadNone, OverloadUnique)
    , scoreCandidate
    , selectBestByScores
    )
import qualified Zeno.Semantic.OverloadResolver as OR
import Zeno.Semantic.SymbolTable (SymbolTable (..))
import Zeno.Semantic.TypeCompatibility
    ( ConversionCost (..)
    , Subtypes
    , bindActualsPure
    , typeConversionCost
    )
import Zeno.Semantic.Types
    ( BoundParam
    , FormalSpec
    , SymbolInfo (..)
    , SymbolKind (..)
    , VIndexConstraint (..)
    , VType (..)
    )

-- | A viable overload candidate: @(symbol, signature, inferredActualTypes, candidateIndex)@.
type ViableCandidate = (SymbolInfo, OR.Signature, [VType], Int)

-- | Map binary operator to identifier.
opToIdent :: BinaryOp -> Ident
opToIdent = \case
    Add -> "\"+\""
    Sub -> "\"-\""
    Mul -> "\"*\""
    Div -> "\"/\""
    Mod -> "\"mod\""
    Rem -> "\"rem\""
    Pow -> "\"**\""
    Concat -> "\"&\""
    And -> "\"and\""
    Or -> "\"or\""
    Nand -> "\"nand\""
    Nor -> "\"nor\""
    Xor -> "\"xor\""
    Xnor -> "\"xnor\""
    EqOp -> "\"=\""
    Neq -> "\"/=\""
    Lt -> "\"<\""
    Le -> "\"<=\""
    Gt -> "\">\""
    Ge -> "\">=\""
    MatchEq -> "\"?=\""
    MatchNeq -> "\"?/=\""
    MatchLt -> "\"?<\""
    MatchLe -> "\"?<=\""
    MatchGt -> "\"?>\""
    MatchGe -> "\"?>=\""
    Sll -> "\"sll\""
    Srl -> "\"srl\""
    Sla -> "\"sla\""
    Sra -> "\"sra\""
    Rol -> "\"rol\""
    Ror -> "\"ror\""

-- | Map unary operator to identifier.
unOpToIdent :: UnaryOp -> Ident
unOpToIdent = \case
    UPlus -> "\"+\""
    UMinus -> "\"-\""
    Not -> "\"not\""
    Abs -> "\"abs\""
    UAnd -> "\"and\""
    UOr -> "\"or\""
    UNand -> "\"nand\""
    UNor -> "\"nor\""
    UXor -> "\"xor\""
    UXnor -> "\"xnor\""
    UCondition -> "\"??\""

-- | Bind actual arguments to formal parameters for a subprogram signature.
bindActualsToFormals :: [AssocElem] -> [FormalSpec] -> Maybe [BoundParam]
bindActualsToFormals = flip bindActualsPure

-- | Helper to check if an index constraint is unconstrained.
isUnconstrained :: VIndexConstraint -> Bool
isUnconstrained VIndexUnconstrained = True
isUnconstrained (VIndexUnconstrainedSubtype _) = True
isUnconstrained _ = False

-- | Helper to check if a VType is unconstrained.
isUnconstrainedType :: VType -> Bool
isUnconstrainedType (VArray constrs _ _) = any isUnconstrained constrs
isUnconstrainedType (VString Nothing _) = True
isUnconstrainedType _ = False

-- | Choose the more specific type between expected and actual.
moreSpecificType :: VType -> VType -> VType
moreSpecificType VUndefined actual = actual
moreSpecificType expected VUndefined = expected
moreSpecificType expected@(VArray expectedConstrs _ _) actual@(VArray actualConstrs _ _)
    | any isUnconstrained expectedConstrs && not (any isUnconstrained actualConstrs) = actual
    | otherwise = expected
moreSpecificType expected@(VString (Just _) _) (VString Nothing _) = expected
moreSpecificType (VString Nothing _) actual@(VString (Just _) _) = actual
moreSpecificType (VArray _ et name) (VString (Just rng) _) =
    VArray [VIndexDiscrete rng] et name
moreSpecificType expected@(VArray _ _ _) (VString Nothing _) =
    expected
moreSpecificType expected actual
    | isUnconstrainedType expected && not (isUnconstrainedType actual) = actual
    | otherwise = expected

-- | Check viability of a single candidate and infer actual parameter types.
checkViable
    :: (VType -> Expr -> Analyzer VType)
    -> Subtypes
    -> [AssocElem]
    -> SymbolInfo
    -> Int
    -> Analyzer (Maybe ViableCandidate)
checkViable checkTypeFn _subtypes actuals sym idx = case symKind sym of
    SKSubprogram _ formals mRet
        | Just bindings <- bindActualsToFormals actuals formals -> do
            results <- mapM checkParam bindings
            pure $ do
                actualTypes <- sequence results
                let sig =
                        OR.Signature
                            { OR.sigFormals = [ty | (ty, _, _) <- bindings]
                            , OR.sigDefaults = [hasDefault | (_, hasDefault, _) <- bindings]
                            , OR.sigReturn = mRet
                            }
                Just (sym, sig, actualTypes, idx)
    _ -> pure Nothing
    where
        checkParam (formalTy, hasDefault, Nothing)
            | hasDefault = pure (Just formalTy)
            | otherwise = pure Nothing
        checkParam (formalTy, _, Just actualExpr) = do
            res <- speculate (checkTypeFn formalTy actualExpr)
            pure (either (const Nothing) Just res)

-- | Select the best viable candidate according to return type compatibility and
-- conversion cost ranking (VHDL LRM §12.3).
selectBestViable
    :: Subtypes
    -> [SymbolInfo]
    -> [ViableCandidate]
    -> Maybe VType
    -> Analyzer (Either String SymbolInfo)
selectBestViable _ _ [] _ = pure (Left "No matching subprogram")
selectBestViable _ _ [(sym, _, _, _)] _ = pure (Right sym)
selectBestViable subtypes candidates viable mExpectedRet = case effective of
    [] -> pure (Left "No matching subprogram")
    [(sym, _, _, _)] -> pure (Right sym)
    _ -> case selectBestByScores scored of
        OverloadUnique (CandidateScore _ _ idx _)
            | Just best <- listToMaybe (drop idx candidates) -> pure (Right best)
        OverloadAmbiguous winners
            | (w@(CandidateScore _ _ idx _) : rest) <- winners
            , all
                ( \c ->
                    OR.sigFormals (OR.scoreSig c) == OR.sigFormals (OR.scoreSig w)
                        && OR.sigReturn (OR.scoreSig c) == OR.sigReturn (OR.scoreSig w)
                )
                rest
            , Just best <- listToMaybe (drop idx candidates) ->
                pure (Right best)
            | otherwise -> pure (Left "Ambiguous overload")
        _ -> pure (Left "No matching subprogram")
    where
        filtered = case mExpectedRet of
            Nothing -> viable
            Just expectedRet ->
                [ c
                | c@(_, sig, _, _) <- viable
                , maybe
                    True
                    (\retTy -> typeConversionCost subtypes expectedRet retTy /= CostIncompatible)
                    (OR.sigReturn sig)
                ]
        concrete =
            [c | c@(_, sig, _, _) <- filtered, all (not . containsUndefined) (OR.sigFormals sig)]
        effective = if null concrete then filtered else concrete
        containsUndefined VUndefined = True
        containsUndefined (VFile e _) = containsUndefined e
        containsUndefined _ = False
        scored =
            catMaybes
                [ scoreCandidate subtypes sig types idx (OR.sigReturn sig)
                | (_, sig, types, idx) <- effective
                ]

-- | Resolve subprogram overloads with best-match selection (VHDL LRM §12.3).
resolveOverloadBest
    :: (Name -> Analyzer [SymbolInfo])
    -> (VType -> Expr -> Analyzer VType)
    -> Maybe VType
    -> Name
    -> [AssocElem]
    -> Analyzer (Either String SymbolInfo)
resolveOverloadBest resolveNameFn checkTypeFn mExpectedRet name actuals = do
    st <- get
    candidates <- resolveNameFn name
    let subtypes = stSubtypes st
    viable <- catMaybes <$> zipWithM (checkViable checkTypeFn subtypes actuals) candidates [0 ..]
    selectBestViable subtypes candidates viable mExpectedRet

-- | Resolve subprogram overloads directly from already-inferred argument types (LRM §12.3).
-- Avoids exponential re-evaluation of expression trees in chained operators.
resolveOverloadByTypes
    :: (Name -> Analyzer [SymbolInfo])
    -> Maybe VType
    -> Name
    -> [VType]
    -> Analyzer (Either String SymbolInfo)
resolveOverloadByTypes resolveNameFn mExpectedRet name actualTypes = do
    st <- get
    candidates <- resolveNameFn name
    let subtypes = stSubtypes st
        viable = catMaybes $ zipWith (checkCandidate subtypes) candidates [0 ..]
    selectBestViable subtypes candidates viable mExpectedRet
    where
        checkCandidate subtypes sym idx = case symKind sym of
            SKSubprogram _ formals mRet
                | length formals == length actualTypes
                , let formalTypes = [t | (_, t, _) <- formals]
                      costs = zipWith (typeConversionCost subtypes) formalTypes actualTypes
                , all (/= CostIncompatible) costs ->
                    let sig =
                            OR.Signature
                                { OR.sigFormals = formalTypes
                                , OR.sigDefaults = [d | (_, _, d) <- formals]
                                , OR.sigReturn = mRet
                                }
                     in Just (sym, sig, actualTypes, idx)
            _ -> Nothing
