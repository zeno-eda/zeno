{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.OverloadResolver
-- Description : Pure overload resolution with best-match selection per VHDL LRM §12.3
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
--
-- This module provides a pure, unified overload resolution engine that
-- both the semantic analysis phase and the elaboration phase use.
-- It implements proper best-match candidate selection as specified by
-- the VHDL LRM (§12.3), replacing the previous first-match-wins logic
-- that was duplicated across 'Zeno.Semantic.Analyzer' and
-- 'Zeno.Elaboration.Decl'.
module Zeno.Semantic.OverloadResolver
    ( -- * Signatures
      Signature (..)

      -- * Resolution Results
    , ResolutionResult (..)

      -- * Candidate Evaluation
    , CandidateScore (..)

      -- * Core Resolution
    , selectBestByCosts
    , selectBestByScores
    , scoreCandidate
    )
where

import Data.List (foldl1')

import Zeno.Semantic.TypeCompatibility
    ( ConversionCost (..)
    , Subtypes
    , typeConversionCost
    )
import Zeno.Semantic.Types (VType (..))

-- | A pure representation of a subprogram signature, decoupled from
-- both 'SymbolKind' (semantic phase) and 'ResolvedSubprogDef'
-- (elaboration phase).
data Signature = Signature
    { sigFormals :: [VType]
      -- ^ formal parameter types
    , sigDefaults :: [Bool]
      -- ^ whether each formal has a default value
    , sigReturn :: Maybe VType
      -- ^ return type (Nothing for procedures)
    }
    deriving (Show, Eq)

-- | The score of a single overload candidate against a set of actuals.
--
-- 'scoreWorst' is the maximum conversion cost across all parameters —
-- this is the metric used for best-match selection (lowest worst-case cost wins).
data CandidateScore = CandidateScore
    { scoreWorst :: ConversionCost
      -- ^ worst parameter conversion cost
    , scoreCosts :: [ConversionCost]
      -- ^ per-parameter conversion costs
    , scoreIndex :: Int
      -- ^ index of this candidate in the original list
    , scoreSig :: Signature
      -- ^ the candidate's signature
    }
    deriving (Show, Eq)

-- | The result of overload resolution.
data ResolutionResult
    = -- | A unique best match was found.
      OverloadUnique CandidateScore
    | -- | Multiple candidates are equally good — ambiguity error.
      OverloadAmbiguous [CandidateScore]
    | -- | No candidate matched at all.
      OverloadNone
    deriving (Show, Eq)

------------------------------------------------------------------------
-- Best-Match Selection
------------------------------------------------------------------------

-- | Select the best candidate from a list of pre-scored candidates.
-- Used when costs have already been computed (e.g., in the elaborator
-- where type resolution is interleaved with cost computation).
selectBestByCosts :: [(Signature, [ConversionCost], Int)] -> ResolutionResult
selectBestByCosts scored =
    let candidates =
            mapMaybe'
                ( \(sig, costs, idx) ->
                    let worst = if null costs then CostExact else foldl1' max costs
                     in if worst == CostIncompatible
                            then Nothing
                            else Just (CandidateScore worst costs idx sig)
                )
                scored
     in if null candidates
            then OverloadNone
            else selectBestByScores candidates

-- | Common selection logic for both interfaces.
selectBestByScores :: [CandidateScore] -> ResolutionResult
selectBestByScores scored =
    if null scored
        then OverloadNone
        else
            let bestCost = minimum (map scoreWorst scored)
                winners = filter (\cs -> scoreWorst cs == bestCost) scored
             in case winners of
                    [w] -> OverloadUnique w
                    _ -> OverloadAmbiguous winners

-- | Score a viable candidate using pre-inferred actual types and a pre-built
-- Signature. No type inference is performed — everything was already computed
-- in the calling module's viability check. This is a pure function: no state
-- effects, no speculative resolution.
--
-- The scoring rules (VHDL LRM §12.3):
-- * 'CostExact'       — types are identical
-- * 'CostSubtype'     — subtype relation (different constraint/name)
-- * 'CostIncompatible'— no valid conversion (filtered out by caller)
scoreCandidate :: Subtypes -> Signature -> [VType] -> Int -> Maybe VType -> Maybe CandidateScore
scoreCandidate subtypes sig actualTypes idx mRet =
    let sigFormals_ = sigFormals sig
        costs =
            zipWith
                ( \formalTy actualTy ->
                    if actualTy == formalTy
                        then CostExact
                        else typeConversionCost subtypes formalTy actualTy
                )
                sigFormals_
                actualTypes
        safeCosts = map (\c -> if c == CostIncompatible then CostSubtype else c) costs
        sig' = sig{sigReturn = mRet}
     in Just
            ( CandidateScore
                { scoreWorst = maximum (CostExact : safeCosts)
                , scoreCosts = safeCosts
                , scoreIndex = idx
                , scoreSig = sig'
                }
            )

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | Map a list with Maybe results, dropping Nothing values.
-- (Avoids shadowing Data.Maybe.mapMaybe)
mapMaybe' :: (a -> Maybe b) -> [a] -> [b]
mapMaybe' f = foldr (\x acc -> case f x of Just v -> v : acc; Nothing -> acc) []
