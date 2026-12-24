{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic
-- Description : Stage 2 facade (AST decoration and semantic analysis)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Public Stage 2 API converting a 'ParsedDesign' into an 'AnalyzedDesign',
-- encapsulating internal semantic resolution environments and passes.
module Zeno.Semantic
    ( -- * Stage 2 Data Types
      AnalyzedDesign (..)
    , SemanticFileError

      -- * Stage 2 Entry Points
    , decorateParsedDesign
    , analyzeDecoratedDesign
    , analyzeParsedDesign
    , analyzeDesignWithLibraries
    , analyzeMultiLibraryDesign
    , hasDedicatedLibrary
    , defaultSymbolTable

      -- * Re-exported Types
    , AnalyzeError (..)
    , RDesignFile (..)
    , ResolutionMap
    , SymbolTable
    )
where

import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T

import Zeno.Frontend
    ( DesignFile (..)
    , DesignUnit
    , Ident
    , Located
    , ParsedDesign (..)
    , ParsedUnit (..)
    , SrcSpan
    , assembleParsedDesign
    )
import Zeno.Semantic.Analyzer (AnalyzeError (..), analyzeDecoratedUnits, defaultVisibleLibs)
import Zeno.Semantic.Decorator (decorateDesignFile)
import Zeno.Semantic.RAST (RDesignFile (..), designFileToRDesignFile)
import Zeno.Semantic.StdLib (defaultSymbolTable)
import Zeno.Semantic.SymbolTable (SymbolTable (..), emptyScope, rootScope)
import Zeno.Semantic.Types (ResolutionMap, Scope (..))

-- | Semantic error paired with its originating file path and source text.
type SemanticFileError = (FilePath, T.Text, AnalyzeError)

-- | Analyzed VHDL design produced by Stage 2 ("Zeno.Semantic").
data AnalyzedDesign = AnalyzedDesign
    { adDesignFile :: !DesignFile
    , adRDesignFile :: !RDesignFile
    , adUnitFilePaths :: !(Map.Map SrcSpan FilePath)
    , adPkgFilePaths :: !(Map.Map Ident FilePath)
    , adSymbolTable :: !SymbolTable
    , adResolutions :: !ResolutionMap
    }
    deriving (Show)

-- | Decorate all expressions and names in a 'ParsedDesign' with unique IDs.
decorateParsedDesign :: ParsedDesign -> ParsedDesign
decorateParsedDesign pd =
    pd
        { pdDesignFile = decFile
        , pdFileUnits = splitUnits decUnits (pdFileUnits pd)
        }
    where
        decFile@(DesignFile decUnits) = decorateDesignFile (pdDesignFile pd)

        splitUnits :: [Located DesignUnit] -> [ParsedUnit] -> [ParsedUnit]
        splitUnits _ [] = []
        splitUnits remUnits (pu : pus) =
            let n = length (puUnits pu)
                (mine, rest) = splitAt n remUnits
             in pu{puUnits = mine} : splitUnits rest pus

-- | Analyze an already-decorated 'ParsedDesign' against an initial 'SymbolTable'.
analyzeDecoratedDesign
    :: ParsedDesign
    -> SymbolTable
    -> Either SemanticFileError AnalyzedDesign
analyzeDecoratedDesign pd initSt = do
    let fileUnits =
            [ (puFilePath pu, puSource pu, u)
            | pu <- pdFileUnits pd
            , u <- puUnits pu
            ]
    (st', resMap) <- analyzeDecoratedUnits fileUnits initSt
    let df = pdDesignFile pd
    Right
        AnalyzedDesign
            { adDesignFile = df
            , adRDesignFile = designFileToRDesignFile resMap df
            , adUnitFilePaths = pdUnitFilePaths pd
            , adPkgFilePaths = pdPkgFilePaths pd
            , adSymbolTable = st'
            , adResolutions = resMap
            }

-- | Decorate and analyze a 'ParsedDesign' in a single step.
analyzeParsedDesign
    :: ParsedDesign
    -> SymbolTable
    -> Either SemanticFileError AnalyzedDesign
analyzeParsedDesign pd = analyzeDecoratedDesign (decorateParsedDesign pd)

-- | Return whether @libName@ is registered as a dedicated library scope.
hasDedicatedLibrary :: Ident -> SymbolTable -> Bool
hasDedicatedLibrary libName st =
    let lowerLib = T.toLower libName
     in Map.member lowerLib (stLibraries st) && Set.member lowerLib (stDedicatedLibs st)

-- | Analyze an ordered list of @(libraryName, units)@ segments sequentially.
-- External library segments and positional @--work@ segments share one unified
-- semantic pipeline: every named library other than @work@ accumulates into its
-- own dedicated library scope, while @work@ segments accumulate into the active
-- working library scope.
analyzeMultiLibraryDesign
    :: [(Ident, [ParsedUnit])]
    -> SymbolTable
    -> Either SemanticFileError AnalyzedDesign
analyzeMultiLibraryDesign segments initSt = do
    let allUnits = concatMap snd segments
        combinedDec = decorateParsedDesign (assembleParsedDesign allUnits)
        decSegments = splitSegments segments (pdFileUnits combinedDec)
    (stFinal, resMapFinal) <- foldM analyzeSegment (initSt, stResolutions initSt) decSegments
    let df = pdDesignFile combinedDec
    Right
        AnalyzedDesign
            { adDesignFile = df
            , adRDesignFile = designFileToRDesignFile resMapFinal df
            , adUnitFilePaths = pdUnitFilePaths combinedDec
            , adPkgFilePaths = pdPkgFilePaths combinedDec
            , adSymbolTable = stFinal
            , adResolutions = resMapFinal
            }
    where
        splitSegments :: [(Ident, [ParsedUnit])] -> [ParsedUnit] -> [(Ident, [ParsedUnit])]
        splitSegments [] _ = []
        splitSegments ((libNm, us) : rest) remUnits =
            let (mine, remaining) = splitAt (length us) remUnits
             in (libNm, mine) : splitSegments rest remaining

        analyzeSegment
            :: (SymbolTable, ResolutionMap)
            -> (Ident, [ParsedUnit])
            -> Either SemanticFileError (SymbolTable, ResolutionMap)
        analyzeSegment (stAcc, _) (_, []) = Right (stAcc, stResolutions stAcc)
        analyzeSegment (stAcc, _) (rawLib, pus) = do
            let lowerLib = T.toLower rawLib
                isWork = T.null lowerLib || lowerLib == "work"
                targetLib = if isWork then "work" else lowerLib
                prevScope = case Map.lookup targetLib (stLibraries stAcc) of
                    Just sc | isWork || Set.member targetLib (stDedicatedLibs stAcc) -> sc
                    _ -> emptyScope
                segStartSt =
                    stAcc
                        { stStack = [prevScope]
                        , stVisibleLibs = defaultVisibleLibs
                        , stDedicatedLibs = Set.delete targetLib (stDedicatedLibs stAcc)
                        }
                fileUnits = [(puFilePath pu, puSource pu, u) | pu <- pus, u <- puUnits pu]
            (stAfter, resMapAfter) <- analyzeDecoratedUnits fileUnits segStartSt
            let savedScope = (rootScope stAfter){scUsed = []}
                stUpdated =
                    stAfter
                        { stStack = [emptyScope]
                        , stVisibleLibs = defaultVisibleLibs
                        , stLibraries = Map.insert targetLib savedScope (stLibraries stAfter)
                        , stDedicatedLibs =
                            if isWork
                                then stDedicatedLibs stAfter
                                else Set.insert targetLib (stDedicatedLibs stAfter)
                        , stResolutions = resMapAfter
                        }
            Right (stUpdated, resMapAfter)

-- | Analyze pre-loaded external libraries (in dependency order) into dedicated
-- scopes before analyzing the working library ('ParsedDesign') under @workLib@.
analyzeDesignWithLibraries
    :: Ident
    -> [(Ident, [ParsedUnit])]
    -> ParsedDesign
    -> SymbolTable
    -> Either SemanticFileError AnalyzedDesign
analyzeDesignWithLibraries workLib [] userDesign initSt
    | T.toLower workLib == "work" || T.null workLib =
        analyzeParsedDesign userDesign initSt
analyzeDesignWithLibraries workLib extLibs userDesign initSt =
    analyzeMultiLibraryDesign (extLibs ++ [(workLib, pdFileUnits userDesign)]) initSt
