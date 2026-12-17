-- |
-- Module      : Zeno
-- Description : Top-level compiler pipeline facade for Zeno VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Top-level public API exposing the cleanly separated compiler and simulator
-- preparation stages:
--
-- @Frontend ('ParsedDesign') -> Semantic ('AnalyzedDesign') -> Elaboration ('ElaboratedDesign') -> Lowering ('LoweredDesign')@
module Zeno
    ( -- * Version
      zenoVersion

      -- * Stage 1: Frontend (Lexing & Parsing)
    , ParsedUnit (..)
    , ParsedDesign (..)
    , FrontendError (..)
    , parseSourceFile
    , parseSourceFiles
    , assembleParsedDesign
    , parseVHDLText

      -- * Stage 2: Semantic Analysis
    , AnalyzedDesign (..)
    , SemanticFileError
    , decorateParsedDesign
    , analyzeDecoratedDesign
    , analyzeParsedDesign
    , analyzeDesignWithLibraries
    , analyzeMultiLibraryDesign
    , defaultSymbolTable

      -- * Library Search Path & Multi-Library Loading
    , LibSearchEntry (..)
    , LibraryLoadError (..)
    , parseLibPathArg
    , getDefaultLibSearchPaths
    , resolveLibSearchPaths
    , orderLibraryUnits
    , orderLibrarySegments
    , loadReferencedLibraries

      -- * Stage 3: Elaboration & Optimization
    , ElaboratedDesign (..)
    , ElabAMSData (..)
    , TraceConfig (..)
    , elaborate

      -- * Stage 4: Lowering
    , LowerConfig (..)
    , LoweredDesign (..)
    , defaultLowerConfig
    , lowerDesign
    , lowerDesignIO
    )
where

import Zeno.Elaboration
    ( ElabAMSData (..)
    , ElaboratedDesign (..)
    , TraceConfig (..)
    , elaborate
    )
import Zeno.Frontend
    ( FrontendError (..)
    , ParsedDesign (..)
    , ParsedUnit (..)
    , assembleParsedDesign
    , parseSourceFile
    , parseSourceFiles
    , parseVHDLText
    )
import Zeno.Library
    ( LibSearchEntry (..)
    , LibraryLoadError (..)
    , getDefaultLibSearchPaths
    , loadReferencedLibraries
    , orderLibrarySegments
    , orderLibraryUnits
    , parseLibPathArg
    , resolveLibSearchPaths
    )
import Zeno.Lowering
    ( LowerConfig (..)
    , LoweredDesign (..)
    , buildLoweredDesign
    , buildLoweredDesignIO
    , defaultLowerConfig
    )
import Zeno.Semantic
    ( AnalyzedDesign (..)
    , SemanticFileError
    , analyzeDecoratedDesign
    , analyzeDesignWithLibraries
    , analyzeMultiLibraryDesign
    , analyzeParsedDesign
    , decorateParsedDesign
    , defaultSymbolTable
    )

-- | Zeno compiler version string.
zenoVersion :: String
zenoVersion = "0.1.0.0"

-- | Lower an 'ElaboratedDesign' into a backend-neutral 'LoweredDesign'.
lowerDesign :: LowerConfig -> ElaboratedDesign -> LoweredDesign
lowerDesign = buildLoweredDesign

-- | Lower an 'ElaboratedDesign' reading optional environment limits.
lowerDesignIO :: ElaboratedDesign -> IO LoweredDesign
lowerDesignIO = buildLoweredDesignIO
