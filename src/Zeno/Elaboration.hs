-- |
-- Module      : Zeno.Elaboration
-- Description : Stage 3 facade (VHDL-AMS elaboration and IR generation)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Public Stage 3 API turning an 'AnalyzedDesign' into an 'ElaboratedDesign'
-- while keeping internal 'ElabState' encapsulated inside @Zeno.Elaboration@.
module Zeno.Elaboration
    ( -- * Stage 3 Entry Points
      elaborate
    , elaborateWithGenerics
    , elaborateWithMap
    , elaborateDesign
    , optimizeElaboratedDesign
    , parseGenericOverrideArg

      -- * Public IR, Elaborated Design, and AMS Descriptors
    , module Zeno.Elaboration.IR
    )
where

import qualified Data.Map.Strict as Map

import Zeno.Elaboration.Elaborator
    ( elaborateDesign
    , elaborateDesignWithMap
    , elaborateRDesignWithGenericsPkgFiles
    , parseGenericOverrideArg
    )
import Zeno.Elaboration.IR
import Zeno.Frontend (DesignFile, Ident, SrcSpan)
import Zeno.Optimization (optimizeElaboratedDesign)
import Zeno.Semantic (AnalyzedDesign (..), ResolutionMap)

-- | Elaborate an 'AnalyzedDesign' into an 'ElaboratedDesign'.
elaborate
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> AnalyzedDesign
    -> ElaboratedDesign
elaborate optimize config mTopLevel analyzed =
    elaborateRDesignWithGenericsPkgFiles
        optimize
        config
        mTopLevel
        []
        (adRDesignFile analyzed)
        (adResolutions analyzed)
        (adUnitFilePaths analyzed)
        (adPkgFilePaths analyzed)

-- | Elaborate an 'AnalyzedDesign' into an 'ElaboratedDesign' with CLI generic overrides.
elaborateWithGenerics
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> [(Ident, String)]
    -> AnalyzedDesign
    -> ElaboratedDesign
elaborateWithGenerics optimize config mTopLevel topGenerics analyzed =
    elaborateRDesignWithGenericsPkgFiles
        optimize
        config
        mTopLevel
        topGenerics
        (adRDesignFile analyzed)
        (adResolutions analyzed)
        (adUnitFilePaths analyzed)
        (adPkgFilePaths analyzed)

-- | Compatibility alias for 'elaborateDesignWithMap'.
elaborateWithMap
    :: Bool
    -> TraceConfig
    -> Maybe Ident
    -> DesignFile
    -> ResolutionMap
    -> Map.Map SrcSpan FilePath
    -> ElaboratedDesign
elaborateWithMap = elaborateDesignWithMap
