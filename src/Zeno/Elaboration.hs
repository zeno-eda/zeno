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
    , elaborateWithMap
    , elaborateDesign
    , optimizeElaboratedDesign

      -- * Public IR, Elaborated Design, and AMS Descriptors
    , module Zeno.Elaboration.IR
    )
where

import qualified Data.Map.Strict as Map

import Zeno.Elaboration.Elaborator (elaborateDesign, elaborateDesignWithMap, elaborateRDesign)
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
    elaborateRDesign
        optimize
        config
        mTopLevel
        (adRDesignFile analyzed)
        (adResolutions analyzed)
        (adUnitFilePaths analyzed)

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
