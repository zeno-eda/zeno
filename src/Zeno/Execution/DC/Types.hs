{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.DC.Types
-- Description : Domain types for DC Parameter Sweep Analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module defines domain-specific newtypes, configuration specifications,
-- sweep point containers, and extracted transfer metrics for DC parameter
-- sweep analysis in IEEE 1076.1 VHDL-AMS.
--
module Zeno.Execution.DC.Types
    ( -- * Domain Newtypes
      SweepVal (..)
    , VoltageVolts (..)
    , CurrentAmps (..)
    , QuantityName (..)

      -- * Semantic Maps
    , DCValueMap
    , DCSignalMetricsMap

      -- * Sweep Mode & Specifications
    , DCSweepMode (..)
    , DCSweepSpec (..)
    , DCConfig (..)

      -- * Point & Results
    , DCPoint (..)
    , DCMetrics (..)
    , DCResult (..)
    )
where

import qualified Data.Map.Strict as Map

import Zeno.Execution.AC.Types (QuantityName (..))

-- | Generalized scalar value of an independent swept parameter or source.
newtype SweepVal = SweepVal{unSweepVal :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Electric potential in Volts.
newtype VoltageVolts = VoltageVolts{unVoltageVolts :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Electric current in Amperes.
newtype CurrentAmps = CurrentAmps{unCurrentAmps :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Map from observed quantity name to real scalar value at a DC
-- operating point.
type DCValueMap = Map.Map QuantityName Double

-- | Extracted DC transfer metrics indexed by quantity name.
type DCSignalMetricsMap = Map.Map QuantityName DCMetrics

-- | Distribution mode for sweeping an independent parameter.
data DCSweepMode
    = -- | Linear sweep with N total points.
      DCLinear !Int
    | -- | Linear sweep with specified step delta.
      DCStep !Double
    | -- | Logarithmic sweep with N points per decade.
      DCDecade !Int
    | -- | Logarithmic sweep with N points per octave.
      DCOctave !Int
    deriving (Show, Eq)

-- | Specification for sweeping a single independent source or parameter.
data DCSweepSpec = DCSweepSpec
    { dcSource :: !QuantityName
      -- ^ Target quantity or parameter to vary.
    , dcStart :: {-# UNPACK #-} !Double
      -- ^ Start value of the sweep.
    , dcStop :: {-# UNPACK #-} !Double
      -- ^ Stop value of the sweep.
    , dcMode :: !DCSweepMode
      -- ^ Point distribution and density mode.
    }
    deriving (Show, Eq)

-- | Complete user configuration for DC parameter sweep analysis.
data DCConfig = DCConfig
    { dcPrimarySweep :: !DCSweepSpec
      -- ^ Primary swept source or parameter.
    , dcSecondarySweep :: !(Maybe DCSweepSpec)
      -- ^ Optional secondary nested sweep parameter (e.g., gate voltage).
    , dcOutputFile :: !FilePath
      -- ^ Destination CSV file path for recorded sweep curves.
    , dcOutputSignals :: ![QuantityName]
      -- ^ Filtered list of observed output signals (empty for all).
    }
    deriving (Show, Eq)

-- | Recorded values at a single converged DC sweep point.
data DCPoint = DCPoint
    { dcPrimaryVal :: {-# UNPACK #-} !Double
      -- ^ Current value of the primary swept source.
    , dcSecondaryVal :: !(Maybe Double)
      -- ^ Current value of the secondary swept source, if nested.
    , dcValues :: !DCValueMap
      -- ^ Evaluated scalar values for all observed analog quantities.
    }
    deriving (Show, Eq)

-- | Extracted DC transfer characteristics for an observed quantity.
data DCMetrics = DCMetrics
    { dcMinVal :: {-# UNPACK #-} !Double
      -- ^ Minimum value across the sweep.
    , dcMaxVal :: {-# UNPACK #-} !Double
      -- ^ Maximum value across the sweep.
    , dcMaxSlope :: !(Maybe (Double, Double))
      -- ^ Maximum slope (dV_out / dV_in) and the input value where it occurs.
    , dcZeroCrossing :: !(Maybe Double)
      -- ^ Input value where the output crosses zero (or 50% threshold).
    , dcKneeVoltage :: !(Maybe Double)
      -- ^ Turn-on / knee voltage (maximum curvature or threshold conduction).
    , dcIncrementalResistance :: !(Maybe Double)
      -- ^ Small-signal incremental resistance (dV/dI) in conduction region.
    }
    deriving (Show, Eq)

-- | Complete result of a DC parameter sweep analysis.
data DCResult = DCResult
    { dcResultPoints :: ![DCPoint]
      -- ^ Ordered sequence of converged sweep points.
    , dcResultMetrics :: !DCSignalMetricsMap
      -- ^ Per-quantity extracted performance and transfer metrics.
    }
    deriving (Show, Eq)
