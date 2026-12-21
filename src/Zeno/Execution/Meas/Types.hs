{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.Meas.Types
-- Description : Strongly-typed representations for transient measurements.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module defines domain-specific data types, units, query variants,
-- and result structures for automated transient waveform post-processing
-- and measurement extraction (equivalent to SPICE @.meas tran@).
module Zeno.Execution.Meas.Types
    ( -- * Quantity Re-export
      QuantityName (..)

      -- * Domain-Specific Newtypes
    , TimeSeconds (..)
    , VoltageVolts (..)
    , Percent (..)
    , FrequencyHz (..)

      -- * Threshold & Crossing Specifications
    , EdgeType (..)
    , CrossingSpec (..)
    , defaultCrossingSpec

      -- * Measurement Query Variants
    , MeasQuery (..)
    , queryTargetSignals

      -- * Measurement Results
    , MeasStatus (..)
    , MeasUnit (..)
    , MeasResult (..)

      -- * Configuration Record
    , MeasConfig (..)
    , defaultConfig
    , configTargetSignals
    )
where

import qualified Data.List as List

import Zeno.Execution.AC.Types (QuantityName (..))

-- | Physical time in seconds.
newtype TimeSeconds = TimeSeconds
    { unTimeSeconds :: Double
    }
    deriving (Show, Eq, Ord)

-- | Physical potential or continuous quantity value in Volts.
newtype VoltageVolts = VoltageVolts
    { unVoltageVolts :: Double
    }
    deriving (Show, Eq, Ord)

-- | Percentage value (e.g. 2.0 for 2%).
newtype Percent = Percent
    { unPercent :: Double
    }
    deriving (Show, Eq, Ord)

-- | Frequency in Hertz.
newtype FrequencyHz = FrequencyHz
    { unFrequencyHz :: Double
    }
    deriving (Show, Eq, Ord)

-- | Direction of a signal threshold crossing.
data EdgeType
    = -- | Signal transitions from below to above threshold.
      EdgeRising
    | -- | Signal transitions from above to below threshold.
      EdgeFalling
    | -- | Any threshold crossing regardless of direction.
      EdgeEither
    deriving (Show, Eq)

-- | Specification for detecting a discrete level crossing.
data CrossingSpec = CrossingSpec
    { crossVal :: !Double
      -- ^ Threshold value to cross (in Volts).
    , crossEdge :: !EdgeType
      -- ^ Direction of crossing transition.
    , crossIndex :: !Int
      -- ^ 1-based crossing occurrence index (e.g. 1 for first crossing).
    }
    deriving (Show, Eq)

-- | Default crossing specification at 0.0V on first rising edge.
defaultCrossingSpec :: Double -> CrossingSpec
defaultCrossingSpec val =
    CrossingSpec
        { crossVal = val
        , crossEdge = EdgeRising
        , crossIndex = 1
        }

-- | Specification of an individual transient measurement query.
data MeasQuery
    = -- | Propagation delay: targetCrossingTime - triggerCrossingTime.
      MeasDelay !QuantityName !CrossingSpec !QuantityName !CrossingSpec
    | -- | Rise time (optional low and high thresholds, default 10%-90%).
      MeasRise !QuantityName !(Maybe Double) !(Maybe Double)
    | -- | Fall time (optional high and low thresholds, default 90%-10%).
      MeasFall !QuantityName !(Maybe Double) !(Maybe Double)
    | -- | Pulse width: time between first rising and falling crossings.
      MeasWidth !QuantityName !Double
    | -- | Oscillation period: time between consecutive rising crossings.
      MeasPeriod !QuantityName !(Maybe Double)
    | -- | Frequency: 1.0 / Period.
      MeasFreq !QuantityName !(Maybe Double)
    | -- | Peak maximum value in analysis window.
      MeasMax !QuantityName
    | -- | Peak minimum value in analysis window.
      MeasMin !QuantityName
    | -- | Peak-to-peak amplitude (Max - Min).
      MeasPP !QuantityName
    | -- | Time-weighted continuous average: (1/T) * integral(v(t) dt).
      MeasAvg !QuantityName
    | -- | True continuous root-mean-square: sqrt((1/T) * integral(v(t)^2 dt)).
      MeasRMS !QuantityName
    | -- | Definite continuous integral: integral(v(t) dt).
      MeasInteg !QuantityName
    | -- | Settling time to within tolerance percent (default: 2.0%).
      MeasSettle !QuantityName !(Maybe Double)
    | -- | Percentage overshoot relative to final steady-state value.
      MeasOvershoot !QuantityName
    deriving (Show, Eq)

-- | Extract all continuous quantity names monitored by a query.
queryTargetSignals :: MeasQuery -> [QuantityName]
queryTargetSignals = \case
    MeasDelay q1 _ q2 _ -> [q1, q2]
    MeasRise q _ _ -> [q]
    MeasFall q _ _ -> [q]
    MeasWidth q _ -> [q]
    MeasPeriod q _ -> [q]
    MeasFreq q _ -> [q]
    MeasMax q -> [q]
    MeasMin q -> [q]
    MeasPP q -> [q]
    MeasAvg q -> [q]
    MeasRMS q -> [q]
    MeasInteg q -> [q]
    MeasSettle q _ -> [q]
    MeasOvershoot q -> [q]

-- | Status of an evaluated measurement.
data MeasStatus
    = MeasSuccess
    | MeasFailed !String
    deriving (Show, Eq)

-- | Physical dimension / units of the measurement result.
data MeasUnit
    = UnitSeconds
    | UnitVolts
    | UnitHertz
    | UnitPercent
    | UnitVoltSeconds
    | UnitDimensionless
    deriving (Show, Eq)

-- | Evaluated scalar result of a measurement query.
data MeasResult = MeasResult
    { mrQuery :: !MeasQuery
      -- ^ Original measurement query specification.
    , mrValue :: !Double
      -- ^ Computed numerical scalar value.
    , mrUnit :: !MeasUnit
      -- ^ Physical units of the result.
    , mrStatus :: !MeasStatus
      -- ^ Evaluation outcome (Success or failure description).
    }
    deriving (Show, Eq)

-- | Configuration parameters controlling the measurement pass.
data MeasConfig = MeasConfig
    { measQueries :: ![MeasQuery]
      -- ^ List of individual measurements to compute.
    , measStartTime :: !(Maybe Double)
      -- ^ Optional analysis window start time in seconds (default: 0.0).
    , measStopTime :: !(Maybe Double)
      -- ^ Optional analysis window stop time in seconds (default: sim stop).
    , measOutputFile :: !(Maybe FilePath)
      -- ^ Optional path to write CSV measurement results table.
    }
    deriving (Show, Eq)

-- | Default empty measurement configuration.
defaultConfig :: MeasConfig
defaultConfig =
    MeasConfig
        { measQueries = []
        , measStartTime = Nothing
        , measStopTime = Nothing
        , measOutputFile = Nothing
        }

-- | Deduplicated list of all continuous signals monitored by configuration.
configTargetSignals :: MeasConfig -> [QuantityName]
configTargetSignals =
    List.nub . concatMap queryTargetSignals . measQueries
