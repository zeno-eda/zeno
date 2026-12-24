{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.TF.Types
-- Description : Core data types for Small-Signal DC Transfer Function analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Defines configuration and result records for DC small-signal transfer
-- function extraction (@--tf@, equivalent to SPICE @.tf@), including gain,
-- input resistance, and output resistance around the DC operating point.
--
module Zeno.Execution.TF.Types
    ( TFConfig (..)
    , TFStatus (..)
    , TFResult (..)
    , QuantityDomain (..)
    , inferGainUnit
    , openCircuitResistance
    )
where

import Zeno.Execution.AC.Types (QuantityName (..))

-- | Default sentinel value representing an open-circuit impedance (in Ohms),
-- matching Ngspice convention (@1.0e20@).
openCircuitResistance :: Double
openCircuitResistance = 1.0e20

-- | Physical nature domain of an input or output quantity.
data QuantityDomain
    = -- | Across quantity or terminal potential (Volts).
      DomainVoltage
    | -- | Through branch current quantity (Amps).
      DomainCurrent
    | -- | Generic free quantity or dimensionless parameter.
      DomainScalar
    deriving (Eq, Show)

-- | Infer engineering gain unit string from output and input domains.
inferGainUnit :: QuantityDomain -> QuantityDomain -> String
inferGainUnit DomainVoltage DomainVoltage = "V/V"
inferGainUnit DomainVoltage DomainCurrent = "V/A"
inferGainUnit DomainCurrent DomainVoltage = "A/V"
inferGainUnit DomainCurrent DomainCurrent = "A/A"
inferGainUnit _ _ = "ratio"

-- | Configuration options parsed from @--tf@ and @--tf-out@ CLI flags.
data TFConfig = TFConfig
    { tfOutputSignal :: !QuantityName
      -- ^ Target output quantity to evaluate transfer ratio and output impedance.
    , tfInputSource :: !QuantityName
      -- ^ Input independent stimulus source quantity.
    , tfOutputFile :: !(Maybe FilePath)
      -- ^ Optional path for CSV export of transfer function metrics.
    }
    deriving (Eq, Show)

-- | Execution completion status for a transfer function query.
data TFStatus
    = -- | Analysis converged and metrics were extracted.
      TFSuccess
    | -- | Analysis encountered an error or singular system.
      TFFailed !String
    deriving (Eq, Show)

-- | Evaluated DC small-signal transfer function metrics at operating point.
data TFResult = TFResult
    { tfResOutput :: !QuantityName
      -- ^ Output quantity evaluated.
    , tfResInput :: !QuantityName
      -- ^ Input source quantity evaluated.
    , tfResGain :: !Double
      -- ^ DC small-signal transfer ratio ($\partial out / \partial in$).
    , tfResGainUnit :: !String
      -- ^ Unit of transfer ratio (e.g. @"V/V"@, @"V/A"@, @"A/V"@, @"A/A"@).
    , tfResInputZ :: !Double
      -- ^ Input resistance seen looking from input source (Ohms).
    , tfResOutputZ :: !Double
      -- ^ Thévenin output resistance looking into output port (Ohms).
    , tfResStatus :: !TFStatus
      -- ^ Convergence/success status of analysis.
    }
    deriving (Eq, Show)
