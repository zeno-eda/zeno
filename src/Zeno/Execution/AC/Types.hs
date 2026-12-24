{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.AC.Types
-- Description : Domain types for Small-Signal AC Frequency-Domain Analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module defines domain-specific newtypes, configuration records,
-- matrix and solver state containers, and result metrics for small-signal
-- AC frequency-domain analysis in IEEE 1076.1 VHDL-AMS.
--
module Zeno.Execution.AC.Types
    ( -- * Domain Newtypes
      FreqHz (..)
    , AngularFreq (..)
    , Decibels (..)
    , PhaseDegrees (..)
    , RollOffSlope (..)
    , QuantityName (..)
    , ColumnIndex (..)
    , EquationRow (..)

      -- * Conversion Helpers
    , freqToAngular
    , angularToFreq

      -- * Semantic Type Aliases
    , RegToColMap
    , ColToNameMap
    , PhasorMap
    , SignalMetricsMap

      -- * Configuration & Points
    , ACSweepType (..)
    , ACConfig (..)
    , ACPoint (..)
    , ACMetrics (..)
    , ACResult (..)

      -- * System Matrices & Work Buffers
    , ACSystemMatrices (..)
    , ACSolverBuffers (..)
    , ACSystemState (..)
    , newACSystemState
    )
where

import Data.Array.IO (IOUArray, newArray)
import Data.Complex (Complex)
import qualified Data.Map.Strict as Map
import Data.String (IsString (..))

import Zeno.Elaboration.IR (MemIndex)

-- | Frequency in Hertz (cycles per second).
newtype FreqHz = FreqHz{unFreqHz :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Angular frequency in radians per second ($\omega = 2\pi f$).
newtype AngularFreq = AngularFreq{unAngularFreq :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Logarithmic signal magnitude in decibels ($20 \log_{10} |X|$).
newtype Decibels = Decibels{unDecibels :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Phase angle in degrees.
newtype PhaseDegrees = PhaseDegrees{unPhaseDegrees :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Frequency roll-off slope in decibels per decade (dB/dec).
newtype RollOffSlope = RollOffSlope{unRollOffSlope :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Identifier for an analog quantity or signal.
newtype QuantityName = QuantityName{unQuantityName :: String}
    deriving (Show, Eq, Ord, IsString)

-- | Zero-based index of a linearized unknown column in the system matrix.
newtype ColumnIndex = ColumnIndex{unColumnIndex :: Int}
    deriving (Show, Eq, Ord, Num, Enum, Integral, Real)

-- | Zero-based index of a linearized DAE residual row in the system matrix.
newtype EquationRow = EquationRow{unEquationRow :: Int}
    deriving (Show, Eq, Ord, Num, Enum, Integral, Real)

-- | Convert frequency in Hertz to angular frequency in radians per second.
freqToAngular :: FreqHz -> AngularFreq
freqToAngular (FreqHz f) = AngularFreq (2.0 * pi * f)

-- | Convert angular frequency in radians per second to frequency in Hertz.
angularToFreq :: AngularFreq -> FreqHz
angularToFreq (AngularFreq w) = FreqHz (w / (2.0 * pi))

-- | Mapping from memory register index to linear system column index.
type RegToColMap = Map.Map MemIndex ColumnIndex

-- | Mapping from linear system column index to human-readable quantity name.
type ColToNameMap = Map.Map ColumnIndex QuantityName

-- | Complex phasor values indexed by quantity name.
type PhasorMap = Map.Map QuantityName (Complex Double)

-- | Extracted small-signal metrics indexed by output quantity name.
type SignalMetricsMap = Map.Map QuantityName ACMetrics

-- | Frequency sweep interval distribution.
data ACSweepType
    = -- | Logarithmic sweep with N points per decade.
      ACDecade !Int
    | -- | Logarithmic sweep with N points per octave.
      ACOctave !Int
    | -- | Linear sweep with N total points.
      ACLinear !Int
    deriving (Show, Eq)

-- | User configuration for small-signal AC frequency analysis.
data ACConfig = ACConfig
    { acSweepType :: !ACSweepType
      -- ^ Interval type and density.
    , acFStart :: {-# UNPACK #-} !FreqHz
      -- ^ Start frequency.
    , acFStop :: {-# UNPACK #-} !FreqHz
      -- ^ Stop frequency.
    , acOutputFile :: !FilePath
      -- ^ Target CSV output file path.
    , acInputSignal :: !(Maybe QuantityName)
      -- ^ Optional designated AC input stimulus name.
    , acOutputSignals :: ![QuantityName]
      -- ^ List of observed output signal/quantity names.
    }
    deriving (Show, Eq)

-- | Evaluation of complex phasors at a single frequency point.
data ACPoint = ACPoint
    { acFreqHz :: {-# UNPACK #-} !FreqHz
      -- ^ Evaluation frequency in Hertz.
    , acValues :: !PhasorMap
      -- ^ Map from quantity name to complex phasor value.
    }
    deriving (Show, Eq)

-- | Extracted small-signal metrics for an output quantity relative to stimulus.
data ACMetrics = ACMetrics
    { acDcGainDb :: {-# UNPACK #-} !Decibels
      -- ^ Low-frequency / DC gain in decibels.
    , acCutoffFreqHz :: !(Maybe FreqHz)
      -- ^ -3.01 dB cutoff frequency (Hertz), if reached.
    , acRollOffDbDec :: !(Maybe RollOffSlope)
      -- ^ Estimated high-frequency roll-off slope in dB/decade.
    , acUnityGainHz :: !(Maybe FreqHz)
      -- ^ Unity-gain frequency (0 dB crossing), if reached.
    , acPhaseMarginDeg :: !(Maybe PhaseDegrees)
      -- ^ Phase margin in degrees at unity-gain crossing, if defined.
    , acGainMarginDb :: !(Maybe Decibels)
      -- ^ Gain margin in decibels at -180° phase crossing, if defined.
    }
    deriving (Show, Eq)

-- | Complete result of an AC frequency sweep.
data ACResult = ACResult
    { acResultPoints :: ![ACPoint]
      -- ^ Ordered list of frequency evaluation points.
    , acResultMetrics :: !SignalMetricsMap
      -- ^ Per-signal extracted performance metrics.
    }
    deriving (Show, Eq)

-- | System matrices $G$ and $C$ for $(G + j\omega C)\tilde{x} = \tilde{b}$.
data ACSystemMatrices = ACSystemMatrices
    { acMatDim :: {-# UNPACK #-} !Int
      -- ^ Dimension $N$ of square matrix system.
    , acMatG :: !(IOUArray Int Double)
      -- ^ Static conductance matrix $G$ ($N \times N$, row-major).
    , acMatC :: !(IOUArray Int Double)
      -- ^ Dynamic susceptance matrix $C$ ($N \times N$, row-major).
    }

-- | Reusable scratch buffers for Gaussian elimination and solution vectors.
data ACSolverBuffers = ACSolverBuffers
    { acWorkRe :: !(IOUArray Int Double)
      -- ^ Real workspace array ($N \times N$, row-major).
    , acWorkIm :: !(IOUArray Int Double)
      -- ^ Imaginary workspace array ($N \times N$, row-major).
    , acRhsRe :: !(IOUArray Int Double)
      -- ^ Real component of excitation vector $\tilde{b}$ ($N$).
    , acRhsIm :: !(IOUArray Int Double)
      -- ^ Imaginary component of excitation vector $\tilde{b}$ ($N$).
    , acSolRe :: !(IOUArray Int Double)
      -- ^ Real component of solution vector $\tilde{x}$ ($N$).
    , acSolIm :: !(IOUArray Int Double)
      -- ^ Imaginary component of solution vector $\tilde{x}$ ($N$).
    }

-- | Complete coupled AC system state and scratch buffers.
data ACSystemState = ACSystemState
    { acSysMatrices :: !ACSystemMatrices
      -- ^ Linearized coefficient matrices $G$ and $C$.
    , acSysBuffers :: !ACSolverBuffers
      -- ^ Work buffers and solution vectors.
    }

-- | Allocate zero-initialized matrices and scratch buffers for $N$-dim system.
newACSystemState :: Int -> IO ACSystemState
newACSystemState !n = do
    let !n2 = n * n
    matG <- newArray (0, n2 - 1) 0.0
    matC <- newArray (0, n2 - 1) 0.0
    workRe <- newArray (0, n2 - 1) 0.0
    workIm <- newArray (0, n2 - 1) 0.0
    rhsRe <- newArray (0, n - 1) 0.0
    rhsIm <- newArray (0, n - 1) 0.0
    solRe <- newArray (0, n - 1) 0.0
    solIm <- newArray (0, n - 1) 0.0
    pure
        ACSystemState
            { acSysMatrices =
                ACSystemMatrices
                    { acMatDim = n
                    , acMatG = matG
                    , acMatC = matC
                    }
            , acSysBuffers =
                ACSolverBuffers
                    { acWorkRe = workRe
                    , acWorkIm = workIm
                    , acRhsRe = rhsRe
                    , acRhsIm = rhsIm
                    , acSolRe = solRe
                    , acSolIm = solIm
                    }
            }
