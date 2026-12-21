{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.FFT.Types
-- Description : Domain types for Transient Waveform FFT & Spectral Analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Domain-specific types, physical newtypes, window specifications, and
-- metric containers for discrete Fourier transforms and harmonic distortion
-- evaluation in IEEE 1076.1 VHDL-AMS.
module Zeno.Execution.FFT.Types
    ( -- * Canonical Quantity Re-export
      QuantityName (..)

      -- * Physical Dimension Newtypes
    , FrequencyHz (..)
    , Decibels (..)
    , SampleCount (..)
    , TimeSeconds (..)
    , VoltageVolts (..)

      -- * Window Specifications
    , WindowType (..)

      -- * Configuration
    , FFTConfig (..)

      -- * Spectral Results & Metrics
    , SpectralBin (..)
    , FFTResult (..)
    , FFTMetrics (..)
    )
where

import Zeno.Execution.AC.Types (QuantityName (..))

-- | Frequency measured in Hertz (Hz).
newtype FrequencyHz = FrequencyHz{unFrequencyHz :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Logarithmic ratio measured in Decibels (dB, dBV, or dBc).
newtype Decibels = Decibels{unDecibels :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Discrete number of samples or FFT points.
newtype SampleCount = SampleCount{unSampleCount :: Int}
    deriving (Show, Eq, Ord, Num, Enum, Integral, Real)

-- | Continuous physical time in seconds.
newtype TimeSeconds = TimeSeconds{unTimeSeconds :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Electric potential in Volts.
newtype VoltageVolts = VoltageVolts{unVoltageVolts :: Double}
    deriving (Show, Eq, Ord, Num, Fractional, Floating, Real, RealFrac)

-- | Spectral window functions applied to time-domain samples prior to FFT.
data WindowType
    = -- | Raised cosine window: w[n] = 0.5 * (1 - cos(2*pi*n/(N-1))).
      WinHann
    | -- | Modified cosine window: w[n] = 0.54 - 0.46 * cos(2*pi*n/(N-1)).
      WinHamming
    | -- | 3-term Blackman: 0.42 - 0.5*cos(...) + 0.08*cos(...).
      WinBlackman
    | -- | 5-term flat-top window for calibrated peak amplitude measurement.
      WinFlatTop
    | -- | Uniform weighting (w[n] = 1.0) for coherent/periodic waveforms.
      WinRectangular
    deriving (Show, Eq)

-- | Configuration parameters controlling the FFT analysis pass.
data FFTConfig = FFTConfig
    { fftTargetSignal :: !QuantityName
      -- ^ Name of the continuous quantity to analyze.
    , fftStartTime :: !(Maybe Double)
      -- ^ Optional analysis window start time in seconds (default: 0.0).
    , fftStopTime :: !(Maybe Double)
      -- ^ Optional analysis window stop time in seconds (default: stopTime).
    , fftNumPoints :: !Int
      -- ^ Number of uniform points (power of 2, default: 2048).
    , fftWindow :: !WindowType
      -- ^ Selected windowing function (default: WinHann).
    , fftOutputFile :: !FilePath
      -- ^ Path to write CSV spectral response (default: "fft_spectrum.csv").
    }
    deriving (Show, Eq)

-- | Single discrete frequency bin in the single-sided output spectrum.
data SpectralBin = SpectralBin
    { binFreqHz :: !Double
      -- ^ Center frequency of bin in Hz.
    , binMagV :: !Double
      -- ^ Calibrated peak amplitude in Volts.
    , binMagDB :: !Double
      -- ^ Normalized magnitude in dB (relative to peak or 1V).
    , binPhaseRad :: !Double
      -- ^ Phase angle in radians [-pi, pi].
    }
    deriving (Show, Eq)

-- | Extracted transient time-domain and harmonic frequency-domain metrics.
data FFTMetrics = FFTMetrics
    { fftFundamentalFreq :: !Double
      -- ^ Detected fundamental frequency f0 in Hz (excluding DC).
    , fftFundamentalMagV :: !Double
      -- ^ Fundamental peak voltage in Volts.
    , fftFundamentalMagDB :: !Double
      -- ^ Fundamental power in dBV.
    , fftTHDPct :: !Double
      -- ^ Total Harmonic Distortion in percent (%).
    , fftTHDDB :: !Double
      -- ^ Total Harmonic Distortion in dB.
    , fftSINADDB :: !Double
      -- ^ Signal-to-Noise-and-Distortion ratio in dB.
    , fftENOB :: !Double
      -- ^ Effective Number of Bits: (SINAD - 1.76) / 6.02.
    , fftSFDRDB :: !Double
      -- ^ Spurious-Free Dynamic Range in dB (f0 to largest harmonic).
    , fftVpp :: !Double
      -- ^ Time-domain peak-to-peak voltage ripple (Vmax - Vmin).
    , fftVrms :: !Double
      -- ^ True root-mean-square voltage over analysis window.
    , fftVdc :: !Double
      -- ^ Mean DC offset voltage over analysis window.
    , fftHarmonics :: ![(Int, Double, Double)]
      -- ^ Detected harmonic peaks: (harmonic order k, freq Hz, dBc).
    }
    deriving (Show, Eq)

-- | Complete output result of the transient FFT analysis pass.
data FFTResult = FFTResult
    { fftConfig :: !FFTConfig
      -- ^ Configuration used to execute this FFT.
    , fftSamplingRate :: !Double
      -- ^ Uniform resampled frequency fs in Hz.
    , fftDeltaFreq :: !Double
      -- ^ Frequency bin resolution df = fs / N in Hz.
    , fftBins :: ![SpectralBin]
      -- ^ Single-sided spectrum bins from DC (0 Hz) to Nyquist (fs/2).
    , fftMetrics :: !FFTMetrics
      -- ^ Computed time-domain and distortion metrics.
    }
    deriving (Show, Eq)
