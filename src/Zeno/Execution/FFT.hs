{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.FFT
-- Description : Transient waveform FFT & harmonic distortion engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Pure Haskell Cooley-Tukey radix-2 FFT engine, non-uniform to uniform
-- resampling, windowing functions, and spectral analysis for IEEE 1076.1
-- VHDL-AMS transient waveforms.
module Zeno.Execution.FFT
    ( -- * High-Level Execution
      runFFTAnalysis
    , computeSpectrum

      -- * Core Mathematical Algorithms
    , resampleUniformly
    , applyWindow
    , runRadix2FFT
    , bitReverse
    , toPowerOf2
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Foldable (forM_)
import Data.List (foldl')
import Data.Traversable (forM)
import Text.Printf (printf)

import Zeno.Execution.FFT.TermPlot
    ( computeFFTMetrics
    , printFFTSummary
    , renderAsciiSpectrumPlot
    , writeFFTCsv
    )
import Zeno.Execution.FFT.Types
    ( Decibels (..)
    , FFTConfig (..)
    , FFTMetrics (..)
    , FFTResult (..)
    , FrequencyHz (..)
    , QuantityName (..)
    , SampleCount (..)
    , SpectralBin (..)
    , TimeSeconds (..)
    , VoltageVolts (..)
    , WindowType (..)
    )

-- | Execute transient FFT analysis on a raw (time, value) trajectory.
runFFTAnalysis
    :: FFTConfig
    -> [(Double, Double)]
    -> Bool
    -> IO FFTResult
runFFTAnalysis cfg rawSamples isAsciiWave = do
    let QuantityName sigName = fftTargetSignal cfg
    putStrLn ""
    putStrLn "============================================================"
    printf "  Zeno VHDL-AMS Transient FFT Analysis: %s\n" sigName
    putStrLn "============================================================"

    -- 1. Determine time bounds
    let (tMinRaw, tMaxRaw) =
            case rawSamples of
                [] -> (0.0, 1.0e-3)
                ((t0, _) : rest) ->
                    let !tMin = foldl' (\acc (t, _) -> min acc t) t0 rest
                        !tMax = foldl' (\acc (t, _) -> max acc t) t0 rest
                     in (tMin, tMax)
        tStart = maybe tMinRaw id (fftStartTime cfg)
        tStop = maybe tMaxRaw id (fftStopTime cfg)

    printf
        "[1/3] Slicing & Resampling Window [%.3e s to %.3e s]...\n"
        tStart
        tStop

    -- 2. Compute spectrum and metrics
    result <- computeSpectrum cfg tStart tStop rawSamples

    -- 3. Export CSV and print summary
    printf "[2/3] Writing Spectral CSV to: %s\n" (fftOutputFile cfg)
    writeFFTCsv (fftOutputFile cfg) result

    printf
        "[3/3] Analysis Complete (%d bins, f0 = %.3e Hz, THD = %.3f%%)\n"
        (length (fftBins result))
        (fftFundamentalFreq (fftMetrics result))
        (fftTHDPct (fftMetrics result))

    printFFTSummary result

    when isAsciiWave $
        renderAsciiSpectrumPlot result

    pure result

-- | Resample, apply window, compute FFT, and extract metrics.
computeSpectrum
    :: FFTConfig
    -> Double
    -> Double
    -> [(Double, Double)]
    -> IO FFTResult
computeSpectrum cfg tStart tStop rawSamples = do
    let nRaw = max 4 (fftNumPoints cfg)
        nPts = toPowerOf2 nRaw
        deltaT = max 1.0e-15 (tStop - tStart) / fromIntegral (nPts - 1)
        fs = 1.0 / deltaT
        deltaF = fs / fromIntegral nPts

    -- 1. Uniform resampling
    let unwindowed = resampleUniformly tStart tStop nPts rawSamples

    -- 2. Apply windowing function
    let (windowed, coherentGain) = applyWindow (fftWindow cfg) nPts unwindowed

    -- 3. Run Cooley-Tukey Radix-2 FFT
    (reals, imags) <- runRadix2FFT windowed

    -- 4. Compute single-sided spectrum bins (k = 0 .. nPts / 2)
    let numBins = nPts `div` 2 + 1
        gainNorm = max 1.0e-12 coherentGain
        bins =
            [ let !freq = fromIntegral k * deltaF
                  !re = maybe 0.0 id (lookupAt k reals)
                  !im = maybe 0.0 id (lookupAt k imags)
                  !rawMag = sqrt (re * re + im * im)
                  -- DC and Nyquist are unscaled; AC bins scaled by 2 / S1
                  !scale =
                    if k == 0 || k == nPts `div` 2
                        then 1.0 / gainNorm
                        else 2.0 / gainNorm
                  !vPk = rawMag * scale
                  !vDB = 20.0 * logBase 10 (max 1.0e-15 vPk)
                  !phase = atan2 im re
               in SpectralBin freq vPk vDB phase
            | k <- [0 .. numBins - 1]
            ]

    -- 5. Extract comprehensive metrics
    let metrics = computeFFTMetrics unwindowed bins deltaF

    pure $
        FFTResult
            { fftConfig = cfg{fftNumPoints = nPts}
            , fftSamplingRate = fs
            , fftDeltaFreq = deltaF
            , fftBins = bins
            , fftMetrics = metrics
            }
    where
        lookupAt idx xs =
            case drop idx xs of
                (x : _) -> Just x
                [] -> Nothing

-- | Resample a non-uniform (time, value) series onto N uniform time points.
resampleUniformly
    :: Double
    -> Double
    -> Int
    -> [(Double, Double)]
    -> [Double]
resampleUniformly _ _ nPts [] = replicate nPts 0.0
resampleUniformly tStart tStop nPts samples =
    let deltaT = max 1.0e-15 (tStop - tStart) / fromIntegral (max 1 (nPts - 1))
        uniformTimes =
            [ tStart + fromIntegral k * deltaT
            | k <- [0 .. nPts - 1]
            ]
     in interpolateSeries samples uniformTimes
    where
        interpolateSeries :: [(Double, Double)] -> [Double] -> [Double]
        interpolateSeries [] ts = replicate (length ts) 0.0
        interpolateSeries [(t0, v0)] ts = replicate (length ts) v0
        interpolateSeries allSamps@((t0, v0) : _) ts =
            let walk _ [] = []
                walk [] (t : restT) = v0 : walk [] restT
                walk [(tEnd, vEnd)] (t : restT) = vEnd : walk [(tEnd, vEnd)] restT
                walk curSamps@((tA, vA) : (tB, vB) : sRest) curTs@(t : restT)
                    | t < tA = vA : walk curSamps restT
                    | t >= tA && t <= tB =
                        let spanT = max 1.0e-15 (tB - tA)
                            alpha = (t - tA) / spanT
                            y = vA + alpha * (vB - vA)
                         in y : walk curSamps restT
                    | otherwise = walk ((tB, vB) : sRest) curTs
             in walk allSamps ts

-- | Apply window function and compute coherent gain S1 = sum(w[n]).
applyWindow :: WindowType -> Int -> [Double] -> ([Double], Double)
applyWindow winType nPts samples =
    let n = max 1 nPts
        denom = fromIntegral (max 1 (n - 1))
        weights =
            [ case winType of
                WinRectangular -> 1.0
                WinHann ->
                    0.5 * (1.0 - cos (2.0 * pi * fromIntegral i / denom))
                WinHamming ->
                    0.54 - 0.46 * cos (2.0 * pi * fromIntegral i / denom)
                WinBlackman ->
                    0.42
                        - 0.5 * cos (2.0 * pi * fromIntegral i / denom)
                        + 0.08 * cos (4.0 * pi * fromIntegral i / denom)
                WinFlatTop ->
                    0.21557895
                        - 0.41663158 * cos (2.0 * pi * fromIntegral i / denom)
                        + 0.277263158 * cos (4.0 * pi * fromIntegral i / denom)
                        - 0.083578947 * cos (6.0 * pi * fromIntegral i / denom)
                        + 0.006947368 * cos (8.0 * pi * fromIntegral i / denom)
            | i <- [0 .. n - 1]
            ]
        !s1 = foldl' (+) 0.0 weights
        windowed =
            [ y * w
            | (y, w) <- zip samples weights
            ]
     in (windowed, s1)

-- | Pure Haskell In-Place Cooley-Tukey Radix-2 DIT FFT.
runRadix2FFT :: [Double] -> IO ([Double], [Double])
runRadix2FFT inputSamples = do
    let !nRaw = length inputSamples
        !nPts = toPowerOf2 nRaw
        !samples = take nPts (inputSamples ++ repeat 0.0)
        !numBits = round (logBase 2 (fromIntegral nPts) :: Double) :: Int

    -- 1. Allocate unboxed real and imaginary arrays
    reArr <- newArray (0, nPts - 1) 0.0 :: IO (IOUArray Int Double)
    imArr <- newArray (0, nPts - 1) 0.0 :: IO (IOUArray Int Double)

    -- 2. Populate and perform bit-reversal reordering
    forM_ (zip [0 .. nPts - 1] samples) $ \(i, val) ->
        writeArray reArr i val

    forM_ [0 .. nPts - 1] $ \i -> do
        let !j = bitReverse numBits i
        when (i < j) $ do
            uRe <- readArray reArr i
            vRe <- readArray reArr j
            writeArray reArr i vRe
            writeArray reArr j uRe

    -- 3. Butterfly stages (len = 2, 4, 8, ... N)
    let butterflyStage :: Int -> IO ()
        butterflyStage len = do
            let half = len `div` 2
                angle = -2.0 * pi / fromIntegral len
            forM_ [0, len .. nPts - len] $ \i -> do
                forM_ [0 .. half - 1] $ \j -> do
                    let !theta = angle * fromIntegral j
                        !wRe = cos theta
                        !wIm = sin theta
                    uRe <- readArray reArr (i + j)
                    uIm <- readArray imArr (i + j)
                    vRe <- readArray reArr (i + j + half)
                    vIm <- readArray imArr (i + j + half)
                    let !tRe = wRe * vRe - wIm * vIm
                        !tIm = wRe * vIm + wIm * vRe
                    writeArray reArr (i + j) (uRe + tRe)
                    writeArray imArr (i + j) (uIm + tIm)
                    writeArray reArr (i + j + half) (uRe - tRe)
                    writeArray imArr (i + j + half) (uIm - tIm)

    let runStages :: Int -> IO ()
        runStages len
            | len > nPts = pure ()
            | otherwise = do
                butterflyStage len
                runStages (len * 2)

    runStages 2

    -- 4. Extract final values
    finalRe <- forM [0 .. nPts - 1] (readArray reArr)
    finalIm <- forM [0 .. nPts - 1] (readArray imArr)
    pure (finalRe, finalIm)

-- | Reverse the lower @numBits@ bits of an integer.
bitReverse :: Int -> Int -> Int
bitReverse numBits val = foldl' step 0 [0 .. numBits - 1]
    where
        step !acc !b =
            let bit = (val `shiftR` b) .&. 1
             in (acc `shiftL` 1) .|. bit

-- | Nearest power of 2 less than or equal to n (minimum 2).
toPowerOf2 :: Int -> Int
toPowerOf2 n
    | n <= 2 = 2
    | otherwise =
        let p = floor (logBase 2 (fromIntegral n) :: Double) :: Int
         in 2 ^ p
