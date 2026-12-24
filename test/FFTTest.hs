{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : FFTTest
-- Description : Unit test suite for Transient FFT & Spectral Distortion Engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Rigorously validates Cooley-Tukey radix-2 FFT, non-uniform resampling,
-- windowing coherent gain, and harmonic distortion (THD/SINAD/ENOB) extraction.
module FFTTest
    ( runFFTTests
    )
where

import Data.List (foldl')
import Data.Traversable (forM)
import Text.Printf (printf)

import Zeno.Execution.FFT
    ( applyWindow
    , bitReverse
    , computeSpectrum
    , resampleUniformly
    , runRadix2FFT
    , toPowerOf2
    )
import Zeno.Execution.FFT.Types
    ( FFTConfig (..)
    , FFTMetrics (..)
    , FFTResult (..)
    , QuantityName (..)
    , SpectralBin (..)
    , WindowType (..)
    )

-- | Run all FFT unit tests and return a list of pass/fail booleans.
runFFTTests :: IO [Bool]
runFFTTests = do
    putStrLn "\n=== Running Transient FFT & Spectral Distortion Tests ==="
    r1 <- testBitReversal
    r2 <- testPowerOf2
    r3 <- testUnitImpulse
    r4 <- testWindowCoherentGain
    r5 <- testResamplingLinearity
    r6 <- testPureSineTone
    r7 <- testSyntheticTHD
    let results = [r1, r2, r3, r4, r5, r6, r7]
    printf
        "FFT Tests Passed: %d / %d\n"
        (length (filter id results))
        (length results)
    pure results

-- | Verify bit reversal integer permutation.
testBitReversal :: IO Bool
testBitReversal = do
    let p1 = bitReverse 3 1 == 4 -- 001_2 -> 100_2
        p2 = bitReverse 3 6 == 3 -- 110_2 -> 011_2
        p3 = bitReverse 4 1 == 8 -- 0001_2 -> 1000_2
        p4 = bitReverse 4 12 == 3 -- 1100_2 -> 0011_2
        pass = p1 && p2 && p3 && p4
    reportTest "Bit-Reversal Permutation" pass
    pure pass

-- | Verify power of 2 rounding.
testPowerOf2 :: IO Bool
testPowerOf2 = do
    let p1 = toPowerOf2 1000 == 512
        p2 = toPowerOf2 1024 == 1024
        p3 = toPowerOf2 2047 == 1024
        p4 = toPowerOf2 2048 == 2048
        p5 = toPowerOf2 1 == 2
        pass = p1 && p2 && p3 && p4 && p5
    reportTest "Power of 2 Clamping" pass
    pure pass

-- | A unit impulse delta[n] must produce flat unity magnitude across all bins.
testUnitImpulse :: IO Bool
testUnitImpulse = do
    let n = 64
        impulse = 1.0 : replicate (n - 1) 0.0
    (reals, imags) <- runRadix2FFT impulse
    let mags = [sqrt (r * r + i * i) | (r, i) <- zip reals imags]
        maxErr = foldl' (\acc m -> max acc (abs (m - 1.0))) 0.0 mags
        pass = maxErr < 1.0e-12
    reportTest "Unit Impulse Flat Spectrum" pass
    pure pass

-- | Verify window coherent gains match theoretical sums.
testWindowCoherentGain :: IO Bool
testWindowCoherentGain = do
    let n = 1024
        ones = replicate n 1.0
        (_, s1Rect) = applyWindow WinRectangular n ones
        (_, s1Hann) = applyWindow WinHann n ones
        (_, s1Hamm) = applyWindow WinHamming n ones
        -- Rect: sum = N = 1024
        p1 = abs (s1Rect - 1024.0) < 1.0e-9
        -- Hann: average value is 0.5 -> sum ~ (N - 1) * 0.5
        pHannAvg = s1Hann / fromIntegral n
        p2 = abs (pHannAvg - 0.5) < 0.01
        -- Hamming: average value is 0.54
        pHammAvg = s1Hamm / fromIntegral n
        p3 = abs (pHammAvg - 0.54) < 0.01
        pass = p1 && p2 && p3
    reportTest "Window Coherent Gain Normalization" pass
    pure pass

-- | Non-uniform resampling must preserve linear ramps exactly.
testResamplingLinearity :: IO Bool
testResamplingLinearity = do
    -- Non-uniform samples of y = 3*t + 2
    let nonUniform =
            [ (0.00, 2.00)
            , (0.05, 2.15)
            , (0.20, 2.60)
            , (0.50, 3.50)
            , (0.85, 4.55)
            , (1.00, 5.00)
            ]
        nPts = 11
        resampled = resampleUniformly 0.0 1.0 nPts nonUniform
        expected = [2.0 + 3.0 * (fromIntegral k / 10.0) | k <- [0 .. 10]]
        maxDiff =
            foldl' max 0.0 [abs (y - e) | (y, e) <- zip resampled expected]
        pass = maxDiff < 1.0e-12
    reportTest "Non-Uniform Resampling Linearity" pass
    pure pass

-- | Verify frequency and amplitude extraction on a pure sine tone.
testPureSineTone :: IO Bool
testPureSineTone = do
    let f0Nominal = 1000.0 -- 1 kHz
        vNominal = 2.5 -- 2.5 V peak
        tEnd = 0.02 -- 20 ms (20 cycles)
        nSamples = 500
        -- Non-uniform time steps simulating adaptive solver
        raw =
            [ let t = fromIntegral i * (tEnd / fromIntegral (nSamples - 1))
                  y = vNominal * sin (2.0 * pi * f0Nominal * t)
               in (t, y)
            | i <- [0 .. nSamples - 1]
            ]
        cfg =
            FFTConfig
                { fftTargetSignal = QuantityName "v_test"
                , fftStartTime = Just 0.0
                , fftStopTime = Just tEnd
                , fftNumPoints = 1024
                , fftWindow = WinHann
                , fftOutputFile = "test_pure_sine.csv"
                }
    res <- computeSpectrum cfg 0.0 tEnd raw
    let m = fftMetrics res
        fMeasured = fftFundamentalFreq m
        vMeasured = fftFundamentalMagV m
        thdMeasured = fftTHDPct m
        freqErr = abs (fMeasured - f0Nominal)
        ampErr = abs (vMeasured - vNominal) / vNominal * 100.0
        pass = freqErr <= 60.0 && ampErr <= 2.0 && thdMeasured <= 0.5
    reportTest "Pure Sine Tone (f0 & Amplitude Detection)" pass
    pure pass

-- | Verify analytical THD on a synthetic multi-tone signal.
testSyntheticTHD :: IO Bool
testSyntheticTHD = do
    -- y(t) = 1.0 * sin(2*pi*1000*t) + 0.10 * sin(2*pi*2000*t)
    --        + 0.05 * sin(2*pi*3000*t)
    -- Analytical THD = sqrt(0.10^2 + 0.05^2) / 1.0 = sqrt(0.0125) = 11.1803%
    let f0 = 1000.0
        tEnd = 0.05 -- 50 ms
        nSamples = 1000
        raw =
            [ let t = fromIntegral i * (tEnd / fromIntegral (nSamples - 1))
                  y =
                    1.0 * sin (2.0 * pi * f0 * t)
                        + 0.10 * sin (2.0 * pi * 2.0 * f0 * t)
                        + 0.05 * sin (2.0 * pi * 3.0 * f0 * t)
               in (t, y)
            | i <- [0 .. nSamples - 1]
            ]
        cfg =
            FFTConfig
                { fftTargetSignal = QuantityName "v_harm"
                , fftStartTime = Just 0.0
                , fftStopTime = Just tEnd
                , fftNumPoints = 2048
                , fftWindow = WinFlatTop
                , fftOutputFile = "test_harmonics.csv"
                }
    res <- computeSpectrum cfg 0.0 tEnd raw
    let m = fftMetrics res
        measuredTHD = fftTHDPct m
        targetTHD = 11.1803
        thdErr = abs (measuredTHD - targetTHD)
        pass = thdErr <= 0.5
    reportTest "Synthetic Harmonic Distortion (THD Analytical Match)" pass
    pure pass

-- | Helper to print PASS/FAIL status.
reportTest :: String -> Bool -> IO ()
reportTest name pass =
    if pass
        then printf "PASS: %s\n" name
        else printf "FAIL: %s\n" name
