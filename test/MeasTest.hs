{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : MeasTest
-- Description : Unit test suite for automated transient waveform measurements.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module verifies the mathematical correctness, crossing interpolation
-- precision, exact continuous integration, and step-response control metrics
-- of the Zeno transient measurement engine.
module MeasTest
    ( runMeasTests
    )
where

import qualified Data.Map.Strict as Map
import Text.Printf (printf)

import Zeno.Execution.Meas
import Zeno.Execution.Meas.Types

-- | Main entry point executing all measurement unit tests.
runMeasTests :: IO [Bool]
runMeasTests = do
    putStrLn ""
    putStrLn "=== Running Transient Measurement Tests ==="
    results <-
        sequence
            [ testCrossingInterpolation
            , testPropagationDelay
            , testRiseFallExponential
            , testContinuousRMSAndAverage
            , testPulseWidthPeriodFreq
            , testSettlingAndOvershoot
            ]
    let passed = length (filter id results)
        total = length results
    putStrLn $
        "Measurement Tests Passed: " ++ show passed ++ " / " ++ show total
    pure results

-- | Helper evaluating a test condition and printing PASS / FAIL.
reportTest :: String -> Bool -> IO Bool
reportTest name passed = do
    if passed
        then putStrLn $ "PASS: " ++ name
        else putStrLn $ "FAIL: " ++ name
    pure passed

-- | 1. Verify sub-time-step linear crossing interpolation on ramps.
testCrossingInterpolation :: IO Bool
testCrossingInterpolation = do
    -- y(t) = 2.0 * t passing through (0.0, 0.0) and (1.0, 2.0)
    let pts = [(0.0, 0.0), (1.0, 2.0)]
        crossings = findLevelCrossings 1.0 EdgeRising pts
        pass1 = case crossings of
            [t] -> abs (t - 0.5) < 1.0e-12
            _ -> False
        specOut = CrossingSpec 3.0 EdgeRising 1
        pass2 = case findNthCrossing specOut pts of
            Left _ -> True
            Right _ -> False
    reportTest "Sub-Step Linear Crossing Interpolation" (pass1 && pass2)

-- | 2. Verify propagation delay between phase-shifted signals.
testPropagationDelay :: IO Bool
testPropagationDelay = do
    -- trig crosses 2.5V at t = 1.0 ns
    let trajTrig = [(0.0, 0.0), (1.0e-9, 2.5), (2.0e-9, 5.0)]
        -- targ crosses 2.5V at t = 3.5 ns (delay = 2.5 ns)
        trajTarg = [(0.0, 0.0), (3.0e-9, 1.25), (4.0e-9, 3.75)]
        trajMap =
            Map.fromList
                [ (QuantityName "v_in", trajTrig)
                , (QuantityName "v_out", trajTarg)
                ]
        q =
            MeasDelay
                (QuantityName "v_in")
                (defaultCrossingSpec 2.5)
                (QuantityName "v_out")
                (defaultCrossingSpec 2.5)
        res = evalMeasurementQuery trajMap q
        expectedDelay = 2.5e-9
        err = abs (mrValue res - expectedDelay)
    reportTest
        "Propagation Delay (tpd)"
        (mrStatus res == MeasSuccess && err < 1.0e-14)

-- | 3. Verify exact 10%-90% rise time on an analytical exponential RC step:
-- y(t) = 1.0 - exp(-t / tau), tau = 10 ns.
-- Analytical rise time: tau * ln(9) = 10 ns * 2.197224577 = 21.9722 ns.
testRiseFallExponential :: IO Bool
testRiseFallExponential = do
    let tau = 10.0e-9 :: Double
        tEnd = 100.0e-9 :: Double
        nPts = 200
        dt = tEnd / fromIntegral (nPts - 1)
        stepTraj =
            [ (t, 1.0 - exp (-t / tau))
            | i <- [0 .. nPts - 1]
            , let !t = fromIntegral i * dt
            ]
        trajMap = Map.singleton (QuantityName "v_step") stepTraj
        qRise = MeasRise (QuantityName "v_step") Nothing Nothing
        resRise = evalMeasurementQuery trajMap qRise
        expectedRise = tau * log 9.0
        relErr = abs (mrValue resRise - expectedRise) / expectedRise
    reportTest
        "Rise Time on Analytical Exponential Step"
        (mrStatus resRise == MeasSuccess && relErr < 1.0e-3)

-- | 4. Verify continuous non-uniform trapezoidal integration and exact
-- continuous RMS on a calibrated sine wave:
-- y(t) = A * sin(2*pi*f*t), A = 2.0 V, f = 100 Hz, T = 10 ms.
-- Over one complete cycle:
-- Average = 0.0 V, RMS = A / sqrt(2) = 2.0 / sqrt(2) = 1.41421356 V.
testContinuousRMSAndAverage :: IO Bool
testContinuousRMSAndAverage = do
    let freq = 100.0 :: Double
        period = 1.0 / freq
        nPts = 500
        dt = period / fromIntegral nPts
        sineTraj =
            [ (t, 2.0 * sin (2.0 * pi * freq * t))
            | i <- [0 .. nPts]
            , let !t = fromIntegral i * dt
            ]
        trajMap = Map.singleton (QuantityName "v_sine") sineTraj
        qAvg = MeasAvg (QuantityName "v_sine")
        qRMS = MeasRMS (QuantityName "v_sine")
        resAvg = evalMeasurementQuery trajMap qAvg
        resRMS = evalMeasurementQuery trajMap qRMS
        expectedRMS = 2.0 / sqrt 2.0
        avgPass = abs (mrValue resAvg) < 1.0e-3
        rmsErr = abs (mrValue resRMS - expectedRMS) / expectedRMS
        rmsPass = rmsErr < 1.0e-3
    reportTest
        "Analytical Continuous RMS and Average"
        ( mrStatus resAvg == MeasSuccess
            && mrStatus resRMS == MeasSuccess
            && avgPass
            && rmsPass
        )

-- | 5. Verify pulse width, oscillation period, and frequency on pulse train.
testPulseWidthPeriodFreq :: IO Bool
testPulseWidthPeriodFreq = do
    -- Pulse train: 10 MHz (T = 100 ns, 50% duty cycle, Width = 50 ns)
    let pulseTraj =
            [ (0.0, 0.0)
            , (10.0e-9, 0.0)
            , (10.0e-9, 5.0) -- rising edge 1
            , (60.0e-9, 5.0)
            , (60.0e-9, 0.0) -- falling edge 1
            , (110.0e-9, 0.0)
            , (110.0e-9, 5.0) -- rising edge 2
            , (160.0e-9, 5.0)
            , (160.0e-9, 0.0) -- falling edge 2
            , (210.0e-9, 0.0)
            ]
        trajMap = Map.singleton (QuantityName "v_pulse") pulseTraj
        qWidth = MeasWidth (QuantityName "v_pulse") 2.5
        qPeriod = MeasPeriod (QuantityName "v_pulse") (Just 2.5)
        qFreq = MeasFreq (QuantityName "v_pulse") (Just 2.5)
        resWidth = evalMeasurementQuery trajMap qWidth
        resPeriod = evalMeasurementQuery trajMap qPeriod
        resFreq = evalMeasurementQuery trajMap qFreq
        wPass = abs (mrValue resWidth - 50.0e-9) < 1.0e-12
        pPass = abs (mrValue resPeriod - 100.0e-9) < 1.0e-12
        fPass = abs (mrValue resFreq - 10.0e6) < 1.0e-3
    reportTest
        "Pulse Width, Period and Frequency"
        ( mrStatus resWidth == MeasSuccess
            && mrStatus resPeriod == MeasSuccess
            && mrStatus resFreq == MeasSuccess
            && wPass
            && pPass
            && fPass
        )

-- | 6. Verify settling time and overshoot on underdamped response.
testSettlingAndOvershoot :: IO Bool
testSettlingAndOvershoot = do
    -- Step response with 20% peak overshoot settling to 1.0 V
    let underdampedTraj =
            [ (0.0, 0.0)
            , (10.0e-9, 0.8)
            , (20.0e-9, 1.2) -- 20% peak overshoot
            , (30.0e-9, 0.95)
            , (40.0e-9, 1.01) -- inside +-2% band (0.98 - 1.02)
            , (50.0e-9, 1.00)
            , (60.0e-9, 1.00)
            ]
        trajMap = Map.singleton (QuantityName "v_step") underdampedTraj
        qOver = MeasOvershoot (QuantityName "v_step")
        qSettle = MeasSettle (QuantityName "v_step") (Just 2.0)
        resOver = evalMeasurementQuery trajMap qOver
        resSettle = evalMeasurementQuery trajMap qSettle
        overPass = abs (mrValue resOver - 20.0) < 0.1
        settlePass = abs (mrValue resSettle - 35.0e-9) < 1.0e-10
    reportTest
        "Settling Time and Overshoot"
        ( mrStatus resOver == MeasSuccess
            && mrStatus resSettle == MeasSuccess
            && overPass
            && settlePass
        )
