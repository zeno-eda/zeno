{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.DC.TermPlot
-- Description : Terminal plotting, reporting, and CSV export for DC sweep
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements ASCII transfer curve plotting, terminal summary
-- reporting, CSV data export, and transfer metrics extraction (thresholds,
-- maximum gain/slope, knee voltage, incremental resistance).
--
module Zeno.Execution.DC.TermPlot
    ( computeDCMetrics
    , writeDCCsv
    , printDCSummary
    , renderAsciiDCPlot
    )
where

import Data.Foldable (forM_)
import Data.List (foldl', intercalate)
import qualified Data.Map.Strict as Map
import System.IO (IOMode (WriteMode), hPutStrLn, withFile)
import Text.Printf (printf)

import Zeno.Execution.DC.Types
    ( DCConfig (..)
    , DCMetrics (..)
    , DCPoint (..)
    , DCResult (..)
    , DCSweepSpec (..)
    , QuantityName (..)
    )

-- | Extract DC transfer metrics (min, max, slope, knee, resistance)
-- for a signal.
computeDCMetrics :: [DCPoint] -> QuantityName -> DCMetrics
computeDCMetrics [] _ = DCMetrics 0.0 0.0 Nothing Nothing Nothing Nothing
computeDCMetrics pts sig =
    let pairs =
            [ (dcPrimaryVal p, Map.findWithDefault 0.0 sig (dcValues p))
            | p <- pts
            ]
        yVals = map snd pairs
     in case yVals of
            [] -> DCMetrics 0.0 0.0 Nothing Nothing Nothing Nothing
            (y0 : ys) ->
                let !minY = foldl' min y0 ys
                    !maxY = foldl' max y0 ys
                    !mSlope = findMaxSlope pairs
                    !mCross = findZeroCrossing pairs
                    !mKnee = findKneeVoltage pairs maxY
                    !mRon = case mSlope of
                        Just (slope, _)
                            | abs slope > 1.0e-12 ->
                                -- If output is current (small magnitude),
                                -- Ron = 1/slope
                                if maxY < 10.0 && abs slope > 0.01
                                    then Just (1.0 / slope)
                                    else Just slope
                        _ -> Nothing
                 in DCMetrics
                        { dcMinVal = minY
                        , dcMaxVal = maxY
                        , dcMaxSlope = mSlope
                        , dcZeroCrossing = mCross
                        , dcKneeVoltage = mKnee
                        , dcIncrementalResistance = mRon
                        }
    where
        findMaxSlope :: [(Double, Double)] -> Maybe (Double, Double)
        findMaxSlope ((x1, y1) : (x2, y2) : rest) =
            let !dx = x2 - x1
                !slope = if abs dx < 1.0e-15 then 0.0 else (y2 - y1) / dx
             in go rest x2 y2 slope x1 (abs slope)
            where
                go [] _ _ bestSlope atX _ = Just (bestSlope, atX)
                go ((xi, yi) : xs) xPrev yPrev bestSlope atX maxAbs
                    | abs dxi < 1.0e-15 = go xs xi yi bestSlope atX maxAbs
                    | abs curSlope > maxAbs =
                        go xs xi yi curSlope xPrev (abs curSlope)
                    | otherwise =
                        go xs xi yi bestSlope atX maxAbs
                    where
                        !dxi = xi - xPrev
                        !curSlope = (yi - yPrev) / dxi
        findMaxSlope _ = Nothing

        findZeroCrossing :: [(Double, Double)] -> Maybe Double
        findZeroCrossing ((x1, y1) : (x2, y2) : rest)
            | (y1 <= 0.0 && y2 >= 0.0) || (y1 >= 0.0 && y2 <= 0.0) =
                let !dy = y2 - y1
                    !alpha = if abs dy < 1.0e-15 then 0.5 else (-y1) / dy
                 in Just (x1 + alpha * (x2 - x1))
            | otherwise = findZeroCrossing ((x2, y2) : rest)
        findZeroCrossing _ = Nothing

        findKneeVoltage :: [(Double, Double)] -> Double -> Maybe Double
        findKneeVoltage pairs maxY
            | maxY > 1.0e-5 =
                -- Find first point reaching 10% of maximum or 1 mA conduction
                let threshold = min (0.1 * maxY) 1.0e-3
                    search [] = Nothing
                    search ((x, y) : rest)
                        | y >= threshold = Just x
                        | otherwise = search rest
                 in search pairs
            | otherwise = Nothing

-- | Write DC sweep results to a standard CSV file.
writeDCCsv
    :: FilePath
    -> [DCPoint]
    -> QuantityName
    -> Maybe QuantityName
    -> [QuantityName]
    -> IO ()
writeDCCsv filePath points primSrc secSrcOpt signals =
    withFile filePath WriteMode $ \h -> do
        let primName = unQuantityName primSrc
            secCol = case secSrcOpt of
                Just s -> [unQuantityName s]
                Nothing -> []
            sigCols = map unQuantityName signals
            headerCols = (primName : secCol) ++ sigCols
        hPutStrLn h (intercalate "," headerCols)
        forM_ points $ \p -> do
            let xStr = printf "%.6e" (dcPrimaryVal p)
                secStr = case dcSecondaryVal p of
                    Just v -> [printf "%.6e" v]
                    Nothing -> []
                valStrs = map (formatVal p) signals
                line = intercalate "," (xStr : secStr ++ valStrs)
            hPutStrLn h line
    where
        formatVal :: DCPoint -> QuantityName -> String
        formatVal p s = case Map.lookup s (dcValues p) of
            Just v -> printf "%.6e" v
            Nothing -> "0.0"

-- | Print a formatted summary report of DC sweep results to stdout.
printDCSummary :: DCConfig -> DCResult -> IO ()
printDCSummary cfg res = do
    putStrLn bannerSep
    putStrLn " ZENO VHDL-AMS DC PARAMETER SWEEP ANALYSIS"
    putStrLn bannerSep
    let prim = dcPrimarySweep cfg
        primName = unQuantityName (dcSource prim)
    printf " Swept Source:     %s\n" primName
    printf
        " Sweep Range:      %.3e -> %.3e (%d points)\n"
        (dcStart prim)
        (dcStop prim)
        (length (dcResultPoints res))
    case dcSecondarySweep cfg of
        Just sec ->
            printf
                " Secondary Sweep:  %s (%.3e -> %.3e)\n"
                (unQuantityName (dcSource sec))
                (dcStart sec)
                (dcStop sec)
        Nothing -> pure ()
    printf " Output File:      %s\n" (dcOutputFile cfg)
    putStrLn sectionSep
    putStrLn " Extracted Transfer Characteristics & Metrics:"
    putStrLn sectionSep
    forM_ (Map.toList (dcResultMetrics res)) $ \(sig, m) -> do
        putStrLn $ " Signal: " ++ unQuantityName sig
        printf "   Min Value:                 %+.4e\n" (dcMinVal m)
        printf "   Max Value:                 %+.4e\n" (dcMaxVal m)
        case dcMaxSlope m of
            Just (slope, atX) ->
                printf
                    "   Max Gain / Slope:          %+.4e (at %s = %+.3e)\n"
                    slope
                    primName
                    atX
            Nothing -> pure ()
        case dcZeroCrossing m of
            Just zc ->
                printf "   Threshold / Zero Crossing: %+.4e\n" zc
            Nothing -> pure ()
        case dcKneeVoltage m of
            Just kv ->
                printf "   Turn-On / Knee Voltage:    %+.4e\n" kv
            Nothing -> pure ()
        case dcIncrementalResistance m of
            Just ron ->
                printf "   Incremental Resistance:    %.2f Ohms\n" ron
            Nothing -> pure ()
    putStrLn bannerSep
    where
        bannerSep = replicate 80 '='
        sectionSep = replicate 80 '-'

-- | Render a compact ASCII transfer curve in the terminal.
renderAsciiDCPlot :: [DCPoint] -> QuantityName -> QuantityName -> IO ()
renderAsciiDCPlot [] _ _ = pure ()
renderAsciiDCPlot pts primSrc sig = do
    putStrLn $
        "\n--- ASCII DC Transfer Curve ["
            ++ unQuantityName sig
            ++ " vs "
            ++ unQuantityName primSrc
            ++ "] ---"
    let pairs =
            [ (dcPrimaryVal p, Map.findWithDefault 0.0 sig (dcValues p))
            | p <- pts
            ]
        yVals = map snd pairs
    case yVals of
        [] -> pure ()
        (y0 : ys) -> do
            let minY = foldl' min y0 ys
                maxY = foldl' max y0 ys
                rangeY = max 1.0e-12 (maxY - minY)
                plotWidth = 50
                stepCount = max 1 (length pairs `div` 25)
                sampled =
                    [ p
                    | (i, p) <- zip [0 ..] pairs
                    , i `mod` stepCount == 0
                    ]
            forM_ sampled $ \(x, y) -> do
                let norm = (y - minY) / rangeY
                    barLen = max 1 (round (norm * fromIntegral plotWidth))
                    bar = replicate barLen '*'
                printf "%10.3e | %10.3e | %s\n" x y bar
            putStrLn ""
