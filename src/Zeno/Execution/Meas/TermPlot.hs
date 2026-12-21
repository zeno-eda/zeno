{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.Meas.TermPlot
-- Description : Terminal formatting and CSV export for transient measurements.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module formats transient measurement results into aligned ASCII tables
-- for console display and exports CSV data files.
module Zeno.Execution.Meas.TermPlot
    ( -- * Terminal Reporting
      printMeasSummary

      -- * CSV File Export
    , writeMeasCsv

      -- * String Formatters
    , formatMeasQueryName
    , formatMeasTarget
    , formatMeasUnit
    , formatMeasValue
    )
where

import Data.Foldable (mapM_)
import System.IO (IOMode (..), hPutStrLn, withFile)
import Text.Printf (printf)
import Prelude hiding (mapM, mapM_)

import Zeno.Execution.Meas.Types

-- | Format the human-readable description of a measurement query.
formatMeasQueryName :: MeasQuery -> String
formatMeasQueryName = \case
    MeasDelay _ _ _ _ -> "Propagation Delay"
    MeasRise _ mLo mHi -> case (mLo, mHi) of
        (Just lo, Just hi) -> printf "Rise Time (%.2fV-%.2fV)" lo hi
        _ -> "Rise Time (10%-90%)"
    MeasFall _ mHi mLo -> case (mHi, mLo) of
        (Just hi, Just lo) -> printf "Fall Time (%.2fV-%.2fV)" hi lo
        _ -> "Fall Time (90%-10%)"
    MeasWidth _ th -> printf "Pulse Width (@%.2fV)" th
    MeasPeriod _ _ -> "Period"
    MeasFreq _ _ -> "Frequency"
    MeasMax _ -> "Maximum (Vmax)"
    MeasMin _ -> "Minimum (Vmin)"
    MeasPP _ -> "Peak-to-Peak (Vpp)"
    MeasAvg _ -> "Average (Vavg)"
    MeasRMS _ -> "Root-Mean-Square (Vrms)"
    MeasInteg _ -> "Integral"
    MeasSettle _ mTol ->
        printf
            "Settling Time (±%.1f%%)"
            (maybe 2.0 id mTol)
    MeasOvershoot _ -> "Overshoot"

-- | Format the target signal or signal transition of a query.
formatMeasTarget :: MeasQuery -> String
formatMeasTarget = \case
    MeasDelay q1 _ q2 _ ->
        unQuantityName q1 ++ " -> " ++ unQuantityName q2
    MeasRise q _ _ -> unQuantityName q
    MeasFall q _ _ -> unQuantityName q
    MeasWidth q _ -> unQuantityName q
    MeasPeriod q _ -> unQuantityName q
    MeasFreq q _ -> unQuantityName q
    MeasMax q -> unQuantityName q
    MeasMin q -> unQuantityName q
    MeasPP q -> unQuantityName q
    MeasAvg q -> unQuantityName q
    MeasRMS q -> unQuantityName q
    MeasInteg q -> unQuantityName q
    MeasSettle q _ -> unQuantityName q
    MeasOvershoot q -> unQuantityName q

-- | Format unit symbol for display.
formatMeasUnit :: MeasUnit -> String
formatMeasUnit = \case
    UnitSeconds -> "s"
    UnitVolts -> "V"
    UnitHertz -> "Hz"
    UnitPercent -> "%"
    UnitVoltSeconds -> "V*s"
    UnitDimensionless -> ""

-- | Format a numeric scalar value with SI engineering notation suffix.
formatMeasValue :: Double -> MeasUnit -> String
formatMeasValue !val unit = case unit of
    UnitSeconds -> formatSeconds val
    UnitVolts -> formatVolts val
    UnitHertz -> formatFreq val
    UnitPercent -> printf "%.3f %%" val
    UnitVoltSeconds -> printf "%.4e V*s" val
    UnitDimensionless -> printf "%.4f" val
    where
        formatSeconds !t
            | abs t >= 1.0 = printf "%.4f s" t
            | abs t >= 1.0e-3 = printf "%.4f ms" (t * 1.0e3)
            | abs t >= 1.0e-6 = printf "%.4f us" (t * 1.0e6)
            | abs t >= 1.0e-9 = printf "%.4f ns" (t * 1.0e9)
            | abs t >= 1.0e-12 = printf "%.4f ps" (t * 1.0e12)
            | otherwise = printf "%.4e s" t

        formatVolts !v
            | abs v >= 1.0 = printf "%.4f V" v
            | abs v >= 1.0e-3 = printf "%.4f mV" (v * 1.0e3)
            | abs v >= 1.0e-6 = printf "%.4f uV" (v * 1.0e6)
            | otherwise = printf "%.4e V" v

        formatFreq !f
            | f >= 1.0e9 = printf "%.4f GHz" (f / 1.0e9)
            | f >= 1.0e6 = printf "%.4f MHz" (f / 1.0e6)
            | f >= 1.0e3 = printf "%.4f kHz" (f / 1.0e3)
            | otherwise = printf "%.4f Hz" f

-- | Print a formatted summary table of all measurement results to stdout.
printMeasSummary :: MeasConfig -> [MeasResult] -> IO ()
printMeasSummary _ [] = pure ()
printMeasSummary cfg results = do
    putStrLn ""
    putStrLn $ replicate 80 '='
    putStrLn " TRANSIENT WAVEFORM MEASUREMENTS"
    putStrLn $ replicate 80 '='
    case (measStartTime cfg, measStopTime cfg) of
        (Just t0, Just t1) ->
            printf " Time Window: %.4e s to %.4e s\n" t0 t1
        (Just t0, Nothing) ->
            printf " Time Window: from %.4e s to end\n" t0
        (Nothing, Just t1) ->
            printf " Time Window: start to %.4e s\n" t1
        (Nothing, Nothing) -> pure ()
    putStrLn $ replicate 80 '-'
    printf
        " %-26s | %-18s | %-18s | %s\n"
        ("Measurement" :: String)
        ("Target" :: String)
        ("Value" :: String)
        ("Raw / Status" :: String)
    putStrLn $ replicate 80 '-'
    mapM_ printRow results
    putStrLn $ replicate 80 '='
    where
        printRow res =
            let nameStr = formatMeasQueryName (mrQuery res)
                targStr = formatMeasTarget (mrQuery res)
             in case mrStatus res of
                    MeasSuccess ->
                        let valStr = formatMeasValue (mrValue res) (mrUnit res)
                            rawStr =
                                printf
                                    "%.4e %s"
                                    (mrValue res)
                                    (formatMeasUnit (mrUnit res))
                         in printf
                                " %-26s | %-18s | %-18s | %s\n"
                                nameStr
                                targStr
                                valStr
                                (rawStr :: String)
                    MeasFailed err ->
                        printf
                            " %-26s | %-18s | %-18s | FAILED: %s\n"
                            nameStr
                            targStr
                            ("--" :: String)
                            err

-- | Export all measurement results to a structured CSV file.
writeMeasCsv :: FilePath -> [MeasResult] -> IO ()
writeMeasCsv path results = withFile path WriteMode $ \h -> do
    hPutStrLn h "measurement,target,value,unit,status"
    mapM_ (writeRow h) results
    where
        writeRow h res =
            let nameStr = formatMeasQueryName (mrQuery res)
                targStr = formatMeasTarget (mrQuery res)
                unitStr = formatMeasUnit (mrUnit res)
                (valStr, statStr) = case mrStatus res of
                    MeasSuccess -> (printf "%.8e" (mrValue res), "SUCCESS")
                    MeasFailed err -> ("NaN", "FAILED: " ++ err)
                row =
                    nameStr
                        ++ ","
                        ++ targStr
                        ++ ","
                        ++ valStr
                        ++ ","
                        ++ unitStr
                        ++ ","
                        ++ statStr
             in hPutStrLn h row
