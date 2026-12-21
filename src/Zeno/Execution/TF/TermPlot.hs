{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.TF.TermPlot
-- Description : ASCII summary formatting and CSV export for DC TF analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Formats small-signal DC transfer function gain, input resistance, and
-- output resistance as a terminal summary report and optional CSV file.
--
module Zeno.Execution.TF.TermPlot
    ( printTFSummary
    , writeTFCsv
    , formatResistance
    , formatGainValue
    )
where

import System.IO (IOMode (WriteMode), hPutStrLn, withFile)
import Text.Printf (printf)

import Zeno.Execution.AC.Types (QuantityName (..))
import Zeno.Execution.TF.Types
    ( TFResult (..)
    , TFStatus (..)
    , openCircuitResistance
    )

-- | Format resistance in engineering Ohms with open-circuit detection.
formatResistance :: Double -> String
formatResistance !r
    | r >= 0.5 * openCircuitResistance = "Open Circuit (> 1.0e20 Ohms)"
    | absR >= 1.0e9 = printf "%.4f GOhms" (r / 1.0e9)
    | absR >= 1.0e6 = printf "%.4f MOhms" (r / 1.0e6)
    | absR >= 1.0e3 = printf "%.4f kOhms" (r / 1.0e3)
    | absR >= 1.0 = printf "%.4f Ohms" r
    | absR >= 1.0e-3 = printf "%.4f mOhms" (r * 1.0e3)
    | otherwise = printf "%.4e Ohms" r
    where
        absR = abs r

-- | Format transfer gain with magnitude and optional decibel representation.
formatGainValue :: Double -> String -> String
formatGainValue !gain unit
    | unit == "V/V" || unit == "A/A" =
        let absG = abs gain
            dbStr =
                if absG > 1.0e-30
                    then printf "  (%.2f dB)" (20.0 * logBase 10 absG)
                    else "  (-inf dB)"
         in printf "%.6e %s%s" gain unit dbStr
    | otherwise = printf "%.6e %s" gain unit

-- | Print formatted terminal summary of DC small-signal transfer function.
printTFSummary :: TFResult -> IO ()
printTFSummary res = do
    let bar = replicate 80 '='
        sep = replicate 80 '-'
    putStrLn ""
    putStrLn bar
    putStrLn " SMALL-SIGNAL DC TRANSFER FUNCTION (.tf)"
    putStrLn bar
    printf " Output Quantity      : %s\n" (unQuantityName (tfResOutput res))
    printf " Input Stimulus       : %s\n" (unQuantityName (tfResInput res))
    putStrLn sep
    case tfResStatus res of
        TFFailed err -> do
            printf " Status               : FAILED (%s)\n" err
            putStrLn bar
        TFSuccess -> do
            printf
                " DC Transfer Gain     : %s\n"
                (formatGainValue (tfResGain res) (tfResGainUnit res))
            printf
                " Input Resistance     : %.6e Ohms  (%s)\n"
                (tfResInputZ res)
                (formatResistance (tfResInputZ res))
            printf
                " Output Resistance    : %.6e Ohms  (%s)\n"
                (tfResOutputZ res)
                (formatResistance (tfResOutputZ res))
            putStrLn bar

-- | Export DC small-signal transfer function metrics to a CSV file.
writeTFCsv :: FilePath -> TFResult -> IO ()
writeTFCsv path res = withFile path WriteMode $ \h -> do
    hPutStrLn
        h
        "output_qty,input_src,transfer_gain,gain_unit,\
        \input_resistance_ohms,output_resistance_ohms,status"
    let statusStr = case tfResStatus res of
            TFSuccess -> "SUCCESS"
            TFFailed msg -> "FAILED: " ++ msg
    hPutStrLn h $
        printf
            "%s,%s,%.8e,%s,%.8e,%.8e,%s"
            (unQuantityName (tfResOutput res))
            (unQuantityName (tfResInput res))
            (tfResGain res)
            (tfResGainUnit res)
            (tfResInputZ res)
            (tfResOutputZ res)
            statusStr
