-- |
-- Module      : Zeno.Execution.AC.TermPlot
-- Description : Terminal plotting, reporting, and CSV export for AC analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements ASCII Bode plotting, terminal summary reporting,
-- CSV data export, and small-signal metrics extraction (cutoff frequency,
-- phase margin, gain margin).
--
module Zeno.Execution.AC.TermPlot
    ( computeACMetrics
    , writeACCsv
    , printACSummary
    , renderAsciiBodePlot
    )
where

import Data.Complex (Complex (..), magnitude)
import Data.Foldable (forM_)
import Data.List (foldl', intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import System.IO (IOMode (WriteMode), hPutStrLn, withFile)
import Text.Printf (printf)

import Zeno.Execution.AC.Types
    ( ACConfig (..)
    , ACMetrics (..)
    , ACPoint (..)
    , ACResult (..)
    , Decibels (..)
    , FreqHz (..)
    , PhaseDegrees (..)
    , QuantityName (..)
    , RollOffSlope (..)
    )

-- | Extract small-signal metrics (DC gain, -3dB bandwidth, phase margin)
-- for an output quantity.
computeACMetrics :: [ACPoint] -> QuantityName -> ACMetrics
computeACMetrics [] _ =
    ACMetrics (Decibels 0.0) Nothing Nothing Nothing Nothing Nothing
computeACMetrics pts@(p0 : _) outName =
    let dcMag = getMag p0
        dcGainDb = toDb dcMag
        fCutoff = findCutoff (dcGainDb - Decibels 3.0103) pts
        fUnity = findUnityGain pts
        pm = fUnity >>= \fu -> calcPhaseMargin fu pts
        gm = calcGainMargin pts
        rollOff = calcRollOff pts
     in ACMetrics
            { acDcGainDb = dcGainDb
            , acCutoffFreqHz = fCutoff
            , acRollOffDbDec = rollOff
            , acUnityGainHz = fUnity
            , acPhaseMarginDeg = pm
            , acGainMarginDb = gm
            }
    where
        getVal :: ACPoint -> Maybe (Complex Double)
        getVal p = Map.lookup outName (acValues p)

        getMag :: ACPoint -> Double
        getMag p = maybe 0.0 magnitude (getVal p)

        toDb :: Double -> Decibels
        toDb m = Decibels (20.0 * logBase 10 (max 1.0e-15 m))

        getPhaseDeg :: ACPoint -> PhaseDegrees
        getPhaseDeg p = case getVal p of
            Just (r :+ i) -> PhaseDegrees (atan2 i r * (180.0 / pi))
            Nothing -> PhaseDegrees 0.0

        findCutoff :: Decibels -> [ACPoint] -> Maybe FreqHz
        findCutoff targetDb (pt1 : pt2 : rest)
            | toDb (getMag pt1) >= targetDb && toDb (getMag pt2) <= targetDb =
                let f1 = unFreqHz (acFreqHz pt1)
                    f2 = unFreqHz (acFreqHz pt2)
                    db1 = unDecibels (toDb (getMag pt1))
                    db2 = unDecibels (toDb (getMag pt2))
                    tdb = unDecibels targetDb
                    alpha =
                        if abs (db2 - db1) < 1.0e-12
                            then 0.5
                            else (tdb - db1) / (db2 - db1)
                 in Just (FreqHz (exp (log f1 + alpha * (log f2 - log f1))))
            | otherwise = findCutoff targetDb (pt2 : rest)
        findCutoff _ _ = Nothing

        findUnityGain :: [ACPoint] -> Maybe FreqHz
        findUnityGain (pt1 : pt2 : rest)
            | toDb (getMag pt1) >= Decibels 0.0
            , toDb (getMag pt2) <= Decibels 0.0 =
                let f1 = unFreqHz (acFreqHz pt1)
                    f2 = unFreqHz (acFreqHz pt2)
                    db1 = unDecibels (toDb (getMag pt1))
                    db2 = unDecibels (toDb (getMag pt2))
                    alpha =
                        if abs (db2 - db1) < 1.0e-12
                            then 0.5
                            else (-db1) / (db2 - db1)
                 in Just (FreqHz (exp (log f1 + alpha * (log f2 - log f1))))
            | otherwise = findUnityGain (pt2 : rest)
        findUnityGain _ = Nothing

        calcPhaseMargin :: FreqHz -> [ACPoint] -> Maybe PhaseDegrees
        calcPhaseMargin (FreqHz fu) (pt1 : pt2 : rest)
            | unFreqHz (acFreqHz pt1) <= fu && unFreqHz (acFreqHz pt2) >= fu =
                let ph1 = unPhaseDegrees (getPhaseDeg pt1)
                    ph2 = unPhaseDegrees (getPhaseDeg pt2)
                    f1 = unFreqHz (acFreqHz pt1)
                    f2 = unFreqHz (acFreqHz pt2)
                    alpha = if f2 <= f1 then 0.5 else (fu - f1) / (f2 - f1)
                    phAtFu = ph1 + alpha * (ph2 - ph1)
                 in Just (PhaseDegrees (180.0 + phAtFu))
            | otherwise = calcPhaseMargin (FreqHz fu) (pt2 : rest)
        calcPhaseMargin _ _ = Nothing

        calcGainMargin :: [ACPoint] -> Maybe Decibels
        calcGainMargin (pt1 : pt2 : rest)
            | getPhaseDeg pt1 >= PhaseDegrees (-180.0)
            , getPhaseDeg pt2 <= PhaseDegrees (-180.0) =
                let db1 = unDecibels (toDb (getMag pt1))
                    db2 = unDecibels (toDb (getMag pt2))
                 in Just (Decibels (-(db1 + 0.5 * (db2 - db1))))
            | otherwise = calcGainMargin (pt2 : rest)
        calcGainMargin _ = Nothing

        calcRollOff :: [ACPoint] -> Maybe RollOffSlope
        calcRollOff ptsList
            | length ptsList >= 2
            , Just pLast <- listToMaybe (reverse ptsList)
            , Just pPenult <- listToMaybe (drop 1 (reverse ptsList)) =
                let f1 = unFreqHz (acFreqHz pPenult)
                    f2 = unFreqHz (acFreqHz pLast)
                    db1 = unDecibels (toDb (getMag pPenult))
                    db2 = unDecibels (toDb (getMag pLast))
                    decades = logBase 10 (f2 / f1)
                 in if decades > 1.0e-6
                        then Just (RollOffSlope ((db2 - db1) / decades))
                        else Nothing
            | otherwise = Nothing

-- | Write AC analysis results to a standard CSV file.
writeACCsv :: FilePath -> [ACPoint] -> [QuantityName] -> IO ()
writeACCsv filePath points signals = withFile filePath WriteMode $ \h -> do
    let sigCols s =
            let sStr = unQuantityName s
             in [sStr ++ "_mag_db", sStr ++ "_phase_deg", sStr ++ "_mag"]
        headerCols = "freq_hz" : concatMap sigCols signals
    hPutStrLn h (intercalate "," headerCols)
    forM_ points $ \p -> do
        let fStr = printf "%.6e" (unFreqHz (acFreqHz p))
            colStrs = concatMap (formatSignal p) signals
            line = intercalate "," (fStr : colStrs)
        hPutStrLn h line
    where
        formatSignal :: ACPoint -> QuantityName -> [String]
        formatSignal p s = case Map.lookup s (acValues p) of
            Just (re :+ im) ->
                let mag = sqrt (re * re + im * im)
                    db = 20.0 * logBase 10 (max 1.0e-15 mag)
                    deg = atan2 im re * (180.0 / pi)
                 in [printf "%.6e" db, printf "%.6e" deg, printf "%.6e" mag]
            Nothing -> ["0.0", "0.0", "0.0"]

-- | Print a formatted summary report to stdout.
printACSummary :: ACConfig -> ACResult -> IO ()
printACSummary cfg res = do
    putStrLn bannerSep
    putStrLn " ZENO VHDL-AMS SMALL-SIGNAL AC FREQUENCY ANALYSIS"
    putStrLn bannerSep
    printf
        " Frequency Range:  %.2f Hz -> %.2f MHz (%d points)\n"
        (unFreqHz (acFStart cfg))
        (unFreqHz (acFStop cfg) / 1.0e6)
        (length (acResultPoints res))
    printf " Output File:      %s\n" (acOutputFile cfg)
    putStrLn sectionSep
    putStrLn " Extracted Small-Signal Performance Metrics:"
    putStrLn sectionSep
    forM_ (Map.toList (acResultMetrics res)) $ \(sig, m) -> do
        putStrLn $ " Signal: " ++ unQuantityName sig
        printf
            "   DC Gain (A0):              %+.2f dB\n"
            (unDecibels (acDcGainDb m))
        case acCutoffFreqHz m of
            Just (FreqHz fc) ->
                printf "   -3 dB Bandwidth (f_c):     %.2f kHz\n" (fc / 1000.0)
            Nothing ->
                putStrLn "   -3 dB Bandwidth (f_c):     > Stop Frequency"
        case acRollOffDbDec m of
            Just (RollOffSlope ro) ->
                printf "   High-Frequency Roll-Off:   %.1f dB/decade\n" ro
            Nothing -> pure ()
        case acUnityGainHz m of
            Just (FreqHz fu) ->
                printf "   Unity-Gain Freq (0 dB):    %.2f kHz\n" (fu / 1000.0)
            Nothing -> pure ()
        case acPhaseMarginDeg m of
            Just (PhaseDegrees pm) ->
                let statusStr :: String
                    statusStr = if pm >= 45.0 then "Stable" else "Marginal"
                 in printf
                        "   Phase Margin (PM):         %.1f deg (%s)\n"
                        pm
                        statusStr
            Nothing -> pure ()
        case acGainMarginDb m of
            Just (Decibels gm) ->
                printf "   Gain Margin (GM):          %.1f dB\n" gm
            Nothing -> pure ()
    putStrLn bannerSep
    where
        bannerSep = replicate 80 '='
        sectionSep = replicate 80 '-'

-- | Render a compact ASCII Bode plot in the terminal.
renderAsciiBodePlot :: [ACPoint] -> QuantityName -> IO ()
renderAsciiBodePlot [] _ = pure ()
renderAsciiBodePlot pts sig = do
    putStrLn $
        "\n--- ASCII Bode Magnitude Plot [dB vs Freq]: "
            ++ unQuantityName sig
            ++ " ---"
    let dbs =
            [ ( unFreqHz (acFreqHz p)
              , toDb (maybe 0.0 magnitude (Map.lookup sig (acValues p)))
              )
            | p <- pts
            ]
    case map snd dbs of
        [] -> pure ()
        (v0 : vs) -> do
            let maxDb = foldl' max v0 vs
                minDb = foldl' min v0 vs
                rangeDb = max 1.0 (maxDb - minDb)
                plotWidth = 50
                sampled = [p | (i, p) <- zip [0 ..] dbs, i `mod` 5 == 0]
            forM_ sampled $ \(f, db) -> do
                let norm = (db - minDb) / rangeDb
                    barLen = max 1 (round (norm * fromIntegral plotWidth))
                    bar = replicate barLen '*'
                printf "%9.1e Hz | %6.1f dB | %s\n" f db bar
            putStrLn ""
    where
        toDb :: Double -> Double
        toDb m = 20.0 * logBase 10 (max 1.0e-15 m)
