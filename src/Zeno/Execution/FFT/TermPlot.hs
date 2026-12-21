{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}

-- |
-- Module      : Zeno.Execution.FFT.TermPlot
-- Description : Metrics extraction, CSV export, and ASCII spectrum plotting
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Provides industrial spectral metrics computation (THD, SINAD, ENOB, SFDR,
-- true RMS, Vpp), standard CSV export, and compact terminal visualization
-- for transient FFT analysis in Zeno VHDL-AMS.
module Zeno.Execution.FFT.TermPlot
    ( -- * Metrics Extraction
      computeFFTMetrics

      -- * CSV Export
    , writeFFTCsv

      -- * Terminal Visualization & Reporting
    , printFFTSummary
    , renderAsciiSpectrumPlot
    )
where

import Data.Foldable (forM_)
import Data.List (foldl')
import System.IO (IOMode (WriteMode), hPutStrLn, withFile)
import Text.Printf (hPrintf, printf)

import Zeno.Execution.FFT.Types
    ( Decibels (..)
    , FFTConfig (..)
    , FFTMetrics (..)
    , FFTResult (..)
    , FrequencyHz (..)
    , QuantityName (..)
    , SpectralBin (..)
    , WindowType (..)
    )

-- | Compute comprehensive time-domain and frequency-domain distortion metrics.
computeFFTMetrics :: [Double] -> [SpectralBin] -> Double -> FFTMetrics
computeFFTMetrics timeSamples bins deltaF =
    let -- 1. Time-Domain Waveform Statistics
        (vMin, vMax, vMean, vRms) = computeTimeStats timeSamples
        vpp = vMax - vMin
        crest =
            let peak = max (abs vMin) (abs vMax)
             in if vRms > 1.0e-12 then peak / vRms else 1.0

        -- 2. Fundamental Frequency Detection (exclude DC bin at index 0)
        (f0BinIdx, f0Bin) = findFundamentalBin bins
        f0 = binFreqHz f0Bin
        v1 = max 1.0e-12 (binMagV f0Bin)
        v1DB = binMagDB f0Bin

        -- 3. Harmonics Detection (H2 through H5)
        harmonics = findHarmonicPeaks bins f0BinIdx deltaF

        -- 4. Total Harmonic Distortion (THD)
        thdSumSq =
            foldl' (\acc (_, _, magV, _) -> acc + magV * magV) 0.0 harmonics
        thdPct = (sqrt thdSumSq / v1) * 100.0
        thdDB =
            if thdPct > 1.0e-12
                then 20.0 * logBase 10 (thdPct / 100.0)
                else -120.0

        -- 5. SINAD and Effective Number of Bits (ENOB)
        (sinadDB, enob) = computeSinadEnob bins f0BinIdx v1

        -- 6. Spurious-Free Dynamic Range (SFDR)
        sfdrDB = computeSFDR bins f0BinIdx v1
     in FFTMetrics
            { fftFundamentalFreq = f0
            , fftFundamentalMagV = v1
            , fftFundamentalMagDB = v1DB
            , fftTHDPct = thdPct
            , fftTHDDB = thdDB
            , fftSINADDB = sinadDB
            , fftENOB = enob
            , fftSFDRDB = sfdrDB
            , fftVpp = vpp
            , fftVrms = vRms
            , fftVdc = vMean
            , fftHarmonics = [(k, f, db) | (k, f, _, db) <- harmonics]
            }

-- | Compute min, max, mean, and RMS over time-domain samples.
computeTimeStats :: [Double] -> (Double, Double, Double, Double)
computeTimeStats [] = (0.0, 0.0, 0.0, 0.0)
computeTimeStats (y0 : ys) =
    let !minY = foldl' min y0 ys
        !maxY = foldl' max y0 ys
        !sumY = foldl' (+) y0 ys
        !sumSqY = foldl' (\acc y -> acc + y * y) (y0 * y0) ys
        !n = fromIntegral (1 + length ys)
        !meanY = sumY / n
        !rmsY = sqrt (sumSqY / n)
     in (minY, maxY, meanY, rmsY)

-- | Locate the spectral bin containing the fundamental peak (excluding DC).
findFundamentalBin :: [SpectralBin] -> (Int, SpectralBin)
findFundamentalBin [] =
    (0, SpectralBin 0.0 0.0 (-120.0) 0.0)
findFundamentalBin (dcBin : rest) =
    case rest of
        [] -> (0, dcBin)
        (b0 : bs) ->
            let pickMax (!bestIdx, !bestB) (!idx, !cand) =
                    if binMagV cand > binMagV bestB
                        then (idx, cand)
                        else (bestIdx, bestB)
                pairs = zip [1 ..] (b0 : bs)
             in foldl' pickMax (1, b0) pairs

-- | Locate harmonic peaks H2..H5 near integer multiples of f0.
findHarmonicPeaks
    :: [SpectralBin]
    -> Int
    -> Double
    -> [(Int, Double, Double, Double)]
findHarmonicPeaks bins f0Idx deltaF =
    let numBins = length bins
        orders = [2 .. 5]
     in [ (k, fHarm, vHarm, dbC)
        | k <- orders
        , let targetIdx = k * f0Idx
        , targetIdx < numBins
        , let windowSpan = max 1 (k `div` 2)
              lowIdx = max 1 (targetIdx - windowSpan)
              highIdx = min (numBins - 1) (targetIdx + windowSpan)
              candidates =
                [ b
                | (i, b) <- zip [0 ..] bins
                , i >= lowIdx && i <= highIdx
                ]
        , not (null candidates)
        , let initHarm = SpectralBin 0.0 0.0 (-120.0) 0.0
              best = foldl' pickMaxHarm initHarm candidates
              fHarm = binFreqHz best
              vHarm = binMagV best
              v1 =
                case drop f0Idx bins of
                    (b1 : _) -> binMagV b1
                    [] -> 1.0
              dbC =
                if vHarm > 1.0e-12 && v1 > 1.0e-12
                    then 20.0 * logBase 10 (vHarm / v1)
                    else -120.0
        ]
    where
        pickMaxHarm !b1 !b2 =
            if binMagV b2 > binMagV b1 then b2 else b1

-- | Compute SINAD (dB) and ENOB from total non-fundamental power.
computeSinadEnob :: [SpectralBin] -> Int -> Double -> (Double, Double)
computeSinadEnob bins f0Idx v1 =
    let -- Total AC power across all non-DC bins
        acBins = drop 1 bins
        totalPower = foldl' (\acc b -> acc + (binMagV b) ** 2) 0.0 acBins
        fundPower = v1 * v1
        noiseDistPower = max 1.0e-15 (totalPower - fundPower)
        sinadRatio = max 1.0 (totalPower / noiseDistPower)
        sinadDB = 10.0 * logBase 10 sinadRatio
        enob = max 0.0 ((sinadDB - 1.76) / 6.02)
     in (sinadDB, enob)

-- | Compute Spurious-Free Dynamic Range (SFDR) in dB relative to fundamental.
computeSFDR :: [SpectralBin] -> Int -> Double -> Double
computeSFDR bins f0Idx v1 =
    let -- Exclude DC and the fundamental mainlobe (3 bins wide)
        nonFund =
            [ binMagV b
            | (i, b) <- zip [0 ..] bins
            , i > 0 && abs (i - f0Idx) > 2
            ]
     in case nonFund of
            [] -> 120.0
            (s0 : ss) ->
                let maxSpur = foldl' max s0 ss
                 in if maxSpur > 1.0e-12 && v1 > 1.0e-12
                        then 20.0 * logBase 10 (v1 / maxSpur)
                        else 120.0

-- | Write spectral bins to a CSV file (freq_hz, mag_v, mag_db, phase_rad).
writeFFTCsv :: FilePath -> FFTResult -> IO ()
writeFFTCsv path res = withFile path WriteMode $ \h -> do
    hPutStrLn h "freq_hz,mag_v,mag_db,phase_rad"
    forM_ (fftBins res) $ \b ->
        hPrintf
            h
            "%.6e,%.6e,%.3f,%.4f\n"
            (binFreqHz b)
            (binMagV b)
            (binMagDB b)
            (binPhaseRad b)

-- | Pretty-print a complete summary of transient and spectral metrics.
printFFTSummary :: FFTResult -> IO ()
printFFTSummary res = do
    let cfg = fftConfig res
        m = fftMetrics res
        QuantityName sigName = fftTargetSignal cfg
        fs = fftSamplingRate res
        df = fftDeltaFreq res
        fNyq = fs / 2.0
    putStrLn ""
    putStrLn "============================================================"
    printf "  Zeno VHDL-AMS Transient Spectral Analysis: %s\n" sigName
    putStrLn "============================================================"
    printf
        "FFT Size / Window:   %d points | %s\n"
        (fftNumPoints cfg)
        (show (fftWindow cfg))
    printf
        "Sampling Freq (fs):  %.3e Hz (df = %.3e Hz, Nyquist = %.3e Hz)\n"
        fs
        df
        fNyq
    putStrLn ""
    putStrLn "[Time-Domain Waveform Metrics]"
    printf "  DC Mean Offset:      %10.4e V\n" (fftVdc m)
    printf "  Peak-to-Peak (Vpp):  %10.4e V\n" (fftVpp m)
    printf "  True RMS:            %10.4e V\n" (fftVrms m)
    putStrLn ""
    putStrLn "[Spectral & Harmonic Distortion Metrics]"
    printf
        "  Fundamental (f0):    %10.4e Hz (%7.2f dBV / %9.3e V pk)\n"
        (fftFundamentalFreq m)
        (fftFundamentalMagDB m)
        (fftFundamentalMagV m)
    forM_ (fftHarmonics m) $ \(k, f, dbC) ->
        printf "  Harmonic H%d (%df0):   %10.4e Hz (%7.2f dBc)\n" k k f dbC
    printf
        "  THD:                 %10.3f %%  (%7.2f dB)\n"
        (fftTHDPct m)
        (fftTHDDB m)
    printf "  SINAD:               %10.2f dB\n" (fftSINADDB m)
    printf "  ENOB:                %10.2f bits\n" (fftENOB m)
    printf "  SFDR:                %10.2f dB\n" (fftSFDRDB m)
    putStrLn "============================================================"

-- | Render an interactive ASCII power spectrum plot directly to terminal.
renderAsciiSpectrumPlot :: FFTResult -> IO ()
renderAsciiSpectrumPlot res = do
    let cfg = fftConfig res
        QuantityName sigName = fftTargetSignal cfg
        bins = fftBins res
    putStrLn ""
    printf "--- ASCII Power Spectrum [dB vs Frequency]: %s ---\n" sigName
    let nonDC = drop 1 bins
    case nonDC of
        [] -> pure ()
        _ -> do
            let maxDB = foldl' (\acc b -> max acc (binMagDB b)) (-120.0) nonDC
                minDB = max (-120.0) (maxDB - 80.0)
                spanDB = max 1.0 (maxDB - minDB)
                plotWidth = 50
                stepCount = max 1 (length nonDC `div` 25)
                sampled =
                    [ b
                    | (i, b) <- zip [0 ..] nonDC
                    , i `mod` stepCount == 0
                    ]
            forM_ sampled $ \b -> do
                let db = binMagDB b
                    norm = max 0.0 (min 1.0 ((db - minDB) / spanDB))
                    barLen = max 0 (round (norm * fromIntegral plotWidth))
                    bar = replicate barLen '*'
                printf
                    "%10.3e Hz | %6.1f dB | %s\n"
                    (binFreqHz b)
                    db
                    bar
    putStrLn ""
