{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.Meas
-- Description : Core numerical measurement algorithms for transient waveforms.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements sub-time-step level crossing interpolation, exact
-- continuous integration (average, RMS, definite integral), extrema detection,
-- and step-response control metrics (settling time, overshoot) over adaptive
-- transient simulation trajectories.
module Zeno.Execution.Meas
    ( -- * Core Measurement Evaluation
      evalMeasurementQuery
    , evalAllMeasurements
    , runMeasurementAnalysis

      -- * Numerical Waveform Primitives
    , filterTimeWindow
    , findLevelCrossings
    , findNthCrossing
    , integrateTrapezoidal
    , integrateContinuousRMS
    , computeExtrema
    , computeSettlingTime
    , computeOvershoot
    )
where

import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)

import Zeno.Execution.Meas.TermPlot (printMeasSummary, writeMeasCsv)
import Zeno.Execution.Meas.Types

-- | Restrict a trajectory to a time window [t_start, t_stop], linearly
-- interpolating the exact boundary values at t_start and t_stop.
filterTimeWindow
    :: Maybe Double
    -> Maybe Double
    -> [(Double, Double)]
    -> [(Double, Double)]
filterTimeWindow mStart mStop pts =
    let t0 = fromMaybe (-1.0e30) mStart
        t1 = fromMaybe 1.0e30 mStop
        inWindow (t, _) = t >= t0 && t <= t1
        rawFiltered = filter inWindow pts
     in case (rawFiltered, pts) of
            ([], _) -> []
            ((firstT, firstY) : _, _)
                | firstT > t0 ->
                    case findLeftNeighbor t0 pts of
                        Just (leftT, leftY) ->
                            let !dt = firstT - leftT
                                !slope =
                                    if dt > 1.0e-30
                                        then (firstY - leftY) / dt
                                        else 0.0
                                !yStart = leftY + slope * (t0 - leftT)
                             in (t0, yStart) : rawFiltered
                        Nothing -> rawFiltered
                | otherwise -> rawFiltered
    where
        findLeftNeighbor targetT (p1@(tA, _) : rest@(p2@(tB, _) : _))
            | tA <= targetT && tB >= targetT = Just p1
            | otherwise = findLeftNeighbor targetT rest
        findLeftNeighbor _ _ = Nothing

-- | Locate all exact timestamps where a waveform crosses a threshold value.
findLevelCrossings
    :: Double
    -> EdgeType
    -> [(Double, Double)]
    -> [Double]
findLevelCrossings !vTarget edgeType = go
    where
        go (p1@(t1, y1) : rest@(p2@(t2, y2) : _)) =
            let isRising = y1 <= vTarget && y2 > vTarget
                isFalling = y1 >= vTarget && y2 < vTarget
                isCross = case edgeType of
                    EdgeRising -> isRising
                    EdgeFalling -> isFalling
                    EdgeEither -> isRising || isFalling
             in if isCross
                    then
                        let !dy = y2 - y1
                            !frac =
                                if abs dy > 1.0e-30
                                    then (vTarget - y1) / dy
                                    else 0.5
                            !tCross = t1 + frac * (t2 - t1)
                         in tCross : go rest
                    else go rest
        go _ = []

-- | Find the N-th occurrence (1-based) of a crossing condition.
findNthCrossing
    :: CrossingSpec
    -> [(Double, Double)]
    -> Either String Double
findNthCrossing spec pts =
    let crossings = findLevelCrossings (crossVal spec) (crossEdge spec) pts
        idx = crossIndex spec - 1
     in if idx < 0
            then Left "Crossing index must be >= 1"
            else case listToMaybe (drop idx crossings) of
                Just t -> Right t
                Nothing ->
                    Left $
                        "Crossing threshold "
                            ++ show (crossVal spec)
                            ++ " V (occurrence "
                            ++ show (crossIndex spec)
                            ++ ") was not reached"

-- | Definite integral and time-weighted average using trapezoidal rule.
integrateTrapezoidal :: [(Double, Double)] -> (Double, Double)
integrateTrapezoidal = \case
    [] -> (0.0, 0.0)
    [_] -> (0.0, 0.0)
    pts@((tFirst, _) : _) ->
        let (totalInteg, tLast) =
                List.foldl' accStep (0.0, tFirst) (zip pts (drop 1 pts))
            !totalSpan = tLast - tFirst
            !avgVal =
                if totalSpan > 1.0e-30
                    then totalInteg / totalSpan
                    else 0.0
         in (totalInteg, avgVal)
    where
        accStep (!acc, _) ((t1, y1), (t2, y2)) =
            let !dt = t2 - t1
                !stepArea = 0.5 * (y1 + y2) * dt
             in (acc + stepArea, t2)

-- | Exact piece-wise linear continuous RMS integration:
-- integral(y(t)^2 dt) = ((y1^2 + y1*y2 + y2^2) / 3) * dt.
integrateContinuousRMS :: [(Double, Double)] -> Double
integrateContinuousRMS = \case
    [] -> 0.0
    [_] -> 0.0
    pts@((tFirst, _) : _) ->
        let (sumSq, tLast) =
                List.foldl' accRMS (0.0, tFirst) (zip pts (drop 1 pts))
            !totalSpan = tLast - tFirst
         in if totalSpan > 1.0e-30 && sumSq >= 0.0
                then sqrt (sumSq / totalSpan)
                else 0.0
    where
        accRMS (!acc, _) ((t1, y1), (t2, y2)) =
            let !dt = t2 - t1
                !stepEnergy = ((y1 * y1 + y1 * y2 + y2 * y2) / 3.0) * dt
             in (acc + stepEnergy, t2)

-- | Compute minimum, maximum, and peak-to-peak span of a trajectory.
computeExtrema :: [(Double, Double)] -> Maybe (Double, Double, Double)
computeExtrema = \case
    [] -> Nothing
    ((_, firstY) : rest) ->
        let (!minV, !maxV) =
                List.foldl'
                    (\(!lo, !hi) (_, y) -> (min lo y, max hi y))
                    (firstY, firstY)
                    rest
         in Just (minV, maxV, maxV - minV)

-- | Compute step-response settling time: timestamp of the last sample that
-- exits the tolerance band surrounding the final steady-state value.
computeSettlingTime
    :: Double
    -> [(Double, Double)]
    -> Either String Double
computeSettlingTime !tolPct pts = case pts of
    [] -> Left "Empty trajectory"
    [p] -> Right (fst p)
    (p1@(tFirst, vStart) : rest) ->
        let n = length pts
            tailCount = max 1 (n `div` 10)
            tailSamples = map snd (drop (n - tailCount) pts)
            !vFinal = sum tailSamples / fromIntegral (length tailSamples)
            !dynRange = abs (vFinal - vStart)
            !band =
                if dynRange > 1.0e-12
                    then tolPct * 0.01 * dynRange
                    else tolPct * 0.01 * max 1.0 (abs vFinal)
            !loBound = vFinal - band
            !hiBound = vFinal + band
            isOutside (_, y) = y < loBound || y > hiBound
            pairs = zip pts (drop 1 pts)
            outsidePairs = filter (\(pA, _) -> isOutside pA) pairs
         in case reverse pts of
                (pLast : _)
                    | isOutside pLast ->
                        Left "Signal did not settle within tolerance band"
                _ -> case reverse outsidePairs of
                    [] -> Right tFirst
                    (((t1, y1), (t2, y2)) : _) ->
                        let target = if y1 < loBound then loBound else hiBound
                            denom = y2 - y1
                         in if abs denom > 1.0e-15
                                then Right (t1 + (t2 - t1) * ((target - y1) / denom))
                                else Right t2

-- | Compute percentage overshoot relative to steady-state step amplitude.
computeOvershoot :: [(Double, Double)] -> Either String Double
computeOvershoot pts = case pts of
    [] -> Left "Empty trajectory"
    [p] -> Right 0.0
    ((_, vStart) : rest) ->
        let n = length pts
            tailCount = max 1 (n `div` 10)
            tailSamples = map snd (drop (n - tailCount) pts)
            !vFinal = sum tailSamples / fromIntegral (length tailSamples)
            !stepAmp = vFinal - vStart
         in case computeExtrema pts of
                Nothing -> Left "Failed to compute extrema"
                Just (minV, maxV, _) ->
                    if abs stepAmp < 1.0e-12
                        then Right 0.0
                        else
                            if stepAmp > 0.0
                                then
                                    let !peak = maxV - vFinal
                                     in Right (max 0.0 ((peak / stepAmp) * 100.0))
                                else
                                    let !peak = vFinal - minV
                                     in Right (max 0.0 ((peak / abs stepAmp) * 100.0))

-- | Evaluate a single measurement query against recorded signal trajectories.
evalMeasurementQuery
    :: Map.Map QuantityName [(Double, Double)]
    -> MeasQuery
    -> MeasResult
evalMeasurementQuery trajMap query = case query of
    MeasDelay qTrig specTrig qTarg specTarg ->
        case (Map.lookup qTrig trajMap, Map.lookup qTarg trajMap) of
            (Nothing, _) ->
                failedRes UnitSeconds $
                    "Trigger quantity "
                        ++ show (unQuantityName qTrig)
                        ++ " not found"
            (_, Nothing) ->
                failedRes UnitSeconds $
                    "Target quantity "
                        ++ show (unQuantityName qTarg)
                        ++ " not found"
            (Just ptsTrig, Just ptsTarg) ->
                let cTrig = findNthCrossing specTrig ptsTrig
                    cTarg = findNthCrossing specTarg ptsTarg
                 in case (cTrig, cTarg) of
                        (Left err, _) -> failedRes UnitSeconds err
                        (_, Left err) -> failedRes UnitSeconds err
                        (Right tTrig, Right tTarg) ->
                            successRes (tTarg - tTrig) UnitSeconds
    MeasRise q mLow mHigh -> withTraj q UnitSeconds $ \pts ->
        case computeExtrema pts of
            Nothing -> Left "Empty trajectory"
            Just (minV, maxV, dyn) ->
                let vLo = fromMaybe (minV + 0.1 * dyn) mLow
                    vHi = fromMaybe (minV + 0.9 * dyn) mHigh
                    specLo = CrossingSpec vLo EdgeRising 1
                    specHi = CrossingSpec vHi EdgeRising 1
                    cLo = findNthCrossing specLo pts
                    cHi = findNthCrossing specHi pts
                 in case (cLo, cHi) of
                        (Left err, _) -> Left err
                        (_, Left err) -> Left err
                        (Right tLo, Right tHi) -> Right (tHi - tLo)
    MeasFall q mHigh mLow -> withTraj q UnitSeconds $ \pts ->
        case computeExtrema pts of
            Nothing -> Left "Empty trajectory"
            Just (minV, maxV, dyn) ->
                let vHi = fromMaybe (minV + 0.9 * dyn) mHigh
                    vLo = fromMaybe (minV + 0.1 * dyn) mLow
                    specHi = CrossingSpec vHi EdgeFalling 1
                    specLo = CrossingSpec vLo EdgeFalling 1
                    cHi = findNthCrossing specHi pts
                    cLo = findNthCrossing specLo pts
                 in case (cHi, cLo) of
                        (Left err, _) -> Left err
                        (_, Left err) -> Left err
                        (Right tHi, Right tLo) -> Right (tLo - tHi)
    MeasWidth q thresh -> withTraj q UnitSeconds $ \pts ->
        let specRise = CrossingSpec thresh EdgeRising 1
            specFall = CrossingSpec thresh EdgeFalling 1
         in case (findNthCrossing specRise pts, findNthCrossing specFall pts) of
                (Left err, _) -> Left err
                (_, Left err) -> Left err
                (Right tR, Right tF) -> Right (abs (tF - tR))
    MeasPeriod q mThresh -> withTraj q UnitSeconds $ \pts ->
        let thresh = case mThresh of
                Just v -> v
                Nothing -> case computeExtrema pts of
                    Just (minV, maxV, _) -> 0.5 * (minV + maxV)
                    Nothing -> 0.0
            spec1 = CrossingSpec thresh EdgeRising 1
            spec2 = CrossingSpec thresh EdgeRising 2
         in case (findNthCrossing spec1 pts, findNthCrossing spec2 pts) of
                (Left err, _) -> Left err
                (_, Left err) -> Left err
                (Right t1, Right t2) -> Right (t2 - t1)
    MeasFreq q mThresh ->
        let pRes = evalMeasurementQuery trajMap (MeasPeriod q mThresh)
         in if mrStatus pRes == MeasSuccess
                then
                    if mrValue pRes > 1.0e-30
                        then successRes (1.0 / mrValue pRes) UnitHertz
                        else failedRes UnitHertz "Zero or near-zero period"
                else MeasResult query 0.0 UnitHertz (mrStatus pRes)
    MeasMax q -> withTraj q UnitVolts $ \pts ->
        case computeExtrema pts of
            Just (_, maxV, _) -> Right maxV
            Nothing -> Left "Empty trajectory"
    MeasMin q -> withTraj q UnitVolts $ \pts ->
        case computeExtrema pts of
            Just (minV, _, _) -> Right minV
            Nothing -> Left "Empty trajectory"
    MeasPP q -> withTraj q UnitVolts $ \pts ->
        case computeExtrema pts of
            Just (_, _, pp) -> Right pp
            Nothing -> Left "Empty trajectory"
    MeasAvg q -> withTraj q UnitVolts $ \pts ->
        Right (snd (integrateTrapezoidal pts))
    MeasRMS q -> withTraj q UnitVolts $ \pts ->
        Right (integrateContinuousRMS pts)
    MeasInteg q -> withTraj q UnitVoltSeconds $ \pts ->
        Right (fst (integrateTrapezoidal pts))
    MeasSettle q mTol -> withTraj q UnitSeconds $ \pts ->
        computeSettlingTime (fromMaybe 2.0 mTol) pts
    MeasOvershoot q -> withTraj q UnitPercent $ \pts ->
        computeOvershoot pts
    where
        successRes val unit = MeasResult query val unit MeasSuccess
        failedRes unit msg = MeasResult query 0.0 unit (MeasFailed msg)

        withTraj sig unit f =
            case Map.lookup sig trajMap of
                Nothing ->
                    failedRes unit $
                        "Quantity " ++ show (unQuantityName sig) ++ " not found"
                Just pts -> case f pts of
                    Right val -> successRes val unit
                    Left err -> failedRes unit err

-- | Evaluate all queries in a measurement configuration.
evalAllMeasurements
    :: MeasConfig
    -> Map.Map QuantityName [(Double, Double)]
    -> [MeasResult]
evalAllMeasurements cfg rawMap =
    let slicedMap =
            Map.map
                (filterTimeWindow (measStartTime cfg) (measStopTime cfg))
                rawMap
     in map (evalMeasurementQuery slicedMap) (measQueries cfg)

-- | Run complete measurement post-processing pass: evaluate queries, print
-- summary table, and optionally export CSV file.
runMeasurementAnalysis
    :: MeasConfig
    -> Map.Map QuantityName [(Double, Double)]
    -> IO [MeasResult]
runMeasurementAnalysis cfg rawMap = do
    let results = evalAllMeasurements cfg rawMap
    printMeasSummary cfg results
    case measOutputFile cfg of
        Just path -> writeMeasCsv path results
        Nothing -> pure ()
    pure results
