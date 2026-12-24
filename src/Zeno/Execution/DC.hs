{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.DC
-- Description : DC Parameter Sweep Analysis engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements DC Parameter Sweep Analysis for IEEE 1076.1 VHDL-AMS.
-- It freezes dynamic continuous effects at $t = 0$ ($\dot{\mathbf{x}} = 0$)
-- and sweeps independent sources across a specified range using natural
-- homotopy continuation and adaptive step bisection.
--
module Zeno.Execution.DC
    ( runDCSweepAnalysis
    , generateDCSweepPoints
    )
where

import Control.Monad (unless, when)
import Data.Foldable (forM_)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Traversable (forM)
import System.CPUTime (getCPUTime)
import Text.Printf (printf)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR (MemIndex)
import Zeno.Execution.AMS (solveAMSOperatingPoint, solveNewtonSystem)
import Zeno.Execution.DC.TermPlot
    ( computeDCMetrics
    , printDCSummary
    , renderAsciiDCPlot
    , writeDCCsv
    )
import Zeno.Execution.DC.Types
    ( DCConfig (..)
    , DCMetrics (..)
    , DCPoint (..)
    , DCResult (..)
    , DCSweepMode (..)
    , DCSweepSpec (..)
    , DCValueMap
    , QuantityName (..)
    )
import Zeno.Execution.LoweredDesign (LoweredDesign (..), findSourceRegisterLowered)
import Zeno.Execution.Types
    ( AMSState (..)
    , CombStep (..)
    , MemoryPool (..)
    , SimState (..)
    , amsAlgRegs
    , amsDiffDotRegs
    , amsEvalDAEs
    , amsNumAlg
    , amsNumDiff
    , amsNumEqus
    , amsWorkActive
    )

-- | Generate sweep points from a DCSweepSpec.
generateDCSweepPoints :: DCSweepSpec -> [Double]
generateDCSweepPoints spec = case dcMode spec of
    DCStep step
        | abs step < 1.0e-15 -> [dcStart spec]
        | dcStop spec >= dcStart spec ->
            let !span = dcStop spec - dcStart spec + 1.0e-9 * abs step
                !total = floor (span / step) :: Int
             in [ dcStart spec + fromIntegral k * step
                | k <- [0 .. max 0 total]
                ]
        | otherwise ->
            let !step' = -abs step
                !span = dcStop spec - dcStart spec - 1.0e-9 * abs step'
                !total = floor (span / step') :: Int
             in [ dcStart spec + fromIntegral k * step'
                | k <- [0 .. max 0 total]
                ]
    DCLinear nPts ->
        let !total = max 2 nPts
            !step = (dcStop spec - dcStart spec) / fromIntegral (total - 1)
         in [dcStart spec + fromIntegral k * step | k <- [0 .. total - 1]]
    DCDecade nPts ->
        let !f1 = max 1.0e-12 (dcStart spec)
            !f2 = max 1.0e-12 (dcStop spec)
            !decades = logBase 10 (f2 / f1)
            !totalPts = max 2 (round (abs decades * fromIntegral nPts) + 1)
            !step = decades / fromIntegral (totalPts - 1)
         in [ f1 * (10.0 ** (fromIntegral k * step))
            | k <- [0 .. totalPts - 1]
            ]
    DCOctave nPts ->
        let !f1 = max 1.0e-12 (dcStart spec)
            !f2 = max 1.0e-12 (dcStop spec)
            !octaves = logBase 2 (f2 / f1)
            !totalPts = max 2 (round (abs octaves * fromIntegral nPts) + 1)
            !step = octaves / fromIntegral (totalPts - 1)
         in [ f1 * (2.0 ** (fromIntegral k * step))
            | k <- [0 .. totalPts - 1]
            ]

-- | Execute DC parameter sweep analysis on a lowered design.
runDCSweepAnalysis
    :: MemoryPool
    -> LoweredDesign
    -> SimState
    -> DCConfig
    -> Bool
    -> IO DCResult
runDCSweepAnalysis mem lowered simState cfg isAsciiWave = do
    let banner = replicate 80 '='
    putStrLn banner
    putStrLn " ZENO VHDL-AMS DC PARAMETER SWEEP ANALYSIS"
    putStrLn banner
    putStrLn "[1/3] Binding Swept Sources and Initial Operating Point..."

    tStart <- getCPUTime
    let primSpec = dcPrimarySweep cfg
        mSecSpec = dcSecondarySweep cfg
        primName = dcSource primSpec

    -- 1. Locate primary and secondary source registers
    case findSourceRegister lowered primName of
        Nothing -> do
            putStrLn $
                "Error: Could not find swept source quantity: "
                    ++ unQuantityName primName
            pure (DCResult [] Map.empty)
        Just primReg -> do
            let mSecReg = mSecSpec >>= findSourceRegister lowered . dcSource
            nameRegPairs <- buildNameToRegMap lowered

            -- 2. Configure active unknowns at h = 0
            (dcInitState, _) <- solveAMSOperatingPoint mem simState
            let !ams = simAMS dcInitState
                !nAlg = amsNumAlg ams
                !nDiff = amsNumDiff ams
                !nActRaw = nAlg + nDiff
                !activeArr = amsWorkActive ams

            -- Populate amsWorkActive: algebraic quantities & derivatives
            forM_ [0 .. nAlg - 1] $ \i -> do
                r <- unsafeReadArray (amsAlgRegs ams) i
                unsafeWriteArray activeArr i r
            forM_ [0 .. nDiff - 1] $ \i -> do
                r <- unsafeReadArray (amsDiffDotRegs ams) i
                unsafeWriteArray activeArr (nAlg + i) r

            -- Filter out swept source registers from active unknowns
            let isSwept r = r == primReg || maybe False (== r) mSecReg
            rawActive <- forM [0 .. nActRaw - 1] (unsafeReadArray activeArr)
            let filteredActive = filter (not . isSwept) rawActive
                !nAct = length filteredActive
            forM_ (zip [0 ..] filteredActive) $ \(idx, r) ->
                unsafeWriteArray activeArr idx r

            let primPoints = generateDCSweepPoints primSpec
                secPoints = maybe [0.0] generateDCSweepPoints mSecSpec

            printf
                "[2/3] Executing Continuation Sweep (%d points)...\n"
                (length primPoints * length secPoints)

            -- 3. Execution loop with natural continuation
            let sweepSecLoop [] !accPts = pure (reverse accPts)
                sweepSecLoop (secVal : restSec) !accPts = do
                    case mSecReg of
                        Just sReg -> unsafeWriteArray (mpReals mem) sReg secVal
                        Nothing -> pure ()
                    let secValOpt = secVal <$ mSecReg
                    pts <- sweepPrimLoop primPoints secValOpt ams nAct []
                    sweepSecLoop restSec (reverse pts ++ accPts)

                sweepPrimLoop [] _ _ _ !acc = pure (reverse acc)
                sweepPrimLoop (v : rest) secValOpt amsState nUnknowns !acc = do
                    let setInputs = do
                            unsafeWriteArray (mpReals mem) primReg v
                            case (secValOpt, mSecReg) of
                                (Just sv, Just sr) ->
                                    unsafeWriteArray (mpReals mem) sr sv
                                _ -> pure ()
                    setInputs
                    conv <- solveNewtonSystem mem amsState nUnknowns setInputs
                    unless conv $ do
                        case acc of
                            (ptPrev : _) -> do
                                let !vPrev = dcPrimaryVal ptPrev
                                    !vMid = 0.5 * (vPrev + v)
                                unsafeWriteArray (mpReals mem) primReg vMid
                                _ <-
                                    solveNewtonSystem
                                        mem
                                        amsState
                                        nUnknowns
                                        (unsafeWriteArray (mpReals mem) primReg vMid)
                                setInputs
                                _ <-
                                    solveNewtonSystem
                                        mem
                                        amsState
                                        nUnknowns
                                        setInputs
                                pure ()
                            [] -> pure ()
                    runCombStep (amsEvalDAEs amsState) mem
                    vals <- harvestDCValues mem nameRegPairs
                    let !pt = DCPoint v secValOpt vals
                    sweepPrimLoop rest secValOpt amsState nUnknowns (pt : acc)

            points <- sweepSecLoop secPoints []
            tEnd <- getCPUTime
            let !elapsedSec = fromIntegral (tEnd - tStart) / (1.0e12 :: Double)
            printf "      Sweep completed in %.3f seconds.\n" elapsedSec

            putStrLn "[3/3] Post-Processing & Output Generation..."
            -- 4. Determine observed output signals
            let outputSigs = determineDCOutputSignals cfg nameRegPairs

            -- 5. Extract transfer characteristics & metrics
            let metricsMap =
                    Map.fromList
                        [(sig, computeDCMetrics points sig) | sig <- outputSigs]
                result = DCResult points metricsMap

            -- 6. Write CSV output
            writeDCCsv
                (dcOutputFile cfg)
                points
                primName
                (dcSource <$> mSecSpec)
                outputSigs
            printf "Wrote DC transfer response to: %s\n" (dcOutputFile cfg)

            -- 7. Print summary and ASCII plot
            printDCSummary cfg result
            when isAsciiWave $
                forM_ outputSigs $ \sig ->
                    renderAsciiDCPlot points primName sig

            pure result

-- | Locate the memory register for a designated quantity or source name.
findSourceRegister :: LoweredDesign -> QuantityName -> Maybe MemIndex
findSourceRegister lowered (QuantityName reqName) =
    findSourceRegisterLowered lowered (T.pack reqName)

-- | Build association list from human-readable names to memory registers.
buildNameToRegMap :: LoweredDesign -> IO [(QuantityName, MemIndex)]
buildNameToRegMap lowered = do
    let syms = Map.toList (ldSymbolRegs lowered)
        fromEnv =
            [ (QuantityName (T.unpack (T.intercalate "." path)), reg)
            | (path, reg) <- syms
            ]
        fromLeaf =
            [ (QuantityName (T.unpack leaf), reg)
            | (path, reg) <- syms
            , Just leaf <- [listToMaybe (reverse path)]
            ]
    pure (fromEnv ++ fromLeaf)

-- | Collect current real values into a map from quantity name to scalar.
harvestDCValues :: MemoryPool -> [(QuantityName, MemIndex)] -> IO DCValueMap
harvestDCValues mem nameRegPairs = do
    pairs <- forM nameRegPairs $ \(qName, reg) -> do
        val <- unsafeReadArray (mpReals mem) reg
        pure (qName, val)
    pure (Map.fromList pairs)

-- | Determine observed signals to record and display.
determineDCOutputSignals
    :: DCConfig
    -> [(QuantityName, MemIndex)]
    -> [QuantityName]
determineDCOutputSignals cfg nameRegPairs
    | not (null (dcOutputSignals cfg)) =
        let allNames = map fst nameRegPairs
            matchSig req =
                let reqStr = unQuantityName req
                    matches =
                        filter
                            ( \n ->
                                let nStr = unQuantityName n
                                 in nStr == reqStr || ('.' : reqStr) `isSuffixOf` nStr
                            )
                            allNames
                 in case matches of
                        (m : _) -> m
                        [] -> req
         in map matchSig (dcOutputSignals cfg)
    | otherwise =
        let allNames = map fst nameRegPairs
            isInternal qn =
                let s = unQuantityName qn
                 in "._u" `isSuffixOf` s
                        || "_dot" `isSuffixOf` s
                        || "_contrib" `isSuffixOf` s
            filtered = filter (not . isInternal) allNames
         in if null filtered then allNames else filtered
    where
        isSuffixOf suffix str = T.pack suffix `T.isSuffixOf` T.pack str
