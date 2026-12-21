{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.AC
-- Description : Small-Signal AC Frequency-Domain Analysis engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module implements small-signal AC frequency analysis for IEEE 1076.1
-- VHDL-AMS. It solves the quiescent DC operating point at $t = 0$, extracts the
-- static conductance matrix $G$ and dynamic matrix $C$, and solves the complex
-- system $(G + j\omega C)\tilde{x} = \tilde{b}$ over a swept frequency range.
--
module Zeno.Execution.AC
    ( runACAnalysis
    , generateFrequencies
    , computeJacobian
    , buildRegToColMap
    , buildColToNameMap
    , findIsolatedDriverRow
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray)
import Data.Complex (Complex (..))
import Data.Foldable (forM_)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import Data.Traversable (forM)
import System.CPUTime (getCPUTime)
import Text.Printf (printf)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR (AcSourceDesc (..), MemIndex)
import Zeno.Execution.AC.ComplexSolver (solveComplexLinearSystem)
import Zeno.Execution.AC.TermPlot
    ( computeACMetrics
    , printACSummary
    , renderAsciiBodePlot
    , writeACCsv
    )
import Zeno.Execution.AC.Types
    ( ACConfig (..)
    , ACMetrics (..)
    , ACPoint (..)
    , ACResult (..)
    , ACSolverBuffers (..)
    , ACSweepType (..)
    , ACSystemMatrices (..)
    , ACSystemState (..)
    , ColToNameMap
    , ColumnIndex (..)
    , FreqHz (..)
    , PhasorMap
    , QuantityName (..)
    , RegToColMap
    , freqToAngular
    , newACSystemState
    )
import Zeno.Execution.AMS (solveAMSOperatingPoint)
import Zeno.Execution.LoweredDesign (LoweredAMS (..), LoweredDesign (..))
import Zeno.Execution.Types
    ( AMSState (..)
    , CombStep (..)
    , MemoryPool (..)
    , SimState (..)
    , amsAlgRegs
    , amsDiffDotRegs
    , amsDiffQuantRegs
    , amsEquResRegs
    , amsNumAlg
    , amsNumDiff
    , amsNumEqus
    , amsWorkActive
    )

-- | Environment bundling simulation state, elaboration info, and buffers
-- for AC linearization and stimulus computation.
data ACLinearizationEnv = ACLinearizationEnv
    { acEnvMem :: !MemoryPool
      -- ^ Memory pool storing active analog register values.
    , acEnvAMS :: !AMSState
      -- ^ Active continuous DAE simulation state.
    , acEnvLowered :: !LoweredDesign
      -- ^ Lowered design metadata and AC source definitions.
    , acEnvConfig :: !ACConfig
      -- ^ User AC frequency configuration.
    , acEnvNominalF :: !(IOUArray Int Double)
      -- ^ Buffer holding nominal residual vector $F(X_0)$.
    , acEnvColMap :: !RegToColMap
      -- ^ Map from register index to matrix column index.
    }

-- | Generate the list of sweep frequency points in Hertz.
generateFrequencies :: ACConfig -> [FreqHz]
generateFrequencies cfg = case acSweepType cfg of
    ACDecade nPts ->
        let !f1 = unFreqHz (acFStart cfg)
            !f2 = unFreqHz (acFStop cfg)
            !decades = logBase 10 (f2 / f1)
            !totalPts = max 2 (round (decades * fromIntegral nPts) + 1)
            !step = decades / fromIntegral (totalPts - 1)
         in [ FreqHz (f1 * (10.0 ** (fromIntegral k * step)))
            | k <- [0 .. totalPts - 1]
            ]
    ACOctave nPts ->
        let !f1 = unFreqHz (acFStart cfg)
            !f2 = unFreqHz (acFStop cfg)
            !octaves = logBase 2 (f2 / f1)
            !totalPts = max 2 (round (octaves * fromIntegral nPts) + 1)
            !step = octaves / fromIntegral (totalPts - 1)
         in [ FreqHz (f1 * (2.0 ** (fromIntegral k * step)))
            | k <- [0 .. totalPts - 1]
            ]
    ACLinear nPts ->
        let !f1 = unFreqHz (acFStart cfg)
            !f2 = unFreqHz (acFStop cfg)
            !totalPts = max 2 nPts
            !step = (f2 - f1) / fromIntegral (totalPts - 1)
         in [ FreqHz (f1 + fromIntegral k * step)
            | k <- [0 .. totalPts - 1]
            ]

-- | Execute small-signal AC frequency analysis on a lowered design.
runACAnalysis
    :: MemoryPool
    -> LoweredDesign
    -> SimState
    -> ACConfig
    -> Bool
    -> IO ACResult
runACAnalysis mem lowered simState cfg isAsciiWave = do
    let banner = replicate 80 '='
    putStrLn banner
    putStrLn " ZENO VHDL-AMS SMALL-SIGNAL AC FREQUENCY ANALYSIS"
    putStrLn banner
    putStrLn "[1/3] Quiescent DC Operating Point Analysis (t = 0)..."

    tStart <- getCPUTime
    (dcState, _) <- solveAMSOperatingPoint mem simState
    let !ams = simAMS dcState
        !nAlg = amsNumAlg ams
        !nDiff = amsNumDiff ams
        !nAct = nAlg + nDiff
        !mEqu = amsNumEqus ams
        !n = min nAct mEqu

    if n <= 0
        then do
            putStrLn
                "Warning: No active analog quantities or equations in design."
            pure (ACResult [] Map.empty)
        else do
            putStrLn "      DC operating point converged."
            putStrLn "[2/3] Linearization & AC Jacobian Formulation..."
            printf "      Active Unknowns: %d  |  Equations: %d\n" nAct mEqu

            -- Set up active unknowns: algebraic then differential
            forM_ [0 .. nAlg - 1] $ \i -> do
                r <- unsafeReadArray (amsAlgRegs ams) i
                unsafeWriteArray (amsWorkActive ams) i r
            forM_ [0 .. nDiff - 1] $ \i -> do
                r <- unsafeReadArray (amsDiffQuantRegs ams) i
                unsafeWriteArray (amsWorkActive ams) (nAlg + i) r

            -- Allocate coupled linear system state
            sysState <- newACSystemState n
            let !mats = acSysMatrices sysState
                !bufs = acSysBuffers sysState
                !matG = acMatG mats
                !matC = acMatC mats
                !solRe = acSolRe bufs
                !solIm = acSolIm bufs

            -- Temporary buffer for nominal residuals
            fNom <- newArray (0, mEqu - 1) 0.0 :: IO (IOUArray Int Double)

            -- Register-to-column index mapping
            regToColMap <- buildRegToColMap ams n
            let colToNameMap = buildColToNameMap lowered regToColMap
                env =
                    ACLinearizationEnv
                        { acEnvMem = mem
                        , acEnvAMS = ams
                        , acEnvLowered = lowered
                        , acEnvConfig = cfg
                        , acEnvNominalF = fNom
                        , acEnvColMap = regToColMap
                        }

            -- Step A: Compute G = J(0) with alpha = 0.0
            computeJacobianAtAlpha env matG 0.0

            -- Step B: Compute J(1) with alpha = 1.0 into matC
            computeJacobianAtAlpha env matC 1.0

            -- Step C: Compute C = J(1) - G
            let !n2 = n * n
            forM_ [0 .. n2 - 1] $ \idx -> do
                j1Val <- unsafeReadArray matC idx
                gVal <- unsafeReadArray matG idx
                unsafeWriteArray matC idx (j1Val - gVal)

            -- Step D: Identify and populate stimulus RHS vector
            setupStimulus env sysState

            let freqs = generateFrequencies cfg
            printf
                "[3/3] Frequency Sweep: %.2f Hz -> %.2f MHz (%d points)...\n"
                (unFreqHz (acFStart cfg))
                (unFreqHz (acFStop cfg) / 1.0e6)
                (length freqs)

            -- Frequency sweep loop
            let sweepLoop [] !accPts = pure (reverse accPts)
                sweepLoop (f : rest) !accPts = do
                    let !omega = freqToAngular f
                    solved <- solveComplexLinearSystem sysState omega

                    if not solved
                        then sweepLoop rest accPts
                        else do
                            -- Harvest complex phasors
                            vals <- harvestPhasors n colToNameMap solRe solIm
                            let !pt = ACPoint f vals
                            sweepLoop rest (pt : accPts)

            points <- sweepLoop freqs []
            tEnd <- getCPUTime
            let !elapsedSec = fromIntegral (tEnd - tStart) / (1.0e12 :: Double)
            printf "      Sweep completed in %.3f seconds.\n" elapsedSec

            -- Select observed output signals
            let outputSigs = determineOutputSignals cfg colToNameMap

            -- Extract metrics
            let metricsMap =
                    Map.fromList
                        [(sig, computeACMetrics points sig) | sig <- outputSigs]
                result = ACResult points metricsMap

            -- Write CSV output
            writeACCsv (acOutputFile cfg) points outputSigs
            printf "Wrote frequency response to: %s\n" (acOutputFile cfg)

            -- Print terminal summary
            printACSummary cfg result

            -- Optional ASCII Bode plot
            when isAsciiWave $
                forM_ outputSigs $ \sig ->
                    renderAsciiBodePlot points sig

            pure result

-- | Build finite-difference Jacobian for a given derivative multiplier alpha.
computeJacobianAtAlpha
    :: ACLinearizationEnv
    -> IOUArray Int Double
    -> Double
    -> IO ()
computeJacobianAtAlpha env targetJac !alpha =
    computeJacobian
        (acEnvMem env)
        (acEnvAMS env)
        (acEnvNominalF env)
        targetJac
        alpha

-- | Compute finite-difference Jacobian matrix @J(alpha)@ into @targetJac@.
computeJacobian
    :: MemoryPool
    -> AMSState
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> Double
    -> IO ()
computeJacobian !mem !ams !fNom !targetJac !alpha = do
    let !activeArr = amsWorkActive ams
        !equArr = amsEquResRegs ams
        !nAlg = amsNumAlg ams
        !nDiff = amsNumDiff ams
        !mEqu = amsNumEqus ams
        !n = min (nAlg + nDiff) mEqu
        !diffQArr = amsDiffQuantRegs ams
        !diffDArr = amsDiffDotRegs ams

    -- Evaluate nominal state
    forM_ [0 .. nDiff - 1] $ \k -> do
        dReg <- unsafeReadArray diffDArr k
        if alpha == 0.0
            then unsafeWriteArray (mpReals mem) dReg 0.0
            else do
                qReg <- unsafeReadArray diffQArr k
                qv <- unsafeReadArray (mpReals mem) qReg
                unsafeWriteArray (mpReals mem) dReg (alpha * qv)

    forM_ [0 .. mEqu - 1] $ \i -> do
        r <- unsafeReadArray equArr i
        unsafeWriteArray (mpReals mem) r 0.0
    runCombStep (amsEvalDAEs ams) mem
    forM_ [0 .. mEqu - 1] $ \i -> do
        r <- unsafeReadArray equArr i
        v <- unsafeReadArray (mpReals mem) r
        unsafeWriteArray fNom i v

    -- Perturb each active unknown j
    forM_ [0 .. n - 1] $ \j -> do
        reg <- unsafeReadArray activeArr j
        xj <- unsafeReadArray (mpReals mem) reg
        let !eps = 1.0e-7 * max 1.0 (abs xj)
        unsafeWriteArray (mpReals mem) reg (xj + eps)

        -- If j is differential unknown, update its derivative
        when (alpha /= 0.0 && j >= nAlg) $ do
            let !k = j - nAlg
            dReg <- unsafeReadArray diffDArr k
            unsafeWriteArray (mpReals mem) dReg (alpha * (xj + eps))

        forM_ [0 .. mEqu - 1] $ \i -> do
            r <- unsafeReadArray equArr i
            unsafeWriteArray (mpReals mem) r 0.0
        runCombStep (amsEvalDAEs ams) mem

        forM_ [0 .. n - 1] $ \i -> do
            r <- unsafeReadArray equArr i
            fPert <- unsafeReadArray (mpReals mem) r
            fn <- unsafeReadArray fNom i
            let !rawDf = (fPert - fn) / eps
                !df = if isNaN rawDf || isInfinite rawDf then 0.0 else rawDf
            unsafeWriteArray targetJac (i * n + j) df

        -- Restore nominal values
        unsafeWriteArray (mpReals mem) reg xj
        when (alpha /= 0.0 && j >= nAlg) $ do
            let !k = j - nAlg
            dReg <- unsafeReadArray diffDArr k
            unsafeWriteArray (mpReals mem) dReg (alpha * xj)

-- | Map each active unknown register index to its column index (0 .. n-1).
buildRegToColMap :: AMSState -> Int -> IO RegToColMap
buildRegToColMap ams !n = do
    let !activeArr = amsWorkActive ams
    pairs <- forM [0 .. n - 1] $ \j -> do
        reg <- unsafeReadArray activeArr j
        pure (reg, ColumnIndex j)
    pure (Map.fromList pairs)

-- | Build map from column index to human-readable quantity name.
buildColToNameMap :: LoweredDesign -> RegToColMap -> ColToNameMap
buildColToNameMap lowered regToColMap =
    let nameToReg =
            [ (QuantityName (T.unpack (T.intercalate "." path)), reg)
            | (path, reg) <- Map.toList (ldSymbolRegs lowered)
            ]
        colNamePairs =
            [ (col, name)
            | (name, reg) <- nameToReg
            , Just col <- [Map.lookup reg regToColMap]
            ]
     in Map.fromList colNamePairs

-- | Populate stimulus vector rhsRe and rhsIm.
setupStimulus :: ACLinearizationEnv -> ACSystemState -> IO ()
setupStimulus env sysState = do
    let !mem = acEnvMem env
        !ams = acEnvAMS env
        !lowered = acEnvLowered env
        !cfg = acEnvConfig env
        !fNom = acEnvNominalF env
        !regToColMap = acEnvColMap env
        !mats = acSysMatrices sysState
        !bufs = acSysBuffers sysState
        !n = acMatDim mats
        !mEqu = amsNumEqus ams
        !matG = acMatG mats
        !rhsRe = acRhsRe bufs
        !rhsIm = acRhsIm bufs
        acSources = lamsAcSources (ldAMS lowered)

    if not (null acSources)
        then forM_ acSources $ \src -> do
            let !mag = acSrcMag src
                !ph = acSrcPhase src
                !srcReg = acSrcReg src
            case Map.lookup srcReg regToColMap of
                Just (ColumnIndex col) -> do
                    row <- findEquationRow matG n col
                    scale <- unsafeReadArray matG (row * n + col)
                    let !s = if abs scale > 1.0e-9 then scale else 1.0
                    unsafeWriteArray rhsRe row (mag * cos ph * s)
                    unsafeWriteArray rhsIm row (mag * sin ph * s)
                Nothing ->
                    applySensitivityStimulus
                        mem
                        ams
                        fNom
                        rhsRe
                        rhsIm
                        n
                        mEqu
                        srcReg
                        mag
                        ph
        else case acInputSignal cfg of
            Just (QuantityName inName) -> do
                let matchReg =
                        [ reg
                        | (path, reg) <- Map.toList (ldSymbolRegs lowered)
                        , Just inName
                                == (T.unpack <$> listToMaybe (reverse path))
                            || inName == T.unpack (T.intercalate "." path)
                        ]
                case matchReg of
                    (reg : _)
                        | Just (ColumnIndex col) <-
                            Map.lookup reg regToColMap -> do
                            row <- findEquationRow matG n col
                            scale <- unsafeReadArray matG (row * n + col)
                            let !s = if abs scale > 1.0e-9 then scale else 1.0
                            unsafeWriteArray rhsRe row (1.0 * s)
                    (reg : _) ->
                        applySensitivityStimulus
                            mem
                            ams
                            fNom
                            rhsRe
                            rhsIm
                            n
                            mEqu
                            reg
                            1.0
                            0.0
                    _ -> unsafeWriteArray rhsRe 0 1.0
            Nothing ->
                -- Default unit excitation on first equation row
                unsafeWriteArray rhsRe 0 1.0
    where
        findEquationRow :: IOUArray Int Double -> Int -> Int -> IO Int
        findEquationRow !mg !dim !col =
            fromMaybe col <$> findIsolatedDriverRow mg dim col

        applySensitivityStimulus
            :: MemoryPool
            -> AMSState
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> IOUArray Int Double
            -> Int
            -> Int
            -> MemIndex
            -> Double
            -> Double
            -> IO ()
        applySensitivityStimulus
            !mp
            !amsState
            !fnArr
            !rRe
            !rIm
            !dim
            !equCount
            !srcReg
            !mag
            !ph = do
                let !equArr = amsEquResRegs amsState
                origVal <- unsafeReadArray (mpReals mp) srcReg
                let !eps = 1.0e-6
                unsafeWriteArray (mpReals mp) srcReg (origVal + eps)
                forM_ [0 .. equCount - 1] $ \i -> do
                    r <- unsafeReadArray equArr i
                    unsafeWriteArray (mpReals mp) r 0.0
                runCombStep (amsEvalDAEs amsState) mp
                forM_ [0 .. min dim equCount - 1] $ \i -> do
                    r <- unsafeReadArray equArr i
                    fPert <- unsafeReadArray (mpReals mp) r
                    fn <- unsafeReadArray fnArr i
                    let !dF_dSrc = (fPert - fn) / eps
                    when (abs dF_dSrc > 1.0e-9) $ do
                        let !bRe = -dF_dSrc * (mag * cos ph)
                            !bIm = -dF_dSrc * (mag * sin ph)
                        currRe <- unsafeReadArray rRe i
                        currIm <- unsafeReadArray rIm i
                        unsafeWriteArray rRe i (currRe + bRe)
                        unsafeWriteArray rIm i (currIm + bIm)
                unsafeWriteArray (mpReals mp) srcReg origVal

-- | Collect complex phasors into a map from name to complex value.
harvestPhasors
    :: Int
    -> ColToNameMap
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IO PhasorMap
harvestPhasors !n colToNameMap solRe solIm = do
    pairs <- forM [0 .. n - 1] $ \col -> do
        re <- unsafeReadArray solRe col
        im <- unsafeReadArray solIm col
        let colIdx = ColumnIndex col
            !name =
                Map.findWithDefault
                    (QuantityName ("q_" ++ show col))
                    colIdx
                    colToNameMap
            !qText = T.pack (unQuantityName name)
            !leaf = case reverse (T.splitOn "." qText) of
                (l : _) -> QuantityName (T.unpack l)
                [] -> name
            !cVal = re :+ im
        pure [(name, cVal), (leaf, cVal)]
    pure (Map.fromList (concat pairs))

-- | Determine which output signals should be tracked in the CSV and summary.
determineOutputSignals :: ACConfig -> ColToNameMap -> [QuantityName]
determineOutputSignals cfg colToNameMap
    | not (null (acOutputSignals cfg)) =
        let allNames = Map.elems colToNameMap
            matchSig req =
                let reqStr = unQuantityName req
                    matches =
                        filter
                            ( \full ->
                                let fStr = unQuantityName full
                                 in fStr == reqStr || ('.' : reqStr) `isSuffixOf` fStr
                            )
                            allNames
                 in case matches of
                        (m : _) -> m
                        [] -> req
         in map matchSig (acOutputSignals cfg)
    | otherwise =
        let allNames = Map.elems colToNameMap
            isInternal qn =
                let s = unQuantityName qn
                 in "._u" `isSuffixOf` s
                        || "_dot" `isSuffixOf` s
                        || "_contrib" `isSuffixOf` s
            filtered = filter (not . isInternal) allNames
         in if null filtered then allNames else filtered
    where
        isSuffixOf suffix str = T.pack suffix `T.isSuffixOf` T.pack str

-- | Locate an isolated equation row in @matG@ whose only non-zero entry
-- is in column @col@, indicating a direct driver equation for that quantity.
findIsolatedDriverRow :: IOUArray Int Double -> Int -> Int -> IO (Maybe Int)
findIsolatedDriverRow !mg !dim !col = checkRow 0
    where
        checkRow :: Int -> IO (Maybe Int)
        checkRow !r
            | r >= dim = pure Nothing
            | otherwise = do
                diagVal <- abs <$> unsafeReadArray mg (r * dim + col)
                if diagVal > 1.0e-6
                    then do
                        rowIsolated <- isIsolatedRow r col 0
                        if rowIsolated
                            then pure (Just r)
                            else checkRow (r + 1)
                    else checkRow (r + 1)

        isIsolatedRow :: Int -> Int -> Int -> IO Bool
        isIsolatedRow !r !targetCol !c
            | c >= dim = pure True
            | c == targetCol = isIsolatedRow r targetCol (c + 1)
            | otherwise = do
                v <- abs <$> unsafeReadArray mg (r * dim + c)
                if v > 1.0e-6
                    then pure False
                    else isIsolatedRow r targetCol (c + 1)
