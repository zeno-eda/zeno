{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.TF
-- Description : Small-Signal DC Transfer Function (.tf) Analysis engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- Implements small-signal DC transfer function analysis (@--tf@) for
-- IEEE 1076.1 VHDL-AMS. Solves the quiescent DC operating point at $t = 0$,
-- extracts the static conductance Jacobian $G = J(0)$, and computes DC
-- small-signal gain, input resistance ($R_{in}$), and output resistance
-- ($R_{out}$).
--
module Zeno.Execution.TF
    ( runTFAnalysis
    , solveTFAnalysis
    , evaluateTFOnJacobian
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray)
import Data.Foldable (forM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Text as T

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR (BranchInfo (..), MemIndex)
import Zeno.Execution.AC
    ( buildRegToColMap
    , computeJacobian
    , findIsolatedDriverRow
    )
import Zeno.Execution.AC.Types
    ( ColumnIndex (..)
    , QuantityName (..)
    , RegToColMap
    )
import Zeno.Execution.AMS
    ( solveAMSOperatingPoint
    , solveLinearSystem
    )
import Zeno.Execution.LoweredDesign (LoweredAMS (..), LoweredDesign (..))
import Zeno.Execution.TF.TermPlot (printTFSummary, writeTFCsv)
import Zeno.Execution.TF.Types
    ( QuantityDomain (..)
    , TFConfig (..)
    , TFResult (..)
    , TFStatus (..)
    , inferGainUnit
    , openCircuitResistance
    )
import Zeno.Execution.Types
    ( AMSState (..)
    , MemoryPool (..)
    , SimState (..)
    , amsAlgRegs
    , amsDiffQuantRegs
    , amsEquResRegs
    , amsNumAlg
    , amsNumDiff
    , amsNumEqus
    , amsWorkActive
    )

-- | Resolved branch port context for a quantity register.
data PortContext = PortContext
    { pcDomain :: !QuantityDomain
    , pcPlusTerm :: ![T.Text]
    , pcMinusTerm :: ![T.Text]
    , pcAcrossRegs :: ![MemIndex]
    , pcThroughRegs :: ![MemIndex]
    }
    deriving (Eq, Show)

-- | Execute small-signal DC transfer function analysis (@--tf@) on a design,
-- printing the terminal summary and optionally exporting CSV.
runTFAnalysis
    :: MemoryPool
    -> LoweredDesign
    -> SimState
    -> TFConfig
    -> IO TFResult
runTFAnalysis mem lowered simState cfg = do
    res <- solveTFAnalysis mem lowered simState cfg
    printTFSummary res
    case tfOutputFile cfg of
        Just path -> writeTFCsv path res
        Nothing -> pure ()
    pure res

-- | Solve small-signal DC transfer function analysis (@--tf@) silently,
-- returning the structured 'TFResult' without terminal output or CSV I/O.
solveTFAnalysis
    :: MemoryPool
    -> LoweredDesign
    -> SimState
    -> TFConfig
    -> IO TFResult
solveTFAnalysis mem lowered simState cfg = do
    (dcState, _) <- solveAMSOperatingPoint mem simState
    let !ams = simAMS dcState
        !nAlg = amsNumAlg ams
        !nDiff = amsNumDiff ams
        !nAct = nAlg + nDiff
        !mEqu = amsNumEqus ams
        !n = min nAct mEqu

    if n <= 0
        then
            pure $
                failedTFResult
                    cfg
                    "No active analog quantities or equations in design."
        else do
            forM_ [0 .. nAlg - 1] $ \i -> do
                r <- unsafeReadArray (amsAlgRegs ams) i
                unsafeWriteArray (amsWorkActive ams) i r
            forM_ [0 .. nDiff - 1] $ \i -> do
                r <- unsafeReadArray (amsDiffQuantRegs ams) i
                unsafeWriteArray (amsWorkActive ams) (nAlg + i) r

            matG <- newArray (0, n * n - 1) 0.0 :: IO (IOUArray Int Double)
            fNom <- newArray (0, mEqu - 1) 0.0 :: IO (IOUArray Int Double)
            computeJacobian mem ams fNom matG 0.0
            regToColMap <- buildRegToColMap ams n
            evaluateTFOnJacobian lowered regToColMap matG n cfg

-- | Evaluate DC transfer gain, input resistance, and output resistance directly
-- from a precomputed DC Jacobian matrix @matG@.
evaluateTFOnJacobian
    :: LoweredDesign
    -> RegToColMap
    -> IOUArray Int Double
    -> Int
    -> TFConfig
    -> IO TFResult
evaluateTFOnJacobian lowered regToCol !matG !n cfg =
    case (resolveQty (tfOutputSignal cfg), resolveQty (tfInputSource cfg)) of
        (Nothing, _) ->
            pure
                $ failedTFResult cfg
                $ "Output quantity not found: "
                    ++ unQuantityName (tfOutputSignal cfg)
        (_, Nothing) ->
            pure
                $ failedTFResult cfg
                $ "Input source quantity not found: "
                    ++ unQuantityName (tfInputSource cfg)
        (Just outReg, Just inReg) ->
            case (Map.lookup outReg regToCol, Map.lookup inReg regToCol) of
                (Nothing, _) ->
                    pure
                        $ failedTFResult cfg
                        $ "Output quantity has no active DAE column: "
                            ++ unQuantityName (tfOutputSignal cfg)
                (_, Nothing) ->
                    pure
                        $ failedTFResult cfg
                        $ "Input source has no active DAE column: "
                            ++ unQuantityName (tfInputSource cfg)
                (Just (ColumnIndex colOut), Just (ColumnIndex colIn)) -> do
                    let outCtx = classifyQuantity lowered outReg
                        inCtx = classifyQuantity lowered inReg
                        unit =
                            inferGainUnit
                                (pcDomain outCtx)
                                (pcDomain inCtx)
                    mRowIn <- findDriverRow matG n regToCol lowered colIn
                    case mRowIn of
                        Nothing ->
                            pure
                                $ failedTFResult cfg
                                $ "No independent driver equation found for "
                                    ++ unQuantityName (tfInputSource cfg)
                        Just rowIn -> do
                            workA <- newArray (0, n * n - 1) 0.0
                            bIn <- newArray (0, n - 1) 0.0
                            dxIn <- newArray (0, n - 1) 0.0
                            scale <- unsafeReadArray matG (rowIn * n + colIn)
                            unsafeWriteArray bIn rowIn scale

                            copyMatrix n matG workA
                            solveLinearSystem n workA bIn dxIn

                            !gain <- unsafeReadArray dxIn colOut
                            !rIn <-
                                computeInputImpedance
                                    lowered
                                    regToCol
                                    dxIn
                                    colIn
                                    inCtx
                            !rOut <-
                                computeOutputImpedance
                                    lowered
                                    regToCol
                                    matG
                                    workA
                                    n
                                    colOut
                                    outCtx

                            pure
                                TFResult
                                    { tfResOutput = tfOutputSignal cfg
                                    , tfResInput = tfInputSource cfg
                                    , tfResGain = gain
                                    , tfResGainUnit = unit
                                    , tfResInputZ = rIn
                                    , tfResOutputZ = rOut
                                    , tfResStatus = TFSuccess
                                    }
    where
        amsData = ldAMS lowered
        resolveQty :: QuantityName -> Maybe MemIndex
        resolveQty (QuantityName raw) =
            let tTarget = T.pack raw
                lTarget = T.toLower tTarget
                envList = Map.toList (ldSymbolRegs lowered)
                exactMatches =
                    [ reg
                    | (path, reg) <- envList
                    , tTarget == T.intercalate "." path
                        || Just tTarget == listToMaybe (reverse path)
                    ]
                ciMatches =
                    [ reg
                    | (path, reg) <- envList
                    , lTarget == T.toLower (T.intercalate "." path)
                        || Just lTarget
                            == (T.toLower <$> listToMaybe (reverse path))
                    ]
                potMatches =
                    [ reg
                    | (nodePath, reg) <- Map.toList (lamsNodePotentials amsData)
                    , lTarget == T.toLower (T.intercalate "." nodePath)
                        || Just lTarget
                            == (T.toLower <$> listToMaybe (reverse nodePath))
                    ]
             in listToMaybe (exactMatches ++ ciMatches ++ potMatches)

-- | Build failed 'TFResult' with diagnostic message.
failedTFResult :: TFConfig -> String -> TFResult
failedTFResult cfg msg =
    TFResult
        { tfResOutput = tfOutputSignal cfg
        , tfResInput = tfInputSource cfg
        , tfResGain = 0.0
        , tfResGainUnit = "V/V"
        , tfResInputZ = openCircuitResistance
        , tfResOutputZ = openCircuitResistance
        , tfResStatus = TFFailed msg
        }

-- | Copy dense @n x n@ array from @src@ into @dst@.
copyMatrix :: Int -> IOUArray Int Double -> IOUArray Int Double -> IO ()
copyMatrix !n !src !dst = do
    let !n2 = n * n
    forM_ [0 .. n2 - 1] $ \idx -> do
        v <- unsafeReadArray src idx
        unsafeWriteArray dst idx v

-- | Canonicalize a terminal path via DSU root lookup and reference terminals.
findRootTerminal :: LoweredAMS -> [T.Text] -> [T.Text]
findRootTerminal amsData name = case Map.lookup name (lamsTerminals amsData) of
    Nothing -> canonicalizeRef name
    Just parent
        | parent == name -> canonicalizeRef name
        | otherwise -> findRootTerminal amsData parent
    where
        refs = map T.toLower (lamsRefTerminals amsData)
        canonicalizeRef root
            | (lastSeg : _) <- reverse root
            , T.toLower lastSeg `elem` refs =
                ["ground"]
            | otherwise = root

-- | Classify a quantity register into voltage/current/scalar domain and port.
classifyQuantity :: LoweredDesign -> MemIndex -> PortContext
classifyQuantity lowered qReg =
    case branchMatches of
        (ctx : _) -> ctx
        [] -> case potMatches of
            (nodePath : _) ->
                PortContext
                    { pcDomain = DomainVoltage
                    , pcPlusTerm = findRootTerminal amsData nodePath
                    , pcMinusTerm = ["ground"]
                    , pcAcrossRegs = [qReg]
                    , pcThroughRegs = []
                    }
            [] ->
                PortContext
                    { pcDomain = DomainScalar
                    , pcPlusTerm = ["ground"]
                    , pcMinusTerm = ["ground"]
                    , pcAcrossRegs = []
                    , pcThroughRegs = []
                    }
    where
        amsData = ldAMS lowered
        env = ldSymbolRegs lowered
        lookupRegs paths =
            [idx | p <- paths, Just idx <- [Map.lookup p env]]

        mkBranchCtx br dom =
            let pCanon = findRootTerminal amsData (brPlus br)
                mCanon = maybe ["ground"] (findRootTerminal amsData) (brMinus br)
             in PortContext
                    { pcDomain = dom
                    , pcPlusTerm = pCanon
                    , pcMinusTerm = mCanon
                    , pcAcrossRegs = lookupRegs (brAcross br)
                    , pcThroughRegs = lookupRegs (brThrough br)
                    }

        branchMatches =
            [ mkBranchCtx br DomainVoltage
            | br <- lamsBranches amsData
            , qReg `elem` lookupRegs (brAcross br)
            ]
                ++ [ mkBranchCtx br DomainCurrent
                   | br <- lamsBranches amsData
                   , qReg `elem` lookupRegs (brThrough br)
                   ]

        potMatches =
            [ nodePath
            | (nodePath, reg) <- Map.toList (lamsNodePotentials amsData)
            , reg == qReg
            ]

-- | Find independent driver equation row for input source column @colIn@.
-- First searches for an isolated row; falls back to non-KVL driver rows.
findDriverRow
    :: IOUArray Int Double
    -> Int
    -> RegToColMap
    -> LoweredDesign
    -> Int
    -> IO (Maybe Int)
findDriverRow !matG !n regToCol lowered !colIn = do
    isolated <- findIsolatedDriverRow matG n colIn
    case isolated of
        Just r -> pure (Just r)
        Nothing -> findNonKVLDriverRow 0
    where
        potCols =
            [ c
            | reg <- Map.elems (lamsNodePotentials (ldAMS lowered))
            , Just (ColumnIndex c) <- [Map.lookup reg regToCol]
            ]

        findNonKVLDriverRow :: Int -> IO (Maybe Int)
        findNonKVLDriverRow !r
            | r >= n = pure Nothing
            | otherwise = do
                val <- abs <$> unsafeReadArray matG (r * n + colIn)
                if val > 1.0e-6
                    then do
                        hasPot <- anyNonZero r potCols
                        if not hasPot
                            then pure (Just r)
                            else findNonKVLDriverRow (r + 1)
                    else findNonKVLDriverRow (r + 1)

        anyNonZero :: Int -> [Int] -> IO Bool
        anyNonZero !r [] = pure False
        anyNonZero !r (c : cs) = do
            v <- abs <$> unsafeReadArray matG (r * n + c)
            if v > 1.0e-6 then pure True else anyNonZero r cs

-- | Extract small-signal input resistance $R_{in} = -\Delta V / \Delta I$
-- from the excitation solution vector @dxIn@.
computeInputImpedance
    :: LoweredDesign
    -> RegToColMap
    -> IOUArray Int Double
    -> Int
    -> PortContext
    -> IO Double
computeInputImpedance lowered regToCol !dxIn !colIn ctx =
    case pcDomain ctx of
        DomainScalar -> pure openCircuitResistance
        DomainVoltage -> do
            !dV <- unsafeReadArray dxIn colIn
            !dI <- readThroughDelta
            pure (safeImpedance dV dI)
        DomainCurrent -> do
            !dI <- unsafeReadArray dxIn colIn
            !dV <- readAcrossDelta
            pure (safeImpedance dV dI)
    where
        amsData = ldAMS lowered
        safeImpedance !dV !dI
            | abs dI <= 1.0e-20 * max 1.0 (abs dV) = openCircuitResistance
            | otherwise = negate (dV / dI)

        readThroughDelta :: IO Double
        readThroughDelta = case pcThroughRegs ctx of
            (iReg : _)
                | Just (ColumnIndex c) <- Map.lookup iReg regToCol ->
                    unsafeReadArray dxIn c
            _ -> pure 0.0

        readAcrossDelta :: IO Double
        readAcrossDelta = case pcAcrossRegs ctx of
            (vReg : _)
                | Just (ColumnIndex c) <- Map.lookup vReg regToCol ->
                    unsafeReadArray dxIn c
            _ -> do
                uP <- readNodeDelta (pcPlusTerm ctx)
                uM <- readNodeDelta (pcMinusTerm ctx)
                pure (uP - uM)

        readNodeDelta :: [T.Text] -> IO Double
        readNodeDelta ["ground"] = pure 0.0
        readNodeDelta node =
            let canon = findRootTerminal amsData node
             in case Map.lookup canon (lamsNodePotentials amsData) of
                    Just uReg
                        | Just (ColumnIndex c) <- Map.lookup uReg regToCol ->
                            unsafeReadArray dxIn c
                    _ -> pure 0.0

-- | Extract Thévenin output resistance $R_{out}$ by injecting a unit test
-- current across the output port (or unit voltage for current sensors).
computeOutputImpedance
    :: LoweredDesign
    -> RegToColMap
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> Int
    -> Int
    -> PortContext
    -> IO Double
computeOutputImpedance lowered regToCol !matG !workA !n !colOut ctx =
    case pcDomain ctx of
        DomainScalar -> pure openCircuitResistance
        DomainVoltage -> measurePortKCLImpedance
        DomainCurrent -> do
            case pcAcrossRegs ctx of
                (vReg : _)
                    | Just (ColumnIndex cV) <- Map.lookup vReg regToCol -> do
                        mRowV <- findIsolatedDriverRow matG n cV
                        case mRowV of
                            Just rowV -> do
                                bOut <- newArray (0, n - 1) 0.0
                                dxOut <- newArray (0, n - 1) 0.0
                                s <- unsafeReadArray matG (rowV * n + cV)
                                unsafeWriteArray bOut rowV s
                                copyMatrix n matG workA
                                solveLinearSystem n workA bOut dxOut
                                dI <- unsafeReadArray dxOut colOut
                                if abs dI <= 1.0e-20
                                    then pure openCircuitResistance
                                    else pure (negate (1.0 / dI))
                            Nothing -> pure openCircuitResistance
                _ -> pure openCircuitResistance
    where
        measurePortKCLImpedance = do
            bOut <- newArray (0, n - 1) 0.0
            dxOut <- newArray (0, n - 1) 0.0
            injP <-
                injectNodeCurrent
                    matG
                    n
                    regToCol
                    lowered
                    bOut
                    (pcPlusTerm ctx)
                    1.0
            injM <-
                injectNodeCurrent
                    matG
                    n
                    regToCol
                    lowered
                    bOut
                    (pcMinusTerm ctx)
                    (-1.0)
            if not injP && not injM
                then pure openCircuitResistance
                else do
                    copyMatrix n matG workA
                    solveLinearSystem n workA bOut dxOut
                    dV <- unsafeReadArray dxOut colOut
                    if isNaN dV
                        || isInfinite dV
                        || abs dV >= 0.5 * openCircuitResistance
                        then pure openCircuitResistance
                        else pure dV

-- | Inject a test current @iVal@ into the KCL equation row of @node@.
-- Returns 'True' if an injection point was found.
injectNodeCurrent
    :: IOUArray Int Double
    -> Int
    -> RegToColMap
    -> LoweredDesign
    -> IOUArray Int Double
    -> [T.Text]
    -> Double
    -> IO Bool
injectNodeCurrent !matG !n regToCol lowered !bVec rawNode !iVal
    | canonNode == ["ground"] = pure False
    | otherwise = case branchTerms of
        [] -> pure False
        [(colSingle, sgn)] -> do
            mRow <- findIsolatedDriverRow matG n colSingle
            case mRow of
                Nothing -> pure False
                Just r -> do
                    s <- unsafeReadArray matG (r * n + colSingle)
                    prev <- unsafeReadArray bVec r
                    unsafeWriteArray bVec r (prev + iVal * sgn * s)
                    pure True
        _ -> do
            let coeffMap = IM.fromListWith (+) branchTerms
            mRow <- findMatchingKCLRow coeffMap 0
            case mRow of
                Nothing -> pure False
                Just r -> do
                    prev <- unsafeReadArray bVec r
                    unsafeWriteArray bVec r (prev + iVal)
                    pure True
    where
        amsData = ldAMS lowered
        canonNode = findRootTerminal amsData rawNode
        env = ldSymbolRegs lowered
        lookupRegs paths =
            [idx | p <- paths, Just idx <- [Map.lookup p env]]

        branchTerms =
            concat
                [ let pC = findRootTerminal amsData (brPlus br)
                      mC = maybe ["ground"] (findRootTerminal amsData) (brMinus br)
                      tCols =
                        [ c
                        | reg <- lookupRegs (brThrough br)
                        , Just (ColumnIndex c) <- [Map.lookup reg regToCol]
                        ]
                      pTerm = if pC == canonNode then [(c, 1.0) | c <- tCols] else []
                      mTerm = if mC == canonNode then [(c, -1.0) | c <- tCols] else []
                   in pTerm ++ mTerm
                | br <- lamsBranches amsData
                ]

        findMatchingKCLRow :: IM.IntMap Double -> Int -> IO (Maybe Int)
        findMatchingKCLRow coeffMap !r
            | r >= n = pure Nothing
            | otherwise = do
                ok <- checkCols coeffMap r 0
                if ok
                    then pure (Just r)
                    else findMatchingKCLRow coeffMap (r + 1)

        checkCols :: IM.IntMap Double -> Int -> Int -> IO Bool
        checkCols coeffMap !r !c
            | c >= n = pure True
            | otherwise = do
                val <- unsafeReadArray matG (r * n + c)
                let expected = IM.findWithDefault 0.0 c coeffMap
                if abs (val - expected) > 1.0e-4
                    then pure False
                    else checkCols coeffMap r (c + 1)
