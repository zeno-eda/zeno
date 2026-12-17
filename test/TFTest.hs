{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : TFTest
-- Description : Unit and end-to-end tests for Small-Signal DC Transfer Function
--
module TFTest
    ( runTFTests
    )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Zeno
    ( AnalyzedDesign
    , TraceConfig (TraceNone)
    , analyzeParsedDesign
    , defaultSymbolTable
    , elaborate
    , lowerDesignIO
    , parseVHDLText
    )
import Zeno.Execution.AC.Types (QuantityName (..))
import Zeno.Execution.LoweredDesign (LoweredDesign (..))
import Zeno.Execution.TF (solveTFAnalysis)
import Zeno.Execution.TF.TermPlot (formatResistance)
import Zeno.Execution.TF.Types
    ( TFConfig (..)
    , TFResult (..)
    , TFStatus (..)
    , openCircuitResistance
    )
import Zeno.Execution.Types (newMemoryPool)
import Zeno.Execution.VM (compileSimStateFromLowered, initAMSStateFromLowered)

-- | Helper to compile and execute DC transfer function on a VHDL-AMS model.
runVHDLTF :: T.Text -> T.Text -> TFConfig -> IO (Either String TFResult)
runVHDLTF srcCode topEnt tfCfg =
    case parseVHDLText srcCode of
        Left err -> pure (Left ("FrontendError: " ++ show err))
        Right parsed -> case analyzeParsedDesign parsed defaultSymbolTable of
            Left (_, _, err) ->
                pure (Left ("SemanticError: " ++ show err))
            Right analyzed -> do
                let ed = elaborate True TraceNone (Just topEnt) analyzed
                lowered <- lowerDesignIO ed
                mem <- newMemoryPool (0, fromIntegral (ldTotalMemSize lowered + 1000))
                simRaw <- compileSimStateFromLowered lowered
                simInit <- initAMSStateFromLowered mem lowered simRaw
                Right <$> solveTFAnalysis mem lowered simInit tfCfg

-- | Run all Small-Signal DC Transfer Function tests.
runTFTests :: IO [Bool]
runTFTests = do
    putStrLn "\n=== Running Small-Signal DC Transfer Function Tests ==="
    r1 <- testResistiveDivider
    r2 <- testDependentAmplifier
    r3 <- testNonlinearDiode
    r4 <- testCurrentInputTransresistance
    r5 <- testFloatingBridgeOutput
    r6 <- testFormattingAndErrors
    let allRes = [r1, r2, r3, r4, r5, r6]
        passed = length (filter id allRes)
        total = length allRes
    putStrLn $ "TF Tests Passed: " ++ show passed ++ " / " ++ show total
    pure allRes

reportTest :: String -> Bool -> IO Bool
reportTest name ok = do
    putStrLn $ (if ok then "PASS: " else "FAIL: ") ++ name
    pure ok

near :: Double -> Double -> Double -> Bool
near expected actual tol = abs (expected - actual) <= tol

testResistiveDivider :: IO Bool
testResistiveDivider = do
    let vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_div is end entity;"
                , "architecture sim of tf_div is"
                , "    terminal p_in, p_out : electrical;"
                , "    quantity v_in across i_in through p_in to ground;"
                , "    quantity v_r1 across i_r1 through p_in to p_out;"
                , "    quantity v_out across i_r2 through p_out to ground;"
                , "begin"
                , "    v_in == 5.0;"
                , "    v_r1 == i_r1 * 1000.0;"
                , "    v_out == i_r2 * 2000.0;"
                , "end architecture;"
                ]
        cfg = TFConfig (QuantityName "v_out") (QuantityName "v_in") Nothing
    eRes <- runVHDLTF vhdl "tf_div" cfg
    case eRes of
        Left _ -> reportTest "Resistive Divider TF" False
        Right res ->
            let ok =
                    tfResStatus res == TFSuccess
                        && near (2.0 / 3.0) (tfResGain res) 1.0e-5
                        && near 3000.0 (tfResInputZ res) 1.0e-2
                        && near (2000.0 / 3.0) (tfResOutputZ res) 1.0e-2
                        && tfResGainUnit res == "V/V"
             in reportTest "Resistive Divider TF" ok

testDependentAmplifier :: IO Bool
testDependentAmplifier = do
    let vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_amp is end entity;"
                , "architecture sim of tf_amp is"
                , "    terminal p_in, p_amp, p_out : electrical;"
                , "    quantity v_in across i_in through p_in to ground;"
                , "    quantity v_amp across i_amp through p_amp to ground;"
                , "    quantity v_rout across i_rout through p_amp to p_out;"
                , "    quantity v_out across i_load through p_out to ground;"
                , "begin"
                , "    v_in == 2.0;"
                , "    i_in == 0.0;"
                , "    v_amp == -10.0 * v_in;"
                , "    v_rout == i_rout * 500.0;"
                , "    v_out == i_load * 2000.0;"
                , "end architecture;"
                ]
        cfg = TFConfig (QuantityName "v_out") (QuantityName "v_in") Nothing
    eRes <- runVHDLTF vhdl "tf_amp" cfg
    case eRes of
        Left _ -> reportTest "VCVS Inverting Amplifier TF" False
        Right res ->
            let ok =
                    tfResStatus res == TFSuccess
                        && near (-8.0) (tfResGain res) 1.0e-5
                        && tfResInputZ res >= 0.5 * openCircuitResistance
                        && near 400.0 (tfResOutputZ res) 1.0e-2
             in reportTest "VCVS Inverting Amplifier TF" ok

testNonlinearDiode :: IO Bool
testNonlinearDiode = do
    let vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.math_real.all;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_diode is end entity;"
                , "architecture sim of tf_diode is"
                , "    terminal p_in, p_out : electrical;"
                , "    quantity v_in across i_in through p_in to ground;"
                , "    quantity v_r1 across i_r1 through p_in to p_out;"
                , "    quantity v_out across i_d through p_out to ground;"
                , "    quantity v_r2 across i_r2 through p_out to ground;"
                , "begin"
                , "    v_in == 2.0;"
                , "    v_r1 == i_r1 * 1000.0;"
                , "    i_d == 1.0e-14 * (exp(v_out / 0.02586492) - 1.0);"
                , "    v_r2 == i_r2 * 2000.0;"
                , "end architecture;"
                ]
        cfg = TFConfig (QuantityName "v_out") (QuantityName "v_in") Nothing
    eRes <- runVHDLTF vhdl "tf_diode" cfg
    case eRes of
        Left _ -> reportTest "Nonlinear Diode Attenuator TF" False
        Right res ->
            let ok =
                    tfResStatus res == TFSuccess
                        && near 0.0245053 (tfResGain res) 1.0e-4
                        && near 1025.12 (tfResInputZ res) 0.5
                        && near 24.5053 (tfResOutputZ res) 0.1
             in reportTest "Nonlinear Diode Attenuator TF" ok

testCurrentInputTransresistance :: IO Bool
testCurrentInputTransresistance = do
    let vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_curr is end entity;"
                , "architecture sim of tf_curr is"
                , "    terminal p_in, p_out : electrical;"
                , "    quantity v_in across i_in through ground to p_in;"
                , "    quantity v_r1 across i_r1 through p_in to p_out;"
                , "    quantity v_out across i_r2 through p_out to ground;"
                , "begin"
                , "    i_in == 1.0e-3;"
                , "    v_r1 == i_r1 * 1000.0;"
                , "    v_out == i_r2 * 2000.0;"
                , "end architecture;"
                ]
        cfg = TFConfig (QuantityName "v_out") (QuantityName "i_in") Nothing
    eRes <- runVHDLTF vhdl "tf_curr" cfg
    case eRes of
        Left _ -> reportTest "Current Input Transresistance TF" False
        Right res ->
            let ok =
                    tfResStatus res == TFSuccess
                        && near 2000.0 (tfResGain res) 1.0e-2
                        && near 3000.0 (tfResInputZ res) 1.0e-2
                        && near 2000.0 (tfResOutputZ res) 1.0e-2
                        && tfResGainUnit res == "V/A"
             in reportTest "Current Input Transresistance TF" ok

testFloatingBridgeOutput :: IO Bool
testFloatingBridgeOutput = do
    let vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_bridge is end entity;"
                , "architecture sim of tf_bridge is"
                , "    terminal p_in, p_a, p_b : electrical;"
                , "    quantity v_in across i_in through p_in to ground;"
                , "    quantity v_r1 across i_r1 through p_in to p_a;"
                , "    quantity v_r2 across i_r2 through p_a to ground;"
                , "    quantity v_r3 across i_r3 through p_in to p_b;"
                , "    quantity v_r4 across i_r4 through p_b to ground;"
                , "    quantity v_diff across i_diff through p_a to p_b;"
                , "begin"
                , "    v_in == 10.0;"
                , "    v_r1 == i_r1 * 1000.0;"
                , "    v_r2 == i_r2 * 3000.0;"
                , "    v_r3 == i_r3 * 2000.0;"
                , "    v_r4 == i_r4 * 2000.0;"
                , "    i_diff == 0.0;"
                , "end architecture;"
                ]
        cfg = TFConfig (QuantityName "v_diff") (QuantityName "v_in") Nothing
    eRes <- runVHDLTF vhdl "tf_bridge" cfg
    case eRes of
        Left _ -> reportTest "Floating Bridge Differential Output TF" False
        Right res ->
            let ok =
                    tfResStatus res == TFSuccess
                        && near 0.25 (tfResGain res) 1.0e-5
                        && near 2000.0 (tfResInputZ res) 1.0e-2
                        && near 1750.0 (tfResOutputZ res) 1.0e-2
             in reportTest "Floating Bridge Differential Output TF" ok

testFormattingAndErrors :: IO Bool
testFormattingAndErrors = do
    let fmtOk =
            formatResistance 2500.0 == "2.5000 kOhms"
                && formatResistance openCircuitResistance
                    == "Open Circuit (> 1.0e20 Ohms)"
        vhdl =
            T.unlines
                [ "library ieee;"
                , "use ieee.electrical_systems.all;"
                , "entity tf_err is end entity;"
                , "architecture sim of tf_err is"
                , "    terminal p_in : electrical;"
                , "    quantity v_in across i_in through p_in to ground;"
                , "begin"
                , "    v_in == 1.0;"
                , "end architecture;"
                ]
        cfg =
            TFConfig
                (QuantityName "missing_qty")
                (QuantityName "v_in")
                Nothing
    eRes <- runVHDLTF vhdl "tf_err" cfg
    let errOk = case eRes of
            Right res -> case tfResStatus res of
                TFFailed _ -> True
                TFSuccess -> False
            Left _ -> False
    reportTest "Resistance Formatting & Missing Quantity Guard" (fmtOk && errOk)
