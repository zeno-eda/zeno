{-# LANGUAGE OverloadedStrings #-}

module Main where

import System.Exit (exitFailure, exitSuccess)

import qualified CLITest
import qualified CTest
import qualified ClockGatingTest
import qualified ElabTest
import qualified FFTTest
import qualified FSTTest
import qualified LibraryTest
import qualified MeasTest
import qualified OptimizerTest
import qualified TFTest
import qualified VMTest

main :: IO ()
main = do
    vmResults <- VMTest.runVMTests
    cResults <- CTest.runCTests
    elabResults <- ElabTest.runElabTests
    optResults <- OptimizerTest.runOptimizerTests
    allocResults <- OptimizerTest.runAllocatorTests
    clockGatingResults <- ClockGatingTest.runClockGatingTests
    fstResults <- FSTTest.runFSTTests
    fftResults <- FFTTest.runFFTTests
    measResults <- MeasTest.runMeasTests
    tfResults <- TFTest.runTFTests
    libResults <- LibraryTest.runLibraryTests
    cliResults <- CLITest.runCLITests

    let allResults =
            vmResults
                ++ cResults
                ++ elabResults
                ++ optResults
                ++ allocResults
                ++ clockGatingResults
                ++ fstResults
                ++ fftResults
                ++ measResults
                ++ tfResults
                ++ libResults
                ++ cliResults
    if all id allResults
        then exitSuccess
        else exitFailure
