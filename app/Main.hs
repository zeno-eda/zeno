{-# LANGUAGE BangPatterns #-}

module Main where

import Control.Monad (unless, when)
import Data.Array (assocs, bounds, elems)
import Data.Array.IO (newArray, readArray)
import Data.Char (isDigit, toLower)
import Data.Foldable (mapM_)
import Data.IORef (newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (find, isSuffixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Traversable (forM)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.IO (BufferMode (..), hFlush, hSetBuffering, stdout)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Prelude hiding (mapM, mapM_)

import Zeno (zenoVersion)
import Zeno.Backend.C.Emit (CBackendResult (..), runCBackendWithResult)
import Zeno.Backend.C.Types (CConfig (..), defaultCConfig)
import Zeno.Elaboration
    ( ElaboratedDesign (..)
    , TraceConfig (..)
    , elaborateWithGenerics
    , parseGenericOverrideArg
    )
import qualified Zeno.Elaboration.IR as IR
import Zeno.Execution.AC (runACAnalysis)
import Zeno.Execution.AC.Types
    ( ACConfig (..)
    , ACSweepType (..)
    , FreqHz (..)
    , QuantityName (..)
    )
import Zeno.Execution.DC (runDCSweepAnalysis)
import Zeno.Execution.DC.Types
    ( DCConfig (..)
    , DCSweepMode (..)
    , DCSweepSpec (..)
    )
import Zeno.Execution.Disasm (disassembleTarget, printDirectory)
import Zeno.Execution.FFT (runFFTAnalysis)
import Zeno.Execution.FFT.Types
    ( FFTConfig (..)
    , WindowType (..)
    )
import Zeno.Execution.FST (closeFST, initFST)
import Zeno.Execution.Meas (runMeasurementAnalysis)
import Zeno.Execution.Meas.Types
    ( CrossingSpec (..)
    , MeasConfig (..)
    , MeasQuery (..)
    , configTargetSignals
    , defaultCrossingSpec
    )
import qualified Zeno.Execution.Meas.Types as Meas
import Zeno.Execution.TF (runTFAnalysis)
import Zeno.Execution.TF.Types (TFConfig (..), TFResult (..), TFStatus (..))
import Zeno.Execution.Types
    ( Process
    , ProcessG (..)
    , Subprogram
    , SubprogramG (..)
    , TrajectoryRef (..)
    , readSimAssertFailed
    , readSimExitCode
    , simTime
    )
import qualified Zeno.Execution.Types as Types
import Zeno.Execution.VM
    ( buildLoweredDesignIO
    , compileSimStateFromLowered
    , initAMSStateFromLowered
    , runSimulation
    )
import Zeno.Frontend
    ( FrontendError (..)
    , LexError (..)
    , ParseError (..)
    , ParsedDesign
    , SrcLoc (..)
    , SrcSpan (..)
    , assembleParsedDesign
    , parseSourceFile
    )
import Zeno.Frontend.Pretty (Pretty (..), bold, colorize, errorHeader, prettyStr, red, reset)
import Zeno.Library
    ( LibSearchEntry (..)
    , LibraryLoadError (..)
    , loadReferencedLibraries
    , orderLibrarySegments
    , parseLibPathArg
    , resolveLibSearchPaths
    )
import Zeno.Lowering.Design
    ( LoweredCombDAG (..)
    , LoweredDesign (..)
    , findSourceRegisterLowered
    , validateLoweredDesign
    )
import Zeno.Semantic
    ( AnalyzeError (..)
    , AnalyzedDesign (..)
    , analyzeMultiLibraryDesign
    , defaultSymbolTable
    )

-- | Target execution or code-generation backend.
data BackendTarget
    = BackendVM
    | BackendC
    | BackendWasmGC
    deriving (Show, Eq)

data ZenoOptions = ZenoOptions
    { optFilesRev :: [(T.Text, FilePath)]
    , optTrace :: IR.TraceConfig
    , optTopLevel :: Maybe T.Text
    , optStopTime :: Int
    , optDasm :: Maybe String
    , optOptimize :: Bool
    , optAsciiWave :: Bool
    , optWaveFile :: Maybe FilePath
    , optBackend :: Maybe BackendTarget
    , optOutput :: Maybe FilePath
    , optAC :: Maybe ACConfig
    , optDC :: Maybe DCConfig
    , optFFT :: Maybe FFTConfig
    , optMeas :: MeasConfig
    , optTF :: Maybe TFConfig
    , optVhpi :: [FilePath]
    , optLogLevel :: Int
    , optLibPaths :: [LibSearchEntry]
    , optWorkLib :: T.Text
    , optAutoOrder :: Bool
    , optCOptLevel :: Int
    , optGenerics :: [(T.Text, String)]
    }
    deriving (Show)

defaultOptions :: ZenoOptions
defaultOptions =
    ZenoOptions
        []
        IR.TraceAll
        Nothing
        1000000000000
        Nothing
        True
        False
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Meas.defaultConfig
        Nothing
        []
        0
        []
        (T.pack "work")
        True
        1
        []

-- | Parse a backend name for @--backend@.
parseBackendName :: String -> Either String BackendTarget
parseBackendName raw = case map toLower raw of
    "vm" -> Right BackendVM
    "c" -> Right BackendC
    "wasmgc" -> Right BackendWasmGC
    "wasm-gc" -> Right BackendWasmGC
    _ -> Left $ "Unknown backend '" ++ raw ++ "' (expected: vm, c, wasmgc)"

-- | Resolve the effective backend target and optional output file path from
-- CLI flags. Specifying @-o <path>@ without @--backend@ defaults to @wasmgc@
-- for @.wasm@ paths and @c@ otherwise.
resolveBackendTarget
    :: Maybe BackendTarget -> Maybe FilePath -> Either String (BackendTarget, Maybe FilePath)
resolveBackendTarget Nothing Nothing = Right (BackendVM, Nothing)
resolveBackendTarget (Just BackendVM) Nothing = Right (BackendVM, Nothing)
resolveBackendTarget (Just BackendVM) (Just _) =
    Left "Error: --backend vm cannot be combined with -o/--output"
resolveBackendTarget Nothing (Just outPath)
    | ".wasm" `isSuffixOf` map toLower outPath = Right (BackendWasmGC, Just outPath)
    | otherwise = Right (BackendC, Just outPath)
resolveBackendTarget (Just BackendC) mOut =
    Right (BackendC, mOut)
resolveBackendTarget (Just BackendWasmGC) mOut =
    Right (BackendWasmGC, Just (fromMaybe "design.wasm" mOut))

-- | Parse a diagnostic severity threshold for @--log-level@.
parseLogLevel :: String -> Either String Int
parseLogLevel raw = case map toLower raw of
    "note" -> Right 0
    "warning" -> Right 1
    "warn" -> Right 1
    "error" -> Right 2
    "failure" -> Right 3
    "none" -> Right 4
    "quiet" -> Right 4
    _ -> Left $ "Unknown log level '" ++ raw ++ "' (expected: note, warning, error, failure, none)"

-- | Parse a C compiler optimization tier for @--c-opt@.
parseCOptLevel :: String -> Either String Int
parseCOptLevel raw = case readMaybe raw of
    Just n | n >= 0 && n <= 3 -> Right n
    _ -> Left $ "Unknown C optimization level '" ++ raw ++ "' (expected: 0, 1, 2, or 3)"

parseArgs :: [String] -> ZenoOptions -> Either String ZenoOptions
parseArgs [] opts = Right opts
parseArgs ("--help" : _) _ = Left "help"
parseArgs ("--version" : _) _ = Left "version"
parseArgs ("-V" : _) _ = Left "version"
parseArgs ("--trace-all" : rest) opts = parseArgs rest (opts{optTrace = IR.TraceAll})
parseArgs ("--trace-none" : rest) opts = parseArgs rest (opts{optTrace = IR.TraceNone})
parseArgs ("--wave" : f : rest) opts = parseArgs rest (opts{optWaveFile = Just f})
parseArgs ("--vhpi" : f : rest) opts = parseArgs rest (opts{optVhpi = optVhpi opts ++ [f]})
parseArgs ("--vhpi" : []) _ = Left "Error: --vhpi requires a file argument"
parseArgs ("--log-level" : lvl : rest) opts = do
    n <- parseLogLevel lvl
    parseArgs rest (opts{optLogLevel = n})
parseArgs ("--log-level" : []) _ = Left "Error: --log-level requires a level argument"
parseArgs
    (('-' : '-' : 'l' : 'o' : 'g' : '-' : 'l' : 'e' : 'v' : 'e' : 'l' : '=' : lvl) : rest)
    opts = do
        n <- parseLogLevel lvl
        parseArgs rest (opts{optLogLevel = n})
parseArgs ("--trace-sig" : sig : rest) opts =
    let newSig = T.splitOn (T.pack ".") (T.pack sig)
        newTrace = case optTrace opts of
            IR.TraceSignals sigs -> IR.TraceSignals (sigs ++ [newSig])
            _ -> IR.TraceSignals [newSig]
     in parseArgs rest (opts{optTrace = newTrace})
parseArgs ("--top" : top : rest) opts =
    parseArgs rest (opts{optTopLevel = Just (T.pack top)})
parseArgs ("--no-opt" : rest) opts = parseArgs rest (opts{optOptimize = False})
parseArgs ("--c-opt" : lvl : rest) opts = do
    n <- parseCOptLevel lvl
    parseArgs rest (opts{optCOptLevel = n})
parseArgs ("--c-opt" : []) _ = Left "Error: --c-opt requires a level argument (0..3)"
parseArgs (('-' : '-' : 'c' : '-' : 'o' : 'p' : 't' : '=' : lvl) : rest) opts = do
    n <- parseCOptLevel lvl
    parseArgs rest (opts{optCOptLevel = n})
parseArgs ("--no-auto-order" : rest) opts = parseArgs rest (opts{optAutoOrder = False})
parseArgs ("--ascii-wave" : rest) opts = parseArgs rest (opts{optAsciiWave = True})
parseArgs ("--dasm" : arg@('-' : _) : rest) opts =
    parseArgs (arg : rest) (opts{optDasm = Just "all"})
parseArgs ("--dasm" : arg : rest) opts = parseArgs rest (opts{optDasm = Just arg})
parseArgs ("--dasm" : []) opts = Right (opts{optDasm = Just "all"})
parseArgs ("--stop-time" : t : rest) opts = case reads t of
    [(v, "")] -> parseArgs rest (opts{optStopTime = v})
    [(v, unit)] ->
        let mult = case unit of
                "fs" -> 1
                "ps" -> 1000
                "ns" -> 1000000
                "us" -> 1000000000
                "ms" -> 1000000000000
                "s" -> 1000000000000000
                _ -> 1
         in parseArgs rest (opts{optStopTime = v * mult})
    _ -> Left $ "Invalid stop time format: " ++ t
parseArgs ("--ac" : "dec" : ptsStr : f1Str : f2Str : rest) opts = do
    pts <- maybe (Left "Invalid point count for --ac dec") Right (readMaybe ptsStr)
    f1 <- parseFreq f1Str
    f2 <- parseFreq f2Str
    let cfg = case optAC opts of
            Just old -> old{acSweepType = ACDecade pts, acFStart = FreqHz f1, acFStop = FreqHz f2}
            Nothing -> ACConfig (ACDecade pts) (FreqHz f1) (FreqHz f2) "ac_response.csv" Nothing []
    parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac" : "oct" : ptsStr : f1Str : f2Str : rest) opts = do
    pts <- maybe (Left "Invalid point count for --ac oct") Right (readMaybe ptsStr)
    f1 <- parseFreq f1Str
    f2 <- parseFreq f2Str
    let cfg = case optAC opts of
            Just old -> old{acSweepType = ACOctave pts, acFStart = FreqHz f1, acFStop = FreqHz f2}
            Nothing -> ACConfig (ACOctave pts) (FreqHz f1) (FreqHz f2) "ac_response.csv" Nothing []
    parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac" : "lin" : ptsStr : f1Str : f2Str : rest) opts = do
    pts <- maybe (Left "Invalid point count for --ac lin") Right (readMaybe ptsStr)
    f1 <- parseFreq f1Str
    f2 <- parseFreq f2Str
    let cfg = case optAC opts of
            Just old -> old{acSweepType = ACLinear pts, acFStart = FreqHz f1, acFStop = FreqHz f2}
            Nothing -> ACConfig (ACLinear pts) (FreqHz f1) (FreqHz f2) "ac_response.csv" Nothing []
    parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac" : f1Str : f2Str : rest) opts = do
    f1 <- parseFreq f1Str
    f2 <- parseFreq f2Str
    let cfg = case optAC opts of
            Just old -> old{acSweepType = ACDecade 10, acFStart = FreqHz f1, acFStop = FreqHz f2}
            Nothing -> ACConfig (ACDecade 10) (FreqHz f1) (FreqHz f2) "ac_response.csv" Nothing []
    parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac-out" : outPath : rest) opts =
    let cfg = case optAC opts of
            Just old -> old{acOutputFile = outPath}
            Nothing -> ACConfig (ACDecade 10) (FreqHz 1.0) (FreqHz 1.0e6) outPath Nothing []
     in parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac-in" : inName : rest) opts =
    let cfg = case optAC opts of
            Just old -> old{acInputSignal = Just (QuantityName inName)}
            Nothing ->
                ACConfig
                    (ACDecade 10)
                    (FreqHz 1.0)
                    (FreqHz 1.0e6)
                    "ac_response.csv"
                    (Just (QuantityName inName))
                    []
     in parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--ac-sig" : sigName : rest) opts =
    let cfg = case optAC opts of
            Just old -> old{acOutputSignals = acOutputSignals old ++ [QuantityName sigName]}
            Nothing ->
                ACConfig
                    (ACDecade 10)
                    (FreqHz 1.0)
                    (FreqHz 1.0e6)
                    "ac_response.csv"
                    Nothing
                    [QuantityName sigName]
     in parseArgs rest (opts{optAC = Just cfg})
parseArgs ("--dc" : "lin" : ptsStr : src : startStr : stopStr : rest) opts = do
    pts <-
        maybe
            (Left "Invalid point count for --dc lin")
            Right
            (readMaybe ptsStr)
    vStart <-
        maybe
            (Left "Invalid start value for --dc lin")
            Right
            (readMaybe startStr)
    vStop <-
        maybe
            (Left "Invalid stop value for --dc lin")
            Right
            (readMaybe stopStr)
    let spec = DCSweepSpec (QuantityName src) vStart vStop (DCLinear pts)
        cfg = case optDC opts of
            Just old -> old{dcPrimarySweep = spec}
            Nothing -> DCConfig spec Nothing "dc_sweep.csv" []
    parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc" : "dec" : ptsStr : src : startStr : stopStr : rest) opts = do
    pts <-
        maybe
            (Left "Invalid point count for --dc dec")
            Right
            (readMaybe ptsStr)
    vStart <-
        maybe
            (Left "Invalid start value for --dc dec")
            Right
            (readMaybe startStr)
    vStop <-
        maybe
            (Left "Invalid stop value for --dc dec")
            Right
            (readMaybe stopStr)
    let spec = DCSweepSpec (QuantityName src) vStart vStop (DCDecade pts)
        cfg = case optDC opts of
            Just old -> old{dcPrimarySweep = spec}
            Nothing -> DCConfig spec Nothing "dc_sweep.csv" []
    parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc" : "oct" : ptsStr : src : startStr : stopStr : rest) opts = do
    pts <-
        maybe
            (Left "Invalid point count for --dc oct")
            Right
            (readMaybe ptsStr)
    vStart <-
        maybe
            (Left "Invalid start value for --dc oct")
            Right
            (readMaybe startStr)
    vStop <-
        maybe
            (Left "Invalid stop value for --dc oct")
            Right
            (readMaybe stopStr)
    let spec = DCSweepSpec (QuantityName src) vStart vStop (DCOctave pts)
        cfg = case optDC opts of
            Just old -> old{dcPrimarySweep = spec}
            Nothing -> DCConfig spec Nothing "dc_sweep.csv" []
    parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc" : src : startStr : stopStr : stepStr : rest) opts
    | Just vStart <- readMaybe startStr
    , Just vStop <- readMaybe stopStr
    , Just vStep <- readMaybe stepStr =
        let spec = DCSweepSpec (QuantityName src) vStart vStop (DCStep vStep)
            cfg = case optDC opts of
                Just old -> old{dcPrimarySweep = spec}
                Nothing -> DCConfig spec Nothing "dc_sweep.csv" []
         in parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc2" : src : startStr : stopStr : stepStr : rest) opts
    | Just vStart <- readMaybe startStr
    , Just vStop <- readMaybe stopStr
    , Just vStep <- readMaybe stepStr =
        let secSpec = DCSweepSpec (QuantityName src) vStart vStop (DCStep vStep)
            dummyPrim = secSpec
            cfg = case optDC opts of
                Just old -> old{dcSecondarySweep = Just secSpec}
                Nothing -> DCConfig dummyPrim (Just secSpec) "dc_sweep.csv" []
         in parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc-out" : outPath : rest) opts =
    let dummyPrim = DCSweepSpec (QuantityName "v_src") 0.0 1.0 (DCStep 0.1)
        cfg = case optDC opts of
            Just old -> old{dcOutputFile = outPath}
            Nothing -> DCConfig dummyPrim Nothing outPath []
     in parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--dc-sig" : sigName : rest) opts =
    let dummyPrim = DCSweepSpec (QuantityName "v_src") 0.0 1.0 (DCStep 0.1)
        cfg = case optDC opts of
            Just old ->
                old{dcOutputSignals = dcOutputSignals old ++ [QuantityName sigName]}
            Nothing ->
                DCConfig dummyPrim Nothing "dc_sweep.csv" [QuantityName sigName]
     in parseArgs rest (opts{optDC = Just cfg})
parseArgs ("--fft" : sig : rest) opts =
    let cfg = case optFFT opts of
            Just old -> old{fftTargetSignal = QuantityName sig}
            Nothing ->
                FFTConfig
                    (QuantityName sig)
                    Nothing
                    Nothing
                    2048
                    WinHann
                    "fft_spectrum.csv"
     in parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--fft-start" : tStr : rest) opts = do
    tSec <- parseTimeSeconds tStr
    let cfg = case optFFT opts of
            Just old -> old{fftStartTime = Just tSec}
            Nothing ->
                FFTConfig
                    (QuantityName "v_out")
                    (Just tSec)
                    Nothing
                    2048
                    WinHann
                    "fft_spectrum.csv"
    parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--fft-stop" : tStr : rest) opts = do
    tSec <- parseTimeSeconds tStr
    let cfg = case optFFT opts of
            Just old -> old{fftStopTime = Just tSec}
            Nothing ->
                FFTConfig
                    (QuantityName "v_out")
                    Nothing
                    (Just tSec)
                    2048
                    WinHann
                    "fft_spectrum.csv"
    parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--fft-points" : pStr : rest) opts = do
    pts <-
        maybe
            (Left "Invalid point count for --fft-points")
            Right
            (readMaybe pStr)
    let cfg = case optFFT opts of
            Just old -> old{fftNumPoints = pts}
            Nothing ->
                FFTConfig
                    (QuantityName "v_out")
                    Nothing
                    Nothing
                    pts
                    WinHann
                    "fft_spectrum.csv"
    parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--fft-window" : wStr : rest) opts = do
    win <- case map toLower wStr of
        "hann" -> Right WinHann
        "hamming" -> Right WinHamming
        "blackman" -> Right WinBlackman
        "flattop" -> Right WinFlatTop
        "rect" -> Right WinRectangular
        other -> Left $ "Unknown window: " ++ other
    let cfg = case optFFT opts of
            Just old -> old{fftWindow = win}
            Nothing ->
                FFTConfig
                    (QuantityName "v_out")
                    Nothing
                    Nothing
                    2048
                    win
                    "fft_spectrum.csv"
    parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--fft-out" : outPath : rest) opts =
    let cfg = case optFFT opts of
            Just old -> old{fftOutputFile = outPath}
            Nothing ->
                FFTConfig (QuantityName "v_out") Nothing Nothing 2048 WinHann outPath
     in parseArgs rest (opts{optFFT = Just cfg})
parseArgs ("--meas-delay" : trig : vTrigStr : targ : vTargStr : rest) opts = do
    vTrig <-
        maybe
            (Left "Invalid trigger value for --meas-delay")
            Right
            (readMaybe vTrigStr)
    vTarg <-
        maybe
            (Left "Invalid target value for --meas-delay")
            Right
            (readMaybe vTargStr)
    let q =
            MeasDelay
                (QuantityName trig)
                (defaultCrossingSpec vTrig)
                (QuantityName targ)
                (defaultCrossingSpec vTarg)
    parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-rise" : sig : vLoStr : vHiStr : rest) opts
    | Just vLo <- readMaybe vLoStr
    , Just vHi <- readMaybe vHiStr =
        let q = MeasRise (QuantityName sig) (Just vLo) (Just vHi)
         in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-rise" : sig : rest) opts =
    let q = MeasRise (QuantityName sig) Nothing Nothing
     in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-fall" : sig : vHiStr : vLoStr : rest) opts
    | Just vHi <- readMaybe vHiStr
    , Just vLo <- readMaybe vLoStr =
        let q = MeasFall (QuantityName sig) (Just vHi) (Just vLo)
         in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-fall" : sig : rest) opts =
    let q = MeasFall (QuantityName sig) Nothing Nothing
     in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-width" : sig : thStr : rest) opts = do
    th <-
        maybe
            (Left "Invalid threshold for --meas-width")
            Right
            (readMaybe thStr)
    let q = MeasWidth (QuantityName sig) th
    parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-period" : sig : thStr : rest) opts
    | Just th <- readMaybe thStr =
        let q = MeasPeriod (QuantityName sig) (Just th)
         in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-period" : sig : rest) opts =
    let q = MeasPeriod (QuantityName sig) Nothing
     in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-freq" : sig : thStr : rest) opts
    | Just th <- readMaybe thStr =
        let q = MeasFreq (QuantityName sig) (Just th)
         in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-freq" : sig : rest) opts =
    let q = MeasFreq (QuantityName sig) Nothing
     in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-max" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasMax (QuantityName sig)) opts)
parseArgs ("--meas-min" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasMin (QuantityName sig)) opts)
parseArgs ("--meas-pp" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasPP (QuantityName sig)) opts)
parseArgs ("--meas-avg" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasAvg (QuantityName sig)) opts)
parseArgs ("--meas-rms" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasRMS (QuantityName sig)) opts)
parseArgs ("--meas-integ" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasInteg (QuantityName sig)) opts)
parseArgs ("--meas-settle" : sig : tolStr : rest) opts
    | Just tol <- readMaybe tolStr =
        let q = MeasSettle (QuantityName sig) (Just tol)
         in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-settle" : sig : rest) opts =
    let q = MeasSettle (QuantityName sig) Nothing
     in parseArgs rest (addMeasQuery q opts)
parseArgs ("--meas-overshoot" : sig : rest) opts =
    parseArgs rest (addMeasQuery (MeasOvershoot (QuantityName sig)) opts)
parseArgs ("--meas-from" : tStr : rest) opts = do
    tSec <- parseTimeSeconds tStr
    let m = optMeas opts
    parseArgs rest (opts{optMeas = m{measStartTime = Just tSec}})
parseArgs ("--meas-to" : tStr : rest) opts = do
    tSec <- parseTimeSeconds tStr
    let m = optMeas opts
    parseArgs rest (opts{optMeas = m{measStopTime = Just tSec}})
parseArgs ("--meas-out" : outPath : rest) opts =
    let m = optMeas opts
     in parseArgs rest (opts{optMeas = m{measOutputFile = Just outPath}})
parseArgs ("--tf" : outSig : inSrc : rest) opts =
    let cfg = case optTF opts of
            Just old ->
                old
                    { tfOutputSignal = QuantityName outSig
                    , tfInputSource = QuantityName inSrc
                    }
            Nothing ->
                TFConfig (QuantityName outSig) (QuantityName inSrc) Nothing
     in parseArgs rest (opts{optTF = Just cfg})
parseArgs ("--tf-out" : outPath : rest) opts =
    let cfg = case optTF opts of
            Just old -> old{tfOutputFile = Just outPath}
            Nothing ->
                TFConfig (QuantityName "v_out") (QuantityName "v_in") (Just outPath)
     in parseArgs rest (opts{optTF = Just cfg})
parseArgs ("--backend" : bStr : rest) opts = do
    bTarget <- parseBackendName bStr
    parseArgs rest (opts{optBackend = Just bTarget})
parseArgs ["--backend"] _ =
    Left "Missing argument for --backend (expected: vm, c, wasmgc)"
parseArgs ("-o" : outPath : rest) opts =
    parseArgs rest (opts{optOutput = Just outPath})
parseArgs ["-o"] _ = Left "Missing output path for -o"
parseArgs ("--output" : outPath : rest) opts =
    parseArgs rest (opts{optOutput = Just outPath})
parseArgs ["--output"] _ = Left "Missing output path for --output"
parseArgs ("-L" : p : rest) opts =
    parseArgs rest (opts{optLibPaths = optLibPaths opts ++ [parseLibPathArg p]})
parseArgs ["-L"] _ = Left "Missing directory argument for -L"
parseArgs (('-' : 'L' : '=' : p) : rest) opts
    | null p = Left "Missing directory argument for -L="
    | otherwise = parseArgs rest (opts{optLibPaths = optLibPaths opts ++ [parseLibPathArg p]})
parseArgs (('-' : 'L' : p) : rest) opts =
    parseArgs rest (opts{optLibPaths = optLibPaths opts ++ [parseLibPathArg p]})
parseArgs ("--lib-path" : p : rest) opts =
    parseArgs rest (opts{optLibPaths = optLibPaths opts ++ [parseLibPathArg p]})
parseArgs ["--lib-path"] _ = Left "Missing directory argument for --lib-path"
parseArgs (('-' : '-' : 'l' : 'i' : 'b' : '-' : 'p' : 'a' : 't' : 'h' : '=' : p) : rest) opts
    | null p = Left "Missing directory argument for --lib-path="
    | otherwise = parseArgs rest (opts{optLibPaths = optLibPaths opts ++ [parseLibPathArg p]})
parseArgs ("-g" : kv : rest) opts = do
    pair <- parseGenericOverrideArg kv
    parseArgs rest (opts{optGenerics = optGenerics opts ++ [pair]})
parseArgs ["-g"] _ = Left "Missing NAME=VALUE argument for -g"
parseArgs (('-' : 'g' : '=' : kv) : rest) opts = do
    pair <- parseGenericOverrideArg kv
    parseArgs rest (opts{optGenerics = optGenerics opts ++ [pair]})
parseArgs (('-' : 'g' : kv) : rest) opts = do
    pair <- parseGenericOverrideArg kv
    parseArgs rest (opts{optGenerics = optGenerics opts ++ [pair]})
parseArgs ("--generic" : kv : rest) opts = do
    pair <- parseGenericOverrideArg kv
    parseArgs rest (opts{optGenerics = optGenerics opts ++ [pair]})
parseArgs ["--generic"] _ = Left "Missing NAME=VALUE argument for --generic"
parseArgs (('-' : '-' : 'g' : 'e' : 'n' : 'e' : 'r' : 'i' : 'c' : '=' : kv) : rest) opts = do
    pair <- parseGenericOverrideArg kv
    parseArgs rest (opts{optGenerics = optGenerics opts ++ [pair]})
parseArgs ("--work" : libNm : rest) opts
    | null libNm = Left "Missing library name for --work"
    | otherwise = parseArgs rest (opts{optWorkLib = T.pack libNm})
parseArgs ["--work"] _ = Left "Missing library name for --work"
parseArgs (('-' : '-' : 'w' : 'o' : 'r' : 'k' : '=' : libNm) : rest) opts
    | null libNm = Left "Missing library name for --work="
    | otherwise = parseArgs rest (opts{optWorkLib = T.pack libNm})
parseArgs (arg : rest) opts
    | ('-' : _) <- arg = Left $ "Unknown option: " ++ arg
    | otherwise =
        parseArgs rest (opts{optFilesRev = (T.toLower (optWorkLib opts), arg) : optFilesRev opts})

groupFileSegments :: [(T.Text, FilePath)] -> [(T.Text, [FilePath])]
groupFileSegments = foldr step []
    where
        step (lib, f) [] = [(lib, [f])]
        step (lib, f) ((curLib, fs) : rest)
            | lib == curLib = (curLib, f : fs) : rest
            | otherwise = (lib, [f]) : (curLib, fs) : rest

addMeasQuery :: MeasQuery -> ZenoOptions -> ZenoOptions
addMeasQuery q opts =
    let m = optMeas opts
     in opts{optMeas = m{measQueries = measQueries m ++ [q]}}

parseFreq :: String -> Either String Double
parseFreq str =
    let clean = map toLower str
        isNumChar c = isDigit c || c `elem` ['.', 'e', 'E', '-', '+']
        (numStr, unit) = span isNumChar clean
     in case readMaybe numStr of
            Just v -> case unit of
                "" -> Right v
                "hz" -> Right v
                "khz" -> Right (v * 1.0e3)
                "mhz" -> Right (v * 1.0e6)
                "ghz" -> Right (v * 1.0e9)
                _ -> Left $ "Unknown frequency unit: " ++ unit
            Nothing -> Left $ "Invalid frequency value: " ++ str

parseTimeSeconds :: String -> Either String Double
parseTimeSeconds str =
    let clean = map toLower str
        isNumChar c = isDigit c || c `elem` ['.', 'e', 'E', '-', '+']
        (numStr, unit) = span isNumChar clean
     in case readMaybe numStr of
            Just v -> case unit of
                "" -> Right v
                "s" -> Right v
                "ms" -> Right (v * 1.0e-3)
                "us" -> Right (v * 1.0e-6)
                "ns" -> Right (v * 1.0e-9)
                "ps" -> Right (v * 1.0e-12)
                "fs" -> Right (v * 1.0e-15)
                _ -> Left $ "Unknown time unit: " ++ unit
            Nothing -> Left $ "Invalid time value: " ++ str

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    case parseArgs args defaultOptions of
        Left "help" -> printUsage >> exitSuccess
        Left "version" -> putStrLn ("zeno " ++ zenoVersion) >> exitSuccess
        Left err -> putStrLn err >> printUsage >> exitFailure
        Right opts -> case resolveBackendTarget (optBackend opts) (optOutput opts) of
            Left err -> putStrLn err >> exitFailure
            Right (target, mOut) ->
                if null (optFilesRev opts)
                    then putStrLn "Error: No input files specified." >> printUsage >> exitFailure
                    else runSim target mOut opts

printUsage :: IO ()
printUsage = do
    putStrLn "Usage: zeno <file1.vhd> <file2.vhd> ... [options]"
    putStrLn "Options:"
    putStrLn "  --help                  Show this help message"
    putStrLn "  -V, --version           Show version information"
    putStrLn
        "  -L, --lib-path <dir>    Add VHDL library search directory or <lib>=<dir> mapping (repeatable)"
    putStrLn
        "  --work <lib>            Switch target library for subsequent input files (default: work)"
    putStrLn
        "  --no-auto-order         Preserve exact CLI file/library order instead of auto-sorting dependencies"
    putStrLn "  --backend <target>      Select backend: vm (default), c, or wasmgc"
    putStrLn
        "  --c-opt <0|1|2|3>       C compiler optimization tier for --backend c (default: 1; 3 enables LTO)"
    putStrLn "  -o, --output <file>     Output path for compiled backend (infers c or wasmgc)"
    putStrLn "  --trace-all             Trace all signals (default)"
    putStrLn "  --trace-none            Disable signal tracing"
    putStrLn
        "  --trace-sig <path>      Trace specific signals. Supports '*' wildcard (e.g. 'top.clk*')"
    putStrLn "  --wave <file>           Output waveform file (defaults to waveform.fst)"
    putStrLn
        "  --vhpi <file>           Link C/object/shared-library file for VHPIDIRECT FFI (repeatable)"
    putStrLn
        "  --log-level <level>     Set minimum report/assert severity: note (default), warning, error, failure, none"
    putStrLn
        "  --top <entity>          Specify the top-level entity/configuration to simulate. If omitted, Zeno"
    putStrLn
        "                          will only parse and check the files for syntax/semantic errors."
    putStrLn
        "  -g, --generic <K=V>     Override a top-level entity generic (repeatable, e.g. -gWIDTH=8)"
    putStrLn "  --stop-time <time>      Specify simulation stop time (e.g. 1000, 1ms, 50ns)"
    putStrLn "  --no-opt                Disable the optimization pass"
    putStrLn "  --ascii-wave            Print compact ASCII waveform to stdout during simulation"
    putStrLn
        "  --dasm [target]         Disassemble and print the IR of processes/subprograms. Target can be"
    putStrLn
        "                          a process ID, a process path, a subprogram name, or 'all' (default)"
    putStrLn "  --ac <fmt> <N> <f1> <f2> Run Small-Signal AC Frequency Analysis"
    putStrLn "                          (<fmt> = dec | oct | lin)"
    putStrLn "  --ac-out <file.csv>     Output path for AC analysis results"
    putStrLn "  --ac-in <quantity>      Designate input stimulus quantity"
    putStrLn "  --ac-sig <quantity>     Specify observed output quantity"
    putStrLn "  --dc <src> <start> <stop> <step> Run DC Parameter Sweep Analysis"
    putStrLn "  --dc2 <src> <start> <stop> <step>"
    putStrLn "                          Specify secondary nested DC sweep"
    putStrLn "  --dc-out <file.csv>     Output path for DC analysis results"
    putStrLn "  --dc-sig <quantity>     Specify observed DC output quantity"
    putStrLn "  --fft <quantity>        Run Transient FFT and Spectral Analysis"
    putStrLn "  --fft-start <time>      Start of analysis window (e.g. 10us)"
    putStrLn "  --fft-stop <time>       End of analysis window (default: stop)"
    putStrLn "  --fft-points <N>        FFT points (power of 2: 512, 1024, 2048)"
    putStrLn "  --fft-window <type>     Window (hann, hamming, blackman, rect)"
    putStrLn "  --fft-out <file.csv>    Output path for FFT spectrum results"
    putStrLn "  --meas-delay <trig> <v1> <targ> <v2> Measure propagation delay"
    putStrLn "  --meas-rise <sig> [vLo] [vHi] Measure rise time (default 10%-90%)"
    putStrLn "  --meas-fall <sig> [vHi] [vLo] Measure fall time (default 90%-10%)"
    putStrLn "  --meas-width <sig> <th > Measure pulse width at threshold"
    putStrLn "  --meas-period <sig> [th] Measure period between rising crossings"
    putStrLn "  --meas-freq <sig> [th]  Measure oscillation frequency (1/period)"
    putStrLn "  --meas-max <sig>        Measure peak maximum value"
    putStrLn "  --meas-min <sig>        Measure peak minimum value"
    putStrLn "  --meas-pp <sig>         Measure peak-to-peak amplitude"
    putStrLn "  --meas-avg <sig>        Measure continuous average"
    putStrLn "  --meas-rms <sig>        Measure true continuous RMS"
    putStrLn "  --meas-integ <sig>      Measure definite continuous integral"
    putStrLn "  --meas-settle <sig> [tol] Measure settling time to tolerance %"
    putStrLn "  --meas-overshoot <sig>  Measure percentage overshoot"
    putStrLn "  --meas-from <time>      Measurement window start time"
    putStrLn "  --meas-to <time>        Measurement window end time"
    putStrLn "  --meas-out <file.csv>   Output path for measurement results table"
    putStrLn "  --tf <out> <in>         Run Small-Signal DC Transfer Function (.tf)"
    putStrLn "  --tf-out <file.csv>     Output path for TF metrics CSV"

formatErrorWithCaret :: String -> T.Text -> Int -> Int -> String -> String
formatErrorWithCaret file content line col msg =
    "\n"
        ++ T.unpack
            ( bold
                <> T.pack file
                <> T.pack ":"
                <> T.pack (show line)
                <> T.pack ":"
                <> T.pack (show col)
                <> T.pack ": "
                <> errorHeader (T.pack msg)
            )
        ++ "\n"
        ++ "  "
        ++ linePrefix
        ++ errLine
        ++ "\n"
        ++ "  "
        ++ indent
        ++ T.unpack caretLine
        ++ "\n"
    where
        linesOfFile = T.lines content
        errLine
            | line > 0, (l : _) <- drop (line - 1) linesOfFile = T.unpack l
            | otherwise = ""
        caretLine = colorize red (T.pack (replicate (col - 1) ' ' ++ "^"))
        linePrefix = show line ++ " | "
        indent = replicate (length (show line)) ' ' ++ " | "

formatFrontendErr :: FrontendError -> String
formatFrontendErr (FrontendLexError f c (LexError l col msg)) =
    formatErrorWithCaret f c l col ("Lexical Error: " ++ T.unpack msg)
formatFrontendErr (FrontendParseError f c (ParseError (SrcSpan (SrcLoc l col) _) expected found)) =
    let msg =
            "Parse Error: Expected "
                ++ T.unpack (T.intercalate (T.pack ", ") expected)
                ++ ", but found "
                ++ T.unpack found
     in formatErrorWithCaret f c l col msg

runSim :: BackendTarget -> Maybe FilePath -> ZenoOptions -> IO ()
runSim target mOut opts = do
    startTime <- getCurrentTime
    let rawSegments = groupFileSegments (reverse (optFilesRev opts))
    parsedSegResults <- forM rawSegments $ \(libNm, files) -> do
        fileRes <- forM files $ \file -> do
            content <- TIO.readFile file
            return (either (Left . formatFrontendErr) Right (parseSourceFile file content))
        return (fmap (\units -> (libNm, units)) (sequence fileRes))

    case sequence parsedSegResults of
        Left err -> putStrLn err >> exitFailure
        Right cliSegments -> do
            let allCliUnits = concatMap snd cliSegments
                cliLibNames = map fst cliSegments
            searchPaths <- resolveLibSearchPaths (optLibPaths opts)
            extLibsRes <- loadReferencedLibraries searchPaths cliLibNames allCliUnits
            extLibs <- case extLibsRes of
                Left (LibFrontendError fe) -> putStrLn (formatFrontendErr fe) >> exitFailure
                Left (LibIOError path msg) ->
                    putStrLn ("Library Error (" ++ path ++ "): " ++ msg) >> exitFailure
                Right libs -> return libs
            let !orderedSegments =
                    let segs =
                            if optAutoOrder opts
                                then orderLibrarySegments cliSegments
                                else cliSegments
                     in foldr (\(_, us) acc -> length us `seq` acc) () segs `seq` segs
            parseEndTime <- getCurrentTime
            putStrLn $
                "[Phase] Parsing finished in "
                    ++ printf "%.4f" (realToFrac (diffUTCTime parseEndTime startTime) :: Double)
                    ++ "s"
            case analyzeMultiLibraryDesign (extLibs ++ orderedSegments) defaultSymbolTable of
                Left (file, content, err) -> do
                    let msg = case errSpan err of
                            Just (SrcSpan (SrcLoc l c) _) ->
                                formatErrorWithCaret
                                    file
                                    content
                                    l
                                    c
                                    ("Semantic Error: " ++ errMessage err)
                            Nothing -> "Semantic Error: " ++ errMessage err
                    putStrLn msg
                    exitFailure
                Right analyzed -> do
                    semEndTime <- getCurrentTime
                    putStrLn $
                        "[Phase] Semantic Analysis finished in "
                            ++ printf
                                "%.4f"
                                (realToFrac (diffUTCTime semEndTime parseEndTime) :: Double)
                            ++ "s"
                    case optTopLevel opts of
                        Nothing -> do
                            putStrLn
                                "Syntax and semantic check successful (no top-level entity specified for simulation)."
                            exitSuccess
                        Just topName -> do
                            putStrLn $
                                "[Phase] Starting elaboration of top-level: " ++ T.unpack topName
                            hFlush stdout
                            elabStartTime <- getCurrentTime
                            let elabDesign =
                                    elaborateWithGenerics
                                        (optOptimize opts)
                                        (optTrace opts)
                                        (Just topName)
                                        (optGenerics opts)
                                        analyzed
                                procs = edProcesses elabDesign
                                traceMap = edTraceMap elabDesign
                                textSubprogs = edSubprograms elabDesign
                                !numRawProcs = length procs
                                !subprogCount = Map.size textSubprogs
                            elabAstEndTime <- numRawProcs `seq` subprogCount `seq` getCurrentTime
                            let elabAstSecs = diffUTCTime elabAstEndTime elabStartTime
                            putStrLn $
                                "[Phase] AST Elaboration finished in "
                                    ++ printf "%.4f" (realToFrac elabAstSecs :: Double)
                                    ++ "s ("
                                    ++ show numRawProcs
                                    ++ " procs)"
                            hFlush stdout

                            case optDasm opts of
                                Just target -> do
                                    printDirectory procs textSubprogs
                                    success <- disassembleTarget target procs textSubprogs
                                    if success
                                        then exitSuccess
                                        else exitFailure
                                Nothing -> pure ()

                            lowered <- buildLoweredDesignIO elabDesign
                            case target of
                                BackendC -> runCBackendCLI opts mOut elabStartTime lowered
                                BackendWasmGC ->
                                    runCompiledBackendStub
                                        "WasmGC"
                                        (fromMaybe "design.wasm" mOut)
                                        lowered
                                BackendVM -> runVMBackend opts traceMap elabStartTime lowered

-- | Dispatch @--backend c@ emission, binary compilation, or immediate execution.
runCBackendCLI :: ZenoOptions -> Maybe FilePath -> UTCTime -> LoweredDesign -> IO ()
runCBackendCLI opts mOut elabStartTime lowered = case (optAC opts, optDC opts, optTF opts) of
    (Nothing, Nothing, Nothing) -> do
        let fftSigs = maybe [] (\c -> [fftTargetSignal c]) (optFFT opts)
            measSigs = configTargetSignals (optMeas opts)
            allNeeded = nub (fftSigs ++ measSigs)
        resolved <- forM allNeeded $ \sigQ ->
            case findSourceRegisterLowered lowered (T.pack (unQuantityName sigQ)) of
                Just reg -> pure (Just (sigQ, reg))
                Nothing -> do
                    putStrLn $ "Warning: Target quantity not found: " ++ show (unQuantityName sigQ)
                    pure Nothing
        let validPairs = [p | Just p <- resolved]
            trajRegs = nub (map snd validPairs)
            cCfg =
                defaultCConfig
                    { ccTraceConfig = optTrace opts
                    , ccWaveFile = fromMaybe "waveform.fst" (optWaveFile opts)
                    , ccAsciiWave = optAsciiWave opts
                    , ccTrajRegs = trajRegs
                    , ccDefaultStopFs = fromIntegral (optStopTime opts)
                    , ccVhpiFiles = optVhpi opts
                    , ccLogLevel = optLogLevel opts
                    , ccOptLevel = optCOptLevel opts
                    }
            isCEmitOnly = maybe False (isSuffixOf ".c" . map toLower) mOut
        cStartTime <- getCurrentTime
        let reportCCompiled = do
                cEndTime <- getCurrentTime
                let cSecs = diffUTCTime cEndTime cStartTime
                    phaseLabel
                        | isCEmitOnly = "[Phase] C Code Emission finished in "
                        | otherwise = "[Phase] C Backend Compilation finished in "
                    numProcs =
                        maybe 0 (const 1) (ldInitProcess lowered)
                            + length (ldProcesses lowered)
                    (cLo, cHi) = bounds (lcdNodes (ldCombDAG lowered))
                    numCombs = max 0 (cHi - cLo + 1)
                    numSubprogs = IM.size (ldSubprogsById lowered)
                putStrLn $
                    phaseLabel
                        ++ printf "%.4f" (realToFrac cSecs :: Double)
                        ++ "s"
                unless isCEmitOnly
                    $ putStrLn
                    $ "Compiled "
                        ++ show numProcs
                        ++ " processes ("
                        ++ show numCombs
                        ++ " comb nodes) and "
                        ++ show numSubprogs
                        ++ " subprograms."
                when (isNothing mOut) $ do
                    let totalPrepSecs = diffUTCTime cEndTime elabStartTime
                    putStrLn $
                        "Compilation complete ("
                            ++ printf "%.4f" (realToFrac totalPrepSecs :: Double)
                            ++ "s). Starting simulation..."
                hFlush stdout
        res <- runCBackendWithResult reportCCompiled cCfg mOut (optStopTime opts) lowered
        case res of
            CBackendError err -> putStrLn err >> exitFailure
            CBackendSimExit code -> exitWith (ExitFailure code)
            CBackendOk trajByReg -> do
                let trajDataMap =
                        Map.fromList
                            [ (sigQ, IM.findWithDefault [] reg trajByReg)
                            | (sigQ, reg) <- validPairs
                            ]
                case optFFT opts of
                    Just fftCfg -> case Map.lookup (fftTargetSignal fftCfg) trajDataMap of
                        Just samples -> do
                            _ <- runFFTAnalysis fftCfg samples (optAsciiWave opts)
                            pure ()
                        Nothing -> pure ()
                    Nothing -> pure ()
                when (not (null (measQueries (optMeas opts)))) $ do
                    _ <- runMeasurementAnalysis (optMeas opts) trajDataMap
                    pure ()
                exitSuccess
    _ -> do
        putStrLn
            "Error: Small-signal --ac/--dc/--tf analyses are currently supported only on the VM backend."
        exitFailure

runCompiledBackendStub :: String -> FilePath -> LoweredDesign -> IO ()
runCompiledBackendStub backendName outPath lowered = do
    let errs = validateLoweredDesign lowered
    if null errs
        then do
            putStrLn $
                "[Phase] LoweredDesign validated for "
                    ++ backendName
                    ++ " backend ("
                    ++ show (length (ldProcesses lowered))
                    ++ " processes, "
                    ++ show (ldTotalMemSize lowered)
                    ++ " memory slots)"
            putStrLn $
                backendName
                    ++ " code generation to '"
                    ++ outPath
                    ++ "' is not implemented yet."
            exitFailure
        else do
            putStrLn $
                "Error: LoweredDesign validation failed for "
                    ++ backendName
                    ++ " backend:"
            mapM_ (putStrLn . ("  - " ++)) errs
            exitFailure

runVMBackend
    :: ZenoOptions
    -> IR.TraceMap
    -> UTCTime
    -> LoweredDesign
    -> IO ()
runVMBackend opts traceMap elabStartTime lowered = do
    let totalMem = ldStaticMemSize lowered + 500000 -- Room for dynamic allocation
    mem <- Types.newMemoryPoolWithVecs (0, fromIntegral totalMem) (ldVecLayout lowered)
    Types.initMemoryPoolVecs mem (ldInitVecValues lowered)

    let isTracing = case optTrace opts of
            IR.TraceNone -> False
            _ -> not (null traceMap)
    fstStartTime <- getCurrentTime
    -- Initialize FST
    let waveformFile = fromMaybe "waveform.fst" (optWaveFile opts)
    when isTracing $ initFST waveformFile traceMap
    fstEndTime <- getCurrentTime
    let fstSecs = diffUTCTime fstEndTime fstStartTime
    when isTracing $ do
        putStrLn $
            "[Phase] FST Header Registration finished in "
                ++ printf "%.4f" (realToFrac fstSecs :: Double)
                ++ "s"
        hFlush stdout
    stepStartTime <- getCurrentTime
    simStateRaw <- compileSimStateFromLowered lowered
    simStateInit <- initAMSStateFromLowered mem lowered simStateRaw
    let simState =
            simStateInit
                { Types.simAsciiWave = optAsciiWave opts
                , Types.simTraceMap = if optAsciiWave opts || isTracing then traceMap else []
                , Types.simTracing = isTracing
                , Types.simAssertEnabled = IM.fromList [(i, i >= optLogLevel opts) | i <- [0 .. 3]]
                }
        numProcs = Types.ptSize (Types.simProcs simState)
        numSubprogs = IM.size (Types.simSubprogs simState)
    stepEndTime <- numProcs `seq` numSubprogs `seq` getCurrentTime
    let stepSecs = diffUTCTime stepEndTime stepStartTime
        numGuards = sum [length ls | ls <- IM.elems (Types.simGuardListeners simState)]
        numClockActive = sum [IS.size pids | pids <- IM.elems (Types.simClockActiveProcs simState)]
    putStrLn $
        "[Phase] VM Step Compilation finished in "
            ++ printf "%.4f" (realToFrac stepSecs :: Double)
            ++ "s"
    putStrLn $
        "Compiled "
            ++ show numProcs
            ++ " processes ("
            ++ show (numGuards + numClockActive)
            ++ " synchronous, "
            ++ show numGuards
            ++ " gated) and "
            ++ show numSubprogs
            ++ " subprograms."
    let totalElabSecs = diffUTCTime stepEndTime elabStartTime
    putStrLn $
        "Elaboration complete ("
            ++ printf "%.4f" (realToFrac totalElabSecs :: Double)
            ++ "s). Starting simulation..."
    hFlush stdout
    case optAC opts of
        Just acCfg -> do
            _ <- runACAnalysis mem lowered simState acCfg (optAsciiWave opts)
            exitSuccess
        Nothing
            | Just dcCfg <- optDC opts -> do
                _ <-
                    runDCSweepAnalysis
                        mem
                        lowered
                        simState
                        dcCfg
                        (optAsciiWave opts)
                exitSuccess
            | Just tfCfg <- optTF opts -> do
                tfRes <- runTFAnalysis mem lowered simState tfCfg
                case tfResStatus tfRes of
                    TFSuccess -> exitSuccess
                    TFFailed _ -> exitFailure
            | otherwise -> do
                -- Register continuous trajectories for FFT and Measurements
                let fftSigs = case optFFT opts of
                        Just fftCfg -> [fftTargetSignal fftCfg]
                        Nothing -> []
                    measSigs = configTargetSignals (optMeas opts)
                    allNeededSigs = nub (fftSigs ++ measSigs)

                (simStateToRun, trajRefMap) <- do
                    resolvedPairs <- forM allNeededSigs $ \sigQ -> do
                        case findSourceRegisterLowered lowered (T.pack (unQuantityName sigQ)) of
                            Just targetReg -> do
                                trajRef <- newIORef []
                                pure (Just (sigQ, targetReg, trajRef))
                            Nothing -> do
                                putStrLn $
                                    "Warning: Target quantity not found: "
                                        ++ show (unQuantityName sigQ)
                                pure Nothing
                    let validPairs = [p | Just p <- resolvedPairs]
                        recMap =
                            IM.fromList
                                [ (reg, TrajectoryRef ref)
                                | (_, reg, ref) <- validPairs
                                ]
                        refMap =
                            Map.fromList
                                [ (sig, ref)
                                | (sig, _, ref) <- validPairs
                                ]
                        !s =
                            simState
                                { Types.simTrajectoryRecorders =
                                    Types.TrajectoryMap recMap
                                }
                    pure (s, refMap)

                -- Run simulation
                simStartTime <- getCurrentTime
                finalState <-
                    runSimulation mem (optStopTime opts) simStateToRun
                simEndTime <- getCurrentTime
                let simTimeSecs = diffUTCTime simEndTime simStartTime

                when isTracing $ do
                    closeFST
                putStrLn $
                    "Simulation finished at "
                        ++ show (simTime finalState)
                        ++ " fs ("
                        ++ printf "%.4f" (realToFrac simTimeSecs :: Double)
                        ++ "s)"
                when isTracing $ putStrLn $ "Wrote " ++ waveformFile

                -- Run FFT post-processing if active
                case optFFT opts of
                    Just fftCfg -> do
                        case Map.lookup (fftTargetSignal fftCfg) trajRefMap of
                            Just ref -> do
                                rawSamples <- reverse <$> readIORef ref
                                _ <-
                                    runFFTAnalysis
                                        fftCfg
                                        rawSamples
                                        (optAsciiWave opts)
                                pure ()
                            Nothing -> pure ()
                    Nothing -> pure ()

                -- Run Transient Measurement post-processing if active
                when (not (null (measQueries (optMeas opts)))) $ do
                    trajDataList <- forM (Map.toList trajRefMap) $
                        \(sig, ref) -> do
                            samples <- reverse <$> readIORef ref
                            pure (sig, samples)
                    let trajDataMap = Map.fromList trajDataList
                    _ <- runMeasurementAnalysis (optMeas opts) trajDataMap
                    pure ()

                mExitCode <- readSimExitCode finalState
                assertFailed <- readSimAssertFailed finalState
                case mExitCode of
                    Just code
                        | code /= 0 -> exitWith (ExitFailure code)
                    _
                        | assertFailed -> do
                            putStrLn "Simulation FAILED due to assertion failures."
                            exitFailure
                        | otherwise -> exitSuccess
