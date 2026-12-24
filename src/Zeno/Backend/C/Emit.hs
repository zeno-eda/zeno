{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Backend.C.Emit
-- Description : Top-level pure C99 emitter and compiler/runner driver
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Generates self-contained C99 source files from a validated 'LoweredDesign'
-- and manages optional compilation and execution through the host C toolchain.
module Zeno.Backend.C.Emit
    ( emitCDesign
    , emitCDesignSharded
    , compileCFile
    , compileCShards
    , findCCompiler
    , CBackendResult (..)
    , runCBackend
    , runCBackendWithTraj
    , runCBackendWithTrajHook
    , runCBackendWithResult
    )
where

import Control.Concurrent (forkIO, newEmptyMVar, newQSem, putMVar, signalQSem, takeMVar, waitQSem)
import Control.Exception (bracket, bracket_, catchJust)
import Data.Array (bounds)
import Data.Char (toLower)
import Data.Foldable (mapM_)
-- External libraries
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', intercalate, isInfixOf, isSuffixOf)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.IO as TLIO
import Data.Traversable (mapM)
import System.Directory
    ( createDirectory
    , doesFileExist
    , findExecutable
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO.Error (isAlreadyExistsError)
import System.Info (os)
import System.Process (rawSystem, readProcessWithExitCode)
import Text.Read (readMaybe)
-- Standard libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Backend.C.AMS
    ( emitCAMSEvalFn
    , emitCAMSRuntime
    , emitCAMSTables
    )
import Zeno.Backend.C.ControlFlow
    ( emitDesignCode
    , emitDesignCodeShards
    , emitDesignTables
    )
import Zeno.Backend.C.Expr (CConstPool, collectDesignBlobs, escapeCLiteral)
import Zeno.Backend.C.FST
    ( buildCFstMeta
    , emitCFstRuntime
    , emitCFstTables
    )
import Zeno.Backend.C.Runtime
    ( emitCRuntimeHelpers
    , emitCRuntimeMainLoop
    , emitCRuntimeTypes
    )
import Zeno.Backend.C.RuntimeHost (emitCRuntimeHost)
import Zeno.Backend.C.RuntimeOps (emitCRuntimeOps)
import Zeno.Backend.C.Types
    ( CConfig (..)
    , CStoragePlan (..)
    , CSubRegistry
    , analyzeCStorage
    , buildSubRegistry
    , showT
    )
-- Zeno modules
import Zeno.Compat.System (getNumProcessorsCompat)
import Zeno.Elaboration.IR (TraceConfig (..))
import Zeno.Lowering.Design
    ( LoweredCombDAG (..)
    , LoweredDesign (..)
    , validateLoweredDesign
    )

-- | Shared validated preparation artifacts consumed by single-TU and sharded C emitters.
data PreparedCDesign = PreparedCDesign
    { pcdPlan :: !CStoragePlan
    , pcdPool :: !CConstPool
    , pcdSubReg :: !CSubRegistry
    , pcdTotalProcs :: !Int
    , pcdSharedHdr :: !TB.Builder
    , pcdRuntimeFns :: !TB.Builder
    }

-- | Count total elaborated processes (init + regular).
designProcCount :: LoweredDesign -> Int
designProcCount ld = maybe 0 (const 1) (ldInitProcess ld) + length (ldProcesses ld)

-- | Validate 'LoweredDesign' and assemble shared header tables and runtime functions.
prepareCDesign :: CConfig -> LoweredDesign -> Either String PreparedCDesign
prepareCDesign cfg ld
    | not (null errs) =
        Left $ "LoweredDesign validation failed:\n" ++ unlines (map ("  - " ++) errs)
    | otherwise =
        Right
            PreparedCDesign
                { pcdPlan = plan
                , pcdPool = pool
                , pcdSubReg = subReg
                , pcdTotalProcs = totalProcs
                , pcdSharedHdr = sharedHdr
                , pcdRuntimeFns = runtimeFns
                }
    where
        errs = validateLoweredDesign ld
        rawPlan = analyzeCStorage ld
        plan = rawPlan{cspTrajRegs = IS.fromList (ccTrajRegs cfg)}
        pool = collectDesignBlobs ld
        subReg = buildSubRegistry ld
        totalProcs = designProcCount ld
        totalMem = cspTotalMem plan
        fstTables
            | ccTraceConfig cfg /= TraceNone || ccAsciiWave cfg =
                emitCFstTables (buildCFstMeta (ldTraceMap ld))
            | otherwise =
                TB.fromText $
                    T.unlines
                        [ "#define G_FST_SIG_COUNT 0"
                        , "#define G_FST_MAX_HANDLE 0"
                        , "#define G_FST_MAX_VALPOS 0"
                        , "#define G_FST_MAX_REG -1"
                        , ""
                        ]
        sharedHdr =
            emitCRuntimeTypes
                <> emitBakedConfig cfg
                <> emitDesignTables plan pool subReg ld
                <> fstTables
                <> emitCAMSTables (ldProcesses ld) ld
                <> emitCRuntimeHelpers totalMem (cspNumSlots plan)
                <> emitCRuntimeOps totalMem
                <> emitCRuntimeHost
        runtimeFns =
            emitCFstRuntime
                <> emitCAMSEvalFn plan pool subReg ld
                <> emitCAMSRuntime
                <> emitCRuntimeMainLoop
                    totalMem
                    (cspNumI64 plan)
                    (cspNumF64 plan)
                    (cspNumU8 plan)
                    (cspNumI32 plan)
                    (cspNumSlots plan)
                    totalProcs
                    (ccDefaultStopFs cfg)

-- | Emit complete self-contained C99 source from a 'LoweredDesign'.
-- Returns 'Left' if structural validation fails.
emitCDesign :: CConfig -> LoweredDesign -> Either String TL.Text
emitCDesign cfg ld = do
    pcd <- prepareCDesign cfg ld
    return
        $ TB.toLazyText
        $ pcdSharedHdr pcd
            <> emitDesignCode (ccOptLevel cfg) (pcdPlan pcd) (pcdPool pcd) (pcdSubReg pcd) ld
            <> pcdRuntimeFns pcd

-- | Emit a multi-translation-unit C99 bundle @(design.h, rt.c, [shard_i.c])@
-- for parallel host compilation on large designs.
emitCDesignSharded :: Int -> CConfig -> LoweredDesign -> Either String (TL.Text, TL.Text, [TL.Text])
emitCDesignSharded numShards cfg ld = do
    pcd <- prepareCDesign cfg ld
    let hdrTxt =
            TB.toLazyText $
                TB.fromText "#ifndef ZENO_DESIGN_H\n#define ZENO_DESIGN_H\n"
                    <> pcdSharedHdr pcd
                    <> TB.fromText "#endif\n"
        rtTxt =
            TB.toLazyText $
                TB.fromText "#define ZENO_MULTI_TU\n#include \"design.h\"\n\n"
                    <> pcdRuntimeFns pcd
        shardBuilders =
            emitDesignCodeShards
                numShards
                (ccOptLevel cfg)
                (pcdPlan pcd)
                (pcdPool pcd)
                (pcdSubReg pcd)
                ld
        wrapShard b =
            TB.toLazyText $
                TB.fromText
                    "#define ZENO_MULTI_TU\n#define ZENO_HDR_ONLY\n#include \"design.h\"\n\n"
                    <> b
    return (hdrTxt, rtTxt, map wrapShard shardBuilders)

-- | Emit compile-time waveform, tracing, and trajectory configuration constants.
emitBakedConfig :: CConfig -> TB.Builder
emitBakedConfig cfg =
    TB.fromText $
        T.unlines
            [ "#ifndef ZENO_HDR_ONLY"
            , "static const char *const ZENO_WAVE_FILE = \"" <> escapeCLiteral (T.pack (ccWaveFile cfg)) <> "\";"
            , "static const bool ZENO_ASCII_WAVE = " <> (if ccAsciiWave cfg then "true" else "false") <> ";"
            , "static const int ZENO_TRACE_MODE = " <> showT traceModeInt <> ";"
            , "static const int ZENO_LOG_LEVEL = " <> showT (ccLogLevel cfg) <> ";"
            , "static const size_t ZENO_TRAJ_REG_COUNT = " <> showT (length (ccTrajRegs cfg)) <> ";"
            , "static const int32_t ZENO_TRAJ_REGS[" <> showT (max 1 (length (ccTrajRegs cfg))) <> "] = {" <> trajInit <> "};"
            , "#endif"
            , ""
            ]
    where
        trajInit
            | null (ccTrajRegs cfg) = "-1"
            | otherwise = T.intercalate ", " (map showT (ccTrajRegs cfg))
        traceModeInt :: Int
        traceModeInt = case ccTraceConfig cfg of
            TraceNone -> 0
            TraceSignals _ -> 1
            TraceAll -> 2

-- | Locate a working C compiler executable on the host.
findCCompiler :: Maybe FilePath -> IO (Either String FilePath)
findCCompiler (Just path) = pure (Right path)
findCCompiler Nothing = do
    mCcEnv <- lookupEnv "CC"
    case mCcEnv of
        Just envCc | not (null envCc) -> pure (Right envCc)
        _ -> searchCandidates ["gcc", "clang", "cc"]
    where
        searchCandidates [] =
            pure (Left "No C compiler found (checked $CC, gcc, clang, cc)")
        searchCandidates (c : cs) = do
            mExe <- findExecutable c
            case mExe of
                Just exe -> pure (Right exe)
                Nothing -> searchCandidates cs

-- | Common C99 warning/size compiler flags parameterized by optimization tier.
commonCFlags :: Int -> [String]
commonCFlags optLevel =
    [ "-O" ++ show (max 0 (min 3 optLevel))
    , "-std=c99"
    , "-Wall"
    , "-Wextra"
    , "-Werror"
    , "-fno-asynchronous-unwind-tables"
    ]

-- | Run an external C toolchain step and format compiler/linker failures uniformly.
runCcStep :: String -> FilePath -> [String] -> IO (Either String ())
runCcStep label ccPath args = do
    (ec, _out, err) <- readProcessWithExitCode ccPath args ""
    case ec of
        ExitSuccess -> pure (Right ())
        ExitFailure code ->
            pure
                $ Left
                $ label
                    ++ " ("
                    ++ ccPath
                    ++ " "
                    ++ intercalate " " args
                    ++ ", exit "
                    ++ show code
                    ++ "):\n"
                    ++ err

-- | Compile a C99 file into an executable binary using the selected compiler.
compileCFile :: FilePath -> Int -> FilePath -> FilePath -> IO (Either String ())
compileCFile ccPath optLevel cPath outPath =
    compileCFileWith ccPath optLevel (splitDir cPath) [] cPath outPath

-- | True when running on native Windows (GHC reports @os == "mingw32"@).
isWindows :: Bool
isWindows = os == "mingw32"

-- | Linker strip flags (omitted on macOS where @ld64@ deprecates\/rejects @-s@).
stripFlags :: [String]
stripFlags
    | os == "darwin" = []
    | otherwise = ["-s"]

-- | Compile a C99 file along with external @--vhpi@ C\/object\/shared-library inputs.
compileCFileWith
    :: FilePath
    -> Int
    -> FilePath
    -> [FilePath]
    -> FilePath
    -> FilePath
    -> IO (Either String ())
compileCFileWith ccPath optLevel tmpDir vhpiFiles cPath outPath = do
    vhpiRes <- prepareVhpiLinkInputs ccPath optLevel tmpDir vhpiFiles
    case vhpiRes of
        Left err -> pure (Left err)
        Right vhpiArgs ->
            runCcStep "C compilation failed" ccPath $
                commonCFlags optLevel ++ stripFlags ++ [cPath] ++ vhpiArgs ++ ["-o", outPath, "-lm"]

-- | Compile a multi-TU C99 bundle in parallel using @nproc@ workers and link.
compileCShards
    :: FilePath
    -> Int
    -> FilePath
    -> TL.Text
    -> TL.Text
    -> [TL.Text]
    -> FilePath
    -> IO (Either String ())
compileCShards ccPath optLevel tmpDir hdrTxt rtTxt shardTxts outPath =
    compileCShardsWith ccPath optLevel tmpDir [] hdrTxt rtTxt shardTxts outPath

-- | Compile a multi-TU C99 bundle with external @--vhpi@ inputs and link.
compileCShardsWith
    :: FilePath
    -> Int
    -> FilePath
    -> [FilePath]
    -> TL.Text
    -> TL.Text
    -> [TL.Text]
    -> FilePath
    -> IO (Either String ())
compileCShardsWith ccPath optLevel tmpDir vhpiFiles hdrTxt rtTxt shardTxts outPath = do
    vhpiRes <- prepareVhpiLinkInputs ccPath optLevel tmpDir vhpiFiles
    case vhpiRes of
        Left err -> pure (Left err)
        Right vhpiArgs -> do
            TLIO.writeFile hdrPath hdrTxt
            TLIO.writeFile rtPath rtTxt
            mapM_ (uncurry TLIO.writeFile) shardPaths
            nProcs <- max 1 <$> getNumProcessorsCompat
            sem <- newQSem nProcs
            mvars <- mapM (compileOne sem) cPaths
            compResults <- mapM takeMVar mvars
            case [e | Left e <- compResults] of
                (err : _) -> pure (Left err)
                [] ->
                    runCcStep "C link failed" ccPath $
                        (("-O" ++ show clampedOpt) : stripFlags)
                            ++ ltoFlags
                            ++ objPaths
                            ++ vhpiArgs
                            ++ ["-o", outPath, "-lm"]
    where
        hdrPath = tmpDir ++ "/design.h"
        rtPath = tmpDir ++ "/rt.c"
        shardPaths =
            [ (tmpDir ++ "/shard_" ++ show idx ++ ".c", txt)
            | (idx, txt) <- zip [0 :: Int ..] shardTxts
            ]
        cPaths = rtPath : map fst shardPaths
        objPaths = [p ++ ".o" | p <- cPaths]
        clampedOpt = max 0 (min 3 optLevel)
        lowerCc = map toLower ccPath
        ltoFlags
            | clampedOpt < 3 = []
            | "clang" `isInfixOf` lowerCc = ["-flto=thin"]
            | "gcc" `isInfixOf` lowerCc = ["-flto=auto"]
            | otherwise = []
        baseFlags = commonCFlags optLevel ++ ltoFlags

        compileOne sem cp = do
            mv <- newEmptyMVar
            _ <- forkIO $ bracket_ (waitQSem sem) (signalQSem sem) $ do
                res <-
                    runCcStep
                        ("C shard compilation failed (" ++ cp ++ ")")
                        ccPath
                        (baseFlags ++ ["-c", cp, "-o", cp ++ ".o"])
                putMVar mv res
            pure mv

-- | Predicate identifying POSIX or Windows directory separator characters.
isPathSep :: Char -> Bool
isPathSep c = c == '/' || c == '\\'

-- | Extract the directory prefix of a file path, or @""@ when bare.
splitDir :: FilePath -> FilePath
splitDir p = case break isPathSep (reverse p) of
    (_, []) -> ""
    (_, _ : rest) -> reverse rest

-- | Extract the lowercase file extension (including @'.'@) from a path.
extOf :: FilePath -> String
extOf p = case break (== '.') (reverse baseName) of
    (_, []) -> ""
    (extRev, _) -> '.' : map toLower (reverse extRev)
    where
        baseName = takeWhile (not . isPathSep) (reverse p)

-- | Prepare external @--vhpi@ files for linking: compile @.c@ sources to objects
-- without Zeno's strict C99\/@-Werror@ flags, and forward objects\/archives\/shared
-- libraries directly.
prepareVhpiLinkInputs :: FilePath -> Int -> FilePath -> [FilePath] -> IO (Either String [String])
prepareVhpiLinkInputs ccPath optLevel tmpDir = go [] . zip [0 :: Int ..]
    where
        clampedOpt = max 0 (min 3 optLevel)
        go acc [] = pure (Right (concat (reverse acc)))
        go acc ((idx, path) : rest) = do
            exists <- doesFileExist path
            if not exists
                then pure (Left $ "VHPI input file not found: " ++ path)
                else case extOf path of
                    ".c" -> do
                        let objPath = tmpDir ++ "/vhpi_" ++ show idx ++ ".o"
                            dir = splitDir path
                            incArgs = ["-I" ++ dir | not (null dir)]
                            picFlags = ["-fPIC" | not isWindows]
                            cArgs =
                                (("-O" ++ show clampedOpt) : picFlags)
                                    ++ incArgs
                                    ++ ["-c", path, "-o", objPath]
                        res <- runCcStep ("VHPI C compilation failed (" ++ path ++ ")") ccPath cArgs
                        case res of
                            Right () -> go ([objPath] : acc) rest
                            Left err -> pure (Left err)
                    ext ->
                        let dir = splitDir path
                            rpath =
                                [ "-Wl,-rpath," ++ dir
                                | ext `elem` [".so", ".dylib"]
                                , not (null dir)
                                ]
                         in go ((rpath ++ [path]) : acc) rest

-- | Heuristic choosing parallel multi-TU sharded C compilation on larger designs.
shouldShardCompile :: LoweredDesign -> Bool
shouldShardCompile ld =
    designProcCount ld + nComb >= 24
    where
        (lo, hi) = bounds (lcdNodes (ldCombDAG ld))
        nComb = max 0 (hi - lo + 1)

-- | Emit C sources (single-TU or sharded) and compile into @outPath@.
buildBinary :: CConfig -> FilePath -> FilePath -> LoweredDesign -> IO (Either String ())
buildBinary cfg ccPath outPath ld
    | shouldShardCompile ld = do
        nProcs <- getNumProcessorsCompat
        let numShards = max 2 (min 8 nProcs)
        case emitCDesignSharded numShards cfg ld of
            Left err -> pure (Left err)
            Right (hdrTxt, rtTxt, shardTxts) ->
                withTempWorkDir $ \tmpDir ->
                    compileCShardsWith
                        ccPath
                        (ccOptLevel cfg)
                        tmpDir
                        (ccVhpiFiles cfg)
                        hdrTxt
                        rtTxt
                        shardTxts
                        outPath
    | otherwise = case emitCDesign cfg ld of
        Left err -> pure (Left err)
        Right cSrc -> withTempWorkDir $ \tmpDir -> do
            let cPath = tmpDir ++ "/design.c"
            TLIO.writeFile cPath cSrc
            compileCFileWith ccPath (ccOptLevel cfg) tmpDir (ccVhpiFiles cfg) cPath outPath

-- | Execute the C backend: emit @.c@, build a binary, or compile-and-run when
-- @mOutPath@ is 'Nothing'.
runCBackend :: CConfig -> Maybe FilePath -> Int -> LoweredDesign -> IO (Either String ())
runCBackend cfg mOutPath stopTimeFs ld =
    fmap (const ()) <$> runCBackendWithTraj cfg mOutPath stopTimeFs ld

-- | Execute the C backend and return parsed @--traj-out@ samples keyed by register
-- when running immediately with non-empty 'ccTrajRegs'.
runCBackendWithTraj
    :: CConfig
    -> Maybe FilePath
    -> Int
    -> LoweredDesign
    -> IO (Either String (IM.IntMap [(Double, Double)]))
runCBackendWithTraj = runCBackendWithTrajHook (pure ())

-- | Structured result returned by 'runCBackendWithResult', preserving the
-- exact exit status of a compiled simulation binary.
data CBackendResult
    = CBackendOk !(IM.IntMap [(Double, Double)])
    | CBackendSimExit !Int
    | CBackendError !String
    deriving (Show)

-- | Variant of 'runCBackendWithTraj' that invokes @onCompiled@ immediately
-- after C emission or native compilation completes (before launching simulation).
runCBackendWithTrajHook
    :: IO ()
    -> CConfig
    -> Maybe FilePath
    -> Int
    -> LoweredDesign
    -> IO (Either String (IM.IntMap [(Double, Double)]))
runCBackendWithTrajHook onCompiled cfg mOutPath stopTimeFs ld = do
    res <- runCBackendWithResult onCompiled cfg mOutPath stopTimeFs ld
    pure $ case res of
        CBackendOk traj -> Right traj
        CBackendSimExit code -> Left $ "Compiled C simulation exited with code " ++ show code
        CBackendError err -> Left err

-- | Execute the C backend while preserving the exact simulation exit code.
runCBackendWithResult
    :: IO ()
    -> CConfig
    -> Maybe FilePath
    -> Int
    -> LoweredDesign
    -> IO CBackendResult
runCBackendWithResult onCompiled cfg mOutPath stopTimeFs ld = case mOutPath of
    Just outPath
        | ".c" `isSuffixOf` map toLower outPath -> case emitCDesign cfg ld of
            Left err -> pure (CBackendError err)
            Right cSrc -> do
                TLIO.writeFile outPath cSrc
                onCompiled
                pure (CBackendOk IM.empty)
        | otherwise -> do
            mCc <- findCCompiler (ccCompiler cfg)
            case mCc of
                Left err -> pure (CBackendError err)
                Right ccPath -> do
                    res <- buildBinary cfg ccPath outPath ld
                    case res of
                        Left err -> pure (CBackendError err)
                        Right () -> do
                            onCompiled
                            pure (CBackendOk IM.empty)
    Nothing -> do
        mCc <- findCCompiler (ccCompiler cfg)
        case mCc of
            Left err -> pure (CBackendError err)
            Right ccPath -> withTempWorkDir $ \tmpDir -> do
                let exePath = tmpDir ++ (if isWindows then "/design_sim.exe" else "/design_sim")
                    trajPath = tmpDir ++ "/traj.dat"
                    needTraj = not (null (ccTrajRegs cfg))
                    runArgs =
                        ["--stop-time", show stopTimeFs ++ "fs"]
                            ++ (if needTraj then ["--traj-out", trajPath] else [])
                            ++ ccExtraRunArgs cfg
                compRes <- buildBinary cfg ccPath exePath ld
                case compRes of
                    Left err -> pure (CBackendError err)
                    Right () -> do
                        onCompiled
                        ec <- rawSystem exePath runArgs
                        case ec of
                            ExitSuccess
                                | needTraj -> do
                                    exists <- doesFileExist trajPath
                                    if exists
                                        then CBackendOk <$> parseTrajFile (ccTrajRegs cfg) trajPath
                                        else pure (CBackendOk IM.empty)
                                | otherwise -> pure (CBackendOk IM.empty)
                            ExitFailure code ->
                                pure (CBackendSimExit code)

-- | Parse ASCII @idx time val@ trajectory samples emitted by @--traj-out@.
parseTrajFile :: [Int] -> FilePath -> IO (IM.IntMap [(Double, Double)])
parseTrajFile regs path = do
    txt <- TIO.readFile path
    let revMap = foldl' step IM.empty (lines (T.unpack txt))
    pure (IM.map reverse revMap)
    where
        step acc ln = case words ln of
            [idxS, tS, vS]
                | Just idx <- readMaybe idxS :: Maybe Int
                , Just t <- readMaybe tS :: Maybe Double
                , Just v <- readMaybe vS :: Maybe Double
                , Just reg <- listToMaybe (drop idx regs) ->
                    IM.insertWith (++) reg [(t, v)] acc
            _ -> acc

-- | Run an action inside a fresh temporary directory removed upon completion.
withTempWorkDir :: (FilePath -> IO a) -> IO a
withTempWorkDir action = do
    tmpBase <- getTemporaryDirectory
    bracket (createUniqueDir tmpBase 0) removePathForcibly action
    where
        createUniqueDir :: FilePath -> Int -> IO FilePath
        createUniqueDir base !n = do
            let dir = base ++ "/zeno-c-" ++ show n
            created <-
                catchJust
                    (\e -> if isAlreadyExistsError e then Just () else Nothing)
                    (createDirectory dir >> pure True)
                    (\() -> pure False)
            if created
                then pure dir
                else createUniqueDir base (n + 1)
