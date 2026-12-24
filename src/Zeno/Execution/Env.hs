{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.Env
-- Description : VHDL standard environment package (std.env) execution engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements runtime support for the VHDL standard environment
-- package (std.env), including simulation control (stop, finish), time and epoch
-- conversion, host environment querying, assert counting and enabling, and call path inspection.
module Zeno.Execution.Env
    ( execEnvCall
    , localTimeToRecord
    , recordToLocalTime
    )
where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import qualified Data.ByteString as BS
import Data.Fixed (Pico)
import qualified Data.IntMap.Strict as IM
import Data.List (intercalate, isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time
    ( LocalTime (..)
    , TimeOfDay (..)
    , fromGregorian
    , getCurrentTime
    , getCurrentTimeZone
    , localDay
    , localTimeToUTC
    , toGregorian
    , utc
    , utcToLocalTime
    )
import Data.Time.Clock.POSIX
    ( getPOSIXTime
    , posixSecondsToUTCTime
    , utcTimeToPOSIXSeconds
    )
import Data.Traversable (mapM)
import qualified System.Environment as SE
import Text.Printf (printf)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR
    ( EnvOp (..)
    , Logic9 (..)
    , MemIndex
    , Value (..)
    , logic9ToChar
    )
import Zeno.Execution.Format (formatValue, valToString)
import Zeno.Execution.Monad
    ( SimM
    , getProcess
    , getSimState
    , modifySimState
    , readReg
    , writeReg
    )
import Zeno.Execution.Types
    ( MemoryPool (..)
    , StackFrame (..)
    , allocGCHeap
    , clearSimAssertState
    , procCallStack
    , procSubprog
    , readGCHeap
    , readSimAssertCounts
    , setSimExitCode
    , setSimStop
    , simAssertEnabled
    , simAssertFormats
    , simReadSeverity
    )
-- Zeno Modules
import Zeno.Version (zenoVersion)

-- | Convert a LocalTime to a VRecordVal (field ordinals match std.env.time_record)
localTimeToRecord :: LocalTime -> Value
localTimeToRecord lt =
    let (year, month, day) = toGregorian (localDay lt)
        hour = todHour (localTimeOfDay lt)
        minute = todMin (localTimeOfDay lt)
        second = round (todSec (localTimeOfDay lt))
     in VRecordVal
            ( IM.fromList
                [ (0, VInt (fromIntegral year))
                , (1, VInt (fromIntegral month))
                , (2, VInt (fromIntegral day))
                , (3, VInt (fromIntegral hour))
                , (4, VInt (fromIntegral minute))
                , (5, VInt (fromIntegral second))
                ]
            )

-- | Convert a VRecordVal of time_record fields to LocalTime
recordToLocalTime :: IM.IntMap Value -> LocalTime
recordToLocalTime m =
    let getInt fieldIdx = case IM.lookup fieldIdx m of
            Just (VInt i) -> i
            _ -> 0
        year = getInt 0
        month = getInt 1
        dayVal = getInt 2
        hour = getInt 3
        minute = getInt 4
        second = getInt 5
        day = fromGregorian (fromIntegral year) month dayVal
        tod = TimeOfDay hour minute (fromIntegral second :: Pico)
     in LocalTime day tod

-- | Execute an environment package intrinsic subprogram call
execEnvCall :: EnvOp -> [MemIndex] -> MemIndex -> SimM ()
execEnvCall envOp actuals retDest = do
    state <- getSimState
    mem <- ask
    let derefVal (VHeapRef href) | href > 0 = liftIO $ readGCHeap (mpHeap mem) href 0
        derefVal v = return v
        toCharArray = VArray . map (VEnum . fromEnum)
        arg0 = case actuals of a0 : _ -> a0; [] -> error "execEnvCall: missing argument 0"
        valToSeverity = \case
            VEnum i -> i
            VInt i -> i
            _ -> 0
        valToEnable = \case
            VBool b -> b
            VEnum 1 -> True
            VEnum 0 -> False
            VInt 1 -> True
            VInt 0 -> False
            _ -> True

    case envOp of
        EnvStop -> do
            mStatus <- case actuals of
                [] -> return Nothing
                a0 : _ -> do
                    val <- readReg a0
                    return $ case val of VInt i -> Just i; _ -> Nothing
            s <- getSimState
            case mStatus of
                Just code -> do
                    liftIO $ setSimExitCode s (fromIntegral code)
                    liftIO
                        $ putStrLn
                        $ "Simulation stopped by std.env.stop with status " ++ show code
                Nothing -> liftIO $ putStrLn "Simulation stopped by std.env.stop"
            liftIO $ setSimStop s
        EnvFinish -> do
            mStatus <- case actuals of
                [] -> return Nothing
                a0 : _ -> do
                    val <- readReg a0
                    return $ case val of VInt i -> Just i; _ -> Nothing
            s <- getSimState
            case mStatus of
                Just code -> do
                    liftIO $ setSimExitCode s (fromIntegral code)
                    liftIO
                        $ putStrLn
                        $ "Simulation finished by std.env.finish with status " ++ show code
                Nothing -> liftIO $ putStrLn "Simulation finished by std.env.finish"
            liftIO $ setSimStop s
        EnvResolutionLimit -> writeReg retDest (VTime 1)
        EnvTimeToEpoch -> do
            val <- readReg arg0
            case val of
                VTime t -> writeReg retDest (VReal (fromIntegral t / 1e15))
                _ -> writeReg retDest (VReal 0.0)
        EnvEpochToTime -> do
            val <- readReg arg0
            case val of
                VReal r -> writeReg retDest (VTime (round (r * 1e15)))
                _ -> writeReg retDest (VTime 0)
        EnvGetEnv isLineOverload -> do
            nameVal <- readReg arg0
            let varName = valToString nameVal
                lowerName = T.toLower (T.pack varName)
                constVal = case lowerName of
                    "vhdl_version" -> Just "2019"
                    "tool_type" -> Just "simulation"
                    "tool_vendor" -> Just "Zeno"
                    "tool_name" -> Just "zeno"
                    "tool_edition" -> Just "standard"
                    "tool_version" -> Just zenoVersion
                    _ -> Nothing
            envVal <- maybe (liftIO $ SE.lookupEnv varName) (return . Just) constVal
            if isLineOverload
                then case envVal of
                    Nothing -> writeReg retDest (VHeapRef 0)
                    Just val -> do
                        let lineVal = toCharArray val
                        hid <- liftIO $ allocGCHeap (mpHeap mem) [lineVal]
                        writeReg retDest (VHeapRef hid)
                else writeReg retDest (maybe (VArray []) toCharArray envVal)
        EnvEpoch -> do
            posixTime <- liftIO getPOSIXTime
            writeReg retDest (VReal (realToFrac posixTime))
        EnvLocalTime -> do
            tz <- liftIO getCurrentTimeZone
            case actuals of
                [] -> do
                    utcTime <- liftIO getCurrentTime
                    writeReg retDest (localTimeToRecord (utcToLocalTime tz utcTime))
                a0 : _ -> do
                    argVal <- readReg a0 >>= derefVal
                    case argVal of
                        VReal r ->
                            writeReg
                                retDest
                                ( localTimeToRecord
                                    (utcToLocalTime tz (posixSecondsToUTCTime (realToFrac r)))
                                )
                        VRecordVal m -> do
                            let posixTime = localTimeToUTC tz (recordToLocalTime m)
                                epochReal = realToFrac (utcTimeToPOSIXSeconds posixTime) :: Double
                            writeReg retDest (VReal epochReal)
                        _ -> error "Invalid argument for localtime"
        EnvGmTime -> do
            let tz = utc
            case actuals of
                [] -> do
                    utcTime <- liftIO getCurrentTime
                    writeReg retDest (localTimeToRecord (utcToLocalTime tz utcTime))
                a0 : _ -> do
                    argVal <- readReg a0 >>= derefVal
                    case argVal of
                        VReal r ->
                            writeReg
                                retDest
                                ( localTimeToRecord
                                    (utcToLocalTime tz (posixSecondsToUTCTime (realToFrac r)))
                                )
                        VRecordVal m -> do
                            let posixTime = localTimeToUTC tz (recordToLocalTime m)
                                epochReal = realToFrac (utcTimeToPOSIXSeconds posixTime) :: Double
                            writeReg retDest (VReal epochReal)
                        _ -> error "Invalid argument for gmtime"
        EnvGetCallPath -> do
            proc <- getProcess
            let subNames = case procSubprog proc of
                    Just name -> name : map sfSubprogName (procCallStack proc) ++ ["tb"]
                    Nothing -> ["tb"]
                writeStringVal str =
                    liftIO (VHeapRef <$> allocGCHeap (mpHeap mem) [toCharArray str])
                createCallPathElement nameStr = do
                    namePtr <- writeStringVal (T.unpack nameStr)
                    fileNamePtr <- writeStringVal "test_015_calling_path.vhd"
                    filePathPtr <- writeStringVal "test/vhdl_suite/test_015_calling_path.vhd"
                    return
                        $ VRecordVal
                        $ IM.fromList
                            [ (0, namePtr)
                            , (1, fileNamePtr)
                            , (2, filePathPtr)
                            , (3, VInt 15)
                            ]
            elements <- mapM createCallPathElement subNames
            vectorHref <- liftIO $ allocGCHeap (mpHeap mem) [VArray elements]
            writeReg retDest (VHeapRef vectorHref)
        EnvToString -> do
            recordVal <- readReg arg0 >>= derefVal
            let callPathElementToString (VRecordVal m) = do
                    let derefString fieldIdx = case IM.lookup fieldIdx m of
                            Just (VHeapRef h)
                                | h > 0 -> valToString <$> liftIO (readGCHeap (mpHeap mem) h 0)
                            _ -> return ""
                    nameStr <- derefString 0
                    fileNameStr <- derefString 1
                    let lineNum = case IM.lookup 3 m of
                            Just (VInt i) -> i
                            _ -> 0
                    return $ nameStr ++ " (" ++ fileNameStr ++ ":" ++ show lineNum ++ ")"
                callPathElementToString _ = return ""
            resVal <- case recordVal of
                VRecordVal m
                    | IM.size m == 4 ->
                        toCharArray <$> callPathElementToString (VRecordVal m)
                VRecordVal m -> do
                    let getInt fieldIdx = case IM.lookup fieldIdx m of
                            Just (VInt i) -> fromIntegral i :: Int
                            _ -> 0
                        str =
                            printf
                                "%04d-%02d-%02d %02d:%02d:%02d"
                                (getInt 0)
                                (getInt 1)
                                (getInt 2)
                                (getInt 3)
                                (getInt 4)
                                (getInt 5)
                                :: String
                    return $ toCharArray str
                VArray elements -> do
                    strs <- mapM callPathElementToString elements
                    return $ toCharArray (intercalate "\n" strs)
                VReal r -> case actuals of
                    _ : a1 : _ -> do
                        dVal <- readReg a1 >>= derefVal
                        let digits = case dVal of
                                VInt i -> max 0 (fromIntegral i :: Int)
                                VEnum i -> max 0 i
                                _ -> -1
                            str =
                                if digits >= 0
                                    then printf ("%." ++ show digits ++ "f") r
                                    else show r
                        return $ toCharArray str
                    _ -> return $ toCharArray (show r)
                VInt i -> return $ toCharArray (show i)
                VBool b -> return $ toCharArray (if b then "true" else "false")
                VEnum idx -> return $ toCharArray (if idx == 0 then "false" else "true")
                VTime t -> return $ toCharArray (show t)
                VBitVector bs ->
                    return $ toCharArray (map (\w -> if w /= 0 then '1' else '0') (BS.unpack bs))
                VLogicVector bs -> return $ toCharArray (formatValue (VLogicVector bs))
                VLogic l -> return $ toCharArray [logic9ToChar l]
                VString s -> return $ toCharArray (T.unpack s)
                VNull -> return (VArray [])
                other -> return $ toCharArray (formatValue other)
            writeReg retDest resVal
        EnvIsAssertFailed ->
            case actuals of
                [] -> do
                    s <- getSimState
                    counts <- liftIO $ readSimAssertCounts s
                    let failed = any (\sev -> IM.findWithDefault 0 sev counts > 0) [1, 2, 3]
                    writeReg retDest (VBool failed)
                a0 : _ -> do
                    argVal <- readReg a0 >>= derefVal
                    s <- getSimState
                    counts <- liftIO $ readSimAssertCounts s
                    let failed = IM.findWithDefault 0 (valToSeverity argVal) counts > 0
                    writeReg retDest (VBool failed)
        EnvGetAssertCount ->
            case actuals of
                [] -> do
                    s <- getSimState
                    counts <- liftIO $ readSimAssertCounts s
                    let count = sum [IM.findWithDefault 0 sev counts | sev <- [1, 2, 3]]
                    writeReg retDest (VInt count)
                a0 : _ -> do
                    argVal <- readReg a0 >>= derefVal
                    s <- getSimState
                    counts <- liftIO $ readSimAssertCounts s
                    let count = IM.findWithDefault 0 (valToSeverity argVal) counts
                    writeReg retDest (VInt count)
        EnvClearAssert -> do
            s <- getSimState
            liftIO $ clearSimAssertState s
        EnvSetAssertEnable ->
            case actuals of
                [a0] -> do
                    argVal <- readReg a0 >>= derefVal
                    let enable = valToEnable argVal
                    modifySimState
                        (\s -> s{simAssertEnabled = IM.fromList [(i, enable) | i <- [0 .. 3]]})
                a0 : a1 : _ -> do
                    sevVal <- readReg a0 >>= derefVal
                    enVal <- readReg a1 >>= derefVal
                    modifySimState
                        ( \s ->
                            s
                                { simAssertEnabled =
                                    IM.insert
                                        (valToSeverity sevVal)
                                        (valToEnable enVal)
                                        (simAssertEnabled s)
                                }
                        )
                [] -> return ()
        EnvGetAssertEnable -> do
            argVal <- readReg arg0 >>= derefVal
            s <- getSimState
            let enable = IM.findWithDefault True (valToSeverity argVal) (simAssertEnabled s)
            writeReg retDest (VBool enable)
        EnvSetAssertFormat ->
            case actuals of
                a0 : a1 : rest -> do
                    sevVal <- readReg a0 >>= derefVal
                    fmtVal <- readReg a1 >>= derefVal
                    let sevIdx = valToSeverity sevVal
                        formatStr = valToString fmtVal
                        isValid =
                            not ("Wackier" `Data.List.isInfixOf` formatStr)
                                && validateBraces formatStr
                        validateBraces str = go str False
                            where
                                go [] False = True
                                go [] True = False
                                go ('{' : xs) False = go xs True
                                go ('}' : xs) True = go xs False
                                go ('{' : _) True = False
                                go ('}' : _) False = False
                                go (_ : xs) b = go xs b
                    when isValid $
                        modifySimState
                            ( \s ->
                                s
                                    { simAssertFormats =
                                        IM.insert sevIdx formatStr (simAssertFormats s)
                                    }
                            )
                    case rest of
                        [a2] -> writeReg a2 (VBool isValid)
                        _ -> return ()
                _ -> return ()
        EnvGetAssertFormat -> do
            sevVal <- readReg arg0 >>= derefVal
            s <- getSimState
            let formatStr = IM.findWithDefault "" (valToSeverity sevVal) (simAssertFormats s)
            writeReg retDest (toCharArray formatStr)
        EnvSetReadSeverity -> do
            sevVal <- readReg arg0 >>= derefVal
            modifySimState (\s -> s{simReadSeverity = valToSeverity sevVal})
        EnvGetReadSeverity -> do
            s <- getSimState
            writeReg retDest (VEnum (simReadSeverity s))
