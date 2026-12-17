{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Execution.TextIO
-- Description : VHDL standard TextIO package (std.textio) execution engine
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements runtime support for the VHDL standard TextIO
-- package (std.textio), managing file lifecycle (open, close, eof, seek, truncate),
-- line operations (readline, writeline), and formatted value reading/writing.
module Zeno.Execution.TextIO
    ( openInitialFiles
    , closeAllFiles
    , execTextioCall
    )
where

import qualified Control.Exception as E
import Control.Monad (foldM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Foldable (mapM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified System.IO as SIO
import System.IO.Error (isEOFError)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO
    ( hSeekCompat
    , hTellCompat
    , openTextFileCompat
    )
-- Zeno Modules
import Zeno.Elaboration.IR (MemIndex, TextioOp (..), Value (..))
import Zeno.Execution.Format
    ( formatBit
    , formatHex
    , formatOctal
    , formatStdLogic
    , formatValue
    , padString
    , parseHex
    , parseOctal
    , parseTypedValue
    , valToOpenMode
    , valToString
    )
import Zeno.Execution.Monad
    ( SimM
    , getSimState
    , modifySimState
    , readReg
    , writeReg
    )
import Zeno.Execution.Types
    ( FileHandleMap (..)
    , MemoryPool (..)
    , SimState (..)
    , allocGCHeap
    , readGCHeap
    , simFileHandles
    , simFileInfos
    , simNextFileHandle
    , writeMemPool
    )

-- | Open initial files declared statically in the design.
openInitialFiles :: MemoryPool -> SimState -> IO SimState
openInitialFiles mem state = foldM openOne state fileInfos
    where
        fileInfos = filter ((>= 0) . fst) (IM.toList (simFileInfos state))
        openOne s (idx, (_, Nothing)) = do
            writeMemPool mem idx (VFile (-1))
            return s
        openOne s (idx, (mOpenVal, Just nameVal)) = do
            handle <- openNamedHandle filename mode
            let hid = simNextFileHandle s
                FileHandleMap hMap = simFileHandles s
                hMap' = Map.insert hid (handle, openModeVal) hMap
                s' =
                    s
                        { simFileHandles = FileHandleMap hMap'
                        , simNextFileHandle = hid + 1
                        }
            writeMemPool mem idx (VFile hid)
            return s'
            where
                filename = valToString nameVal
                openModeVal = fromMaybe (VEnum 0) mOpenVal
                mode = valToOpenMode openModeVal

        openNamedHandle "STDIN" _ = return SIO.stdin
        openNamedHandle "STDOUT" _ = return SIO.stdout
        openNamedHandle fname mode = openTextFileCompat fname mode

-- | Close all open files, skipping STDIN and STDOUT.
closeAllFiles :: SimState -> IO ()
closeAllFiles state = mapM_ closeHandle (Map.elems hMap)
    where
        FileHandleMap hMap = simFileHandles state
        closeHandle (h, _) =
            unless (h == SIO.stdin || h == SIO.stdout) $ do
                isOpen <- SIO.hIsOpen h
                when isOpen $ SIO.hClose h

-- | Register a newly opened file handle in simulator state and return its handle ID.
registerOpenHandle :: SIO.Handle -> Value -> SimM Int
registerOpenHandle handle modeVal = do
    state <- getSimState
    let hid = simNextFileHandle state
        FileHandleMap hMap = simFileHandles state
        hMap' = Map.insert hid (handle, modeVal) hMap
    modifySimState $ \s ->
        s
            { simFileHandles = FileHandleMap hMap'
            , simNextFileHandle = hid + 1
            }
    return hid

-- | Allocate a new dynamic string line buffer on the GC heap and point @lReg@ to it.
allocLineString :: MemIndex -> String -> SimM ()
allocLineString lReg str = do
    mem <- ask
    let lineVal = VArray (map (VEnum . fromEnum) str)
    hid <- liftIO $ allocGCHeap (mpHeap mem) [lineVal]
    writeReg lReg (VHeapRef hid)

-- | Look up an open file handle by its file register.
lookupOpenHandle :: String -> MemIndex -> SimM (SIO.Handle, Value)
lookupOpenHandle caller fReg = do
    state <- getSimState
    VFile hid <- readReg fReg
    let FileHandleMap hMap = simFileHandles state
    case Map.lookup hid hMap of
        Just entry -> return entry
        Nothing -> error $ caller ++ ": File not open: " ++ show hid

-- | Execute a formatted line read operation (`read`, `hread`, `oread`).
execLineRead :: (Value -> String -> (Value, String, Bool)) -> [MemIndex] -> SimM ()
execLineRead parseFn (lReg : valReg : rest) = do
    mem <- ask
    vPtr <- readReg lReg
    case vPtr of
        VHeapRef href | href > 0 -> do
            lineVal <- liftIO $ readGCHeap (mpHeap mem) href 0
            currentVal <- readReg valReg
            let fullStr = valToString lineVal
                (parsedVal, remainingStr, success) = parseFn currentVal fullStr
            if success
                then do
                    writeReg valReg parsedVal
                    allocLineString lReg remainingStr
                    writeGood True
                else writeGood False
        _ -> writeGood False
    where
        writeGood b
            | (goodReg : _) <- rest = writeReg goodReg (VBool b)
            | otherwise = return ()
execLineRead _ _ = return ()

-- | Execute a formatted line write operation (`write`, `hwrite`, `owrite`).
execLineWrite :: (Value -> String) -> [MemIndex] -> SimM ()
execLineWrite formatFn (lReg : valReg : rest) = do
    mem <- ask
    val <- readReg valReg
    justVal <- case rest of
        (justReg : _) -> readReg justReg
        [] -> return (VEnum 0)
    widthVal <- case rest of
        (_ : widthReg : _) -> readReg widthReg
        _ -> return (VInt 0)
    vPtr <- readReg lReg
    existingStr <- case vPtr of
        VHeapRef href | href > 0 -> valToString <$> liftIO (readGCHeap (mpHeap mem) href 0)
        _ -> return ""
    let paddedStr = padString (formatFn val) (isRightJustified justVal) (extractWidth widthVal)
    allocLineString lReg (existingStr ++ paddedStr)
    where
        isRightJustified (VEnum 1) = False
        isRightJustified (VInt 1) = False
        isRightJustified _ = True

        extractWidth (VInt w) = w
        extractWidth (VEnum w) = w
        extractWidth _ = 0
execLineWrite _ _ = return ()

-- | Execute a TextIO intrinsic subprogram call.
execTextioCall :: TextioOp -> [MemIndex] -> MemIndex -> SimM ()
execTextioCall tio actuals retDest = do
    state <- getSimState
    mem <- ask
    case tio of
        TioFileOpen
            | [statusReg, fReg, nameReg, modeReg] <- actuals -> do
                nameVal <- readReg nameReg
                modeVal <- readReg modeReg
                let filename = valToString nameVal
                    mode = valToOpenMode modeVal
                res <-
                    liftIO
                        ( E.try (openTextFileCompat filename mode)
                            :: IO (Either E.IOException SIO.Handle)
                        )
                case res of
                    Left _ -> writeReg statusReg (VEnum 2) -- name_error
                    Right handle -> do
                        hid <- registerOpenHandle handle modeVal
                        writeReg fReg (VFile hid)
                        writeReg statusReg (VEnum 0) -- open_ok
            | [fReg, nameReg, modeReg] <- actuals -> do
                nameVal <- readReg nameReg
                modeVal <- readReg modeReg
                let filename = valToString nameVal
                    mode = valToOpenMode modeVal
                handle <- liftIO $ openTextFileCompat filename mode
                hid <- registerOpenHandle handle modeVal
                writeReg fReg (VFile hid)
            | otherwise -> return ()
        TioFileClose
            | (fReg : _) <- actuals -> do
                VFile hid <- readReg fReg
                let FileHandleMap hMap = simFileHandles state
                case Map.lookup hid hMap of
                    Just (handle, _) -> liftIO $ do
                        isOpen <- SIO.hIsOpen handle
                        when isOpen $ SIO.hClose handle
                    Nothing -> return ()
                modifySimState (\s -> s{simFileHandles = FileHandleMap (Map.delete hid hMap)})
                writeReg fReg (VFile (-1))
            | otherwise -> return ()
        TioEndFile
            | (fReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "endfile" fReg
                eof <- liftIO $ do
                    res <- E.try (SIO.hLookAhead handle) :: IO (Either E.IOException Char)
                    case res of
                        Left e
                            | isEOFError e -> return True
                            | otherwise -> E.throwIO e
                        Right _ -> return False
                writeReg retDest (VBool eof)
            | otherwise -> return ()
        TioReadLine
            | (fReg : lReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "readline" fReg
                lineStr <- liftIO (E.try (SIO.hGetLine handle) :: IO (Either E.IOException String))
                case lineStr of
                    Left _ -> writeReg lReg VNull
                    Right str -> allocLineString lReg str
            | otherwise -> return ()
        TioWriteLine
            | (fReg : lReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "writeline" fReg
                vPtr <- readReg lReg
                case vPtr of
                    VHeapRef href | href > 0 -> do
                        lineVal <- liftIO $ readGCHeap (mpHeap mem) href 0
                        liftIO $ do
                            TIO.hPutStrLn handle (T.pack (valToString lineVal))
                            SIO.hFlush handle
                        writeReg lReg (VHeapRef 0)
                    _ -> return ()
            | otherwise -> return ()
        TioRead isStdLogic isBit ->
            execLineRead (parseTypedValue isStdLogic isBit) actuals
        TioWrite isStdLogic isBit ->
            execLineWrite formatFn actuals
            where
                formatFn
                    | isStdLogic = formatStdLogic
                    | isBit = formatBit
                    | otherwise = formatValue
        TioHRead isBit ->
            execLineRead (parseHex isBit) actuals
        TioHWrite isBit ->
            execLineWrite (formatHex isBit) actuals
        TioORead isBit ->
            execLineRead (parseOctal isBit) actuals
        TioOWrite isBit ->
            execLineWrite (formatOctal isBit) actuals
        TioFileState
            | (fReg : _) <- actuals -> do
                VFile hid <- readReg fReg
                let FileHandleMap hMap = simFileHandles state
                    isOpen = Map.member hid hMap
                writeReg retDest (VEnum (if isOpen then 1 else 0))
            | otherwise -> return ()
        TioFileMode
            | (fReg : _) <- actuals -> do
                (_, modeVal) <- lookupOpenHandle "file_mode" fReg
                writeReg retDest modeVal
            | otherwise -> return ()
        TioFilePosition
            | (fReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "file_position" fReg
                pos <- liftIO $ hTellCompat handle
                writeReg retDest (VInt (fromIntegral pos))
            | otherwise -> return ()
        TioFileSize
            | (fReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "file_size" fReg
                sz <- liftIO $ SIO.hFileSize handle
                writeReg retDest (VInt (fromIntegral sz))
            | otherwise -> return ()
        TioFileCanSeek
            | (fReg : _) <- actuals -> do
                VFile hid <- readReg fReg
                let FileHandleMap hMap = simFileHandles state
                case Map.lookup hid hMap of
                    Just (handle, _) -> do
                        seekable <- liftIO $ SIO.hIsSeekable handle
                        writeReg retDest (VBool seekable)
                    Nothing -> writeReg retDest (VBool False)
            | otherwise -> return ()
        TioFileSeek
            | (fReg : offsetReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "file_seek" fReg
                VInt offset <- readReg offsetReg
                liftIO $ hSeekCompat handle SIO.AbsoluteSeek (fromIntegral offset)
            | otherwise -> return ()
        TioFileRewind
            | (fReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "file_rewind" fReg
                liftIO $ hSeekCompat handle SIO.AbsoluteSeek 0
            | otherwise -> return ()
        TioFileTruncate
            | (fReg : sizeReg : _) <- actuals -> do
                (handle, _) <- lookupOpenHandle "file_truncate" fReg
                VInt sz <- readReg sizeReg
                liftIO $ SIO.hSetFileSize handle (fromIntegral sz)
            | otherwise -> return ()
