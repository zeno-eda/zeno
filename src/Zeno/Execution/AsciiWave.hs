{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Zeno.Execution.AsciiWave
    ( limitTraceMap
    , staticColWidth
    , printAsciiHeader
    , printAsciiRow
    )
where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Foldable (forM_)
import Data.IORef (IORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import Data.List (intercalate)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Data.Traversable (mapM)
import Data.Word (Word8)
import Prelude hiding (mapM, mapM_)

import Zeno.Elaboration.IR
    ( Delta
    , MemIndex
    , Time
    , TraceEnumLit (..)
    , TraceMap
    , TraceSignal (..)
    , TraceType (..)
    , Value (..)
    , isTraceBitCharLike
    , logic9ToWord8
    )
import Zeno.Execution.Types (MemoryPool, readMemPool)

-- | Restricts the TraceMap to a maximum of 10 signals or a maximum total line width of 160 characters.
-- Returns the truncated TraceMap and an optional warning message.
limitTraceMap :: TraceMap -> (TraceMap, Maybe String)
limitTraceMap tm =
    let maxSignals = 10
        maxWidth = 160
        go :: Int -> Int -> [(Int, TraceSignal)] -> ([(Int, TraceSignal)], Bool)
        go _ _ [] = ([], False)
        go count currentWidth ((i, ts) : xs)
            | count >= maxSignals = ([], True)
            | otherwise =
                let w = staticColWidth i ts
                    newWidth = currentWidth + 3 + w
                 in if newWidth > maxWidth
                        then ([], True)
                        else
                            let (rest, truncated) = go (count + 1) newWidth xs
                             in ((i, ts) : rest, truncated)

        (keptIdxed, isTruncated) = go 0 25 (zip [0 ..] tm)
        kept = map snd keptIdxed
        warning =
            if isTruncated
                then
                    Just $
                        "Warning: ASCII Waveform Viewer output has been truncated to the first "
                            ++ show (length kept)
                            ++ " signals to fit within terminal width limits."
                else Nothing
     in (kept, warning)

-- | Format time as standard decimal point notation with exactly 12 decimal places using fast integer math.
formatTimeDecimal :: Time -> String
formatTimeDecimal t =
    let picosecs = (t + 500) `div` 1000
        s = show picosecs
        len = length s
     in if len <= 12
            then "0." ++ replicate (12 - len) '0' ++ s
            else
                let (dec, frac) = splitAt (len - 12) s
                 in dec ++ "." ++ frac

-- | Helper to pad a string to the right with spaces
padRight :: Int -> String -> String
padRight n s = s ++ replicate (max 0 (n - length s)) ' '

-- | Helper to pad a string to the left with spaces
padLeft :: Int -> String -> String
padLeft n s = replicate (max 0 (n - length s)) ' ' ++ s

-- | Static calculation of the maximum possible width of each signal's value
staticColWidth :: Int -> TraceSignal -> Int
staticColWidth i (TraceSignal _ _ vtype _ lengthHint) =
    let headerLen = length ("[" ++ show i ++ "]")
        valLen = case vtype of
            TraceEnum lits -> max 5 (maximum (5 : map litLen lits))
            TraceArray True elemType _ _
                | isTraceBitCharLike elemType ->
                    if lengthHint <= 8
                        then lengthHint
                        else 2 + ((lengthHint + 3) `div` 4)
            TraceArray _ elemType _ _
                | isTraceBitCharLike elemType ->
                    min 120 (lengthHint * 2 + 2)
            TraceInteger -> 11
            TraceReal -> 12
            TracePhysical -> 15
            _ -> 10
     in max headerLen valLen
    where
        litLen (TraceEnumChar _) = 1
        litLen (TraceEnumId name) = T.length name

-- | Helper to print the table headers
printAsciiHeader :: TraceMap -> [Int] -> Maybe String -> IO ()
printAsciiHeader traceMap colWidths mWarning = do
    case mWarning of
        Just warn -> putStrLn warn >> putStrLn ""
        Nothing -> return ()
    putStrLn "ASCII Waveform Viewer - Traced Signals Legend:"
    forM_ (zip [0 ..] traceMap) $ \(i, TraceSignal path _ _ prettyTy _) -> do
        let fullName = T.unpack (T.intercalate "." path)
        putStrLn $ "  [" ++ show i ++ "] " ++ fullName ++ " (" ++ T.unpack prettyTy ++ ")"
    putStrLn ""
    let cols = ["[" ++ show i ++ "]" | i <- [0 .. length traceMap - 1]]
        timeHeader = "Time (s)"
        headerLine =
            padLeft 22 timeHeader
                ++ " | "
                ++ intercalate " | " [padRight w col | (w, col) <- zip colWidths cols]
        sepLine =
            replicate 23 '-' ++ "+" ++ intercalate "+" [replicate (w + 2) '-' | w <- colWidths]
    putStrLn headerLine
    putStrLn sepLine

-- | Helper to print a single simulation state row
printAsciiRow
    :: Time
    -> Delta
    -> MemoryPool
    -> TraceMap
    -> [Int]
    -> IORef (Map.Map MemIndex Value)
    -> Bool
    -> IO ()
printAsciiRow time delta mem traceMap colWidths lastPrintedRef forcePrint = do
    currentVals <-
        mapM
            ( \(TraceSignal _ idx vtype _ _) -> do
                val <- readMemPool mem idx
                return (idx, vtype, val)
            )
            traceMap
    cache <- readIORef lastPrintedRef
    let changed =
            forcePrint
                || any
                    ( \(idx, _, val) -> case Map.lookup idx cache of
                        Just lastVal -> val /= lastVal
                        Nothing -> True
                    )
                    currentVals
    when changed $ do
        let newCache = Map.fromList [(idx, val) | (idx, _, val) <- currentVals]
        writeIORef lastPrintedRef (Map.union newCache cache)
        let formattedVals = [formatWaveValue vtype val | (_, vtype, val) <- currentVals]
            timeStr = padLeft 22 (formatTimeDecimal time)
            rowLine =
                timeStr
                    ++ " | "
                    ++ intercalate " | " [padRight w val | (w, val) <- zip colWidths formattedVals]
        putStrLn rowLine

-- Format helper for ASCII Waveform values
formatWaveValue :: TraceType -> Value -> String
formatWaveValue _type val = case val of
    VInt i -> show i
    VReal r -> show r
    VBool b -> if b then "true" else "false"
    VTime t -> show t ++ " fs"
    VEnum i -> formatEnumIdx i
    VBit b -> formatEnumIdx (fromIntegral b)
    VLogic l -> formatEnumIdx (fromEnum l)
    VString s -> T.unpack s
    VBitVector bs -> formatBitBytes (BS.unpack bs)
    VLogicVector bs -> formatBits (BS.unpack bs)
    VArray vals -> case _type of
        TraceArray True elemType _ _
            | isTraceBitCharLike elemType ->
                formatBits (map valToWord8 vals)
        _ -> "[" ++ intercalate "," (map (formatWaveValue TraceUnknown) vals) ++ "]"
    VRecordVal fields ->
        "{"
            ++ intercalate
                ","
                [show k ++ ":" ++ formatWaveValue TraceUnknown v | (k, v) <- IM.toAscList fields]
            ++ "}"
    VMirrorVal fields ->
        "{"
            ++ intercalate
                ","
                [T.unpack k ++ ":" ++ formatWaveValue TraceUnknown v | (k, v) <- Map.toList fields]
            ++ "}"
    VHeapRef h -> "href(" ++ show h ++ ")"
    VFile fd -> "file(" ++ show fd ++ ")"
    VProtectedVal _ -> "<protected>"
    VNull -> "U"
    where
        formatEnumIdx i = case _type of
            TraceEnum literals
                | i >= 0
                , Just lit <- listToMaybe (drop i literals) -> case lit of
                    TraceEnumChar c -> [c]
                    TraceEnumId name -> T.unpack name
            _ -> show i

        valToWord8 (VEnum i) = fromIntegral i
        valToWord8 (VBit b) = b
        valToWord8 (VLogic l) = logic9ToWord8 l
        valToWord8 _ = 0

        formatBitBytes ws =
            let bitChars = map (\w -> if w == 0 then '0' else '1') ws
             in if length bitChars <= 8
                    then bitChars
                    else "0x" ++ binToHex bitChars
        valueToBitChar (TraceEnum literals) (VEnum i)
            | i >= 0
            , Just lit <- listToMaybe (drop i literals) = case lit of
                TraceEnumChar c -> c
                TraceEnumId "false" -> '0'
                TraceEnumId "true" -> '1'
                _ -> 'X'
            | otherwise = 'X'
        valueToBitChar _ _ = 'X'

        formatBits :: [Word8] -> String
        formatBits ws =
            let elemType = case _type of
                    TraceArray _ et _ _ -> et
                    _ -> TraceEnum (map TraceEnumChar "UX01ZWLH-")
                bitChars = map (\w -> valueToBitChar elemType (VEnum (fromIntegral w))) ws
             in if all (`elem` ("01" :: String)) bitChars
                    then
                        if length bitChars <= 8
                            then bitChars
                            else "0x" ++ binToHex bitChars
                    else bitChars

        binToHex :: String -> String
        binToHex binStr =
            let len = length binStr
                padded = replicate ((4 - (len `mod` 4)) `mod` 4) '0' ++ binStr
                groups = chunksOf 4 padded
             in map groupToHex groups

        chunksOf :: Int -> [a] -> [[a]]
        chunksOf _ [] = []
        chunksOf n xs = take n xs : chunksOf n (drop n xs)

        groupToHex :: String -> Char
        groupToHex "0000" = '0'
        groupToHex "0001" = '1'
        groupToHex "0010" = '2'
        groupToHex "0011" = '3'
        groupToHex "0100" = '4'
        groupToHex "0101" = '5'
        groupToHex "0110" = '6'
        groupToHex "0111" = '7'
        groupToHex "1000" = '8'
        groupToHex "1001" = '9'
        groupToHex "1010" = 'A'
        groupToHex "1011" = 'B'
        groupToHex "1100" = 'C'
        groupToHex "1101" = 'D'
        groupToHex "1110" = 'E'
        groupToHex "1111" = 'F'
        groupToHex _ = 'X'
