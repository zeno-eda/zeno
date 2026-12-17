{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.FastLZ
-- Description : Pure Haskell implementation of FastLZ Level 1 compression
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- FastLZ is an extremely fast LZ77-based byte-oriented compression algorithm
-- developed by Ariya Hidayat. FastLZ Level 1 is natively supported by GTKWave
-- for Fast Signal Trace (FST) value-change chunk compression.
module Zeno.FST.FastLZ
    ( compressFastLZ1
    , decompressFastLZ1
    , compressFastLZ1IO
    , decompressFastLZ1IO
    )
where

import Control.Monad (when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Word (Word32, Word8)
import Foreign.Ptr (plusPtr)
import Foreign.Storable (peek, poke)
import System.IO.Unsafe (unsafePerformIO)

import Zeno.Compat.IO (createByteStringCompat)

-- | Computes the 13-bit FastLZ hash of 3 consecutive bytes at index @i@.
{-# INLINE hashAt #-}
hashAt :: BS.ByteString -> Int -> Int
hashAt !bs !i =
    let !u0 =
            fromIntegral (BS.index bs i)
                .|. (fromIntegral (BS.index bs (i + 1)) `shiftL` 8)
                :: Word32
        !u1 =
            fromIntegral (BS.index bs (i + 1))
                .|. (fromIntegral (BS.index bs (i + 2)) `shiftL` 8)
                :: Word32
        !v = (u0 `xor` (u1 `xor` (u0 `shiftR` 3))) .&. 0x1FFF
     in fromIntegral v

-- | Pure FastLZ Level 1 compression wrapper.
compressFastLZ1 :: BS.ByteString -> BS.ByteString
compressFastLZ1 bs = unsafePerformIO (compressFastLZ1IO bs)

-- | IO FastLZ Level 1 compression.
compressFastLZ1IO :: BS.ByteString -> IO BS.ByteString
compressFastLZ1IO !bs
    | inLen < 4 =
        if inLen == 0
            then return BS.empty
            else return $ BS.cons (fromIntegral (inLen - 1)) bs
    | otherwise = do
        htab <- newArray (0, 8191) 0 :: IO (IOUArray Int Int)
        let !maxOut = inLen + (inLen `shiftR` 4) + 66
        outBuf <- newArray (0, maxOut) 0 :: IO (IOUArray Int Word8)

        -- Initialize first 2 bytes as literals
        writeArray outBuf 0 31
        writeArray outBuf 1 (BS.index bs 0)
        writeArray outBuf 2 (BS.index bs 1)

        let !ipLimit = inLen - 12
            !ipBound = inLen - 2

        let loop :: Int -> Int -> Int -> Int -> IO (Int, Int, Int, Int)
            loop !ip !op !copy !copyPos
                | ip < ipLimit = do
                    let !anchor = ip
                        !hval = hashAt bs ip
                    ref <- readArray htab hval
                    let !distance = anchor - ref
                    writeArray htab hval anchor

                    let isMatch =
                            distance > 0
                                && distance < 8192
                                && BS.index bs ref == BS.index bs anchor
                                && BS.index bs (ref + 1) == BS.index bs (anchor + 1)
                                && BS.index bs (ref + 2) == BS.index bs (anchor + 2)

                    if not isMatch
                        then do
                            writeArray outBuf op (BS.index bs anchor)
                            let !op' = op + 1
                                !copy' = copy + 1
                            if copy' == 32
                                then do
                                    writeArray outBuf copyPos 31
                                    let !copyPos' = op'
                                    writeArray outBuf copyPos' 31
                                    loop (anchor + 1) (op' + 1) 0 copyPos'
                                else loop (anchor + 1) op' copy' copyPos
                        else do
                            let extend :: Int -> Int -> Int
                                extend !r !m
                                    | m < ipBound && BS.index bs r == BS.index bs m =
                                        extend (r + 1) (m + 1)
                                    | otherwise = m
                                !matchedEnd = extend (ref + 3) (anchor + 3)
                                !matchLen = matchedEnd - anchor

                            let !opAfterLit = if copy > 0 then op else copyPos
                            when (copy > 0) $
                                writeArray outBuf copyPos (fromIntegral (copy - 1))

                            let !dist = distance - 1
                            opAfterMatch <- encodeMatch outBuf opAfterLit (matchLen - 2) dist

                            writeArray htab (hashAt bs (matchedEnd - 2)) (matchedEnd - 2)
                            writeArray htab (hashAt bs (matchedEnd - 1)) (matchedEnd - 1)

                            writeArray outBuf opAfterMatch 31
                            loop matchedEnd (opAfterMatch + 1) 0 opAfterMatch
                | otherwise = return (ip, op, copy, copyPos)

        (!finalIp, !finalOp, !finalCopy, !finalCopyPos) <- loop 2 3 2 0

        let drainTail :: Int -> Int -> Int -> Int -> IO (Int, Int, Int)
            drainTail !ip !op !copy !copyPos
                | ip < inLen = do
                    writeArray outBuf op (BS.index bs ip)
                    let !op' = op + 1
                        !copy' = copy + 1
                    if copy' == 32
                        then do
                            writeArray outBuf copyPos 31
                            let !copyPos' = op'
                            writeArray outBuf copyPos' 31
                            drainTail (ip + 1) (op' + 1) 0 copyPos'
                        else drainTail (ip + 1) op' copy' copyPos
                | otherwise = return (op, copy, copyPos)

        (!tailOp, !tailCopy, !tailCopyPos) <-
            drainTail finalIp finalOp finalCopy finalCopyPos

        let !finalLen =
                if tailCopy > 0
                    then tailOp
                    else tailCopyPos

        when (tailCopy > 0) $
            writeArray outBuf tailCopyPos (fromIntegral (tailCopy - 1))

        packOutBuf outBuf finalLen
    where
        !inLen = BS.length bs

-- | Emits encoded match bytes for FastLZ Level 1.
encodeMatch
    :: IOUArray Int Word8
    -> Int
    -> Int
    -> Int
    -> IO Int
encodeMatch !buf !o !m !d
    | m > 262 = do
        writeArray buf o (fromIntegral ((7 `shiftL` 5) .|. (d `shiftR` 8)))
        writeArray buf (o + 1) 253
        writeArray buf (o + 2) (fromIntegral (d .&. 0xFF))
        encodeMatch buf (o + 3) (m - 262) d
    | m < 7 = do
        writeArray buf o (fromIntegral ((m `shiftL` 5) .|. (d `shiftR` 8)))
        writeArray buf (o + 1) (fromIntegral (d .&. 0xFF))
        return (o + 2)
    | otherwise = do
        writeArray buf o (fromIntegral ((7 `shiftL` 5) .|. (d `shiftR` 8)))
        writeArray buf (o + 1) (fromIntegral (m - 7))
        writeArray buf (o + 2) (fromIntegral (d .&. 0xFF))
        return (o + 3)

-- | Copies mutable buffer contents into a frozen ByteString.
packOutBuf :: IOUArray Int Word8 -> Int -> IO BS.ByteString
packOutBuf !arr !len =
    createByteStringCompat len $ \ptr -> do
        let copyLoop !i
                | i < len = do
                    !w <- readArray arr i
                    poke (ptr `plusPtr` i) w
                    copyLoop (i + 1)
                | otherwise = return ()
        copyLoop 0

-- | Copies a match run into the output buffer, handling self-overlapping runs.
copyMatchBytes :: IOUArray Int Word8 -> Int -> Int -> Int -> IO ()
copyMatchBytes !buf !op !dist !matchLen = go 0
    where
        !ref = op - dist
        go :: Int -> IO ()
        go !k
            | k < matchLen = do
                !b <- readArray buf (ref + k)
                writeArray buf (op + k) b
                go (k + 1)
            | otherwise = return ()

-- | Pure FastLZ Level 1 decompression wrapper.
decompressFastLZ1 :: BS.ByteString -> Int -> Maybe BS.ByteString
decompressFastLZ1 comp maxOut = unsafePerformIO (decompressFastLZ1IO comp maxOut)

-- | IO FastLZ Level 1 decompression.
decompressFastLZ1IO :: BS.ByteString -> Int -> IO (Maybe BS.ByteString)
decompressFastLZ1IO !comp !maxOut
    | inLen == 0 = return (Just BS.empty)
    | otherwise = do
        outBuf <- newArray (0, maxOut + 32) 0 :: IO (IOUArray Int Word8)
        let decLoop :: Int -> Int -> IO (Maybe Int)
            decLoop !ip !op
                | ip >= inLen = return (Just op)
                | otherwise = do
                    let !ctrl = fromIntegral (BS.index comp ip) :: Int
                        !ip1 = ip + 1
                    if ctrl < 32
                        then do
                            let !runLen = ctrl + 1
                            if op + runLen > maxOut || ip1 + runLen > inLen
                                then return Nothing
                                else do
                                    let copyLit :: Int -> IO ()
                                        copyLit !k
                                            | k < runLen = do
                                                let !b = BS.index comp (ip1 + k)
                                                writeArray outBuf (op + k) b
                                                copyLit (k + 1)
                                            | otherwise = return ()
                                    copyLit 0
                                    decLoop (ip1 + runLen) (op + runLen)
                        else do
                            let !len0 = (ctrl `shiftR` 5) - 1
                                !ofs0 = (ctrl .&. 31) `shiftL` 8
                            if len0 == 6
                                then do
                                    if ip1 + 1 >= inLen
                                        then return Nothing
                                        else do
                                            let !extra = fromIntegral (BS.index comp ip1) :: Int
                                                !len1 = len0 + extra
                                                !ofs1 =
                                                    ofs0 + fromIntegral (BS.index comp (ip1 + 1))
                                                !matchLen = len1 + 3
                                                !dist = ofs1 + 1
                                            if dist > op || op + matchLen > maxOut
                                                then return Nothing
                                                else do
                                                    copyMatchBytes outBuf op dist matchLen
                                                    decLoop (ip1 + 2) (op + matchLen)
                                else do
                                    if ip1 >= inLen
                                        then return Nothing
                                        else do
                                            let !ofs1 = ofs0 + fromIntegral (BS.index comp ip1)
                                                !matchLen = len0 + 3
                                                !dist = ofs1 + 1
                                            if dist > op || op + matchLen > maxOut
                                                then return Nothing
                                                else do
                                                    copyMatchBytes outBuf op dist matchLen
                                                    decLoop (ip1 + 1) (op + matchLen)

        mFinalOp <- decLoop 0 0
        case mFinalOp of
            Nothing -> return Nothing
            Just finalOp -> do
                bs <- packOutBuf outBuf finalOp
                return (Just bs)
    where
        !inLen = BS.length comp
