{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.FST.VCDATA
-- Description : Value Change (VCDATA) block serialization and chunking
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Manages accumulation of signal value changes across simulation time using
-- flat per-handle native byte chains, FastLZ block compression, and flushing of
-- 4MB 'FST_BL_VCDATA' chunks to disk.
module Zeno.FST.VCDATA
    ( VCDATASession
    , newVCDATASession
    , emitTimeStep
    , ensureScratchPtr
    , emitIfChangedBit
    , emitIfChangedVecPtr
    , emitIfChangedReal
    , flushVCDATAChunk
    , finalizeVCDATA
    )
where

-- Standard libraries
import Control.Monad (when)
import Data.Array.IO (IOArray, IOUArray, newArray)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
-- External libraries
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Alloc (alloca, free, mallocBytes, reallocBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, poke, pokeByteOff)
import System.IO
    ( Handle
    , SeekMode (AbsoluteSeek)
    , hFlush
    )

-- Zeno modules
import Zeno.Compat.IO
    ( hSeekCompat
    , hTellCompat
    , unsafeReadArray
    , unsafeWriteArray
    )
import Zeno.FST.FastLZ (compressFastLZ1)
import Zeno.FST.Header (putWord64BE)
import Zeno.FST.Types (VarHandle, blSkip, blVcData)
import Zeno.FST.Varint (putVarint64)

-- | Session state holding accumulated value changes for active VCDATA chunks
-- using flat mutable byte buffers and per-handle byte chains.
data VCDATASession = VCDATASession
    { vsFileHandle :: !Handle
      -- ^ Output trace file handle
    , vsMaxHandle :: !Word64
      -- ^ Highest assigned signal handle
    , vsMaxValPos :: !Int
      -- ^ Byte size of curval buffer
    , vsCurValPtr :: !(Ptr Word8)
      -- ^ Chunk-start curval snapshot
    , vsNextCurValPtr :: !(Ptr Word8)
      -- ^ Live curval tracking buffer
    , vsPrevPrinted :: !(IOUArray Int Word8)
      -- ^ Per-handle printed flag
    , vsChainPtr :: !(IOArray Int (Ptr Word8))
      -- ^ Per-handle payload buffers
    , vsChainLen :: !(IOUArray Int Int)
      -- ^ Per-handle used byte counts
    , vsChainCap :: !(IOUArray Int Int)
      -- ^ Per-handle buffer capacities
    , vsChainPrevT :: !(IOUArray Int Word32)
      -- ^ Last time index per handle
    , vsTmpPtrRef :: !(IORef (Ptr Word8))
      -- ^ Reusable ASCII scratch pointer
    , vsTmpCapRef :: !(IORef Int)
      -- ^ Current scratch byte capacity
    , vsCurTime :: !(IORef Word64)
      -- ^ Most recent recorded time
    , vsSecStartTime :: !(IORef Word64)
      -- ^ Active chunk start timestamp
    , vsTimeIndex :: !(IORef Word32)
      -- ^ Active time index in chunk
    , vsTimeCount :: !(IORef Word32)
      -- ^ Number of times in active chunk
    , vsLastTime :: !(IORef Word64)
      -- ^ Last distinct timestamp emitted
    , vsTimeChanges :: !(IORef [Word64])
      -- ^ Reversed chunk timestamp deltas
    , vsApproxBytes :: !(IORef Int)
      -- ^ Approximate queued payload size
    , vsSectionCount :: !(IORef Word64)
      -- ^ Number of flushed VCDATA blocks
    }

-- | Break size triggering a section flush to disk (4MB default in FST).
fstBreakSize :: Int
fstBreakSize = 4194304

-- | Write all bytes of a strict 'BS.ByteString' into a raw pointer.
writeBsToPtr :: Ptr Word8 -> BS.ByteString -> IO ()
writeBsToPtr !dst !bs = go 0
    where
        !len = BS.length bs
        go !i
            | i >= len = return ()
            | otherwise = do
                pokeByteOff dst i (BS.index bs i)
                go (i + 1)

-- | Copy @len@ bytes from @src@ to @dst@ in 8-byte chunks where possible.
copyBytesPtr :: Ptr Word8 -> Ptr Word8 -> Int -> IO ()
copyBytesPtr !dst !src !len = go8 0
    where
        !len8 = len .&. (-8)
        go8 !i
            | i >= len8 = go1 i
            | otherwise = do
                !w <- peekByteOff src i :: IO Word64
                pokeByteOff dst i w
                go8 (i + 8)
        go1 !i
            | i >= len = return ()
            | otherwise = do
                !b <- peekByteOff src i :: IO Word8
                pokeByteOff dst i b
                go1 (i + 1)

-- | Compare @len@ bytes between two raw pointers without allocation.
bytesEqualPtr :: Ptr Word8 -> Ptr Word8 -> Int -> IO Bool
bytesEqualPtr !p1 !p2 !len = go8 0
    where
        !len8 = len .&. (-8)
        go8 !i
            | i >= len8 = go1 i
            | otherwise = do
                !w1 <- peekByteOff p1 i :: IO Word64
                !w2 <- peekByteOff p2 i :: IO Word64
                if w1 /= w2 then return False else go8 (i + 8)
        go1 !i
            | i >= len = return True
            | otherwise = do
                !b1 <- peekByteOff p1 i :: IO Word8
                !b2 <- peekByteOff p2 i :: IO Word8
                if b1 /= b2 then return False else go1 (i + 1)

-- | Check whether all bytes in @[0 .. len - 1]@ are binary ASCII ('0' or '1').
allBinaryPtr :: Ptr Word8 -> Int -> IO Bool
allBinaryPtr !ptr !len = go 0
    where
        go !i
            | i >= len = return True
            | otherwise = do
                !b <- peekByteOff ptr i :: IO Word8
                if b == 48 || b == 49 then go (i + 1) else return False

-- | Encode a 'Word32' as ULEB128 into @ptr@ at @off@, returning next offset.
{-# INLINE writeVarint32Ptr #-}
writeVarint32Ptr :: Ptr Word8 -> Int -> Word32 -> IO Int
writeVarint32Ptr !ptr !off !v
    | v < 0x80 = do
        pokeByteOff ptr off (fromIntegral v :: Word8)
        return (off + 1)
    | otherwise = do
        pokeByteOff ptr off (fromIntegral ((v .&. 0x7F) .|. 0x80) :: Word8)
        writeVarint32Ptr ptr (off + 1) (v `shiftR` 7)

-- | Extract raw IEEE-754 bits from a 'Double'.
{-# INLINE doubleToWord64 #-}
doubleToWord64 :: Double -> IO Word64
doubleToWord64 !d =
    alloca $ \ptrD -> do
        poke ptrD d
        peek (castPtr ptrD :: Ptr Word64)

-- | Encode a big-endian IEEE-754 double directly into @ptr@ at @off@.
{-# INLINE writeDoubleBEPtr #-}
writeDoubleBEPtr :: Ptr Word8 -> Int -> Double -> IO ()
writeDoubleBEPtr !ptr !off !d = do
    !w <- doubleToWord64 d
    go w 0
    where
        go !w !k
            | k >= 8 = return ()
            | otherwise = do
                let !sh = (7 - k) `shiftL` 3
                pokeByteOff ptr (off + k) (fromIntegral ((w `shiftR` sh) .&. 0xFF) :: Word8)
                go w (k + 1)

-- | Compare an IEEE-754 double (big-endian) against the 8 bytes at @ptr@.
{-# INLINE doubleEqualBEPtr #-}
doubleEqualBEPtr :: Ptr Word8 -> Double -> IO Bool
doubleEqualBEPtr !ptr !d = do
    !w <- doubleToWord64 d
    !be <- readBE 0 0
    return (w == be)
    where
        readBE !k !acc
            | k >= 8 = return acc
            | otherwise = do
                !b <- peekByteOff ptr k :: IO Word8
                readBE (k + 1) ((acc `shiftL` 8) .|. fromIntegral b)

-- | Pack binary ASCII bytes ('0'/'1') from @srcPtr@ into packed big-endian
-- bytes at @dstPtr + dstOff@, returning the next byte offset.
packBitsPtrToPtr :: Ptr Word8 -> Int -> Ptr Word8 -> Int -> IO Int
packBitsPtrToPtr !dstPtr !dstOff !srcPtr !bitLen = goByte 0 dstOff
    where
        !byteCount = (bitLen + 7) `shiftR` 3
        goByte !bIdx !outPos
            | bIdx >= byteCount = return outPos
            | otherwise = do
                !byteVal <- accumBits (bIdx `shiftL` 3) 0 0
                pokeByteOff dstPtr outPos byteVal
                goByte (bIdx + 1) (outPos + 1)
        accumBits :: Int -> Int -> Word8 -> IO Word8
        accumBits !startBit !k !acc
            | k >= 8 = return acc
            | startBit + k < bitLen = do
                !b <- peekByteOff srcPtr (startBit + k) :: IO Word8
                let !acc' = if b == 49 then acc .|. (1 `shiftL` (7 - k)) else acc
                accumBits startBit (k + 1) acc'
            | otherwise = accumBits startBit (k + 1) acc

-- | Ensure per-handle buffer @h@ has at least @needBytes@ free bytes.
{-# INLINE ensureChainSpace #-}
ensureChainSpace :: VCDATASession -> Int -> Int -> IO (Ptr Word8, Int)
ensureChainSpace session !h !needBytes = do
    len <- unsafeReadArray (vsChainLen session) h
    cap <- unsafeReadArray (vsChainCap session) h
    ptr <- unsafeReadArray (vsChainPtr session) h
    let !req = len + needBytes
    if req <= cap
        then return (ptr, len)
        else do
            let !newCap = growCap (max 64 cap) req
            newPtr <-
                if ptr == nullPtr
                    then mallocBytes newCap
                    else reallocBytes ptr newCap
            unsafeWriteArray (vsChainPtr session) h newPtr
            unsafeWriteArray (vsChainCap session) h newCap
            return (newPtr, len)
    where
        growCap !c !r
            | c >= r = c
            | otherwise = growCap (c `shiftL` 1) r

-- | Ensure the reusable scratch byte buffer has at least @needed@ bytes.
{-# INLINE ensureScratchPtr #-}
ensureScratchPtr :: VCDATASession -> Int -> IO (Ptr Word8)
ensureScratchPtr session !needed = do
    cap <- readIORef (vsTmpCapRef session)
    ptr <- readIORef (vsTmpPtrRef session)
    if needed <= cap
        then return ptr
        else do
            let !newCap = max (cap `shiftL` 1) needed
            newPtr <- reallocBytes ptr newCap
            writeIORef (vsTmpPtrRef session) newPtr
            writeIORef (vsTmpCapRef session) newCap
            return newPtr

-- | Advance and return the relative time delta for handle @h@.
{-# INLINE takeTimeDelta #-}
takeTimeDelta :: VCDATASession -> Int -> IO Word32
takeTimeDelta session !h = do
    curT <- readIORef (vsTimeIndex session)
    prevT <- unsafeReadArray (vsChainPrevT session) h
    unsafeWriteArray (vsChainPrevT session) h curT
    return $! if curT >= prevT then curT - prevT else 0

-- | Record approximate queued bytes to trigger chunk flushes near 4MB.
{-# INLINE addApproxBytes #-}
addApproxBytes :: VCDATASession -> Int -> IO ()
addApproxBytes session !n = do
    approx <- readIORef (vsApproxBytes session)
    writeIORef (vsApproxBytes session) (approx + n)

-- | Initializes a new VCDATA tracking session.
newVCDATASession
    :: Handle
    -- ^ Open output FST file handle
    -> Word64
    -- ^ Highest signal handle
    -> Int
    -- ^ Total byte size of curval memory
    -> BS.ByteString
    -- ^ Initial curval bytes
    -> IO VCDATASession
newVCDATASession h maxH maxV initVals = do
    curValPtr <- mallocBytes valBytes
    nextCurValPtr <- mallocBytes valBytes
    writeBsToPtr curValPtr initVals
    copyBytesPtr nextCurValPtr curValPtr (BS.length initVals)
    prevPrinted <- newArray (0, hiH) 0
    chainPtr <- newArray (0, hiH) nullPtr
    chainLen <- newArray (0, hiH) 0
    chainCap <- newArray (0, hiH) 0
    chainPrevT <- newArray (0, hiH) 0
    tmpPtr <- mallocBytes 4096
    tmpPtrRef <- newIORef tmpPtr
    tmpCapRef <- newIORef 4096
    curTimeRef <- newIORef 0
    secStartRef <- newIORef 0
    timeIdxRef <- newIORef 0
    timeCntRef <- newIORef 0
    lastTimeRef <- newIORef 0
    timeChgRef <- newIORef []
    approxRef <- newIORef 0
    secCountRef <- newIORef 0
    return
        VCDATASession
            { vsFileHandle = h
            , vsMaxHandle = maxH
            , vsMaxValPos = maxV
            , vsCurValPtr = curValPtr
            , vsNextCurValPtr = nextCurValPtr
            , vsPrevPrinted = prevPrinted
            , vsChainPtr = chainPtr
            , vsChainLen = chainLen
            , vsChainCap = chainCap
            , vsChainPrevT = chainPrevT
            , vsTmpPtrRef = tmpPtrRef
            , vsTmpCapRef = tmpCapRef
            , vsCurTime = curTimeRef
            , vsSecStartTime = secStartRef
            , vsTimeIndex = timeIdxRef
            , vsTimeCount = timeCntRef
            , vsLastTime = lastTimeRef
            , vsTimeChanges = timeChgRef
            , vsApproxBytes = approxRef
            , vsSectionCount = secCountRef
            }
    where
        !hiH = max 1 (fromIntegral maxH) :: Int
        !valBytes = max 1 maxV

-- | Advances simulation time in the active VCDATA block in O(1) time.
emitTimeStep :: VCDATASession -> Word64 -> IO ()
emitTimeStep session !tim = do
    tCnt <- readIORef (vsTimeCount session)
    lastT <- readIORef (vsLastTime session)
    when (tim > lastT || tCnt == 0) $ do
        approx <- readIORef (vsApproxBytes session)
        when (approx >= fstBreakSize && tCnt > 0) $
            flushVCDATAChunk session
        tCntNow <- readIORef (vsTimeCount session)
        let !delta = if tCntNow == 0 && tim == 0 then 0 else tim - lastT
            !firstDelta = if tCnt == 0 then tim else delta
        writeIORef (vsLastTime session) tim
        writeIORef (vsCurTime session) tim
        writeIORef (vsTimeIndex session) tCntNow
        writeIORef (vsTimeCount session) (tCntNow + 1)
        modifyIORef' (vsTimeChanges session) (firstDelta :)

-- | Encode a 1-bit FST change code from relative time delta and ASCII byte.
{-# INLINE encodeBitChangeCode #-}
encodeBitChangeCode :: Word32 -> Word8 -> Word32
encodeBitChangeCode !tDelta !c = case c of
    48 -> tDelta `shiftL` 2 -- '0'
    49 -> (tDelta `shiftL` 2) .|. 2 -- '1'
    120 -> 1 .|. (tDelta `shiftL` 4) -- 'x'
    88 -> 1 .|. (tDelta `shiftL` 4) -- 'X'
    122 -> 3 .|. (tDelta `shiftL` 4) -- 'z'
    90 -> 3 .|. (tDelta `shiftL` 4) -- 'Z'
    104 -> 5 .|. (tDelta `shiftL` 4) -- 'h'
    72 -> 5 .|. (tDelta `shiftL` 4) -- 'H'
    117 -> 7 .|. (tDelta `shiftL` 4) -- 'u'
    85 -> 7 .|. (tDelta `shiftL` 4) -- 'U'
    119 -> 9 .|. (tDelta `shiftL` 4) -- 'w'
    87 -> 9 .|. (tDelta `shiftL` 4) -- 'W'
    108 -> 11 .|. (tDelta `shiftL` 4) -- 'l'
    76 -> 11 .|. (tDelta `shiftL` 4) -- 'L'
    _ -> 13 .|. (tDelta `shiftL` 4) -- '-' or other

-- | Emit a 1-bit signal change only if it differs from the last emitted value.
{-# INLINE emitIfChangedBit #-}
emitIfChangedBit :: VCDATASession -> VarHandle -> Int -> Word8 -> IO ()
emitIfChangedBit session !hWord !valOff !b = do
    printed <- unsafeReadArray (vsPrevPrinted session) h
    cur <- peekByteOff (vsNextCurValPtr session) valOff :: IO Word8
    when (printed == 0 || cur /= b) $ do
        unsafeWriteArray (vsPrevPrinted session) h 1
        pokeByteOff (vsNextCurValPtr session) valOff b
        !tDelta <- takeTimeDelta session h
        (!ptr, !len) <- ensureChainSpace session h 5
        !len' <- writeVarint32Ptr ptr len (encodeBitChangeCode tDelta b)
        unsafeWriteArray (vsChainLen session) h len'
        addApproxBytes session 2
    where
        !h = fromIntegral hWord :: Int

-- | Emit a multi-bit vector change from @valPtr@ (holding @vecLen@ ASCII bytes)
-- only if it differs from the cached @nextCurVal@ slice at @valOff@.
{-# INLINE emitIfChangedVecPtr #-}
emitIfChangedVecPtr :: VCDATASession -> VarHandle -> Int -> Int -> Ptr Word8 -> IO ()
emitIfChangedVecPtr session !hWord !valOff !vecLen !valPtr = do
    printed <- unsafeReadArray (vsPrevPrinted session) h
    same <- if printed == 0 then return False else bytesEqualPtr valPtr nextPtr vecLen
    when (not same) $ do
        unsafeWriteArray (vsPrevPrinted session) h 1
        copyBytesPtr nextPtr valPtr vecLen
        !tDelta <- takeTimeDelta session h
        isBin <- allBinaryPtr valPtr vecLen
        if isBin
            then do
                let !byteCount = (vecLen + 7) `shiftR` 3
                (!ptr, !len) <- ensureChainSpace session h (5 + byteCount)
                !len1 <- writeVarint32Ptr ptr len (tDelta `shiftL` 1)
                !len2 <- packBitsPtrToPtr ptr len1 valPtr vecLen
                unsafeWriteArray (vsChainLen session) h len2
                addApproxBytes session (byteCount + 2)
            else do
                (!ptr, !len) <- ensureChainSpace session h (5 + vecLen)
                !len1 <- writeVarint32Ptr ptr len ((tDelta `shiftL` 1) .|. 1)
                copyBytesPtr (ptr `plusPtr` len1) valPtr vecLen
                unsafeWriteArray (vsChainLen session) h (len1 + vecLen)
                addApproxBytes session (vecLen + 4)
    where
        !h = fromIntegral hWord :: Int
        !nextPtr = vsNextCurValPtr session `plusPtr` valOff

-- | Emit a floating-point change only if its IEEE-754 representation changed.
{-# INLINE emitIfChangedReal #-}
emitIfChangedReal :: VCDATASession -> VarHandle -> Int -> Double -> IO ()
emitIfChangedReal session !hWord !valOff !r = do
    printed <- unsafeReadArray (vsPrevPrinted session) h
    same <- if printed == 0 then return False else doubleEqualBEPtr nextPtr r
    when (not same) $ do
        unsafeWriteArray (vsPrevPrinted session) h 1
        writeDoubleBEPtr nextPtr 0 r
        !tDelta <- takeTimeDelta session h
        (!ptr, !len) <- ensureChainSpace session h 13
        !len1 <- writeVarint32Ptr ptr len ((tDelta `shiftL` 1) .|. 1)
        writeDoubleBEPtr ptr len1 r
        unsafeWriteArray (vsChainLen session) h (len1 + 8)
        addApproxBytes session 12
    where
        !h = fromIntegral hWord :: Int
        !nextPtr = vsNextCurValPtr session `plusPtr` valOff

-- | Flushes the current accumulated value changes to disk as an
-- 'FST_BL_VCDATA' block.
flushVCDATAChunk :: VCDATASession -> IO ()
flushVCDATAChunk session = do
    secStartT <- readIORef (vsSecStartTime session)
    curT <- readIORef (vsCurTime session)
    timeChgs <- readIORef (vsTimeChanges session)
    curValBs <-
        if maxV > 0
            then BS.packCStringLen (castPtr (vsCurValPtr session), maxV)
            else return BS.empty

    hFlush h
    sectionStart <- hTellCompat h

    let secHdrBuilder =
            BSB.word8 blSkip
                <> putWord64BE 0
                <> putWord64BE secStartT
                <> putWord64BE curT
                <> putWord64BE 0
                <> putVarint64 (fromIntegral maxV)
                <> putVarint64 (fromIntegral maxV)
                <> putVarint64 maxH
                <> BSB.byteString curValBs

    BSL.hPut h (BSB.toLazyByteString secHdrBuilder)
    BSL.hPut h (BSB.toLazyByteString (putVarint64 maxH))
    hFlush h
    vcStartPos <- hTellCompat h
    BSL.hPut h (BSB.toLazyByteString (BSB.word8 70))

    handleOffsets <- newArray (0, max 1 maxHInt) (-1 :: Int64)
    totalUncMemReq <- emitChains vcStartPos handleOffsets 1 0

    indxPos <- hTellCompat h
    indexBuilder <- buildIndex handleOffsets 1 0 0 mempty
    BSL.hPut h (BSB.toLazyByteString indexBuilder)
    endIndxPos <- hTellCompat h
    let !chainClen = fromIntegral (endIndxPos - indxPos) :: Word64
    BSL.hPut h (BSB.toLazyByteString (putWord64BE chainClen))

    let timeDeltaList = reverse timeChgs
        timeBs = BSL.toStrict (BSB.toLazyByteString (mconcat (map putVarint64 timeDeltaList)))
        !tlen = fromIntegral (BS.length timeBs) :: Word64
        !tcnt = fromIntegral (length timeDeltaList) :: Word64

    BSL.hPut h (BSB.toLazyByteString (BSB.byteString timeBs))
    BSL.hPut h (BSB.toLazyByteString (putWord64BE tlen))
    BSL.hPut h (BSB.toLazyByteString (putWord64BE tlen))
    BSL.hPut h (BSB.toLazyByteString (putWord64BE tcnt))

    hFlush h
    endPos <- hTellCompat h
    let !sectionLen = fromIntegral (endPos - (sectionStart + 1)) :: Word64
        fixupBuilder =
            putWord64BE sectionLen
                <> putWord64BE secStartT
                <> putWord64BE curT
                <> putWord64BE totalUncMemReq

    hSeekCompat h AbsoluteSeek (sectionStart + 1)
    BSL.hPut h (BSB.toLazyByteString fixupBuilder)
    hSeekCompat h AbsoluteSeek sectionStart
    BSL.hPut h (BSB.toLazyByteString (BSB.word8 blVcData))
    hSeekCompat h AbsoluteSeek endPos
    hFlush h

    when (maxV > 0) $
        copyBytesPtr (vsCurValPtr session) (vsNextCurValPtr session) maxV
    writeIORef (vsSecStartTime session) curT
    writeIORef (vsTimeIndex session) 0
    writeIORef (vsTimeCount session) 0
    writeIORef (vsTimeChanges session) []
    writeIORef (vsApproxBytes session) 0
    secCnt <- readIORef (vsSectionCount session)
    writeIORef (vsSectionCount session) (secCnt + 1)
    where
        h = vsFileHandle session
        !maxV = vsMaxValPos session
        !maxH = vsMaxHandle session
        !maxHInt = fromIntegral maxH :: Int

        emitChains :: Integer -> IOUArray Int Int64 -> Int -> Word64 -> IO Word64
        emitChains !vcStartPos handleOffsets !hIdx !uncMemReq
            | hIdx > maxHInt = return uncMemReq
            | otherwise = do
                uclen <- unsafeReadArray (vsChainLen session) hIdx
                unsafeWriteArray (vsChainPrevT session) hIdx 0
                if uclen <= 0
                    then emitChains vcStartPos handleOffsets (hIdx + 1) uncMemReq
                    else do
                        curPos <- hTellCompat h
                        let !relOffs = fromIntegral (curPos - vcStartPos) :: Int64
                        ptr <- unsafeReadArray (vsChainPtr session) hIdx
                        payloadBs <- BS.packCStringLen (castPtr ptr, uclen)
                        let !compBs = if uclen > 32 then compressFastLZ1 payloadBs else payloadBs
                            useComp = uclen > 32 && BS.length compBs < uclen
                            encoded =
                                if useComp
                                    then putVarint64 (fromIntegral uclen) <> BSB.byteString compBs
                                    else putVarint64 0 <> BSB.byteString payloadBs
                        BSL.hPut h (BSB.toLazyByteString encoded)
                        unsafeWriteArray handleOffsets hIdx relOffs
                        unsafeWriteArray (vsChainLen session) hIdx 0
                        emitChains
                            vcStartPos
                            handleOffsets
                            (hIdx + 1)
                            (uncMemReq + fromIntegral uclen)

        returnEmptyOrZero !zc
            | zc > 0 = putVarint64 (fromIntegral (zc `shiftL` 1))
            | otherwise = mempty

        buildIndex :: IOUArray Int Int64 -> Int -> Int64 -> Int -> BSB.Builder -> IO BSB.Builder
        buildIndex handleOffsets !hIdx !prevPos !zeroCnt !acc
            | hIdx > maxHInt = return (acc <> returnEmptyOrZero zeroCnt)
            | otherwise = do
                offs <- unsafeReadArray handleOffsets hIdx
                if offs >= 0
                    then do
                        let !zBuilder = returnEmptyOrZero zeroCnt
                            !delta = offs - prevPos
                            !deltaB = putVarint64 (fromIntegral ((delta `shiftL` 1) .|. 1))
                        buildIndex handleOffsets (hIdx + 1) offs 0 (acc <> zBuilder <> deltaB)
                    else buildIndex handleOffsets (hIdx + 1) prevPos (zeroCnt + 1) acc

-- | Flushes the final VCDATA chunk if any changes or times were emitted,
-- then frees native buffers held by the session.
finalizeVCDATA :: VCDATASession -> IO (Word64, Word64, Word64)
finalizeVCDATA session = do
    tCnt <- readIORef (vsTimeCount session)
    approx <- readIORef (vsApproxBytes session)
    secCnt <- readIORef (vsSectionCount session)

    when (tCnt > 0 || approx > 0 || secCnt == 0) $
        flushVCDATAChunk session

    endT <- readIORef (vsCurTime session)
    finalSecCnt <- readIORef (vsSectionCount session)

    free (vsCurValPtr session)
    free (vsNextCurValPtr session)
    readIORef (vsTmpPtrRef session) >>= free
    let !maxHInt = fromIntegral (vsMaxHandle session) :: Int
    forM_ [1 .. maxHInt] $ \hIdx -> do
        ptr <- unsafeReadArray (vsChainPtr session) hIdx
        when (ptr /= nullPtr) $ do
            free ptr
            unsafeWriteArray (vsChainPtr session) hIdx nullPtr

    return (0, endT, finalSecCnt)
