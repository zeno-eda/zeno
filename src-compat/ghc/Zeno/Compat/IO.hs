{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}

module Zeno.Compat.IO
    ( hTellCompat
    , hSeekCompat
    , openTextFileCompat
    , zipWithByteString
    , mapByteString
    , andLogicVecByteString
    , orLogicVecByteString
    , xorLogicVecByteString
    , notLogicVecByteString
    , andBitVecByteString
    , orBitVecByteString
    , xorBitVecByteString
    , notBitVecByteString
    , word64ToLogicVec
    , word64ToBitVec
    , logicVecToWord64
    , bitVecToWord64
    , setByteString
    , spliceByteString
    , unsafeReadArray
    , unsafeWriteArray
    , unsafeAtArray
    , createByteStringCompat
    , castDoubleToWord64Compat
    , encodeUtf8BuilderCompat
    , fastPtrEq
    )
where

import Control.Monad (when)
import Data.Array (Array)
import Data.Array.Base (MArray, unsafeAt, unsafeRead, unsafeWrite)
import Data.Bits (unsafeShiftL, unsafeShiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Internal as BSI
import Data.Ix (Ix)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Float (castDoubleToWord64)
import qualified System.IO as SIO
import System.IO.Unsafe (unsafeDupablePerformIO)

hTellCompat :: SIO.Handle -> IO Integer
hTellCompat = SIO.hTell

hSeekCompat :: SIO.Handle -> SIO.SeekMode -> Integer -> IO ()
hSeekCompat handle mode offset = SIO.hSeek handle mode offset

-- | Open a text handle using GHC's standard 'SIO.openFile'.
openTextFileCompat :: FilePath -> SIO.IOMode -> IO SIO.Handle
openTextFileCompat = SIO.openFile

-- | Zero-allocation zipWith on ByteStrings avoiding intermediate [Word8] cons cells.
{-# INLINE zipWithByteString #-}
zipWithByteString :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
zipWithByteString f (BSI.PS fp1 o1 l1) (BSI.PS fp2 o2 l2) =
    let !len = min l1 l2
     in BSI.unsafeCreate len $ \destPtr ->
            withForeignPtr fp1 $ \p1 ->
                withForeignPtr fp2 $ \p2 ->
                    let loop !i
                            | i >= len = return ()
                            | otherwise = do
                                w1 <- peekByteOff (p1 `plusPtr` o1) i
                                w2 <- peekByteOff (p2 `plusPtr` o2) i
                                pokeByteOff destPtr i (f w1 w2)
                                loop (i + 1)
                     in loop 0

-- | Zero-allocation map on ByteStrings avoiding heap churn.
{-# INLINE mapByteString #-}
mapByteString :: (Word8 -> Word8) -> BS.ByteString -> BS.ByteString
mapByteString f (BSI.PS fp o l) =
    BSI.unsafeCreate l $ \destPtr ->
        withForeignPtr fp $ \p ->
            let loop !i
                    | i >= l = return ()
                    | otherwise = do
                        w <- peekByteOff (p `plusPtr` o) i
                        pokeByteOff destPtr i (f w)
                        loop (i + 1)
             in loop 0

-- | 64-bit word-parallel 2-state AND for std_logic vectors with 9-state byte fallback.
{-# INLINE andLogicVecByteString #-}
andLogicVecByteString
    :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
andLogicVecByteString fallback b1@(BSI.PS fp1 o1 l1) b2@(BSI.PS fp2 o2 l2)
    | fp1 == fp2 && o1 == o2 && l1 == l2 = b1
    | otherwise =
        let !len = min l1 l2
            !len8 = len .&. (-8)
            !maskFE = 0xFEFEFEFEFEFEFEFE :: Word64
            !val02 = 0x0202020202020202 :: Word64
            !mask01 = 0x0101010101010101 :: Word64
         in BSI.unsafeCreate len $ \destPtr ->
                withForeignPtr fp1 $ \p1 ->
                    withForeignPtr fp2 $ \p2 -> do
                        let src1 = p1 `plusPtr` o1
                            src2 = p2 `plusPtr` o2
                            loop8 !i
                                | i >= len8 = loopTail i
                                | otherwise = do
                                    w1 <- peekByteOff src1 i :: IO Word64
                                    w2 <- peekByteOff src2 i :: IO Word64
                                    if (w1 .&. maskFE) == val02 && (w2 .&. maskFE) == val02
                                        then do
                                            let !res = val02 .|. (w1 .&. w2 .&. mask01)
                                            pokeByteOff destPtr i res
                                            loop8 (i + 8)
                                        else do
                                            loopByte i (i + 8)
                                            loop8 (i + 8)
                            loopByte !j !end
                                | j >= end = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 j :: IO Word8
                                    b2 <- peekByteOff src2 j :: IO Word8
                                    pokeByteOff destPtr j (fallback b1 b2)
                                    loopByte (j + 1) end
                            loopTail !i
                                | i >= len = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 i :: IO Word8
                                    b2 <- peekByteOff src2 i :: IO Word8
                                    pokeByteOff destPtr i (fallback b1 b2)
                                    loopTail (i + 1)
                        loop8 0

-- | 64-bit word-parallel 2-state OR for std_logic vectors with 9-state byte fallback.
{-# INLINE orLogicVecByteString #-}
orLogicVecByteString :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
orLogicVecByteString fallback b1@(BSI.PS fp1 o1 l1) b2@(BSI.PS fp2 o2 l2)
    | fp1 == fp2 && o1 == o2 && l1 == l2 = b1
    | otherwise =
        let !len = min l1 l2
            !len8 = len .&. (-8)
            !maskFE = 0xFEFEFEFEFEFEFEFE :: Word64
            !val02 = 0x0202020202020202 :: Word64
            !mask01 = 0x0101010101010101 :: Word64
         in BSI.unsafeCreate len $ \destPtr ->
                withForeignPtr fp1 $ \p1 ->
                    withForeignPtr fp2 $ \p2 -> do
                        let src1 = p1 `plusPtr` o1
                            src2 = p2 `plusPtr` o2
                            loop8 !i
                                | i >= len8 = loopTail i
                                | otherwise = do
                                    w1 <- peekByteOff src1 i :: IO Word64
                                    w2 <- peekByteOff src2 i :: IO Word64
                                    if (w1 .&. maskFE) == val02 && (w2 .&. maskFE) == val02
                                        then do
                                            let !res = val02 .|. ((w1 .|. w2) .&. mask01)
                                            pokeByteOff destPtr i res
                                            loop8 (i + 8)
                                        else do
                                            loopByte i (i + 8)
                                            loop8 (i + 8)
                            loopByte !j !end
                                | j >= end = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 j :: IO Word8
                                    b2 <- peekByteOff src2 j :: IO Word8
                                    pokeByteOff destPtr j (fallback b1 b2)
                                    loopByte (j + 1) end
                            loopTail !i
                                | i >= len = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 i :: IO Word8
                                    b2 <- peekByteOff src2 i :: IO Word8
                                    pokeByteOff destPtr i (fallback b1 b2)
                                    loopTail (i + 1)
                        loop8 0

-- | 64-bit word-parallel 2-state XOR for std_logic vectors with 9-state byte fallback.
{-# INLINE xorLogicVecByteString #-}
xorLogicVecByteString
    :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
xorLogicVecByteString fallback (BSI.PS fp1 o1 l1) (BSI.PS fp2 o2 l2) =
    let !len = min l1 l2
        !len8 = len .&. (-8)
        !maskFE = 0xFEFEFEFEFEFEFEFE :: Word64
        !val02 = 0x0202020202020202 :: Word64
        !mask01 = 0x0101010101010101 :: Word64
     in BSI.unsafeCreate len $ \destPtr ->
            withForeignPtr fp1 $ \p1 ->
                withForeignPtr fp2 $ \p2 -> do
                    let src1 = p1 `plusPtr` o1
                        src2 = p2 `plusPtr` o2
                        loop8 !i
                            | i >= len8 = loopTail i
                            | otherwise = do
                                w1 <- peekByteOff src1 i :: IO Word64
                                w2 <- peekByteOff src2 i :: IO Word64
                                if (w1 .&. maskFE) == val02 && (w2 .&. maskFE) == val02
                                    then do
                                        let !res = val02 .|. ((w1 `xor` w2) .&. mask01)
                                        pokeByteOff destPtr i res
                                        loop8 (i + 8)
                                    else do
                                        loopByte i (i + 8)
                                        loop8 (i + 8)
                        loopByte !j !end
                            | j >= end = return ()
                            | otherwise = do
                                b1 <- peekByteOff src1 j :: IO Word8
                                b2 <- peekByteOff src2 j :: IO Word8
                                pokeByteOff destPtr j (fallback b1 b2)
                                loopByte (j + 1) end
                        loopTail !i
                            | i >= len = return ()
                            | otherwise = do
                                b1 <- peekByteOff src1 i :: IO Word8
                                b2 <- peekByteOff src2 i :: IO Word8
                                pokeByteOff destPtr i (fallback b1 b2)
                                loopTail (i + 1)
                    loop8 0

-- | 64-bit word-parallel 2-state NOT for std_logic vectors with 9-state byte fallback.
{-# INLINE notLogicVecByteString #-}
notLogicVecByteString :: (Word8 -> Word8) -> BS.ByteString -> BS.ByteString
notLogicVecByteString fallback (BSI.PS fp o len) =
    let !len8 = len .&. (-8)
        !maskFE = 0xFEFEFEFEFEFEFEFE :: Word64
        !val02 = 0x0202020202020202 :: Word64
        !mask01 = 0x0101010101010101 :: Word64
     in BSI.unsafeCreate len $ \destPtr ->
            withForeignPtr fp $ \p -> do
                let src = p `plusPtr` o
                    loop8 !i
                        | i >= len8 = loopTail i
                        | otherwise = do
                            w <- peekByteOff src i :: IO Word64
                            if (w .&. maskFE) == val02
                                then do
                                    let !res = val02 .|. ((w `xor` mask01) .&. mask01)
                                    pokeByteOff destPtr i res
                                    loop8 (i + 8)
                                else do
                                    loopByte i (i + 8)
                                    loop8 (i + 8)
                    loopByte !j !end
                        | j >= end = return ()
                        | otherwise = do
                            b <- peekByteOff src j :: IO Word8
                            pokeByteOff destPtr j (fallback b)
                            loopByte (j + 1) end
                    loopTail !i
                        | i >= len = return ()
                        | otherwise = do
                            b <- peekByteOff src i :: IO Word8
                            pokeByteOff destPtr i (fallback b)
                            loopTail (i + 1)
                loop8 0

-- | 64-bit word-parallel AND for bit vectors.
{-# INLINE andBitVecByteString #-}
andBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
andBitVecByteString b1@(BSI.PS fp1 o1 l1) b2@(BSI.PS fp2 o2 l2)
    | fp1 == fp2 && o1 == o2 && l1 == l2 = b1
    | otherwise =
        let !len = min l1 l2
            !len8 = len .&. (-8)
         in BSI.unsafeCreate len $ \destPtr ->
                withForeignPtr fp1 $ \p1 ->
                    withForeignPtr fp2 $ \p2 -> do
                        let src1 = p1 `plusPtr` o1
                            src2 = p2 `plusPtr` o2
                            loop8 !i
                                | i >= len8 = loopTail i
                                | otherwise = do
                                    w1 <- peekByteOff src1 i :: IO Word64
                                    w2 <- peekByteOff src2 i :: IO Word64
                                    pokeByteOff destPtr i (w1 .&. w2)
                                    loop8 (i + 8)
                            loopTail !i
                                | i >= len = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 i :: IO Word8
                                    b2 <- peekByteOff src2 i :: IO Word8
                                    pokeByteOff destPtr i (b1 .&. b2)
                                    loopTail (i + 1)
                        loop8 0

-- | 64-bit word-parallel OR for bit vectors.
{-# INLINE orBitVecByteString #-}
orBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
orBitVecByteString b1@(BSI.PS fp1 o1 l1) b2@(BSI.PS fp2 o2 l2)
    | fp1 == fp2 && o1 == o2 && l1 == l2 = b1
    | otherwise =
        let !len = min l1 l2
            !len8 = len .&. (-8)
         in BSI.unsafeCreate len $ \destPtr ->
                withForeignPtr fp1 $ \p1 ->
                    withForeignPtr fp2 $ \p2 -> do
                        let src1 = p1 `plusPtr` o1
                            src2 = p2 `plusPtr` o2
                            loop8 !i
                                | i >= len8 = loopTail i
                                | otherwise = do
                                    w1 <- peekByteOff src1 i :: IO Word64
                                    w2 <- peekByteOff src2 i :: IO Word64
                                    pokeByteOff destPtr i (w1 .|. w2)
                                    loop8 (i + 8)
                            loopTail !i
                                | i >= len = return ()
                                | otherwise = do
                                    b1 <- peekByteOff src1 i :: IO Word8
                                    b2 <- peekByteOff src2 i :: IO Word8
                                    pokeByteOff destPtr i (b1 .|. b2)
                                    loopTail (i + 1)
                        loop8 0

-- | 64-bit word-parallel XOR for bit vectors.
{-# INLINE xorBitVecByteString #-}
xorBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
xorBitVecByteString (BSI.PS fp1 o1 l1) (BSI.PS fp2 o2 l2) =
    let !len = min l1 l2
        !len8 = len .&. (-8)
     in BSI.unsafeCreate len $ \destPtr ->
            withForeignPtr fp1 $ \p1 ->
                withForeignPtr fp2 $ \p2 -> do
                    let src1 = p1 `plusPtr` o1
                        src2 = p2 `plusPtr` o2
                        loop8 !i
                            | i >= len8 = loopTail i
                            | otherwise = do
                                w1 <- peekByteOff src1 i :: IO Word64
                                w2 <- peekByteOff src2 i :: IO Word64
                                pokeByteOff destPtr i (w1 `xor` w2)
                                loop8 (i + 8)
                        loopTail !i
                            | i >= len = return ()
                            | otherwise = do
                                b1 <- peekByteOff src1 i :: IO Word8
                                b2 <- peekByteOff src2 i :: IO Word8
                                pokeByteOff destPtr i (b1 `xor` b2)
                                loopTail (i + 1)
                    loop8 0

-- | 64-bit word-parallel NOT for bit vectors.
{-# INLINE notBitVecByteString #-}
notBitVecByteString :: BS.ByteString -> BS.ByteString
notBitVecByteString (BSI.PS fp o len) =
    let !len8 = len .&. (-8)
        !mask01 = 0x0101010101010101 :: Word64
     in BSI.unsafeCreate len $ \destPtr ->
            withForeignPtr fp $ \p -> do
                let src = p `plusPtr` o
                    loop8 !i
                        | i >= len8 = loopTail i
                        | otherwise = do
                            w <- peekByteOff src i :: IO Word64
                            pokeByteOff destPtr i (w `xor` mask01)
                            loop8 (i + 8)
                    loopTail !i
                        | i >= len = return ()
                        | otherwise = do
                            b <- peekByteOff src i :: IO Word8
                            pokeByteOff destPtr i (b `xor` 1)
                            loopTail (i + 1)
                loop8 0

-- | Convert a 64-bit word to a VLogicVector ByteString of specified length (MSB to LSB).
-- 0 -> 2 ('0'), 1 -> 3 ('1').
{-# INLINE word64ToLogicVec #-}
word64ToLogicVec :: Int -> Word64 -> BS.ByteString
word64ToLogicVec !len !wVal =
    BSI.unsafeCreate len $ \destPtr ->
        let loop !i
                | i >= len = return ()
                | otherwise = do
                    let !bitShift = len - 1 - i
                        !b = if ((wVal `unsafeShiftR` bitShift) .&. 1) /= 0 then 3 else 2
                    pokeByteOff destPtr i (b :: Word8)
                    loop (i + 1)
         in loop 0

-- | Convert a 64-bit word to a VBitVector ByteString of specified length (MSB to LSB).
-- 0 -> 0 ('0'), 1 -> 1 ('1').
{-# INLINE word64ToBitVec #-}
word64ToBitVec :: Int -> Word64 -> BS.ByteString
word64ToBitVec !len !wVal =
    BSI.unsafeCreate len $ \destPtr ->
        let loop !i
                | i >= len = return ()
                | otherwise = do
                    let !bitShift = len - 1 - i
                        !b = if ((wVal `unsafeShiftR` bitShift) .&. 1) /= 0 then 1 else 0
                    pokeByteOff destPtr i (b :: Word8)
                    loop (i + 1)
         in loop 0

-- | Fast extraction of Word64 from a logic vector ByteString (treating 3/7 as 1, all else as 0).
{-# INLINE logicVecToWord64 #-}
logicVecToWord64 :: BS.ByteString -> Word64
logicVecToWord64 (BSI.PS fp o l) =
    unsafeDupablePerformIO $
        withForeignPtr fp $ \p ->
            let !len = min 64 l
                loop !i !acc
                    | i >= len = return acc
                    | otherwise = do
                        w <- peekByteOff (p `plusPtr` o) i :: IO Word8
                        let !bit = if w == 3 || w == 7 then 1 else 0
                        loop (i + 1) ((acc `unsafeShiftL` 1) .|. bit)
             in loop 0 0

-- | Fast extraction of Word64 from a bit vector ByteString (treating /= 0 as 1).
{-# INLINE bitVecToWord64 #-}
bitVecToWord64 :: BS.ByteString -> Word64
bitVecToWord64 (BSI.PS fp o l) =
    unsafeDupablePerformIO $
        withForeignPtr fp $ \p ->
            let !len = min 64 l
                loop !i !acc
                    | i >= len = return acc
                    | otherwise = do
                        w <- peekByteOff (p `plusPtr` o) i :: IO Word8
                        let !bit = if w /= 0 then 1 else 0
                        loop (i + 1) ((acc `unsafeShiftL` 1) .|. bit)
             in loop 0 0

-- | Fast single-byte update in ByteString, expanding with pad if necessary
{-# INLINE setByteString #-}
setByteString :: Int -> Word8 -> Word8 -> BS.ByteString -> BS.ByteString
setByteString !targetIdx !val !pad bs@(BSI.PS fp o len)
    | targetIdx < len && targetIdx >= 0 =
        let !curVal = unsafeDupablePerformIO $
                withForeignPtr fp $ \srcPtr ->
                    peekByteOff (srcPtr `plusPtr` o) targetIdx :: IO Word8
         in if curVal == val
                then bs
                else BSI.unsafeCreate len $ \destPtr ->
                    withForeignPtr fp $ \srcPtr -> do
                        copyBytes destPtr (srcPtr `plusPtr` o) len
                        pokeByteOff destPtr targetIdx val
    | targetIdx >= len && targetIdx >= 0 =
        let !newLen = targetIdx + 1
         in BSI.unsafeCreate newLen $ \destPtr ->
                withForeignPtr fp $ \srcPtr -> do
                    copyBytes destPtr (srcPtr `plusPtr` o) len
                    fillBytes (destPtr `plusPtr` len) pad (targetIdx - len)
                    pokeByteOff destPtr targetIdx val
    | otherwise = bs

-- | Fast splice of ByteString
{-# INLINE spliceByteString #-}
spliceByteString :: Int -> Int -> Bool -> Word8 -> BS.ByteString -> BS.ByteString -> BS.ByteString
spliceByteString !low !len !isRev !pad bs@(BSI.PS fp o curLen) src =
    let !totalLen = max curLen (low + len)
        !srcLen = BS.length src
        !copyLen = min len srcLen
        (BSI.PS sfp so _) = src
        doCreate =
            BSI.unsafeCreate totalLen $ \destPtr ->
                withForeignPtr fp $ \srcPtr -> do
                    copyBytes destPtr (srcPtr `plusPtr` o) curLen
                    when (totalLen > curLen) $
                        fillBytes (destPtr `plusPtr` curLen) pad (totalLen - curLen)
                    withForeignPtr sfp $ \sp ->
                        if isRev
                            then do
                                let loop !k
                                        | k >= copyLen = return ()
                                        | otherwise = do
                                            w <-
                                                peekByteOff (sp `plusPtr` so) (srcLen - 1 - k)
                                                    :: IO Word8
                                            pokeByteOff destPtr (low + k) w
                                            loop (k + 1)
                                loop 0
                            else do
                                copyBytes (destPtr `plusPtr` low) (sp `plusPtr` so) copyLen
                    when (len > copyLen) $
                        fillBytes (destPtr `plusPtr` (low + copyLen)) pad (len - copyLen)
     in if totalLen == curLen && not isRev && copyLen == len && len > 0
            then
                let !isSame = unsafeDupablePerformIO $
                        withForeignPtr fp $ \p1 ->
                            withForeignPtr sfp $ \p2 -> do
                                let src1 = p1 `plusPtr` (o + low)
                                    src2 = p2 `plusPtr` so
                                    loopSame !i
                                        | i >= copyLen = return True
                                        | otherwise = do
                                            b1 <- peekByteOff src1 i :: IO Word8
                                            b2 <- peekByteOff src2 i :: IO Word8
                                            if b1 == b2
                                                then loopSame (i + 1)
                                                else return False
                                loopSame 0
                 in if isSame then bs else doCreate
            else
                if len == 0
                    then bs
                    else doCreate

-- | Fast zero-bounds-check unboxed/boxed array read for non-negative indices on 0-based arrays.
{-# INLINE unsafeReadArray #-}
unsafeReadArray :: (MArray a e m, Ix i) => a i e -> Int -> m e
unsafeReadArray = unsafeRead

-- | Fast zero-bounds-check unboxed/boxed array write for non-negative indices on 0-based arrays.
{-# INLINE unsafeWriteArray #-}
unsafeWriteArray :: (MArray a e m, Ix i) => a i e -> Int -> e -> m ()
unsafeWriteArray = unsafeWrite

-- | Fast zero-bounds-check immutable array lookup for 0-based arrays.
{-# INLINE unsafeAtArray #-}
unsafeAtArray :: Array Int e -> Int -> e
unsafeAtArray = unsafeAt

-- | Allocate and fill a strict 'BS.ByteString' via a raw byte pointer.
{-# INLINE createByteStringCompat #-}
createByteStringCompat :: Int -> (Ptr Word8 -> IO ()) -> IO BS.ByteString
createByteStringCompat = BSI.create

-- | Encode 'T.Text' as UTF-8 directly into a 'BSB.Builder'.
{-# INLINE encodeUtf8BuilderCompat #-}
encodeUtf8BuilderCompat :: T.Text -> BSB.Builder
encodeUtf8BuilderCompat = TE.encodeUtf8Builder

-- | Reinterpret an IEEE-754 'Double' bit pattern as a 'Word64'.
{-# INLINE castDoubleToWord64Compat #-}
castDoubleToWord64Compat :: Double -> Word64
castDoubleToWord64Compat = castDoubleToWord64

-- | Conservative pointer-equality check to short-circuit deep structural comparisons.
{-# INLINE fastPtrEq #-}
fastPtrEq :: a -> a -> Bool
fastPtrEq x y = isTrue# (reallyUnsafePtrEquality# x y)
