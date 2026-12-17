{-# LANGUAGE FlexibleContexts #-}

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
import Data.Array (Array, (!))
import Data.Array.IO (MArray, readArray, writeArray)
import Data.Bits (testBit, unsafeShiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, poke)
import qualified System.IO as SIO
import System.IO.Unsafe (unsafePerformIO)

-- | Run an action when a handle supports seeking; otherwise return a fallback.
whenSeekable :: SIO.Handle -> a -> IO a -> IO a
whenSeekable h fallback act = do
    seekable <- SIO.hIsSeekable h
    go seekable
    where
        go True = act
        go False = return fallback

-- | Query handle position when seekable (MicroHs text 'openFile' handles are not).
hTellCompat :: SIO.Handle -> IO Integer
hTellCompat h = whenSeekable h 0 (SIO.hTell h)

-- | Seek a handle when seekable; no-op on non-seekable handles (e.g. stdio).
hSeekCompat :: SIO.Handle -> SIO.SeekMode -> Integer -> IO ()
hSeekCompat h mode off = whenSeekable h () (SIO.hSeek h mode off)

-- | Open a file handle via 'SIO.openBinaryFile' so MicroHs returns a seekable handle.
openTextFileCompat :: FilePath -> SIO.IOMode -> IO SIO.Handle
openTextFileCompat = SIO.openBinaryFile

-- | Standard zipWith fallback for MicroHs.
zipWithByteString :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
zipWithByteString f b1 b2 = BS.pack (BS.zipWith f b1 b2)

-- | Standard map fallback for MicroHs.
mapByteString :: (Word8 -> Word8) -> BS.ByteString -> BS.ByteString
mapByteString f b = BS.map f b

andLogicVecByteString
    :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
andLogicVecByteString f = zipWithByteString f

orLogicVecByteString :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
orLogicVecByteString f = zipWithByteString f

xorLogicVecByteString
    :: (Word8 -> Word8 -> Word8) -> BS.ByteString -> BS.ByteString -> BS.ByteString
xorLogicVecByteString f = zipWithByteString f

notLogicVecByteString :: (Word8 -> Word8) -> BS.ByteString -> BS.ByteString
notLogicVecByteString f = mapByteString f

andBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
andBitVecByteString b1 b2 = BS.pack (BS.zipWith (\x y -> if x == 1 && y == 1 then 1 else 0) b1 b2)

orBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
orBitVecByteString b1 b2 = BS.pack (BS.zipWith (\x y -> if x == 1 || y == 1 then 1 else 0) b1 b2)

xorBitVecByteString :: BS.ByteString -> BS.ByteString -> BS.ByteString
xorBitVecByteString b1 b2 = BS.pack (BS.zipWith (\x y -> if x /= y then 1 else 0) b1 b2)

notBitVecByteString :: BS.ByteString -> BS.ByteString
notBitVecByteString = BS.map (\x -> if x == 1 then 0 else 1)

-- | Standard Word64 to logic vector for MicroHs.
word64ToLogicVec :: Int -> Word64 -> BS.ByteString
word64ToLogicVec len wVal =
    BS.pack [if testBit wVal (len - 1 - i) then 3 else 2 | i <- [0 .. len - 1]]

-- | Standard Word64 to bit vector for MicroHs.
word64ToBitVec :: Int -> Word64 -> BS.ByteString
word64ToBitVec len wVal =
    BS.pack [if testBit wVal (len - 1 - i) then 1 else 0 | i <- [0 .. len - 1]]

-- | Standard logic vector to Word64 for MicroHs.
logicVecToWord64 :: BS.ByteString -> Word64
logicVecToWord64 bs =
    BS.foldl'
        (\acc w -> (acc `unsafeShiftL` 1) .|. (if w == 3 || w == 7 then 1 else 0))
        0
        (BS.take 64 bs)

-- | Standard bit vector to Word64 for MicroHs.
bitVecToWord64 :: BS.ByteString -> Word64
bitVecToWord64 bs =
    BS.foldl' (\acc w -> (acc `unsafeShiftL` 1) .|. (if w /= 0 then 1 else 0)) 0 (BS.take 64 bs)

-- | Fallback single-byte update in ByteString for MicroHs
setByteString :: Int -> Word8 -> Word8 -> BS.ByteString -> BS.ByteString
setByteString targetIdx val pad bs
    | targetIdx >= 0 && targetIdx < BS.length bs && BS.index bs targetIdx == val = bs
    | otherwise =
        let curLen = BS.length bs
            extendedBs =
                if targetIdx >= curLen
                    then BS.concat [bs, BS.replicate (targetIdx + 1 - curLen) pad]
                    else bs
            (before, after) = BS.splitAt targetIdx extendedBs
         in BS.concat [before, BS.singleton val, BS.drop 1 after]

-- | Fallback splice of ByteString for MicroHs
spliceByteString :: Int -> Int -> Bool -> Word8 -> BS.ByteString -> BS.ByteString -> BS.ByteString
spliceByteString low len isRev pad bs src
    | not isRev
        && len > 0
        && low + len <= BS.length bs
        && BS.length src >= len
        && BS.take len (BS.drop low bs) == BS.take len src =
        bs
    | len == 0 = bs
    | otherwise =
        let curLen = BS.length bs
            extendedBs =
                if curLen < low + len
                    then BS.concat [bs, BS.replicate (low + len - curLen) pad]
                    else bs
            (before, after) = BS.splitAt low extendedBs
            normSrc = if isRev then BS.reverse src else src
            fit =
                BS.take
                    len
                    (BS.concat [normSrc, BS.replicate (max 0 (len - BS.length normSrc)) pad])
         in BS.concat [before, fit, BS.drop len after]

-- | Fallback for MicroHs
{-# INLINE unsafeReadArray #-}
unsafeReadArray :: MArray a e m => a Int e -> Int -> m e
unsafeReadArray = readArray

{-# INLINE unsafeWriteArray #-}
unsafeWriteArray :: MArray a e m => a Int e -> Int -> e -> m ()
unsafeWriteArray = writeArray

-- | Immutable array lookup fallback for MicroHs.
{-# INLINE unsafeAtArray #-}
unsafeAtArray :: Array Int e -> Int -> e
unsafeAtArray = (!)

-- | Allocate and fill a strict 'BS.ByteString' via a temporary byte buffer.
createByteStringCompat :: Int -> (Ptr Word8 -> IO ()) -> IO BS.ByteString
createByteStringCompat len fill =
    allocaBytes len $ \ptr -> do
        fill ptr
        BS.packCStringLen (castPtr ptr, len)

-- | Reinterpret an IEEE-754 'Double' bit pattern as a 'Word64'.
castDoubleToWord64Compat :: Double -> Word64
castDoubleToWord64Compat d =
    unsafePerformIO $
        allocaBytes 8 $ \ptr -> do
            poke (castPtr ptr :: Ptr Double) d
            peek (castPtr ptr :: Ptr Word64)

-- | Encode 'T.Text' as UTF-8 into a 'BSB.Builder' for MicroHs.
{-# INLINE encodeUtf8BuilderCompat #-}
encodeUtf8BuilderCompat :: T.Text -> BSB.Builder
encodeUtf8BuilderCompat = BSB.byteString . TE.encodeUtf8

-- | Conservative pointer-equality fallback for MicroHs.
{-# INLINE fastPtrEq #-}
fastPtrEq :: a -> a -> Bool
fastPtrEq _ _ = False
