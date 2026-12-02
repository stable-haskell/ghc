module GHC.Fingerprint
  ( Fingerprint(..)
  , fingerprint0, fingerprintData, fingerprintString, fingerprintFingerprints
  , getFileHash
  ) where

import Foreign
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS
import Data.Word.Word64
import Numeric (showHex)
import System.IO.Unsafe (unsafeDupablePerformIO)

import Control.DeepSeq (NFData(..))
import Data.Data (Data)
import qualified Data.Bits as DBits
import Data.Bits ((.|.))
import Data.Char (ord)
import Foreign.C.Types (CSize(..))

data Fingerprint = Fingerprint {-# UNPACK #-} !Word64 {-# UNPACK #-} !Word64
  deriving ( Eq  -- ^ @since base-4.4.0.0
           , Ord -- ^ @since base-4.4.0.0
           )

-- | @since base-4.7.0.0
instance Show Fingerprint where
  show (Fingerprint w1 w2) = hex16 w1 ++ hex16 w2
    where
      -- Formats a 64 bit number as 16 digits hex.
      hex16 :: Word64 -> String
      hex16 i = let hex = showHex i ""
                 in replicate (16 - length hex) '0' ++ hex

instance NFData Fingerprint where
  rnf (Fingerprint a b) = rnf a `seq` rnf b

deriving instance Data Fingerprint

foreign import ccall "md5Array" c_md5Array :: Ptr Word8 -> Ptr Word8 -> CSize -> IO ()

fingerprint0 :: Fingerprint
fingerprint0 = Fingerprint 0 0

fingerprintByteString :: BS.ByteString -> Fingerprint
fingerprintByteString bs = unsafeDupablePerformIO $
  BS.unsafeUseAsCStringLen bs $ \(ptr, len) -> fingerprintData (castPtr ptr) len

-- Real MD5 digests via the MicroHs runtime's md5Array, decoded in the
-- fixed big-endian 128-bit format of Storable Fingerprint (bytes[0..7]
-- -> high, bytes[8..15] -> low), bit-identical to what GHC computes.
fingerprintData :: Ptr Word8 -> Int -> IO Fingerprint
fingerprintData ptr len =
  allocaBytes 16 $ \pdigest -> do
    -- Never pass a null input pointer: hash the digest buffer itself
    -- with length 0 when there is nothing to hash.
    let (pin, n) | len <= 0  = (pdigest, 0)
                 | otherwise = (ptr, len)
    c_md5Array pin pdigest (fromIntegral n)
    hi <- peekBE64 pdigest
    lo <- peekBE64 (pdigest `plusPtr` 8)
    return (Fingerprint hi lo)
  where
    peekBE64 :: Ptr Word8 -> IO Word64
    peekBE64 p = do
      b0 <- peekElemOff p 0
      b1 <- peekElemOff p 1
      b2 <- peekElemOff p 2
      b3 <- peekElemOff p 3
      b4 <- peekElemOff p 4
      b5 <- peekElemOff p 5
      b6 <- peekElemOff p 6
      b7 <- peekElemOff p 7
      return (fromIntegral b0 `DBits.shiftL` 56 .|.
              fromIntegral b1 `DBits.shiftL` 48 .|.
              fromIntegral b2 `DBits.shiftL` 40 .|.
              fromIntegral b3 `DBits.shiftL` 32 .|.
              fromIntegral b4 `DBits.shiftL` 24 .|.
              fromIntegral b5 `DBits.shiftL` 16 .|.
              fromIntegral b6 `DBits.shiftL` 8 .|.
              fromIntegral b7)

fingerprintString :: String -> Fingerprint
fingerprintString str = unsafeDupablePerformIO $ do
  let n = length str
  allocaBytes (max 1 (4 * n)) $ \pbuf -> do
    pokeChars pbuf str 0
    fingerprintData pbuf (4 * n)
  where
    pokeChars :: Ptr Word8 -> String -> Int -> IO ()
    pokeChars _ [] _ = return ()
    pokeChars p (c : cs) o = do
      let w :: Word32
          w = fromIntegral (ord c)
      pokeElemOff p o     (fromIntegral (w `DBits.shiftR` 24) :: Word8)
      pokeElemOff p (o+1) (fromIntegral (w `DBits.shiftR` 16) :: Word8)
      pokeElemOff p (o+2) (fromIntegral (w `DBits.shiftR` 8) :: Word8)
      pokeElemOff p (o+3) (fromIntegral w :: Word8)
      pokeChars p cs (o + 4)

fingerprintFingerprints :: [Fingerprint] -> Fingerprint
fingerprintFingerprints fs = unsafeDupablePerformIO $ do
  let n = length fs
  allocaBytes (max 1 (16 * n)) $ \pbuf -> do
    pokeFPs pbuf fs 0
    fingerprintData pbuf (16 * n)
  where
    pokeFPs :: Ptr Word8 -> [Fingerprint] -> Int -> IO ()
    pokeFPs _ [] _ = return ()
    pokeFPs p (Fingerprint a b : rest) o = do
      pokeBE64 p o a
      pokeBE64 p (o + 8) b
      pokeFPs p rest (o + 16)
    pokeBE64 :: Ptr Word8 -> Int -> Word64 -> IO ()
    pokeBE64 p o w = do
      pokeElemOff p o     (fromIntegral (w `DBits.shiftR` 56) :: Word8)
      pokeElemOff p (o+1) (fromIntegral (w `DBits.shiftR` 48) :: Word8)
      pokeElemOff p (o+2) (fromIntegral (w `DBits.shiftR` 40) :: Word8)
      pokeElemOff p (o+3) (fromIntegral (w `DBits.shiftR` 32) :: Word8)
      pokeElemOff p (o+4) (fromIntegral (w `DBits.shiftR` 24) :: Word8)
      pokeElemOff p (o+5) (fromIntegral (w `DBits.shiftR` 16) :: Word8)
      pokeElemOff p (o+6) (fromIntegral (w `DBits.shiftR` 8) :: Word8)
      pokeElemOff p (o+7) (fromIntegral w :: Word8)

getFileHash :: FilePath -> IO Fingerprint
getFileHash path = do
  bs <- BS.readFile path
  return $! fingerprintByteString bs
