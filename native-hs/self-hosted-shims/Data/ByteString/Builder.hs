-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.

module Data.ByteString.Builder
  ( Builder
  , word8
  , word16LE
  , word32LE
  , word64LE
  , byteString
  , toLazyByteString
  ) where

import qualified Data.ByteString as BS
import Data.Bits ((.&.), shiftR)
import Data.Word (Word8, Word16, Word32, Word64)

newtype Builder = Builder ([BS.ByteString] -> [BS.ByteString])

instance Semigroup Builder where
  Builder f <> Builder g = Builder (f . g)

instance Monoid Builder where
  mempty = Builder id

word8 :: Word8 -> Builder
word8 w = Builder (BS.singleton w :)

-- | Little-endian 16-bit word as a single 2-byte chunk, matching
-- @Data.ByteString.Builder.word16LE@: one allocation instead of two
-- singleton 'word8' chunks.
word16LE :: Word16 -> Builder
word16LE w = byteString (BS.pack [b0, b1])
  where
    b0 = fromIntegral (w .&. 0xff)
    b1 = fromIntegral ((w `shiftR` 8) .&. 0xff)

-- | Little-endian 32-bit word as a single 4-byte chunk, matching
-- @Data.ByteString.Builder.word32LE@: one allocation instead of four
-- singleton 'word8' chunks.
word32LE :: Word32 -> Builder
word32LE w = byteString (BS.pack [b0, b1, b2, b3])
  where
    b0 = fromIntegral (w .&. 0xff)
    b1 = fromIntegral ((w `shiftR` 8) .&. 0xff)
    b2 = fromIntegral ((w `shiftR` 16) .&. 0xff)
    b3 = fromIntegral ((w `shiftR` 24) .&. 0xff)

-- | Little-endian 64-bit word as a single 8-byte chunk, matching
-- @Data.ByteString.Builder.word64LE@: one allocation instead of eight
-- singleton 'word8' chunks.
word64LE :: Word64 -> Builder
word64LE w = byteString (BS.pack [b0, b1, b2, b3, b4, b5, b6, b7])
  where
    b0 = fromIntegral (w .&. 0xff)
    b1 = fromIntegral ((w `shiftR` 8) .&. 0xff)
    b2 = fromIntegral ((w `shiftR` 16) .&. 0xff)
    b3 = fromIntegral ((w `shiftR` 24) .&. 0xff)
    b4 = fromIntegral ((w `shiftR` 32) .&. 0xff)
    b5 = fromIntegral ((w `shiftR` 40) .&. 0xff)
    b6 = fromIntegral ((w `shiftR` 48) .&. 0xff)
    b7 = fromIntegral ((w `shiftR` 56) .&. 0xff)

byteString :: BS.ByteString -> Builder
byteString bs
  | BS.null bs = mempty
  | otherwise = Builder (bs :)

toLazyByteString :: Builder -> BS.ByteString
toLazyByteString (Builder f) = BS.concat (f [])
