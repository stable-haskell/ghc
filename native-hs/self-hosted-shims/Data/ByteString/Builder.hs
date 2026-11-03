-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.

module Data.ByteString.Builder
  ( Builder
  , word8
  , byteString
  , toLazyByteString
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word8)

newtype Builder = Builder ([BS.ByteString] -> [BS.ByteString])

instance Semigroup Builder where
  Builder f <> Builder g = Builder (f . g)

instance Monoid Builder where
  mempty = Builder id

word8 :: Word8 -> Builder
word8 w = Builder (BS.singleton w :)

byteString :: BS.ByteString -> Builder
byteString bs
  | BS.null bs = mempty
  | otherwise = Builder (bs :)

toLazyByteString :: Builder -> BS.ByteString
toLazyByteString (Builder f) = BS.concat (f [])
