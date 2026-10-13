-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#), Int#, Word(W#), Word#)
import NarrowConvSlice

intEntry :: (Int# -> Int#) -> Int -> Int
intEntry op (I# n) = I# (op n)

wordEntry :: (Word# -> Word#) -> Word -> Word
wordEntry op (W# n) = W# (op n)

-- Shared bit-identically with NarrowConvCheck's INPUTS (same order, same
-- 64-bit patterns; the check's --haskell mode re-verifies the order per
-- entry on every run). Per-width sign-extension vs zero-extension edges,
-- boundary values around 2^(w-1) and 2^w, above-range and high-bit
-- truncation cases, and alternating/nibble bit patterns.
intInputs :: [Int]
intInputs =
  [ 0, 1, 2, 3, 126, 127, 128, 129, 254, 255, 256, 257, 511, 512
  , 32766, 32767, 32768, 32769, 65534, 65535, 65536, 65537, 131071, 131072
  , 2147483646, 2147483647, 2147483648, 2147483649
  , 4294967294, 4294967295, 4294967296, 4294967297
  , 9223372036854775806, 9223372036854775807
  , -1, -2, -3, -127, -128, -129, -255, -256
  , -32767, -32768, -32769
  , -2147483647, -2147483648, -2147483649
  , -4294967295, -4294967296
  , -9223372036854775808, -9223372036854775807
  , 81985529216486895, -81985529216486896
  , 71777214294589695, -71777214294589696
  , 6148914691236517205, -6148914691236517206
  , -2401053089206453570
  ]

-- Same 59 bit patterns as intInputs: negatives as maxBound-k, bit
-- patterns as hex (0xFEDCBA9876543210, 0xFF00FF00FF00FF00,
-- 0xAAAAAAAAAAAAAAAA, 0xDEADBEEFCAFEBABE are the negative-pattern rows).
wordInputs :: [Word]
wordInputs =
  [ 0, 1, 2, 3, 126, 127, 128, 129, 254, 255, 256, 257, 511, 512
  , 32766, 32767, 32768, 32769, 65534, 65535, 65536, 65537, 131071, 131072
  , 2147483646, 2147483647, 2147483648, 2147483649
  , 4294967294, 4294967295, 4294967296, 4294967297
  , 9223372036854775806, 9223372036854775807
  , maxBound, maxBound-1, maxBound-2
  , maxBound-126, maxBound-127, maxBound-128, maxBound-254, maxBound-255
  , maxBound-32766, maxBound-32767, maxBound-32768
  , maxBound-2147483646, maxBound-2147483647, maxBound-2147483648
  , maxBound-4294967294, maxBound-4294967295
  , 2^63, 2^63+1
  , 0x0123456789ABCDEF, 0xFEDCBA9876543210
  , 0x00FF00FF00FF00FF, 0xFF00FF00FF00FF00
  , 0x5555555555555555, 0xAAAAAAAAAAAAAAAA
  , 0xDEADBEEFCAFEBABE
  ]

main :: IO ()
main = do
  mapM_ (\n -> putStrLn ("narrow8i " ++ show n ++ " " ++ show (intEntry narrow8i n))) intInputs
  mapM_ (\n -> putStrLn ("narrow16i " ++ show n ++ " " ++ show (intEntry narrow16i n))) intInputs
  mapM_ (\n -> putStrLn ("narrow32i " ++ show n ++ " " ++ show (intEntry narrow32i n))) intInputs
  mapM_ (\n -> putStrLn ("narrow8w " ++ show n ++ " " ++ show (wordEntry narrow8w n))) wordInputs
  mapM_ (\n -> putStrLn ("narrow16w " ++ show n ++ " " ++ show (wordEntry narrow16w n))) wordInputs
  mapM_ (\n -> putStrLn ("narrow32w " ++ show n ++ " " ++ show (wordEntry narrow32w n))) wordInputs
