{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original capture/native differential source, no stored output golden.
-- Fresh pinned export must retain the ORIGINAL direct op, one primitive
-- formal and exact directional closure/op result reps. Otherwise unsupported;
-- never rewrite the source or JSTG to force the shape.
module Main where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#, word2Int#, int2Word#)

{-# NOINLINE rawWord2Int #-}
rawWord2Int :: Word# -> Int#
rawWord2Int x = word2Int# x

{-# NOINLINE rawInt2Word #-}
rawInt2Word :: Int# -> Word#
rawInt2Word x = int2Word# x

wordToInt :: Word -> Int
wordToInt (W# x) = I# (rawWord2Int x)

intToWord :: Int -> Word
intToWord (I# x) = W# (rawInt2Word x)

wordInputs :: [Word]
wordInputs = [0, 1, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]

intInputs :: [Int]
intInputs = [0, 1, -1, minBound, maxBound, minBound + 1, maxBound - 1,
  7, 0x0123456789abcdef, -0x0123456789abcdef]

main :: IO ()
main = do
  mapM_ (print . wordToInt) wordInputs
  mapM_ (print . intToWord) intInputs
