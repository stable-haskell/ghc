{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original capture/native differential source, no stored output golden.
-- Fresh pinned export must retain the ORIGINAL direct op, one primitive
-- formal and exact directional closure/op result reps. Otherwise unsupported;
-- never rewrite the source or JSTG to force the shape.
module Main where

import GHC.Exts (Word (W#), Word#, Word64#, word64ToWord#, wordToWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawWord64ToWord #-}
rawWord64ToWord :: Word64# -> Word#
rawWord64ToWord x = word64ToWord# x

{-# NOINLINE rawWordToWord64 #-}
rawWordToWord64 :: Word# -> Word64#
rawWordToWord64 x = wordToWord64# x

word64ToWord :: Word64 -> Word
word64ToWord (W64# x) = W# (rawWord64ToWord x)

wordToWord64 :: Word -> Word64
wordToWord64 (W# x) = W64# (rawWordToWord64 x)

word64Inputs :: [Word64]
word64Inputs = [0, 1, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]

wordInputs :: [Word]
wordInputs = [0, 1, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]

main :: IO ()
main = do
  mapM_ (print . word64ToWord) word64Inputs
  mapM_ (print . wordToWord64) wordInputs
