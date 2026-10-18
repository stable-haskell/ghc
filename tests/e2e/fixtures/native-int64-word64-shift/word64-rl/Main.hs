{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC dynamic Word64# shift input, no stored stdout golden.
-- Automatic qualification must discover the exact worker identity, preserve
-- [word64],[int] source-order formals/result[word64] and direct uncheckedShiftRL64#.
-- Exactly one raw NOINLINE worker by construction; actual frontend shape,
-- unique automatic eligibility and fresh native/plain-JAR comparison are UNRUN.
-- Counts are valid 0..63; undefined unchecked counts have no compatibility oracle.
module Main where

import GHC.Exts (Int (I#), Int#, Word64#, uncheckedShiftRL64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawShiftRLWord64 #-}
rawShiftRLWord64 :: Word64# -> Int# -> Word64#
rawShiftRLWord64 x n = uncheckedShiftRL64# x n

shiftValue :: Word64 -> Int -> Word64
shiftValue (W64# x) (I# n) = W64# (rawShiftRLWord64 x n)

-- MIN/MAX/highbit, zero, signed-vs-logical right and wrap boundaries.
inputs :: [Word64]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

counts :: [Int]
counts = [0, 1, 31, 32, 63]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftValue value count))
  [(value, count) | value <- inputs, count <- counts]
