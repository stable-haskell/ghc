{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source fixture, no expected-output golden. Fresh pinned export
-- must retain each direct original Word64# dynamic-count shift, the sole
-- Word64# value formal and the sole Int# count formal. A literal count,
-- wrapper/app, swapped operands, or different operator is unsupported, not
-- rewritten. Capture and native/JAR differential are UNRUN: this file is
-- future capture input only. Abandon (never synthesize) if the capture
-- lacks the original direct uncheckedShiftL64#/uncheckedShiftRL64# worker
-- bodies.
module Main where

import GHC.Exts (Int (I#), Int#, Word64#, uncheckedShiftL64#, uncheckedShiftRL64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawDynShiftLWord64 #-}
rawDynShiftLWord64 :: Word64# -> Int# -> Word64#
rawDynShiftLWord64 x n = uncheckedShiftL64# x n

{-# NOINLINE rawDynShiftRLWord64 #-}
rawDynShiftRLWord64 :: Word64# -> Int# -> Word64#
rawDynShiftRLWord64 x n = uncheckedShiftRL64# x n

shiftL64, shiftRL64 :: Word64 -> Int -> Word64
shiftL64 (W64# x) (I# n) = W64# (rawDynShiftLWord64 x n)
shiftRL64 (W64# x) (I# n) = W64# (rawDynShiftRLWord64 x n)

-- Unsigned decimal observations belong to the later independent pinned-native
-- run, including in-range dynamic counts and high-bit/maxBound inputs.
inputs :: [Word64]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

counts :: [Int]
counts = [0, 1, 3, 31, 32, 63]

main :: IO ()
main = mapM_ (\(operation, count) -> mapM_ (print . (`operation` count)) inputs)
  [(shiftL64, count) | count <- counts] ++ [(shiftRL64, count) | count <- counts]
