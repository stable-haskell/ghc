{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single-worker pinned-jvm64 capture/native/JAR input, no stdout golden.
-- Automatic qualification must discover the actual full worker identity and
-- retain direct uncheckedShiftRL#, [word],[int] ordered formals and [word] result.
-- Exactly one raw NOINLINE worker by source construction; fresh frontend shape,
-- unique automatic eligibility and native-GHC -O1/plain-JAR comparison are UNRUN.
-- All counts are valid 0..63; unchecked out-of-range counts carry no oracle.
module Main where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#, uncheckedShiftRL#)

{-# NOINLINE rawDynShiftRLWord #-}
rawDynShiftRLWord :: Word# -> Int# -> Word#
rawDynShiftRLWord x n = uncheckedShiftRL# x n

shiftWord :: Word -> Int -> Word
shiftWord (W# x) (I# n) = W# (rawDynShiftRLWord x n)

-- Zero, signs/highbit, MIN/MAX and wrap boundaries on the 64-bit profile.
inputs :: [Word]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

counts :: [Int]
counts = [0, 1, 31, 32, 63]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftWord value count))
  [(value, count) | value <- inputs, count <- counts]
