{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single-worker pinned-jvm64 capture/native/JAR input, no stdout golden.
-- Automatic qualification must discover the actual full worker identity and
-- retain direct uncheckedIShiftRL#, [int],[int] ordered formals and [int] result.
-- Exactly one raw NOINLINE worker by source construction; fresh frontend shape,
-- unique automatic eligibility and native-GHC -O1/plain-JAR comparison are UNRUN.
-- All counts are valid 0..63; unchecked out-of-range counts carry no oracle.
module Main where

import GHC.Exts (Int (I#), Int#, uncheckedIShiftRL#)

{-# NOINLINE rawDynShiftRL #-}
rawDynShiftRL :: Int# -> Int# -> Int#
rawDynShiftRL x n = uncheckedIShiftRL# x n

shiftInt :: Int -> Int -> Int
shiftInt (I# x) (I# n) = I# (rawDynShiftRL x n)

-- Zero, signs/highbit, MIN/MAX and wrap boundaries on the 64-bit profile.
inputs :: [Int]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

counts :: [Int]
counts = [0, 1, 31, 32, 63]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftInt value count))
  [(value, count) | value <- inputs, count <- counts]
