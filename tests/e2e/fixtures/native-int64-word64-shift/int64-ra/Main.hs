{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC dynamic Int64# shift input, no stored stdout golden.
-- Automatic qualification must discover the exact worker identity, preserve
-- [int64],[int] source-order formals/result[int64] and direct uncheckedIShiftRA64#.
-- Exactly one raw NOINLINE worker by construction; actual frontend shape,
-- unique automatic eligibility and fresh native/plain-JAR comparison are UNRUN.
-- Counts are valid 0..63; undefined unchecked counts have no compatibility oracle.
module Main where

import GHC.Exts (Int (I#), Int#, Int64#, uncheckedIShiftRA64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawShiftRAInt64 #-}
rawShiftRAInt64 :: Int64# -> Int# -> Int64#
rawShiftRAInt64 x n = uncheckedIShiftRA64# x n

shiftValue :: Int64 -> Int -> Int64
shiftValue (I64# x) (I# n) = I64# (rawShiftRAInt64 x n)

-- MIN/MAX/highbit, zero, signed-vs-logical right and wrap boundaries.
inputs :: [Int64]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

counts :: [Int]
counts = [0, 1, 31, 32, 63]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftValue value count))
  [(value, count) | value <- inputs, count <- counts]
