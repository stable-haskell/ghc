{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [int32],[int] formals, direct original uncheckedShiftRLInt32#,
-- [int32] result and explicit plan receipt; Java fallback is not evidence.
-- All counts are valid (0..31); invalid unchecked counts have no oracle.
-- Fresh capture, unique automatic eligibility and native/JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Int32#, uncheckedShiftRLInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawShiftRLInt32 #-}
rawShiftRLInt32 :: Int32# -> Int# -> Int32#
rawShiftRLInt32 x n = uncheckedShiftRLInt32# x n

shiftInt :: Int32 -> Int -> Int32
shiftInt (I32# x) (I# n) = I32# (rawShiftRLInt32 x n)

-- Negative highbits, MIN/MAX, zero, wrap and RL count-zero sign restoration.
inputs :: [Int32]
inputs = [-2147483648, -2147483647, -3, -2, -1, 0, 1, 2, 3, 2147483646, 2147483647]

counts :: [Int]
counts = [0, 1, 16, 31]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftInt value count))
  [(value, count) | count <- counts, value <- inputs]
