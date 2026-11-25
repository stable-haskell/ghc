{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [int8],[int] formals, direct original uncheckedShiftRLInt8#,
-- [int8] result and explicit plan receipt; Java fallback is not evidence.
-- All counts are valid (0..7); invalid unchecked counts have no oracle.
-- Fresh capture, unique automatic eligibility and native/JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Int8#, uncheckedShiftRLInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawShiftRLInt8 #-}
rawShiftRLInt8 :: Int8# -> Int# -> Int8#
rawShiftRLInt8 x n = uncheckedShiftRLInt8# x n

shiftInt :: Int8 -> Int -> Int8
shiftInt (I8# x) (I# n) = I8# (rawShiftRLInt8 x n)

-- Negative highbits, MIN/MAX, zero, wrap and RL count-zero sign restoration.
inputs :: [Int8]
inputs = [-128, -127, -3, -2, -1, 0, 1, 2, 3, 126, 127]

counts :: [Int]
counts = [0, 1, 4, 7]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftInt value count))
  [(value, count) | count <- counts, value <- inputs]
