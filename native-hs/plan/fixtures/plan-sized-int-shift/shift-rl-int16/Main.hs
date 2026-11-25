{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [int16],[int] formals, direct original uncheckedShiftRLInt16#,
-- [int16] result and explicit plan receipt; Java fallback is not evidence.
-- All counts are valid (0..15); invalid unchecked counts have no oracle.
-- Fresh capture, unique automatic eligibility and native/JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Int16#, uncheckedShiftRLInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawShiftRLInt16 #-}
rawShiftRLInt16 :: Int16# -> Int# -> Int16#
rawShiftRLInt16 x n = uncheckedShiftRLInt16# x n

shiftInt :: Int16 -> Int -> Int16
shiftInt (I16# x) (I# n) = I16# (rawShiftRLInt16 x n)

-- Negative highbits, MIN/MAX, zero, wrap and RL count-zero sign restoration.
inputs :: [Int16]
inputs = [-32768, -32767, -3, -2, -1, 0, 1, 2, 3, 32766, 32767]

counts :: [Int]
counts = [0, 1, 8, 15]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftInt value count))
  [(value, count) | count <- counts, value <- inputs]
