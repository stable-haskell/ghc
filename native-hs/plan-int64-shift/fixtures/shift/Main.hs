{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original native/capture fixture, no output golden. Qualification requires
-- each actual original unchecked dynamic-count Int64# shift in its producer
-- document. Do not rewrite JSTG or guess worker IDs. Counts outside 0..63
-- are GHC-undefined and carry no oracle result; JVM low-6-bit masking is an
-- implementation fact, never a compatibility claim. Fresh capture plus
-- native/JAR evidence are UNRUN: if a capture lacks the original op, abandon
-- that worker here instead of synthesizing a document.
module Main where

import GHC.Exts (Int (I#), Int#, uncheckedIShiftL64#, uncheckedIShiftRA64#, uncheckedIShiftRL64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawDynShiftL64 #-}
rawDynShiftL64 :: Int64# -> Int# -> Int64#
rawDynShiftL64 x n = uncheckedIShiftL64# x n

{-# NOINLINE rawDynShiftRA64 #-}
rawDynShiftRA64 :: Int64# -> Int# -> Int64#
rawDynShiftRA64 x n = uncheckedIShiftRA64# x n

{-# NOINLINE rawDynShiftRL64 #-}
rawDynShiftRL64 :: Int64# -> Int# -> Int64#
rawDynShiftRL64 x n = uncheckedIShiftRL64# x n

dynShiftL64, dynShiftRA64, dynShiftRL64 :: Int64 -> Int -> Int64
dynShiftL64 (I64# x) (I# n) = I64# (rawDynShiftL64 x n)
dynShiftRA64 (I64# x) (I# n) = I64# (rawDynShiftRA64 x n)
dynShiftRL64 (I64# x) (I# n) = I64# (rawDynShiftRL64 x n)

-- Native-defined observations belong to a later native GHC run.
inputs :: [Int64]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

counts :: [Int]
counts = [0, 1, 3, 31, 32, 63]

main :: IO ()
main = mapM_ (\(operation, x, n) -> print (operation x n))
  [(operation, x, n) | operation <- [dynShiftL64, dynShiftRA64, dynShiftRL64], x <- inputs, n <- counts]
