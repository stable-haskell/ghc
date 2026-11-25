{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original native/capture fixture, no output golden. Qualification requires
-- each actual original unchecked dynamic-count shift in its producer document.
-- Do not rewrite JSTG or guess worker IDs. Counts outside 0..63 are GHC-
-- undefined and carry no oracle result; JVM low-6-bit masking is an
-- implementation fact, never a compatibility claim. Fresh capture plus
-- native/JAR evidence are UNRUN: if a capture lacks the original op, abandon
-- that worker here instead of synthesizing a document.
module Main where

import GHC.Exts (Int (I#), Int#, uncheckedIShiftL#, uncheckedIShiftRA#, uncheckedIShiftRL#)

{-# NOINLINE rawDynShiftL #-}
rawDynShiftL :: Int# -> Int# -> Int#
rawDynShiftL x n = uncheckedIShiftL# x n

{-# NOINLINE rawDynShiftRA #-}
rawDynShiftRA :: Int# -> Int# -> Int#
rawDynShiftRA x n = uncheckedIShiftRA# x n

{-# NOINLINE rawDynShiftRL #-}
rawDynShiftRL :: Int# -> Int# -> Int#
rawDynShiftRL x n = uncheckedIShiftRL# x n

dynShiftL, dynShiftRA, dynShiftRL :: Int -> Int -> Int
dynShiftL (I# x) (I# n) = I# (rawDynShiftL x n)
dynShiftRA (I# x) (I# n) = I# (rawDynShiftRA x n)
dynShiftRL (I# x) (I# n) = I# (rawDynShiftRL x n)

-- Native-defined observations belong to a later native GHC run.
inputs :: [Int]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

counts :: [Int]
counts = [0, 1, 3, 31, 32, 63]

main :: IO ()
main = mapM_ (\(operation, x, n) -> print (operation x n))
  [(operation, x, n) | operation <- [dynShiftL, dynShiftRA, dynShiftRL], x <- inputs, n <- counts]
