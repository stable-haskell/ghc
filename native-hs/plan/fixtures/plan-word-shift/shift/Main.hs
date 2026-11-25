{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source fixture, no expected-output golden. Fresh pinned export
-- must retain each direct original Word# dynamic-count shift, the sole Word#
-- value formal and the sole Int# count formal. A literal count, wrapper/app,
-- swapped operands, or different operator is unsupported, not rewritten.
-- Capture and native/JAR differential are UNRUN: this file is future capture
-- input only. Abandon (never synthesize) if the capture lacks the original
-- direct uncheckedShiftL#/uncheckedShiftRL# worker bodies.
module Main where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#, uncheckedShiftL#, uncheckedShiftRL#)

{-# NOINLINE rawDynShiftLWord #-}
rawDynShiftLWord :: Word# -> Int# -> Word#
rawDynShiftLWord x n = uncheckedShiftL# x n

{-# NOINLINE rawDynShiftRLWord #-}
rawDynShiftRLWord :: Word# -> Int# -> Word#
rawDynShiftRLWord x n = uncheckedShiftRL# x n

shiftL, shiftRL :: Word -> Int -> Word
shiftL (W# x) (I# n) = W# (rawDynShiftLWord x n)
shiftRL (W# x) (I# n) = W# (rawDynShiftRLWord x n)

-- Unsigned decimal observations belong to the later independent pinned-native
-- run, including in-range dynamic counts and signed/unsigned divergence.
inputs :: [Word]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

counts :: [Int]
counts = [0, 1, 3, 31, 32, 63]

main :: IO ()
main = mapM_ (\(operation, count) -> mapM_ (print . (`operation` count)) inputs)
  ([(shiftL, count) | count <- counts] ++ [(shiftRL, count) | count <- counts])
