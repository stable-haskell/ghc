{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source fixture, no expected-output golden. Fresh pinned export
-- must retain each direct original Word64# shift, the sole Word64# formal
-- and the Int# count applied as a literal3. A wrapper/app, dynamic count,
-- swapped operands, or different operator is unsupported, not rewritten.
-- Count0 is a unit boundary and may optimize away in an actual capture.
-- Capture and native/JAR differential are UNRUN: this file is future
-- capture input only. Abandon (never synthesize) if the capture lacks the
-- original direct uncheckedShiftL64#/uncheckedShiftRL64# worker bodies.
module Main where

import GHC.Exts (Word64#, uncheckedShiftL64#, uncheckedShiftRL64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawWord64ShiftL3 #-}
rawWord64ShiftL3 :: Word64# -> Word64#
rawWord64ShiftL3 x = uncheckedShiftL64# x 3#

{-# NOINLINE rawWord64ShiftRL3 #-}
rawWord64ShiftRL3 :: Word64# -> Word64#
rawWord64ShiftRL3 x = uncheckedShiftRL64# x 3#

shiftL3, shiftRL3 :: Word64 -> Word64
shiftL3 (W64# x) = W64# (rawWord64ShiftL3 x)
shiftRL3 (W64# x) = W64# (rawWord64ShiftRL3 x)

-- Twenty-four unsigned decimal observations belong to the later independent
-- pinned-native run, including signed/unsigned divergence and wrap endpoints.
inputs :: [Word64]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [shiftL3, shiftRL3]
