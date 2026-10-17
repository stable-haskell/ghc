{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source fixture, no expected-output golden. Fresh pinned export
-- must retain each direct original Word# shift, sole Word# formal and Int#
-- count3. A wrapper/app or different operator is unsupported, not rewritten.
-- Count0 is a unit boundary and may optimize away in an actual capture.
module Main where

import GHC.Exts (Word (W#), Word#, uncheckedShiftL#, uncheckedShiftRL#)

{-# NOINLINE rawWordShiftL3 #-}
rawWordShiftL3 :: Word# -> Word#
rawWordShiftL3 x = uncheckedShiftL# x 3#

{-# NOINLINE rawWordShiftRL3 #-}
rawWordShiftRL3 :: Word# -> Word#
rawWordShiftRL3 x = uncheckedShiftRL# x 3#

shiftL3, shiftRL3 :: Word -> Word
shiftL3 (W# x) = W# (rawWordShiftL3 x)
shiftRL3 (W# x) = W# (rawWordShiftRL3 x)

-- Twenty-four unsigned decimal observations belong to the later independent
-- pinned-native run, including signed/unsigned divergence and wrap endpoints.
inputs :: [Word]
inputs = [0, 1, 7, 8, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 12297829382473034410,
  81985529216486895, 18364758544493064720]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [shiftL3, shiftRL3]
