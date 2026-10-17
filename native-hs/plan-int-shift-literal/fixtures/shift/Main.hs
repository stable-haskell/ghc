{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original native/capture fixture, no output golden. Qualification requires
-- each actual original unchecked shift with count3 in its producer document.
-- Do not rewrite JSTG or guess worker IDs. Count0 may legitimately optimize
-- away; it is tested as a unit boundary, not claimed as captured here.
module Main where

import GHC.Exts (Int (I#), Int#, uncheckedIShiftL#, uncheckedIShiftRA#, uncheckedIShiftRL#)

{-# NOINLINE rawShiftL3 #-}
rawShiftL3 :: Int# -> Int#
rawShiftL3 x = uncheckedIShiftL# x 3#

{-# NOINLINE rawShiftRA3 #-}
rawShiftRA3 :: Int# -> Int#
rawShiftRA3 x = uncheckedIShiftRA# x 3#

{-# NOINLINE rawShiftRL3 #-}
rawShiftRL3 :: Int# -> Int#
rawShiftRL3 x = uncheckedIShiftRL# x 3#

shiftL3, shiftRA3, shiftRL3 :: Int -> Int
shiftL3 (I# x) = I# (rawShiftL3 x)
shiftRA3 (I# x) = I# (rawShiftRA3 x)
shiftRL3 (I# x) = I# (rawShiftRL3 x)

-- Thirty-six signed decimal observations belong to a later native GHC run.
inputs :: [Int]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [shiftL3, shiftRA3, shiftRL3]
