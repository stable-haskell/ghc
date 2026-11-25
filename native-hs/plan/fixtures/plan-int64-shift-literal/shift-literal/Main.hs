{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original native/capture fixture, no output golden. Qualification requires
-- each actual original unchecked literal-count Int64# shift in its producer
-- document. Do not rewrite JSTG or guess worker IDs. Count0 may legitimately
-- optimize away; it is tested as a unit boundary, not claimed as captured
-- here. Counts outside 0..63 are GHC-undefined and carry no oracle result.
-- Fresh capture plus native/JAR evidence are UNRUN: if a capture lacks the
-- original op, abandon that worker here instead of synthesizing a document.
module Main where

import GHC.Exts (Int64#, uncheckedIShiftL64#, uncheckedIShiftRA64#, uncheckedIShiftRL64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawShiftL64Lit3 #-}
rawShiftL64Lit3 :: Int64# -> Int64#
rawShiftL64Lit3 x = uncheckedIShiftL64# x 3#

{-# NOINLINE rawShiftRA64Lit3 #-}
rawShiftRA64Lit3 :: Int64# -> Int64#
rawShiftRA64Lit3 x = uncheckedIShiftRA64# x 3#

{-# NOINLINE rawShiftRL64Lit3 #-}
rawShiftRL64Lit3 :: Int64# -> Int64#
rawShiftRL64Lit3 x = uncheckedIShiftRL64# x 3#

shiftL64Lit3, shiftRA64Lit3, shiftRL64Lit3 :: Int64 -> Int64
shiftL64Lit3 (I64# x) = I64# (rawShiftL64Lit3 x)
shiftRA64Lit3 (I64# x) = I64# (rawShiftRA64Lit3 x)
shiftRL64Lit3 (I64# x) = I64# (rawShiftRL64Lit3 x)

-- Native-defined observations belong to a later native GHC run.
inputs :: [Int64]
inputs = [0, 1, -1, 7, -7, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [shiftL64Lit3, shiftRA64Lit3, shiftRL64Lit3]
