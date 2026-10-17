{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source capture/native differential fixture, no output golden.
-- Pinned export must retain the original direct unsigned primitive, two
-- word formals, and int type_reps/result_reps. Otherwise this shape is
-- unsupported; do not rewrite the source/capture to manufacture admission.
module Main where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#,
  ltWord#, leWord#, gtWord#, geWord#)

{-# NOINLINE rawLtW #-}
rawLtW :: Word# -> Word# -> Int#
rawLtW x y = ltWord# x y

{-# NOINLINE rawLeW #-}
rawLeW :: Word# -> Word# -> Int#
rawLeW x y = leWord# x y

{-# NOINLINE rawGtW #-}
rawGtW :: Word# -> Word# -> Int#
rawGtW x y = gtWord# x y

{-# NOINLINE rawGeW #-}
rawGeW :: Word# -> Word# -> Int#
rawGeW x y = geWord# x y

ltW, leW, gtW, geW :: Word -> Word -> Int
ltW (W# x) (W# y) = I# (rawLtW x y)
leW (W# x) (W# y) = I# (rawLeW x y)
gtW (W# x) (W# y) = I# (rawGtW x y)
geW (W# x) (W# y) = I# (rawGeW x y)

-- Twelve input pairs per operation; later native stdout defines all48rows.
-- Includes unsigned/signed disagreements on both sides of the high bit.
pairs :: [(Word, Word)]
pairs = [(0, 0), (maxBound, maxBound), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (9223372036854775808, 9223372036854775808), (0, maxBound), (maxBound, 0),
  (0, 9223372036854775808), (9223372036854775808, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [ltW, leW, gtW, geW]
