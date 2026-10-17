{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- eqInt64#/geInt64#/gtInt64#/leInt64#/ltInt64#/neInt64# bodies and actual
-- producer identities are capture conditions, and fresh independent
-- native/JAR outputs belong to a later run. Capture, native execution and
-- JAR differential are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Int64#, eqInt64#, geInt64#, gtInt64#, leInt64#, ltInt64#, neInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawLtInt64 #-}
rawLtInt64 :: Int64# -> Int64# -> Int#
rawLtInt64 x y = ltInt64# x y

{-# NOINLINE rawLeInt64 #-}
rawLeInt64 :: Int64# -> Int64# -> Int#
rawLeInt64 x y = leInt64# x y

{-# NOINLINE rawGtInt64 #-}
rawGtInt64 :: Int64# -> Int64# -> Int#
rawGtInt64 x y = gtInt64# x y

{-# NOINLINE rawGeInt64 #-}
rawGeInt64 :: Int64# -> Int64# -> Int#
rawGeInt64 x y = geInt64# x y

{-# NOINLINE rawEqInt64 #-}
rawEqInt64 :: Int64# -> Int64# -> Int#
rawEqInt64 x y = eqInt64# x y

{-# NOINLINE rawNeInt64 #-}
rawNeInt64 :: Int64# -> Int64# -> Int#
rawNeInt64 x y = neInt64# x y

lt, le, gt, ge, eq, ne :: Int64 -> Int64 -> Int
lt (I64# x) (I64# y) = I# (rawLtInt64 x y)
le (I64# x) (I64# y) = I# (rawLeInt64 x y)
gt (I64# x) (I64# y) = I# (rawGtInt64 x y)
ge (I64# x) (I64# y) = I# (rawGeInt64 x y)
eq (I64# x) (I64# y) = I# (rawEqInt64 x y)
ne (I64# x) (I64# y) = I# (rawNeInt64 x y)

-- Operand pairs for the later differential run: signs, endpoints, zero,
-- negative one and min-vs-max orderings. No expected results are recorded
-- here.
inputs :: [(Int64, Int64)]
inputs =
  [ (0, 0), (7, 2), (2, 7), (7, 7), (-3, 5), (5, -3)
  , (0, -1), (-1, 0), (-1, -1)
  , (minBound, maxBound), (maxBound, minBound)
  , (minBound, minBound), (maxBound, maxBound)
  ]
