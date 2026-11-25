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

import GHC.Exts (Int (I#), Int#, intToInt64#)
import GHC.Exts (eqInt64#, geInt64#, gtInt64#, leInt64#, ltInt64#, neInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawLtLitInt64 #-}
rawLtLitInt64 :: Int64# -> Int#
rawLtLitInt64 x = ltInt64# x (intToInt64# 3#)
{-# NOINLINE rawLeLitInt64 #-}
rawLeLitInt64 :: Int64# -> Int#
rawLeLitInt64 x = leInt64# (intToInt64# (-3#)) x
{-# NOINLINE rawGtLitInt64 #-}
rawGtLitInt64 :: Int64# -> Int#
rawGtLitInt64 x = gtInt64# x (intToInt64# 3#)
{-# NOINLINE rawGeLitInt64 #-}
rawGeLitInt64 :: Int64# -> Int#
rawGeLitInt64 x = geInt64# (intToInt64# (-3#)) x
{-# NOINLINE rawEqLitInt64 #-}
rawEqLitInt64 :: Int64# -> Int#
rawEqLitInt64 x = eqInt64# x (intToInt64# (-3#))
{-# NOINLINE rawNeLitInt64 #-}
rawNeLitInt64 :: Int64# -> Int#
rawNeLitInt64 x = neInt64# (intToInt64# 3#) x

ltLitInt64, leLitInt64, gtLitInt64, geLitInt64, eqLitInt64, neLitInt64 :: Int64 -> Int
ltLitInt64 (I64# x) = I# (rawLtLitInt64 x)
leLitInt64 (I64# x) = I# (rawLeLitInt64 x)
gtLitInt64 (I64# x) = I# (rawGtLitInt64 x)
geLitInt64 (I64# x) = I# (rawGeLitInt64 x)
eqLitInt64 (I64# x) = I# (rawEqLitInt64 x)
neLitInt64 (I64# x) = I# (rawNeLitInt64 x)

-- Operand values for the later differential run: signs, endpoints, zero,
-- negative one and min/max bound orderings. No expected results are recorded
-- here.
inputs :: [Int64]
inputs =
  [ 0, 1, -1, 2, 3, 4, -2, -3, -4
  , minBound, minBound + 1, maxBound - 1, maxBound
  ]
