{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- plusInt64#/subInt64#/timesInt64# bodies and actual producer identities are
-- capture conditions, and fresh independent native/JAR outputs belong to a
-- later run. Capture, native execution and JAR differential are UNRUN.
module Main where

import GHC.Exts (Int64#, plusInt64#, subInt64#, timesInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawPlusInt64 #-}
rawPlusInt64 :: Int64# -> Int64# -> Int64#
rawPlusInt64 x y = plusInt64# x y

{-# NOINLINE rawSubInt64 #-}
rawSubInt64 :: Int64# -> Int64# -> Int64#
rawSubInt64 x y = subInt64# x y

{-# NOINLINE rawTimesInt64 #-}
rawTimesInt64 :: Int64# -> Int64# -> Int64#
rawTimesInt64 x y = timesInt64# x y

plus, sub, mul :: Int64 -> Int64 -> Int64
plus (I64# x) (I64# y) = I64# (rawPlusInt64 x y)
sub (I64# x) (I64# y) = I64# (rawSubInt64 x y)
mul (I64# x) (I64# y) = I64# (rawTimesInt64 x y)

-- Operand pairs for the later differential run: signs, endpoints, wrap
-- edges and asymmetric bit patterns. No expected results are recorded here.
inputs :: [(Int64, Int64)]
inputs =
  [ (0, 0), (7, 2), (-3, 5), (-1, -1)
  , (maxBound, 1), (minBound, 1), (minBound, -1), (maxBound, -1)
  , (maxBound, 2), (minBound, -1), (minBound, maxBound)
  , (-6148914691236517206, 81985529216486895)
  , (81985529216486895, -81985529216486896)
  ]
