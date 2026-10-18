{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- plusInt64#/subInt64#/timesInt64# chain bodies and actual producer
-- identities are capture conditions, and fresh independent native/JAR outputs
-- belong to a later run. Capture, native execution and JAR differential are
-- UNRUN. Abandon (never synthesize) any worker whose capture lacks the
-- original direct two-Int64# chain shape below.
module Main where

import GHC.Exts (Int64#, plusInt64#, subInt64#, timesInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawChainInt64 #-}
rawChainInt64 :: Int64# -> Int64# -> Int64#
rawChainInt64 x y = case timesInt64# x y of z -> subInt64# z y

{-# NOINLINE rawSumTwiceInt64 #-}
rawSumTwiceInt64 :: Int64# -> Int64# -> Int64#
rawSumTwiceInt64 x y = case plusInt64# x y of z -> timesInt64# z x

chainInt64, sumTwiceInt64 :: Int64 -> Int64 -> Int64
chainInt64 (I64# x) (I64# y) = I64# (rawChainInt64 x y)
sumTwiceInt64 (I64# x) (I64# y) = I64# (rawSumTwiceInt64 x y)

-- Operand pairs for the later differential run: signs, endpoints, wrap
-- edges and asymmetric bit patterns. No expected results are recorded here.
inputs :: [(Int64, Int64)]
inputs =
  [ (0, 0), (7, 2), (-3, 5), (-1, -1)
  , (maxBound, 1), (minBound, 1), (minBound, -1), (maxBound, -1)
  , (maxBound, 2), (minBound, minBound), (minBound, maxBound)
  , (-6148914691236517206, 81985529216486895)
  , (81985529216486895, -81985529216486896)
  ]
