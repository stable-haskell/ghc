{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. The raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- negateInt64# body and actual producer identity are capture conditions,
-- and fresh independent native/JAR outputs belong to a later run. Capture,
-- native execution and JAR differential are UNRUN.
--
-- SHAPE BET: fresh pinned-GHC capture must retain a direct negateInt64# op
-- with one raw Int64# formal. Refuse a different shape; do not rewrite it.
module Main where

import GHC.Exts (Int64#, negateInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawNegateInt64 #-}
rawNegateInt64 :: Int64# -> Int64#
rawNegateInt64 x = negateInt64# x

negateRaw :: Int64 -> Int64
negateRaw (I64# x) = I64# (rawNegateInt64 x)

-- Inputs for the later differential run: signs, endpoints and wrap edges.
-- No expected results are recorded here.
inputs :: [Int64]
inputs =
  [ 0, 1, -1, 7, -9
  , minBound, maxBound, minBound + 1, maxBound - 1
  ]

main :: IO ()
main = mapM_ (print . negateRaw) inputs
