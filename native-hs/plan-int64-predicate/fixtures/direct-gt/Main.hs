{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh runnable raw-worker fixture for the direct gtInt64# plan.
-- The later acceptance test captures this exact source with pinned GHC -O1,
-- requires the compiler's actual automatic native route and receipt, and
-- compares standalone JAR output with a fresh native GHC oracle. This source
-- stores no expected results; all native/JVM execution remains an explicit
-- qualification prerequisite.
module Main where

import GHC.Exts (Int (I#), Int#, Int64#, gtInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawPredicate #-}
rawPredicate :: Int64# -> Int64# -> Int#
rawPredicate left right = gtInt64# left right

predicate :: Int64 -> Int64 -> Int
predicate (I64# left) (I64# right) = I# (rawPredicate left right)

inputs :: [(Int64, Int64)]
inputs =
  [ (0, 0), (7, 2), (2, 7), (7, 7), (-3, 5), (5, -3)
  , (0, -1), (-1, 0), (-1, -1)
  , (minBound, maxBound), (maxBound, minBound)
  , (minBound, minBound), (maxBound, maxBound)
  ]

main :: IO ()
main = mapM_ (\(left, right) -> print (predicate left right)) inputs
