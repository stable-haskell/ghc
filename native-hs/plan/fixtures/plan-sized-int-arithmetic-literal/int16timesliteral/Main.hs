{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC source for a direct Int16# one-literal arithmetic
-- worker. Signed bounds and wraparound are checked by independent native/JAR
-- observations; those executions remain UNRUN pending a qualified window.
module Main where

import GHC.Exts (Int16#, timesInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawTimesInt16Lit #-}
rawTimesInt16Lit :: Int16# -> Int16#
rawTimesInt16Lit x = timesInt16# x 3#Int16

apply :: Int16 -> Int16
apply (I16# x) = I16# (rawTimesInt16Lit x)

inputs :: [Int16]
inputs =
  [ 0, 1, -1, 7, -9, minBound, maxBound, minBound + 1, maxBound - 1
  , -16384, 16383, 16384, 2048, -2048
  ]

main :: IO ()
main = mapM_ (print . apply) inputs
