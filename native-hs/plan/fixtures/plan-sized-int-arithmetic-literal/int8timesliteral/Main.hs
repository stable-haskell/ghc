{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC fixture for the direct one-formal, one-Int8#
-- literal arithmetic lane. Signed edges exercise native/JAR wrapping.
-- Capture, native oracle and JAR execution remain UNRUN until admission.
module Main where

import GHC.Exts (Int8#, timesInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawTimesInt8Lit #-}
rawTimesInt8Lit :: Int8# -> Int8#
rawTimesInt8Lit x = timesInt8# x 3#Int8

apply :: Int8 -> Int8
apply (I8# x) = I8# (rawTimesInt8Lit x)

inputs :: [Int8]
inputs =
  [ 0, 1, -1, 7, -9, minBound, maxBound, minBound + 1, maxBound - 1
  , -127, -64, 63, 126, 127
  ]

main :: IO ()
main = mapM_ (print . apply) inputs
