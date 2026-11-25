{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC fixture for the direct one-formal, one-Int8#
-- literal arithmetic lane. Signed edges exercise native/JAR wrapping.
-- Capture, native oracle and JAR execution remain UNRUN until admission.
module Main where

import GHC.Exts (Int8#, subInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawSubInt8LitR #-}
rawSubInt8LitR :: Int8# -> Int8#
rawSubInt8LitR x = subInt8# 1#Int8 x

apply :: Int8 -> Int8
apply (I8# x) = I8# (rawSubInt8LitR x)

inputs :: [Int8]
inputs =
  [ 0, 1, -1, 7, -9, minBound, maxBound, minBound + 1, maxBound - 1
  , -127, -64, 63, 126, 127
  ]

main :: IO ()
main = mapM_ (print . apply) inputs
