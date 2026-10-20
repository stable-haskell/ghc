{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Pinned-GHC Int32# one-literal arithmetic fixture. Signed edges and wrap
-- are checked by independent native/JAR observations, still UNRUN pending
-- a separately admitted execution window.
module Main where

import GHC.Exts (Int32#, subInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawSubInt32LitR #-}
rawSubInt32LitR :: Int32# -> Int32#
rawSubInt32LitR x = subInt32# 1#Int32 x

apply :: Int32 -> Int32
apply (I32# x) = I32# (rawSubInt32LitR x)

inputs :: [Int32]
inputs =
  [ 0, 1, -1, 7, -9, minBound, maxBound, minBound + 1, maxBound - 1
  , -1073741824, 1073741823, 1073741824, 2147483646, -2147483646
  ]

main :: IO ()
main = mapM_ (print . apply) inputs
