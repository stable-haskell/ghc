{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone single-worker source for the pinned-GHC Int32# timesInt32# capture.
-- The twelve observations cover signed bounds, order, and overflow; no oracle
-- output is stored here. Capture, unique automatic eligibility, and JVM output
-- comparison remain separate, explicitly UNRUN qualification steps.
module Main where

import GHC.Exts (Int32#, timesInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawTimesInt32 #-}
rawTimesInt32 :: Int32# -> Int32# -> Int32#
rawTimesInt32 x y = timesInt32# x y

apply :: Int32 -> Int32 -> Int32
apply (I32# x) (I32# y) = I32# (rawTimesInt32 x y)

inputs :: [(Int32, Int32)]
inputs =
  [(0, 0), (7, 2), (2, 7), (-3, 5), (-1, -1),
   (maxBound, 1), (minBound, 1), (minBound, -1),
   (maxBound, maxBound), (minBound, maxBound), (64, 2), (-65, 2)]

main :: IO ()
main = mapM_ (\(left, right) -> print (apply left right)) inputs
