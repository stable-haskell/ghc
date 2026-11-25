{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone single-worker source for the pinned-GHC Int16# timesInt16# capture.
-- The twelve observations cover signed bounds, order, and overflow; no oracle
-- output is stored here. Capture, unique automatic eligibility, and JVM output
-- comparison remain separate, explicitly UNRUN qualification steps.
module Main where

import GHC.Exts (Int16#, timesInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawTimesInt16 #-}
rawTimesInt16 :: Int16# -> Int16# -> Int16#
rawTimesInt16 x y = timesInt16# x y

apply :: Int16 -> Int16 -> Int16
apply (I16# x) (I16# y) = I16# (rawTimesInt16 x y)

inputs :: [(Int16, Int16)]
inputs =
  [(0, 0), (7, 2), (2, 7), (-3, 5), (-1, -1),
   (maxBound, 1), (minBound, 1), (minBound, -1),
   (maxBound, maxBound), (minBound, maxBound), (64, 2), (-65, 2)]

main :: IO ()
main = mapM_ (\(left, right) -> print (apply left right)) inputs
