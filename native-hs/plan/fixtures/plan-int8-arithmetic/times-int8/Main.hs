{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, with the combined fixture's
-- unchanged 12 input pairs and one printed observation per pair.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [int8] formals/direct timesInt8#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Int8#, timesInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawTimesInt8 #-}
rawTimesInt8 :: Int8# -> Int8# -> Int8#
rawTimesInt8 x y = timesInt8# x y

mul :: Int8 -> Int8 -> Int8
mul (I8# x) (I8# y) = I8# (rawTimesInt8 x y)

inputs :: [(Int8, Int8)]
inputs =
  [(0, 0), (7, 2), (2, 7), (-3, 5), (-1, -1), (127, 1),
   (-128, 1), (-128, -1), (127, 127), (64, 2), (-65, 2), (-128, 127)]

main :: IO ()
main = mapM_ (\(left, right) -> print (mul left right)) inputs
