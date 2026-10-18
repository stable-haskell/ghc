{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC fixture for one direct Int8# comparison worker.
-- Fresh capture/native/JAR behavior is intentionally not asserted here;
-- the later installed native-plan route must select this actual worker and
-- compare its outputs against an independent native executable.
module Main where

import GHC.Exts (Int (I#), Int#, Int8#, gtInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawGtInt8 #-}
rawGtInt8 :: Int8# -> Int8# -> Int#
rawGtInt8 x y = gtInt8# x y

observe :: Int8 -> Int8 -> Int
observe (I8# x) (I8# y) = I# (rawGtInt8 x y)

inputs :: [(Int8, Int8)]
inputs =
  [(-128, -128), (-128, -127), (-128, 0), (-1, 0), (0, -1), (0, 0),
   (0, 1), (1, 0), (126, 127), (127, 126), (127, 127), (-128, 127)]

main :: IO ()
main = mapM_ (\(left, right) -> print (observe left right)) inputs
