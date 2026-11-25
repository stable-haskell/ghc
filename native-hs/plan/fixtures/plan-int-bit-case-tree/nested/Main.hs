{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single worker for the pinned 64-bit machine Int# profile.
-- Fresh GHC -O1 capture must retain both comparisons and all three bitwise
-- leaves before automatic native/JAR acceptance. No stdout golden is stored.
module Main where

import GHC.Exts (Int (I#), Int#, (<#), (==#), andI#, orI#, xorI#)

{-# NOINLINE rawBitNested #-}
rawBitNested :: Int# -> Int# -> Int#
rawBitNested x y = case x <# y of
  1# -> andI# x y
  _ -> case x ==# y of
    1# -> orI# x y
    _ -> xorI# x y

nested :: Int -> Int -> Int
nested (I# x) (I# y) = I# (rawBitNested x y)

-- All three leaves, signed ordering, the high bit, high 32 bits, zero/max,
-- negative AND/OR/XOR and alternating bit patterns. Counts are not inputs.
inputs :: [(Int, Int)]
inputs =
  [ (0, 0), (7, 2), (2, 7), (-3, -1), (-1, -3), (-1, -1)
  , (minBound, maxBound), (maxBound, minBound)
  , (minBound, minBound), (maxBound, maxBound), (0, -1), (-1, 0)
  , (4294967296, 1), (1, 4294967296)
  , (6148914691236517205, -6148914691236517206)
  , (-6148914691236517206, 6148914691236517205)
  ]

main :: IO ()
main = mapM_ (\(x, y) -> print (nested x y)) inputs
