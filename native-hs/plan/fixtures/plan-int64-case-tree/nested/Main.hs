{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single-worker fixture. Fresh pinned GHC -O1 capture must retain
-- both comparisons and the three direct arithmetic leaves before automatic
-- native-plan/JAR acceptance can be claimed. No expected stdout is stored.
module Main where

import GHC.Exts (Int64#, ltInt64#, eqInt64#, plusInt64#, subInt64#, timesInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawNested64 #-}
rawNested64 :: Int64# -> Int64# -> Int64#
rawNested64 x y = case ltInt64# x y of
  1# -> subInt64# x y
  _ -> case eqInt64# x y of
    1# -> plusInt64# x y
    _ -> timesInt64# x y

nested :: Int64 -> Int64 -> Int64
nested (I64# x) (I64# y) = I64# (rawNested64 x y)

-- Less/equal/greater all occur. Includes negatives, signed ordering across
-- the high bit, and wraparound in each of subtract, add and multiply.
inputs :: [(Int64, Int64)]
inputs =
  [ (0, 0), (7, 2), (2, 7), (-3, 5), (5, -3), (-1, -1)
  , (minBound, maxBound), (maxBound, minBound)
  , (minBound, minBound), (maxBound, maxBound)
  , (minBound, -1), (-1, minBound)
  ]

main :: IO ()
main = mapM_ (\(x, y) -> print (nested x y)) inputs
