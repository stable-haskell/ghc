{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- One direct Int64# worker; outputs are produced only by a fresh native run.
module Main where

import GHC.Exts (Int64#, timesInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawTimesInt64 #-}
rawTimesInt64 :: Int64# -> Int64# -> Int64#
rawTimesInt64 left right = timesInt64# left right

apply :: Int64 -> Int64 -> Int64
apply (I64# left) (I64# right) = I64# (rawTimesInt64 left right)

pairs :: [(Int64, Int64)]
pairs =
  [ (0, 0), (7, 2), (-3, 5), (-1, -1)
  , (maxBound, 1), (minBound, 1), (minBound, -1), (maxBound, -1)
  , (maxBound, 2), (minBound, maxBound)
  , (-6148914691236517206, 81985529216486895)
  , (81985529216486895, -81985529216486896)
  ]

main :: IO ()
main = mapM_ (\(left, right) -> print (apply left right)) pairs
