-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int64#, quotInt64#, remInt64#)
import GHC.Int (Int64 (I64#))

-- Original direct source workers. NOINLINE does not prove captured shape,
-- automatic selection, or a v1.13 plan receipt; those remain separate evidence.
{-# NOINLINE rawQuotInt64 #-}
rawQuotInt64 :: Int64# -> Int64# -> Int64#
rawQuotInt64 x y = quotInt64# x y

{-# NOINLINE rawRemInt64 #-}
rawRemInt64 :: Int64# -> Int64# -> Int64#
rawRemInt64 x y = remInt64# x y

{-# NOINLINE observeQuot #-}
observeQuot :: Int64 -> Int64 -> Int64
observeQuot (I64# x) (I64# y) = I64# (rawQuotInt64 x y)

{-# NOINLINE observeRem #-}
observeRem :: Int64 -> Int64 -> Int64
observeRem (I64# x) (I64# y) = I64# (rawRemInt64 x y)

-- Default defined-result pool: no zero divisor and no raw overflow case.
-- Each row prints BOTH raw results, with no boxed quot/rem substitution.
pairs :: [(Int64, Int64)]
pairs =
  [ (0,1), (0,-1), (1,1), (-1,1), (1,-1), (-1,-1)
  , (7,3), (-7,3), (7,-3), (-7,-3)
  , (3,7), (-3,7), (3,-7), (-3,-7)
  , (100,7), (-100,7), (100,-7), (-100,-7)
  , (minBound,1), (minBound,3), (minBound,-3)
  , (maxBound,1), (maxBound,-1), (maxBound,3)
  , (minBound,minBound), (maxBound,minBound), (minBound,maxBound)
  ]

observe :: (Int64, Int64) -> IO ()
observe (x,y) = print (x,y,observeQuot x y,observeRem x y)

main :: IO ()
main = mapM_ observe pairs
