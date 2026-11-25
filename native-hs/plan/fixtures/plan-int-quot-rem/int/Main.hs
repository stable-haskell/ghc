-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#, quotInt#, remInt#)
import System.Environment (getArgs)

-- Original direct source workers. NOINLINE does not prove captured shape,
-- automatic selection, or a v1.13 plan receipt; those remain separate evidence.
{-# NOINLINE rawQuotInt #-}
rawQuotInt :: Int# -> Int# -> Int#
rawQuotInt x y = quotInt# x y

{-# NOINLINE rawRemInt #-}
rawRemInt :: Int# -> Int# -> Int#
rawRemInt x y = remInt# x y

{-# NOINLINE observeQuot #-}
observeQuot :: Int -> Int -> Int
observeQuot (I# x) (I# y) = I# (rawQuotInt x y)

{-# NOINLINE observeRem #-}
observeRem :: Int -> Int -> Int
observeRem (I# x) (I# y) = I# (rawRemInt x y)

-- Default defined-result pool: no zero divisor and no raw overflow case.
-- Each row prints BOTH raw results, with no boxed quot/rem substitution.
pairs :: [(Int, Int)]
pairs =
  [ (0,1), (0,-1), (1,1), (-1,1), (1,-1), (-1,-1)
  , (7,3), (-7,3), (7,-3), (-7,-3)
  , (3,7), (-3,7), (3,-7), (-3,-7)
  , (100,7), (-100,7), (100,-7), (-100,-7)
  , (minBound,1), (minBound,3), (minBound,-3)
  , (maxBound,1), (maxBound,-1), (maxBound,3)
  , (minBound,minBound), (maxBound,minBound), (minBound,maxBound)
  ]

observe :: (Int, Int) -> IO ()
observe (x,y) = print (x,y,observeQuot x y,observeRem x y)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [] -> mapM_ observe pairs
    -- Explicit future selected-AArch64 measurement, NOT part of the default
    -- defined-result oracle. Predicted wrapping is not a native observation.
    ["raw-overflow"] -> observe (minBound,-1)
    _ -> error "usage: int-quot-rem [raw-overflow]"
