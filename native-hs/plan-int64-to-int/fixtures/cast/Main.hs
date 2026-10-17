{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original independent jvm64 native/capture fixture, no output golden.
-- Exact surviving int64ToInt# body and actual producer identity are capture
-- conditions; never substitute a synthetic document or guessed worker name.
module Main where

import GHC.Exts (Int (I#), Int#, Int64#, int64ToInt#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawInt64ToInt #-}
rawInt64ToInt :: Int64# -> Int#
rawInt64ToInt x = int64ToInt# x

cast :: Int64 -> Int
cast (I64# x) = I# (rawInt64ToInt x)

-- All64bits, especially sign/high32bits; twelve independent observations
-- belong to a later native GHC run on the declared 64-bit machine model.
inputs :: [Int64]
inputs = [0, 1, -1, 2, -2, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

main :: IO ()
main = mapM_ (print . cast) inputs
