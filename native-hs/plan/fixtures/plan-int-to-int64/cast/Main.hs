{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original jvm64 capture/native fixture, no expected-output capture or golden.
-- The exact surviving intToInt64# body and actual producer identity are
-- acceptance conditions; never rewrite the source or captured JSTG to fit.
module Main where

import GHC.Exts (Int (I#), Int#, Int64#, intToInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawIntToInt64 #-}
rawIntToInt64 :: Int# -> Int64#
rawIntToInt64 x = intToInt64# x

boxed :: Int -> Int64
boxed (I# x) = I64# (rawIntToInt64 x)

-- Twelve actual Int64 observations: signs, all64bits, high32bits and
-- asymmetric patterns. Native GHC independently supplies future output.
inputs :: [Int]
inputs = [0, 1, -1, 2, -2, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

main :: IO ()
main = mapM_ (print . boxed) inputs
