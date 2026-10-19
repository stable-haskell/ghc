{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh-source vector matrix for the closed non-tail call shape. Int is the
-- signed 64-bit machine word in the pinned target profile.
module Main where

import GHC.Exts (Int (I#), Int#, (+#))

{-# NOINLINE rawCallee #-}
rawCallee :: Int# -> Int#
rawCallee y = y +# 1#

{-# NOINLINE rawCaller #-}
rawCaller :: Int# -> Int# -> Int#
rawCaller x y = case rawCallee y of r -> x +# r

inputs :: [(Int, Int)]
inputs =
  [ (20, 21)
  , (7, -9)
  , (-7, 9)
  , (9223372036854775807, 0)
  , (0, 9223372036854775807)
  , (-9223372036854775808, 0)
  , (-9223372036854775808, -9223372036854775808)
  ]

emit :: (Int, Int) -> IO ()
emit (I# x, I# y) = print (I# (rawCaller x y))

main :: IO ()
main = mapM_ emit inputs
