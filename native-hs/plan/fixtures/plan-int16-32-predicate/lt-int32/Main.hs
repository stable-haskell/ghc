{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC fixture for one direct Int32# predicate.
-- No expected output is stored; later qualification uses a fresh native
-- executable and the installed native-plan/JAR route.
module Main where

import GHC.Exts (Int (I#), Int#, Int32#, ltInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawLtInt32 #-}
rawLtInt32 :: Int32# -> Int32# -> Int#
rawLtInt32 x y = ltInt32# x y

observe :: Int32 -> Int32 -> Int
observe (I32# x) (I32# y) = I# (rawLtInt32 x y)

inputs :: [(Int32, Int32)]
inputs = [(0, 0), (7, 2), (2, 7), (7, 7), (-3, 5), (5, -3), (0, -1), (-1, 0), ((-2147483648), 2147483647), (2147483647, (-2147483648)), ((-2147483648), (-2147483648)), (2147483647, 2147483647)]

main :: IO ()
main = mapM_ (\(x, y) -> print (observe x y)) inputs
