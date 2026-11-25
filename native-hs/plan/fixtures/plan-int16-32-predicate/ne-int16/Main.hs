{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone pinned-GHC fixture for one direct Int16# predicate.
-- No expected output is stored; later qualification uses a fresh native
-- executable and the installed native-plan/JAR route.
module Main where

import GHC.Exts (Int (I#), Int#, Int16#, neInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawNeInt16 #-}
rawNeInt16 :: Int16# -> Int16# -> Int#
rawNeInt16 x y = neInt16# x y

observe :: Int16 -> Int16 -> Int
observe (I16# x) (I16# y) = I# (rawNeInt16 x y)

inputs :: [(Int16, Int16)]
inputs = [(0, 0), (7, 2), (2, 7), (7, 7), (-3, 5), (5, -3), (0, -1), (-1, 0), ((-32768), 32767), (32767, (-32768)), ((-32768), (-32768)), (32767, 32767)]

main :: IO ()
main = mapM_ (\(x, y) -> print (observe x y)) inputs
