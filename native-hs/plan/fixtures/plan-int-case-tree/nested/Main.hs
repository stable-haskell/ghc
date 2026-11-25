{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single raw worker; fresh pinned capture must prove the nested
-- comparison tree survives unchanged. No cached output/plan is an oracle.
-- Native/JAR qualification requires actual automatic selection and receipt.
module Main where

import GHC.Exts (Int (I#), Int#, (<#), (==#), (+#), (-#), (*#))

{-# NOINLINE rawNested #-}
rawNested :: Int# -> Int# -> Int#
rawNested x y = case x <# y of
  1# -> case x ==# 0# of
    1# -> x -# y
    _ -> x +# y
  _ -> x *# y

nested :: Int -> Int -> Int
nested (I# x) (I# y) = I# (rawNested x y)

-- All three leaves, operand order, negatives, equality and signed64 wrap.
inputs :: [(Int, Int)]
inputs = [(0, 1), (-1, 1), (2, 7), (7, 2), (0, 0), (-1, -1),
          (maxBound, minBound), (minBound, maxBound), (maxBound, maxBound),
          (0, maxBound), (minBound, -1), (1, minBound)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nested x y)) inputs
