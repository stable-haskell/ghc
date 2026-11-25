{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single raw worker; fresh pinned capture must prove the nested
-- comparison tree survives unchanged. No cached output/plan is an oracle.
-- Native/JAR qualification requires actual automatic selection and receipt.
module Main where

import GHC.Exts (Int32#, ltInt32#, neInt32#, plusInt32#, subInt32#, timesInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawNestedInt32 #-}
rawNestedInt32 :: Int32# -> Int32# -> Int32#
rawNestedInt32 x y = case neInt32# x y of
  1# -> case ltInt32# x y of
    1# -> subInt32# x y
    _ -> plusInt32# x y
  _ -> timesInt32# x y

nestedInt32 :: Int32 -> Int32 -> Int32
nestedInt32 (I32# x) (I32# y) = I32# (rawNestedInt32 x y)

-- All three leaves, operand order, negatives, equality and wrap edges.
inputs :: [(Int32, Int32)]
inputs = [(0, 1), (-1, 1), (2, 7), (7, 2), (0, 0), (-1, -1),
          (2147483647, -2147483648), (-2147483648, 2147483647), (2147483647, 2147483647),
          (0, 2147483647), (-2147483648, -1), (1, -2147483648)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedInt32 x y)) inputs
