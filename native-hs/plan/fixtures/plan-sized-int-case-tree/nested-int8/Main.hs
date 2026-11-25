{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single raw worker; fresh pinned capture must prove the nested
-- comparison tree survives unchanged. No cached output/plan is an oracle.
-- Native/JAR qualification requires actual automatic selection and receipt.
module Main where

import GHC.Exts (Int8#, ltInt8#, neInt8#, plusInt8#, subInt8#, timesInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawNestedInt8 #-}
rawNestedInt8 :: Int8# -> Int8# -> Int8#
rawNestedInt8 x y = case neInt8# x y of
  1# -> case ltInt8# x y of
    1# -> subInt8# x y
    _ -> plusInt8# x y
  _ -> timesInt8# x y

nestedInt8 :: Int8 -> Int8 -> Int8
nestedInt8 (I8# x) (I8# y) = I8# (rawNestedInt8 x y)

-- All three leaves, operand order, negatives, equality and wrap edges.
inputs :: [(Int8, Int8)]
inputs = [(0, 1), (-1, 1), (2, 7), (7, 2), (0, 0), (-1, -1),
          (127, -128), (-128, 127), (127, 127),
          (0, 127), (-128, -1), (1, -128)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedInt8 x y)) inputs
