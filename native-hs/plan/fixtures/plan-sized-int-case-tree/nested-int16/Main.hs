{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single raw worker; fresh pinned capture must prove the nested
-- comparison tree survives unchanged. No cached output/plan is an oracle.
-- Native/JAR qualification requires actual automatic selection and receipt.
module Main where

import GHC.Exts (Int16#, ltInt16#, neInt16#, plusInt16#, subInt16#, timesInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawNestedInt16 #-}
rawNestedInt16 :: Int16# -> Int16# -> Int16#
rawNestedInt16 x y = case neInt16# x y of
  1# -> case ltInt16# x y of
    1# -> subInt16# x y
    _ -> plusInt16# x y
  _ -> timesInt16# x y

nestedInt16 :: Int16 -> Int16 -> Int16
nestedInt16 (I16# x) (I16# y) = I16# (rawNestedInt16 x y)

-- All three leaves, operand order, negatives, equality and wrap edges.
inputs :: [(Int16, Int16)]
inputs = [(0, 1), (-1, 1), (2, 7), (7, 2), (0, 0), (-1, -1),
          (32767, -32768), (-32768, 32767), (32767, 32767),
          (0, 32767), (-32768, -1), (1, -32768)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedInt16 x y)) inputs
