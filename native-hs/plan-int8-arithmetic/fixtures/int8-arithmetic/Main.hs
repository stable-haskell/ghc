{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native/JAR fixture, not a stored oracle.
-- The two ordered [int8] formals and direct original primops must actually
-- survive capture before this projector can be claimed to handle the fixture.
-- Fresh capture, native oracle and each separately selected JAR are UNRUN.
module Main where

import GHC.Exts (Int8#, plusInt8#, subInt8#, timesInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawPlusInt8 #-}
rawPlusInt8 :: Int8# -> Int8# -> Int8#
rawPlusInt8 x y = plusInt8# x y

{-# NOINLINE rawSubInt8 #-}
rawSubInt8 :: Int8# -> Int8# -> Int8#
rawSubInt8 x y = subInt8# x y

{-# NOINLINE rawTimesInt8 #-}
rawTimesInt8 :: Int8# -> Int8# -> Int8#
rawTimesInt8 x y = timesInt8# x y

plus, sub, mul :: Int8 -> Int8 -> Int8
plus (I8# x) (I8# y) = I8# (rawPlusInt8 x y)
sub (I8# x) (I8# y) = I8# (rawSubInt8 x y)
mul (I8# x) (I8# y) = I8# (rawTimesInt8 x y)

-- Concrete signs, unequal operands, endpoints and wrap edges: 12 pairs,
-- three observations per pair. Expected bytes come from a later fresh oracle.
inputs :: [(Int8, Int8)]
inputs =
  [(0, 0), (7, 2), (2, 7), (-3, 5), (-1, -1), (127, 1),
   (-128, 1), (-128, -1), (127, 127), (64, 2), (-65, 2), (-128, 127)]

main :: IO ()
main = mapM_ observe inputs
  where
    observe (left, right) = do
      print (plus left right)
      print (sub left right)
      print (mul left right)
