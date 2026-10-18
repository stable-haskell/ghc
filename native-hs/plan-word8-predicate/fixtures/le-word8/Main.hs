{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original one-worker pinned-GHC/native/JAR fixture, no stored output oracle.
-- Later capture must retain the actual full identity, two ordered [word8]
-- formals and direct original leWord8# with [int] closure/op results.
-- The default automatic route must find exactly ONE eligible candidate and
-- emit a real plan receipt/method; ordinary Java fallback is not evidence.
-- Fresh GHC capture, selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word8#, leWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawLeWord8 #-}
rawLeWord8 :: Word8# -> Word8# -> Int#
rawLeWord8 x y = leWord8# x y

predicate :: Word8 -> Word8 -> Int
predicate (W8# x) (W8# y) = I# (rawLeWord8 x y)

-- Unequal orders, equality, zero/255 and the unsigned bit7 boundary.
inputs :: [(Word8, Word8)]
inputs =
  [(0, 0), (7, 2), (2, 7), (127, 128), (128, 127), (128, 128),
   (255, 0), (0, 255), (255, 255), (254, 255), (255, 254), (1, 1)]

main :: IO ()
main = mapM_ (\(left, right) -> print (predicate left right)) inputs
