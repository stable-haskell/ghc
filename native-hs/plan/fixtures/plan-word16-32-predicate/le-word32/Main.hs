{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original one-worker pinned-GHC/native/JAR fixture, no stored output oracle.
-- Later capture must retain actual full identity, two ordered [word32]
-- formals and direct original leWord32# with [int] closure/op results.
-- The default automatic route must find exactly ONE eligible candidate and
-- emit a real plan receipt/method; ordinary Java fallback is not evidence.
-- Fresh GHC capture, selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word32#, leWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawLeWord32 #-}
rawLeWord32 :: Word32# -> Word32# -> Int#
rawLeWord32 x y = leWord32# x y

predicate :: Word32 -> Word32 -> Int
predicate (W32# x) (W32# y) = I# (rawLeWord32 x y)

-- Unequal orders, equality, endpoints and the unsigned high-bit boundary.
inputs :: [(Word32, Word32)]
inputs =
  [(0, 0), (7, 2), (2, 7), (2147483647, 2147483648), (2147483648, 2147483647), (2147483648, 2147483648),
   (4294967295, 0), (0, 4294967295), (4294967295, 4294967295), (4294967294, 4294967295), (4294967295, 4294967294), (1, 1)]

main :: IO ()
main = mapM_ (\(left, right) -> print (predicate left right)) inputs
