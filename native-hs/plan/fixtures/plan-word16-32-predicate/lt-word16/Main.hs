{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original one-worker pinned-GHC/native/JAR fixture, no stored output oracle.
-- Later capture must retain actual full identity, two ordered [word16]
-- formals and direct original ltWord16# with [int] closure/op results.
-- The default automatic route must find exactly ONE eligible candidate and
-- emit a real plan receipt/method; ordinary Java fallback is not evidence.
-- Fresh GHC capture, selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word16#, ltWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawLtWord16 #-}
rawLtWord16 :: Word16# -> Word16# -> Int#
rawLtWord16 x y = ltWord16# x y

predicate :: Word16 -> Word16 -> Int
predicate (W16# x) (W16# y) = I# (rawLtWord16 x y)

-- Unequal orders, equality, endpoints and the unsigned high-bit boundary.
inputs :: [(Word16, Word16)]
inputs =
  [(0, 0), (7, 2), (2, 7), (32767, 32768), (32768, 32767), (32768, 32768),
   (65535, 0), (0, 65535), (65535, 65535), (65534, 65535), (65535, 65534), (1, 1)]

main :: IO ()
main = mapM_ (\(left, right) -> print (predicate left right)) inputs
