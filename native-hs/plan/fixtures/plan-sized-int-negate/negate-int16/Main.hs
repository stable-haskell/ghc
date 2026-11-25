{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone single-worker source for the pinned-GHC Int16# negateInt16#
-- capture: one supported raw NOINLINE worker by source construction, with
-- nine observations covering signs, bounds, and minBound wrap. No oracle
-- output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [int16] formal/direct
-- negateInt16# shape, establish exactly ONE eligible candidate, and inspect
-- the actual plan receipt/emitted method. Ordinary Java fallback is not plan
-- evidence. Fresh capture, automatic selection, native oracle and JAR runs
-- are UNRUN.
module Main where

import GHC.Exts (Int16#, negateInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawNegateInt16 #-}
rawNegateInt16 :: Int16# -> Int16#
rawNegateInt16 x = negateInt16# x

negateRaw :: Int16 -> Int16
negateRaw (I16# x) = I16# (rawNegateInt16 x)

inputs :: [Int16]
inputs =
  [ 0, 1, -1, 7, -9
  , minBound, maxBound, minBound + 1, maxBound - 1
  ]

main :: IO ()
main = mapM_ (print . negateRaw) inputs
