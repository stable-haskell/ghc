{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone single-worker source for the pinned-GHC Int32# negateInt32#
-- capture: one supported raw NOINLINE worker by source construction, with
-- nine observations covering signs, bounds, and minBound wrap. No oracle
-- output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [int32] formal/direct
-- negateInt32# shape, establish exactly ONE eligible candidate, and inspect
-- the actual plan receipt/emitted method. Ordinary Java fallback is not plan
-- evidence. Fresh capture, automatic selection, native oracle and JAR runs
-- are UNRUN.
module Main where

import GHC.Exts (Int32#, negateInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawNegateInt32 #-}
rawNegateInt32 :: Int32# -> Int32#
rawNegateInt32 x = negateInt32# x

negateRaw :: Int32 -> Int32
negateRaw (I32# x) = I32# (rawNegateInt32 x)

inputs :: [Int32]
inputs =
  [ 0, 1, -1, 7, -9
  , minBound, maxBound, minBound + 1, maxBound - 1
  ]

main :: IO ()
main = mapM_ (print . negateRaw) inputs
