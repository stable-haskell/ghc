{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single raw Word64# worker; fresh pinned capture must prove the
-- nested comparison tree survives unchanged. No cached output/plan is an
-- oracle. Native/JAR qualification requires actual automatic selection
-- and receipt.
module Main where

import GHC.Exts (Word64#, eqWord64#, ltWord64#, plusWord64#, subWord64#, timesWord64#, wordToWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawNestedWord64 #-}
rawNestedWord64 :: Word64# -> Word64# -> Word64#
rawNestedWord64 x y = case ltWord64# x y of
  1# -> case eqWord64# x (wordToWord64# 0##) of
    1# -> subWord64# x y
    _ -> plusWord64# x y
  _ -> timesWord64# x y

nestedWord64 :: Word64 -> Word64 -> Word64
nestedWord64 (W64# x) (W64# y) = W64# (rawNestedWord64 x y)

-- Unsigned order disagrees with signed order across the high bit; arithmetic
-- rows also exercise zero, equality, and Word64# wraparound. Native results
-- are supplied only by a future fresh pinned-GHC run.
inputs :: [(Word64, Word64)]
inputs =
  [ (0, 0), (0, 1), (1, 0), (1, 2), (2, 1)
  , (9223372036854775807, 9223372036854775808)
  , (9223372036854775808, 9223372036854775807)
  , (9223372036854775808, 9223372036854775808)
  , (maxBound, 0), (0, maxBound)
  , (maxBound, 1), (1, maxBound), (maxBound, maxBound)
  , (maxBound - 1, maxBound)
  ]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord64 x y)) inputs
