-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original-source edge fixture for native >=## -> Int# case lowering.
-- Native GHC stdout remains the independent oracle; this source stores no
-- expected output. These are comparison edge cases, not Double# literal
-- pattern cases. NaN payloads/signs are not observed.
module Main (main) where

import Data.Word (Word64)
import GHC.Exts
import GHC.Float (castWord64ToDouble)

{-# NOINLINE rawDoubleGeCase #-}
rawDoubleGeCase :: Double# -> Double# -> Int#
rawDoubleGeCase x# y# = case x# >=## y# of
  1# -> 17#
  _  -> 29#

doubleResult :: Word64 -> Word64 -> Int
doubleResult x y = case (castWord64ToDouble x, castWord64ToDouble y) of
  (D# x#, D# y#) -> I# (rawDoubleGeCase x# y#)

doublePairs :: [(Word64, Word64)]
doublePairs =
  [ (0x0000000000000000, 0x3ff0000000000000) -- +0, +1
  , (0x3ff0000000000000, 0x0000000000000000) -- +1, +0
  , (0x8000000000000000, 0x0000000000000000) -- -0, +0
  , (0x0000000000000000, 0x8000000000000000) -- +0, -0
  , (0x7ff8000000000001, 0x3ff0000000000000) -- NaN, +1
  , (0x3ff0000000000000, 0x7ff8000000000001) -- +1, NaN
  , (0xfff0000000000000, 0x7ff0000000000000) -- -infinity, +infinity
  , (0x0000000000000001, 0x0000000000000000) -- min subnormal, +0
  , (0xbff0000000000000, 0x0000000000000000) -- -1 compared with +0
  , (0x7ff0000000000000, 0x7ff0000000000000) -- +infinity compared with itself
  ]

main :: IO ()
main = mapM_ (print . uncurry doubleResult) doublePairs
