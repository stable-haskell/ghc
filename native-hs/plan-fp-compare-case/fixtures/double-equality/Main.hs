-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original-source edge fixture for native ==## -> Int# case lowering.
-- Native GHC stdout remains the independent oracle; no output is stored here.
-- NaN payloads/signs are not observed, and this is not a Double# literal case.
module Main (main) where

import Data.Word (Word64)
import GHC.Exts
import GHC.Float (castWord64ToDouble)

{-# NOINLINE rawDoubleEqCase #-}
rawDoubleEqCase :: Double# -> Double# -> Int#
rawDoubleEqCase x# y# = case x# ==## y# of
  1# -> 17#
  _  -> 29#

doubleResult :: Word64 -> Word64 -> Int
doubleResult x y = case (castWord64ToDouble x, castWord64ToDouble y) of
  (D# x#, D# y#) -> I# (rawDoubleEqCase x# y#)

doublePairs :: [(Word64, Word64)]
doublePairs =
  [ (0x0000000000000000, 0x3ff0000000000000) -- +0 != 1
  , (0x3ff0000000000000, 0x0000000000000000) -- 1 != +0
  , (0x8000000000000000, 0x0000000000000000) -- signed zeros compare equal
  , (0x0000000000000000, 0x8000000000000000)
  , (0x7ff8000000000001, 0x3ff0000000000000) -- NaN in left position
  , (0x3ff0000000000000, 0x7ff8000000000001) -- NaN in right position
  , (0xfff0000000000000, 0x7ff0000000000000) -- opposite infinities
  , (0x0000000000000001, 0x0000000000000000) -- min subnormal versus zero
  , (0xbff0000000000000, 0x0000000000000000) -- -1 versus zero
  , (0x7ff0000000000000, 0x7ff0000000000000) -- equal positive infinities
  ]

main :: IO ()
main = mapM_ (print . uncurry doubleResult) doublePairs
