-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original-source edge fixture for native eqFloat# -> Int# case lowering.
-- Native GHC stdout remains the independent oracle; no output is stored here.
-- NaN payloads/signs are not observed, and this is not a Float# literal case.
module Main (main) where

import Data.Word (Word32)
import GHC.Exts
import GHC.Float (castWord32ToFloat)

{-# NOINLINE rawFloatEqCase #-}
rawFloatEqCase :: Float# -> Float# -> Int#
rawFloatEqCase x# y# = case eqFloat# x# y# of
  1# -> 17#
  _  -> 29#

floatResult :: Word32 -> Word32 -> Int
floatResult x y = case (castWord32ToFloat x, castWord32ToFloat y) of
  (F# x#, F# y#) -> I# (rawFloatEqCase x# y#)

floatPairs :: [(Word32, Word32)]
floatPairs =
  [ (0x00000000, 0x3f800000) -- +0 != 1
  , (0x3f800000, 0x00000000) -- 1 != +0
  , (0x80000000, 0x00000000) -- signed zeros compare equal
  , (0x00000000, 0x80000000)
  , (0x7fc12345, 0x3f800000) -- NaN in left position
  , (0x3f800000, 0x7fc12345) -- NaN in right position
  , (0xff800000, 0x7f800000) -- opposite infinities
  , (0x00000001, 0x00000000) -- min subnormal versus zero
  , (0xbf800000, 0x00000000) -- -1 versus zero
  , (0x7f800000, 0x7f800000) -- equal positive infinities
  ]

main :: IO ()
main = mapM_ (print . uncurry floatResult) floatPairs
