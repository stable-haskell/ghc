-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original-source edge fixture for native gtFloat# -> Int# case lowering.
-- Native GHC stdout remains the independent oracle; this source stores no
-- expected output. These are comparison edge cases, not Float# literal
-- pattern cases. NaN payloads/signs are not observed.
module Main (main) where

import Data.Word (Word32)
import GHC.Exts
import GHC.Float (castWord32ToFloat)

{-# NOINLINE rawFloatGtCase #-}
rawFloatGtCase :: Float# -> Float# -> Int#
rawFloatGtCase x# y# = case gtFloat# x# y# of
  1# -> 17#
  _  -> 29#

floatResult :: Word32 -> Word32 -> Int
floatResult x y = case (castWord32ToFloat x, castWord32ToFloat y) of
  (F# x#, F# y#) -> I# (rawFloatGtCase x# y#)

floatPairs :: [(Word32, Word32)]
floatPairs =
  [ (0x00000000, 0x3f800000) -- +0, +1
  , (0x3f800000, 0x00000000) -- +1, +0
  , (0x80000000, 0x00000000) -- -0, +0
  , (0x00000000, 0x80000000) -- +0, -0
  , (0x7fc12345, 0x3f800000) -- NaN, +1
  , (0x3f800000, 0x7fc12345) -- +1, NaN
  , (0xff800000, 0x7f800000) -- -infinity, +infinity
  , (0x00000001, 0x00000000) -- min subnormal, +0
  , (0xbf800000, 0x00000000) -- -1 compared with +0
  , (0x7f800000, 0x7f800000) -- +infinity compared with itself
  ]

main :: IO ()
main = mapM_ (print . uncurry floatResult) floatPairs
