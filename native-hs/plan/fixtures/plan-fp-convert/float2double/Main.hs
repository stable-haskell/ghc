-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct single-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: float2Double# (GHC.Exts FloatToDoubleOp), the Float-lane
-- widen operator. This is the convert analogue of the plan-fp-divide
-- divideFloat# shape: a closed NOINLINE worker of exactly one ordered
-- Float# formal with one direct primop application in the body.
-- float2Double# is a unary one-word-slot pure primop; every finite binary32
-- input widens exactly, so each line below prints the zero-extended
-- binary64 result bits, or the single token "NaN" when the result is NaN.
-- NaN payload and sign bits are NOT asserted: NaN inputs check the
-- self-inequality class only, never bit equality.
--
-- Program input-edge contract: main below exercises exactly the listed
-- input words, covering signed zeros, normals (one, minus-one, two,
-- half, two-and-half and its negation, tenth-float, one-plus-ulp and a
-- larger fraction), subnormal min and max plus negative min-subnormal,
-- the smallest-normal boundary (min-normal and min-normal-plus-one-ulp),
-- signed max-finite, signed infinities, and quiet NaNs (canonical,
-- payload and negative). Capture and run with the ordinary pinned
-- native and generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawWiden #-}
rawWiden :: Float# -> Double#
rawWiden x = float2Double# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# w) = case rawWiden
    (castWord32ToFloat# (wordToWord32# w)) of
  result -> if isTrue# (result /=## result)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x00000000 -- plus-zero
  ,0x80000000 -- minus-zero
  ,0x3f800000 -- one
  ,0xbf800000 -- minus-one
  ,0x40000000 -- two
  ,0x3f000000 -- half
  ,0x40200000 -- two-and-half
  ,0xc0200000 -- minus-two-and-half
  ,0x3dcccccd -- tenth-float
  ,0x3f800001 -- one-plus-ulp
  ,0x00000001 -- min-subnormal
  ,0x007fffff -- max-subnormal
  ,0x00800000 -- min-normal boundary
  ,0x00800001 -- min-normal-plus-one-ulp
  ,0x7f7fffff -- max-float
  ,0xff7fffff -- minus-max-float
  ,0x7f800000 -- plus-infinity
  ,0xff800000 -- minus-infinity
  ,0x7fc00000 -- nan-canonical (class only)
  ,0x7fc12345 -- nan-payload (class only)
  ,0xffc00000 -- nan-negative (class only)
  ,0x42f6e979 -- fraction-123
  ,0xbf666666 -- minus-fraction
  ,0x80000001 -- minus-min-subnormal
  ]
