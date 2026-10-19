-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct single-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: double2Float# (GHC.Exts DoubleToFloatOp), the Double-lane
-- narrow operator. This is the convert analogue of the plan-fp-divide
-- /## shape: a closed NOINLINE worker of exactly one ordered Double#
-- formal with one direct primop application in the body.
-- double2Float# is a unary one-word-slot pure primop; narrowing rounds
-- once with round-to-nearest-even on the exact value. Each line below
-- prints the zero-extended binary32 result bits, or the single token
-- "NaN" when the result is NaN. NaN payload and sign bits are NOT
-- asserted: NaN inputs check the self-inequality class only, never bit
-- equality.
--
-- Program input-edge contract: main below exercises exactly the listed
-- input words, covering signed zeros, normals (one, minus-one,
-- tenth-double, two-and-half), RNE halfway edges (midpoint-even-to-one,
-- midpoint-even-to-two-ulp, half-min-subnormal, three-half-min-subnormal),
-- double min-subnormal underflow, signed double-max overflow, finite
-- overflow below/at/above the float threshold in the positive lane and
-- at-threshold in the negative lane, signed infinities, the
-- smallest-normal boundary (min-normal-float exact and half-min-normal),
-- and quiet/signaling/negative NaNs. Capture and run with the ordinary
-- pinned native and generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawNarrow #-}
rawNarrow :: Double# -> Float#
rawNarrow x = double2Float# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# w) = case rawNarrow
    (castWord64ToDouble# (wordToWord64# w)) of
  result -> if isTrue# (neFloat# result result)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0000000000000000 -- plus-zero
  ,0x8000000000000000 -- minus-zero
  ,0x3ff0000000000000 -- one
  ,0xbff0000000000000 -- minus-one
  ,0x3fb999999999999a -- tenth-double
  ,0x3ff0000010000000 -- rne-midpoint-even-to-one
  ,0x3ff0000030000000 -- rne-midpoint-even-to-two-ulp
  ,0x3690000000000000 -- half-min-subnormal
  ,0x36a8000000000000 -- three-half-min-subnormal
  ,0x0000000000000001 -- double-min-subnormal
  ,0x7fefffffffffffff -- double-max (overflow to plus-inf)
  ,0xffefffffffffffff -- minus-double-max (overflow to minus-inf)
  ,0x47efffffefffffff -- overflow-below-threshold (max-float)
  ,0x47effffff0000000 -- overflow-at-threshold (plus-inf)
  ,0x47effffff0000001 -- overflow-above-threshold (plus-inf)
  ,0xc7effffff0000000 -- minus-overflow-at-threshold (minus-inf)
  ,0x7ff0000000000000 -- plus-infinity
  ,0xfff0000000000000 -- minus-infinity
  ,0x3810000000000000 -- min-normal-float-exact
  ,0x3800000000000000 -- half-min-normal
  ,0x4004000000000000 -- two-and-half
  ,0x7ff8123456789abc -- nan-payload (class only)
  ,0x7ff0000000000001 -- nan-signaling (class only)
  ,0xfff8123456789abc -- nan-negative (class only)
  ]
