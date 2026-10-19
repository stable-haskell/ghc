-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct single-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: sqrtDouble# (GHC SqrtDoubleOp), the Double-lane square
-- root operator. This is the sqrt analogue of the plan-fp-divide /##
-- shape: a closed NOINLINE worker of exactly one ordered Double#
-- formal with one direct primop application in the body.
-- sqrtDouble# is a unary one-word-slot pure primop; IEEE-754 square root
-- is correctly rounded once with round-to-nearest-even on the exact
-- value. Each line below prints the binary64 result bits, or the single
-- token "NaN" when the result is NaN. NaN payload and sign bits are NOT
-- asserted: NaN inputs check the self-inequality class only, never bit
-- equality.
--
-- Program input-edge contract: main below exercises exactly the listed
-- input words, covering signed zeros, min/max subnormals, normal bounds
-- (min-normal, min-normal-plus-ulp, largest-below-one), perfect squares
-- (quarter, one, four, nine), nonperfect normals (half, two, ten,
-- one-plus-ulp), double-max finite, plus-infinity, negative finites
-- (minus-one, minus-two, minus-max), minus-infinity, and quiet/signaling
-- negative NaNs. Capture and run with the ordinary
-- pinned native and generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSqrt #-}
rawSqrt :: Double# -> Double#
rawSqrt x = sqrtDouble# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# w) = case rawSqrt
    (castWord64ToDouble# (wordToWord64# w)) of
  result -> if isTrue# (result /=## result)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0000000000000000 -- plus-zero
  ,0x8000000000000000 -- minus-zero
  ,0x0000000000000001 -- min-subnormal
  ,0x000FFFFFFFFFFFFF -- max-subnormal
  ,0x0010000000000000 -- min-normal
  ,0x0010000000000001 -- min-normal-plus-ulp
  ,0x3FEFFFFFFFFFFFFF -- largest-below-one
  ,0x3FD0000000000000 -- quarter (perfect square)
  ,0x3FF0000000000000 -- one (perfect square)
  ,0x4010000000000000 -- four (perfect square)
  ,0x4022000000000000 -- nine (perfect square)
  ,0x3FE0000000000000 -- half (nonperfect)
  ,0x4000000000000000 -- two (nonperfect)
  ,0x4024000000000000 -- ten (nonperfect)
  ,0x3FF0000000000001 -- one-plus-ulp (nonperfect)
  ,0x7FEFFFFFFFFFFFFF -- double-max finite
  ,0x7FF0000000000000 -- plus-infinity
  ,0xBFF0000000000000 -- minus-one (negative finite)
  ,0xC000000000000000 -- minus-two (negative finite)
  ,0xFFEFFFFFFFFFFFFF -- minus-max finite (negative finite)
  ,0xFFF0000000000000 -- minus-infinity
  ,0x7FF8123456789ABC -- nan-payload (class only)
  ,0x7FF0000000000001 -- nan-signaling (class only)
  ,0xFFF8123456789ABC -- nan-negative (class only)
  ]
