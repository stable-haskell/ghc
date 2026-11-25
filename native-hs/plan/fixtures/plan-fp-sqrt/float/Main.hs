-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct single-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: sqrtFloat# (GHC SqrtFloatOp), the Float-lane square root
-- operator. This is the sqrt analogue of the plan-fp-convert narrow
-- shape: a closed NOINLINE worker of exactly one ordered Float# formal
-- with one direct primop application in the body.
-- sqrtFloat# is a unary one-word-slot pure primop; IEEE-754 square root
-- is correctly rounded once with round-to-nearest-even on the exact
-- value. Each line below prints the zero-extended binary32 result bits,
-- or the single token "NaN" when the result is NaN. NaN payload and sign
-- bits are NOT asserted: NaN inputs check the self-inequality class
-- only, never bit equality.
--
-- Program input-edge contract: main below exercises exactly the listed
-- input words, covering signed zeros, min/max subnormals, normal bounds
-- (min-normal, min-normal-plus-ulp, largest-below-one), perfect squares
-- (quarter, one, four, nine), nonperfect normals (half, two, ten,
-- one-plus-ulp), float-max finite, plus-infinity, negative finites
-- (minus-one, minus-two, minus-max), minus-infinity, and
-- quiet/signaling/negative
-- NaNs. Capture and run with the ordinary pinned native and
-- generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawSqrt #-}
rawSqrt :: Float# -> Float#
rawSqrt x = sqrtFloat# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# w) = case rawSqrt
    (castWord32ToFloat# (wordToWord32# w)) of
  result -> if isTrue# (neFloat# result result)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x00000000 -- plus-zero
  ,0x80000000 -- minus-zero
  ,0x00000001 -- min-subnormal
  ,0x007FFFFF -- max-subnormal
  ,0x00800000 -- min-normal
  ,0x00800001 -- min-normal-plus-ulp
  ,0x3F7FFFFF -- largest-below-one
  ,0x3E800000 -- quarter (perfect square)
  ,0x3F800000 -- one (perfect square)
  ,0x40800000 -- four (perfect square)
  ,0x41100000 -- nine (perfect square)
  ,0x3F000000 -- half (nonperfect)
  ,0x40000000 -- two (nonperfect)
  ,0x41200000 -- ten (nonperfect)
  ,0x3F800001 -- one-plus-ulp (nonperfect)
  ,0x7F7FFFFF -- float-max finite
  ,0x7F800000 -- plus-infinity
  ,0xBF800000 -- minus-one (negative finite)
  ,0xC0000000 -- minus-two (negative finite)
  ,0xFF7FFFFF -- minus-max finite (negative finite)
  ,0xFF800000 -- minus-infinity
  ,0x7FC12345 -- nan-payload (class only)
  ,0x7F800001 -- nan-signaling (class only)
  ,0xFFC12345 -- nan-negative (class only)
  ]
