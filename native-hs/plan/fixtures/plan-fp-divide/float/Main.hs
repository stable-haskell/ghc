-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct two-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: divideFloat# (GHC.Exts FloatDivOp), the Float-lane
-- divide operator. This is the divide analogue of the plan-float-add
-- plusFloat# shape: a closed NOINLINE worker of exactly two ordered
-- Float# formals with one direct primop application in the body.
--
-- Native scalar IEEE-754 binary32 oracle notes (not stored in this file;
-- to be captured by running the pinned native path):
--   * Single rounding, round-to-nearest-even on the exact quotient.
--   * Signed-zero quotients follow the sign rule: like signs give +0,
--     unlike signs give -0 (zero divided by finite nonzero, finite
--     divided by infinity).
--   * Finite divided by zero yields correctly signed infinity;
--     zero divided by zero is invalid and yields NaN.
--   * Finite-operand overflow (including large-finite divided by small
--     finite) yields correctly signed infinity.
--   * Underflow yields a subnormal or signed zero per the native path.
--   * Infinity divided by infinity (any sign combination) is invalid and
--     yields NaN; infinity divided by finite nonzero or zero yields
--     signed infinity.
--   * A NaN operand yields NaN (sign/payload per the native path;
--     signaling inputs are quieted and no signaling-NaN payload
--     preservation is claimed, per ADR 0028).
--
-- Program input-edge contract: main below exercises exactly the listed
-- (leftBits, rightBits) pairs, covering every edge class in both operand
-- positions where order or sign matters: invalid zero-divided-by-zero in
-- all four sign combinations, unit and sign-reversed finite quotients,
-- signed-zero results (zero over finite, finite over infinity),
-- signed-infinity results (finite over zero, infinity over finite),
-- subnormal underflow (min subnormal over one, min subnormal over two,
-- min normal over two), normal-lane quotients, finite overflow to
-- infinity via division by one half, infinity quotients, the invalid
-- infinity-divided-by-infinity cases in all orders, finite-divided-by-
-- infinity, quiet-NaN first and second, signaling-NaN first and second,
-- and subnormal divided by negative-subnormal. Each line prints
-- the zero-extended binary32 result bits, or the single token "NaN"
-- when the result is NaN. Capture and run with the ordinary pinned
-- native and generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawDiv #-}
rawDiv :: Float# -> Float# -> Float#
rawDiv x y = divideFloat# x y

{-# NOINLINE observe #-}
observe :: (Word, Word) -> String
observe (W# left, W# right) = case rawDiv
    (castWord32ToFloat# (wordToWord32# left))
    (castWord32ToFloat# (wordToWord32# right)) of
  result -> if isTrue# (neFloat# result result)
    then "NaN"
    else show (W# (word32ToWord# (castFloatToWord32# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [(0x0,0x0)
  ,(0x0,0x80000000)
  ,(0x80000000,0x0)
  ,(0x80000000,0x80000000)
  ,(0x3f800000,0x40000000)
  ,(0x40000000,0x3f800000)
  ,(0xbf800000,0x40000000)
  ,(0x40000000,0xbf800000)
  ,(0x3f800000,0x3f800000)
  ,(0xbf800000,0xbf800000)
  ,(0x0,0x3f800000)
  ,(0x80000000,0x3f800000)
  ,(0x3f800000,0x0)
  ,(0x3f800000,0x80000000)
  ,(0x1,0x3f800000)
  ,(0x1,0x40000000)
  ,(0x800000,0x3f800000)
  ,(0x800000,0x40000000)
  ,(0x3f800000,0x7f800000)
  ,(0xbf800000,0x7f800000)
  ,(0x7f800000,0x3f800000)
  ,(0x7f800000,0xbf800000)
  ,(0x7f800000,0x7f800000)
  ,(0x7f800000,0xff800000)
  ,(0xff800000,0x7f800000)
  ,(0x7f800000,0x0)
  ,(0x0,0xff800000)
  ,(0x7f7fffff,0x3f000000)
  ,(0xff7fffff,0x3f000000)
  ,(0x7fc12345,0x3f800000)
  ,(0x3f800000,0xffc12345)
  ,(0x7f800001,0x3f800000)
  ,(0x3f800000,0xff800001)
  ,(0x1,0x80000001)]
