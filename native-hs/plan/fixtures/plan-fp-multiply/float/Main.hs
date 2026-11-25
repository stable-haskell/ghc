-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct two-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: timesFloat# (GHC.Exts FloatMulOp), the Float-lane
-- multiply operator. This is the multiply analogue of the plan-float-add
-- plusFloat# shape: a closed NOINLINE worker of exactly two ordered
-- Float# formals with one direct primop application in the body.
--
-- Native scalar IEEE-754 binary32 oracle notes (not stored in this file;
-- to be captured by running the pinned native path):
--   * Single rounding, round-to-nearest-even on the exact product.
--   * Signed-zero products follow the sign rule: like signs give +0,
--     unlike signs give -0.
--   * Finite-operand overflow yields correctly signed infinity.
--   * Underflow yields a subnormal or signed zero per the native path.
--   * Infinity times zero (either order, either zero sign) is invalid and
--     yields NaN; infinity times finite nonzero yields signed infinity.
--   * A NaN operand yields NaN (sign/payload per the native path;
--     signaling inputs are quieted and no signaling-NaN payload
--     preservation is claimed, per ADR 0028).
--
-- Program input-edge contract: main below exercises exactly the listed
-- (leftBits, rightBits) pairs, covering every edge class in both operand
-- positions where order or sign matters: signed-zero products, unit and
-- sign-reversed finite products, subnormal underflow (min subnormal
-- squared, min subnormal times min normal), normal-lane products,
-- finite overflow to infinity, infinity products, the invalid
-- infinity-times-zero cases in both orders, finite-times-infinity,
-- quiet-NaN first and second, signaling-NaN first and second, NaN
-- times NaN, and subnormal times negative-subnormal. Each line prints
-- the zero-extended binary32 result bits, or the single token "NaN"
-- when the result is NaN. Capture and run with the ordinary pinned
-- native and generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawMul #-}
rawMul :: Float# -> Float# -> Float#
rawMul x y = timesFloat# x y

{-# NOINLINE observe #-}
observe :: (Word, Word) -> String
observe (W# left, W# right) = case rawMul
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
  ,(0x1,0x1)
  ,(0x1,0x3f800000)
  ,(0x7fffff,0x40000000)
  ,(0x800000,0x800000)
  ,(0x1,0x800000)
  ,(0x4b800000,0x3f800000)
  ,(0x4b800001,0x40000000)
  ,(0xcb800000,0xbf800000)
  ,(0x7f7fffff,0x40000000)
  ,(0x7f7fffff,0x7f7fffff)
  ,(0xff7fffff,0x7f7fffff)
  ,(0x7f800000,0x7f800000)
  ,(0x7f800000,0xff800000)
  ,(0xff800000,0x7f800000)
  ,(0x7f800000,0x0)
  ,(0x0,0xff800000)
  ,(0x3f800000,0x7f800000)
  ,(0x7fc12345,0x3f800000)
  ,(0x3f800000,0xffc12345)
  ,(0x7f800001,0x3f800000)
  ,(0x3f800000,0xff800001)
  ,(0x7fc12345,0x7f800001)
  ,(0xffc12345,0xff800001)
  ,(0x1,0x80000001)]
