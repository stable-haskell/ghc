-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct two-formal producer shape remains a capture BET.
-- Non-NaN results print exact bits; NaNs are observed only by class.
-- No stored oracle or raw NaN-composition qualification.
--
-- Pinned primop: *## (GHC DoubleMulOp), the Double-lane multiply
-- operator. This is the multiply analogue of the plan-double-add +##
-- shape: a closed NOINLINE worker of exactly two ordered Double#
-- formals with one direct primop application in the body. A named
-- timesDouble# does not exist in GHC.Exts; like plusDouble# and
-- minusDouble# it is a phantom name, explicitly refused and never
-- admitted (cf. DoubleAdd and FpSubtractCheck).
--
-- Native scalar IEEE-754 binary64 oracle notes (not stored in this file;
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
-- the binary64 result bits, or the single token "NaN" when the result
-- is NaN. Capture and run with the ordinary pinned native and
-- generated-JAR paths; this file stores no oracle.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawMul #-}
rawMul :: Double# -> Double# -> Double#
rawMul x y = x *## y

{-# NOINLINE observe #-}
observe :: (Word, Word) -> String
observe (W# left, W# right) = case rawMul
    (castWord64ToDouble# (wordToWord64# left))
    (castWord64ToDouble# (wordToWord64# right)) of
  result -> if isTrue# (result /=## result)
    then "NaN"
    else show (W# (word64ToWord# (castDoubleToWord64# result)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [(0x0,0x0)
  ,(0x0,0x8000000000000000)
  ,(0x8000000000000000,0x0)
  ,(0x8000000000000000,0x8000000000000000)
  ,(0x3ff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0x4000000000000000)
  ,(0x4000000000000000,0xbff0000000000000)
  ,(0x3ff0000000000000,0x3ff0000000000000)
  ,(0xbff0000000000000,0xbff0000000000000)
  ,(0x1,0x1)
  ,(0x1,0x3ff0000000000000)
  ,(0x000fffffffffffff,0x4000000000000000)
  ,(0x0010000000000000,0x0010000000000000)
  ,(0x1,0x0010000000000000)
  ,(0x4340000000000000,0x3ff0000000000000)
  ,(0x4340000000000001,0x4000000000000000)
  ,(0xc340000000000000,0xbff0000000000000)
  ,(0x7fefffffffffffff,0x4000000000000000)
  ,(0x7fefffffffffffff,0x7fefffffffffffff)
  ,(0xffefffffffffffff,0x7fefffffffffffff)
  ,(0x7ff0000000000000,0x7ff0000000000000)
  ,(0x7ff0000000000000,0xfff0000000000000)
  ,(0xfff0000000000000,0x7ff0000000000000)
  ,(0x7ff0000000000000,0x0)
  ,(0x0,0xfff0000000000000)
  ,(0x3ff0000000000000,0x7ff0000000000000)
  ,(0x7ff8123456789abc,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff8123456789abc)
  ,(0x7ff0000000000001,0x3ff0000000000000)
  ,(0x3ff0000000000000,0xfff0000000000001)
  ,(0x7ff8123456789abc,0x7ff0000000000001)
  ,(0xfff8123456789abc,0xfff0000000000001)
  ,(0x1,0x8000000000000001)]
