{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- plusInt64#/subInt64#/timesInt64# bodies and actual producer identities are
-- capture conditions, and fresh independent native/JAR outputs belong to a
-- later run. Capture, native execution and JAR differential are UNRUN.
--
-- Producer note: the literal operands below are written as intToInt64# over
-- Int# literals, which is valid source by construction. Whether the pinned
-- frontend folds them to canonical Int64 number-literal operands (the shape
-- the unary literal lane admits) is a capture decision; any worker whose
-- captured body is not a direct formal-plus-literal op is abandoned by that
-- lane, never reshaped to fit it.
module Main (main) where

import GHC.Exts (Int64#, intToInt64#, plusInt64#, subInt64#, timesInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawLitAddI64 #-}
rawLitAddI64 :: Int64# -> Int64#
rawLitAddI64 x = plusInt64# x (intToInt64# 3#)

{-# NOINLINE rawLitSubI64 #-}
rawLitSubI64 :: Int64# -> Int64#
rawLitSubI64 x = subInt64# (intToInt64# 9223372036854775807#) x

{-# NOINLINE rawLitMulI64 #-}
rawLitMulI64 :: Int64# -> Int64#
rawLitMulI64 x = timesInt64# x (intToInt64# (-1#))

add, sub, mul :: Int64 -> Int64
add (I64# x) = I64# (rawLitAddI64 x)
sub (I64# x) = I64# (rawLitSubI64 x)
mul (I64# x) = I64# (rawLitMulI64 x)

observe :: Int64 -> IO ()
observe value = do
  print (add value)
  print (sub value)
  print (mul value)

-- Inputs for the later differential run: signs, endpoints and wrap edges.
-- No expected results are recorded here.
main :: IO ()
main = mapM_ observe
  [0, 1, -1, 2, -2, 3, -3, 17, -19,
   9223372036854775807, -9223372036854775808, -9223372036854775807]
