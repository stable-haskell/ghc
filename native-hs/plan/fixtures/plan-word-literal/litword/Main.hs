{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh capture/native differential fixture, not an expected-output oracle.
-- Actual pinned export must retain each original direct literal Word# primitive,
-- two word formals and type_reps [word] before this family is qualified.
-- Each operation necessarily leaves one formal unused. If pinned -O1 drops
-- it or changes the direct operation, report this shape unsupported; never
-- synthesize a spare argument or rewrite the capture to force admission.
module Main where

import GHC.Exts (Word (W#), Word#, plusWord#, minusWord#, timesWord#)

{-# NOINLINE rawLitAdd #-}
rawLitAdd :: Word# -> Word# -> Word#
rawLitAdd x _y = plusWord# x 9223372036854775808##

{-# NOINLINE rawLitSub #-}
rawLitSub :: Word# -> Word# -> Word#
rawLitSub _x y = minusWord# 18446744073709551615## y

{-# NOINLINE rawLitMul #-}
rawLitMul :: Word# -> Word# -> Word#
rawLitMul x _y = timesWord# x 3##

add, sub, mul :: Word -> Word -> Word
add (W# x) (W# y) = W# (rawLitAdd x y)
sub (W# x) (W# y) = W# (rawLitSub x y)
mul (W# x) (W# y) = W# (rawLitMul x y)

-- 64-bit wrap, high bit, order and repeated inputs. Keep all 36 decimal
-- output lines from a later independent pinned-native execution unchanged.
pairs :: [(Word, Word)]
pairs = [(0, 0), (0, maxBound), (maxBound, 0), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775808), (9223372036854775808, 1),
  (1, 9223372036854775808), (9223372036854775808, maxBound),
  (maxBound, 9223372036854775808), (7, 2), (2, 7)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [add, sub, mul]
