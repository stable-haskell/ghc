{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh capture/native differential fixture, not an expected-output oracle.
-- Actual pinned export must retain each original direct Word# primitive,
-- two word formals and type_reps [word] before this family is qualified.
module Main where

import GHC.Exts (Word (W#), Word#, plusWord#, minusWord#, timesWord#)

{-# NOINLINE rawWordAdd #-}
rawWordAdd :: Word# -> Word# -> Word#
rawWordAdd x y = plusWord# x y

{-# NOINLINE rawWordSub #-}
rawWordSub :: Word# -> Word# -> Word#
rawWordSub x y = minusWord# x y

{-# NOINLINE rawWordMul #-}
rawWordMul :: Word# -> Word# -> Word#
rawWordMul x y = timesWord# x y

add, sub, mul :: Word -> Word -> Word
add (W# x) (W# y) = W# (rawWordAdd x y)
sub (W# x) (W# y) = W# (rawWordSub x y)
mul (W# x) (W# y) = W# (rawWordMul x y)

-- 64-bit wrap, high bit, order and repeated inputs. Keep all 36 decimal
-- output lines from a later independent pinned-native execution unchanged.
pairs :: [(Word, Word)]
pairs = [(0, 0), (0, maxBound), (maxBound, 0), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775808), (9223372036854775808, 1),
  (1, 9223372036854775808), (9223372036854775808, maxBound),
  (maxBound, 9223372036854775808), (7, 2), (2, 7)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [add, sub, mul]
