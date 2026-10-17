{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original fresh-capture/native differential source, no output golden.
-- Qualification requires ORIGINAL direct and#/or#/xor#, two ordered Word#
-- formals and closure/op result [word]. Do not rewrite source/export to fit.
module Main where

import GHC.Exts (Word (W#), Word#, and#, or#, xor#)

{-# NOINLINE rawAndW #-}
rawAndW :: Word# -> Word# -> Word#
rawAndW x y = and# x y

{-# NOINLINE rawOrW #-}
rawOrW :: Word# -> Word# -> Word#
rawOrW x y = or# x y

{-# NOINLINE rawXorW #-}
rawXorW :: Word# -> Word# -> Word#
rawXorW x y = xor# x y

andW, orW, xorW :: Word -> Word -> Word
andW (W# x) (W# y) = W# (rawAndW x y)
orW (W# x) (W# y) = W# (rawOrW x y)
xorW (W# x) (W# y) = W# (rawXorW x y)

-- Thirty-six future decimal observations come from independent native GHC.
pairs :: [(Word, Word)]
pairs = [(0, 0), (0, maxBound), (maxBound, 0), (maxBound, maxBound),
  (maxBound, 1), (1, maxBound), (9223372036854775808, 9223372036854775808),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (0xaaaaaaaaaaaaaaaa, 0x5555555555555555), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [andW, orW, xorW]
