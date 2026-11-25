{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Real pinned-GHC capture/native differential fixture, no output golden.
-- Select each raw worker separately through the existing whole-method plan
-- route. Pinned export must retain the original direct Char# primop, two
-- word formals, and int type_reps/result_reps. Otherwise this shape is
-- unsupported; do not rewrite the source/capture to manufacture admission.
module Main where

import GHC.Exts (Char (C#), Char#, Int (I#), Int#,
  gtChar#, geChar#, eqChar#, neChar#, ltChar#, leChar#)

{-# NOINLINE rawLtC #-}
rawLtC :: Char# -> Char# -> Int#
rawLtC x y = ltChar# x y

{-# NOINLINE rawLeC #-}
rawLeC :: Char# -> Char# -> Int#
rawLeC x y = leChar# x y

{-# NOINLINE rawGtC #-}
rawGtC :: Char# -> Char# -> Int#
rawGtC x y = gtChar# x y

{-# NOINLINE rawGeC #-}
rawGeC :: Char# -> Char# -> Int#
rawGeC x y = geChar# x y

{-# NOINLINE rawEqC #-}
rawEqC :: Char# -> Char# -> Int#
rawEqC x y = eqChar# x y

{-# NOINLINE rawNeC #-}
rawNeC :: Char# -> Char# -> Int#
rawNeC x y = neChar# x y

ltC, leC, gtC, geC, eqC, neC :: Char -> Char -> Int
ltC (C# x) (C# y) = I# (rawLtC x y)
leC (C# x) (C# y) = I# (rawLeC x y)
gtC (C# x) (C# y) = I# (rawGtC x y)
geC (C# x) (C# y) = I# (rawGeC x y)
eqC (C# x) (C# y) = I# (rawEqC x y)
neC (C# x) (C# y) = I# (rawNeC x y)

-- NUL/ASCII/Latin-1/BMP/supplementary/max-Unicode edges; later native
-- stdout defines all rows. Unsigned order agrees with code-point order.
pairs :: [(Char, Char)]
pairs =
  [(toEnum 0, toEnum 0), (toEnum 0, toEnum 65),
   (toEnum 65, toEnum 0), (toEnum 0x7F, toEnum 0x80),
   (toEnum 0x80, toEnum 0x7F), (toEnum 0xFF, toEnum 0x100),
   (toEnum 0x7FF, toEnum 0x800), (toEnum 0xFFFF, toEnum 0x10000),
   (toEnum 0x10000, toEnum 0xFFFF), (toEnum 0x10000, toEnum 0x10FFFF),
   (toEnum 0x10FFFF, toEnum 0x10000), (toEnum 0x10FFFF, toEnum 0x10FFFF)]

main :: IO ()
main = mapM_ (\(x, y) -> mapM_ print
  [ltC x y, leC x y, gtC x y, geC x y, eqC x y, neC x y]) pairs
