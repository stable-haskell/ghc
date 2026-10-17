{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source for later pinned capture/native/JAR differential. UNRUN.
-- Shape BET: seven closed unary direct Word# predicates with one literal,
-- literals in both operand positions, high-bit unsigned boundaries.
-- Keep this source unchanged when capture decides whether that shape exists;
-- do not add a spare formal, rewrite JSTG, or guess exported worker names.
module Main (main) where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#,
  eqWord#, neWord#, ltWord#, leWord#, gtWord#, geWord#)

{-# NOINLINE rawEqLitW #-}
rawEqLitW :: Word# -> Int#
rawEqLitW x = eqWord# x 18446744073709551615##

{-# NOINLINE rawNeLitW #-}
rawNeLitW :: Word# -> Int#
rawNeLitW x = neWord# 0## x

{-# NOINLINE rawLtLitW #-}
rawLtLitW :: Word# -> Int#
rawLtLitW x = ltWord# x 9223372036854775808##

{-# NOINLINE rawLeLitW #-}
rawLeLitW :: Word# -> Int#
rawLeLitW x = leWord# 9223372036854775808## x

{-# NOINLINE rawGtLitW #-}
rawGtLitW :: Word# -> Int#
rawGtLitW x = gtWord# x 9223372036854775807##

{-# NOINLINE rawGeLitW #-}
rawGeLitW :: Word# -> Int#
rawGeLitW x = geWord# x 9223372036854775807##

{-# NOINLINE rawGeLitWLeft #-}
rawGeLitWLeft :: Word# -> Int#
rawGeLitWLeft x = geWord# 9223372036854775808## x

eqLitW, neLitW, ltLitW, leLitW, gtLitW, geLitW, geLitWLeft :: Word -> Word -> Int
eqLitW (W# x) _ = I# (rawEqLitW x)
neLitW (W# x) _ = I# (rawNeLitW x)
ltLitW (W# x) _ = I# (rawLtLitW x)
leLitW _ (W# y) = I# (rawLeLitW y)
gtLitW (W# x) _ = I# (rawGtLitW x)
geLitW (W# x) _ = I# (rawGeLitW x)
geLitWLeft _ (W# y) = I# (rawGeLitWLeft y)

-- Twelve inputs per operation; later native stdout defines all eighty-four rows.
-- Includes unsigned/signed disagreements on both sides of the high bit and
-- both literal positions (neWord#/leWord#/geWord#-left take the literal on the left).
inputs :: [Word]
inputs = [0, 1, 2, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0xaaaaaaaaaaaaaaaa,
  0x5555555555555555, 0x0123456789abcdef]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\x -> print (operation x 91)) inputs)
  [eqLitW, neLitW, ltLitW, leLitW, gtLitW, geLitW, geLitWLeft]
