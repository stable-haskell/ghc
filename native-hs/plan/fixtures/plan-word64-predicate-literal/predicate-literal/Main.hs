{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source for later pinned capture/native/JAR differential. UNRUN.
-- Shape BET: seven closed unary direct Word64# predicates with one literal,
-- literals in both operand positions, high-bit unsigned boundaries.
-- Word64# has no bare source literal spelling, so each literal is written
-- wordToWord64# n## (known-compiling: corpus P03Wide64 uses wordToWord64#
-- 5##); the BET is that the pinned simplifier folds the conversion to a
-- direct number/word64 literal operand. If capture instead shows a cast/app
-- operand, a second formal, or any other body, that shape is ABANDONED.
-- Keep this source unchanged when capture decides whether that shape exists;
-- do not add a spare formal, rewrite JSTG, or guess exported worker names.
module Main (main) where

import GHC.Exts (Int (I#), Int#, Word64#,
  eqWord64#, neWord64#, ltWord64#, leWord64#, gtWord64#, geWord64#,
  wordToWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawEqLitW64 #-}
rawEqLitW64 :: Word64# -> Int#
rawEqLitW64 x = eqWord64# x (wordToWord64# 18446744073709551615##)

{-# NOINLINE rawNeLitW64 #-}
rawNeLitW64 :: Word64# -> Int#
rawNeLitW64 x = neWord64# (wordToWord64# 0##) x

{-# NOINLINE rawLtLitW64 #-}
rawLtLitW64 :: Word64# -> Int#
rawLtLitW64 x = ltWord64# x (wordToWord64# 9223372036854775808##)

{-# NOINLINE rawLeLitW64 #-}
rawLeLitW64 :: Word64# -> Int#
rawLeLitW64 x = leWord64# (wordToWord64# 9223372036854775808##) x

{-# NOINLINE rawGtLitW64 #-}
rawGtLitW64 :: Word64# -> Int#
rawGtLitW64 x = gtWord64# x (wordToWord64# 9223372036854775807##)

{-# NOINLINE rawGeLitW64 #-}
rawGeLitW64 :: Word64# -> Int#
rawGeLitW64 x = geWord64# x (wordToWord64# 9223372036854775807##)

{-# NOINLINE rawGeLitW64Left #-}
rawGeLitW64Left :: Word64# -> Int#
rawGeLitW64Left x = geWord64# (wordToWord64# 9223372036854775808##) x

eqLitW64, neLitW64, ltLitW64, leLitW64, gtLitW64, geLitW64, geLitW64Left :: Word64 -> Word64 -> Int
eqLitW64 (W64# x) _ = I# (rawEqLitW64 x)
neLitW64 (W64# x) _ = I# (rawNeLitW64 x)
ltLitW64 (W64# x) _ = I# (rawLtLitW64 x)
leLitW64 _ (W64# y) = I# (rawLeLitW64 y)
gtLitW64 (W64# x) _ = I# (rawGtLitW64 x)
geLitW64 (W64# x) _ = I# (rawGeLitW64 x)
geLitW64Left _ (W64# y) = I# (rawGeLitW64Left y)

-- Twelve inputs per operation; later native stdout defines all eighty-four rows.
-- Includes unsigned/signed disagreements on both sides of the high bit and
-- both literal positions (neWord64#/leWord64#/geWord64#-left take the literal on the left).
inputs :: [Word64]
inputs = [0, 1, 2, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0xaaaaaaaaaaaaaaaa,
  0x5555555555555555, 0x0123456789abcdef]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\x -> print (operation x 91)) inputs)
  [eqLitW64, neLitW64, ltLitW64, leLitW64, gtLitW64, geLitW64, geLitW64Left]
