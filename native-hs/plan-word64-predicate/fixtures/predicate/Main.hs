{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original capture/native differential source, no stored output golden.
-- Fresh pinned export must retain the ORIGINAL direct binary comparison op,
-- two primitive Word64# formals and exact closure/op result reps. Otherwise
-- unsupported; never rewrite the source or JSTG to force the shape.
-- Capture and native/JAR differential are UNRUN: this file is future
-- capture input only. Abandon (never synthesize) any worker shape the
-- pinned frontend does not actually emit.
module Main where

import GHC.Exts (Int (I#), Int#, Word64#,
  eqWord64#, geWord64#, gtWord64#, leWord64#, ltWord64#, neWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawEqWord64 #-}
rawEqWord64 :: Word64# -> Word64# -> Int#
rawEqWord64 x y = eqWord64# x y

{-# NOINLINE rawNeWord64 #-}
rawNeWord64 :: Word64# -> Word64# -> Int#
rawNeWord64 x y = neWord64# x y

{-# NOINLINE rawLtWord64 #-}
rawLtWord64 :: Word64# -> Word64# -> Int#
rawLtWord64 x y = ltWord64# x y

{-# NOINLINE rawLeWord64 #-}
rawLeWord64 :: Word64# -> Word64# -> Int#
rawLeWord64 x y = leWord64# x y

{-# NOINLINE rawGtWord64 #-}
rawGtWord64 :: Word64# -> Word64# -> Int#
rawGtWord64 x y = gtWord64# x y

{-# NOINLINE rawGeWord64 #-}
rawGeWord64 :: Word64# -> Word64# -> Int#
rawGeWord64 x y = geWord64# x y

eqWord64, neWord64, ltWord64, leWord64, gtWord64, geWord64 :: Word64 -> Word64 -> Int
eqWord64 (W64# x) (W64# y) = I# (rawEqWord64 x y)
neWord64 (W64# x) (W64# y) = I# (rawNeWord64 x y)
ltWord64 (W64# x) (W64# y) = I# (rawLtWord64 x y)
leWord64 (W64# x) (W64# y) = I# (rawLeWord64 x y)
gtWord64 (W64# x) (W64# y) = I# (rawGtWord64 x y)
geWord64 (W64# x) (W64# y) = I# (rawGeWord64 x y)

-- Input pairs per operation; later native stdout defines all rows.
-- Includes unsigned/signed disagreements on both sides of the high bit.
pairs :: [(Word64, Word64)]
pairs = [(0, 0), (maxBound, maxBound), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (9223372036854775808, 9223372036854775808), (0, maxBound), (maxBound, 0),
  (0, 9223372036854775808), (9223372036854775808, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [eqWord64, neWord64, ltWord64, leWord64, gtWord64, geWord64]
