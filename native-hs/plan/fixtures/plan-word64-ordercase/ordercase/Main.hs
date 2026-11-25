{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: each worker must retain an ORIGINAL unsigned Word64#
-- comparison case (1#/DEFAULT alternatives over ltWord64#/leWord64#/
-- gtWord64#/geWord64#) with direct Word64# arithmetic tails.
-- Fresh native stdout is the independent oracle; no golden is stored here.
-- Capture is UNRUN: if the pinned frontend does not emit a shape above,
-- abandon that shape rather than rewriting source or capture to
-- manufacture admission.
module Main where

import GHC.Exts (Word64#,
  plusWord64#, subWord64#, timesWord64#,
  ltWord64#, leWord64#, gtWord64#, geWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawLtCaseW64 #-}
rawLtCaseW64 :: Word64# -> Word64# -> Word64#
rawLtCaseW64 x y = case ltWord64# x y of 1# -> plusWord64# x y; _ -> subWord64# x y

{-# NOINLINE rawLeCaseW64 #-}
rawLeCaseW64 :: Word64# -> Word64# -> Word64#
rawLeCaseW64 x y = case leWord64# x y of 1# -> subWord64# x y; _ -> timesWord64# x y

{-# NOINLINE rawGtCaseW64 #-}
rawGtCaseW64 :: Word64# -> Word64# -> Word64#
rawGtCaseW64 x y = case gtWord64# x y of 1# -> timesWord64# y x; _ -> plusWord64# x y

{-# NOINLINE rawGeCaseW64 #-}
rawGeCaseW64 :: Word64# -> Word64# -> Word64#
rawGeCaseW64 x y = case geWord64# x y of 1# -> subWord64# x 1##; _ -> plusWord64# x y

ltCaseW64, leCaseW64, gtCaseW64, geCaseW64 :: Word64 -> Word64 -> Word64
ltCaseW64 (W64# x) (W64# y) = W64# (rawLtCaseW64 x y)
leCaseW64 (W64# x) (W64# y) = W64# (rawLeCaseW64 x y)
gtCaseW64 (W64# x) (W64# y) = W64# (rawGtCaseW64 x y)
geCaseW64 (W64# x) (W64# y) = W64# (rawGeCaseW64 x y)

-- Twelve input pairs per operation; later native stdout defines all 48 rows.
-- Includes unsigned/signed disagreements on both sides of the high bit.
pairs :: [(Word64, Word64)]
pairs = [(0, 0), (maxBound, maxBound), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (9223372036854775808, 9223372036854775808), (0, maxBound), (maxBound, 0),
  (0, 1), (1, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [ltCaseW64, leCaseW64, gtCaseW64, geCaseW64]
