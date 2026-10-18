{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: each worker must retain an ORIGINAL unsigned Word64#
-- equality case (1#/DEFAULT alternatives over eqWord64#/neWord64#)
-- with direct Word64# arithmetic tails.
-- Fresh native stdout is the independent oracle; no golden is stored here.
-- Capture is UNRUN: if the pinned frontend does not emit a shape above,
-- abandon that shape rather than rewriting source or capture to
-- manufacture admission.
module Main where

import GHC.Exts (Word64#,
  plusWord64#, subWord64#, timesWord64#,
  eqWord64#, neWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawEqCaseW64 #-}
rawEqCaseW64 :: Word64# -> Word64# -> Word64#
rawEqCaseW64 x y = case eqWord64# x y of 1# -> plusWord64# x y; _ -> subWord64# x y

{-# NOINLINE rawNeCaseW64 #-}
rawNeCaseW64 :: Word64# -> Word64# -> Word64#
rawNeCaseW64 x y = case neWord64# x y of 1# -> subWord64# x y; _ -> timesWord64# x y

eqCaseW64, neCaseW64 :: Word64 -> Word64 -> Word64
eqCaseW64 (W64# x) (W64# y) = W64# (rawEqCaseW64 x y)
neCaseW64 (W64# x) (W64# y) = W64# (rawNeCaseW64 x y)

-- Twelve input pairs per operation; later native stdout defines all 24 rows.
-- Includes equal pairs, zero, and both sides of the high bit.
pairs :: [(Word64, Word64)]
pairs = [(0, 0), (maxBound, maxBound), (5, 5), (7, 7), (0, 1), (1, 0),
  (0, maxBound), (maxBound, 0), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775808),
  (9223372036854775808, 9223372036854775807)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [eqCaseW64, neCaseW64]
