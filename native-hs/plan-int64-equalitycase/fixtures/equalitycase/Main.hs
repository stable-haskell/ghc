{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: each worker must retain an ORIGINAL Int64# equality case
-- (1#/DEFAULT alternatives over eqInt64#/neInt64#) with direct Int64#
-- arithmetic tails. Fresh native stdout is the independent oracle; no golden
-- is stored here. Capture is UNRUN: if the pinned frontend does not emit a
-- shape above, abandon that shape rather than rewriting source or capture to
-- manufacture admission.
module Main where

import GHC.Exts (Int64#,
  plusInt64#, subInt64#, timesInt64#,
  eqInt64#, neInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawEqCase64 #-}
rawEqCase64 :: Int64# -> Int64# -> Int64#
rawEqCase64 x y = case eqInt64# x y of 1# -> plusInt64# x y; _ -> subInt64# x y

{-# NOINLINE rawNeCase64 #-}
rawNeCase64 :: Int64# -> Int64# -> Int64#
rawNeCase64 x y = case neInt64# x y of 1# -> subInt64# x y; _ -> timesInt64# x y

eqCase64, neCase64 :: Int64 -> Int64 -> Int64
eqCase64 (I64# x) (I64# y) = I64# (rawEqCase64 x y)
neCase64 (I64# x) (I64# y) = I64# (rawNeCase64 x y)

-- Twelve input pairs per operation; later native stdout defines all 24 rows.
-- Includes minBound/maxBound/equal pairs.
pairs :: [(Int64, Int64)]
pairs = [(0, 0), (minBound, maxBound), (maxBound, minBound),
  (minBound, minBound), (maxBound, maxBound),
  (minBound, -1), (-1, minBound),
  (maxBound, 1), (1, maxBound),
  (0, -1), (-1, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [eqCase64, neCase64]
