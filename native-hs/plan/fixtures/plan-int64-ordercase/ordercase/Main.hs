{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: each worker must retain an ORIGINAL signed Int64# comparison
-- case (1#/DEFAULT alternatives over ltInt64#/leInt64#/gtInt64#/geInt64#) with
-- direct Int64# arithmetic tails. Fresh native stdout is the independent
-- oracle; no golden is stored here. Capture is UNRUN: if the pinned frontend
-- does not emit a shape above, abandon that shape rather than rewriting
-- source or capture to manufacture admission.
module Main where

import GHC.Exts (Int64#,
  plusInt64#, subInt64#, timesInt64#,
  ltInt64#, leInt64#, gtInt64#, geInt64#)
import GHC.Int (Int64 (I64#))

{-# NOINLINE rawLtCase64 #-}
rawLtCase64 :: Int64# -> Int64# -> Int64#
rawLtCase64 x y = case ltInt64# x y of 1# -> plusInt64# x y; _ -> subInt64# x y

{-# NOINLINE rawLeCase64 #-}
rawLeCase64 :: Int64# -> Int64# -> Int64#
rawLeCase64 x y = case leInt64# x y of 1# -> subInt64# x y; _ -> timesInt64# x y

{-# NOINLINE rawGtCase64 #-}
rawGtCase64 :: Int64# -> Int64# -> Int64#
rawGtCase64 x y = case gtInt64# x y of 1# -> timesInt64# y x; _ -> plusInt64# x y

{-# NOINLINE rawGeCase64 #-}
rawGeCase64 :: Int64# -> Int64# -> Int64#
rawGeCase64 x y = case geInt64# x y of 1# -> subInt64# x y; _ -> plusInt64# y x

ltCase64, leCase64, gtCase64, geCase64 :: Int64 -> Int64 -> Int64
ltCase64 (I64# x) (I64# y) = I64# (rawLtCase64 x y)
leCase64 (I64# x) (I64# y) = I64# (rawLeCase64 x y)
gtCase64 (I64# x) (I64# y) = I64# (rawGtCase64 x y)
geCase64 (I64# x) (I64# y) = I64# (rawGeCase64 x y)

-- Twelve input pairs per operation; later native stdout defines all 48 rows.
-- Includes signed edges where an unsigned reading would disagree.
pairs :: [(Int64, Int64)]
pairs = [(0, 0), (minBound, maxBound), (maxBound, minBound),
  (minBound, minBound), (maxBound, maxBound),
  (minBound, -1), (-1, minBound),
  (maxBound, 1), (1, maxBound),
  (0, -1), (-1, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [ltCase64, leCase64, gtCase64, geCase64]
