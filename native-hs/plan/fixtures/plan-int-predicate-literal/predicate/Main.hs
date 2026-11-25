{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source for later pinned capture/native/JAR differential; no golden.
-- Actual direct original-op unary shapes are capture conditions. Optimized
-- wrappers/other operators remain unsupported; never rewrite or relabel JSTG.
module Main where

import GHC.Exts (Int (I#), Int#, (<#), (<=#), (>#), (>=#), (==#), (/=#))

{-# NOINLINE rawLtLitI #-}
rawLtLitI :: Int# -> Int#
rawLtLitI x = x <# 3#
{-# NOINLINE rawLeLitI #-}
rawLeLitI :: Int# -> Int#
rawLeLitI x = (-3#) <=# x
{-# NOINLINE rawGtLitI #-}
rawGtLitI :: Int# -> Int#
rawGtLitI x = x ># 3#
{-# NOINLINE rawGeLitI #-}
rawGeLitI :: Int# -> Int#
rawGeLitI x = (-3#) >=# x
{-# NOINLINE rawEqLitI #-}
rawEqLitI :: Int# -> Int#
rawEqLitI x = x ==# (-3#)
{-# NOINLINE rawNeLitI #-}
rawNeLitI :: Int# -> Int#
rawNeLitI x = 3# /=# x

ltLitI, leLitI, gtLitI, geLitI, eqLitI, neLitI :: Int -> Int
ltLitI (I# x) = I# (rawLtLitI x)
leLitI (I# x) = I# (rawLeLitI x)
gtLitI (I# x) = I# (rawGtLitI x)
geLitI (I# x) = I# (rawGeLitI x)
eqLitI (I# x) = I# (rawEqLitI x)
neLitI (I# x) = I# (rawNeLitI x)

inputs :: [Int]
inputs = [0, 1, -1, 2, 3, 4, -2, -3, -4, minBound, minBound + 1, maxBound]

-- 72 original observations; independent native GHC defines expected bytes.
main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs)
  [ltLitI, leLitI, gtLitI, geLitI, eqLitI, neLitI]
