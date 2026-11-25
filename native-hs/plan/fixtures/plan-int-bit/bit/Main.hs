{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original independent native/capture fixture, no output golden.
-- Qualification requires original direct Int# bitwise ops with exact two
-- ordered int formals; use actual producer IDs, never guessed worker names.
module Main where

import GHC.Exts (Int (I#), Int#, andI#, orI#, xorI#)

{-# NOINLINE rawAndI #-}
rawAndI :: Int# -> Int# -> Int#
rawAndI x y = andI# x y

{-# NOINLINE rawOrI #-}
rawOrI :: Int# -> Int# -> Int#
rawOrI x y = orI# x y

{-# NOINLINE rawXorI #-}
rawXorI :: Int# -> Int# -> Int#
rawXorI x y = xorI# x y

andI, orI, xorI :: Int -> Int -> Int
andI (I# x) (I# y) = I# (rawAndI x y)
orI (I# x) (I# y) = I# (rawOrI x y)
xorI (I# x) (I# y) = I# (rawXorI x y)

-- Thirty-six future signed decimal observations come from native GHC.
pairs :: [(Int, Int)]
pairs = [(0, 0), (0, -1), (-1, 0), (-1, -1), (minBound, minBound),
  (minBound, maxBound), (maxBound, minBound), (maxBound, maxBound),
  (minBound, -1), (-1, minBound), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [andI, orI, xorI]
