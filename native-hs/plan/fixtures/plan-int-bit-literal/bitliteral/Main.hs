{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original independent native/capture fixture; no output golden.
-- Exact surviving unary original-op shape and compiler-recorded identities
-- are capture conditions. Do not rewrite source/JSTG or guess worker names.
module Main where

import GHC.Exts (Int (I#), Int#, andI#, orI#, xorI#)

{-# NOINLINE rawAndLitI #-}
rawAndLitI :: Int# -> Int#
rawAndLitI x = andI# x (-6148914691236517206#)

{-# NOINLINE rawOrLitI #-}
rawOrLitI :: Int# -> Int#
rawOrLitI x = orI# (-9223372036854775808#) x

{-# NOINLINE rawXorLitI #-}
rawXorLitI :: Int# -> Int#
rawXorLitI x = xorI# x 81985529216486895#

andLitI, orLitI, xorLitI :: Int -> Int
andLitI (I# x) = I# (rawAndLitI x)
orLitI (I# x) = I# (rawOrLitI x)
xorLitI (I# x) = I# (rawXorLitI x)

-- Nonidentity constants include a negative mask and signed minBound.
-- Thirty-six signed decimal observations belong to a later native run.
inputs :: [Int]
inputs = [0, 1, 2, 7, -1, -2, minBound, minBound + 1,
  maxBound, maxBound - 1, -6148914691236517206, 81985529216486895]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [andLitI, orLitI, xorLitI]
