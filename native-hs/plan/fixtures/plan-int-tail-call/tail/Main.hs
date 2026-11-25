-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#, (+#), quotInt#)

-- The actual pinned frontend must preserve an arithmetic DEFAULT followed by
-- one saturated App. This source is a shape bet until a fresh capture proves
-- it; generated worker names and native outputs are never guessed here.
{-# NOINLINE divide3 #-}
divide3 :: Int# -> Int#
divide3 x = quotInt# x 3#

{-# NOINLINE use #-}
use :: Int# -> Int#
use x = divide3 (x +# 2#)

observe :: Int -> Int
observe (I# x) = I# (use x)

main :: IO ()
main = mapM_ (print . observe)
  [0, 1, -1, 2, -2, 3, -3, minBound, minBound + 1,
   maxBound - 2, maxBound - 1, maxBound]
