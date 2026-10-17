{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- SHAPE BET: fresh pinned-GHC capture must retain a direct negateInt# op
-- with one raw Int# formal. Refuse a different shape; do not rewrite it.
-- Native stdout is the independent oracle, captured later, not stored here.
module Main where

import GHC.Exts (Int (I#), Int#, negateInt#)

{-# NOINLINE rawNegate #-}
rawNegate :: Int# -> Int#
rawNegate x = negateInt# x

negateRaw :: Int -> Int
negateRaw (I# x) = I# (rawNegate x)

main :: IO ()
main = do
  print (negateRaw 0)
  print (negateRaw 1)
  print (negateRaw (-1))
  print (negateRaw 7)
  print (negateRaw (-9))
  print (negateRaw minBound)
  print (negateRaw maxBound)
  print (negateRaw (minBound + 1))
  print (negateRaw (maxBound - 1))
