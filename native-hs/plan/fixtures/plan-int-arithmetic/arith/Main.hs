{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file is not an oracle: preserve fresh independent native stdout unchanged.
module Main where

import GHC.Exts (Int (I#), Int#, (+#), (-#), (*#))

{-# NOINLINE rawSub #-}
rawSub :: Int# -> Int# -> Int#
rawSub x y = x -# y

{-# NOINLINE rawAdd #-}
rawAdd :: Int# -> Int# -> Int#
rawAdd x y = x +# y

{-# NOINLINE rawMul #-}
rawMul :: Int# -> Int# -> Int#
rawMul x y = x *# y

sub, add, mul :: Int -> Int -> Int
sub (I# x) (I# y) = I# (rawSub x y)
add (I# x) (I# y) = I# (rawAdd x y)
mul (I# x) (I# y) = I# (rawMul x y)

main :: IO ()
main = do
  print (sub 7 2)
  print (sub (-3) 5)
  print (sub minBound 1)
  print (sub maxBound (-1))
  print (add 7 2)
  print (add (-3) 5)
  print (add maxBound 1)
  print (add minBound (-1))
  print (mul 7 2)
  print (mul (-3) 5)
  print (mul maxBound 2)
  print (mul minBound (-1))
