{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- SHAPE BET 2CASE-3OP: fresh pinned-GHC capture must retain exactly
-- case(op)/case(op)/op. A different shape is unsupported, never reframed.
-- Native stdout is captured independently later; no golden is stored here.
module Main where

import GHC.Exts (Int (I#), Int#, (+#), (-#), (*#))

{-# NOINLINE rawThree #-}
rawThree :: Int# -> Int# -> Int#
rawThree x y = (x +# y) *# x -# y

three :: Int -> Int -> Int
three (I# x) (I# y) = I# (rawThree x y)

main :: IO ()
main = do
  print (three 7 2)
  print (three (-3) 5)
  print (three 0 (-1))
  print (three minBound 1)
  print (three maxBound (-1))
  print (three maxBound maxBound)
  print (three 7 2)
  print (three (-3) 5)
  print (three minBound 1)
  print (three maxBound 1)
  print (three maxBound maxBound)
  print (three minBound minBound)
