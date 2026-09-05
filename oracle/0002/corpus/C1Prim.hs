{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Class 1: first-order function over unboxed (Int#, Double#) and boxed
-- (Int, Double) arguments. No nested lambda / captured closure.

module C1Prim
  ( addPrim
  ) where

import GHC.Exts (Double (D#), Double#, Int (I#), Int#, (+#), (+##), int2Double#)

addPrim :: Int# -> Double# -> Int -> Double -> Double
addPrim i d (I# n) (D# x) =
  D# (d +## x +## int2Double# (i +# n))
