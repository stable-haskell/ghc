{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Two strict primitive case shapes already present in actual ae554 JSTG.
-- Fresh capture must confirm each selected worker's actual normalized body.
-- Preserve independent pinned-native stdout; this file stores no oracle.
module Main where

import GHC.Exts (Int (I#), Int#, (+#), (-#), (*#))

{-# NOINLINE rawChain #-}
rawChain :: Int# -> Int# -> Int#
rawChain x y = case x *# 3# of z -> z -# y

{-# NOINLINE rawSumTwice #-}
rawSumTwice :: Int# -> Int# -> Int#
rawSumTwice x y = case x +# y of z -> z *# 2#

chain, sumTwice :: Int -> Int -> Int
chain (I# x) (I# y) = I# (rawChain x y)
sumTwice (I# x) (I# y) = I# (rawSumTwice x y)

main :: IO ()
main = do
  print (chain 7 2)
  print (chain (-3) 5)
  print (chain 0 (-1))
  print (chain minBound 1)
  print (chain maxBound (-1))
  print (chain maxBound maxBound)
  print (sumTwice 7 2)
  print (sumTwice (-3) 5)
  print (sumTwice minBound 1)
  print (sumTwice maxBound 1)
  print (sumTwice maxBound maxBound)
  print (sumTwice minBound minBound)
