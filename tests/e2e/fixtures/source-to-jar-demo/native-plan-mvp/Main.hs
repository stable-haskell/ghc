-- SPDX-License-Identifier: Apache-2.0
module Main where

{-# NOINLINE planWorker #-}
planWorker :: Int -> Int -> Int
planWorker x y = if x < y then x * 3 - y else (x + y) * 2

main :: IO ()
main = do
  print (planWorker 3 10)
  print (planWorker 10 3)
  print (planWorker maxBound 2)
  print (planWorker minBound (-5))
