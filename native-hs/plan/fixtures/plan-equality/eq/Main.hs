-- SPDX-License-Identifier: Apache-2.0
module Main where

{-# NOINLINE equalWorker #-}
equalWorker :: Int -> Int -> Int
equalWorker x y = if x == y then x * 3 - y else (x + y) * 2

main :: IO ()
main = do
  print (equalWorker 3 10)                 -- x < y
  print (equalWorker 7 7)                  -- x == y
  print (equalWorker 10 3)                 -- x > y
  print (equalWorker 0 0)
  print (equalWorker (-3) (-3))
  print (equalWorker minBound minBound)
  print (equalWorker maxBound maxBound)
  print (equalWorker minBound maxBound)
  print (equalWorker maxBound minBound)
  print (equalWorker minBound 0)
  print (equalWorker maxBound 0)
