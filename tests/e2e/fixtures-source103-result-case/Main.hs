-- SPDX-License-Identifier: Apache-2.0
module Main where

{-# NOINLINE classify #-}
classify :: Int -> Int
classify n = if n > 0 then 1 else if n < 0 then -1 else 0

main :: IO ()
main = do
  print (classify 41)
  print (classify (-7))
  print (classify 0)
