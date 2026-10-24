-- SPDX-License-Identifier: Apache-2.0
module Main where

pick :: Int -> String
pick n = case n of
  0 -> "zero"
  1 -> "one"
  _ -> "many"

main :: IO ()
main = do
  putStrLn (pick 0)
  putStrLn (pick 1)
  putStrLn (pick 7)
