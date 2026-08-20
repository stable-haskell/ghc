-- SPDX-License-Identifier: Apache-2.0
module Main where

data T = A Int | B
  deriving (Show)

main :: IO ()
main = print (A 3, B)
