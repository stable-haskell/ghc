-- SPDX-License-Identifier: Apache-2.0
module Main where

main :: IO ()
main = print ((1 :: Int) `seq` (2 :: Int))
