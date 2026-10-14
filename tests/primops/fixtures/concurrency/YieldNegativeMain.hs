-- SPDX-License-Identifier: Apache-2.0
module Main where

import YieldNegative (yieldOne, yieldZero)

main :: IO ()
main = do
  z <- yieldZero
  print z
  o <- yieldOne
  print o
