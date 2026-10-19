-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import System.Environment (getArgs)

-- An independent scalar Integer reference. Native compilation requires no
-- SIMD backend. Each lane uses arithmetic modulo 256, then signed decoding.
signedByte :: Integer -> Integer
signedByte value = ((value + 128) `mod` 256) - 128

left, right :: [Integer]
left = [127, -128, -1, 0, 1, 126, -127, 64, -64, 100, -100, 42, -42, 7, -7, 5]
right = [1, -1, 1, 0, -1, 2, -2, 64, -65, 100, -100, -42, 42, 121, -122, 126]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b] -> do
      let x = read a :: Integer
          y = read b :: Integer
      mapM_ print (zipWith (\l r -> signedByte ((l + x) + (r + y))) left right)
    _ -> error "expected two integer seeds"
