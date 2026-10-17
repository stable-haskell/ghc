-- SPDX-License-Identifier: Apache-2.0
-- Based on the qualified native plan source; deliberately new exported name.
module Main where

{-# NOINLINE pipelineFreshWorker #-}
pipelineFreshWorker :: Int -> Int -> Int
pipelineFreshWorker x y = if x < y then x * 3 - y else (x + y) * 2

main :: IO ()
main = do
  print (pipelineFreshWorker 3 10)
  print (pipelineFreshWorker 10 3)
  print (pipelineFreshWorker maxBound 2)
  print (pipelineFreshWorker minBound (-5))
