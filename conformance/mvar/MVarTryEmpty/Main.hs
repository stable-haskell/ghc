-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent
main :: IO ()
main = do
  m <- newEmptyMVar :: IO (MVar Int)
  r <- tryTakeMVar m
  print (if r == Nothing then 1 else 0 :: Int)
