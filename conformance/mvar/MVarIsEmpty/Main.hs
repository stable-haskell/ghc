-- SPDX-License-Identifier: Apache-2.0
-- | isEmptyMVar before/after put/take.
module Main (main) where
import Control.Concurrent
main :: IO ()
main = do
  m <- newEmptyMVar :: IO (MVar Int)
  e0 <- isEmptyMVar m
  putMVar m 3
  e1 <- isEmptyMVar m
  _ <- takeMVar m
  e2 <- isEmptyMVar m
  let b n = if n then 1 else 0 :: Int
  print (b e0 * 100 + b e1 * 10 + b e2)
