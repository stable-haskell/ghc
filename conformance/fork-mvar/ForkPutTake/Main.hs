-- SPDX-License-Identifier: Apache-2.0
-- | forkIO + MVar barrier (replaces tautological MyThreadIdShow).
module Main (main) where
import Control.Concurrent
main :: IO ()
main = do
  m <- newEmptyMVar
  done <- newEmptyMVar
  _ <- forkIO $ do
    putMVar m (5 :: Int)
    putMVar done ()
  v <- takeMVar m
  takeMVar done
  print (v * 2)
