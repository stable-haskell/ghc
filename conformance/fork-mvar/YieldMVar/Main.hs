-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent
main :: IO ()
main = do
  m <- newEmptyMVar
  _ <- forkIO $ do
    yield
    putMVar m (11 :: Int)
  v <- takeMVar m
  print v
