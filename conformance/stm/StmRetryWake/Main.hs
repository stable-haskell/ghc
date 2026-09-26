-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent
import Control.Concurrent.STM
main :: IO ()
main = do
  t <- newTVarIO (0 :: Int)
  _ <- forkIO $ do
    threadDelay 50_000
    atomically $ writeTVar t (7 :: Int)
  r <- atomically $ do
    v <- readTVar t
    if v == 0 then retry else pure v
  print r
