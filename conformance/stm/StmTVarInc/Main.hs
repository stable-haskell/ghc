-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent.STM
main :: IO ()
main = do
  t <- newTVarIO (10 :: Int)
  atomically $ do
    v <- readTVar t
    writeTVar t (v + 7)
  print =<< readTVarIO t
