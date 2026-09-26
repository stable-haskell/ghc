-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent.STM
main :: IO ()
main = do
  a <- newTVarIO False
  r <- atomically $
    (readTVar a >>= \x -> if x then pure (1 :: Int) else retry)
      `orElse` pure 2
  print r
