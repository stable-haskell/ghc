-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import Control.Concurrent.STM
main :: IO ()
main = do
  t <- newTVarIO (0 :: Int)
  r <- atomically $
    (do
        writeTVar t 1
        retry)
      `orElse`
      readTVar t
  print r
