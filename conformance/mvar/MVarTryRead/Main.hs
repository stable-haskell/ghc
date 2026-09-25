-- SPDX-License-Identifier: Apache-2.0
-- | MR-9: tryReadMVar empty fails; full succeeds without emptying.
module Main (main) where
import Control.Concurrent
main :: IO ()
main = do
  m <- newEmptyMVar :: IO (MVar Int)
  empty <- tryReadMVar m
  putMVar m 7
  full1 <- tryReadMVar m
  full2 <- tryReadMVar m
  v <- takeMVar m
  after <- tryReadMVar m
  -- fingerprint: emptyFail*1000 + fullOk*100 + stillFull*10 + took + afterEmpty
  let emptyFail = if empty == Nothing then 1 else 0
      fullOk = case full1 of { Just 7 -> 1; _ -> 0 }
      stillFull = case full2 of { Just 7 -> 1; _ -> 0 }
      took = if v == 7 then 1 else 0
      afterEmpty = if after == Nothing then 1 else 0
  print (emptyFail * 1000 + fullOk * 100 + stillFull * 10 + took + afterEmpty)
