{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 22: thread enumeration (Section 9, relates to T23071).
-- Keeps known worker ThreadIds alive behind barriers, repeatedly calls
-- listThreads, forces the returned list, and verifies membership of all
-- owned workers. Folds only deterministic membership results. Never prints
-- nondeterministic ThreadIds. Releases and joins every worker.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (replicateM_)
import GHC.Conc (listThreads)
import BenchmarkHarness (Params (..), runBenchmark)

paramWorkers :: Params -> Int
paramWorkers p = maybe 32 read (lookup "workers" (pExtra p))

paramEnumerations :: Params -> Int
paramEnumerations p = maybe 2000 read (lookup "enumerations" (pExtra p))

kernel :: Int -> Int -> Int -> IO Int
kernel workers enumerations seed = do
  go <- newEmptyMVar
  stop <- newEmptyMVar
  done <- newEmptyMVar
  readyCount <- newMVar (0 :: Int)
  ownedBox <- newMVar []
  let worker = do
        tid <- myThreadId
        modifyMVar_ ownedBox (\ts -> pure (tid : ts))
        modifyMVar_ readyCount (\c -> pure (c + 1))
        takeMVar go
        takeMVar stop
        putMVar done ()
  replicateM_ workers (forkIO worker)
  waitFor readyCount workers
  owned <- readMVar ownedBox
  replicateM_ workers (putMVar go ())
  total <- enumerate enumerations owned 0
  replicateM_ workers (putMVar stop ())
  replicateM_ workers (takeMVar done)
  pure (seed + total)
  where
    waitFor ref n = do
      c <- readMVar ref
      if c < n then yield >> waitFor ref n else pure ()
    enumerate 0 _ !acc = pure acc
    enumerate k owned !acc = do
      live <- listThreads
      !_ <- evaluate (length live)
      let found = length (filter (`elem` live) owned)
      if found /= workers
        then error "thread-enumerate: owned worker missing from listThreads"
        else enumerate (k - 1) owned (acc + found)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let workers = paramWorkers params
      enumerations = paramEnumerations params
  pure $ \seed -> kernel workers enumerations seed >>= evaluate

main :: IO ()
main = runBenchmark "thread-enumerate" prepare
