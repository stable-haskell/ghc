{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 19: atomic primop compare-and-swap loop (Section 9).
-- Workers share one integer cell. Each operation performs a CAS-loop
-- increment and a fetch-add increment (via the pinned IORef atomics, which
-- lower to atomicReadIntArray#/fetchAddIntArray#). Reads use the atomic
-- path; the final value must equal seed + 2*workers*increments. CAS retry
-- counts are diagnostics only and never appear in deterministic stdout.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM_)
import Data.IORef
import BenchmarkHarness (Params (..), runBenchmark)

paramWorkers :: Params -> Int
paramWorkers p = maybe 4 read (lookup "workers" (pExtra p))

paramIncrements :: Params -> Int
paramIncrements p = maybe 5000 read (lookup "increments" (pExtra p))

-- CAS-loop increment; returns the number of lost races (diagnostic).
casIncr :: IORef Int -> IO Int
casIncr ref = go 0
  where
    go !misses = do
      old <- readIORef ref
      won <- atomicModifyIORef' ref (\cur -> if cur == old then (cur + 1, True) else (cur, False))
      if won then pure misses else go (misses + 1)

fetchAdd :: IORef Int -> IO ()
fetchAdd ref = atomicModifyIORef' ref (\cur -> (cur + 1, ()))

kernel :: Int -> Int -> Int -> IO Int
kernel workers increments seed = do
  cell <- newIORef seed
  retryAcc <- newIORef (0 :: Int)
  dones <- mapM (const newEmptyMVar) [1 .. workers]
  forM_ dones $ \done ->
    forkIO
      ( do
          replicateM_ increments $ do
            m <- casIncr cell
            atomicModifyIORef' retryAcc (\t -> (t + m, ()))
            fetchAdd cell
          putMVar done ()
      )
      >> pure ()
  mapM_ takeMVar dones
  final <- readIORef cell
  let expected = seed + 2 * workers * increments
  if final /= expected
    then error "atomic-primops-cas: final value mismatch"
    else pure final

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let workers = paramWorkers params
      increments = paramIncrements params
  pure $ \seed -> kernel workers increments seed >>= evaluate

main :: IO ()
main = runBenchmark "atomic-primops-cas" prepare
