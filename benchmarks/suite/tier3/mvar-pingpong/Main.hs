{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 16: MVar ping-pong (Section 9).
-- Two workers exchange a strict integer through two empty MVars. Each
-- transfer increments it once. The parent seeds the first MVar, joins both
-- workers, and checks the final value against the exact transfer count.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (replicateM_)
import BenchmarkHarness (Params (..), runBenchmark)

paramRounds :: Params -> Int
paramRounds p = maybe 10_000 read (lookup "rounds" (pExtra p))

kernel :: Int -> Int -> IO Int
kernel rounds seed = do
  a <- newEmptyMVar
  b <- newEmptyMVar
  done1 <- newEmptyMVar
  done2 <- newEmptyMVar
  _ <- forkIO (worker1 a b done1)
  _ <- forkIO (worker2 a b done2)
  putMVar a seed
  takeMVar done1
  takeMVar done2
  final <- takeMVar a
  let expected = seed + 2 * rounds
  if final /= expected
    then error "mvar-pingpong: final value mismatch"
    else pure final
  where
    worker1 ma mb done = go rounds
      where
        go 0 = putMVar done ()
        go k = do
          !v <- takeMVar ma
          putMVar mb (v + 1)
          go (k - 1)
    worker2 ma mb done = go rounds
      where
        go 0 = putMVar done ()
        go k = do
          !v <- takeMVar mb
          putMVar ma (v + 1)
          go (k - 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let rounds = paramRounds params
  pure $ \seed -> kernel rounds seed >>= evaluate

main :: IO ()
main = runBenchmark "mvar-pingpong" prepare
