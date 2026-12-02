{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 17: thread ring (Section 9).
-- One token traverses a ring of MVars; each hop increments a strict
-- counter. A stop token is propagated to terminate every worker. The parent
-- joins all workers and checks the exact final counter. No timing-dependent
-- stdout; all workers finish before the timer stops.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

paramThreads :: Params -> Int
paramThreads p = parseParam p "threads" 32

paramHops :: Params -> Int
paramHops p = parseParam p "hops" 20_000

kernel :: Int -> Int -> Int -> IO Int
kernel threads hops seed = do
  ring <- mapM (const newEmptyMVar) [1 .. threads]
  dones <- mapM (const newEmptyMVar) [1 .. threads]
  result <- newEmptyMVar
  let at i = ring !! (i `mod` threads)
  forM_ [0 .. threads - 1] $ \i ->
    forkIO (worker (at i) (at (i + 1)) (dones !! i) result) >> pure ()
  case ring of
    (first : _) -> putMVar first (Just seed)
    [] -> error "thread-ring: threads must be >= 1"
  mapM_ takeMVar dones
  final <- takeMVar result
  let expected = seed + hops
  if final /= expected
    then error "thread-ring: final counter mismatch"
    else pure final
  where
    target = seed + hops
    worker inbox outbox done resultBox = loop
      where
        loop = do
          mv <- takeMVar inbox
          case mv of
            Nothing -> putMVar outbox Nothing >> putMVar done ()
            Just !v
              | v >= target -> do
                  _ <- tryPutMVar resultBox v
                  putMVar outbox Nothing
                  putMVar done ()
              | otherwise -> putMVar outbox (Just (v + 1)) >> loop

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let threads = paramThreads params
      hops = paramHops params
  when (threads < 1) (error "thread-ring: threads must be >= 1")
  pure $ \seed -> kernel threads hops seed >>= evaluate

main :: IO ()
main = runBenchmark "thread-ring" prepare
