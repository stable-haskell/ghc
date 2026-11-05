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
import Control.Monad (replicateM_, forM_)
import BenchmarkHarness (Params (..), runBenchmark)

paramThreads :: Params -> Int
paramThreads p = maybe 32 read (lookup "threads" (pExtra p))

paramHops :: Params -> Int
paramHops p = maybe 20_000 read (lookup "hops" (pExtra p))

kernel :: Int -> Int -> Int -> IO Int
kernel threads hops seed = do
  ring <- mapM (const newEmptyMVar) [1 .. threads]
  dones <- mapM (const newEmptyMVar) [1 .. threads]
  result <- newEmptyMVar
  let at i = ring !! (i `mod` threads)
  forM_ [0 .. threads - 1] $ \i ->
    forkIO (worker (at i) (at (i + 1)) (dones !! i) result) >> pure ()
  putMVar (head ring) (Just seed)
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
  pure $ \seed -> kernel threads hops seed >>= evaluate

main :: IO ()
main = runBenchmark "thread-ring" prepare
