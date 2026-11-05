{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 19: atomic primop compare-and-swap loop (Section 9).
-- Workers share one single-element MutableByteArray# integer cell.
-- Each operation performs a CAS-loop increment via casIntArray# and a
-- fetch-add via fetchAddIntArray#; reads use the atomic
-- atomicReadIntArray# path. The final value must equal
-- seed + 2*workers*increments. CAS retry counts are diagnostics only and
-- never appear in deterministic stdout.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM_)
import GHC.Exts
import GHC.IO (IO (..))
import GHC.Int (Int (I#))
import BenchmarkHarness (Params (..), runBenchmark)

paramWorkers :: Params -> Int
paramWorkers p = maybe 4 read (lookup "workers" (pExtra p))

paramIncrements :: Params -> Int
paramIncrements p = maybe 5000 read (lookup "increments" (pExtra p))

-- Boxed wrapper: the raw array cannot travel in IO directly.
data Cell s = Cell (MutableByteArray# s)

newCell :: Int -> IO (Cell RealWorld)
newCell (I# seed#) = IO $ \s -> case newByteArray# 8# s of
  (# s1, arr# #) -> case writeIntArray# arr# 0# seed# s1 of
    s2 -> (# s2, Cell arr# #)

readCell :: Cell RealWorld -> IO Int
readCell (Cell arr#) = IO $ \s -> case atomicReadIntArray# arr# 0# s of
  (# s1, i# #) -> (# s1, I# i# #)

-- CAS-loop increment on the shared cell; returns lost races (diagnostic).
-- casIntArray# returns the previously stored value, so the swap won iff
-- the returned value equals the observed old value.
casIncr :: Cell RealWorld -> IO Int
casIncr (Cell arr#) = go 0
  where
    go :: Int -> IO Int
    go (I# misses#) = IO $ \s -> case atomicReadIntArray# arr# 0# s of
      (# s1, old# #) ->
        case casIntArray# arr# 0# old# (old# +# 1#) s1 of
          (# s2, prev# #) -> case prev# ==# old# of
            1# -> (# s2, I# misses# #)
            _ -> case go (I# (misses# +# 1#)) of
              IO k -> k s2

fetchAdd :: Cell RealWorld -> IO ()
fetchAdd (Cell arr#) = IO $ \s -> case fetchAddIntArray# arr# 0# 1# s of
  (# s1, _ #) -> (# s1, () #)

kernel :: Int -> Int -> Int -> IO Int
kernel workers increments seed = do
  cell <- newCell seed
  retryAcc <- newMVar (0 :: Int)
  dones <- mapM (const newEmptyMVar) [1 .. workers]
  forM_ dones $ \done ->
    forkIO
      ( do
          replicateM_ increments $ do
            m <- casIncr cell
            modifyMVar_ retryAcc (pure . (+ m))
            fetchAdd cell
          putMVar done ()
      )
      >> pure ()
  mapM_ takeMVar dones
  final <- readCell cell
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
