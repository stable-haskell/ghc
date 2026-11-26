{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: sum of the first N primes by trial division (NoFib
-- @primes@ style). Genuine trial-division sieve with no memo table;
-- evaluated at @n0 + seed mod 2@ so both canary seeds do real work and
-- produce distinct stdout.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

isPrime :: Int -> Bool
isPrime n
  | n < 2 = False
  | otherwise = go 2
  where
    go d
      | d * d > n = True
      | n `mod` d == 0 = False
      | otherwise = go (d + 1)

sumFirstPrimes :: Int -> Int
sumFirstPrimes = go 2 0 0
  where
    go _ acc count target
      | count == target = acc
    go cand acc count target
      | isPrime cand = go (cand + 1) (acc + cand) (count + 1) target
      | otherwise = go (cand + 1) acc count target

paramN :: Params -> Int
paramN p = maybe 2000 read (lookup "count" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n0 = paramN params
  pure $ \seed -> pure $! sumFirstPrimes (n0 + seed `mod` 2)

main :: IO ()
main = runBenchmark "primes" prepare
