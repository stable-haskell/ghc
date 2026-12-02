{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 6: local lazy thunk sieve (Section 9).
-- Emits the head and filters its multiples from the tail. The source stream
-- starts at a seed-dependent lower bound of 2 or 3; the sieve is defined
-- locally so no prime-list CAF is shared. First `primes` outputs are forced
-- and folded.
module Main (main) where

import qualified Data.List as List
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

paramPrimes :: Params -> Int
paramPrimes p = parseParam p "primes" 600

kernel :: Int -> Int -> Int
kernel count seed = List.foldl' (+) 0 (take count (sieve [lo ..]))
  where
    lo = 2 + seed `mod` 2
    sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p /= 0]
    sieve [] = []

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let count = paramPrimes params
  pure $ \seed -> pure $! kernel count seed

main :: IO ()
main = runBenchmark "thunk-sieve" prepare
