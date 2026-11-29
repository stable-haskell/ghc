{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: prime counting below N with a 2/3/5-wheel sieve (NoFib
-- imaginary @wheel-sieve1@ style). The wheel skips multiples of 2, 3,
-- and 5; composites are crossed out in a genuine mutable-free list
-- sieve with no precomputed table. Each measured iteration sums prime
-- counts over a range of @reps@ consecutive limits starting at
-- @limit0 + seed mod 2@, so the work scales linearly with @reps@
-- (cranking a single limit is unusable: the naive sieve hits a GC
-- cliff with 100x+ intra-fork variance above ~150k) and both canary
-- seeds sieve different ranges with distinct stdout (requires a prime
-- @limit0@: counts at @limit0@/@limit0 + 1@ then differ by exactly one).
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

wheel :: [Int]
wheel = [4, 2, 4, 2, 4, 6, 2, 6]

spin :: [Int] -> Int -> [Int]
spin (x : xs) n = n : spin xs (n + x)
spin [] _ = error "wheel-sieve1: empty wheel"

sieve :: [Int] -> [Int]
sieve [] = []
sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p /= 0]

primesBelow :: Int -> Int
primesBelow n = length (takeWhile (< n) (sieve (2 : 3 : 5 : spin (cycle wheel) 7)))

-- | Sum of prime counts over @reps@ consecutive limits from @lo@.
-- Every call takes a distinct limit argument (never a floated-out
-- loop invariant), so @reps@ repetitions always run @reps@ full sieves.
countRange :: Int -> Int -> Int -> Int
countRange !lo !n !acc
  | n <= 0 = acc
  | otherwise = countRange (lo + 1) (n - 1) (acc + primesBelow lo)

paramLimit :: Params -> Int
paramLimit p = parseParam p "limit" 50021

paramReps :: Params -> Int
paramReps p = parseParam p "reps" 200

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let limit0 = paramLimit params
      reps = paramReps params
  if reps < 1
    then error "wheel-sieve1: reps must be >= 1"
    else pure $ \seed -> pure $! countRange (limit0 + seed `mod` 2) reps 0

main :: IO ()
main = runBenchmark "wheel-sieve1" prepare
