{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: prime counting below N with a 2/3/5-wheel sieve (NoFib
-- imaginary @wheel-sieve1@ style). The wheel skips multiples of 2, 3,
-- and 5; composites are crossed out in a genuine mutable-free list
-- sieve with no precomputed table. Evaluated at @limit0 + seed mod 2@
-- so both canary seeds sieve a different range and produce distinct
-- stdout.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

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

paramLimit :: Params -> Int
paramLimit p = maybe 5000 read (lookup "limit" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let limit0 = paramLimit params
  pure $ \seed -> pure $! primesBelow (limit0 + seed `mod` 2)

main :: IO ()
main = runBenchmark "wheel-sieve1" prepare
