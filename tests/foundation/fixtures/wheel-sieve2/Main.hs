{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: prime counting below N with a 2/3/5/7-wheel sieve (NoFib
-- spectral @wheel-sieve2@ style). Candidates skip multiples of 2, 3, 5 and 7
-- via the 210-gap wheel from 11 on; every discovered prime streams a
-- dedicated drop-multiples filter over the remaining candidates (one filter
-- per prime, rather than wheel-sieve1's single comprehension per prime).
-- Evaluated at @limit0 + seed mod 2@ so both canary seeds sieve a different
-- range and produce distinct stdout.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

wheel2357 :: [Int]
wheel2357 =
  [ 2, 4, 2, 4, 6, 2, 6, 4, 2, 4, 6, 6, 2, 6, 4, 2, 6, 4, 6
  , 8, 4, 2, 4, 2, 4, 8, 6, 4, 6, 2, 4, 6, 2, 6, 6, 4, 2, 4
  , 6, 2, 6, 4, 2, 4, 2, 10, 2, 10
  ]

spin :: [Int] -> Int -> [Int]
spin (x : xs) n = n : spin xs (n + x)
spin [] _ = error "wheel-sieve2: empty wheel"

candidates :: [Int]
candidates = 2 : 3 : 5 : 7 : spin (cycle wheel2357) 11

dropMultiples :: Int -> [Int] -> [Int]
dropMultiples _ [] = []
dropMultiples p (x : xs)
  | x `mod` p == 0 = dropMultiples p xs
  | otherwise = x : dropMultiples p xs

sieve :: [Int] -> [Int]
sieve [] = []
sieve (p : xs) = p : sieve (dropMultiples p xs)

primesBelow :: Int -> Int
primesBelow n = length (takeWhile (< n) (sieve candidates))

paramLimit :: Params -> Int
paramLimit p = maybe 5000 read (lookup "limit" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let limit0 = paramLimit params
  pure $ \seed -> pure $! primesBelow (limit0 + seed `mod` 2)

main :: IO ()
main = runBenchmark "wheel-sieve2" prepare
