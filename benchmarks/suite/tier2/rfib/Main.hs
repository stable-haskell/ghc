{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: right-leaning linear Fibonacci (NoFib imaginary @rfib@
-- style). @rfib a b n@ threads the pair @(F_k, F_{k+1})@ forward, so the
-- algorithm is genuinely iterative -- a different denominator from the
-- naive exponential @fib@ -- while still forcing @O(n)@ big-step work.
-- Evaluated at @n0 + seed mod 2@ so both canary seeds do real work and
-- produce distinct stdout.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

rfib :: Int -> Int -> Int -> Int
rfib !a !_ 0 = a
rfib !a !b !n = rfib b (a + b) (n - 1)

paramN :: Params -> Int
paramN p = maybe 100000 read (lookup "n" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n0 = paramN params
  pure $ \seed -> pure $! rfib 0 1 (n0 + seed `mod` 2)

main :: IO ()
main = runBenchmark "rfib" prepare
