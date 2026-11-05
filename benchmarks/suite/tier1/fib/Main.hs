{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 3: naive non-tail fib (Section 9).
-- Evaluated at n + seed mod 2, forced. No memo table or iterative
-- replacement in the source.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

paramN :: Params -> Int
paramN p = maybe 26 read (lookup "n" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = paramN params
  pure $ \seed -> pure $! fib (n + seed `mod` 2)

main :: IO ()
main = runBenchmark "fib" prepare
