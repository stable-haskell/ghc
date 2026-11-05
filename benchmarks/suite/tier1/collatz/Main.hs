{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 2: Collatz transitions over Int64 (Section 9).
-- For starts 1 + ((seed+i) mod 1_000_000): transitions to 1, summed with
-- terminal values. Overflow and safety-bound breaches are errors, never
-- silent truncation.
module Main (main) where

import Data.Int (Int64)
import BenchmarkHarness (Params (..), runBenchmark)

paramStarts :: Params -> Int
paramStarts p = maybe 10_000 read (lookup "starts" (pExtra p))

collatzLen :: Int64 -> Int
collatzLen start = go start 0
  where
    go 1 !k = k
    go n !k
      | k > 10_000_000 = error "collatz: per-start safety bound breached"
      | even n = go (n `div` 2) (k + 1)
      | otherwise =
          let m = 3 * n + 1
           in if m < 0
                then error "collatz: Int64 overflow"
                else go m (k + 1)

kernel :: Int -> Int -> Int
kernel starts seed = go 0 0
  where
    go !acc i
      | i >= starts = acc + starts -- terminal value 1 per start
      | otherwise =
          let start = 1 + fromIntegral ((seed + i) `mod` 1_000_000) :: Int64
           in go (acc + collatzLen start) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let starts = paramStarts params
  pure $ \seed -> pure $! kernel starts seed

main :: IO ()
main = runBenchmark "collatz" prepare
