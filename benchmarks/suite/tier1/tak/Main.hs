{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 4: Takeuchi function (Section 9).
-- Standard tak with the same (seed mod 2) offset added to all inputs.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

tak :: Int -> Int -> Int -> Int
tak x y z
  | x <= y = z
  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let base = maybe 18 read (lookup "x" (pExtra params))
      y0 = maybe 12 read (lookup "y" (pExtra params))
      z0 = maybe 6 read (lookup "z" (pExtra params))
  pure $ \seed ->
    let !off = seed `mod` 2
     in pure $! tak (base + off) (y0 + off) (z0 + off)

main :: IO ()
main = runBenchmark "tak" prepare
