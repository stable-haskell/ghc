{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 4: Takeuchi function (Section 9).
-- Standard tak with the same (seed mod 2) offset added to all inputs.
module Main (main) where

import BenchmarkHarness (Params (..), parseParam, runBenchmark)

tak :: Int -> Int -> Int -> Int
tak x y z
  | x <= y = z
  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let base = parseParam params "x" 18
      y0 = parseParam params "y" 12
      z0 = parseParam params "z" 6
  pure $ \seed ->
    let !off = seed `mod` 2
     in pure $! tak (base + off) (y0 + off) (z0 + off)

main :: IO ()
main = runBenchmark "tak" prepare
