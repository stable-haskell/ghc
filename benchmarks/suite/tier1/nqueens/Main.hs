{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 7: n-queens row-by-row list backtracking (Section 9).
-- A candidate column is valid iff it differs from every earlier column and
-- diagonal. Columns are enumerated in a seed-selected cyclic order; all
-- solutions are counted. No bitboard substitution.
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)

paramBoard :: Params -> Int
paramBoard p = maybe 10 read (lookup "board" (pExtra p))

solve :: Int -> Int -> Int
solve board rot = go 0 []
  where
    cols = take board (drop (rot `mod` board) (cycle [0 .. board - 1]))
    go row placed
      | row == board = 1
      | otherwise =
          sum [go (row + 1) (c : placed) | c <- cols, safe c placed 1]
    safe _ [] _ = True
    safe c (q : qs) d = c /= q && abs (c - q) /= d && safe c qs (d + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let board = paramBoard params
  pure $ \seed -> pure $! solve board seed

main :: IO ()
main = runBenchmark "nqueens" prepare
