{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family: Bernoulli numbers as exact Rationals (NoFib imaginary
-- @bernouilli@ style). @bernoulli m@ is computed from the textbook
-- recurrence @B_m = -1/(m+1) * sum_{k<m} C(m+1,k) B_k@ over 'Rational'
-- (no floating point, no memo table); the reported result folds the
-- exact numerator/denominator to 'Int'. Evaluated at an even index
-- @m0 + seed mod 2@ (even indices are the nonzero Bernoulli numbers,
-- so both canary seeds do real work and produce distinct stdout).
module Main (main) where

import BenchmarkHarness (Params (..), runBenchmark)
import Data.Ratio (Rational, denominator, numerator)

choose :: Integer -> Integer -> Integer
choose n k
  | k < 0 || k > n = 0
  | k == 0 || k == n = 1
  | otherwise = product [n - k + 1 .. n] `div` product [1 .. k]

-- | Exact Bernoulli number @B_m@ via the textbook recurrence, threading
-- the newest-first prefix @[B_n .. B_0]@ explicitly so every selection
-- is total (no partial list indexing).
bernoulli :: Int -> Rational
bernoulli m = go 0 [1]
  where
    go :: Int -> [Rational] -> Rational
    go n prefix@(newest : _)
      | n == m = newest
      | otherwise =
          let n1 = n + 1
              coeffs = [ fromInteger (choose (fromIntegral (n1 + 1)) (fromIntegral k))
                       | k <- [0 .. n]
                       ]
              s = sum (zipWith (*) coeffs (reverse prefix))
           in go n1 ((-s) / fromIntegral (n1 + 1) : prefix)
    go _ [] = error "bernoulli: empty prefix (unreachable by construction)"

paramM :: Params -> Int
paramM p = maybe 20 read (lookup "m" (pExtra p))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let m0 = paramM params
  pure $ \seed ->
    let !m = m0 + seed `mod` 2
        !b = bernoulli m
     in pure $! fromInteger (abs (numerator b) + abs (denominator b))

main :: IO ()
main = runBenchmark "bernoulli" prepare
