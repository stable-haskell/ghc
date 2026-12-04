{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Standalone native-GHC oracle for the b2 bignum-arith triad. Replicates the
-- exact pure kernels of benchmarks/suite/tier2/{bignum-arith-show (arith and
-- show subvariants), integer-divmod, bernoulli} with fixed seeds so the
-- triad test can assert byte-identical outputs against the RTS-kernel
-- values printed by BignumArithB2Check. No BenchmarkHarness dependency.
module Main (main) where

import Data.Char (ord)
import qualified Data.List as List
import Data.Ratio (denominator, numerator)

-- bignum-arith-show arith kernel (exact copy of the benchmark formulas).
limb :: Int -> Int -> Integer
limb seed r =
  fromIntegral (abs seed + 1) * 6364136223846793005
    + fromIntegral r * 1442695040888963407
    + 0x9E3779B97F4A7C15

arithKernel :: Int -> Int -> Int -> Integer
arithKernel bits rounds seed = go 0 0
  where
    modulus = 2 ^ bits - 159
    go !acc r
      | r >= rounds = acc
      | otherwise =
          let x = limb seed r `mod` modulus
              y = limb (seed + 104729) (r + 1) `mod` modulus
           in go ((acc + x * y) `mod` modulus) (r + 1)

showFold :: Int -> Int -> Int
showFold bits seed =
  List.foldl' (\acc c -> acc + (ord c - ord '0')) 0 rendered
  where
    rendered = show ((2 :: Integer) ^ bits + fromIntegral seed)

-- integer-divmod pairAt/checkPair (exact copy of the benchmark formulas).
signedAround :: Int -> Int -> Int -> Integer
signedAround seed i k =
  let mag = 2 ^ k :: Integer
      range = 2 * mag + 1
      v = (fromIntegral seed * 1103515245 + fromIntegral i * 12345) `mod` range
   in v - mag

pairAt :: Int -> Int -> Int -> (Integer, Integer)
pairAt seed i bits =
  ( signedAround seed i k
  , let d = signedAround (seed + 7) (i * 3 + 1) k in if d == 0 then 1 else d
  )
  where
    k = 1 + ((seed + i) `mod` bits)

checkPair :: (Integer, Integer) -> (Integer, Integer)
checkPair (n, d)
  | q * d + r /= n = error "integer-divmod: quotRem reconstruction failed"
  | q2 * d + m /= n = error "integer-divmod: divMod reconstruction failed"
  | abs m >= abs d || (m /= 0 && signum m /= signum d) =
      error "integer-divmod: divMod sign/bound law failed"
  | abs r >= abs d || (r /= 0 && signum r /= signum n) =
      error "integer-divmod: quotRem sign/bound law failed"
  | otherwise = (q + q2, r + m)
  where
    (q, r) = n `quotRem` d
    (q2, m) = n `divMod` d

divmodFold :: Int -> Int -> Int -> Integer
divmodFold seed bits pairs =
  let !(a, b) =
        List.foldl'
          ( \(x, y) i ->
              let (dq, dr) = checkPair (pairAt seed i bits)
               in (x + dq, y + dr)
          )
          (0, 0)
          [0 .. pairs - 1]
   in a + b

-- bernoulli (exact copy of the benchmark recurrence).
choose :: Integer -> Integer -> Integer
choose n k
  | k < 0 || k > n = 0
  | k == 0 || k == n = 1
  | otherwise = product [n - k + 1 .. n] `div` product [1 .. k]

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

main :: IO ()
main = do
  mapM_ (\s -> putStrLn ("arith-residue-4096-32-" ++ show s ++ "="
    ++ show (arithKernel 4096 32 s `mod` 2147483647))) [0 .. 2]
  mapM_ (\s -> putStrLn ("show-fold-4096-" ++ show s ++ "="
    ++ show (showFold 4096 s))) [0 .. 1]
  putStrLn ("divmod-fold-256-2000-0=" ++ show (divmodFold 0 256 2000))
  mapM_ (\m -> let !b = bernoulli m
               in putStrLn ("bernoulli-fold-" ++ show m ++ "="
                 ++ show (abs (numerator b) + abs (denominator b)))) [10, 12]
