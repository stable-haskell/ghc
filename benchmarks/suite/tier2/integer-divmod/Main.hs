{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 12: signed Integer division and remainder (Section 9).
-- Generates signed numerators and nonzero signed denominators around powers
-- of two, evaluates both quotRem and divMod, checks reconstruction,
-- remainder bounds, and sign laws, and folds quotient/remainder residues.
-- Related to T8726. Signed division excludes zero denominators; no
-- negative-to-Natural conversions occur.
module Main (main) where

import Data.List (foldl')
import BenchmarkHarness (Params (..), runBenchmark)

paramBits :: Params -> Int
paramBits p = maybe 256 read (lookup "bits" (pExtra p))

paramPairs :: Params -> Int
paramPairs p = maybe 2000 read (lookup "pairs" (pExtra p))

-- Deterministic signed value around 2^k.
signedAround :: Int -> Int -> Int -> Integer
signedAround seed i k =
  let mag = 2 ^ k :: Integer
      span = 2 * mag + 1
      v = (fromIntegral seed * 1103515245 + fromIntegral i * 12345) `mod` span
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

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let bits = paramBits params
      pairs = paramPairs params
  pure $ \seed ->
    let !(a, b) =
          foldl'
            ( \(x, y) i ->
                let (dq, dr) = checkPair (pairAt seed i bits)
                 in (x + dq, y + dr)
            )
            (0, 0)
            [0 .. pairs - 1]
     in pure $! fromInteger (a + b)

main :: IO ()
main = runBenchmark "integer-divmod" prepare
