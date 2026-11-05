{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 11: bignum arithmetic and rendering (Section 9).
-- arith: seed-dependent multi-limb values, multiply and reduce modulo
-- 2^bits-159 each round. show: render 2^bits + seed, force every decimal
-- character, fold its digits. A separately labelled bits=1_048_576/seed=0
-- sentinel corresponds to T22671 and may timeout.
module Main (main) where

import Data.Char (ord)
import Data.List (foldl')
import BenchmarkHarness (Params (..), runBenchmark)

paramBits :: Params -> Int
paramBits p = maybe 4096 read (lookup "bits" (pExtra p))

paramRounds :: Params -> Int
paramRounds p = maybe 32 read (lookup "rounds" (pExtra p))

paramSubvariant :: Params -> String
paramSubvariant p = case lookup "variant" (pExtra p) of
  Just v -> v
  Nothing -> maybe "arith" id (lookup "subvariant" (pExtra p))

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

showKernel :: Int -> Int -> Int
showKernel bits seed =
  foldl' (\acc c -> acc + (ord c - ord '0')) 0 rendered
  where
    rendered = show ((2 :: Integer) ^ bits + fromIntegral seed)

sentinelBits :: Int
sentinelBits = 1048576

sentinelSeed :: Int
sentinelSeed = 0

-- T22671 sentinel: decimal-length show path over 2^(2^20); the rendering
-- must hold exactly 315653 decimal digits.
sentinelKernel :: Int
sentinelKernel =
  let rendered = show ((2 :: Integer) ^ (2 ^ (20 :: Int)) + fromIntegral sentinelSeed)
      n = length rendered
   in if n /= 315653
        then error "bignum-arith-show: sentinel decimal length mismatch"
        else n

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let bits = paramBits params
      rounds = paramRounds params
      sub = paramSubvariant params
  pure $ \seed ->
    pure $! case sub of
      "show" -> showKernel bits seed
      "sentinel-t22671" -> sentinelKernel
      _ -> fromInteger (arithKernel bits rounds seed `mod` 2147483647)

main :: IO ()
main = runBenchmark "bignum-arith-show" prepare
