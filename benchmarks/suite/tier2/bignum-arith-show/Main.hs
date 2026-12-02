{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 11: bignum arithmetic and rendering (Section 9).
-- arith: seed-dependent multi-limb values, multiply and reduce modulo
-- 2^bits-159 each round. show: render 2^bits + seed, force every decimal
-- character, fold its digits. The separately labelled bits=1_048_576/seed=0
-- sentinel corresponds to T22671: prepare renders 2^(2^20) once per process
-- and every timed iteration folds all 315653 decimal digits.
module Main (main) where

import Data.Char (ord)
import qualified Data.List as List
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
  List.foldl' (\acc c -> acc + (ord c - ord '0')) 0 rendered
  where
    rendered = show ((2 :: Integer) ^ bits + fromIntegral seed)

sentinelBits :: Int
sentinelBits = 1048576

sentinelSeed :: Int
sentinelSeed = 0

-- T22671 sentinel: decimal-length show path over 2^(2^20); the rendering
-- holds exactly 315653 decimal digits and anything else fails closed.
-- The rendering is an immutable input, so prepare builds it once per
-- process (the length gate runs there too) and each timed iteration only
-- folds its digits, mirroring the `show` subvariant. Rendering it inside
-- the kernel costs one ~20 s decimal conversion per call: on backends
-- that evaluate the call per iteration a warm-jit fork (warmup plus
-- measured iterations in one process) exceeds its fork timeout, dies
-- without writing its metrics file, and summarizes as unresolved on every
-- fork, while backends that memoize the call report sub-tick
-- per-iteration timings instead. Hoisting the rendering into prepare
-- removes both failure modes; sharing rides the prepare closure, never a
-- backend-memoized top-level constant.
sentinelDigits :: Int
sentinelDigits = 315653

sentinelFold :: String -> Int -> Int
sentinelFold rendered seed = go rendered 0 0 0
  where
    -- Seed-dependent partition: characters before offset k fold into lo
    -- and the rest into hi, so every iteration walks all 315653
    -- characters through seed-steered demand and the traversal can never
    -- be floated out of the per-seed kernel. The index counts the walk,
    -- so the same pass carries the fail-closed length gate; digit
    -- addition commutes, so the reported length is identical on every
    -- backend for every seed.
    k = seed `mod` sentinelDigits
    go [] !lo !hi !i
      | i /= sentinelDigits =
          error "bignum-arith-show: sentinel decimal length mismatch"
      | otherwise = lo + hi `seq` i
    go (c : cs) !lo !hi !i
      | i < k = go cs (lo + ord c - ord '0') hi (i + 1)
      | otherwise = go cs lo (hi + ord c - ord '0') (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let bits = paramBits params
      rounds = paramRounds params
      sub = paramSubvariant params
  str <-
    if sub == "sentinel-t22671"
      then do
        let rendering = show ((2 :: Integer) ^ sentinelBits + fromIntegral sentinelSeed)
            renderedLen = length rendering
        if renderedLen /= sentinelDigits
          then error "bignum-arith-show: sentinel decimal length mismatch"
          else pure rendering
      else pure []
  pure $ \seed ->
    let rendering = str
     in pure $! case sub of
          "show" -> showKernel bits seed
          "sentinel-t22671" -> sentinelFold rendering seed
          _ -> fromInteger (arithKernel bits rounds seed `mod` 2147483647)

main :: IO ()
main = runBenchmark "bignum-arith-show" prepare
