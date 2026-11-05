{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 1: strict tail recursion (Section 9).
-- int64 variant: add (i xor seed) for i=1..n over Int64, masked sum.
-- integer-tail variant: same recurrence over Integer (connects to T5920).
module Main (main) where

import Data.Bits (xor, (.&.))
import Data.Int (Int64)
import BenchmarkHarness (Params (..), runBenchmark)

paramN :: Params -> Int
paramN p = maybe 1_000_000 read (lookup "n" (pExtra p))

paramVariant :: Params -> String
paramVariant p = maybe "int64" id (lookup "variant" (pExtra p))

tailSum64 :: Int -> Int -> Int
tailSum64 n seed = fromIntegral (go 0 1 .&. 0x7fffffff)
  where
    s = fromIntegral seed :: Int64
    nn = fromIntegral n :: Int64
    go !acc i
      | i > nn = acc
      | otherwise = go (acc + (i `xor` s)) (i + 1)

integerTail :: Int -> Int -> Int
integerTail n seed = fromIntegral (go 0 1 .&. 0x7fffffff)
  where
    s = fromIntegral seed :: Integer
    go !acc i
      | i > n = acc
      | otherwise = go (acc + (fromIntegral i `xor` s)) (i + 1)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = paramN params
      variant = paramVariant params
  pure $ \seed ->
    pure $! case variant of
      "integer-tail" -> integerTail n seed
      _ -> tailSum64 n seed

main :: IO ()
main = runBenchmark "tail-sum" prepare
