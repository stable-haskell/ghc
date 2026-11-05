{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 15: 64-bit word bit operations (Section 9).
-- Generates words with next(x) = 6364136223846793005*x + 1442695040888963407
-- mod 2^64; computes popcount, leading/trailing zero counts, byte swap, and
-- narrow/widen conversions; mixes every result. Explicit zero and extrema
-- cases are included. The wrapper variant routes the same operations
-- through local wrappers mirroring the pinned primops (relates to
-- foundation); it is not labelled as a reproduction of T23071.
module Main (main) where

import Data.Bits
import Data.List (foldl')
import Data.Word (Word16, Word32, Word64, Word8, byteSwap64)
import BenchmarkHarness (Params (..), runBenchmark)

paramWords :: Params -> Int
paramWords p = maybe 1_000_000 read (lookup "words" (pExtra p))

paramVariant :: Params -> String
paramVariant p = maybe "direct" id (lookup "variant" (pExtra p))

nextWord :: Word64 -> Word64
nextWord x = 6364136223846793005 * x + 1442695040888963407

-- Pinned-primop mirrors: these lower to the same primops as Data.Bits.
popCntW64 :: Word64 -> Int
popCntW64 = popCount

clzW64 :: Word64 -> Int
clzW64 = countLeadingZeros

ctzW64 :: Word64 -> Int
ctzW64 = countTrailingZeros

mixWord :: Bool -> Word64 -> Int
mixWord useWrapper w =
  pop + clz + ctz + fromIntegral swapped + narrow + wide
  where
    (pop, clz, ctz, swapped)
      | useWrapper = (popCntW64 w, clzW64 w, ctzW64 w, byteSwap64 w)
      | otherwise =
          (popCount w, countLeadingZeros w, countTrailingZeros w, byteSwap64 w)
    narrow = fromIntegral (fromIntegral w :: Word8) + fromIntegral (fromIntegral w :: Word16)
    wide = fromIntegral (fromIntegral (fromIntegral w :: Word32) :: Word64) `mod` 1000003

kernel :: Bool -> Int -> Int -> Int
kernel useWrapper count seed =
  foldl' (+) 0 [mixWord useWrapper w | w <- words_]
  where
    gen = take count (tail (iterate nextWord (fromIntegral seed)))
    words_ = 0 : maxBound : minBound : gen

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let count = paramWords params
      useWrapper = paramVariant params == "wrapper"
  pure $ \seed -> pure $! kernel useWrapper count seed

main :: IO ()
main = runBenchmark "word-bitops" prepare
