{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 15: 64-bit word bit operations (Section 9).
-- Generates words with next(x) = 6364136223846793005*x + 1442695040888963407
-- mod 2^64; computes popcount, leading/trailing zero counts, byte swap, and
-- narrow/widen conversions; mixes every result. Explicit zero and extrema
-- cases are included. The direct variant calls the raw GHC primops
-- (popCnt64#, clz64#, ctz64#, byteSwap64#) inline; the wrapper variant
-- routes the same operations through boxed Data.Bits / GHC.Word wrappers
-- behind NOINLINE boundaries, so the two variants exercise distinct paths.
-- Neither variant is labelled as a reproduction of T23071.
module Main (main) where

import Data.Bits (countLeadingZeros, countTrailingZeros, popCount)
import qualified Data.List as List
import Data.Word (Word16, Word32, Word64, Word8, byteSwap64)
import GHC.Exts
  ( Int (..),
    byteSwap64#,
    clz64#,
    ctz64#,
    popCnt64#,
    word2Int#,
  )
import GHC.Word (Word64 (W64#))
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

paramWords :: Params -> Int
paramWords p = parseParam p "words" 1_000_000

paramVariant :: Params -> String
paramVariant p = maybe "direct" id (lookup "variant" (pExtra p))

nextWord :: Word64 -> Word64
nextWord x = 6364136223846793005 * x + 1442695040888963407

-- Direct raw-primop operations, inlined at each use site.
directPop :: Word64 -> Int
directPop (W64# w#) = I# (word2Int# (popCnt64# w#))

directClz :: Word64 -> Int
directClz (W64# w#) = I# (word2Int# (clz64# w#))

directCtz :: Word64 -> Int
directCtz (W64# w#) = I# (word2Int# (ctz64# w#))

directSwap :: Word64 -> Word64
directSwap (W64# w#) = W64# (byteSwap64# w#)

-- Boxed wrappers behind NOINLINE boundaries: distinct code path.
{-# NOINLINE wrapPop #-}
wrapPop :: Word64 -> Int
wrapPop = popCount

{-# NOINLINE wrapClz #-}
wrapClz :: Word64 -> Int
wrapClz = countLeadingZeros

{-# NOINLINE wrapCtz #-}
wrapCtz :: Word64 -> Int
wrapCtz = countTrailingZeros

{-# NOINLINE wrapSwap #-}
wrapSwap :: Word64 -> Word64
wrapSwap = byteSwap64

mixWord :: Bool -> Word64 -> Int
mixWord useWrapper w =
  pop + clz + ctz + fromIntegral swapped + narrow + wide
  where
    (pop, clz, ctz, swapped)
      | useWrapper = (wrapPop w, wrapClz w, wrapCtz w, wrapSwap w)
      | otherwise = (directPop w, directClz w, directCtz w, directSwap w)
    narrow = fromIntegral (fromIntegral w :: Word8) + fromIntegral (fromIntegral w :: Word16)
    wide = fromIntegral (fromIntegral (fromIntegral w :: Word32) :: Word64) `mod` 1000003

kernel :: Bool -> Int -> Int -> Int
kernel useWrapper count seed =
  List.foldl' (+) 0 [mixWord useWrapper w | w <- words_]
  where
    gen = take count (drop 1 (iterate nextWord (fromIntegral seed)))
    words_ = 0 : maxBound : minBound : gen

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let count = paramWords params
      useWrapper = paramVariant params == "wrapper"
  pure $ \seed -> pure $! kernel useWrapper count seed

main :: IO ()
main = runBenchmark "word-bitops" prepare
