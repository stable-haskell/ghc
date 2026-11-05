{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 13: fixed-width carry/overflow primops (Section 9).
-- Cycles through zero, one, extrema, powers of two, neighbors, and seeded
-- words; executes plusWord2#, addIntC#, and subIntC#; and compares every
-- result/carry with an Integer reference computation inside the workload.
-- Related to CarryOverflow.
module Main (main) where

import Data.Bits (finiteBitSize)
import Data.List (foldl')
import GHC.Exts
import GHC.Int (Int (I#))
import GHC.Word (Word (W#))
import BenchmarkHarness (Params (..), runBenchmark)

paramPairs :: Params -> Int
paramPairs p = maybe 100_000 read (lookup "pairs" (pExtra p))

wordWidth :: Integer
wordWidth = 2 ^ finiteBitSize (0 :: Word)

corpus :: Int -> [Word]
corpus seed =
  [ 0
  , 1
  , maxBound
  , maxBound - 1
  , 2 ^ (31 :: Int)
  , 2 ^ (32 :: Int)
  , 2 ^ (63 :: Int)
  , fromIntegral (abs seed `mod` (2 ^ (31 :: Int)))
  , fromIntegral ((abs seed * 1103515245 + 12345) `mod` (2 ^ (62 :: Int)))
  ]

plusW :: Word -> Word -> (Word, Word)
plusW (W# a#) (W# b#) = case plusWord2# a# b# of
  (# h#, l# #) -> (W# h#, W# l#)

addC :: Int -> Int -> (Int, Int)
addC (I# a#) (I# b#) = case addIntC# a# b# of
  (# s#, c# #) -> (I# s#, I# c#)

subC :: Int -> Int -> (Int, Int)
subC (I# a#) (I# b#) = case subIntC# a# b# of
  (# s#, c# #) -> (I# s#, I# c#)

-- One probe: primop results checked against the Integer reference; returns
-- folded residues or raises on mismatch.
probe :: Word -> Word -> (Int, Int)
probe x y
  | hi /= fromInteger (s `div` wordWidth) = error "carry-overflow: plusWord2# high mismatch"
  | lo /= fromInteger (s `mod` wordWidth) = error "carry-overflow: plusWord2# low mismatch"
  | sSum /= toInteger sa || cAdd /= carryRef siAdd = error "carry-overflow: addIntC# mismatch"
  | sDif /= toInteger ss || cSub /= carryRef siSub = error "carry-overflow: subIntC# mismatch"
  | otherwise = (fromIntegral lo + fromIntegral hi, sa + ss + cAdd + cSub)
  where
    (hi, lo) = plusW x y
    s = toInteger x + toInteger y
    xi = fromIntegral x :: Int
    yi = fromIntegral y :: Int
    (sa, cAdd) = addC xi yi
    (ss, cSub) = subC xi yi
    siAdd = toInteger xi + toInteger yi
    siSub = toInteger xi - toInteger yi
    sSum = toInteger sa
    sDif = toInteger ss
    carryRef t = if toInteger (fromInteger t :: Int) == t then 0 else 1

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let pairs = paramPairs params
  pure $ \seed ->
    let ws = corpus seed
        nw = length ws
        !(a, b) =
          foldl'
            ( \(x, y) i ->
                let (da, db) = probe (ws !! (i `mod` nw)) (ws !! ((i * 7 + 1) `mod` nw))
                 in (x + da, y + db)
            )
            (0, 0)
            [0 .. pairs - 1]
     in pure $! a + b

main :: IO ()
main = runBenchmark "carry-overflow" prepare
