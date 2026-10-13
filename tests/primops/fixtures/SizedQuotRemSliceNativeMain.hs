-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Int(I#), Int#, Word(W#), Word#)
import SizedQuotRemSlice

intSingle :: (Int# -> Int# -> Int#) -> Int -> Int -> Int
intSingle op (I# a) (I# b) = I# (op a b)

wordSingle :: (Word# -> Word# -> Word#) -> Word -> Word -> Word
wordSingle op (W# a) (W# b) = W# (op a b)

intPair :: (Int# -> Int# -> (# Int#, Int# #)) -> Int -> Int -> (Int, Int)
intPair op (I# a) (I# b) = case op a b of
  (# first, second #) -> (I# first, I# second)

wordPair :: (Word# -> Word# -> (# Word#, Word# #)) -> Word -> Word -> (Word, Word)
wordPair op (W# a) (W# b) = case op a b of
  (# first, second #) -> (W# first, W# second)

intSingleCases :: String -> (Int# -> Int# -> Int#) -> [(Int, Int)] -> IO ()
intSingleCases name op =
  mapM_ (\(a, b) -> print (name, a, b, intSingle op a b))

wordSingleCases :: String -> (Word# -> Word# -> Word#) -> [(Word, Word)] -> IO ()
wordSingleCases name op =
  mapM_ (\(a, b) -> print (name, a, b, wordSingle op a b))

intPairCases :: String -> (Int# -> Int# -> (# Int#, Int# #)) -> [(Int, Int)] -> IO ()
intPairCases name op = mapM_ (\(a, b) -> print (name, a, b, intPair op a b))

wordPairCases :: String -> (Word# -> Word# -> (# Word#, Word# #)) -> [(Word, Word)] -> IO ()
wordPairCases name op = mapM_ (\(a, b) -> print (name, a, b, wordPair op a b))

-- No b == 0 anywhere: native divide-by-zero raises, the JVM leg throws
-- ArithmeticException (pinned by SizedQuotRemCheck, same fail-fast path as
-- the established scalar quot/rem emitters); the two are not byte-compared.
int8Cases :: [(Int, Int)]
int8Cases =
  [(42,6), (-7,3), (7,-3), (-7,-3), (-128,1), (-128,-1), (127,3),
   (-127,3), (0,-1), (255,3), (1,-128), (-1,127)]

word8Cases :: [(Word, Word)]
word8Cases =
  [(42,6), (255,3), (128,7), (255,128), (1,255), (0,3), (511,3), (256,255)]

int16Cases :: [(Int, Int)]
int16Cases =
  [(42,6), (-7,3), (7,-3), (-7,-3), (-32768,1), (-32768,-1), (32767,3),
   (-32767,3), (0,-1), (65535,3), (1,-32768), (-1,32767)]

word16Cases :: [(Word, Word)]
word16Cases =
  [(42,6), (65535,3), (32768,7), (65535,32768), (1,65535), (0,3),
   (131071,3), (65536,65535)]

main :: IO ()
main = do
  intSingleCases "q8" q8 int8Cases
  intSingleCases "r8" r8 int8Cases
  wordSingleCases "wq8" wq8 word8Cases
  wordSingleCases "wr8" wr8 word8Cases
  intSingleCases "q16" q16 int16Cases
  intSingleCases "r16" r16 int16Cases
  wordSingleCases "wq16" wq16 word16Cases
  wordSingleCases "wr16" wr16 word16Cases
  intPairCases "pq8" pq8 int8Cases
  wordPairCases "pw8" pw8 word8Cases
  intPairCases "pq16" pq16 int16Cases
  wordPairCases "pw16" pw16 word16Cases
