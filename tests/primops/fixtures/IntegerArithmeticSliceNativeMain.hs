-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Int(I#), Int#, Word(W#), Word#)
import IntegerArithmeticSlice

intPair :: (Int# -> Int# -> (# Int#, Int# #)) -> Int -> Int -> (Int, Int)
intPair op (I# a) (I# b) = case op a b of
  (# first, second #) -> (I# first, I# second)

wordPair :: (Word# -> Word# -> (# Word#, Word# #)) -> Word -> Word -> (Word, Word)
wordPair op (W# a) (W# b) = case op a b of
  (# first, second #) -> (W# first, W# second)

intCases :: String -> (Int# -> Int# -> (# Int#, Int# #)) -> [(Int, Int)] -> IO ()
intCases name op = mapM_ (\(a, b) -> print (name, a, b, intPair op a b))

wordCases :: String -> (Word# -> Word# -> (# Word#, Word# #)) -> [(Word, Word)] -> IO ()
wordCases name op = mapM_ (\(a, b) -> print (name, a, b, wordPair op a b))

main :: IO ()
main = do
  intCases "addC" addC
    [(0,0), (17,29), (-1,1), (-7,-3), (maxBound,1), (minBound,-1),
     (minBound,minBound), (maxBound,maxBound), (minBound,maxBound)]
  intCases "subC" subC
    [(0,0), (17,29), (-1,1), (-7,-3), (minBound,1), (maxBound,-1),
     (minBound,minBound), (maxBound,minBound), (minBound,maxBound)]
  intCases "quot8" quot8
    [(42,6), (-7,3), (7,-3), (-7,-3), (-128,1), (-128,-1), (127,3),
     (-127,3), (0,-1), (255,3)]
  wordCases "word8" word8
    [(42,6), (255,3), (128,7), (255,128), (1,255), (0,3), (511,3)]
  intCases "quot16" quot16
    [(42,6), (-7,3), (7,-3), (-7,-3), (-32768,1), (-32768,-1),
     (32767,3), (-32767,3), (0,-1), (65535,3)]
  wordCases "word16" word16
    [(42,6), (65535,3), (32768,7), (65535,32768), (1,65535), (0,3), (131071,3)]
