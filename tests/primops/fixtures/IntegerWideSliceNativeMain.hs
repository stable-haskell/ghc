-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts (Int(I#), Word(W#))
import IntegerWideSlice

main :: IO ()
main = do
  mapM_ (\(I# a, I# b) -> case wide a b of
    (# flag, high, low #) -> print ("wide", I# a, I# b, (I# flag, I# high, I# low)))
    [(0,0), (7,9), (-7,9), (-7,-9), (minBound,1), (minBound,-1),
     (maxBound,2), (minBound,2), (minBound,minBound), (maxBound,maxBound),
     (4294967296,4294967296), (-4294967296,4294967296)]
  mapM_ (\(I# a, I# b) -> case quot32 a b of
    (# q, r #) -> print ("quot32", I# a, I# b, (I# q, I# r)))
    [(42,6), (-7,3), (7,-3), (-7,-3), (-2147483648,1),
     (-2147483648,-1), (2147483647,3), (-2147483647,3), (4294967295,3)]
  mapM_ (\(W# a, W# b) -> case word32 a b of
    (# q, r #) -> print ("word32", W# a, W# b, (W# q, W# r)))
    [(42,6), (4294967295,3), (2147483648,7), (4294967295,2147483648),
     (1,4294967295), (0,3), (8589934591,3)]
