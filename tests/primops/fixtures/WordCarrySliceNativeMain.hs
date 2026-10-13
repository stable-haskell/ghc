-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Int(I#), Int#, Word(W#), Word#)
import WordCarrySlice

carryPair :: (Word# -> Word# -> (# Word#, Int# #)) -> Word -> Word -> (Word, Int)
carryPair op (W# a) (W# b) = case op a b of
  (# low, c #) -> (W# low, I# c)

widePair :: (Word# -> Word# -> (# Word#, Word# #)) -> Word -> Word -> (Word, Word)
widePair op (W# a) (W# b) = case op a b of
  (# high, low #) -> (W# high, W# low)

carryCases :: String -> (Word# -> Word# -> (# Word#, Int# #)) -> [(Word, Word)] -> IO ()
carryCases name op = mapM_ (\(a, b) -> print (name, a, b, carryPair op a b))

wideCases :: String -> (Word# -> Word# -> (# Word#, Word# #)) -> [(Word, Word)] -> IO ()
wideCases name op = mapM_ (\(a, b) -> print (name, a, b, widePair op a b))

main :: IO ()
main = do
  carryCases "addC" addC
    [(0,0), (17,29), (maxBound,0), (maxBound,1), (maxBound,maxBound), (1,maxBound),
     (2^63-1,1), (2^63-1,2^63-1), (2^63,2^63), (2^32-1,2^32), (maxBound-1,3),
     (12345678901234567890,9876543210987654321)]
  carryCases "subC" subC
    [(0,0), (29,17), (17,29), (0,1), (1,0), (maxBound,maxBound),
     (maxBound,0), (0,maxBound), (2^63,1), (5,7), (2^63-1,maxBound),
     (12345678901234567890,9876543210987654321)]
  wideCases "wideadd" wideadd
    [(0,0), (17,29), (maxBound,1), (maxBound,maxBound), (2^63-1,1), (2^63,2^63),
     (1,maxBound), (0,maxBound), (2^32-1,1), (maxBound-1,3), (7,maxBound-7),
     (12345678901234567890,9876543210987654321)]
