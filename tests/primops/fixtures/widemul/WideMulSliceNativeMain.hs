-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Int(I#), Int#, Word(W#), Word#)
import WideMulSlice

widePair :: (Word# -> Word# -> (# Word#, Word# #)) -> Word -> Word -> (Word, Word)
widePair op (W# a) (W# b) = case op a b of
  (# high, low #) -> (W# high, W# low)

wideCases :: [(Word, Word)] -> IO ()
wideCases = mapM_ (\(a, b) -> print ("widemul", a, b, widePair widemul a b))

mayoCases :: [(Int, Int)] -> IO ()
mayoCases = mapM_ (\(x@(I# a), y@(I# b)) -> print ("mayoflo", x, y, I# (mayoflo a b)))

main :: IO ()
main = do
  wideCases
    [(0,0), (0,maxBound), (1,1), (1,maxBound), (maxBound,maxBound),
     (2^32,2^32), (2^32-1,2^32-1), (2^63,2), (2^63,2^63),
     (maxBound,2), (17,29), (12345678901234567890,9876543210987654321)]
  mayoCases
    [(0,0), (1,1), (0,minBound), (maxBound,1), (maxBound,2),
     (minBound,1), (minBound,-1), (minBound,minBound),
     (maxBound,maxBound), (3037000499,3037000499),
     (3037000500,3037000500), (-7,9)]
