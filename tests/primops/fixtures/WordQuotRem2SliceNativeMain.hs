-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Word(W#), Word#)
import WordQuotRem2Slice

wqrPair :: Word -> Word -> Word -> (Word, Word)
wqrPair (W# h) (W# l) (W# d) = case wqr2 h l d of
  (# q, r #) -> (W# q, W# r)

wqrCases :: [(Word, Word, Word)] -> IO ()
wqrCases = mapM_ (\(h, l, d) -> print ("wqr2", h, l, d, wqrPair h l d))

-- Valid domain only: every row has a nonzero divisor with high < divisor.
main :: IO ()
main = wqrCases
  [(0,0,1), (0,1,1), (0,maxBound,1), (0,0,2), (1,0,2),
   (1,maxBound,2), (0,maxBound,3), (2,maxBound,3), (0,17,29), (5,7,6),
   (0,2^63,3), (0,maxBound,2^32-1), (2^32-2,maxBound,2^32-1),
   (0,12345,2^32), (2^32-1,0,2^32), (2^32-1,maxBound,2^32),
   (0,maxBound,2^32+1), (2^32,7,2^32+1), (0,maxBound,2^63-1),
   (2^63-2,5,2^63-1), (0,maxBound,2^63), (2^63-1,maxBound,2^63),
   (0,maxBound,2^63+1), (2^63,9,2^63+1), (0,0,maxBound),
   (0,1,maxBound), (0,maxBound,maxBound), (maxBound-1,0,maxBound),
   (maxBound-1,maxBound,maxBound), (maxBound-1,123456789,maxBound),
   (123456789,9876543210987654321,1000000007),
   (0,9876543210987654321,1000000007), (999999999,1,1000000007),
   (1000000006,maxBound,1000000007),
   (0,0x0123456789ABCDEF,0xFEDCBA9876543210),
   (7,0x0123456789ABCDEF,0xFEDCBA9876543210),
   (0xFEDCBA987654320F,0x0123456789ABCDEF,0xFEDCBA9876543210),
   (0,1,0x8000000000000000),
   (0x7FFFFFFFFFFFFFFF,0xFFFFFFFFFFFFFFFF,0x8000000000000000),
   (42,0,43), (42,maxBound,43), (0,maxBound-1,7), (6,maxBound-1,7),
   (1,1,0xFFFFFFFFFFFFFFFF)]
