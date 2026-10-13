-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts (Word(W#), Word#)
import WordAdd2Slice

widePair :: (Word# -> Word# -> (# Word#, Word# #)) -> Word -> Word -> (Word, Word)
widePair op (W# a) (W# b) = case op a b of
  (# high, low #) -> (W# high, W# low)

-- Shared bit-identically with WordAdd2Check's PAIRS (unsigned decimals).
-- Covers zero, maxBound, carry-out/no-carry boundaries, value-aliased
-- (a == b) and disjoint operands, commuted pairs, the signed-overflow
-- confusers (2^63-1,1 carries nothing; maxBound,1 carries), 32-bit
-- limbs, and complementary nibbles.
pairs :: [(Word, Word)]
pairs =
  [ (0, 0)
  , (0, maxBound), (maxBound, 0)
  , (maxBound, 1), (1, maxBound)
  , (maxBound, maxBound)
  , (maxBound-1, 1), (maxBound-1, 2)
  , (maxBound-7, 7), (7, maxBound-7)
  , (2^63-1, 1), (1, 2^63-1)
  , (2^63-1, 2^63-1)
  , (2^63, 2^63)
  , (2^63, 2^63-1)
  , (2^32-1, 1)
  , (2^32-1, 2^32)
  , (2^32, 2^32)
  , (17, 29)
  , (42, 42)
  , (0x0123456789ABCDEF, 0xFEDCBA9876543210)
  , (0xFEDCBA9876543210, 0x0123456789ABCDEF)
  , (0x8000000000000001, 0x8000000000000001)
  , (12345678901234567890, 9876543210987654321)
  , (5, 7)
  , (0, 1)
  , (1, 1)
  , (0x8000000000000000, 0x7FFFFFFFFFFFFFFF)
  , (0x8000000000000000, 0x8000000000000000)
  , (3, maxBound-1)
  ]

main :: IO ()
main = mapM_ (\(a, b) ->
  let (hi, lo) = widePair wideadd2 a b
  in putStrLn ("wideadd2 " ++ show a ++ " " ++ show b ++ " " ++ show hi ++ " " ++ show lo)) pairs
