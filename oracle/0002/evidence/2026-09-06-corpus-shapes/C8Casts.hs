-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedSums, UnboxedTuples #-}
-- Exercises the getCasts families unarise inserts when unboxed-sum slots
-- are shared between differently-represented payloads.
module C8Casts (addrPair, widthPair, wordPair) where

import GHC.Exts

-- Smallest Addr pair: Int# and Addr# share a WordSlot, so unarise must cast.
addrPair :: (# Int# | Addr# #) -> Int#
addrPair x = case x of
  (# i | #) -> i
  (# | a #) -> addr2Int# a

-- Width-64: Int# and Int64# share a slot on 64-bit.
widthPair :: (# Int# | Int64# #) -> Int#
widthPair x = case x of
  (# i | #) -> i
  (# | j #) -> int64ToInt# j

-- Word family: Word# and Word8# share a slot.
wordPair :: (# Word# | Word8# #) -> Word#
wordPair x = case x of
  (# w | #) -> w
  (# | b #) -> word8ToWord# b
