-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedSums, UnboxedTuples #-}
-- Width-conversion casts only. No Addr# payload, so no address casts.
module C8Widths (widthPair, wordPair) where
import GHC.Exts
widthPair :: (# Int# | Int64# #) -> Int#
widthPair x = case x of
  (# i | #) -> i
  (# | j #) -> int64ToInt# j
wordPair :: (# Word# | Word8# #) -> Word#
wordPair x = case x of
  (# w | #) -> w
  (# | b #) -> word8ToWord# b
