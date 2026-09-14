-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P03Word16 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let w = wordToWord16# (int2Word# n)
   in word2Int# (word16ToWord# (plusWord16# (timesWord16# w w) (wordToWord16# 1000##)))
