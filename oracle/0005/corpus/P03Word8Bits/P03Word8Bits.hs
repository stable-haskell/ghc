-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P03Word8Bits (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let b = wordToWord8# (int2Word# n)
   in word2Int# (word8ToWord# (andWord8# (plusWord8# b (wordToWord8# 200##)) (notWord8# b)))
