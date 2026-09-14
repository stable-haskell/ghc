-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P03Wide64 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let i = intToInt64# n
      w = wordToWord64# (int2Word# n)
   in int64ToInt# (timesInt64# i (intToInt64# 3#)) +# word2Int# (word64ToWord# (plusWord64# w (wordToWord64# 5##)))
