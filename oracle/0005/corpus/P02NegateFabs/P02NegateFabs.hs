-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P02NegateFabs (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let d = negateDouble# (int2Double# n)
   in case fabsDouble# d ==## d of
        1# -> word2Int# (word64ToWord# (castDoubleToWord64# d))
        _ -> 0# -# word2Int# (word64ToWord# (castDoubleToWord64# (fabsDouble# d)))
