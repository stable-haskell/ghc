-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P02FloatArith (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let f = int2Float# n
   in word2Int# (word32ToWord# (castFloatToWord32# (minusFloat# (timesFloat# f 0.5#) 2.25#)))
