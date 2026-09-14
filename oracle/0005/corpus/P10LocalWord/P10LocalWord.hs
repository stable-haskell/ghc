-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10LocalWord (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let w = int2Word# n
      h :: Word# -> Word#
      h 0## = w
      h k = xor# w (timesWord# k (h (minusWord# k 1##)))
   in word2Int# (h w)
