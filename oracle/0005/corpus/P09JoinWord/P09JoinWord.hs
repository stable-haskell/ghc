-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P09JoinWord (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let k = int2Word# n
      go i acc = case i of
        0## -> acc
        _ -> go (minusWord# i 1##) (xor# acc (timesWord# i k))
   in word2Int# (go k 0##)
