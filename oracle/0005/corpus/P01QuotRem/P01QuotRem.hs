-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01QuotRem (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let q = quotInt# n 7#
      r = remInt# n 7#
      wq = quotWord# (int2Word# n) 10##
      wr = remWord# (int2Word# n) 10##
   in q *# 11# +# r +# word2Int# (plusWord# wq wr)
