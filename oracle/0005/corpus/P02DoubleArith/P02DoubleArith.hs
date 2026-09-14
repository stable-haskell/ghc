-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P02DoubleArith (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let d = int2Double# n
   in word2Int# (word64ToWord# (castDoubleToWord64# ((d *## 3.0##) +## 1.5##)))
