-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P02SqrtDivide (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case n of
  0# -> word2Int# (word64ToWord# (castDoubleToWord64# (sqrtDouble# 2.0##)))
  _ -> word2Int# (word64ToWord# (castDoubleToWord64# (7.0## /## 3.0##)))
