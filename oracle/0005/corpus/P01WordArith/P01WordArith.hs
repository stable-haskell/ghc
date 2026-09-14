-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01WordArith (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let w = int2Word# n
      a = timesWord# w 2862933555777941757##
      b = plusWord# a 3037000493##
      c = minusWord# b w
   in word2Int# c
