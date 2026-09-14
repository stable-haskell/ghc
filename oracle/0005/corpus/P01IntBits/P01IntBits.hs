-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01IntBits (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let a = andI# n 252645135#
      b = orI# a 256#
      c = xorI# b n
   in notI# c
