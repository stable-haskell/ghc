-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01WordBits (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let w = int2Word# n
      a = and# w 4042322160##
      b = or# a 15##
      c = xor# b 255##
   in word2Int# (not# c)
