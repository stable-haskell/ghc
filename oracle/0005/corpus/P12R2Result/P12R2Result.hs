-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12R2Result (entry) where

import GHC.Exts
import P12R2ResultLib

value :: R -> Int#
value r = case swapR r of
  Ok k -> k
  Err w -> word2Int# w

-- Both constructors are built, swapped and matched in one run.
entry :: Int# -> Int#
entry n = value (Err (int2Word# n)) +# 1000# *# value (Ok n)
