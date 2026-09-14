-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01IntArith (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let a = n *# 6364136223846793005#
      b = a +# 1442695040888963407#
      c = b -# (n *# n)
   in negateInt# c
