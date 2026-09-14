-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10LocalTwice (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let f :: Int# -> Int#
      f k = k *# n +# 1#
      {-# NOINLINE f #-}
   in f (f 3#) +# f 5#
