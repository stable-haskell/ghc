-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10LocalRec (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let go :: Int# -> Int#
      go 0# = n
      go k = 1# +# go (k -# 1#)
   in go n
