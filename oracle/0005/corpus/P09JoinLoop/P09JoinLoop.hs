-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P09JoinLoop (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let go i acc = case i ==# n of
        1# -> acc
        _ -> go (i +# 1#) (acc +# remInt# i 7#)
   in go 0# 0#
