-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P09NestedJoins (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let outer i acc = case i ==# n of
        1# -> acc
        _ ->
          let inner j a = case j ==# i of
                1# -> a
                _ -> inner (j +# 1#) (a +# 1#)
           in outer (i +# 1#) (inner 0# acc)
   in outer 0# 0#
