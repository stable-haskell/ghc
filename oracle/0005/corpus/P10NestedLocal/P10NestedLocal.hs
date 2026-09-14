-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10NestedLocal (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let outer :: Int# -> Int#
      outer 0# = 0#
      outer i =
        let inner :: Int# -> Int#
            inner 0# = i
            inner j = n +# inner (j -# 1#)
         in inner 3# +# outer (i -# 1#)
   in outer n
