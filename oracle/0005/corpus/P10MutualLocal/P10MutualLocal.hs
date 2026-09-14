-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10MutualLocal (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let ev :: Int# -> Int#
      ev 0# = n
      ev k = 1# +# od (k -# 1#)
      {-# NOINLINE ev #-}
      od :: Int# -> Int#
      od 0# = notI# n
      od k = 2# +# ev (k -# 1#)
      {-# NOINLINE od #-}
   in ev n
