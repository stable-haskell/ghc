-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P10LocalTwice (entry) where

import GHC.Exts

-- | Two local known functions, mutually recursive, so that `local_known_functions`
-- buckets to `many` at BOTH levels. The shape is P10MutualLocal's, which holds
-- `many` at both; a non-recursive second function was removed at -O1 despite
-- NOINLINE. The depth stays tiny (ARGS 9), so no stack rule applies here.
entry :: Int# -> Int#
entry n =
  let f :: Int# -> Int#
      f 0# = n
      f k = 1# +# g (k -# 1#)
      {-# NOINLINE f #-}
      g :: Int# -> Int#
      g 0# = n *# 2#
      g k = 2# +# f (k -# 1#)
      {-# NOINLINE g #-}
   in f 3# +# g 2#
