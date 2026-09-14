-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S6: an unboxed-tuple return consumed by case.
module S06Tuple (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case divMod7 n of
  (# q, r #) -> q *# 10# +# r

divMod7 :: Int# -> (# Int#, Int# #)
divMod7 k = (# quotInt# k 7#, remInt# k 7# #)
{-# NOINLINE divMod7 #-}
