-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P11Triple (entry) where

import GHC.Exts

three :: Int# -> (# Int#, Word#, Int# #)
three k = (# k +# 1#, int2Word# (k *# k), k -# 1# #)
{-# NOINLINE three #-}

entry :: Int# -> Int#
entry n = case three n of (# a, b, c #) -> a +# word2Int# b +# c
