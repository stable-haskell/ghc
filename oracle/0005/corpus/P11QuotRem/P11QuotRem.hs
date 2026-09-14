-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P11QuotRem (entry) where

import GHC.Exts

split :: Int# -> (# Int#, Int# #)
split k = (# quotInt# k 7#, remInt# k 7# #)
{-# NOINLINE split #-}

entry :: Int# -> Int#
entry n = case split n of (# q, r #) -> q *# 10# +# r
