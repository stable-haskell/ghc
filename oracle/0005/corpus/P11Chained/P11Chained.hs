-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P11Chained (entry) where

import GHC.Exts

step :: Int# -> (# Int#, Int# #)
step k = (# quotInt# k 10#, remInt# k 10# #)
{-# NOINLINE step #-}

sum2 :: Int# -> (# Int#, Int# #)
sum2 k = case step k of (# q, r #) -> case step q of (# q2, r2 #) -> (# q2, r +# r2 #)
{-# NOINLINE sum2 #-}

entry :: Int# -> Int#
entry n = case sum2 n of (# a, b #) -> a *# 100# +# b
