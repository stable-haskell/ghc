-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P08SelfNonTail (entry) where

import GHC.Exts

sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo k = k +# sumTo (k -# 1#)
{-# NOINLINE sumTo #-}

entry :: Int# -> Int#
entry n = sumTo n
