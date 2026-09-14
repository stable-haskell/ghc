-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P08SelfTail (entry) where

import GHC.Exts

loop :: Int# -> Int# -> Int#
loop 0# acc = acc
loop k acc = loop (k -# 1#) (acc +# andI# k 7#)
{-# NOINLINE loop #-}

entry :: Int# -> Int#
entry n = loop n 0#
