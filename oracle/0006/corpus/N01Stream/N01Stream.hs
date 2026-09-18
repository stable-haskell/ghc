-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N01Stream (entry) where

import GHC.Exts

data Stream = Cons Int# Stream

from :: Int# -> Stream
from k = Cons k (from (k +# 1#))
{-# NOINLINE from #-}

entry :: Int# -> Int#
entry n = case from n of Cons _ s -> case s of Cons _ t -> case t of Cons x _ -> x
