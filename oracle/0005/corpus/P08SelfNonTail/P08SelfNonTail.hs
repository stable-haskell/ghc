-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P08SelfNonTail (entry) where

import GHC.Exts

-- | A known non-tail call beside the self call, so `known_nontail_calls` counts
-- two and buckets to `many` rather than `1`, which is what separates this
-- program from P08DeepProduct under freeze §7.5. `ident` is the identity, so
-- the printed result and the recursion depth are exactly as before.
ident :: Int# -> Int#
ident k = k
{-# NOINLINE ident #-}

sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo k = ident k +# sumTo (k -# 1#)
{-# NOINLINE sumTo #-}

entry :: Int# -> Int#
entry n = sumTo n
