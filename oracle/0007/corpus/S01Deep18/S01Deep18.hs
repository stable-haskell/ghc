-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S01Deep18 (entry) where

import GHC.Exts

ident :: Int# -> Int#
ident k = k
{-# NOINLINE ident #-}

sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo k = ident k +# sumTo (k -# 1#)
{-# NOINLINE sumTo #-}

entry :: Int# -> Int#
entry n = sumTo n +# 18#
