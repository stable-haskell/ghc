-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S05Apply02 (entry) where

import GHC.Exts

add :: Int# -> Int# -> Int#
add a b = a *# 2# +# b
{-# NOINLINE add #-}

apply1 :: (Int# -> Int#) -> Int#
apply1 f = f 12#
{-# NOINLINE apply1 #-}

entry :: Int# -> Int#
entry n = apply1 (add n)
