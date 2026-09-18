-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module L02Partial27 (entry) where

import GHC.Exts

add :: Int# -> Int# -> Int#
add a b = a *# 29# +# b
{-# NOINLINE add #-}

apply1 :: (Int# -> Int#) -> Int#
apply1 f = f 27#
{-# NOINLINE apply1 #-}

entry :: Int# -> Int#
entry n = apply1 (add n)
