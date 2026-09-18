-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module L02Partial34 (entry) where

import GHC.Exts

add :: Int# -> Int# -> Int#
add a b = a *# 36# +# b
{-# NOINLINE add #-}

apply1 :: (Int# -> Int#) -> Int#
apply1 f = f 34#
{-# NOINLINE apply1 #-}

entry :: Int# -> Int#
entry n = apply1 (add n)
