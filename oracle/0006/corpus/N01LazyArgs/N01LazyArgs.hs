-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N01LazyArgs (entry) where

import GHC.Exts

data Box = Box Int#

mk :: Int# -> Box
mk k = Box (k *# 2#)
{-# NOINLINE mk #-}

pick :: Int# -> Box -> Box -> Int#
pick 0# a _ = case a of Box x -> x
pick _ _ b = case b of Box y -> y
{-# NOINLINE pick #-}

entry :: Int# -> Int#
entry n = pick (remInt# n 2#) (mk n) (mk (n +# 1#))
