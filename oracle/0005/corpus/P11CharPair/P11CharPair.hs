-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P11CharPair (entry) where

import GHC.Exts

nextChar :: Char# -> Int# -> (# Char#, Int# #)
nextChar c k = (# chr# (ord# c +# k), ord# c #)
{-# NOINLINE nextChar #-}

entry :: Int# -> Int#
entry n = case nextChar 'A'# n of (# c, o #) -> ord# c *# 1000# +# o
