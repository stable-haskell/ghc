-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07CharCall (entry) where

import GHC.Exts

shift :: Char# -> Int# -> Char#
shift c k = chr# (ord# c +# k)
{-# NOINLINE shift #-}

entry :: Int# -> Int#
entry n = ord# (shift (shift 'a'# n) 2#)
