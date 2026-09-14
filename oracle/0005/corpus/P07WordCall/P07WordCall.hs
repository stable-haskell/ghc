-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07WordCall (entry) where

import GHC.Exts

mix :: Word# -> Word# -> Word#
mix a b = xor# (timesWord# a 31##) b
{-# NOINLINE mix #-}

entry :: Int# -> Int#
entry n = word2Int# (mix (mix (int2Word# n) 5##) 9##)
