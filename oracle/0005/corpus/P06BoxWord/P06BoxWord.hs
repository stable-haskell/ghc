-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P06BoxWord (entry) where

import GHC.Exts

wrapW :: Word# -> Word
wrapW w = W# (xor# w 255##)
{-# OPAQUE wrapW #-}

entry :: Int# -> Int#
entry n = case wrapW (int2Word# n) of W# r -> word2Int# r
