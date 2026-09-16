-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07WordCall (entry) where

import GHC.Exts

mix :: Word# -> Word# -> Word#
mix a b = xor# (timesWord# a 31##) b
{-# NOINLINE mix #-}

-- | A single known non-tail call, so (0, 1): distinct from P07CharCall's
-- (0, many) in a component P07's predicate names (§7.5).
entry :: Int# -> Int#
entry n = word2Int# (mix (int2Word# n) 5##)
