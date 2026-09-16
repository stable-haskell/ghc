-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07TwoArgs (entry) where

import GHC.Exts

combine :: Int# -> Int# -> Int#
combine a b = a *# 10# -# b
{-# NOINLINE combine #-}

-- | One known call in tail position and one not, so (1, 1): distinct from
-- P07Chain's (1, many) in a component P07's predicate names (§7.5).
entry :: Int# -> Int#
entry n = combine (combine n 3#) 7#
