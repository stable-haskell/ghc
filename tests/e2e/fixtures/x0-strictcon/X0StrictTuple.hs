-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | X0 adjacent positive: a function returning an unboxed tuple keeps a
-- tuple StgConApp in codegen-input STG; its arg_reps stay empty.
module X0StrictTuple (entry) where

import GHC.Exts

mkTup :: Int# -> (# Int#, Int# #)
mkTup n = (# n, n *# 2# #)
{-# NOINLINE mkTup #-}

entry :: Int# -> Int#
entry n = case mkTup n of (# a, b #) -> a +# b
