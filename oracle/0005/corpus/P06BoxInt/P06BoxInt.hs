-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P06BoxInt (entry) where

import GHC.Exts

wrap :: Int# -> Int
wrap k = I# (k +# 1#)
{-# OPAQUE wrap #-}

entry :: Int# -> Int#
entry n = case wrap n of I# m -> m *# 2#
