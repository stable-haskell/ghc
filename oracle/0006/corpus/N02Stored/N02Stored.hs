-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N02Stored (entry) where

import GHC.Exts

data F = F (Int# -> Int#)

inc :: Int# -> Int#
inc k = k +# 1#
{-# NOINLINE inc #-}

holder :: Int# -> F
holder _ = F inc
{-# NOINLINE holder #-}

entry :: Int# -> Int#
entry n = case holder n of F g -> g n
