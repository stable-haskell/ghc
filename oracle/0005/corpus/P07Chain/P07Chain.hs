-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07Chain (entry) where

import GHC.Exts

double :: Int# -> Int#
double k = k *# 2#
{-# NOINLINE double #-}

inc :: Int# -> Int#
inc k = k +# 1#
{-# NOINLINE inc #-}

entry :: Int# -> Int#
entry n = inc (double (inc n))
