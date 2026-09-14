-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P07TwoArgs (entry) where

import GHC.Exts

combine :: Int# -> Int# -> Int#
combine a b = a *# 10# -# b
{-# NOINLINE combine #-}

entry :: Int# -> Int#
entry n = combine (combine n 3#) (combine 7# n)
