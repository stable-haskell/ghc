-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P08DeepProduct (entry) where

import GHC.Exts

depth :: Int# -> Int#
depth 0# = 1#
depth k = remInt# (depth (k -# 1#) *# 3#) 1000003#
{-# NOINLINE depth #-}

entry :: Int# -> Int#
entry n = depth n
