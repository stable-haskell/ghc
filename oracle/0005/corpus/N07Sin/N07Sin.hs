-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N07Sin (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = double2Int# (sinDouble# (int2Double# n) *## 1000.0##)
