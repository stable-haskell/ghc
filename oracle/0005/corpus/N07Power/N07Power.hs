-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N07Power (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = double2Int# (int2Double# n **## 1.5##)
