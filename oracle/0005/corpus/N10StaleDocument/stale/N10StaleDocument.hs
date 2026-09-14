-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The caller as compiled against the stale library.
module N10StaleDocument (entry) where

import GHC.Exts
import N10StaleDocumentLib

entry :: Int# -> Int#
entry n = word2Int# (scale (int2Word# n))
