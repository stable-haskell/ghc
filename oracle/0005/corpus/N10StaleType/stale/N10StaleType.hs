-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The caller as compiled against the stale library: it passes an `A`.
module N10StaleType (entry) where

import GHC.Exts
import N10StaleTypeLib

entry :: Int# -> Int#
entry n = get (A n)
