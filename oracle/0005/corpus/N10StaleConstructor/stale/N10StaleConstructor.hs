-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The caller as compiled against the stale library: it builds `B`.
module N10StaleConstructor (entry) where

import GHC.Exts
import N10StaleConstructorLib

entry :: Int# -> Int#
entry n = get (B n)
