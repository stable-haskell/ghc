-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | Current caller; the case compiles the stale caller's document with the current library's.
module N10StaleType (entry) where

import GHC.Exts
import N10StaleTypeLib

entry :: Int# -> Int#
entry n = get (U n)
