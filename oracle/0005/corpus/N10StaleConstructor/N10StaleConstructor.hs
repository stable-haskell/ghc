-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | Current caller; the case compiles the stale caller's document with the current library's.
module N10StaleConstructor (entry) where

import GHC.Exts
import N10StaleConstructorLib

entry :: Int# -> Int#
entry n = get (A n)
