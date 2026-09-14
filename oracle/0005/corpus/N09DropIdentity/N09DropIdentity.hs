-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | Linked cleanly, then the manifest of N09DropIdentityLib loses `scale`.
module N09DropIdentity (entry) where

import GHC.Exts
import N09DropIdentityLib

entry :: Int# -> Int#
entry n = scale n -# n
