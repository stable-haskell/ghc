-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The current library: `get` takes a `U`.
module N10StaleTypeLib (T (..), U (..), get) where

import GHC.Exts

data T = A Int# | B Int#

data U = U Int#

get :: U -> Int#
get (U x) = x
{-# NOINLINE get #-}
