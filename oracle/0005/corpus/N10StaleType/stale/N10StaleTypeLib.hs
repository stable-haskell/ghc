-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The stale version: `get` took a `T`, whose `A` has the same one `Int#` field as `U`.
-- Only the mutation reads this file.
module N10StaleTypeLib (T (..), U (..), get) where

import GHC.Exts

data T = A Int# | B Int#

data U = U Int#

get :: T -> Int#
get (A x) = x +# 1000#
get (B x) = x +# 2000#
{-# NOINLINE get #-}
