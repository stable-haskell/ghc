-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The current library: `C` has the tag the stale library gave to `B`.
module N10StaleConstructorLib (T (..), get) where

import GHC.Exts

data T = A Int# | C Int#

get :: T -> Int#
get (A x) = x +# 1#
get (C x) = x +# 1000000#
{-# NOINLINE get #-}
