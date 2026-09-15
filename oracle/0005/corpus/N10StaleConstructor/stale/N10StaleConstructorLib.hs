-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The stale version: it had `B` where the current library has `C`. Only the mutation reads this file.
module N10StaleConstructorLib (T (..), get) where

import GHC.Exts

data T = A Int# | B Int#

get :: T -> Int#
get (A x) = x +# 1#
get (B x) = x +# 1000#
{-# NOINLINE get #-}
