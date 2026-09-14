-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N09DropIdentityLib (scale) where

import GHC.Exts

scale :: Int# -> Int#
scale k = k *# 41# +# 3#
{-# NOINLINE scale #-}
