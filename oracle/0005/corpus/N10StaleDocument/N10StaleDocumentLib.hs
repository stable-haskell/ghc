-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N10StaleDocumentLib (scale) where

import GHC.Exts

scale :: Int# -> Int#
scale k = k *# 7# +# 1#
{-# NOINLINE scale #-}
