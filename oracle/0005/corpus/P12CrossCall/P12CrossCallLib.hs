-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12CrossCallLib (scale) where

import GHC.Exts

scale :: Int# -> Int#
scale k = k *# 37# +# 11#
{-# NOINLINE scale #-}
