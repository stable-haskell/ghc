-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12ThreeModsA (baseA) where

import GHC.Exts

baseA :: Int# -> Int#
baseA k = k +# 100#
{-# NOINLINE baseA #-}
