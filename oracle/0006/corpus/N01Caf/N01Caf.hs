-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N01Caf (entry) where

import GHC.Exts

data Pair = Pair Int# Int#

mkPair :: Int# -> Int# -> Pair
mkPair a b = Pair a b
{-# NOINLINE mkPair #-}

offset :: Pair
offset = mkPair 3# 4#

entry :: Int# -> Int#
entry n = case offset of Pair a b -> a *# n +# b
