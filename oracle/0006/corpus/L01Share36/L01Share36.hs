-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module L01Share36 (entry) where

import GHC.Exts

data Pair = Pair Int# Int#

mkPair :: Int# -> Int# -> Pair
mkPair x y = Pair x y
{-# NOINLINE mkPair #-}

caf :: Pair
caf = mkPair 36# 37#

entry :: Int# -> Int#
entry n = case caf of Pair x y -> x *# n +# y
