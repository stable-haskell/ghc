-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module L01Share28 (entry) where

import GHC.Exts

data Pair = Pair Int# Int#

mkPair :: Int# -> Int# -> Pair
mkPair x y = Pair x y
{-# NOINLINE mkPair #-}

caf :: Pair
caf = mkPair 28# 29#

entry :: Int# -> Int#
entry n = case caf of Pair x y -> x *# n +# y
