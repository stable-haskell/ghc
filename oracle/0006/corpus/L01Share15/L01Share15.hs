-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module L01Share15 (entry) where

import GHC.Exts

data Pair = Pair Int# Int#

mkPair :: Int# -> Int# -> Pair
mkPair x y = Pair x y
{-# NOINLINE mkPair #-}

caf :: Pair
caf = mkPair 15# 16#

entry :: Int# -> Int#
entry n = case caf of Pair x y -> x *# n +# y
