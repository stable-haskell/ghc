-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12R2PickLib (T (..), pick) where

import GHC.Exts

data T = A Int# | B Int#

pick :: T -> T -> T
pick x y = case x of
  A k -> case k ># 0# of
    1# -> x
    _ -> y
  B _ -> y
{-# NOINLINE pick #-}
