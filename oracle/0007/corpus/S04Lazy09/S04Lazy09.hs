-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S04Lazy09 (entry) where

import GHC.Exts

data Pair = Pair Int# Int#

mk :: Int# -> Int# -> Pair
mk x y = Pair x y
{-# NOINLINE mk #-}

caf :: Pair
caf = mk 9# 10#

entry :: Int# -> Int#
entry n = case caf of
  Pair x y -> x *# n +# y
