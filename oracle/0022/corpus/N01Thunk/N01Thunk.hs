-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | N1: a reachable updatable thunk. `table` is a CAF that `entry` uses.
module N01Thunk (entry) where

import GHC.Exts

data Box = Box Int#

mkBox :: Int# -> Box
mkBox k = Box k
{-# NOINLINE mkBox #-}

table :: Box
table = mkBox 7#

entry :: Int# -> Int#
entry n = case table of
  Box x -> x +# n
