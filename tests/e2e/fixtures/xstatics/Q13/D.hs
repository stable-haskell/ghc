-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (C(..), d2, d3, getD3) where
import GHC.Exts
data C = C Int# C | N
d2 :: C
d2 = C 5# N
d3 :: C
d3 = C 6# d2
{-# NOINLINE d2 #-}
{-# NOINLINE d3 #-}
getD3 :: Int# -> C
getD3 _ = d3
{-# NOINLINE getD3 #-}
