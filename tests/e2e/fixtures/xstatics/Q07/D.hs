-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module D where
import GHC.Exts
data Dict = Dict (Int# -> Int#)
data L = N | C Dict L
f :: Int# -> Int#
f k = k +# 1#
{-# NOINLINE f #-}
d :: Dict
d = Dict f
{-# NOINLINE d #-}
xs :: L
xs = C d xs
{-# NOINLINE xs #-}
