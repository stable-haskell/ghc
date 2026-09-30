-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (B(..), box, getK) where
import GHC.Exts
data B = B Int
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
k :: Int
k = I# (sumTo 10#)
{-# NOINLINE k #-}
box :: B
box = B k
{-# NOINLINE box #-}
getK :: Int
getK = k
{-# NOINLINE getK #-}
