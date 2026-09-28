-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD adjacent case (shared): the owner uses its CAF locally (useLocal)
-- and R uses it remotely. Both slots must alias the one registry cell.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module L (I(..), k, sumTo, useLocal) where
import GHC.Exts
data I = I Int#
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
k :: I
k = I (sumTo 5#)
{-# NOINLINE k #-}
useLocal :: Int# -> Int#
useLocal n = case k of I v -> v +# n
