-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD adjacent case (chain): the CAF owner is two modules away from
-- the use. M1 re-exports M0, so E2 names k without importing M0.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module M0 (I(..), k, sumTo) where
import GHC.Exts
data I = I Int#
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
k :: I
k = I (sumTo 6#)
{-# NOINLINE k #-}
