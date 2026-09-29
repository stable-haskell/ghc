-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# (S1 ..) = 1# (small path, ConN shape).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagConN (entry, Sh(..)) where

import GHC.Exts
data Sh = S0 | S1 Int# Int# Int# | S2
{-# NOINLINE mk #-}
mk :: Int# -> Sh
mk n = case n of
  0# -> S1 n (n +# 1#) (n +# 2#)
  _ -> S0
{-# NOINLINE tag #-}
tag :: Sh -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
