-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# (P1 a b) = 1# (small path, R2 shape).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagPair (entry, PR2(..)) where

import GHC.Exts
data PR2 = P0 | P1 Int Int
{-# NOINLINE mk #-}
mk :: Int# -> PR2
mk n = case n of
  0# -> P1 (I# n) (I# (n +# 1#))
  _ -> P0
{-# NOINLINE tag #-}
tag :: PR2 -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
