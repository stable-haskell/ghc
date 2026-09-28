-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# EQ = 1# (small path, middle of 3).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagOrdEq (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Ordering
mk n = case n of
  0# -> EQ
  _ -> LT
{-# NOINLINE tag #-}
tag :: Ordering -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
