-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# GT = 2# (small path, last of 3).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagOrdGt (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Ordering
mk n = case n of
  0# -> GT
  _ -> LT
{-# NOINLINE tag #-}
tag :: Ordering -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
