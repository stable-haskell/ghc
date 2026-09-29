-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# False = 0# (small path, C0).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagFalse (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Bool
mk n = case n of
  0# -> False
  _ -> True
{-# NOINLINE tag #-}
tag :: Bool -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
