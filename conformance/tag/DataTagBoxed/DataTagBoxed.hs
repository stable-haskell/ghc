-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# (I# v) = 0# (small path, W1 single-con).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagBoxed (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Int
mk n = case n of
  0# -> I# n
  _ -> I# 0#
{-# NOINLINE tag #-}
tag :: Int -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
