-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# (Left v) = 0# (small path, Either).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagLeft (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Either Int Int
mk n = case n of
  0# -> Left (I# n)
  _ -> Right (I# 0#)
{-# NOINLINE tag #-}
tag :: Either Int Int -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
