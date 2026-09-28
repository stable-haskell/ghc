-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# B6 = 6# (large path, first native info-fallback).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagBig6 (entry, Big(..)) where

import GHC.Exts
data Big = B0 | B1 | B2 | B3 | B4 | B5 | B6 | B7 | B8 | B9
{-# NOINLINE mk #-}
mk :: Int# -> Big
mk n = case n of
  0# -> B6
  _ -> B0
{-# NOINLINE tag #-}
tag :: Big -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
