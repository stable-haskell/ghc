-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# of a case-bound value = 1# (already evaluated:
-- verified in JSTG, the -O1 arg is case-bound; -O0 passes a thunk).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagEvaled (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Bool
mk n = case n of
  0# -> True
  _ -> False
{-# NOINLINE tag #-}
tag :: Bool -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = case mk n of b -> tag b
