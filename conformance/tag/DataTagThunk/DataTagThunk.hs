-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# of a let-bound thunk = 1# (H3 evaluates it:
-- verified in JSTG, the -O0 arg is an updatable thunk; -O1 floats a case).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagThunk (entry) where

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
entry n = tag (mk n)
