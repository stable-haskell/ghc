-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: dataToTag# Nothing = 0# (small path, Maybe).
-- The scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagNothing (entry) where

import GHC.Exts
{-# NOINLINE mk #-}
mk :: Int# -> Maybe Int
mk n = case n of
  0# -> Nothing
  _ -> Just 0
{-# NOINLINE tag #-}
tag :: Maybe Int -> Int#
tag x = dataToTag# x

entry :: Int# -> Int#
entry n = tag (mk n)
