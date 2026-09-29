-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: tagToEnum# over Bool (n = 2) at both boundary tags plus a
-- computed in-range tag. Every site takes an opaque (NOINLINE, arg-derived)
-- tag so STG cannot constant-fold the primop (Int16Mul precedent); the
-- positional sum reads one digit per site (tag 0, tag 1, tag n).
-- Expected value with n = 1: 0 + 1 * 10 + 1 * 100 = 110.
module TagEnumBool (entry) where

import GHC.Exts

{-# NOINLINE pick0 #-}
pick0 :: Int# -> Int#
pick0 n = case n of
  0# -> 0#
  _ -> 0#

{-# NOINLINE pick1 #-}
pick1 :: Int# -> Int#
pick1 n = case n of
  0# -> 1#
  _ -> 1#

{-# NOINLINE bit #-}
bit :: Bool -> Int#
bit b = case b of
  True -> 1#
  False -> 0#

entry :: Int# -> Int#
entry n = bit (tagToEnum# (pick0 n)) +# bit (tagToEnum# (pick1 n)) *# 10# +# bit (tagToEnum# n) *# 100#
