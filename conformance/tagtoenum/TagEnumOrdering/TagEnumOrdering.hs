-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: tagToEnum# over Ordering (n = 3) at tags 0, 1 and the
-- arg-derived tag n = 2 (the n - 1 boundary). Opaque tags throughout
-- (NOINLINE, arg-derived) so every site executes the primop; one digit
-- per site (tag 0, tag 1, tag n).
-- Expected value with n = 2: 0 + 1 * 10 + 2 * 100 = 210.
module TagEnumOrdering (entry) where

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

{-# NOINLINE ord #-}
ord :: Ordering -> Int#
ord o = case o of
  LT -> 0#
  EQ -> 1#
  GT -> 2#

entry :: Int# -> Int#
entry n = ord (tagToEnum# (pick0 n)) +# ord (tagToEnum# (pick1 n)) *# 10# +# ord (tagToEnum# n) *# 100#
