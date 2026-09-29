-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: tagToEnum# over a four-constructor enumeration (n = 4) at
-- tags 0 and n - 1 = 3 (opaque, NOINLINE, arg-derived), plus a
-- dataToTag#/tagToEnum# roundtrip digit. One digit per site.
-- Expected value with n = 3: 0 + 3 * 10 + 3 * 100 = 330.
module TagEnumFour (entry, Four(..)) where

import GHC.Exts

data Four = F0 | F1 | F2 | F3

{-# NOINLINE pick0 #-}
pick0 :: Int# -> Int#
pick0 n = case n of
  3# -> 0#
  _ -> 1#

{-# NOINLINE num #-}
num :: Four -> Int#
num f = case f of
  F0 -> 0#
  F1 -> 1#
  F2 -> 2#
  F3 -> 3#

entry :: Int# -> Int#
entry n = num (tagToEnum# (pick0 n)) +# num (tagToEnum# n) *# 10# +# dataToTag# ((tagToEnum# n) :: Four) *# 100#
