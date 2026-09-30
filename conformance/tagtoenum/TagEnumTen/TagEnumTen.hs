-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: tagToEnum# over a ten-constructor enumeration (n = 10). A
-- strict loop feeds every tag 0..9 through one site; each tag stays opaque
-- (NOINLINE, arg-derived) so STG cannot constant-fold the primop, and the
-- positional accumulator reads one digit per tag.
-- Expected value: 0123456789 = 123456789 (independent of the arg, whose
-- only role is the opaqueness carrier).
module TagEnumTen (entry, Ten(..)) where

import GHC.Exts

data Ten = T0 | T1 | T2 | T3 | T4 | T5 | T6 | T7 | T8 | T9

{-# NOINLINE pick #-}
pick :: Int# -> Int# -> Int#
pick n i = case n of
  _ -> i

{-# NOINLINE num #-}
num :: Ten -> Int#
num t = case t of
  T0 -> 0#
  T1 -> 1#
  T2 -> 2#
  T3 -> 3#
  T4 -> 4#
  T5 -> 5#
  T6 -> 6#
  T7 -> 7#
  T8 -> 8#
  T9 -> 9#

{-# NOINLINE go #-}
go :: Int# -> Int# -> Int# -> Int#
go n i acc = case i ==# 10# of
  1# -> acc
  _ -> go n (i +# 1#) (acc *# 10# +# num (tagToEnum# (pick n i)))

entry :: Int# -> Int#
entry n = go n 0# 0#
