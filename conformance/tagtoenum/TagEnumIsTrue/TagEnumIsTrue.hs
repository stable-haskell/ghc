-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: isTrue# over tagToEnum#-produced Bools (n = 2). Each site
-- builds a Bool from an opaque tag, reads its tag back, and tests it with
-- isTrue#; one digit per site (tags 0, 1, n).
-- -O1 only: at -O0 isTrue# stays a call into ghc-internal and the program
-- link-refuses (pre-existing gap, shared with every isTrue# use); -O1
-- inlines it to a comparison, so only -O1 is declared below.
-- Expected value with n = 1: 0 + 1 * 10 + 1 * 100 = 110.
module TagEnumIsTrue (entry) where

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
bit b = case isTrue# (dataToTag# b) of
  True -> 1#
  False -> 0#

entry :: Int# -> Int#
entry n = bit (tagToEnum# (pick0 n)) +# bit (tagToEnum# (pick1 n)) *# 10# +# bit (tagToEnum# n) *# 100#
