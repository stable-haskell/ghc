-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WideMulEntry (entry) where

import GHC.Exts
import WideMulSlice

-- Link-checkable unary corpus for the W2-R4 WIDE-MUL slice: the febuild
-- link check requires a unary Int#->Int# entry, while the real interface
-- (linked by WideMulCheck --haskell) is the widemul/mayoflo wrappers.
-- Arms 0-23: the 12 wide cases as (high, low) word pairs (arm 2i high,
-- 2i+1 low, bits preserved through the signed lane); arms 24-35: the 12
-- mayoflo cases (exact 0/1 per the conservative contract). Values mirror
-- WideMulSliceNativeMain case for case (verified by cross-check).
--
-- All operands are unboxed literals (Word#/Int#): maxBound/fromInteger
-- would reference ghc-internal dictionaries, which -O0 keeps (link
-- refuses the missing unit) while -O1 folds away. That O0/O1 link
-- asymmetry is startup-hello scope, not this slice.

{-# NOINLINE wideHi #-}
wideHi :: Word# -> Word# -> Int#
wideHi a b = case widemul a b of (# h, _ #) -> word2Int# h

{-# NOINLINE wideLo #-}
wideLo :: Word# -> Word# -> Int#
wideLo a b = case widemul a b of (# _, l #) -> word2Int# l

entry :: Int# -> Int#
entry n = case n of
  0# -> wideHi 0## 0##
  1# -> wideLo 0## 0##
  2# -> wideHi 0## 18446744073709551615##
  3# -> wideLo 0## 18446744073709551615##
  4# -> wideHi 1## 1##
  5# -> wideLo 1## 1##
  6# -> wideHi 1## 18446744073709551615##
  7# -> wideLo 1## 18446744073709551615##
  8# -> wideHi 18446744073709551615## 18446744073709551615##
  9# -> wideLo 18446744073709551615## 18446744073709551615##
  10# -> wideHi 4294967296## 4294967296##
  11# -> wideLo 4294967296## 4294967296##
  12# -> wideHi 4294967295## 4294967295##
  13# -> wideLo 4294967295## 4294967295##
  14# -> wideHi 9223372036854775808## 2##
  15# -> wideLo 9223372036854775808## 2##
  16# -> wideHi 9223372036854775808## 9223372036854775808##
  17# -> wideLo 9223372036854775808## 9223372036854775808##
  18# -> wideHi 18446744073709551615## 2##
  19# -> wideLo 18446744073709551615## 2##
  20# -> wideHi 17## 29##
  21# -> wideLo 17## 29##
  22# -> wideHi 12345678901234567890## 9876543210987654321##
  23# -> wideLo 12345678901234567890## 9876543210987654321##
  24# -> mayoflo 0# 0#
  25# -> mayoflo 1# 1#
  26# -> mayoflo 0# -9223372036854775808#
  27# -> mayoflo 9223372036854775807# 1#
  28# -> mayoflo 9223372036854775807# 2#
  29# -> mayoflo -9223372036854775808# 1#
  30# -> mayoflo -9223372036854775808# -1#
  31# -> mayoflo -9223372036854775808# -9223372036854775808#
  32# -> mayoflo 9223372036854775807# 9223372036854775807#
  33# -> mayoflo 3037000499# 3037000499#
  34# -> mayoflo 3037000500# 3037000500#
  35# -> mayoflo -7# 9#
  _ -> -1#
