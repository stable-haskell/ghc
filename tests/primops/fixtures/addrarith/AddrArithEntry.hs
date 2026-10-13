-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module AddrArithEntry (entry) where

import AddrArithSlice (addrDiff, addrRem)
import GHC.Exts

-- Entry-style differential corpus for the W2-R3 ADDR-ARITH slice: arms
-- 0-20 recompute NativeMain diffCases, arms 21-40 remCases, each returning
-- its Int# result for the launcher to print. Values must match the native
-- oracle corpus exactly (verified by cross-check at integration). A --io
-- Main cannot link yet (Show/putStrLn need ghc-internal units outside the
-- program; startup-hello scope).

{-# NOINLINE minusI #-}
minusI :: Int# -> Int# -> Int#
minusI a# b# =
  let x, y :: Addr#
      x = plusAddr# nullAddr# a#
      y = plusAddr# nullAddr# b#
  in addrDiff x y

{-# NOINLINE remI #-}
remI :: Int# -> Int# -> Int#
remI a# m# =
  let x :: Addr#
      x = plusAddr# nullAddr# a#
  in addrRem x m#

entry :: Int# -> Int#
entry n = case n of
  0# -> minusI 0# 0#
  1# -> minusI 5# 0#
  2# -> minusI 0# 5#
  3# -> minusI 5# 5#
  4# -> minusI 7# 3#
  5# -> minusI 3# 7#
  6# -> minusI -3# 4#
  7# -> minusI 4# -3#
  8# -> minusI 42# 42#
  9# -> minusI 1000007# 0#
  10# -> minusI 0# 1000007#
  11# -> minusI 9223372036854775807# 0#
  12# -> minusI 0# 9223372036854775807#
  13# -> minusI -9223372036854775808# 1#
  14# -> minusI 1# -9223372036854775808#
  15# -> minusI 9223372036854775807# 9223372036854775807#
  16# -> minusI -9223372036854775808# -9223372036854775808#
  17# -> minusI 9223372036854775807# -9223372036854775808#
  18# -> minusI -9223372036854775808# 9223372036854775807#
  19# -> minusI -1# 1#
  20# -> minusI 1# -1#
  21# -> remI 0# 1#
  22# -> remI 0# 5#
  23# -> remI 5# 1#
  24# -> remI 5# 3#
  25# -> remI 7# 3#
  26# -> remI 100# 7#
  27# -> remI 17# 16#
  28# -> remI 16# 17#
  29# -> remI 9223372036854775807# 3#
  30# -> remI 9223372036854775807# 9223372036854775807#
  31# -> remI 9223372036854775806# 9223372036854775807#
  32# -> remI 9223372036854775807# 7#
  33# -> remI -1# 1#
  34# -> remI -1# 3#
  35# -> remI -1# 5#
  36# -> remI -8# 5#
  37# -> remI -1# 7#
  38# -> remI -1# 16#
  39# -> remI -9223372036854775808# 3#
  40# -> remI -9223372036854775808# 7#
  _ -> -1#
