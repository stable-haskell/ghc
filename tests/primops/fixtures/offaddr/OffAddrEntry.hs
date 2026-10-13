-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module OffAddrEntry (entry) where

import GHC.Exts
import OffAddrSlice

-- Entry-style differential corpus for the P3 OFFADDR slice: arms 0-39,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- 8-bit group (byte offsets).
  0# -> i8RW 0# (-1#)
  1# -> i8RW 3# 127#
  2# -> i8RW 7# (-128#)
  3# -> i8RW 31# 42#
  4# -> i8RW 0# 0#
  5# -> chRW 1# 65#
  6# -> chRW 0# 255#
  7# -> w8cRW 2# 66#
  8# -> w8cRW 5# 0#
  9# -> w8Idx 6# (-1#)
  10# -> w8Idx 6# 200#
  -- 32-bit group (index x4).
  11# -> i32RW 0# (-1#)
  12# -> i32RW 1# 2147483647#
  13# -> i32RW 2# (-2147483648#)
  14# -> i32RW 7# 0#
  15# -> i32RW 3# 123456789#
  16# -> w32RW 3# 4294967295#
  17# -> w32RW 0# 0#
  18# -> w32RW 5# 305419896#
  19# -> w32RW 7# 2147483648#
  -- Float group (bits as Int#).
  20# -> flRW 0# 1065353216#
  21# -> flRW 1# 2147483648#
  22# -> flRW 2# 1078523331#
  23# -> flRW 7# 0#
  24# -> flRW 0# 4294967295#
  -- Element-vs-byte and unaligned.
  25# -> evbRW 16909060#
  26# -> evbRW (-1#)
  27# -> evbRW 0#
  28# -> unalRW (-1#)
  29# -> unalRW 123456789#
  30# -> unalFlRW 1065353216#
  31# -> unalFlRW 2147483648#
  -- Second-value coverage (aliasing/adjacent lanes).
  32# -> i8RW 4# 100#
  33# -> i8RW 5# (-100#)
  34# -> chRW 31# 90#
  35# -> w8cRW 0# 255#
  36# -> i32RW 4# (-123456789#)
  37# -> w32RW 1# 1#
  38# -> flRW 3# 1065353216#
  39# -> evbRW 67305985#
  _# -> 987654321#
