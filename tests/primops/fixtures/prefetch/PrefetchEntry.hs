-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module PrefetchEntry (entry) where

import GHC.Exts
import PrefetchSlice

-- Entry-style differential corpus for the P1 PREFETCH slice: arms 0-31
-- (16 ops x normal/hostile offset), each returning its Int# result. Values
-- must match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> baArm 0# 0#
  1# -> baArm 0# 1000000#
  2# -> baArm 1# 8#
  3# -> baArm 1# 1000000#
  4# -> baArm 2# 16#
  5# -> baArm 2# 1000000#
  6# -> baArm 3# 31#
  7# -> baArm 3# 1000000#
  8# -> mbaArm 0# 0#
  9# -> mbaArm 0# 1000000#
  10# -> mbaArm 1# 8#
  11# -> mbaArm 1# 1000000#
  12# -> mbaArm 2# 16#
  13# -> mbaArm 2# 1000000#
  14# -> mbaArm 3# 31#
  15# -> mbaArm 3# 1000000#
  16# -> addrArm 0# 0#
  17# -> addrArm 0# 1000000#
  18# -> addrArm 1# 8#
  19# -> addrArm 1# 1000000#
  20# -> addrArm 2# 16#
  21# -> addrArm 2# 1000000#
  22# -> addrArm 3# 31#
  23# -> addrArm 3# 1000000#
  24# -> valArm 0# 0#
  25# -> valArm 0# 1#
  26# -> valArm 1# 0#
  27# -> valArm 1# 1#
  28# -> valArm 2# 0#
  29# -> valArm 2# 1#
  30# -> valArm 3# 0#
  31# -> valArm 3# 1#
  _# -> 987654321#
