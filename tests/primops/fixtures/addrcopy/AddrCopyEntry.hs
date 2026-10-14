-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module AddrCopyEntry (entry) where

import GHC.Exts
import AddrCopySlice

-- Entry-style differential corpus for the W5 S2 slice: arms 0-11,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).
--
-- Arms 0-1 pin overlap in both directions against arms 2-4 (touching,
-- self, disjoint). Arms 5 and 11 pin the NonOverlapping row. Arms 6-8
-- pin the STATIC source incl NUL. Arms 9-10 pin len==0 (in-span and
-- end-exact). The nine JVM-only negative workers stay uncalled (see
-- AddrCopySlice).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> copyFwd 0#
  1# -> copyBwd 0#
  2# -> copyTouch 0#
  3# -> copySelf 0#
  4# -> copyDisjoint 0#
  5# -> copyNonOverlap 0#
  6# -> copyStatic 0#
  7# -> copyStaticOff 0#
  8# -> copyStaticNul 0#
  9# -> copyZero 0#
  10# -> copyZeroEnd 0#
  -- Wildcard duplicates arm 11 (ArrayViewExec precedent): an incomplete
  -- case pulls patError, an out-of-program call the JVM leg refuses.
  -- The differential only invokes arms 0-11.
  _ -> copyBig 0#
