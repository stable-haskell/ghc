-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module ByteArrayAddrCopyEntry (entry) where

import GHC.Exts
import ByteArrayAddrCopySlice

-- Entry-style differential corpus for the W5 S3 slice: arms 0-11,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).
--
-- Arms 0-3 pin the toAddr rows (frozen, mutable, pinned, frozen-full).
-- Arms 4-5 pin toAddr len==0 (in-span and end-exact). Arms 6-7 pin
-- fromAddr into heap and pinned destinations. Arms 8-9 pin the STATIC
-- source incl NUL. Arms 10-11 pin fromAddr len==0 (in-span and
-- end-exact). The thirteen JVM-only negative workers stay uncalled (see
-- ByteArrayAddrCopySlice).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> toFrozen 0#
  1# -> toMutable 0#
  2# -> toPinned 0#
  3# -> toFull 0#
  4# -> toZero 0#
  5# -> toZeroEnd 0#
  6# -> fromHeap 0#
  7# -> fromPinned 0#
  8# -> fromStatic 0#
  9# -> fromStaticOff 0#
  10# -> fromZero 0#
  -- Wildcard duplicates arm 11 (ArrayViewExec precedent): an incomplete
  -- case pulls patError, an out-of-program call the JVM leg refuses.
  -- The differential only invokes arms 0-11.
  _ -> fromZeroEnd 0#
