-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module BulkEntry (entry) where

import GHC.Exts
import BulkSlice

-- Entry-style differential corpus for the B1 BULK slice: arms 0-13,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).
--
-- Arms 3-4 pin the low-8-bit fill rule against arm 2 (511 and -1 both
-- fill 0xFF). Arms 8-9 pin len==0 (in-span and end-exact). The four
-- JVM-only negative workers stay uncalled (see BulkSlice).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> fillFull 0xAB#
  1# -> fillFull 0#
  2# -> fillFull 255#
  3# -> fillFull 511#
  4# -> fillFull (-1#)
  5# -> fillPart 8# 16# 0x41#
  6# -> fillPart 0# 64# 7#
  7# -> fillPart 60# 4# 9#
  8# -> fillZero 8#
  9# -> fillZero 32#
  10# -> fillUnal 0x7F#
  11# -> fillAgree 42#
  12# -> fillBig 1#
  -- Wildcard duplicates arm 13 (ArrayViewExec precedent): an incomplete
  -- case pulls patError, an out-of-program call the JVM leg refuses.
  -- The differential only invokes arms 0-13.
  _ -> fillPart 0# 1# 0x80#
