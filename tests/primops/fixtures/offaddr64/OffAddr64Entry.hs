-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module OffAddr64Entry (entry) where

import GHC.Exts
import OffAddr64Slice

-- Entry-style differential corpus for the P6 OFFADDR64 slice: arms 0-31,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly. A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).
-- Double test values are exact Word# bit patterns (1.0 =
-- 4607182418800017408, -1.0 = 13830554455654793216); extreme Word arms
-- fold read+index with wrapping +# (defined, deterministic both legs).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- Int group (8-byte stride).
  0# -> iRW 0# 12345678#
  1# -> iRW 3# (-1#)
  2# -> iRW 7# 0#
  -- Word group.
  3# -> wRW 0# 424242##
  4# -> wRW 2# 18446744073709551615##
  5# -> wRW 5# 0##
  -- Int64 group.
  6# -> i64RW 0# 987654321#
  7# -> i64RW 4# (-987654321#)
  8# -> i64RW 1# 0#
  -- Word64 group.
  9# -> w64RW 0# 13579##
  10# -> w64RW 6# 18446744073709551615##
  11# -> w64RW 2# 1##
  -- Double group (bit-exact folds).
  12# -> dRW 0# 4607182418800017408##
  13# -> dRW 4# 13830554455654793216##
  14# -> dRW 7# 0##
  -- Word8AsInt group (full-width 8-byte access at byte offsets;
  -- all spans in-bounds: offset <= 56, JVM F-B1 fail-closed).
  15# -> w8iRW 40# 255#
  16# -> w8iRW 0# (-1#)
  17# -> w8iRW 56# 128#
  -- Word8AsWord group.
  18# -> w8wRW 41# 128##
  19# -> w8wRW 1# 300##
  20# -> w8wRW 49# 0##
  -- Word8AsInt64 group.
  21# -> w8i64RW 42# 200#
  22# -> w8i64RW 2# (-200#)
  23# -> w8i64RW 33# 0#
  -- Word8AsWord64 group.
  24# -> w8w64RW 43# 250##
  25# -> w8w64RW 3# 511##
  26# -> w8w64RW 25# 1##
  -- Word8AsDouble group (small exact values round-trip).
  27# -> w8dRW 44# 7#
  28# -> w8dRW 4# 0#
  29# -> w8dRW 17# 255#
  -- Unaligned base+1.
  30# -> unalI64RW (-1#)
  _ -> unalDRW 4607182418800017408##
