-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module OffAddr32ByteEntry (entry) where

import GHC.Exts
import OffAddr32ByteSlice

-- Entry-style differential corpus for the P7 OFFADDR32BYTE slice: arms
-- 0-15, each returning its Int# result for the launcher to print. Values
-- must match the native oracle corpus exactly. A --io Main cannot link
-- yet (startup-hello scope: base pulls the stack-observability family).
-- Float test values are exact Word# bit patterns (1.0f = 1065353216,
-- -0.0f = 2147483648, qNaN = 2143289344).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- Word8AsWideChar group (byte offsets, 4-byte cells).
  0# -> wcRW 0# 0x1F600#
  1# -> wcRW 4# 65#
  2# -> wcRW 28# 0#
  -- Word8AsInt32 group.
  3# -> i32RW 4# (-1#)
  4# -> i32RW 0# 2147483647#
  5# -> i32RW 8# (-2147483648#)
  -- Word8AsWord32 group.
  6# -> w32RW 8# 4294967295##
  7# -> w32RW 0# 0##
  8# -> w32RW 12# 305419896##
  -- Word8AsFloat group (bit-exact folds).
  9# -> fRW 12# 1065353216##
  10# -> fRW 0# 2147483648##
  11# -> fRW 16# 2143289344##
  -- Element WideChar group (index x4).
  12# -> wcElemRW 0# 66#
  13# -> wcElemRW 1# 0x1F600#
  14# -> wcElemRW 7# 0#
  -- Unaligned base+1.
  _ -> unalW32RW 0x0A0B0C0D##
