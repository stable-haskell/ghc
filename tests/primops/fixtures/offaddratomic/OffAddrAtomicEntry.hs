-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module OffAddrAtomicEntry (entry) where

import GHC.Exts
import OffAddrAtomicSlice

-- Entry-style differential corpus for the W6 OFFADDRATOMIC slice: arms
-- 0-23, each returning its Int# result for the launcher to print.
-- Values must match the native oracle corpus exactly.

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> rwW 0#
  1# -> rwW 42#
  2# -> rwW (-1#)
  3# -> rwW 9223372036854775807#
  4# -> rwW (-9223372036854775807# -# 1#)
  5# -> casWinW 17#
  6# -> casWinW (-1#)
  7# -> casLoseW 99#
  8# -> casLoseW 0#
  9# -> xchgW 9#
  10# -> xchgW (-1#)
  11# -> addW 5#
  12# -> addW (-3#)
  13# -> addWrapW 1#
  14# -> subW 5#
  15# -> subWrapW 1#
  16# -> andW 1085102592571150095#
  17# -> andW (-1#)
  18# -> orW 1085102592571150095#
  19# -> orW 0#
  20# -> xorW 1085102592571150095#
  21# -> xorW (-1#)
  22# -> seqW 0#
  23# -> seqW 7#
  _# -> 987654321#
