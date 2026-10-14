-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module NarrowAddrCasEntry (entry) where

import GHC.Exts

-- Each selector allocates and initializes a pinned lane, performs the real
-- width-specific Addr primop once, then independently observes the returned
-- witness (observation 0) or the lane contents (observation 1).
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> cas32 0# 0#
  1# -> cas32 0# 1#
  2# -> cas32 1# 0#
  3# -> cas32 1# 1#
  4# -> cas32 2# 0#
  5# -> cas32 2# 1#
  6# -> cas32 3# 0#
  7# -> cas32 3# 1#
  8# -> cas64 4# 0#
  9# -> cas64 4# 1#
  10# -> cas64 5# 0#
  11# -> cas64 5# 1#
  12# -> cas64 6# 0#
  13# -> cas64 6# 1#
  14# -> cas64 7# 0#
  15# -> cas64 7# 1#
  _# -> (-987654321#)

{-# NOINLINE cas32 #-}
cas32 :: Int# -> Int# -> Int#
cas32 selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let address = mutableByteArrayContents# bytes
            initial = case selector of
              0# -> wordToWord32# 0x12345678##
              1# -> wordToWord32# 0x80000000##
              2# -> wordToWord32# 0xffffffff##
              _# -> wordToWord32# 0xaaaaaaaa##
            expected = case selector of
              0# -> wordToWord32# 0x12345678##
              1# -> wordToWord32# 0x80000000##
              2# -> wordToWord32# 0x00000000##
              _# -> wordToWord32# 0xaaaaaaaa##
            update = case selector of
              0# -> wordToWord32# 0x87654321##
              1# -> wordToWord32# 0xffffffff##
              2# -> wordToWord32# 0x00000000##
              _# -> wordToWord32# 0x55555555##
        in case writeWord32OffAddr# address 0# initial s1 of
          s2 -> case atomicCasWord32Addr# address expected update s2 of
            (# s3, old #) -> case readWord32OffAddr# address 0# s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word32ToWord# result)

{-# NOINLINE cas64 #-}
cas64 :: Int# -> Int# -> Int#
cas64 selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let address = mutableByteArrayContents# bytes
            initial = case selector of
              4# -> wordToWord64# 0##
              5# -> wordToWord64# 0x8000000000000000##
              6# -> wordToWord64# 0xffffffffffffffff##
              _# -> wordToWord64# 0xaaaaaaaaaaaaaaaa##
            expected = case selector of
              4# -> wordToWord64# 0##
              5# -> wordToWord64# 0x8000000000000000##
              6# -> wordToWord64# 0##
              _# -> wordToWord64# 0xaaaaaaaaaaaaaaaa##
            update = case selector of
              4# -> wordToWord64# 0xffffffffffffffff##
              5# -> wordToWord64# 0x7fffffffffffffff##
              6# -> wordToWord64# 0##
              _# -> wordToWord64# 0x5555555555555555##
        in case writeWord64OffAddr# address 0# initial s1 of
          s2 -> case atomicCasWord64Addr# address expected update s2 of
            (# s3, old #) -> case readWord64OffAddr# address 0# s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word64ToWord# result)
