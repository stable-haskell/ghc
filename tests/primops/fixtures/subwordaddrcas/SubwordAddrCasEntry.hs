-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SubwordAddrCasEntry (entry) where

import GHC.Exts

-- Each selector allocates and initializes a pinned lane, performs the real
-- width-specific Addr primop once, then independently observes the returned
-- witness (observation 0) or the lane contents (observation 1).
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> cas8 0# 0#
  1# -> cas8 0# 1#
  2# -> cas8 1# 0#
  3# -> cas8 1# 1#
  4# -> cas8 2# 0#
  5# -> cas8 2# 1#
  6# -> cas8 3# 0#
  7# -> cas8 3# 1#
  8# -> cas16 4# 0#
  9# -> cas16 4# 1#
  10# -> cas16 5# 0#
  11# -> cas16 5# 1#
  12# -> cas16 6# 0#
  13# -> cas16 6# 1#
  14# -> cas16 7# 0#
  15# -> cas16 7# 1#
  _# -> (-987654321#)

{-# NOINLINE cas8 #-}
cas8 :: Int# -> Int# -> Int#
cas8 selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base selector
            initial = case selector of
              0# -> wordToWord8# 0x12##
              1# -> wordToWord8# 0x80##
              2# -> wordToWord8# 0xFF##
              _# -> wordToWord8# 0xAA##
            expected = case selector of
              0# -> wordToWord8# 0x12##
              1# -> wordToWord8# 0x80##
              2# -> wordToWord8# 0x00##
              _# -> wordToWord8# 0xAA##
            update = case selector of
              0# -> wordToWord8# 0x34##
              1# -> wordToWord8# 0xFF##
              2# -> wordToWord8# 0x00##
              _# -> wordToWord8# 0x55##
        in case writeWord8OffAddr# base selector initial s1 of
          s2 -> case atomicCasWord8Addr# address expected update s2 of
            (# s3, old #) -> case readWord8OffAddr# base selector s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word8ToWord# result)

{-# NOINLINE cas16 #-}
cas16 :: Int# -> Int# -> Int#
cas16 selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            sub = selector -# 4#
            address = plusAddr# base (sub *# 2#)
            initial = case selector of
              4# -> wordToWord16# 0x1234##
              5# -> wordToWord16# 0x8000##
              6# -> wordToWord16# 0xFFFF##
              _# -> wordToWord16# 0xAAAA##
            expected = case selector of
              4# -> wordToWord16# 0x1234##
              5# -> wordToWord16# 0x8000##
              6# -> wordToWord16# 0x0000##
              _# -> wordToWord16# 0xAAAA##
            update = case selector of
              4# -> wordToWord16# 0x5678##
              5# -> wordToWord16# 0xFFFF##
              6# -> wordToWord16# 0x0000##
              _# -> wordToWord16# 0x5555##
        in case writeWord16OffAddr# base sub initial s1 of
          s2 -> case atomicCasWord16Addr# address expected update s2 of
            (# s3, old #) -> case readWord16OffAddr# base sub s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> word2Int# (word16ToWord# result)
