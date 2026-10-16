-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module NarrowByteArrayCasEntry (entry) where

import GHC.Exts

-- Each selector allocates and initializes an 8-byte lane, performs the real
-- width-specific ByteArray primop once, then independently observes the
-- returned witness (observation 0) or the lane contents (observation 1).
-- Selectors 0-3 run casInt8Array# on heap lanes, 4-7 on pinned lanes, 8-11
-- run casInt16Array# on heap lanes, and 12-15 on pinned lanes.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> cas8Heap 0# 0#
  1# -> cas8Heap 0# 1#
  2# -> cas8Heap 1# 0#
  3# -> cas8Heap 1# 1#
  4# -> cas8Heap 2# 0#
  5# -> cas8Heap 2# 1#
  6# -> cas8Heap 3# 0#
  7# -> cas8Heap 3# 1#
  8# -> cas8Pinned 0# 0#
  9# -> cas8Pinned 0# 1#
  10# -> cas8Pinned 1# 0#
  11# -> cas8Pinned 1# 1#
  12# -> cas8Pinned 2# 0#
  13# -> cas8Pinned 2# 1#
  14# -> cas8Pinned 3# 0#
  15# -> cas8Pinned 3# 1#
  16# -> cas16Heap 0# 0#
  17# -> cas16Heap 0# 1#
  18# -> cas16Heap 1# 0#
  19# -> cas16Heap 1# 1#
  20# -> cas16Heap 2# 0#
  21# -> cas16Heap 2# 1#
  22# -> cas16Heap 3# 0#
  23# -> cas16Heap 3# 1#
  24# -> cas16Pinned 0# 0#
  25# -> cas16Pinned 0# 1#
  26# -> cas16Pinned 1# 0#
  27# -> cas16Pinned 1# 1#
  28# -> cas16Pinned 2# 0#
  29# -> cas16Pinned 2# 1#
  30# -> cas16Pinned 3# 0#
  31# -> cas16Pinned 3# 1#
  _# -> (-987654321#)

{-# NOINLINE cas8Heap #-}
cas8Heap :: Int# -> Int# -> Int#
cas8Heap selector observation =
  case runRW# (\s0 -> case newByteArray# 8# s0 of
      (# s1, bytes #) ->
        let index = selector
            initial = case selector of
              0# -> intToInt8# 0x12#
              1# -> intToInt8# 0x80#
              2# -> intToInt8# 0xFF#
              _# -> intToInt8# 0xAA#
            expected = case selector of
              0# -> intToInt8# 0x12#
              1# -> intToInt8# 0x80#
              2# -> intToInt8# 0x00#
              _# -> intToInt8# 0xAA#
            update = case selector of
              0# -> intToInt8# 0x34#
              1# -> intToInt8# 0xFF#
              2# -> intToInt8# 0x00#
              _# -> intToInt8# 0x55#
        in case writeInt8Array# bytes index initial s1 of
          s2 -> case casInt8Array# bytes index expected update s2 of
            (# s3, old #) -> case readInt8Array# bytes index s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> int8ToInt# result

{-# NOINLINE cas8Pinned #-}
cas8Pinned :: Int# -> Int# -> Int#
cas8Pinned selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let index = selector +# 4#
            initial = case selector of
              0# -> intToInt8# 0x12#
              1# -> intToInt8# 0x80#
              2# -> intToInt8# 0xFF#
              _# -> intToInt8# 0xAA#
            expected = case selector of
              0# -> intToInt8# 0x12#
              1# -> intToInt8# 0x80#
              2# -> intToInt8# 0x00#
              _# -> intToInt8# 0xAA#
            update = case selector of
              0# -> intToInt8# 0x34#
              1# -> intToInt8# 0xFF#
              2# -> intToInt8# 0x00#
              _# -> intToInt8# 0x55#
        in case writeInt8Array# bytes index initial s1 of
          s2 -> case casInt8Array# bytes index expected update s2 of
            (# s3, old #) -> case readInt8Array# bytes index s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> int8ToInt# result

{-# NOINLINE cas16Heap #-}
cas16Heap :: Int# -> Int# -> Int#
cas16Heap selector observation =
  case runRW# (\s0 -> case newByteArray# 8# s0 of
      (# s1, bytes #) ->
        let index = selector
            initial = case selector of
              0# -> intToInt16# 0x1234#
              1# -> intToInt16# 0x8000#
              2# -> intToInt16# 0xFFFF#
              _# -> intToInt16# 0xAAAA#
            expected = case selector of
              0# -> intToInt16# 0x1234#
              1# -> intToInt16# 0x8000#
              2# -> intToInt16# 0x0000#
              _# -> intToInt16# 0xAAAA#
            update = case selector of
              0# -> intToInt16# 0x5678#
              1# -> intToInt16# 0xFFFF#
              2# -> intToInt16# 0x0000#
              _# -> intToInt16# 0x5555#
        in case writeInt16Array# bytes index initial s1 of
          s2 -> case casInt16Array# bytes index expected update s2 of
            (# s3, old #) -> case readInt16Array# bytes index s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> int16ToInt# result

{-# NOINLINE cas16Pinned #-}
cas16Pinned :: Int# -> Int# -> Int#
cas16Pinned selector observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let index = selector
            initial = case selector of
              0# -> intToInt16# 0x1234#
              1# -> intToInt16# 0x8000#
              2# -> intToInt16# 0xFFFF#
              _# -> intToInt16# 0xAAAA#
            expected = case selector of
              0# -> intToInt16# 0x1234#
              1# -> intToInt16# 0x8000#
              2# -> intToInt16# 0x0000#
              _# -> intToInt16# 0xAAAA#
            update = case selector of
              0# -> intToInt16# 0x5678#
              1# -> intToInt16# 0xFFFF#
              2# -> intToInt16# 0x0000#
              _# -> intToInt16# 0x5555#
        in case writeInt16Array# bytes index initial s1 of
          s2 -> case casInt16Array# bytes index expected update s2 of
            (# s3, old #) -> case readInt16Array# bytes index s3 of
              (# s4, current #) -> case observation of
                0# -> (# s4, old #)
                _# -> (# s4, current #)) of
    (# _, result #) -> int16ToInt# result
