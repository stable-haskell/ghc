-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module MuseMemoryNarrowMixEntry (entry) where

import GHC.Exts

-- Cross-entrypoint narrow CAS on shared pinned storage: each selector
-- allocates one pinned 8-byte array, drives the SAME lane through both the
-- MutableByteArray# primops (casInt8Array#/casInt16Array#) and the Addr#
-- primops (atomicCasWord8Addr#/atomicCasWord16Addr# via
-- mutableByteArrayContents#), then observes the second operation's witness
-- (even selectors) or the final lane contents read through the opposite
-- path from the last writer (odd selectors).
--
-- View contract (matches the retained per-path checks): the ByteArray
-- path observes signed values (int8ToInt#/int16ToInt#) while the Addr
-- path observes zero-extended values (word2Int# . word8ToWord# /
-- word2Int# . word16ToWord#). High-bit lanes therefore read differently
-- through each path (0xBB is -69 signed, 187 unsigned; 0x9ABC is -25924
-- signed, 39612 unsigned), and the per-helper notes below pin which
-- view each observation uses.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> mix8Win 1# 0# 0#
  1# -> mix8Win 1# 0# 1#
  2# -> mix8Win 1# 1# 0#
  3# -> mix8Win 1# 1# 1#
  4# -> mix8Loss 6# 0# 0#
  5# -> mix8Loss 6# 0# 1#
  6# -> mix8Loss 6# 1# 0#
  7# -> mix8Loss 6# 1# 1#
  8# -> mix16Win 1# 0# 0#
  9# -> mix16Win 1# 0# 1#
  10# -> mix16Win 1# 1# 0#
  11# -> mix16Win 1# 1# 1#
  12# -> mix16Loss 3# 0# 0#
  13# -> mix16Loss 3# 0# 1#
  14# -> mix16Loss 3# 1# 0#
  15# -> mix16Loss 3# 1# 1#
  _# -> (-987654321#)

-- Both operations win. Order 0 runs the ByteArray CAS first, order 1 runs
-- the Addr CAS first. Expected oracle rows (lane 1, cover 0):
--   order 0: obs0 52 (Word8 second witness), obs1 86 (Int8 final read);
--   order 1: obs0 52 (Int8 second witness), obs1 86 (Word8 final read).
-- Both views coincide below the high bit.
{-# NOINLINE mix8Win #-}
mix8Win :: Int# -> Int# -> Int# -> Int#
mix8Win lane order observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base lane
        in case writeInt8Array# bytes lane (intToInt8# 0x12#) s1 of
          s2 -> case order of
            0# -> case casInt8Array# bytes lane (intToInt8# 0x12#) (intToInt8# 0x34#) s2 of
              (# s3, _w1 #) ->
                case atomicCasWord8Addr# address (wordToWord8# 0x34##) (wordToWord8# 0x56##) s3 of
                  (# s4, w2 #) -> case readInt8Array# bytes lane s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, word2Int# (word8ToWord# w2) #)
                      _# -> (# s5, int8ToInt# final #)
            _# -> case atomicCasWord8Addr# address (wordToWord8# 0x12##) (wordToWord8# 0x34##) s2 of
              (# s3, _w1 #) ->
                case casInt8Array# bytes lane (intToInt8# 0x34#) (intToInt8# 0x56#) s3 of
                  (# s4, w2 #) -> case readWord8OffAddr# base lane s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, int8ToInt# w2 #)
                      _# -> (# s5, word2Int# (word8ToWord# final) #)) of
    (# _, result #) -> result

-- The second operation loses and must store nothing. Order 0 runs the
-- ByteArray CAS first (winner 0xAA -> 0xBB), order 1 runs the Addr CAS
-- first. Expected oracle rows (lane 6, cover 1):
--   order 0: obs0 187 (Word8 Addr loss witness),
--            obs1 -69 (Int8 final read through the ByteArray path);
--   order 1: obs0 -69 (Int8 ByteArray loss witness),
--            obs1 187 (Word8 final read through the Addr path).
{-# NOINLINE mix8Loss #-}
mix8Loss :: Int# -> Int# -> Int# -> Int#
mix8Loss lane order observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base lane
        in case writeInt8Array# bytes lane (intToInt8# 0xAA#) s1 of
          s2 -> case order of
            0# -> case casInt8Array# bytes lane (intToInt8# 0xAA#) (intToInt8# 0xBB#) s2 of
              (# s3, _w1 #) ->
                case atomicCasWord8Addr# address (wordToWord8# 0x00##) (wordToWord8# 0xCC##) s3 of
                  (# s4, w2 #) -> case readInt8Array# bytes lane s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, word2Int# (word8ToWord# w2) #)
                      _# -> (# s5, int8ToInt# final #)
            _# -> case atomicCasWord8Addr# address (wordToWord8# 0xAA##) (wordToWord8# 0xBB##) s2 of
              (# s3, _w1 #) ->
                case casInt8Array# bytes lane (intToInt8# 0x00#) (intToInt8# 0xCC#) s3 of
                  (# s4, w2 #) -> case readWord8OffAddr# base lane s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, int8ToInt# w2 #)
                      _# -> (# s5, word2Int# (word8ToWord# final) #)) of
    (# _, result #) -> result

-- 16-bit mix on 16-bit-unit index; the Addr lane sits at byte offset
-- index * 2. Expected oracle rows (index 1, cover 0):
--   order 0: obs0 22136 (Word16 second witness),
--            obs1 -25924 (Int16 final read through the ByteArray path);
--   order 1: obs0 22136 (Int16 second witness),
--            obs1 39612 (Word16 final read through the Addr path).
{-# NOINLINE mix16Win #-}
mix16Win :: Int# -> Int# -> Int# -> Int#
mix16Win index order observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base (index *# 2#)
        in case writeInt16Array# bytes index (intToInt16# 0x1234#) s1 of
          s2 -> case order of
            0# -> case casInt16Array# bytes index (intToInt16# 0x1234#) (intToInt16# 0x5678#) s2 of
              (# s3, _w1 #) ->
                case atomicCasWord16Addr# address (wordToWord16# 0x5678##) (wordToWord16# 0x9ABC##) s3 of
                  (# s4, w2 #) -> case readInt16Array# bytes index s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, word2Int# (word16ToWord# w2) #)
                      _# -> (# s5, int16ToInt# final #)
            _# -> case atomicCasWord16Addr# address (wordToWord16# 0x1234##) (wordToWord16# 0x5678##) s2 of
              (# s3, _w1 #) ->
                case casInt16Array# bytes index (intToInt16# 0x5678#) (intToInt16# 0x9ABC#) s3 of
                  (# s4, w2 #) -> case readWord16OffAddr# base index s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, int16ToInt# w2 #)
                      _# -> (# s5, word2Int# (word16ToWord# final) #)) of
    (# _, result #) -> result

-- 16-bit loss through the second entry point. Expected oracle rows
-- (index 3, cover 1): every observed value is 1.
{-# NOINLINE mix16Loss #-}
mix16Loss :: Int# -> Int# -> Int# -> Int#
mix16Loss index order observation =
  case runRW# (\s0 -> case newPinnedByteArray# 8# s0 of
      (# s1, bytes #) ->
        let base = mutableByteArrayContents# bytes
            address = plusAddr# base (index *# 2#)
        in case writeInt16Array# bytes index (intToInt16# 0x8000#) s1 of
          s2 -> case order of
            0# -> case casInt16Array# bytes index (intToInt16# 0x8000#) (intToInt16# 0x0001#) s2 of
              (# s3, _w1 #) ->
                case atomicCasWord16Addr# address (wordToWord16# 0xFFFF##) (wordToWord16# 0x0002##) s3 of
                  (# s4, w2 #) -> case readInt16Array# bytes index s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, word2Int# (word16ToWord# w2) #)
                      _# -> (# s5, int16ToInt# final #)
            _# -> case atomicCasWord16Addr# address (wordToWord16# 0x8000##) (wordToWord16# 0x0001##) s2 of
              (# s3, _w1 #) ->
                case casInt16Array# bytes index (intToInt16# 0xFFFF#) (intToInt16# 0x0002#) s3 of
                  (# s4, w2 #) -> case readWord16OffAddr# base index s4 of
                    (# s5, final #) -> case observation of
                      0# -> (# s5, int16ToInt# w2 #)
                      _# -> (# s5, word2Int# (word16ToWord# final) #)) of
    (# _, result #) -> result
