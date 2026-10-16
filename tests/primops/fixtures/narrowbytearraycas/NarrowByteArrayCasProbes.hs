-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module NarrowByteArrayCasProbes
  ( cas8Heap
  , cas8Pinned
  , cas16Heap
  , cas16Pinned
  ) where

import GHC.Exts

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
