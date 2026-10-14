-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr16Entry (entry) where

import GHC.Exts

-- Closed unary Int# workers keep the JVM link surface free of IO/base.
{-# NOINLINE signed16RW #-}
signed16RW :: Int# -> Int# -> Int#
signed16RW ix# value# = case newPinnedByteArray# 16# realWorld# of
  (# s0, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt16OffAddr# addr ix# (intToInt16# value#) s0 of
      s1 -> case readInt16OffAddr# addr ix# s1 of
        (# s2, got# #) ->
          let total# = int16ToInt# got# +# int16ToInt# (indexInt16OffAddr# addr ix#)
          in case touch# arr s2 of
            s3 -> total#

{-# NOINLINE unsigned16RW #-}
unsigned16RW :: Int# -> Int# -> Int#
unsigned16RW ix# value# = case newPinnedByteArray# 16# realWorld# of
  (# s0, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord16OffAddr# addr ix# (wordToWord16# (int2Word# value#)) s0 of
      s1 -> case readWord16OffAddr# addr ix# s1 of
        (# s2, got# #) ->
          let total# = word2Int# (word16ToWord# got#) +#
                       word2Int# (word16ToWord# (indexWord16OffAddr# addr ix#))
          in case touch# arr s2 of
            s3 -> total#

{-# NOINLINE byteSigned16RW #-}
byteSigned16RW :: Int# -> Int# -> Int#
byteSigned16RW off# value# = case newPinnedByteArray# 16# realWorld# of
  (# s0, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsInt16# addr off# (intToInt16# value#) s0 of
      s1 -> case readWord8OffAddrAsInt16# addr off# s1 of
        (# s2, got# #) ->
          let total# = int16ToInt# got# +#
                       int16ToInt# (indexWord8OffAddrAsInt16# addr off#)
          in case touch# arr s2 of
            s3 -> total#

{-# NOINLINE byteUnsigned16RW #-}
byteUnsigned16RW :: Int# -> Int# -> Int#
byteUnsigned16RW off# value# = case newPinnedByteArray# 16# realWorld# of
  (# s0, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsWord16# addr off#
                (wordToWord16# (int2Word# value#)) s0 of
      s1 -> case readWord8OffAddrAsWord16# addr off# s1 of
        (# s2, got# #) ->
          let total# = word2Int# (word16ToWord# got#) +#
                       word2Int# (word16ToWord# (indexWord8OffAddrAsWord16# addr off#))
          in case touch# arr s2 of
            s3 -> total#

-- Four differential arms cover all twelve primops and fold each read/index
-- pair. Normal names scale by two; Word8As names use raw byte offsets.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n# = case n# of
  0# -> signed16RW 0# (-32768#)
  1# -> unsigned16RW 1# 65535#
  2# -> byteSigned16RW 5# (-32768#)
  3# -> byteUnsigned16RW 13# 32769#
  _ -> 987654321#
