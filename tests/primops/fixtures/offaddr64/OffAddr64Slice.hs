-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr64Slice
  ( iRW, wRW, i64RW, w64RW, dRW
  , w8iRW, w8wRW, w8i64RW, w8w64RW, w8dRW
  , unalI64RW, unalDRW
  ) where

import GHC.Exts

-- Entry-style differential workers for the P6 OFFADDR64 slice. Each worker
-- allocates a fresh 64-byte pinned array, operates, and folds read+index
-- results into one Int# (F-P1 agreement is value-visible: any read/index
-- skew changes the sum and fails the corpus). State is threaded
-- explicitly off realWorld# (no runRW#). All NOINLINE. Double values are
-- compared bit-exact via castDoubleToWord64# (no double2Int# truncation
-- in the comparison path). The Word8As lanes are FULL-WIDTH 8-byte
-- accesses at raw byte offsets (values round-trip whole, natively
-- proven); only the addressing granularity differs from the element
-- lanes (index x8). All spans must stay in-bounds: the JVM profile is
-- F-B1 fail-closed while native GHC bounds are unchecked.

{-# NOINLINE iRW #-}
iRW :: Int# -> Int# -> Int#
iRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeIntOffAddr# addr off# v# s1 of
      s2 -> case readIntOffAddr# addr off# s2 of
        (# _, r# #) -> r# +# indexIntOffAddr# addr off#

{-# NOINLINE wRW #-}
wRW :: Int# -> Word# -> Int#
wRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWordOffAddr# addr off# v# s1 of
      s2 -> case readWordOffAddr# addr off# s2 of
        (# _, r# #) -> word2Int# r# +# word2Int# (indexWordOffAddr# addr off#)

{-# NOINLINE i64RW #-}
i64RW :: Int# -> Int# -> Int#
i64RW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt64OffAddr# addr off# (intToInt64# v#) s1 of
      s2 -> case readInt64OffAddr# addr off# s2 of
        (# _, r# #) -> int64ToInt# r# +# int64ToInt# (indexInt64OffAddr# addr off#)

{-# NOINLINE w64RW #-}
w64RW :: Int# -> Word# -> Int#
w64RW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord64OffAddr# addr off# (wordToWord64# v#) s1 of
      s2 -> case readWord64OffAddr# addr off# s2 of
        (# _, r# #) -> word2Int# (word64ToWord# r#) +# word2Int# (word64ToWord# (indexWord64OffAddr# addr off#))

{-# NOINLINE dRW #-}
dRW :: Int# -> Word# -> Int#
dRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeDoubleOffAddr# addr off# (castWord64ToDouble# (wordToWord64# v#)) s1 of
      s2 -> case readDoubleOffAddr# addr off# s2 of
        (# _, r# #) -> word2Int# (word64ToWord# (castDoubleToWord64# r#)) +# word2Int# (word64ToWord# (castDoubleToWord64# (indexDoubleOffAddr# addr off#)))

{-# NOINLINE w8iRW #-}
w8iRW :: Int# -> Int# -> Int#
w8iRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsInt# addr off# v# s1 of
      s2 -> case readWord8OffAddrAsInt# addr off# s2 of
        (# _, r# #) -> r# +# indexWord8OffAddrAsInt# addr off#

{-# NOINLINE w8wRW #-}
w8wRW :: Int# -> Word# -> Int#
w8wRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsWord# addr off# v# s1 of
      s2 -> case readWord8OffAddrAsWord# addr off# s2 of
        (# _, r# #) -> word2Int# r# +# word2Int# (indexWord8OffAddrAsWord# addr off#)

{-# NOINLINE w8i64RW #-}
w8i64RW :: Int# -> Int# -> Int#
w8i64RW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsInt64# addr off# (intToInt64# v#) s1 of
      s2 -> case readWord8OffAddrAsInt64# addr off# s2 of
        (# _, r# #) -> int64ToInt# r# +# int64ToInt# (indexWord8OffAddrAsInt64# addr off#)

{-# NOINLINE w8w64RW #-}
w8w64RW :: Int# -> Word# -> Int#
w8w64RW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsWord64# addr off# (wordToWord64# v#) s1 of
      s2 -> case readWord8OffAddrAsWord64# addr off# s2 of
        (# _, r# #) -> word2Int# (word64ToWord# r#) +# word2Int# (word64ToWord# (indexWord8OffAddrAsWord64# addr off#))

{-# NOINLINE w8dRW #-}
w8dRW :: Int# -> Int# -> Int#
w8dRW off# v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsDouble# addr off# (int2Double# v#) s1 of
      s2 -> case readWord8OffAddrAsDouble# addr off# s2 of
        (# _, r# #) -> word2Int# (word64ToWord# (castDoubleToWord64# r#)) +# word2Int# (word64ToWord# (castDoubleToWord64# (indexWord8OffAddrAsDouble# addr off#)))

-- Unaligned: base+1 with index 0 reaches bytes 1..8 (LE 8-byte access,
-- must succeed per P3 F-E1 precedent).
{-# NOINLINE unalI64RW #-}
unalI64RW :: Int# -> Int#
unalI64RW v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case plusAddr# addr 1# of
      uaddr -> case writeInt64OffAddr# uaddr 0# (intToInt64# v#) s1 of
        s2 -> case readInt64OffAddr# uaddr 0# s2 of
          (# _, r# #) -> int64ToInt# r# +# int64ToInt# (indexInt64OffAddr# uaddr 0#)

{-# NOINLINE unalDRW #-}
unalDRW :: Word# -> Int#
unalDRW v# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case plusAddr# addr 1# of
      uaddr -> case writeDoubleOffAddr# uaddr 0# (castWord64ToDouble# (wordToWord64# v#)) s1 of
        s2 -> case readDoubleOffAddr# uaddr 0# s2 of
          (# _, r# #) -> word2Int# (word64ToWord# (castDoubleToWord64# r#)) +# word2Int# (word64ToWord# (castDoubleToWord64# (indexDoubleOffAddr# uaddr 0#)))
