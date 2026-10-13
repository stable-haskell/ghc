-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddrSlice
  ( i8RW, chRW, w8cRW, w8Idx, i32RW, w32RW, flRW, evbRW, unalRW, unalFlRW
  ) where

import GHC.Exts

-- Entry-style differential workers for the P3 OFFADDR slice. Each worker
-- allocates a fresh 32-byte pinned array, operates, and folds read+index
-- results into one Int# (F-P1 agreement is value-visible: any read/index
-- skew changes the sum and fails the corpus). State is threaded
-- explicitly off realWorld# (no runRW#). All NOINLINE.

{-# NOINLINE i8RW #-}
i8RW :: Int# -> Int# -> Int#
i8RW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt8OffAddr# addr off# (intToInt8# v#) s1 of
      s2 -> case readInt8OffAddr# addr off# s2 of
        (# _, r# #) -> int8ToInt# r# +# int8ToInt# (indexInt8OffAddr# addr off#)

{-# NOINLINE chRW #-}
chRW :: Int# -> Int# -> Int#
chRW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeCharOffAddr# addr off# (chr# v#) s1 of
      s2 -> case readCharOffAddr# addr off# s2 of
        (# s3, r1# #) -> case readCharOffAddr# addr off# s3 of
          (# _, r2# #) -> ord# r1# +# ord# r2#

{-# NOINLINE w8cRW #-}
w8cRW :: Int# -> Int# -> Int#
w8cRW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsChar# addr off# (chr# v#) s1 of
      s2 -> case readWord8OffAddrAsChar# addr off# s2 of
        (# _, r# #) -> ord# r# +# ord# (indexWord8OffAddrAsChar# addr off#)

{-# NOINLINE w8Idx #-}
w8Idx :: Int# -> Int# -> Int#
w8Idx off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt8OffAddr# addr off# (intToInt8# v#) s1 of
      _ -> word2Int# (word8ToWord# (indexWord8OffAddr# addr off#))

{-# NOINLINE i32RW #-}
i32RW :: Int# -> Int# -> Int#
i32RW ix# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt32OffAddr# addr ix# (intToInt32# v#) s1 of
      s2 -> case readInt32OffAddr# addr ix# s2 of
        (# _, r# #) -> int32ToInt# r# +# int32ToInt# (indexInt32OffAddr# addr ix#)

{-# NOINLINE w32RW #-}
w32RW :: Int# -> Int# -> Int#
w32RW ix# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord32OffAddr# addr ix# (wordToWord32# (int2Word# v#)) s1 of
      s2 -> case readWord32OffAddr# addr ix# s2 of
        (# _, r# #) -> word2Int# (word32ToWord# r#) +#
                       word2Int# (word32ToWord# (indexWord32OffAddr# addr ix#))

{-# NOINLINE flRW #-}
flRW :: Int# -> Int# -> Int#
flRW ix# bits# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeFloatOffAddr# addr ix#
                  (castWord32ToFloat# (wordToWord32# (int2Word# bits#))) s1 of
      s2 -> case readFloatOffAddr# addr ix# s2 of
        (# _, r# #) -> word2Int# (word32ToWord# (castFloatToWord32# r#)) +#
                       word2Int# (word32ToWord# (castFloatToWord32# (indexFloatOffAddr# addr ix#)))

-- Element-vs-byte: i32 index 1 aliases bytes 4..7 (LE); read byte 6.
{-# NOINLINE evbRW #-}
evbRW :: Int# -> Int#
evbRW v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt32OffAddr# addr 1# (intToInt32# v#) s1 of
      s2 -> case readInt8OffAddr# addr 6# s2 of
        (# _, r# #) -> int8ToInt# r#

-- Unaligned: base+1 i32 index 1 reaches bytes 5..8 (LE 4-byte access).
{-# NOINLINE unalRW #-}
unalRW :: Int# -> Int#
unalRW v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt32OffAddr# (plusAddr# addr 1#) 1# (intToInt32# v#) s1 of
      s2 -> case readInt32OffAddr# (plusAddr# addr 1#) 1# s2 of
        (# _, r# #) -> int32ToInt# r# +#
                       int32ToInt# (indexInt32OffAddr# (plusAddr# addr 1#) 1#)

-- Unaligned float: base+1 float index 0 reaches bytes 1..4.
{-# NOINLINE unalFlRW #-}
unalFlRW :: Int# -> Int#
unalFlRW bits# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeFloatOffAddr# (plusAddr# addr 1#) 0#
                  (castWord32ToFloat# (wordToWord32# (int2Word# bits#))) s1 of
      s2 -> case readFloatOffAddr# (plusAddr# addr 1#) 0# s2 of
        (# _, r# #) -> word2Int# (word32ToWord# (castFloatToWord32# r#)) +#
                       word2Int# (word32ToWord# (castFloatToWord32#
                         (indexFloatOffAddr# (plusAddr# addr 1#) 0#)))
