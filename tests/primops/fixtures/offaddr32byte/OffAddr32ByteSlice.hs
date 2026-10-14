-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr32ByteSlice
  ( wcRW, i32RW, w32RW, fRW, wcElemRW, unalW32RW
  ) where

import GHC.Exts

-- Entry-style differential workers for the P7 OFFADDR32BYTE slice. Each
-- worker allocates a fresh 32-byte pinned array, operates, and folds
-- read+index results into one Int# (F-P1 agreement is value-visible: any
-- read/index skew changes the sum and fails the corpus). Point-in-time
-- indexes (unlike the Positive's lazy lets, which observe final memory
-- per the P3 precedent note). State is threaded explicitly off
-- realWorld# (no runRW#). All NOINLINE. Float values are compared
-- bit-exact via castFloatToWord32#. All spans stay in-bounds: the JVM
-- profile is F-B1 fail-closed while native GHC bounds are unchecked.

{-# NOINLINE wcRW #-}
wcRW :: Int# -> Int# -> Int#
wcRW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsWideChar# addr off# (chr# v#) s1 of
      s2 -> case readWord8OffAddrAsWideChar# addr off# s2 of
        (# _, r# #) -> ord# r# +# ord# (indexWord8OffAddrAsWideChar# addr off#)

{-# NOINLINE i32RW #-}
i32RW :: Int# -> Int# -> Int#
i32RW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsInt32# addr off# (intToInt32# v#) s1 of
      s2 -> case readWord8OffAddrAsInt32# addr off# s2 of
        (# _, r# #) -> int32ToInt# r# +# int32ToInt# (indexWord8OffAddrAsInt32# addr off#)

{-# NOINLINE w32RW #-}
w32RW :: Int# -> Word# -> Int#
w32RW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsWord32# addr off# (wordToWord32# v#) s1 of
      s2 -> case readWord8OffAddrAsWord32# addr off# s2 of
        (# _, r# #) -> word2Int# (word32ToWord# r#) +# word2Int# (word32ToWord# (indexWord8OffAddrAsWord32# addr off#))

{-# NOINLINE fRW #-}
fRW :: Int# -> Word# -> Int#
fRW off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord8OffAddrAsFloat# addr off# (castWord32ToFloat# (wordToWord32# v#)) s1 of
      s2 -> case readWord8OffAddrAsFloat# addr off# s2 of
        (# _, r# #) -> word2Int# (word32ToWord# (castFloatToWord32# r#)) +# word2Int# (word32ToWord# (castFloatToWord32# (indexWord8OffAddrAsFloat# addr off#)))

-- Element WideChar lane (index x4, R-32): write/read are the previously
-- implemented element rows; the index is this slice's row.
{-# NOINLINE wcElemRW #-}
wcElemRW :: Int# -> Int# -> Int#
wcElemRW idx# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWideCharOffAddr# addr idx# (chr# v#) s1 of
      s2 -> case readWideCharOffAddr# addr idx# s2 of
        (# _, r# #) -> ord# r# +# ord# (indexWideCharOffAddr# addr idx#)

-- Unaligned: base+1 with byte offset 17 reaches bytes 18..21 (odd
-- address, 4-byte LE access, must succeed per F-E1).
{-# NOINLINE unalW32RW #-}
unalW32RW :: Word# -> Int#
unalW32RW v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case plusAddr# addr 1# of
      base1 -> case writeWord8OffAddrAsWord32# base1 17# (wordToWord32# v#) s1 of
        s2 -> case readWord8OffAddrAsWord32# base1 17# s2 of
          (# _, r# #) -> word2Int# (word32ToWord# r#) +# word2Int# (word32ToWord# (indexWord8OffAddrAsWord32# base1 17#))
