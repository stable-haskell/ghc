-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Order-exact per-lane OffAddr vector observations (ordinary/As reads).
-- |
-- Each selector names one lane of one vector load: the source span
-- is seeded with the shared raw-byte corpus, the vector is loaded
-- with an ordinary (full-width) or As (scalar-element) vector read,
-- stored to a witness span with the matching vector write, and
-- observed lane-by-lane with scalar OffAddr reads of the matching
-- element width. Every lane value and position is pinned (no
-- checksum aggregate). Both views target the same bytes (As index N
-- aliases ordinary index 1), so any mis-scaling fails its own row.
-- Pure index/read agreement (F-P1) stays pinned per byte by
-- VecOffAddrByteEntry and per vector by VecOffAddrEmitCheck; this
-- corpus pins full-lane order for the read legs.
-- |
-- Layout: dense 924 rows (sum 2*N over the 30 shapes in KIND_NAMES
-- order, seed shapeIdx+11) plus the default probe. Row = base[shape]
-- + view*N + lane, view 0=ordinary 1=As.
module VecOffAddrLaneEntry (entry) where

import GHC.Exts

{-# NOINLINE sourceByte #-}
sourceByte :: Int# -> Int# -> Int#
sourceByte seed i = case remInt# i 64# of
  0# -> 1#
  1# -> 0#
  2# -> 0#
  3# -> 0#
  4# -> 0#
  5# -> 0#
  6# -> 240#
  7# -> 127#
  8# -> 0#
  9# -> 0#
  10# -> 0#
  11# -> 0#
  12# -> 0#
  13# -> 0#
  14# -> 0#
  15# -> 128#
  16# -> 1#
  17# -> 0#
  18# -> 128#
  19# -> 127#
  20# -> 0#
  21# -> 0#
  22# -> 0#
  23# -> 128#
  24# -> 69#
  25# -> 35#
  26# -> 193#
  27# -> 255#
  28# -> 0#
  29# -> 0#
  30# -> 0#
  31# -> 0#
  32# -> 188#
  33# -> 154#
  34# -> 120#
  35# -> 86#
  36# -> 52#
  37# -> 18#
  38# -> 248#
  39# -> 255#
  40# -> 0#
  41# -> 0#
  42# -> 0#
  43# -> 0#
  44# -> 0#
  45# -> 0#
  46# -> 0#
  47# -> 128#
  48# -> 0#
  49# -> 0#
  50# -> 0#
  51# -> 0#
  52# -> 0#
  53# -> 0#
  54# -> 0#
  55# -> 0#
  _ -> andI# (i *# 37# +# seed) 255#

{-# NOINLINE initialize #-}
initialize :: Addr# -> Int# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initialize addr i n seed state = case i >=# n of
  0# -> case writeWord8OffAddr# addr i (wordToWord8# (int2Word# (sourceByte seed i))) state of
    next -> initialize addr (i +# 1#) n seed next
  _ -> state

{-# NOINLINE zero #-}
zero :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
zero addr i n state = case i >=# n of
  0# -> case writeWord8OffAddr# addr i (wordToWord8# (int2Word# 0#)) state of
    next -> zero addr (i +# 1#) n next
  _ -> state

{-# NOINLINE laneInt8X16 #-}
laneInt8X16 :: Int# -> Int# -> Int#
laneInt8X16 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 11# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readInt8X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt8X16OffAddr# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#
              _ -> case readInt8OffAddrAsInt8X16# src 16# s4 of
                (# s5, vec #) -> case writeInt8OffAddrAsInt8X16# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X8 #-}
laneInt16X8 :: Int# -> Int# -> Int#
laneInt16X8 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 12# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readInt16X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt16X8OffAddr# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#
              _ -> case readInt16OffAddrAsInt16X8# src 8# s4 of
                (# s5, vec #) -> case writeInt16OffAddrAsInt16X8# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X4 #-}
laneInt32X4 :: Int# -> Int# -> Int#
laneInt32X4 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 13# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readInt32X4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt32X4OffAddr# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#
              _ -> case readInt32OffAddrAsInt32X4# src 4# s4 of
                (# s5, vec #) -> case writeInt32OffAddrAsInt32X4# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X2 #-}
laneInt64X2 :: Int# -> Int# -> Int#
laneInt64X2 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 14# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readInt64X2OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt64X2OffAddr# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#
              _ -> case readInt64OffAddrAsInt64X2# src 2# s4 of
                (# s5, vec #) -> case writeInt64OffAddrAsInt64X2# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneInt8X32 #-}
laneInt8X32 :: Int# -> Int# -> Int#
laneInt8X32 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 15# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readInt8X32OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt8X32OffAddr# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#
              _ -> case readInt8OffAddrAsInt8X32# src 32# s4 of
                (# s5, vec #) -> case writeInt8OffAddrAsInt8X32# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X16 #-}
laneInt16X16 :: Int# -> Int# -> Int#
laneInt16X16 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 16# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readInt16X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt16X16OffAddr# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#
              _ -> case readInt16OffAddrAsInt16X16# src 16# s4 of
                (# s5, vec #) -> case writeInt16OffAddrAsInt16X16# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X8 #-}
laneInt32X8 :: Int# -> Int# -> Int#
laneInt32X8 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 17# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readInt32X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt32X8OffAddr# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#
              _ -> case readInt32OffAddrAsInt32X8# src 8# s4 of
                (# s5, vec #) -> case writeInt32OffAddrAsInt32X8# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X4 #-}
laneInt64X4 :: Int# -> Int# -> Int#
laneInt64X4 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 18# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readInt64X4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt64X4OffAddr# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#
              _ -> case readInt64OffAddrAsInt64X4# src 4# s4 of
                (# s5, vec #) -> case writeInt64OffAddrAsInt64X4# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneInt8X64 #-}
laneInt8X64 :: Int# -> Int# -> Int#
laneInt8X64 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 19# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readInt8X64OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt8X64OffAddr# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#
              _ -> case readInt8OffAddrAsInt8X64# src 64# s4 of
                (# s5, vec #) -> case writeInt8OffAddrAsInt8X64# dst 0# vec s5 of
                  s6 -> case readInt8OffAddr# dst lane s6 of
                    (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X32 #-}
laneInt16X32 :: Int# -> Int# -> Int#
laneInt16X32 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 20# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readInt16X32OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt16X32OffAddr# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#
              _ -> case readInt16OffAddrAsInt16X32# src 32# s4 of
                (# s5, vec #) -> case writeInt16OffAddrAsInt16X32# dst 0# vec s5 of
                  s6 -> case readInt16OffAddr# dst lane s6 of
                    (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X16 #-}
laneInt32X16 :: Int# -> Int# -> Int#
laneInt32X16 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 21# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readInt32X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt32X16OffAddr# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#
              _ -> case readInt32OffAddrAsInt32X16# src 16# s4 of
                (# s5, vec #) -> case writeInt32OffAddrAsInt32X16# dst 0# vec s5 of
                  s6 -> case readInt32OffAddr# dst lane s6 of
                    (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X8 #-}
laneInt64X8 :: Int# -> Int# -> Int#
laneInt64X8 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 22# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readInt64X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeInt64X8OffAddr# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#
              _ -> case readInt64OffAddrAsInt64X8# src 8# s4 of
                (# s5, vec #) -> case writeInt64OffAddrAsInt64X8# dst 0# vec s5 of
                  s6 -> case readInt64OffAddr# dst lane s6 of
                    (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneWord8X16 #-}
laneWord8X16 :: Int# -> Int# -> Int#
laneWord8X16 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 23# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readWord8X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord8X16OffAddr# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)
              _ -> case readWord8OffAddrAsWord8X16# src 16# s4 of
                (# s5, vec #) -> case writeWord8OffAddrAsWord8X16# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X8 #-}
laneWord16X8 :: Int# -> Int# -> Int#
laneWord16X8 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 24# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readWord16X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord16X8OffAddr# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)
              _ -> case readWord16OffAddrAsWord16X8# src 8# s4 of
                (# s5, vec #) -> case writeWord16OffAddrAsWord16X8# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X4 #-}
laneWord32X4 :: Int# -> Int# -> Int#
laneWord32X4 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 25# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readWord32X4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord32X4OffAddr# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)
              _ -> case readWord32OffAddrAsWord32X4# src 4# s4 of
                (# s5, vec #) -> case writeWord32OffAddrAsWord32X4# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X2 #-}
laneWord64X2 :: Int# -> Int# -> Int#
laneWord64X2 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 26# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readWord64X2OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord64X2OffAddr# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)
              _ -> case readWord64OffAddrAsWord64X2# src 2# s4 of
                (# s5, vec #) -> case writeWord64OffAddrAsWord64X2# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneWord8X32 #-}
laneWord8X32 :: Int# -> Int# -> Int#
laneWord8X32 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 27# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readWord8X32OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord8X32OffAddr# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)
              _ -> case readWord8OffAddrAsWord8X32# src 32# s4 of
                (# s5, vec #) -> case writeWord8OffAddrAsWord8X32# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X16 #-}
laneWord16X16 :: Int# -> Int# -> Int#
laneWord16X16 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 28# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readWord16X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord16X16OffAddr# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)
              _ -> case readWord16OffAddrAsWord16X16# src 16# s4 of
                (# s5, vec #) -> case writeWord16OffAddrAsWord16X16# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X8 #-}
laneWord32X8 :: Int# -> Int# -> Int#
laneWord32X8 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 29# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readWord32X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord32X8OffAddr# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)
              _ -> case readWord32OffAddrAsWord32X8# src 8# s4 of
                (# s5, vec #) -> case writeWord32OffAddrAsWord32X8# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X4 #-}
laneWord64X4 :: Int# -> Int# -> Int#
laneWord64X4 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 30# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readWord64X4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord64X4OffAddr# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)
              _ -> case readWord64OffAddrAsWord64X4# src 4# s4 of
                (# s5, vec #) -> case writeWord64OffAddrAsWord64X4# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneWord8X64 #-}
laneWord8X64 :: Int# -> Int# -> Int#
laneWord8X64 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 31# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readWord8X64OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord8X64OffAddr# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)
              _ -> case readWord8OffAddrAsWord8X64# src 64# s4 of
                (# s5, vec #) -> case writeWord8OffAddrAsWord8X64# dst 0# vec s5 of
                  s6 -> case readWord8OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X32 #-}
laneWord16X32 :: Int# -> Int# -> Int#
laneWord16X32 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 32# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readWord16X32OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord16X32OffAddr# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)
              _ -> case readWord16OffAddrAsWord16X32# src 32# s4 of
                (# s5, vec #) -> case writeWord16OffAddrAsWord16X32# dst 0# vec s5 of
                  s6 -> case readWord16OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X16 #-}
laneWord32X16 :: Int# -> Int# -> Int#
laneWord32X16 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 33# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readWord32X16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord32X16OffAddr# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)
              _ -> case readWord32OffAddrAsWord32X16# src 16# s4 of
                (# s5, vec #) -> case writeWord32OffAddrAsWord32X16# dst 0# vec s5 of
                  s6 -> case readWord32OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X8 #-}
laneWord64X8 :: Int# -> Int# -> Int#
laneWord64X8 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 34# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readWord64X8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeWord64X8OffAddr# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)
              _ -> case readWord64OffAddrAsWord64X8# src 8# s4 of
                (# s5, vec #) -> case writeWord64OffAddrAsWord64X8# dst 0# vec s5 of
                  s6 -> case readWord64OffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneFloatX4 #-}
laneFloatX4 :: Int# -> Int# -> Int#
laneFloatX4 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 35# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readFloatX4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeFloatX4OffAddr# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))
              _ -> case readFloatOffAddrAsFloatX4# src 4# s4 of
                (# s5, vec #) -> case writeFloatOffAddrAsFloatX4# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX2 #-}
laneDoubleX2 :: Int# -> Int# -> Int#
laneDoubleX2 variant lane = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# 36# s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case variant of
              0# -> case readDoubleX2OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeDoubleX2OffAddr# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))
              _ -> case readDoubleOffAddrAsDoubleX2# src 2# s4 of
                (# s5, vec #) -> case writeDoubleOffAddrAsDoubleX2# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE laneFloatX8 #-}
laneFloatX8 :: Int# -> Int# -> Int#
laneFloatX8 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 37# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readFloatX8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeFloatX8OffAddr# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))
              _ -> case readFloatOffAddrAsFloatX8# src 8# s4 of
                (# s5, vec #) -> case writeFloatOffAddrAsFloatX8# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX4 #-}
laneDoubleX4 :: Int# -> Int# -> Int#
laneDoubleX4 variant lane = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# 38# s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case variant of
              0# -> case readDoubleX4OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeDoubleX4OffAddr# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))
              _ -> case readDoubleOffAddrAsDoubleX4# src 4# s4 of
                (# s5, vec #) -> case writeDoubleOffAddrAsDoubleX4# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE laneFloatX16 #-}
laneFloatX16 :: Int# -> Int# -> Int#
laneFloatX16 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 39# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readFloatX16OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeFloatX16OffAddr# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))
              _ -> case readFloatOffAddrAsFloatX16# src 16# s4 of
                (# s5, vec #) -> case writeFloatOffAddrAsFloatX16# dst 0# vec s5 of
                  s6 -> case readFloatOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX8 #-}
laneDoubleX8 :: Int# -> Int# -> Int#
laneDoubleX8 variant lane = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# 40# s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case variant of
              0# -> case readDoubleX8OffAddr# src 1# s4 of
                (# s5, vec #) -> case writeDoubleX8OffAddr# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))
              _ -> case readDoubleOffAddrAsDoubleX8# src 8# s4 of
                (# s5, vec #) -> case writeDoubleOffAddrAsDoubleX8# dst 0# vec s5 of
                  s6 -> case readDoubleOffAddr# dst lane s6 of
                    (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry sel = case (sel <# 0#) of
  1# -> -1#
  _ -> case (sel <# 32#) of
    1# -> laneInt8X16 ((sel -# 0#) `quotInt#` 16#) ((sel -# 0#) `remInt#` 16#)
    _ -> case (sel <# 48#) of
      1# -> laneInt16X8 ((sel -# 32#) `quotInt#` 8#) ((sel -# 32#) `remInt#` 8#)
      _ -> case (sel <# 56#) of
        1# -> laneInt32X4 ((sel -# 48#) `quotInt#` 4#) ((sel -# 48#) `remInt#` 4#)
        _ -> case (sel <# 60#) of
          1# -> laneInt64X2 ((sel -# 56#) `quotInt#` 2#) ((sel -# 56#) `remInt#` 2#)
          _ -> case (sel <# 124#) of
            1# -> laneInt8X32 ((sel -# 60#) `quotInt#` 32#) ((sel -# 60#) `remInt#` 32#)
            _ -> case (sel <# 156#) of
              1# -> laneInt16X16 ((sel -# 124#) `quotInt#` 16#) ((sel -# 124#) `remInt#` 16#)
              _ -> case (sel <# 172#) of
                1# -> laneInt32X8 ((sel -# 156#) `quotInt#` 8#) ((sel -# 156#) `remInt#` 8#)
                _ -> case (sel <# 180#) of
                  1# -> laneInt64X4 ((sel -# 172#) `quotInt#` 4#) ((sel -# 172#) `remInt#` 4#)
                  _ -> case (sel <# 308#) of
                    1# -> laneInt8X64 ((sel -# 180#) `quotInt#` 64#) ((sel -# 180#) `remInt#` 64#)
                    _ -> case (sel <# 372#) of
                      1# -> laneInt16X32 ((sel -# 308#) `quotInt#` 32#) ((sel -# 308#) `remInt#` 32#)
                      _ -> case (sel <# 404#) of
                        1# -> laneInt32X16 ((sel -# 372#) `quotInt#` 16#) ((sel -# 372#) `remInt#` 16#)
                        _ -> case (sel <# 420#) of
                          1# -> laneInt64X8 ((sel -# 404#) `quotInt#` 8#) ((sel -# 404#) `remInt#` 8#)
                          _ -> case (sel <# 452#) of
                            1# -> laneWord8X16 ((sel -# 420#) `quotInt#` 16#) ((sel -# 420#) `remInt#` 16#)
                            _ -> case (sel <# 468#) of
                              1# -> laneWord16X8 ((sel -# 452#) `quotInt#` 8#) ((sel -# 452#) `remInt#` 8#)
                              _ -> case (sel <# 476#) of
                                1# -> laneWord32X4 ((sel -# 468#) `quotInt#` 4#) ((sel -# 468#) `remInt#` 4#)
                                _ -> case (sel <# 480#) of
                                  1# -> laneWord64X2 ((sel -# 476#) `quotInt#` 2#) ((sel -# 476#) `remInt#` 2#)
                                  _ -> case (sel <# 544#) of
                                    1# -> laneWord8X32 ((sel -# 480#) `quotInt#` 32#) ((sel -# 480#) `remInt#` 32#)
                                    _ -> case (sel <# 576#) of
                                      1# -> laneWord16X16 ((sel -# 544#) `quotInt#` 16#) ((sel -# 544#) `remInt#` 16#)
                                      _ -> case (sel <# 592#) of
                                        1# -> laneWord32X8 ((sel -# 576#) `quotInt#` 8#) ((sel -# 576#) `remInt#` 8#)
                                        _ -> case (sel <# 600#) of
                                          1# -> laneWord64X4 ((sel -# 592#) `quotInt#` 4#) ((sel -# 592#) `remInt#` 4#)
                                          _ -> case (sel <# 728#) of
                                            1# -> laneWord8X64 ((sel -# 600#) `quotInt#` 64#) ((sel -# 600#) `remInt#` 64#)
                                            _ -> case (sel <# 792#) of
                                              1# -> laneWord16X32 ((sel -# 728#) `quotInt#` 32#) ((sel -# 728#) `remInt#` 32#)
                                              _ -> case (sel <# 824#) of
                                                1# -> laneWord32X16 ((sel -# 792#) `quotInt#` 16#) ((sel -# 792#) `remInt#` 16#)
                                                _ -> case (sel <# 840#) of
                                                  1# -> laneWord64X8 ((sel -# 824#) `quotInt#` 8#) ((sel -# 824#) `remInt#` 8#)
                                                  _ -> case (sel <# 848#) of
                                                    1# -> laneFloatX4 ((sel -# 840#) `quotInt#` 4#) ((sel -# 840#) `remInt#` 4#)
                                                    _ -> case (sel <# 852#) of
                                                      1# -> laneDoubleX2 ((sel -# 848#) `quotInt#` 2#) ((sel -# 848#) `remInt#` 2#)
                                                      _ -> case (sel <# 868#) of
                                                        1# -> laneFloatX8 ((sel -# 852#) `quotInt#` 8#) ((sel -# 852#) `remInt#` 8#)
                                                        _ -> case (sel <# 876#) of
                                                          1# -> laneDoubleX4 ((sel -# 868#) `quotInt#` 4#) ((sel -# 868#) `remInt#` 4#)
                                                          _ -> case (sel <# 908#) of
                                                            1# -> laneFloatX16 ((sel -# 876#) `quotInt#` 16#) ((sel -# 876#) `remInt#` 16#)
                                                            _ -> case (sel <# 924#) of
                                                              1# -> laneDoubleX8 ((sel -# 908#) `quotInt#` 8#) ((sel -# 908#) `remInt#` 8#)
                                                              _ -> -1#

