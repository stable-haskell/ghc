-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Order-exact per-lane STRUCT observations via OffAddr transport.
-- |
-- Each selector names one lane of one STRUCT vector (broadcast /
-- insert / pack / shuffle) for input n=0 (n is runtime-derived from
-- the selector so STG cannot fold the chains). The vector is built
-- with the real STRUCT primops, stored with an ordinary vector
-- OffAddr write, and observed lane-by-lane with scalar OffAddr
-- reads, so every lane value and position is pinned (no checksum
-- aggregate can hide a permutation or short lane). Float lanes use
-- bit-exact casts (no float2Int# truncation). Unpack order stays
-- pinned at the emitter/RTS level (VecStructEmitCheck per-lane legs
-- plus VecStructCheck roundtrips); 64-wide transport without any
-- 64-result unpack is exercised here (no unpack site at all).
-- |
-- Layout: dense 1848 rows (sum 4*N over the 30 shapes in
-- KIND_NAMES order) plus the default probe. Row = base[shape] +
-- variant*N + lane, variant 0=broadcast 1=insert 2=pack 3=shuffle.
module VecStructLaneEntry (entry) where

import GHC.Exts
import GHC.Prim

{-# NOINLINE laneInt8X16 #-}
laneInt8X16 :: Int# -> Int# -> Int# -> Int#
laneInt8X16 n variant lane = case variant of
  0# -> let vec = broadcastInt8X16# s0 in roundtrip vec
  1# -> let b = broadcastInt8X16# s0 in let vec = insertInt8X16# b s1 3# in roundtrip vec
  2# -> let vec = packInt8X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastInt8X16# s0 in let p = packInt8X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleInt8X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = intToInt8# (n)
    s1 = intToInt8# ((n +# 1#))
    s2 = intToInt8# ((n +# 2#))
    s3 = intToInt8# ((n +# 3#))
    s4 = intToInt8# ((n +# 4#))
    s5 = intToInt8# ((n +# 5#))
    s6 = intToInt8# ((n +# 6#))
    s7 = intToInt8# ((n +# 7#))
    s8 = intToInt8# ((n +# 8#))
    s9 = intToInt8# ((n +# 9#))
    s10 = intToInt8# ((n +# 10#))
    s11 = intToInt8# ((n +# 11#))
    s12 = intToInt8# ((n +# 12#))
    s13 = intToInt8# ((n +# 13#))
    s14 = intToInt8# ((n +# 14#))
    s15 = intToInt8# ((n +# 15#))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt8X16OffAddr# addr 0# vec st1 of
          st2 -> case readInt8OffAddr# addr lane st2 of
            (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X8 #-}
laneInt16X8 :: Int# -> Int# -> Int# -> Int#
laneInt16X8 n variant lane = case variant of
  0# -> let vec = broadcastInt16X8# s0 in roundtrip vec
  1# -> let b = broadcastInt16X8# s0 in let vec = insertInt16X8# b s1 3# in roundtrip vec
  2# -> let vec = packInt16X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastInt16X8# s0 in let p = packInt16X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleInt16X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = intToInt16# (n)
    s1 = intToInt16# ((n +# 1#))
    s2 = intToInt16# ((n +# 2#))
    s3 = intToInt16# ((n +# 3#))
    s4 = intToInt16# ((n +# 4#))
    s5 = intToInt16# ((n +# 5#))
    s6 = intToInt16# ((n +# 6#))
    s7 = intToInt16# ((n +# 7#))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt16X8OffAddr# addr 0# vec st1 of
          st2 -> case readInt16OffAddr# addr lane st2 of
            (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X4 #-}
laneInt32X4 :: Int# -> Int# -> Int# -> Int#
laneInt32X4 n variant lane = case variant of
  0# -> let vec = broadcastInt32X4# s0 in roundtrip vec
  1# -> let b = broadcastInt32X4# s0 in let vec = insertInt32X4# b s1 3# in roundtrip vec
  2# -> let vec = packInt32X4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastInt32X4# s0 in let p = packInt32X4# (# s0, s1, s2, s3 #) in let vec = shuffleInt32X4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = intToInt32# (n)
    s1 = intToInt32# ((n +# 1#))
    s2 = intToInt32# ((n +# 2#))
    s3 = intToInt32# ((n +# 3#))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt32X4OffAddr# addr 0# vec st1 of
          st2 -> case readInt32OffAddr# addr lane st2 of
            (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X2 #-}
laneInt64X2 :: Int# -> Int# -> Int# -> Int#
laneInt64X2 n variant lane = case variant of
  0# -> let vec = broadcastInt64X2# s0 in roundtrip vec
  1# -> let b = broadcastInt64X2# s0 in let vec = insertInt64X2# b s1 1# in roundtrip vec
  2# -> let vec = packInt64X2# (# s0, s1 #) in roundtrip vec
  _ -> let b = broadcastInt64X2# s0 in let p = packInt64X2# (# s0, s1 #) in let vec = shuffleInt64X2# b p (# 1#, 3# #) in roundtrip vec
  where
    s0 = intToInt64# (n)
    s1 = intToInt64# ((n +# 1#))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt64X2OffAddr# addr 0# vec st1 of
          st2 -> case readInt64OffAddr# addr lane st2 of
            (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneInt8X32 #-}
laneInt8X32 :: Int# -> Int# -> Int# -> Int#
laneInt8X32 n variant lane = case variant of
  0# -> let vec = broadcastInt8X32# s0 in roundtrip vec
  1# -> let b = broadcastInt8X32# s0 in let vec = insertInt8X32# b s1 3# in roundtrip vec
  2# -> let vec = packInt8X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in roundtrip vec
  _ -> let b = broadcastInt8X32# s0 in let p = packInt8X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in let vec = shuffleInt8X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #) in roundtrip vec
  where
    s0 = intToInt8# (n)
    s1 = intToInt8# ((n +# 1#))
    s2 = intToInt8# ((n +# 2#))
    s3 = intToInt8# ((n +# 3#))
    s4 = intToInt8# ((n +# 4#))
    s5 = intToInt8# ((n +# 5#))
    s6 = intToInt8# ((n +# 6#))
    s7 = intToInt8# ((n +# 7#))
    s8 = intToInt8# ((n +# 8#))
    s9 = intToInt8# ((n +# 9#))
    s10 = intToInt8# ((n +# 10#))
    s11 = intToInt8# ((n +# 11#))
    s12 = intToInt8# ((n +# 12#))
    s13 = intToInt8# ((n +# 13#))
    s14 = intToInt8# ((n +# 14#))
    s15 = intToInt8# ((n +# 15#))
    s16 = intToInt8# ((n +# 16#))
    s17 = intToInt8# ((n +# 17#))
    s18 = intToInt8# ((n +# 18#))
    s19 = intToInt8# ((n +# 19#))
    s20 = intToInt8# ((n +# 20#))
    s21 = intToInt8# ((n +# 21#))
    s22 = intToInt8# ((n +# 22#))
    s23 = intToInt8# ((n +# 23#))
    s24 = intToInt8# ((n +# 24#))
    s25 = intToInt8# ((n +# 25#))
    s26 = intToInt8# ((n +# 26#))
    s27 = intToInt8# ((n +# 27#))
    s28 = intToInt8# ((n +# 28#))
    s29 = intToInt8# ((n +# 29#))
    s30 = intToInt8# ((n +# 30#))
    s31 = intToInt8# ((n +# 31#))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt8X32OffAddr# addr 0# vec st1 of
          st2 -> case readInt8OffAddr# addr lane st2 of
            (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X16 #-}
laneInt16X16 :: Int# -> Int# -> Int# -> Int#
laneInt16X16 n variant lane = case variant of
  0# -> let vec = broadcastInt16X16# s0 in roundtrip vec
  1# -> let b = broadcastInt16X16# s0 in let vec = insertInt16X16# b s1 3# in roundtrip vec
  2# -> let vec = packInt16X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastInt16X16# s0 in let p = packInt16X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleInt16X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = intToInt16# (n)
    s1 = intToInt16# ((n +# 1#))
    s2 = intToInt16# ((n +# 2#))
    s3 = intToInt16# ((n +# 3#))
    s4 = intToInt16# ((n +# 4#))
    s5 = intToInt16# ((n +# 5#))
    s6 = intToInt16# ((n +# 6#))
    s7 = intToInt16# ((n +# 7#))
    s8 = intToInt16# ((n +# 8#))
    s9 = intToInt16# ((n +# 9#))
    s10 = intToInt16# ((n +# 10#))
    s11 = intToInt16# ((n +# 11#))
    s12 = intToInt16# ((n +# 12#))
    s13 = intToInt16# ((n +# 13#))
    s14 = intToInt16# ((n +# 14#))
    s15 = intToInt16# ((n +# 15#))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt16X16OffAddr# addr 0# vec st1 of
          st2 -> case readInt16OffAddr# addr lane st2 of
            (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X8 #-}
laneInt32X8 :: Int# -> Int# -> Int# -> Int#
laneInt32X8 n variant lane = case variant of
  0# -> let vec = broadcastInt32X8# s0 in roundtrip vec
  1# -> let b = broadcastInt32X8# s0 in let vec = insertInt32X8# b s1 3# in roundtrip vec
  2# -> let vec = packInt32X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastInt32X8# s0 in let p = packInt32X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleInt32X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = intToInt32# (n)
    s1 = intToInt32# ((n +# 1#))
    s2 = intToInt32# ((n +# 2#))
    s3 = intToInt32# ((n +# 3#))
    s4 = intToInt32# ((n +# 4#))
    s5 = intToInt32# ((n +# 5#))
    s6 = intToInt32# ((n +# 6#))
    s7 = intToInt32# ((n +# 7#))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt32X8OffAddr# addr 0# vec st1 of
          st2 -> case readInt32OffAddr# addr lane st2 of
            (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X4 #-}
laneInt64X4 :: Int# -> Int# -> Int# -> Int#
laneInt64X4 n variant lane = case variant of
  0# -> let vec = broadcastInt64X4# s0 in roundtrip vec
  1# -> let b = broadcastInt64X4# s0 in let vec = insertInt64X4# b s1 3# in roundtrip vec
  2# -> let vec = packInt64X4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastInt64X4# s0 in let p = packInt64X4# (# s0, s1, s2, s3 #) in let vec = shuffleInt64X4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = intToInt64# (n)
    s1 = intToInt64# ((n +# 1#))
    s2 = intToInt64# ((n +# 2#))
    s3 = intToInt64# ((n +# 3#))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt64X4OffAddr# addr 0# vec st1 of
          st2 -> case readInt64OffAddr# addr lane st2 of
            (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneInt8X64 #-}
laneInt8X64 :: Int# -> Int# -> Int# -> Int#
laneInt8X64 n variant lane = case variant of
  0# -> let vec = broadcastInt8X64# s0 in roundtrip vec
  1# -> let b = broadcastInt8X64# s0 in let vec = insertInt8X64# b s1 3# in roundtrip vec
  2# -> let vec = packInt8X64# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31, s32, s33, s34, s35, s36, s37, s38, s39, s40, s41, s42, s43, s44, s45, s46, s47, s48, s49, s50, s51, s52, s53, s54, s55, s56, s57, s58, s59, s60, s61, s62, s63 #) in roundtrip vec
  _ -> let b = broadcastInt8X64# s0 in let p = packInt8X64# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31, s32, s33, s34, s35, s36, s37, s38, s39, s40, s41, s42, s43, s44, s45, s46, s47, s48, s49, s50, s51, s52, s53, s54, s55, s56, s57, s58, s59, s60, s61, s62, s63 #) in let vec = shuffleInt8X64# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63#, 65#, 67#, 69#, 71#, 73#, 75#, 77#, 79#, 81#, 83#, 85#, 87#, 89#, 91#, 93#, 95#, 97#, 99#, 101#, 103#, 105#, 107#, 109#, 111#, 113#, 115#, 117#, 119#, 121#, 123#, 125#, 127# #) in roundtrip vec
  where
    s0 = intToInt8# (n)
    s1 = intToInt8# ((n +# 1#))
    s2 = intToInt8# ((n +# 2#))
    s3 = intToInt8# ((n +# 3#))
    s4 = intToInt8# ((n +# 4#))
    s5 = intToInt8# ((n +# 5#))
    s6 = intToInt8# ((n +# 6#))
    s7 = intToInt8# ((n +# 7#))
    s8 = intToInt8# ((n +# 8#))
    s9 = intToInt8# ((n +# 9#))
    s10 = intToInt8# ((n +# 10#))
    s11 = intToInt8# ((n +# 11#))
    s12 = intToInt8# ((n +# 12#))
    s13 = intToInt8# ((n +# 13#))
    s14 = intToInt8# ((n +# 14#))
    s15 = intToInt8# ((n +# 15#))
    s16 = intToInt8# ((n +# 16#))
    s17 = intToInt8# ((n +# 17#))
    s18 = intToInt8# ((n +# 18#))
    s19 = intToInt8# ((n +# 19#))
    s20 = intToInt8# ((n +# 20#))
    s21 = intToInt8# ((n +# 21#))
    s22 = intToInt8# ((n +# 22#))
    s23 = intToInt8# ((n +# 23#))
    s24 = intToInt8# ((n +# 24#))
    s25 = intToInt8# ((n +# 25#))
    s26 = intToInt8# ((n +# 26#))
    s27 = intToInt8# ((n +# 27#))
    s28 = intToInt8# ((n +# 28#))
    s29 = intToInt8# ((n +# 29#))
    s30 = intToInt8# ((n +# 30#))
    s31 = intToInt8# ((n +# 31#))
    s32 = intToInt8# ((n +# 32#))
    s33 = intToInt8# ((n +# 33#))
    s34 = intToInt8# ((n +# 34#))
    s35 = intToInt8# ((n +# 35#))
    s36 = intToInt8# ((n +# 36#))
    s37 = intToInt8# ((n +# 37#))
    s38 = intToInt8# ((n +# 38#))
    s39 = intToInt8# ((n +# 39#))
    s40 = intToInt8# ((n +# 40#))
    s41 = intToInt8# ((n +# 41#))
    s42 = intToInt8# ((n +# 42#))
    s43 = intToInt8# ((n +# 43#))
    s44 = intToInt8# ((n +# 44#))
    s45 = intToInt8# ((n +# 45#))
    s46 = intToInt8# ((n +# 46#))
    s47 = intToInt8# ((n +# 47#))
    s48 = intToInt8# ((n +# 48#))
    s49 = intToInt8# ((n +# 49#))
    s50 = intToInt8# ((n +# 50#))
    s51 = intToInt8# ((n +# 51#))
    s52 = intToInt8# ((n +# 52#))
    s53 = intToInt8# ((n +# 53#))
    s54 = intToInt8# ((n +# 54#))
    s55 = intToInt8# ((n +# 55#))
    s56 = intToInt8# ((n +# 56#))
    s57 = intToInt8# ((n +# 57#))
    s58 = intToInt8# ((n +# 58#))
    s59 = intToInt8# ((n +# 59#))
    s60 = intToInt8# ((n +# 60#))
    s61 = intToInt8# ((n +# 61#))
    s62 = intToInt8# ((n +# 62#))
    s63 = intToInt8# ((n +# 63#))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt8X64OffAddr# addr 0# vec st1 of
          st2 -> case readInt8OffAddr# addr lane st2 of
            (# _, x# #) -> int8ToInt# x#

{-# NOINLINE laneInt16X32 #-}
laneInt16X32 :: Int# -> Int# -> Int# -> Int#
laneInt16X32 n variant lane = case variant of
  0# -> let vec = broadcastInt16X32# s0 in roundtrip vec
  1# -> let b = broadcastInt16X32# s0 in let vec = insertInt16X32# b s1 3# in roundtrip vec
  2# -> let vec = packInt16X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in roundtrip vec
  _ -> let b = broadcastInt16X32# s0 in let p = packInt16X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in let vec = shuffleInt16X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #) in roundtrip vec
  where
    s0 = intToInt16# (n)
    s1 = intToInt16# ((n +# 1#))
    s2 = intToInt16# ((n +# 2#))
    s3 = intToInt16# ((n +# 3#))
    s4 = intToInt16# ((n +# 4#))
    s5 = intToInt16# ((n +# 5#))
    s6 = intToInt16# ((n +# 6#))
    s7 = intToInt16# ((n +# 7#))
    s8 = intToInt16# ((n +# 8#))
    s9 = intToInt16# ((n +# 9#))
    s10 = intToInt16# ((n +# 10#))
    s11 = intToInt16# ((n +# 11#))
    s12 = intToInt16# ((n +# 12#))
    s13 = intToInt16# ((n +# 13#))
    s14 = intToInt16# ((n +# 14#))
    s15 = intToInt16# ((n +# 15#))
    s16 = intToInt16# ((n +# 16#))
    s17 = intToInt16# ((n +# 17#))
    s18 = intToInt16# ((n +# 18#))
    s19 = intToInt16# ((n +# 19#))
    s20 = intToInt16# ((n +# 20#))
    s21 = intToInt16# ((n +# 21#))
    s22 = intToInt16# ((n +# 22#))
    s23 = intToInt16# ((n +# 23#))
    s24 = intToInt16# ((n +# 24#))
    s25 = intToInt16# ((n +# 25#))
    s26 = intToInt16# ((n +# 26#))
    s27 = intToInt16# ((n +# 27#))
    s28 = intToInt16# ((n +# 28#))
    s29 = intToInt16# ((n +# 29#))
    s30 = intToInt16# ((n +# 30#))
    s31 = intToInt16# ((n +# 31#))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt16X32OffAddr# addr 0# vec st1 of
          st2 -> case readInt16OffAddr# addr lane st2 of
            (# _, x# #) -> int16ToInt# x#

{-# NOINLINE laneInt32X16 #-}
laneInt32X16 :: Int# -> Int# -> Int# -> Int#
laneInt32X16 n variant lane = case variant of
  0# -> let vec = broadcastInt32X16# s0 in roundtrip vec
  1# -> let b = broadcastInt32X16# s0 in let vec = insertInt32X16# b s1 3# in roundtrip vec
  2# -> let vec = packInt32X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastInt32X16# s0 in let p = packInt32X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleInt32X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = intToInt32# (n)
    s1 = intToInt32# ((n +# 1#))
    s2 = intToInt32# ((n +# 2#))
    s3 = intToInt32# ((n +# 3#))
    s4 = intToInt32# ((n +# 4#))
    s5 = intToInt32# ((n +# 5#))
    s6 = intToInt32# ((n +# 6#))
    s7 = intToInt32# ((n +# 7#))
    s8 = intToInt32# ((n +# 8#))
    s9 = intToInt32# ((n +# 9#))
    s10 = intToInt32# ((n +# 10#))
    s11 = intToInt32# ((n +# 11#))
    s12 = intToInt32# ((n +# 12#))
    s13 = intToInt32# ((n +# 13#))
    s14 = intToInt32# ((n +# 14#))
    s15 = intToInt32# ((n +# 15#))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt32X16OffAddr# addr 0# vec st1 of
          st2 -> case readInt32OffAddr# addr lane st2 of
            (# _, x# #) -> int32ToInt# x#

{-# NOINLINE laneInt64X8 #-}
laneInt64X8 :: Int# -> Int# -> Int# -> Int#
laneInt64X8 n variant lane = case variant of
  0# -> let vec = broadcastInt64X8# s0 in roundtrip vec
  1# -> let b = broadcastInt64X8# s0 in let vec = insertInt64X8# b s1 3# in roundtrip vec
  2# -> let vec = packInt64X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastInt64X8# s0 in let p = packInt64X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleInt64X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = intToInt64# (n)
    s1 = intToInt64# ((n +# 1#))
    s2 = intToInt64# ((n +# 2#))
    s3 = intToInt64# ((n +# 3#))
    s4 = intToInt64# ((n +# 4#))
    s5 = intToInt64# ((n +# 5#))
    s6 = intToInt64# ((n +# 6#))
    s7 = intToInt64# ((n +# 7#))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeInt64X8OffAddr# addr 0# vec st1 of
          st2 -> case readInt64OffAddr# addr lane st2 of
            (# _, x# #) -> int64ToInt# x#

{-# NOINLINE laneWord8X16 #-}
laneWord8X16 :: Int# -> Int# -> Int# -> Int#
laneWord8X16 n variant lane = case variant of
  0# -> let vec = broadcastWord8X16# s0 in roundtrip vec
  1# -> let b = broadcastWord8X16# s0 in let vec = insertWord8X16# b s1 3# in roundtrip vec
  2# -> let vec = packWord8X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastWord8X16# s0 in let p = packWord8X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleWord8X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = wordToWord8# (int2Word# (n))
    s1 = wordToWord8# (int2Word# ((n +# 1#)))
    s2 = wordToWord8# (int2Word# ((n +# 2#)))
    s3 = wordToWord8# (int2Word# ((n +# 3#)))
    s4 = wordToWord8# (int2Word# ((n +# 4#)))
    s5 = wordToWord8# (int2Word# ((n +# 5#)))
    s6 = wordToWord8# (int2Word# ((n +# 6#)))
    s7 = wordToWord8# (int2Word# ((n +# 7#)))
    s8 = wordToWord8# (int2Word# ((n +# 8#)))
    s9 = wordToWord8# (int2Word# ((n +# 9#)))
    s10 = wordToWord8# (int2Word# ((n +# 10#)))
    s11 = wordToWord8# (int2Word# ((n +# 11#)))
    s12 = wordToWord8# (int2Word# ((n +# 12#)))
    s13 = wordToWord8# (int2Word# ((n +# 13#)))
    s14 = wordToWord8# (int2Word# ((n +# 14#)))
    s15 = wordToWord8# (int2Word# ((n +# 15#)))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord8X16OffAddr# addr 0# vec st1 of
          st2 -> case readWord8OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X8 #-}
laneWord16X8 :: Int# -> Int# -> Int# -> Int#
laneWord16X8 n variant lane = case variant of
  0# -> let vec = broadcastWord16X8# s0 in roundtrip vec
  1# -> let b = broadcastWord16X8# s0 in let vec = insertWord16X8# b s1 3# in roundtrip vec
  2# -> let vec = packWord16X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastWord16X8# s0 in let p = packWord16X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleWord16X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = wordToWord16# (int2Word# (n))
    s1 = wordToWord16# (int2Word# ((n +# 1#)))
    s2 = wordToWord16# (int2Word# ((n +# 2#)))
    s3 = wordToWord16# (int2Word# ((n +# 3#)))
    s4 = wordToWord16# (int2Word# ((n +# 4#)))
    s5 = wordToWord16# (int2Word# ((n +# 5#)))
    s6 = wordToWord16# (int2Word# ((n +# 6#)))
    s7 = wordToWord16# (int2Word# ((n +# 7#)))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord16X8OffAddr# addr 0# vec st1 of
          st2 -> case readWord16OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X4 #-}
laneWord32X4 :: Int# -> Int# -> Int# -> Int#
laneWord32X4 n variant lane = case variant of
  0# -> let vec = broadcastWord32X4# s0 in roundtrip vec
  1# -> let b = broadcastWord32X4# s0 in let vec = insertWord32X4# b s1 3# in roundtrip vec
  2# -> let vec = packWord32X4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastWord32X4# s0 in let p = packWord32X4# (# s0, s1, s2, s3 #) in let vec = shuffleWord32X4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = wordToWord32# (int2Word# (n))
    s1 = wordToWord32# (int2Word# ((n +# 1#)))
    s2 = wordToWord32# (int2Word# ((n +# 2#)))
    s3 = wordToWord32# (int2Word# ((n +# 3#)))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord32X4OffAddr# addr 0# vec st1 of
          st2 -> case readWord32OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X2 #-}
laneWord64X2 :: Int# -> Int# -> Int# -> Int#
laneWord64X2 n variant lane = case variant of
  0# -> let vec = broadcastWord64X2# s0 in roundtrip vec
  1# -> let b = broadcastWord64X2# s0 in let vec = insertWord64X2# b s1 1# in roundtrip vec
  2# -> let vec = packWord64X2# (# s0, s1 #) in roundtrip vec
  _ -> let b = broadcastWord64X2# s0 in let p = packWord64X2# (# s0, s1 #) in let vec = shuffleWord64X2# b p (# 1#, 3# #) in roundtrip vec
  where
    s0 = wordToWord64# (int2Word# (n))
    s1 = wordToWord64# (int2Word# ((n +# 1#)))
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord64X2OffAddr# addr 0# vec st1 of
          st2 -> case readWord64OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneWord8X32 #-}
laneWord8X32 :: Int# -> Int# -> Int# -> Int#
laneWord8X32 n variant lane = case variant of
  0# -> let vec = broadcastWord8X32# s0 in roundtrip vec
  1# -> let b = broadcastWord8X32# s0 in let vec = insertWord8X32# b s1 3# in roundtrip vec
  2# -> let vec = packWord8X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in roundtrip vec
  _ -> let b = broadcastWord8X32# s0 in let p = packWord8X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in let vec = shuffleWord8X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #) in roundtrip vec
  where
    s0 = wordToWord8# (int2Word# (n))
    s1 = wordToWord8# (int2Word# ((n +# 1#)))
    s2 = wordToWord8# (int2Word# ((n +# 2#)))
    s3 = wordToWord8# (int2Word# ((n +# 3#)))
    s4 = wordToWord8# (int2Word# ((n +# 4#)))
    s5 = wordToWord8# (int2Word# ((n +# 5#)))
    s6 = wordToWord8# (int2Word# ((n +# 6#)))
    s7 = wordToWord8# (int2Word# ((n +# 7#)))
    s8 = wordToWord8# (int2Word# ((n +# 8#)))
    s9 = wordToWord8# (int2Word# ((n +# 9#)))
    s10 = wordToWord8# (int2Word# ((n +# 10#)))
    s11 = wordToWord8# (int2Word# ((n +# 11#)))
    s12 = wordToWord8# (int2Word# ((n +# 12#)))
    s13 = wordToWord8# (int2Word# ((n +# 13#)))
    s14 = wordToWord8# (int2Word# ((n +# 14#)))
    s15 = wordToWord8# (int2Word# ((n +# 15#)))
    s16 = wordToWord8# (int2Word# ((n +# 16#)))
    s17 = wordToWord8# (int2Word# ((n +# 17#)))
    s18 = wordToWord8# (int2Word# ((n +# 18#)))
    s19 = wordToWord8# (int2Word# ((n +# 19#)))
    s20 = wordToWord8# (int2Word# ((n +# 20#)))
    s21 = wordToWord8# (int2Word# ((n +# 21#)))
    s22 = wordToWord8# (int2Word# ((n +# 22#)))
    s23 = wordToWord8# (int2Word# ((n +# 23#)))
    s24 = wordToWord8# (int2Word# ((n +# 24#)))
    s25 = wordToWord8# (int2Word# ((n +# 25#)))
    s26 = wordToWord8# (int2Word# ((n +# 26#)))
    s27 = wordToWord8# (int2Word# ((n +# 27#)))
    s28 = wordToWord8# (int2Word# ((n +# 28#)))
    s29 = wordToWord8# (int2Word# ((n +# 29#)))
    s30 = wordToWord8# (int2Word# ((n +# 30#)))
    s31 = wordToWord8# (int2Word# ((n +# 31#)))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord8X32OffAddr# addr 0# vec st1 of
          st2 -> case readWord8OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X16 #-}
laneWord16X16 :: Int# -> Int# -> Int# -> Int#
laneWord16X16 n variant lane = case variant of
  0# -> let vec = broadcastWord16X16# s0 in roundtrip vec
  1# -> let b = broadcastWord16X16# s0 in let vec = insertWord16X16# b s1 3# in roundtrip vec
  2# -> let vec = packWord16X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastWord16X16# s0 in let p = packWord16X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleWord16X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = wordToWord16# (int2Word# (n))
    s1 = wordToWord16# (int2Word# ((n +# 1#)))
    s2 = wordToWord16# (int2Word# ((n +# 2#)))
    s3 = wordToWord16# (int2Word# ((n +# 3#)))
    s4 = wordToWord16# (int2Word# ((n +# 4#)))
    s5 = wordToWord16# (int2Word# ((n +# 5#)))
    s6 = wordToWord16# (int2Word# ((n +# 6#)))
    s7 = wordToWord16# (int2Word# ((n +# 7#)))
    s8 = wordToWord16# (int2Word# ((n +# 8#)))
    s9 = wordToWord16# (int2Word# ((n +# 9#)))
    s10 = wordToWord16# (int2Word# ((n +# 10#)))
    s11 = wordToWord16# (int2Word# ((n +# 11#)))
    s12 = wordToWord16# (int2Word# ((n +# 12#)))
    s13 = wordToWord16# (int2Word# ((n +# 13#)))
    s14 = wordToWord16# (int2Word# ((n +# 14#)))
    s15 = wordToWord16# (int2Word# ((n +# 15#)))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord16X16OffAddr# addr 0# vec st1 of
          st2 -> case readWord16OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X8 #-}
laneWord32X8 :: Int# -> Int# -> Int# -> Int#
laneWord32X8 n variant lane = case variant of
  0# -> let vec = broadcastWord32X8# s0 in roundtrip vec
  1# -> let b = broadcastWord32X8# s0 in let vec = insertWord32X8# b s1 3# in roundtrip vec
  2# -> let vec = packWord32X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastWord32X8# s0 in let p = packWord32X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleWord32X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = wordToWord32# (int2Word# (n))
    s1 = wordToWord32# (int2Word# ((n +# 1#)))
    s2 = wordToWord32# (int2Word# ((n +# 2#)))
    s3 = wordToWord32# (int2Word# ((n +# 3#)))
    s4 = wordToWord32# (int2Word# ((n +# 4#)))
    s5 = wordToWord32# (int2Word# ((n +# 5#)))
    s6 = wordToWord32# (int2Word# ((n +# 6#)))
    s7 = wordToWord32# (int2Word# ((n +# 7#)))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord32X8OffAddr# addr 0# vec st1 of
          st2 -> case readWord32OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X4 #-}
laneWord64X4 :: Int# -> Int# -> Int# -> Int#
laneWord64X4 n variant lane = case variant of
  0# -> let vec = broadcastWord64X4# s0 in roundtrip vec
  1# -> let b = broadcastWord64X4# s0 in let vec = insertWord64X4# b s1 3# in roundtrip vec
  2# -> let vec = packWord64X4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastWord64X4# s0 in let p = packWord64X4# (# s0, s1, s2, s3 #) in let vec = shuffleWord64X4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = wordToWord64# (int2Word# (n))
    s1 = wordToWord64# (int2Word# ((n +# 1#)))
    s2 = wordToWord64# (int2Word# ((n +# 2#)))
    s3 = wordToWord64# (int2Word# ((n +# 3#)))
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord64X4OffAddr# addr 0# vec st1 of
          st2 -> case readWord64OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneWord8X64 #-}
laneWord8X64 :: Int# -> Int# -> Int# -> Int#
laneWord8X64 n variant lane = case variant of
  0# -> let vec = broadcastWord8X64# s0 in roundtrip vec
  1# -> let b = broadcastWord8X64# s0 in let vec = insertWord8X64# b s1 3# in roundtrip vec
  2# -> let vec = packWord8X64# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31, s32, s33, s34, s35, s36, s37, s38, s39, s40, s41, s42, s43, s44, s45, s46, s47, s48, s49, s50, s51, s52, s53, s54, s55, s56, s57, s58, s59, s60, s61, s62, s63 #) in roundtrip vec
  _ -> let b = broadcastWord8X64# s0 in let p = packWord8X64# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31, s32, s33, s34, s35, s36, s37, s38, s39, s40, s41, s42, s43, s44, s45, s46, s47, s48, s49, s50, s51, s52, s53, s54, s55, s56, s57, s58, s59, s60, s61, s62, s63 #) in let vec = shuffleWord8X64# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63#, 65#, 67#, 69#, 71#, 73#, 75#, 77#, 79#, 81#, 83#, 85#, 87#, 89#, 91#, 93#, 95#, 97#, 99#, 101#, 103#, 105#, 107#, 109#, 111#, 113#, 115#, 117#, 119#, 121#, 123#, 125#, 127# #) in roundtrip vec
  where
    s0 = wordToWord8# (int2Word# (n))
    s1 = wordToWord8# (int2Word# ((n +# 1#)))
    s2 = wordToWord8# (int2Word# ((n +# 2#)))
    s3 = wordToWord8# (int2Word# ((n +# 3#)))
    s4 = wordToWord8# (int2Word# ((n +# 4#)))
    s5 = wordToWord8# (int2Word# ((n +# 5#)))
    s6 = wordToWord8# (int2Word# ((n +# 6#)))
    s7 = wordToWord8# (int2Word# ((n +# 7#)))
    s8 = wordToWord8# (int2Word# ((n +# 8#)))
    s9 = wordToWord8# (int2Word# ((n +# 9#)))
    s10 = wordToWord8# (int2Word# ((n +# 10#)))
    s11 = wordToWord8# (int2Word# ((n +# 11#)))
    s12 = wordToWord8# (int2Word# ((n +# 12#)))
    s13 = wordToWord8# (int2Word# ((n +# 13#)))
    s14 = wordToWord8# (int2Word# ((n +# 14#)))
    s15 = wordToWord8# (int2Word# ((n +# 15#)))
    s16 = wordToWord8# (int2Word# ((n +# 16#)))
    s17 = wordToWord8# (int2Word# ((n +# 17#)))
    s18 = wordToWord8# (int2Word# ((n +# 18#)))
    s19 = wordToWord8# (int2Word# ((n +# 19#)))
    s20 = wordToWord8# (int2Word# ((n +# 20#)))
    s21 = wordToWord8# (int2Word# ((n +# 21#)))
    s22 = wordToWord8# (int2Word# ((n +# 22#)))
    s23 = wordToWord8# (int2Word# ((n +# 23#)))
    s24 = wordToWord8# (int2Word# ((n +# 24#)))
    s25 = wordToWord8# (int2Word# ((n +# 25#)))
    s26 = wordToWord8# (int2Word# ((n +# 26#)))
    s27 = wordToWord8# (int2Word# ((n +# 27#)))
    s28 = wordToWord8# (int2Word# ((n +# 28#)))
    s29 = wordToWord8# (int2Word# ((n +# 29#)))
    s30 = wordToWord8# (int2Word# ((n +# 30#)))
    s31 = wordToWord8# (int2Word# ((n +# 31#)))
    s32 = wordToWord8# (int2Word# ((n +# 32#)))
    s33 = wordToWord8# (int2Word# ((n +# 33#)))
    s34 = wordToWord8# (int2Word# ((n +# 34#)))
    s35 = wordToWord8# (int2Word# ((n +# 35#)))
    s36 = wordToWord8# (int2Word# ((n +# 36#)))
    s37 = wordToWord8# (int2Word# ((n +# 37#)))
    s38 = wordToWord8# (int2Word# ((n +# 38#)))
    s39 = wordToWord8# (int2Word# ((n +# 39#)))
    s40 = wordToWord8# (int2Word# ((n +# 40#)))
    s41 = wordToWord8# (int2Word# ((n +# 41#)))
    s42 = wordToWord8# (int2Word# ((n +# 42#)))
    s43 = wordToWord8# (int2Word# ((n +# 43#)))
    s44 = wordToWord8# (int2Word# ((n +# 44#)))
    s45 = wordToWord8# (int2Word# ((n +# 45#)))
    s46 = wordToWord8# (int2Word# ((n +# 46#)))
    s47 = wordToWord8# (int2Word# ((n +# 47#)))
    s48 = wordToWord8# (int2Word# ((n +# 48#)))
    s49 = wordToWord8# (int2Word# ((n +# 49#)))
    s50 = wordToWord8# (int2Word# ((n +# 50#)))
    s51 = wordToWord8# (int2Word# ((n +# 51#)))
    s52 = wordToWord8# (int2Word# ((n +# 52#)))
    s53 = wordToWord8# (int2Word# ((n +# 53#)))
    s54 = wordToWord8# (int2Word# ((n +# 54#)))
    s55 = wordToWord8# (int2Word# ((n +# 55#)))
    s56 = wordToWord8# (int2Word# ((n +# 56#)))
    s57 = wordToWord8# (int2Word# ((n +# 57#)))
    s58 = wordToWord8# (int2Word# ((n +# 58#)))
    s59 = wordToWord8# (int2Word# ((n +# 59#)))
    s60 = wordToWord8# (int2Word# ((n +# 60#)))
    s61 = wordToWord8# (int2Word# ((n +# 61#)))
    s62 = wordToWord8# (int2Word# ((n +# 62#)))
    s63 = wordToWord8# (int2Word# ((n +# 63#)))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord8X64OffAddr# addr 0# vec st1 of
          st2 -> case readWord8OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word8ToWord# x#)

{-# NOINLINE laneWord16X32 #-}
laneWord16X32 :: Int# -> Int# -> Int# -> Int#
laneWord16X32 n variant lane = case variant of
  0# -> let vec = broadcastWord16X32# s0 in roundtrip vec
  1# -> let b = broadcastWord16X32# s0 in let vec = insertWord16X32# b s1 3# in roundtrip vec
  2# -> let vec = packWord16X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in roundtrip vec
  _ -> let b = broadcastWord16X32# s0 in let p = packWord16X32# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15, s16, s17, s18, s19, s20, s21, s22, s23, s24, s25, s26, s27, s28, s29, s30, s31 #) in let vec = shuffleWord16X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #) in roundtrip vec
  where
    s0 = wordToWord16# (int2Word# (n))
    s1 = wordToWord16# (int2Word# ((n +# 1#)))
    s2 = wordToWord16# (int2Word# ((n +# 2#)))
    s3 = wordToWord16# (int2Word# ((n +# 3#)))
    s4 = wordToWord16# (int2Word# ((n +# 4#)))
    s5 = wordToWord16# (int2Word# ((n +# 5#)))
    s6 = wordToWord16# (int2Word# ((n +# 6#)))
    s7 = wordToWord16# (int2Word# ((n +# 7#)))
    s8 = wordToWord16# (int2Word# ((n +# 8#)))
    s9 = wordToWord16# (int2Word# ((n +# 9#)))
    s10 = wordToWord16# (int2Word# ((n +# 10#)))
    s11 = wordToWord16# (int2Word# ((n +# 11#)))
    s12 = wordToWord16# (int2Word# ((n +# 12#)))
    s13 = wordToWord16# (int2Word# ((n +# 13#)))
    s14 = wordToWord16# (int2Word# ((n +# 14#)))
    s15 = wordToWord16# (int2Word# ((n +# 15#)))
    s16 = wordToWord16# (int2Word# ((n +# 16#)))
    s17 = wordToWord16# (int2Word# ((n +# 17#)))
    s18 = wordToWord16# (int2Word# ((n +# 18#)))
    s19 = wordToWord16# (int2Word# ((n +# 19#)))
    s20 = wordToWord16# (int2Word# ((n +# 20#)))
    s21 = wordToWord16# (int2Word# ((n +# 21#)))
    s22 = wordToWord16# (int2Word# ((n +# 22#)))
    s23 = wordToWord16# (int2Word# ((n +# 23#)))
    s24 = wordToWord16# (int2Word# ((n +# 24#)))
    s25 = wordToWord16# (int2Word# ((n +# 25#)))
    s26 = wordToWord16# (int2Word# ((n +# 26#)))
    s27 = wordToWord16# (int2Word# ((n +# 27#)))
    s28 = wordToWord16# (int2Word# ((n +# 28#)))
    s29 = wordToWord16# (int2Word# ((n +# 29#)))
    s30 = wordToWord16# (int2Word# ((n +# 30#)))
    s31 = wordToWord16# (int2Word# ((n +# 31#)))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord16X32OffAddr# addr 0# vec st1 of
          st2 -> case readWord16OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word16ToWord# x#)

{-# NOINLINE laneWord32X16 #-}
laneWord32X16 :: Int# -> Int# -> Int# -> Int#
laneWord32X16 n variant lane = case variant of
  0# -> let vec = broadcastWord32X16# s0 in roundtrip vec
  1# -> let b = broadcastWord32X16# s0 in let vec = insertWord32X16# b s1 3# in roundtrip vec
  2# -> let vec = packWord32X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastWord32X16# s0 in let p = packWord32X16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleWord32X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = wordToWord32# (int2Word# (n))
    s1 = wordToWord32# (int2Word# ((n +# 1#)))
    s2 = wordToWord32# (int2Word# ((n +# 2#)))
    s3 = wordToWord32# (int2Word# ((n +# 3#)))
    s4 = wordToWord32# (int2Word# ((n +# 4#)))
    s5 = wordToWord32# (int2Word# ((n +# 5#)))
    s6 = wordToWord32# (int2Word# ((n +# 6#)))
    s7 = wordToWord32# (int2Word# ((n +# 7#)))
    s8 = wordToWord32# (int2Word# ((n +# 8#)))
    s9 = wordToWord32# (int2Word# ((n +# 9#)))
    s10 = wordToWord32# (int2Word# ((n +# 10#)))
    s11 = wordToWord32# (int2Word# ((n +# 11#)))
    s12 = wordToWord32# (int2Word# ((n +# 12#)))
    s13 = wordToWord32# (int2Word# ((n +# 13#)))
    s14 = wordToWord32# (int2Word# ((n +# 14#)))
    s15 = wordToWord32# (int2Word# ((n +# 15#)))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord32X16OffAddr# addr 0# vec st1 of
          st2 -> case readWord32OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# x#)

{-# NOINLINE laneWord64X8 #-}
laneWord64X8 :: Int# -> Int# -> Int# -> Int#
laneWord64X8 n variant lane = case variant of
  0# -> let vec = broadcastWord64X8# s0 in roundtrip vec
  1# -> let b = broadcastWord64X8# s0 in let vec = insertWord64X8# b s1 3# in roundtrip vec
  2# -> let vec = packWord64X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastWord64X8# s0 in let p = packWord64X8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleWord64X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = wordToWord64# (int2Word# (n))
    s1 = wordToWord64# (int2Word# ((n +# 1#)))
    s2 = wordToWord64# (int2Word# ((n +# 2#)))
    s3 = wordToWord64# (int2Word# ((n +# 3#)))
    s4 = wordToWord64# (int2Word# ((n +# 4#)))
    s5 = wordToWord64# (int2Word# ((n +# 5#)))
    s6 = wordToWord64# (int2Word# ((n +# 6#)))
    s7 = wordToWord64# (int2Word# ((n +# 7#)))
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeWord64X8OffAddr# addr 0# vec st1 of
          st2 -> case readWord64OffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# x#)

{-# NOINLINE laneFloatX4 #-}
laneFloatX4 :: Int# -> Int# -> Int# -> Int#
laneFloatX4 n variant lane = case variant of
  0# -> let vec = broadcastFloatX4# s0 in roundtrip vec
  1# -> let b = broadcastFloatX4# s0 in let vec = insertFloatX4# b s1 3# in roundtrip vec
  2# -> let vec = packFloatX4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastFloatX4# s0 in let p = packFloatX4# (# s0, s1, s2, s3 #) in let vec = shuffleFloatX4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = plusFloat# (int2Float# (n)) 0.5#
    s1 = plusFloat# (int2Float# ((n +# 1#))) 0.5#
    s2 = plusFloat# (int2Float# ((n +# 2#))) 0.5#
    s3 = plusFloat# (int2Float# ((n +# 3#))) 0.5#
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeFloatX4OffAddr# addr 0# vec st1 of
          st2 -> case readFloatOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX2 #-}
laneDoubleX2 :: Int# -> Int# -> Int# -> Int#
laneDoubleX2 n variant lane = case variant of
  0# -> let vec = broadcastDoubleX2# s0 in roundtrip vec
  1# -> let b = broadcastDoubleX2# s0 in let vec = insertDoubleX2# b s1 1# in roundtrip vec
  2# -> let vec = packDoubleX2# (# s0, s1 #) in roundtrip vec
  _ -> let b = broadcastDoubleX2# s0 in let p = packDoubleX2# (# s0, s1 #) in let vec = shuffleDoubleX2# b p (# 1#, 3# #) in roundtrip vec
  where
    s0 = (+##) (int2Double# (n)) 0.5##
    s1 = (+##) (int2Double# ((n +# 1#))) 0.5##
    roundtrip vec = case newPinnedByteArray# 16# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeDoubleX2OffAddr# addr 0# vec st1 of
          st2 -> case readDoubleOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE laneFloatX8 #-}
laneFloatX8 :: Int# -> Int# -> Int# -> Int#
laneFloatX8 n variant lane = case variant of
  0# -> let vec = broadcastFloatX8# s0 in roundtrip vec
  1# -> let b = broadcastFloatX8# s0 in let vec = insertFloatX8# b s1 3# in roundtrip vec
  2# -> let vec = packFloatX8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastFloatX8# s0 in let p = packFloatX8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleFloatX8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = plusFloat# (int2Float# (n)) 0.5#
    s1 = plusFloat# (int2Float# ((n +# 1#))) 0.5#
    s2 = plusFloat# (int2Float# ((n +# 2#))) 0.5#
    s3 = plusFloat# (int2Float# ((n +# 3#))) 0.5#
    s4 = plusFloat# (int2Float# ((n +# 4#))) 0.5#
    s5 = plusFloat# (int2Float# ((n +# 5#))) 0.5#
    s6 = plusFloat# (int2Float# ((n +# 6#))) 0.5#
    s7 = plusFloat# (int2Float# ((n +# 7#))) 0.5#
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeFloatX8OffAddr# addr 0# vec st1 of
          st2 -> case readFloatOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX4 #-}
laneDoubleX4 :: Int# -> Int# -> Int# -> Int#
laneDoubleX4 n variant lane = case variant of
  0# -> let vec = broadcastDoubleX4# s0 in roundtrip vec
  1# -> let b = broadcastDoubleX4# s0 in let vec = insertDoubleX4# b s1 3# in roundtrip vec
  2# -> let vec = packDoubleX4# (# s0, s1, s2, s3 #) in roundtrip vec
  _ -> let b = broadcastDoubleX4# s0 in let p = packDoubleX4# (# s0, s1, s2, s3 #) in let vec = shuffleDoubleX4# b p (# 1#, 3#, 5#, 7# #) in roundtrip vec
  where
    s0 = (+##) (int2Double# (n)) 0.5##
    s1 = (+##) (int2Double# ((n +# 1#))) 0.5##
    s2 = (+##) (int2Double# ((n +# 2#))) 0.5##
    s3 = (+##) (int2Double# ((n +# 3#))) 0.5##
    roundtrip vec = case newPinnedByteArray# 32# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeDoubleX4OffAddr# addr 0# vec st1 of
          st2 -> case readDoubleOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE laneFloatX16 #-}
laneFloatX16 :: Int# -> Int# -> Int# -> Int#
laneFloatX16 n variant lane = case variant of
  0# -> let vec = broadcastFloatX16# s0 in roundtrip vec
  1# -> let b = broadcastFloatX16# s0 in let vec = insertFloatX16# b s1 3# in roundtrip vec
  2# -> let vec = packFloatX16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in roundtrip vec
  _ -> let b = broadcastFloatX16# s0 in let p = packFloatX16# (# s0, s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, s11, s12, s13, s14, s15 #) in let vec = shuffleFloatX16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #) in roundtrip vec
  where
    s0 = plusFloat# (int2Float# (n)) 0.5#
    s1 = plusFloat# (int2Float# ((n +# 1#))) 0.5#
    s2 = plusFloat# (int2Float# ((n +# 2#))) 0.5#
    s3 = plusFloat# (int2Float# ((n +# 3#))) 0.5#
    s4 = plusFloat# (int2Float# ((n +# 4#))) 0.5#
    s5 = plusFloat# (int2Float# ((n +# 5#))) 0.5#
    s6 = plusFloat# (int2Float# ((n +# 6#))) 0.5#
    s7 = plusFloat# (int2Float# ((n +# 7#))) 0.5#
    s8 = plusFloat# (int2Float# ((n +# 8#))) 0.5#
    s9 = plusFloat# (int2Float# ((n +# 9#))) 0.5#
    s10 = plusFloat# (int2Float# ((n +# 10#))) 0.5#
    s11 = plusFloat# (int2Float# ((n +# 11#))) 0.5#
    s12 = plusFloat# (int2Float# ((n +# 12#))) 0.5#
    s13 = plusFloat# (int2Float# ((n +# 13#))) 0.5#
    s14 = plusFloat# (int2Float# ((n +# 14#))) 0.5#
    s15 = plusFloat# (int2Float# ((n +# 15#))) 0.5#
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeFloatX16OffAddr# addr 0# vec st1 of
          st2 -> case readFloatOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word32ToWord# (castFloatToWord32# x#))

{-# NOINLINE laneDoubleX8 #-}
laneDoubleX8 :: Int# -> Int# -> Int# -> Int#
laneDoubleX8 n variant lane = case variant of
  0# -> let vec = broadcastDoubleX8# s0 in roundtrip vec
  1# -> let b = broadcastDoubleX8# s0 in let vec = insertDoubleX8# b s1 3# in roundtrip vec
  2# -> let vec = packDoubleX8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in roundtrip vec
  _ -> let b = broadcastDoubleX8# s0 in let p = packDoubleX8# (# s0, s1, s2, s3, s4, s5, s6, s7 #) in let vec = shuffleDoubleX8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #) in roundtrip vec
  where
    s0 = (+##) (int2Double# (n)) 0.5##
    s1 = (+##) (int2Double# ((n +# 1#))) 0.5##
    s2 = (+##) (int2Double# ((n +# 2#))) 0.5##
    s3 = (+##) (int2Double# ((n +# 3#))) 0.5##
    s4 = (+##) (int2Double# ((n +# 4#))) 0.5##
    s5 = (+##) (int2Double# ((n +# 5#))) 0.5##
    s6 = (+##) (int2Double# ((n +# 6#))) 0.5##
    s7 = (+##) (int2Double# ((n +# 7#))) 0.5##
    roundtrip vec = case newPinnedByteArray# 64# realWorld# of
      (# st1, arr #) -> case mutableByteArrayContents# arr of
        addr -> case writeDoubleX8OffAddr# addr 0# vec st1 of
          st2 -> case readDoubleOffAddr# addr lane st2 of
            (# _, x# #) -> word2Int# (word64ToWord# (castDoubleToWord64# x#))

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry sel = case (sel <# 0#) of
  1# -> -1#
  _ -> case (sel <# 64#) of
    1# -> laneInt8X16 n ((sel -# 0#) `quotInt#` 16#) ((sel -# 0#) `remInt#` 16#)
    _ -> case (sel <# 96#) of
      1# -> laneInt16X8 n ((sel -# 64#) `quotInt#` 8#) ((sel -# 64#) `remInt#` 8#)
      _ -> case (sel <# 112#) of
        1# -> laneInt32X4 n ((sel -# 96#) `quotInt#` 4#) ((sel -# 96#) `remInt#` 4#)
        _ -> case (sel <# 120#) of
          1# -> laneInt64X2 n ((sel -# 112#) `quotInt#` 2#) ((sel -# 112#) `remInt#` 2#)
          _ -> case (sel <# 248#) of
            1# -> laneInt8X32 n ((sel -# 120#) `quotInt#` 32#) ((sel -# 120#) `remInt#` 32#)
            _ -> case (sel <# 312#) of
              1# -> laneInt16X16 n ((sel -# 248#) `quotInt#` 16#) ((sel -# 248#) `remInt#` 16#)
              _ -> case (sel <# 344#) of
                1# -> laneInt32X8 n ((sel -# 312#) `quotInt#` 8#) ((sel -# 312#) `remInt#` 8#)
                _ -> case (sel <# 360#) of
                  1# -> laneInt64X4 n ((sel -# 344#) `quotInt#` 4#) ((sel -# 344#) `remInt#` 4#)
                  _ -> case (sel <# 616#) of
                    1# -> laneInt8X64 n ((sel -# 360#) `quotInt#` 64#) ((sel -# 360#) `remInt#` 64#)
                    _ -> case (sel <# 744#) of
                      1# -> laneInt16X32 n ((sel -# 616#) `quotInt#` 32#) ((sel -# 616#) `remInt#` 32#)
                      _ -> case (sel <# 808#) of
                        1# -> laneInt32X16 n ((sel -# 744#) `quotInt#` 16#) ((sel -# 744#) `remInt#` 16#)
                        _ -> case (sel <# 840#) of
                          1# -> laneInt64X8 n ((sel -# 808#) `quotInt#` 8#) ((sel -# 808#) `remInt#` 8#)
                          _ -> case (sel <# 904#) of
                            1# -> laneWord8X16 n ((sel -# 840#) `quotInt#` 16#) ((sel -# 840#) `remInt#` 16#)
                            _ -> case (sel <# 936#) of
                              1# -> laneWord16X8 n ((sel -# 904#) `quotInt#` 8#) ((sel -# 904#) `remInt#` 8#)
                              _ -> case (sel <# 952#) of
                                1# -> laneWord32X4 n ((sel -# 936#) `quotInt#` 4#) ((sel -# 936#) `remInt#` 4#)
                                _ -> case (sel <# 960#) of
                                  1# -> laneWord64X2 n ((sel -# 952#) `quotInt#` 2#) ((sel -# 952#) `remInt#` 2#)
                                  _ -> case (sel <# 1088#) of
                                    1# -> laneWord8X32 n ((sel -# 960#) `quotInt#` 32#) ((sel -# 960#) `remInt#` 32#)
                                    _ -> case (sel <# 1152#) of
                                      1# -> laneWord16X16 n ((sel -# 1088#) `quotInt#` 16#) ((sel -# 1088#) `remInt#` 16#)
                                      _ -> case (sel <# 1184#) of
                                        1# -> laneWord32X8 n ((sel -# 1152#) `quotInt#` 8#) ((sel -# 1152#) `remInt#` 8#)
                                        _ -> case (sel <# 1200#) of
                                          1# -> laneWord64X4 n ((sel -# 1184#) `quotInt#` 4#) ((sel -# 1184#) `remInt#` 4#)
                                          _ -> case (sel <# 1456#) of
                                            1# -> laneWord8X64 n ((sel -# 1200#) `quotInt#` 64#) ((sel -# 1200#) `remInt#` 64#)
                                            _ -> case (sel <# 1584#) of
                                              1# -> laneWord16X32 n ((sel -# 1456#) `quotInt#` 32#) ((sel -# 1456#) `remInt#` 32#)
                                              _ -> case (sel <# 1648#) of
                                                1# -> laneWord32X16 n ((sel -# 1584#) `quotInt#` 16#) ((sel -# 1584#) `remInt#` 16#)
                                                _ -> case (sel <# 1680#) of
                                                  1# -> laneWord64X8 n ((sel -# 1648#) `quotInt#` 8#) ((sel -# 1648#) `remInt#` 8#)
                                                  _ -> case (sel <# 1696#) of
                                                    1# -> laneFloatX4 n ((sel -# 1680#) `quotInt#` 4#) ((sel -# 1680#) `remInt#` 4#)
                                                    _ -> case (sel <# 1704#) of
                                                      1# -> laneDoubleX2 n ((sel -# 1696#) `quotInt#` 2#) ((sel -# 1696#) `remInt#` 2#)
                                                      _ -> case (sel <# 1736#) of
                                                        1# -> laneFloatX8 n ((sel -# 1704#) `quotInt#` 8#) ((sel -# 1704#) `remInt#` 8#)
                                                        _ -> case (sel <# 1752#) of
                                                          1# -> laneDoubleX4 n ((sel -# 1736#) `quotInt#` 4#) ((sel -# 1736#) `remInt#` 4#)
                                                          _ -> case (sel <# 1816#) of
                                                            1# -> laneFloatX16 n ((sel -# 1752#) `quotInt#` 16#) ((sel -# 1752#) `remInt#` 16#)
                                                            _ -> case (sel <# 1848#) of
                                                              1# -> laneDoubleX8 n ((sel -# 1816#) `quotInt#` 8#) ((sel -# 1816#) `remInt#` 8#)
                                                              _ -> -1#
  where n = sel `quotInt#` 1848#




