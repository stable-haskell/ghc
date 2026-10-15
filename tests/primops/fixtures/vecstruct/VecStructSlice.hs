-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Real-primop observers for the SIMD struct slice (Goal 0024 SIMD-S1).
--
-- One chained observer per vector type (30 total, 150 primop sites):
-- broadcast, insert (literal index), pack, unpack, shuffle (literal
-- mask), folded to an 'Int#' checksum. Mirrors 'VecStructModel'
-- observer-for-observer. Indices are compile-time literals (native GHC
-- and the coordinator admission require them). Uses the entry argument
-- so STG cannot fold the chains to literals.
module VecStructSlice
  ( entry
  , obsInt8X16
  , obsInt16X8
  , obsInt32X4
  , obsInt64X2
  , obsInt8X32
  , obsInt16X16
  , obsInt32X8
  , obsInt64X4
  , obsInt8X64
  , obsInt16X32
  , obsInt32X16
  , obsInt64X8
  , obsWord8X16
  , obsWord16X8
  , obsWord32X4
  , obsWord64X2
  , obsWord8X32
  , obsWord16X16
  , obsWord32X8
  , obsWord64X4
  , obsWord8X64
  , obsWord16X32
  , obsWord32X16
  , obsWord64X8
  , obsFloatX4
  , obsDoubleX2
  , obsFloatX8
  , obsDoubleX4
  , obsFloatX16
  , obsDoubleX8
  ) where

import GHC.Exts
import GHC.Prim

{-# NOINLINE obsInt8X16 #-}
obsInt8X16 :: Int# -> Int#
obsInt8X16 n =
  let b = broadcastInt8X16# (intToInt8# (n))
      c = insertInt8X16# b (intToInt8# ((n +# 1#))) 3#
      p = packInt8X16# (# intToInt8# (n), intToInt8# ((n +# 1#)), intToInt8# ((n +# 2#)), intToInt8# ((n +# 3#)), intToInt8# ((n +# 4#)), intToInt8# ((n +# 5#)), intToInt8# ((n +# 6#)), intToInt8# ((n +# 7#)), intToInt8# ((n +# 8#)), intToInt8# ((n +# 9#)), intToInt8# ((n +# 10#)), intToInt8# ((n +# 11#)), intToInt8# ((n +# 12#)), intToInt8# ((n +# 13#)), intToInt8# ((n +# 14#)), intToInt8# ((n +# 15#)) #)
      h = shuffleInt8X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackInt8X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackInt8X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackInt8X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackInt8X16# h
      sb = (int8ToInt# b0) +# (int8ToInt# b1) +# (int8ToInt# b2) +# (int8ToInt# b3) +# (int8ToInt# b4) +# (int8ToInt# b5) +# (int8ToInt# b6) +# (int8ToInt# b7) +# (int8ToInt# b8) +# (int8ToInt# b9) +# (int8ToInt# b10) +# (int8ToInt# b11) +# (int8ToInt# b12) +# (int8ToInt# b13) +# (int8ToInt# b14) +# (int8ToInt# b15)
      si = (int8ToInt# c0) +# (int8ToInt# c1) +# (int8ToInt# c2) +# (int8ToInt# c3) +# (int8ToInt# c4) +# (int8ToInt# c5) +# (int8ToInt# c6) +# (int8ToInt# c7) +# (int8ToInt# c8) +# (int8ToInt# c9) +# (int8ToInt# c10) +# (int8ToInt# c11) +# (int8ToInt# c12) +# (int8ToInt# c13) +# (int8ToInt# c14) +# (int8ToInt# c15)
      sp = (int8ToInt# p0) +# (int8ToInt# p1) +# (int8ToInt# p2) +# (int8ToInt# p3) +# (int8ToInt# p4) +# (int8ToInt# p5) +# (int8ToInt# p6) +# (int8ToInt# p7) +# (int8ToInt# p8) +# (int8ToInt# p9) +# (int8ToInt# p10) +# (int8ToInt# p11) +# (int8ToInt# p12) +# (int8ToInt# p13) +# (int8ToInt# p14) +# (int8ToInt# p15)
      sh = (int8ToInt# h0) +# (int8ToInt# h1) +# (int8ToInt# h2) +# (int8ToInt# h3) +# (int8ToInt# h4) +# (int8ToInt# h5) +# (int8ToInt# h6) +# (int8ToInt# h7) +# (int8ToInt# h8) +# (int8ToInt# h9) +# (int8ToInt# h10) +# (int8ToInt# h11) +# (int8ToInt# h12) +# (int8ToInt# h13) +# (int8ToInt# h14) +# (int8ToInt# h15)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt16X8 #-}
obsInt16X8 :: Int# -> Int#
obsInt16X8 n =
  let b = broadcastInt16X8# (intToInt16# (n))
      c = insertInt16X8# b (intToInt16# ((n +# 1#))) 3#
      p = packInt16X8# (# intToInt16# (n), intToInt16# ((n +# 1#)), intToInt16# ((n +# 2#)), intToInt16# ((n +# 3#)), intToInt16# ((n +# 4#)), intToInt16# ((n +# 5#)), intToInt16# ((n +# 6#)), intToInt16# ((n +# 7#)) #)
      h = shuffleInt16X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackInt16X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackInt16X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackInt16X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackInt16X8# h
      sb = (int16ToInt# b0) +# (int16ToInt# b1) +# (int16ToInt# b2) +# (int16ToInt# b3) +# (int16ToInt# b4) +# (int16ToInt# b5) +# (int16ToInt# b6) +# (int16ToInt# b7)
      si = (int16ToInt# c0) +# (int16ToInt# c1) +# (int16ToInt# c2) +# (int16ToInt# c3) +# (int16ToInt# c4) +# (int16ToInt# c5) +# (int16ToInt# c6) +# (int16ToInt# c7)
      sp = (int16ToInt# p0) +# (int16ToInt# p1) +# (int16ToInt# p2) +# (int16ToInt# p3) +# (int16ToInt# p4) +# (int16ToInt# p5) +# (int16ToInt# p6) +# (int16ToInt# p7)
      sh = (int16ToInt# h0) +# (int16ToInt# h1) +# (int16ToInt# h2) +# (int16ToInt# h3) +# (int16ToInt# h4) +# (int16ToInt# h5) +# (int16ToInt# h6) +# (int16ToInt# h7)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt32X4 #-}
obsInt32X4 :: Int# -> Int#
obsInt32X4 n =
  let b = broadcastInt32X4# (intToInt32# (n))
      c = insertInt32X4# b (intToInt32# ((n +# 1#))) 3#
      p = packInt32X4# (# intToInt32# (n), intToInt32# ((n +# 1#)), intToInt32# ((n +# 2#)), intToInt32# ((n +# 3#)) #)
      h = shuffleInt32X4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackInt32X4# b
      (# c0, c1, c2, c3 #) = unpackInt32X4# c
      (# p0, p1, p2, p3 #) = unpackInt32X4# p
      (# h0, h1, h2, h3 #) = unpackInt32X4# h
      sb = (int32ToInt# b0) +# (int32ToInt# b1) +# (int32ToInt# b2) +# (int32ToInt# b3)
      si = (int32ToInt# c0) +# (int32ToInt# c1) +# (int32ToInt# c2) +# (int32ToInt# c3)
      sp = (int32ToInt# p0) +# (int32ToInt# p1) +# (int32ToInt# p2) +# (int32ToInt# p3)
      sh = (int32ToInt# h0) +# (int32ToInt# h1) +# (int32ToInt# h2) +# (int32ToInt# h3)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt64X2 #-}
obsInt64X2 :: Int# -> Int#
obsInt64X2 n =
  let b = broadcastInt64X2# (intToInt64# (n))
      c = insertInt64X2# b (intToInt64# ((n +# 1#))) 1#
      p = packInt64X2# (# intToInt64# (n), intToInt64# ((n +# 1#)) #)
      h = shuffleInt64X2# b p (# 1#, 3# #)
      (# b0, b1 #) = unpackInt64X2# b
      (# c0, c1 #) = unpackInt64X2# c
      (# p0, p1 #) = unpackInt64X2# p
      (# h0, h1 #) = unpackInt64X2# h
      sb = (int64ToInt# b0) +# (int64ToInt# b1)
      si = (int64ToInt# c0) +# (int64ToInt# c1)
      sp = (int64ToInt# p0) +# (int64ToInt# p1)
      sh = (int64ToInt# h0) +# (int64ToInt# h1)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt8X32 #-}
obsInt8X32 :: Int# -> Int#
obsInt8X32 n =
  let b = broadcastInt8X32# (intToInt8# (n))
      c = insertInt8X32# b (intToInt8# ((n +# 1#))) 3#
      p = packInt8X32# (# intToInt8# (n), intToInt8# ((n +# 1#)), intToInt8# ((n +# 2#)), intToInt8# ((n +# 3#)), intToInt8# ((n +# 4#)), intToInt8# ((n +# 5#)), intToInt8# ((n +# 6#)), intToInt8# ((n +# 7#)), intToInt8# ((n +# 8#)), intToInt8# ((n +# 9#)), intToInt8# ((n +# 10#)), intToInt8# ((n +# 11#)), intToInt8# ((n +# 12#)), intToInt8# ((n +# 13#)), intToInt8# ((n +# 14#)), intToInt8# ((n +# 15#)), intToInt8# ((n +# 16#)), intToInt8# ((n +# 17#)), intToInt8# ((n +# 18#)), intToInt8# ((n +# 19#)), intToInt8# ((n +# 20#)), intToInt8# ((n +# 21#)), intToInt8# ((n +# 22#)), intToInt8# ((n +# 23#)), intToInt8# ((n +# 24#)), intToInt8# ((n +# 25#)), intToInt8# ((n +# 26#)), intToInt8# ((n +# 27#)), intToInt8# ((n +# 28#)), intToInt8# ((n +# 29#)), intToInt8# ((n +# 30#)), intToInt8# ((n +# 31#)) #)
      h = shuffleInt8X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31 #) = unpackInt8X32# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31 #) = unpackInt8X32# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31 #) = unpackInt8X32# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31 #) = unpackInt8X32# h
      sb = (int8ToInt# b0) +# (int8ToInt# b1) +# (int8ToInt# b2) +# (int8ToInt# b3) +# (int8ToInt# b4) +# (int8ToInt# b5) +# (int8ToInt# b6) +# (int8ToInt# b7) +# (int8ToInt# b8) +# (int8ToInt# b9) +# (int8ToInt# b10) +# (int8ToInt# b11) +# (int8ToInt# b12) +# (int8ToInt# b13) +# (int8ToInt# b14) +# (int8ToInt# b15) +# (int8ToInt# b16) +# (int8ToInt# b17) +# (int8ToInt# b18) +# (int8ToInt# b19) +# (int8ToInt# b20) +# (int8ToInt# b21) +# (int8ToInt# b22) +# (int8ToInt# b23) +# (int8ToInt# b24) +# (int8ToInt# b25) +# (int8ToInt# b26) +# (int8ToInt# b27) +# (int8ToInt# b28) +# (int8ToInt# b29) +# (int8ToInt# b30) +# (int8ToInt# b31)
      si = (int8ToInt# c0) +# (int8ToInt# c1) +# (int8ToInt# c2) +# (int8ToInt# c3) +# (int8ToInt# c4) +# (int8ToInt# c5) +# (int8ToInt# c6) +# (int8ToInt# c7) +# (int8ToInt# c8) +# (int8ToInt# c9) +# (int8ToInt# c10) +# (int8ToInt# c11) +# (int8ToInt# c12) +# (int8ToInt# c13) +# (int8ToInt# c14) +# (int8ToInt# c15) +# (int8ToInt# c16) +# (int8ToInt# c17) +# (int8ToInt# c18) +# (int8ToInt# c19) +# (int8ToInt# c20) +# (int8ToInt# c21) +# (int8ToInt# c22) +# (int8ToInt# c23) +# (int8ToInt# c24) +# (int8ToInt# c25) +# (int8ToInt# c26) +# (int8ToInt# c27) +# (int8ToInt# c28) +# (int8ToInt# c29) +# (int8ToInt# c30) +# (int8ToInt# c31)
      sp = (int8ToInt# p0) +# (int8ToInt# p1) +# (int8ToInt# p2) +# (int8ToInt# p3) +# (int8ToInt# p4) +# (int8ToInt# p5) +# (int8ToInt# p6) +# (int8ToInt# p7) +# (int8ToInt# p8) +# (int8ToInt# p9) +# (int8ToInt# p10) +# (int8ToInt# p11) +# (int8ToInt# p12) +# (int8ToInt# p13) +# (int8ToInt# p14) +# (int8ToInt# p15) +# (int8ToInt# p16) +# (int8ToInt# p17) +# (int8ToInt# p18) +# (int8ToInt# p19) +# (int8ToInt# p20) +# (int8ToInt# p21) +# (int8ToInt# p22) +# (int8ToInt# p23) +# (int8ToInt# p24) +# (int8ToInt# p25) +# (int8ToInt# p26) +# (int8ToInt# p27) +# (int8ToInt# p28) +# (int8ToInt# p29) +# (int8ToInt# p30) +# (int8ToInt# p31)
      sh = (int8ToInt# h0) +# (int8ToInt# h1) +# (int8ToInt# h2) +# (int8ToInt# h3) +# (int8ToInt# h4) +# (int8ToInt# h5) +# (int8ToInt# h6) +# (int8ToInt# h7) +# (int8ToInt# h8) +# (int8ToInt# h9) +# (int8ToInt# h10) +# (int8ToInt# h11) +# (int8ToInt# h12) +# (int8ToInt# h13) +# (int8ToInt# h14) +# (int8ToInt# h15) +# (int8ToInt# h16) +# (int8ToInt# h17) +# (int8ToInt# h18) +# (int8ToInt# h19) +# (int8ToInt# h20) +# (int8ToInt# h21) +# (int8ToInt# h22) +# (int8ToInt# h23) +# (int8ToInt# h24) +# (int8ToInt# h25) +# (int8ToInt# h26) +# (int8ToInt# h27) +# (int8ToInt# h28) +# (int8ToInt# h29) +# (int8ToInt# h30) +# (int8ToInt# h31)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt16X16 #-}
obsInt16X16 :: Int# -> Int#
obsInt16X16 n =
  let b = broadcastInt16X16# (intToInt16# (n))
      c = insertInt16X16# b (intToInt16# ((n +# 1#))) 3#
      p = packInt16X16# (# intToInt16# (n), intToInt16# ((n +# 1#)), intToInt16# ((n +# 2#)), intToInt16# ((n +# 3#)), intToInt16# ((n +# 4#)), intToInt16# ((n +# 5#)), intToInt16# ((n +# 6#)), intToInt16# ((n +# 7#)), intToInt16# ((n +# 8#)), intToInt16# ((n +# 9#)), intToInt16# ((n +# 10#)), intToInt16# ((n +# 11#)), intToInt16# ((n +# 12#)), intToInt16# ((n +# 13#)), intToInt16# ((n +# 14#)), intToInt16# ((n +# 15#)) #)
      h = shuffleInt16X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackInt16X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackInt16X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackInt16X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackInt16X16# h
      sb = (int16ToInt# b0) +# (int16ToInt# b1) +# (int16ToInt# b2) +# (int16ToInt# b3) +# (int16ToInt# b4) +# (int16ToInt# b5) +# (int16ToInt# b6) +# (int16ToInt# b7) +# (int16ToInt# b8) +# (int16ToInt# b9) +# (int16ToInt# b10) +# (int16ToInt# b11) +# (int16ToInt# b12) +# (int16ToInt# b13) +# (int16ToInt# b14) +# (int16ToInt# b15)
      si = (int16ToInt# c0) +# (int16ToInt# c1) +# (int16ToInt# c2) +# (int16ToInt# c3) +# (int16ToInt# c4) +# (int16ToInt# c5) +# (int16ToInt# c6) +# (int16ToInt# c7) +# (int16ToInt# c8) +# (int16ToInt# c9) +# (int16ToInt# c10) +# (int16ToInt# c11) +# (int16ToInt# c12) +# (int16ToInt# c13) +# (int16ToInt# c14) +# (int16ToInt# c15)
      sp = (int16ToInt# p0) +# (int16ToInt# p1) +# (int16ToInt# p2) +# (int16ToInt# p3) +# (int16ToInt# p4) +# (int16ToInt# p5) +# (int16ToInt# p6) +# (int16ToInt# p7) +# (int16ToInt# p8) +# (int16ToInt# p9) +# (int16ToInt# p10) +# (int16ToInt# p11) +# (int16ToInt# p12) +# (int16ToInt# p13) +# (int16ToInt# p14) +# (int16ToInt# p15)
      sh = (int16ToInt# h0) +# (int16ToInt# h1) +# (int16ToInt# h2) +# (int16ToInt# h3) +# (int16ToInt# h4) +# (int16ToInt# h5) +# (int16ToInt# h6) +# (int16ToInt# h7) +# (int16ToInt# h8) +# (int16ToInt# h9) +# (int16ToInt# h10) +# (int16ToInt# h11) +# (int16ToInt# h12) +# (int16ToInt# h13) +# (int16ToInt# h14) +# (int16ToInt# h15)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt32X8 #-}
obsInt32X8 :: Int# -> Int#
obsInt32X8 n =
  let b = broadcastInt32X8# (intToInt32# (n))
      c = insertInt32X8# b (intToInt32# ((n +# 1#))) 3#
      p = packInt32X8# (# intToInt32# (n), intToInt32# ((n +# 1#)), intToInt32# ((n +# 2#)), intToInt32# ((n +# 3#)), intToInt32# ((n +# 4#)), intToInt32# ((n +# 5#)), intToInt32# ((n +# 6#)), intToInt32# ((n +# 7#)) #)
      h = shuffleInt32X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackInt32X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackInt32X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackInt32X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackInt32X8# h
      sb = (int32ToInt# b0) +# (int32ToInt# b1) +# (int32ToInt# b2) +# (int32ToInt# b3) +# (int32ToInt# b4) +# (int32ToInt# b5) +# (int32ToInt# b6) +# (int32ToInt# b7)
      si = (int32ToInt# c0) +# (int32ToInt# c1) +# (int32ToInt# c2) +# (int32ToInt# c3) +# (int32ToInt# c4) +# (int32ToInt# c5) +# (int32ToInt# c6) +# (int32ToInt# c7)
      sp = (int32ToInt# p0) +# (int32ToInt# p1) +# (int32ToInt# p2) +# (int32ToInt# p3) +# (int32ToInt# p4) +# (int32ToInt# p5) +# (int32ToInt# p6) +# (int32ToInt# p7)
      sh = (int32ToInt# h0) +# (int32ToInt# h1) +# (int32ToInt# h2) +# (int32ToInt# h3) +# (int32ToInt# h4) +# (int32ToInt# h5) +# (int32ToInt# h6) +# (int32ToInt# h7)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt64X4 #-}
obsInt64X4 :: Int# -> Int#
obsInt64X4 n =
  let b = broadcastInt64X4# (intToInt64# (n))
      c = insertInt64X4# b (intToInt64# ((n +# 1#))) 3#
      p = packInt64X4# (# intToInt64# (n), intToInt64# ((n +# 1#)), intToInt64# ((n +# 2#)), intToInt64# ((n +# 3#)) #)
      h = shuffleInt64X4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackInt64X4# b
      (# c0, c1, c2, c3 #) = unpackInt64X4# c
      (# p0, p1, p2, p3 #) = unpackInt64X4# p
      (# h0, h1, h2, h3 #) = unpackInt64X4# h
      sb = (int64ToInt# b0) +# (int64ToInt# b1) +# (int64ToInt# b2) +# (int64ToInt# b3)
      si = (int64ToInt# c0) +# (int64ToInt# c1) +# (int64ToInt# c2) +# (int64ToInt# c3)
      sp = (int64ToInt# p0) +# (int64ToInt# p1) +# (int64ToInt# p2) +# (int64ToInt# p3)
      sh = (int64ToInt# h0) +# (int64ToInt# h1) +# (int64ToInt# h2) +# (int64ToInt# h3)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt8X64 #-}
obsInt8X64 :: Int# -> Int#
obsInt8X64 n =
  let b = broadcastInt8X64# (intToInt8# (n))
      c = insertInt8X64# b (intToInt8# ((n +# 1#))) 3#
      p = packInt8X64# (# intToInt8# (n), intToInt8# ((n +# 1#)), intToInt8# ((n +# 2#)), intToInt8# ((n +# 3#)), intToInt8# ((n +# 4#)), intToInt8# ((n +# 5#)), intToInt8# ((n +# 6#)), intToInt8# ((n +# 7#)), intToInt8# ((n +# 8#)), intToInt8# ((n +# 9#)), intToInt8# ((n +# 10#)), intToInt8# ((n +# 11#)), intToInt8# ((n +# 12#)), intToInt8# ((n +# 13#)), intToInt8# ((n +# 14#)), intToInt8# ((n +# 15#)), intToInt8# ((n +# 16#)), intToInt8# ((n +# 17#)), intToInt8# ((n +# 18#)), intToInt8# ((n +# 19#)), intToInt8# ((n +# 20#)), intToInt8# ((n +# 21#)), intToInt8# ((n +# 22#)), intToInt8# ((n +# 23#)), intToInt8# ((n +# 24#)), intToInt8# ((n +# 25#)), intToInt8# ((n +# 26#)), intToInt8# ((n +# 27#)), intToInt8# ((n +# 28#)), intToInt8# ((n +# 29#)), intToInt8# ((n +# 30#)), intToInt8# ((n +# 31#)), intToInt8# ((n +# 32#)), intToInt8# ((n +# 33#)), intToInt8# ((n +# 34#)), intToInt8# ((n +# 35#)), intToInt8# ((n +# 36#)), intToInt8# ((n +# 37#)), intToInt8# ((n +# 38#)), intToInt8# ((n +# 39#)), intToInt8# ((n +# 40#)), intToInt8# ((n +# 41#)), intToInt8# ((n +# 42#)), intToInt8# ((n +# 43#)), intToInt8# ((n +# 44#)), intToInt8# ((n +# 45#)), intToInt8# ((n +# 46#)), intToInt8# ((n +# 47#)), intToInt8# ((n +# 48#)), intToInt8# ((n +# 49#)), intToInt8# ((n +# 50#)), intToInt8# ((n +# 51#)), intToInt8# ((n +# 52#)), intToInt8# ((n +# 53#)), intToInt8# ((n +# 54#)), intToInt8# ((n +# 55#)), intToInt8# ((n +# 56#)), intToInt8# ((n +# 57#)), intToInt8# ((n +# 58#)), intToInt8# ((n +# 59#)), intToInt8# ((n +# 60#)), intToInt8# ((n +# 61#)), intToInt8# ((n +# 62#)), intToInt8# ((n +# 63#)) #)
      h = shuffleInt8X64# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63#, 65#, 67#, 69#, 71#, 73#, 75#, 77#, 79#, 81#, 83#, 85#, 87#, 89#, 91#, 93#, 95#, 97#, 99#, 101#, 103#, 105#, 107#, 109#, 111#, 113#, 115#, 117#, 119#, 121#, 123#, 125#, 127# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31, b32, b33, b34, b35, b36, b37, b38, b39, b40, b41, b42, b43, b44, b45, b46, b47, b48, b49, b50, b51, b52, b53, b54, b55, b56, b57, b58, b59, b60, b61, b62, b63 #) = unpackInt8X64# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31, c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47, c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63 #) = unpackInt8X64# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33, p34, p35, p36, p37, p38, p39, p40, p41, p42, p43, p44, p45, p46, p47, p48, p49, p50, p51, p52, p53, p54, p55, p56, p57, p58, p59, p60, p61, p62, p63 #) = unpackInt8X64# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31, h32, h33, h34, h35, h36, h37, h38, h39, h40, h41, h42, h43, h44, h45, h46, h47, h48, h49, h50, h51, h52, h53, h54, h55, h56, h57, h58, h59, h60, h61, h62, h63 #) = unpackInt8X64# h
      sb = (int8ToInt# b0) +# (int8ToInt# b1) +# (int8ToInt# b2) +# (int8ToInt# b3) +# (int8ToInt# b4) +# (int8ToInt# b5) +# (int8ToInt# b6) +# (int8ToInt# b7) +# (int8ToInt# b8) +# (int8ToInt# b9) +# (int8ToInt# b10) +# (int8ToInt# b11) +# (int8ToInt# b12) +# (int8ToInt# b13) +# (int8ToInt# b14) +# (int8ToInt# b15) +# (int8ToInt# b16) +# (int8ToInt# b17) +# (int8ToInt# b18) +# (int8ToInt# b19) +# (int8ToInt# b20) +# (int8ToInt# b21) +# (int8ToInt# b22) +# (int8ToInt# b23) +# (int8ToInt# b24) +# (int8ToInt# b25) +# (int8ToInt# b26) +# (int8ToInt# b27) +# (int8ToInt# b28) +# (int8ToInt# b29) +# (int8ToInt# b30) +# (int8ToInt# b31) +# (int8ToInt# b32) +# (int8ToInt# b33) +# (int8ToInt# b34) +# (int8ToInt# b35) +# (int8ToInt# b36) +# (int8ToInt# b37) +# (int8ToInt# b38) +# (int8ToInt# b39) +# (int8ToInt# b40) +# (int8ToInt# b41) +# (int8ToInt# b42) +# (int8ToInt# b43) +# (int8ToInt# b44) +# (int8ToInt# b45) +# (int8ToInt# b46) +# (int8ToInt# b47) +# (int8ToInt# b48) +# (int8ToInt# b49) +# (int8ToInt# b50) +# (int8ToInt# b51) +# (int8ToInt# b52) +# (int8ToInt# b53) +# (int8ToInt# b54) +# (int8ToInt# b55) +# (int8ToInt# b56) +# (int8ToInt# b57) +# (int8ToInt# b58) +# (int8ToInt# b59) +# (int8ToInt# b60) +# (int8ToInt# b61) +# (int8ToInt# b62) +# (int8ToInt# b63)
      si = (int8ToInt# c0) +# (int8ToInt# c1) +# (int8ToInt# c2) +# (int8ToInt# c3) +# (int8ToInt# c4) +# (int8ToInt# c5) +# (int8ToInt# c6) +# (int8ToInt# c7) +# (int8ToInt# c8) +# (int8ToInt# c9) +# (int8ToInt# c10) +# (int8ToInt# c11) +# (int8ToInt# c12) +# (int8ToInt# c13) +# (int8ToInt# c14) +# (int8ToInt# c15) +# (int8ToInt# c16) +# (int8ToInt# c17) +# (int8ToInt# c18) +# (int8ToInt# c19) +# (int8ToInt# c20) +# (int8ToInt# c21) +# (int8ToInt# c22) +# (int8ToInt# c23) +# (int8ToInt# c24) +# (int8ToInt# c25) +# (int8ToInt# c26) +# (int8ToInt# c27) +# (int8ToInt# c28) +# (int8ToInt# c29) +# (int8ToInt# c30) +# (int8ToInt# c31) +# (int8ToInt# c32) +# (int8ToInt# c33) +# (int8ToInt# c34) +# (int8ToInt# c35) +# (int8ToInt# c36) +# (int8ToInt# c37) +# (int8ToInt# c38) +# (int8ToInt# c39) +# (int8ToInt# c40) +# (int8ToInt# c41) +# (int8ToInt# c42) +# (int8ToInt# c43) +# (int8ToInt# c44) +# (int8ToInt# c45) +# (int8ToInt# c46) +# (int8ToInt# c47) +# (int8ToInt# c48) +# (int8ToInt# c49) +# (int8ToInt# c50) +# (int8ToInt# c51) +# (int8ToInt# c52) +# (int8ToInt# c53) +# (int8ToInt# c54) +# (int8ToInt# c55) +# (int8ToInt# c56) +# (int8ToInt# c57) +# (int8ToInt# c58) +# (int8ToInt# c59) +# (int8ToInt# c60) +# (int8ToInt# c61) +# (int8ToInt# c62) +# (int8ToInt# c63)
      sp = (int8ToInt# p0) +# (int8ToInt# p1) +# (int8ToInt# p2) +# (int8ToInt# p3) +# (int8ToInt# p4) +# (int8ToInt# p5) +# (int8ToInt# p6) +# (int8ToInt# p7) +# (int8ToInt# p8) +# (int8ToInt# p9) +# (int8ToInt# p10) +# (int8ToInt# p11) +# (int8ToInt# p12) +# (int8ToInt# p13) +# (int8ToInt# p14) +# (int8ToInt# p15) +# (int8ToInt# p16) +# (int8ToInt# p17) +# (int8ToInt# p18) +# (int8ToInt# p19) +# (int8ToInt# p20) +# (int8ToInt# p21) +# (int8ToInt# p22) +# (int8ToInt# p23) +# (int8ToInt# p24) +# (int8ToInt# p25) +# (int8ToInt# p26) +# (int8ToInt# p27) +# (int8ToInt# p28) +# (int8ToInt# p29) +# (int8ToInt# p30) +# (int8ToInt# p31) +# (int8ToInt# p32) +# (int8ToInt# p33) +# (int8ToInt# p34) +# (int8ToInt# p35) +# (int8ToInt# p36) +# (int8ToInt# p37) +# (int8ToInt# p38) +# (int8ToInt# p39) +# (int8ToInt# p40) +# (int8ToInt# p41) +# (int8ToInt# p42) +# (int8ToInt# p43) +# (int8ToInt# p44) +# (int8ToInt# p45) +# (int8ToInt# p46) +# (int8ToInt# p47) +# (int8ToInt# p48) +# (int8ToInt# p49) +# (int8ToInt# p50) +# (int8ToInt# p51) +# (int8ToInt# p52) +# (int8ToInt# p53) +# (int8ToInt# p54) +# (int8ToInt# p55) +# (int8ToInt# p56) +# (int8ToInt# p57) +# (int8ToInt# p58) +# (int8ToInt# p59) +# (int8ToInt# p60) +# (int8ToInt# p61) +# (int8ToInt# p62) +# (int8ToInt# p63)
      sh = (int8ToInt# h0) +# (int8ToInt# h1) +# (int8ToInt# h2) +# (int8ToInt# h3) +# (int8ToInt# h4) +# (int8ToInt# h5) +# (int8ToInt# h6) +# (int8ToInt# h7) +# (int8ToInt# h8) +# (int8ToInt# h9) +# (int8ToInt# h10) +# (int8ToInt# h11) +# (int8ToInt# h12) +# (int8ToInt# h13) +# (int8ToInt# h14) +# (int8ToInt# h15) +# (int8ToInt# h16) +# (int8ToInt# h17) +# (int8ToInt# h18) +# (int8ToInt# h19) +# (int8ToInt# h20) +# (int8ToInt# h21) +# (int8ToInt# h22) +# (int8ToInt# h23) +# (int8ToInt# h24) +# (int8ToInt# h25) +# (int8ToInt# h26) +# (int8ToInt# h27) +# (int8ToInt# h28) +# (int8ToInt# h29) +# (int8ToInt# h30) +# (int8ToInt# h31) +# (int8ToInt# h32) +# (int8ToInt# h33) +# (int8ToInt# h34) +# (int8ToInt# h35) +# (int8ToInt# h36) +# (int8ToInt# h37) +# (int8ToInt# h38) +# (int8ToInt# h39) +# (int8ToInt# h40) +# (int8ToInt# h41) +# (int8ToInt# h42) +# (int8ToInt# h43) +# (int8ToInt# h44) +# (int8ToInt# h45) +# (int8ToInt# h46) +# (int8ToInt# h47) +# (int8ToInt# h48) +# (int8ToInt# h49) +# (int8ToInt# h50) +# (int8ToInt# h51) +# (int8ToInt# h52) +# (int8ToInt# h53) +# (int8ToInt# h54) +# (int8ToInt# h55) +# (int8ToInt# h56) +# (int8ToInt# h57) +# (int8ToInt# h58) +# (int8ToInt# h59) +# (int8ToInt# h60) +# (int8ToInt# h61) +# (int8ToInt# h62) +# (int8ToInt# h63)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt16X32 #-}
obsInt16X32 :: Int# -> Int#
obsInt16X32 n =
  let b = broadcastInt16X32# (intToInt16# (n))
      c = insertInt16X32# b (intToInt16# ((n +# 1#))) 3#
      p = packInt16X32# (# intToInt16# (n), intToInt16# ((n +# 1#)), intToInt16# ((n +# 2#)), intToInt16# ((n +# 3#)), intToInt16# ((n +# 4#)), intToInt16# ((n +# 5#)), intToInt16# ((n +# 6#)), intToInt16# ((n +# 7#)), intToInt16# ((n +# 8#)), intToInt16# ((n +# 9#)), intToInt16# ((n +# 10#)), intToInt16# ((n +# 11#)), intToInt16# ((n +# 12#)), intToInt16# ((n +# 13#)), intToInt16# ((n +# 14#)), intToInt16# ((n +# 15#)), intToInt16# ((n +# 16#)), intToInt16# ((n +# 17#)), intToInt16# ((n +# 18#)), intToInt16# ((n +# 19#)), intToInt16# ((n +# 20#)), intToInt16# ((n +# 21#)), intToInt16# ((n +# 22#)), intToInt16# ((n +# 23#)), intToInt16# ((n +# 24#)), intToInt16# ((n +# 25#)), intToInt16# ((n +# 26#)), intToInt16# ((n +# 27#)), intToInt16# ((n +# 28#)), intToInt16# ((n +# 29#)), intToInt16# ((n +# 30#)), intToInt16# ((n +# 31#)) #)
      h = shuffleInt16X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31 #) = unpackInt16X32# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31 #) = unpackInt16X32# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31 #) = unpackInt16X32# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31 #) = unpackInt16X32# h
      sb = (int16ToInt# b0) +# (int16ToInt# b1) +# (int16ToInt# b2) +# (int16ToInt# b3) +# (int16ToInt# b4) +# (int16ToInt# b5) +# (int16ToInt# b6) +# (int16ToInt# b7) +# (int16ToInt# b8) +# (int16ToInt# b9) +# (int16ToInt# b10) +# (int16ToInt# b11) +# (int16ToInt# b12) +# (int16ToInt# b13) +# (int16ToInt# b14) +# (int16ToInt# b15) +# (int16ToInt# b16) +# (int16ToInt# b17) +# (int16ToInt# b18) +# (int16ToInt# b19) +# (int16ToInt# b20) +# (int16ToInt# b21) +# (int16ToInt# b22) +# (int16ToInt# b23) +# (int16ToInt# b24) +# (int16ToInt# b25) +# (int16ToInt# b26) +# (int16ToInt# b27) +# (int16ToInt# b28) +# (int16ToInt# b29) +# (int16ToInt# b30) +# (int16ToInt# b31)
      si = (int16ToInt# c0) +# (int16ToInt# c1) +# (int16ToInt# c2) +# (int16ToInt# c3) +# (int16ToInt# c4) +# (int16ToInt# c5) +# (int16ToInt# c6) +# (int16ToInt# c7) +# (int16ToInt# c8) +# (int16ToInt# c9) +# (int16ToInt# c10) +# (int16ToInt# c11) +# (int16ToInt# c12) +# (int16ToInt# c13) +# (int16ToInt# c14) +# (int16ToInt# c15) +# (int16ToInt# c16) +# (int16ToInt# c17) +# (int16ToInt# c18) +# (int16ToInt# c19) +# (int16ToInt# c20) +# (int16ToInt# c21) +# (int16ToInt# c22) +# (int16ToInt# c23) +# (int16ToInt# c24) +# (int16ToInt# c25) +# (int16ToInt# c26) +# (int16ToInt# c27) +# (int16ToInt# c28) +# (int16ToInt# c29) +# (int16ToInt# c30) +# (int16ToInt# c31)
      sp = (int16ToInt# p0) +# (int16ToInt# p1) +# (int16ToInt# p2) +# (int16ToInt# p3) +# (int16ToInt# p4) +# (int16ToInt# p5) +# (int16ToInt# p6) +# (int16ToInt# p7) +# (int16ToInt# p8) +# (int16ToInt# p9) +# (int16ToInt# p10) +# (int16ToInt# p11) +# (int16ToInt# p12) +# (int16ToInt# p13) +# (int16ToInt# p14) +# (int16ToInt# p15) +# (int16ToInt# p16) +# (int16ToInt# p17) +# (int16ToInt# p18) +# (int16ToInt# p19) +# (int16ToInt# p20) +# (int16ToInt# p21) +# (int16ToInt# p22) +# (int16ToInt# p23) +# (int16ToInt# p24) +# (int16ToInt# p25) +# (int16ToInt# p26) +# (int16ToInt# p27) +# (int16ToInt# p28) +# (int16ToInt# p29) +# (int16ToInt# p30) +# (int16ToInt# p31)
      sh = (int16ToInt# h0) +# (int16ToInt# h1) +# (int16ToInt# h2) +# (int16ToInt# h3) +# (int16ToInt# h4) +# (int16ToInt# h5) +# (int16ToInt# h6) +# (int16ToInt# h7) +# (int16ToInt# h8) +# (int16ToInt# h9) +# (int16ToInt# h10) +# (int16ToInt# h11) +# (int16ToInt# h12) +# (int16ToInt# h13) +# (int16ToInt# h14) +# (int16ToInt# h15) +# (int16ToInt# h16) +# (int16ToInt# h17) +# (int16ToInt# h18) +# (int16ToInt# h19) +# (int16ToInt# h20) +# (int16ToInt# h21) +# (int16ToInt# h22) +# (int16ToInt# h23) +# (int16ToInt# h24) +# (int16ToInt# h25) +# (int16ToInt# h26) +# (int16ToInt# h27) +# (int16ToInt# h28) +# (int16ToInt# h29) +# (int16ToInt# h30) +# (int16ToInt# h31)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt32X16 #-}
obsInt32X16 :: Int# -> Int#
obsInt32X16 n =
  let b = broadcastInt32X16# (intToInt32# (n))
      c = insertInt32X16# b (intToInt32# ((n +# 1#))) 3#
      p = packInt32X16# (# intToInt32# (n), intToInt32# ((n +# 1#)), intToInt32# ((n +# 2#)), intToInt32# ((n +# 3#)), intToInt32# ((n +# 4#)), intToInt32# ((n +# 5#)), intToInt32# ((n +# 6#)), intToInt32# ((n +# 7#)), intToInt32# ((n +# 8#)), intToInt32# ((n +# 9#)), intToInt32# ((n +# 10#)), intToInt32# ((n +# 11#)), intToInt32# ((n +# 12#)), intToInt32# ((n +# 13#)), intToInt32# ((n +# 14#)), intToInt32# ((n +# 15#)) #)
      h = shuffleInt32X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackInt32X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackInt32X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackInt32X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackInt32X16# h
      sb = (int32ToInt# b0) +# (int32ToInt# b1) +# (int32ToInt# b2) +# (int32ToInt# b3) +# (int32ToInt# b4) +# (int32ToInt# b5) +# (int32ToInt# b6) +# (int32ToInt# b7) +# (int32ToInt# b8) +# (int32ToInt# b9) +# (int32ToInt# b10) +# (int32ToInt# b11) +# (int32ToInt# b12) +# (int32ToInt# b13) +# (int32ToInt# b14) +# (int32ToInt# b15)
      si = (int32ToInt# c0) +# (int32ToInt# c1) +# (int32ToInt# c2) +# (int32ToInt# c3) +# (int32ToInt# c4) +# (int32ToInt# c5) +# (int32ToInt# c6) +# (int32ToInt# c7) +# (int32ToInt# c8) +# (int32ToInt# c9) +# (int32ToInt# c10) +# (int32ToInt# c11) +# (int32ToInt# c12) +# (int32ToInt# c13) +# (int32ToInt# c14) +# (int32ToInt# c15)
      sp = (int32ToInt# p0) +# (int32ToInt# p1) +# (int32ToInt# p2) +# (int32ToInt# p3) +# (int32ToInt# p4) +# (int32ToInt# p5) +# (int32ToInt# p6) +# (int32ToInt# p7) +# (int32ToInt# p8) +# (int32ToInt# p9) +# (int32ToInt# p10) +# (int32ToInt# p11) +# (int32ToInt# p12) +# (int32ToInt# p13) +# (int32ToInt# p14) +# (int32ToInt# p15)
      sh = (int32ToInt# h0) +# (int32ToInt# h1) +# (int32ToInt# h2) +# (int32ToInt# h3) +# (int32ToInt# h4) +# (int32ToInt# h5) +# (int32ToInt# h6) +# (int32ToInt# h7) +# (int32ToInt# h8) +# (int32ToInt# h9) +# (int32ToInt# h10) +# (int32ToInt# h11) +# (int32ToInt# h12) +# (int32ToInt# h13) +# (int32ToInt# h14) +# (int32ToInt# h15)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsInt64X8 #-}
obsInt64X8 :: Int# -> Int#
obsInt64X8 n =
  let b = broadcastInt64X8# (intToInt64# (n))
      c = insertInt64X8# b (intToInt64# ((n +# 1#))) 3#
      p = packInt64X8# (# intToInt64# (n), intToInt64# ((n +# 1#)), intToInt64# ((n +# 2#)), intToInt64# ((n +# 3#)), intToInt64# ((n +# 4#)), intToInt64# ((n +# 5#)), intToInt64# ((n +# 6#)), intToInt64# ((n +# 7#)) #)
      h = shuffleInt64X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackInt64X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackInt64X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackInt64X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackInt64X8# h
      sb = (int64ToInt# b0) +# (int64ToInt# b1) +# (int64ToInt# b2) +# (int64ToInt# b3) +# (int64ToInt# b4) +# (int64ToInt# b5) +# (int64ToInt# b6) +# (int64ToInt# b7)
      si = (int64ToInt# c0) +# (int64ToInt# c1) +# (int64ToInt# c2) +# (int64ToInt# c3) +# (int64ToInt# c4) +# (int64ToInt# c5) +# (int64ToInt# c6) +# (int64ToInt# c7)
      sp = (int64ToInt# p0) +# (int64ToInt# p1) +# (int64ToInt# p2) +# (int64ToInt# p3) +# (int64ToInt# p4) +# (int64ToInt# p5) +# (int64ToInt# p6) +# (int64ToInt# p7)
      sh = (int64ToInt# h0) +# (int64ToInt# h1) +# (int64ToInt# h2) +# (int64ToInt# h3) +# (int64ToInt# h4) +# (int64ToInt# h5) +# (int64ToInt# h6) +# (int64ToInt# h7)
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord8X16 #-}
obsWord8X16 :: Int# -> Int#
obsWord8X16 n =
  let b = broadcastWord8X16# (wordToWord8# (int2Word# (n)))
      c = insertWord8X16# b (wordToWord8# (int2Word# ((n +# 1#)))) 3#
      p = packWord8X16# (# wordToWord8# (int2Word# (n)), wordToWord8# (int2Word# ((n +# 1#))), wordToWord8# (int2Word# ((n +# 2#))), wordToWord8# (int2Word# ((n +# 3#))), wordToWord8# (int2Word# ((n +# 4#))), wordToWord8# (int2Word# ((n +# 5#))), wordToWord8# (int2Word# ((n +# 6#))), wordToWord8# (int2Word# ((n +# 7#))), wordToWord8# (int2Word# ((n +# 8#))), wordToWord8# (int2Word# ((n +# 9#))), wordToWord8# (int2Word# ((n +# 10#))), wordToWord8# (int2Word# ((n +# 11#))), wordToWord8# (int2Word# ((n +# 12#))), wordToWord8# (int2Word# ((n +# 13#))), wordToWord8# (int2Word# ((n +# 14#))), wordToWord8# (int2Word# ((n +# 15#))) #)
      h = shuffleWord8X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackWord8X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackWord8X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackWord8X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackWord8X16# h
      sb = (word2Int# (word8ToWord# b0)) +# (word2Int# (word8ToWord# b1)) +# (word2Int# (word8ToWord# b2)) +# (word2Int# (word8ToWord# b3)) +# (word2Int# (word8ToWord# b4)) +# (word2Int# (word8ToWord# b5)) +# (word2Int# (word8ToWord# b6)) +# (word2Int# (word8ToWord# b7)) +# (word2Int# (word8ToWord# b8)) +# (word2Int# (word8ToWord# b9)) +# (word2Int# (word8ToWord# b10)) +# (word2Int# (word8ToWord# b11)) +# (word2Int# (word8ToWord# b12)) +# (word2Int# (word8ToWord# b13)) +# (word2Int# (word8ToWord# b14)) +# (word2Int# (word8ToWord# b15))
      si = (word2Int# (word8ToWord# c0)) +# (word2Int# (word8ToWord# c1)) +# (word2Int# (word8ToWord# c2)) +# (word2Int# (word8ToWord# c3)) +# (word2Int# (word8ToWord# c4)) +# (word2Int# (word8ToWord# c5)) +# (word2Int# (word8ToWord# c6)) +# (word2Int# (word8ToWord# c7)) +# (word2Int# (word8ToWord# c8)) +# (word2Int# (word8ToWord# c9)) +# (word2Int# (word8ToWord# c10)) +# (word2Int# (word8ToWord# c11)) +# (word2Int# (word8ToWord# c12)) +# (word2Int# (word8ToWord# c13)) +# (word2Int# (word8ToWord# c14)) +# (word2Int# (word8ToWord# c15))
      sp = (word2Int# (word8ToWord# p0)) +# (word2Int# (word8ToWord# p1)) +# (word2Int# (word8ToWord# p2)) +# (word2Int# (word8ToWord# p3)) +# (word2Int# (word8ToWord# p4)) +# (word2Int# (word8ToWord# p5)) +# (word2Int# (word8ToWord# p6)) +# (word2Int# (word8ToWord# p7)) +# (word2Int# (word8ToWord# p8)) +# (word2Int# (word8ToWord# p9)) +# (word2Int# (word8ToWord# p10)) +# (word2Int# (word8ToWord# p11)) +# (word2Int# (word8ToWord# p12)) +# (word2Int# (word8ToWord# p13)) +# (word2Int# (word8ToWord# p14)) +# (word2Int# (word8ToWord# p15))
      sh = (word2Int# (word8ToWord# h0)) +# (word2Int# (word8ToWord# h1)) +# (word2Int# (word8ToWord# h2)) +# (word2Int# (word8ToWord# h3)) +# (word2Int# (word8ToWord# h4)) +# (word2Int# (word8ToWord# h5)) +# (word2Int# (word8ToWord# h6)) +# (word2Int# (word8ToWord# h7)) +# (word2Int# (word8ToWord# h8)) +# (word2Int# (word8ToWord# h9)) +# (word2Int# (word8ToWord# h10)) +# (word2Int# (word8ToWord# h11)) +# (word2Int# (word8ToWord# h12)) +# (word2Int# (word8ToWord# h13)) +# (word2Int# (word8ToWord# h14)) +# (word2Int# (word8ToWord# h15))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord16X8 #-}
obsWord16X8 :: Int# -> Int#
obsWord16X8 n =
  let b = broadcastWord16X8# (wordToWord16# (int2Word# (n)))
      c = insertWord16X8# b (wordToWord16# (int2Word# ((n +# 1#)))) 3#
      p = packWord16X8# (# wordToWord16# (int2Word# (n)), wordToWord16# (int2Word# ((n +# 1#))), wordToWord16# (int2Word# ((n +# 2#))), wordToWord16# (int2Word# ((n +# 3#))), wordToWord16# (int2Word# ((n +# 4#))), wordToWord16# (int2Word# ((n +# 5#))), wordToWord16# (int2Word# ((n +# 6#))), wordToWord16# (int2Word# ((n +# 7#))) #)
      h = shuffleWord16X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackWord16X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackWord16X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackWord16X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackWord16X8# h
      sb = (word2Int# (word16ToWord# b0)) +# (word2Int# (word16ToWord# b1)) +# (word2Int# (word16ToWord# b2)) +# (word2Int# (word16ToWord# b3)) +# (word2Int# (word16ToWord# b4)) +# (word2Int# (word16ToWord# b5)) +# (word2Int# (word16ToWord# b6)) +# (word2Int# (word16ToWord# b7))
      si = (word2Int# (word16ToWord# c0)) +# (word2Int# (word16ToWord# c1)) +# (word2Int# (word16ToWord# c2)) +# (word2Int# (word16ToWord# c3)) +# (word2Int# (word16ToWord# c4)) +# (word2Int# (word16ToWord# c5)) +# (word2Int# (word16ToWord# c6)) +# (word2Int# (word16ToWord# c7))
      sp = (word2Int# (word16ToWord# p0)) +# (word2Int# (word16ToWord# p1)) +# (word2Int# (word16ToWord# p2)) +# (word2Int# (word16ToWord# p3)) +# (word2Int# (word16ToWord# p4)) +# (word2Int# (word16ToWord# p5)) +# (word2Int# (word16ToWord# p6)) +# (word2Int# (word16ToWord# p7))
      sh = (word2Int# (word16ToWord# h0)) +# (word2Int# (word16ToWord# h1)) +# (word2Int# (word16ToWord# h2)) +# (word2Int# (word16ToWord# h3)) +# (word2Int# (word16ToWord# h4)) +# (word2Int# (word16ToWord# h5)) +# (word2Int# (word16ToWord# h6)) +# (word2Int# (word16ToWord# h7))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord32X4 #-}
obsWord32X4 :: Int# -> Int#
obsWord32X4 n =
  let b = broadcastWord32X4# (wordToWord32# (int2Word# (n)))
      c = insertWord32X4# b (wordToWord32# (int2Word# ((n +# 1#)))) 3#
      p = packWord32X4# (# wordToWord32# (int2Word# (n)), wordToWord32# (int2Word# ((n +# 1#))), wordToWord32# (int2Word# ((n +# 2#))), wordToWord32# (int2Word# ((n +# 3#))) #)
      h = shuffleWord32X4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackWord32X4# b
      (# c0, c1, c2, c3 #) = unpackWord32X4# c
      (# p0, p1, p2, p3 #) = unpackWord32X4# p
      (# h0, h1, h2, h3 #) = unpackWord32X4# h
      sb = (word2Int# (word32ToWord# b0)) +# (word2Int# (word32ToWord# b1)) +# (word2Int# (word32ToWord# b2)) +# (word2Int# (word32ToWord# b3))
      si = (word2Int# (word32ToWord# c0)) +# (word2Int# (word32ToWord# c1)) +# (word2Int# (word32ToWord# c2)) +# (word2Int# (word32ToWord# c3))
      sp = (word2Int# (word32ToWord# p0)) +# (word2Int# (word32ToWord# p1)) +# (word2Int# (word32ToWord# p2)) +# (word2Int# (word32ToWord# p3))
      sh = (word2Int# (word32ToWord# h0)) +# (word2Int# (word32ToWord# h1)) +# (word2Int# (word32ToWord# h2)) +# (word2Int# (word32ToWord# h3))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord64X2 #-}
obsWord64X2 :: Int# -> Int#
obsWord64X2 n =
  let b = broadcastWord64X2# (wordToWord64# (int2Word# (n)))
      c = insertWord64X2# b (wordToWord64# (int2Word# ((n +# 1#)))) 1#
      p = packWord64X2# (# wordToWord64# (int2Word# (n)), wordToWord64# (int2Word# ((n +# 1#))) #)
      h = shuffleWord64X2# b p (# 1#, 3# #)
      (# b0, b1 #) = unpackWord64X2# b
      (# c0, c1 #) = unpackWord64X2# c
      (# p0, p1 #) = unpackWord64X2# p
      (# h0, h1 #) = unpackWord64X2# h
      sb = (word2Int# (word64ToWord# b0)) +# (word2Int# (word64ToWord# b1))
      si = (word2Int# (word64ToWord# c0)) +# (word2Int# (word64ToWord# c1))
      sp = (word2Int# (word64ToWord# p0)) +# (word2Int# (word64ToWord# p1))
      sh = (word2Int# (word64ToWord# h0)) +# (word2Int# (word64ToWord# h1))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord8X32 #-}
obsWord8X32 :: Int# -> Int#
obsWord8X32 n =
  let b = broadcastWord8X32# (wordToWord8# (int2Word# (n)))
      c = insertWord8X32# b (wordToWord8# (int2Word# ((n +# 1#)))) 3#
      p = packWord8X32# (# wordToWord8# (int2Word# (n)), wordToWord8# (int2Word# ((n +# 1#))), wordToWord8# (int2Word# ((n +# 2#))), wordToWord8# (int2Word# ((n +# 3#))), wordToWord8# (int2Word# ((n +# 4#))), wordToWord8# (int2Word# ((n +# 5#))), wordToWord8# (int2Word# ((n +# 6#))), wordToWord8# (int2Word# ((n +# 7#))), wordToWord8# (int2Word# ((n +# 8#))), wordToWord8# (int2Word# ((n +# 9#))), wordToWord8# (int2Word# ((n +# 10#))), wordToWord8# (int2Word# ((n +# 11#))), wordToWord8# (int2Word# ((n +# 12#))), wordToWord8# (int2Word# ((n +# 13#))), wordToWord8# (int2Word# ((n +# 14#))), wordToWord8# (int2Word# ((n +# 15#))), wordToWord8# (int2Word# ((n +# 16#))), wordToWord8# (int2Word# ((n +# 17#))), wordToWord8# (int2Word# ((n +# 18#))), wordToWord8# (int2Word# ((n +# 19#))), wordToWord8# (int2Word# ((n +# 20#))), wordToWord8# (int2Word# ((n +# 21#))), wordToWord8# (int2Word# ((n +# 22#))), wordToWord8# (int2Word# ((n +# 23#))), wordToWord8# (int2Word# ((n +# 24#))), wordToWord8# (int2Word# ((n +# 25#))), wordToWord8# (int2Word# ((n +# 26#))), wordToWord8# (int2Word# ((n +# 27#))), wordToWord8# (int2Word# ((n +# 28#))), wordToWord8# (int2Word# ((n +# 29#))), wordToWord8# (int2Word# ((n +# 30#))), wordToWord8# (int2Word# ((n +# 31#))) #)
      h = shuffleWord8X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31 #) = unpackWord8X32# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31 #) = unpackWord8X32# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31 #) = unpackWord8X32# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31 #) = unpackWord8X32# h
      sb = (word2Int# (word8ToWord# b0)) +# (word2Int# (word8ToWord# b1)) +# (word2Int# (word8ToWord# b2)) +# (word2Int# (word8ToWord# b3)) +# (word2Int# (word8ToWord# b4)) +# (word2Int# (word8ToWord# b5)) +# (word2Int# (word8ToWord# b6)) +# (word2Int# (word8ToWord# b7)) +# (word2Int# (word8ToWord# b8)) +# (word2Int# (word8ToWord# b9)) +# (word2Int# (word8ToWord# b10)) +# (word2Int# (word8ToWord# b11)) +# (word2Int# (word8ToWord# b12)) +# (word2Int# (word8ToWord# b13)) +# (word2Int# (word8ToWord# b14)) +# (word2Int# (word8ToWord# b15)) +# (word2Int# (word8ToWord# b16)) +# (word2Int# (word8ToWord# b17)) +# (word2Int# (word8ToWord# b18)) +# (word2Int# (word8ToWord# b19)) +# (word2Int# (word8ToWord# b20)) +# (word2Int# (word8ToWord# b21)) +# (word2Int# (word8ToWord# b22)) +# (word2Int# (word8ToWord# b23)) +# (word2Int# (word8ToWord# b24)) +# (word2Int# (word8ToWord# b25)) +# (word2Int# (word8ToWord# b26)) +# (word2Int# (word8ToWord# b27)) +# (word2Int# (word8ToWord# b28)) +# (word2Int# (word8ToWord# b29)) +# (word2Int# (word8ToWord# b30)) +# (word2Int# (word8ToWord# b31))
      si = (word2Int# (word8ToWord# c0)) +# (word2Int# (word8ToWord# c1)) +# (word2Int# (word8ToWord# c2)) +# (word2Int# (word8ToWord# c3)) +# (word2Int# (word8ToWord# c4)) +# (word2Int# (word8ToWord# c5)) +# (word2Int# (word8ToWord# c6)) +# (word2Int# (word8ToWord# c7)) +# (word2Int# (word8ToWord# c8)) +# (word2Int# (word8ToWord# c9)) +# (word2Int# (word8ToWord# c10)) +# (word2Int# (word8ToWord# c11)) +# (word2Int# (word8ToWord# c12)) +# (word2Int# (word8ToWord# c13)) +# (word2Int# (word8ToWord# c14)) +# (word2Int# (word8ToWord# c15)) +# (word2Int# (word8ToWord# c16)) +# (word2Int# (word8ToWord# c17)) +# (word2Int# (word8ToWord# c18)) +# (word2Int# (word8ToWord# c19)) +# (word2Int# (word8ToWord# c20)) +# (word2Int# (word8ToWord# c21)) +# (word2Int# (word8ToWord# c22)) +# (word2Int# (word8ToWord# c23)) +# (word2Int# (word8ToWord# c24)) +# (word2Int# (word8ToWord# c25)) +# (word2Int# (word8ToWord# c26)) +# (word2Int# (word8ToWord# c27)) +# (word2Int# (word8ToWord# c28)) +# (word2Int# (word8ToWord# c29)) +# (word2Int# (word8ToWord# c30)) +# (word2Int# (word8ToWord# c31))
      sp = (word2Int# (word8ToWord# p0)) +# (word2Int# (word8ToWord# p1)) +# (word2Int# (word8ToWord# p2)) +# (word2Int# (word8ToWord# p3)) +# (word2Int# (word8ToWord# p4)) +# (word2Int# (word8ToWord# p5)) +# (word2Int# (word8ToWord# p6)) +# (word2Int# (word8ToWord# p7)) +# (word2Int# (word8ToWord# p8)) +# (word2Int# (word8ToWord# p9)) +# (word2Int# (word8ToWord# p10)) +# (word2Int# (word8ToWord# p11)) +# (word2Int# (word8ToWord# p12)) +# (word2Int# (word8ToWord# p13)) +# (word2Int# (word8ToWord# p14)) +# (word2Int# (word8ToWord# p15)) +# (word2Int# (word8ToWord# p16)) +# (word2Int# (word8ToWord# p17)) +# (word2Int# (word8ToWord# p18)) +# (word2Int# (word8ToWord# p19)) +# (word2Int# (word8ToWord# p20)) +# (word2Int# (word8ToWord# p21)) +# (word2Int# (word8ToWord# p22)) +# (word2Int# (word8ToWord# p23)) +# (word2Int# (word8ToWord# p24)) +# (word2Int# (word8ToWord# p25)) +# (word2Int# (word8ToWord# p26)) +# (word2Int# (word8ToWord# p27)) +# (word2Int# (word8ToWord# p28)) +# (word2Int# (word8ToWord# p29)) +# (word2Int# (word8ToWord# p30)) +# (word2Int# (word8ToWord# p31))
      sh = (word2Int# (word8ToWord# h0)) +# (word2Int# (word8ToWord# h1)) +# (word2Int# (word8ToWord# h2)) +# (word2Int# (word8ToWord# h3)) +# (word2Int# (word8ToWord# h4)) +# (word2Int# (word8ToWord# h5)) +# (word2Int# (word8ToWord# h6)) +# (word2Int# (word8ToWord# h7)) +# (word2Int# (word8ToWord# h8)) +# (word2Int# (word8ToWord# h9)) +# (word2Int# (word8ToWord# h10)) +# (word2Int# (word8ToWord# h11)) +# (word2Int# (word8ToWord# h12)) +# (word2Int# (word8ToWord# h13)) +# (word2Int# (word8ToWord# h14)) +# (word2Int# (word8ToWord# h15)) +# (word2Int# (word8ToWord# h16)) +# (word2Int# (word8ToWord# h17)) +# (word2Int# (word8ToWord# h18)) +# (word2Int# (word8ToWord# h19)) +# (word2Int# (word8ToWord# h20)) +# (word2Int# (word8ToWord# h21)) +# (word2Int# (word8ToWord# h22)) +# (word2Int# (word8ToWord# h23)) +# (word2Int# (word8ToWord# h24)) +# (word2Int# (word8ToWord# h25)) +# (word2Int# (word8ToWord# h26)) +# (word2Int# (word8ToWord# h27)) +# (word2Int# (word8ToWord# h28)) +# (word2Int# (word8ToWord# h29)) +# (word2Int# (word8ToWord# h30)) +# (word2Int# (word8ToWord# h31))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord16X16 #-}
obsWord16X16 :: Int# -> Int#
obsWord16X16 n =
  let b = broadcastWord16X16# (wordToWord16# (int2Word# (n)))
      c = insertWord16X16# b (wordToWord16# (int2Word# ((n +# 1#)))) 3#
      p = packWord16X16# (# wordToWord16# (int2Word# (n)), wordToWord16# (int2Word# ((n +# 1#))), wordToWord16# (int2Word# ((n +# 2#))), wordToWord16# (int2Word# ((n +# 3#))), wordToWord16# (int2Word# ((n +# 4#))), wordToWord16# (int2Word# ((n +# 5#))), wordToWord16# (int2Word# ((n +# 6#))), wordToWord16# (int2Word# ((n +# 7#))), wordToWord16# (int2Word# ((n +# 8#))), wordToWord16# (int2Word# ((n +# 9#))), wordToWord16# (int2Word# ((n +# 10#))), wordToWord16# (int2Word# ((n +# 11#))), wordToWord16# (int2Word# ((n +# 12#))), wordToWord16# (int2Word# ((n +# 13#))), wordToWord16# (int2Word# ((n +# 14#))), wordToWord16# (int2Word# ((n +# 15#))) #)
      h = shuffleWord16X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackWord16X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackWord16X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackWord16X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackWord16X16# h
      sb = (word2Int# (word16ToWord# b0)) +# (word2Int# (word16ToWord# b1)) +# (word2Int# (word16ToWord# b2)) +# (word2Int# (word16ToWord# b3)) +# (word2Int# (word16ToWord# b4)) +# (word2Int# (word16ToWord# b5)) +# (word2Int# (word16ToWord# b6)) +# (word2Int# (word16ToWord# b7)) +# (word2Int# (word16ToWord# b8)) +# (word2Int# (word16ToWord# b9)) +# (word2Int# (word16ToWord# b10)) +# (word2Int# (word16ToWord# b11)) +# (word2Int# (word16ToWord# b12)) +# (word2Int# (word16ToWord# b13)) +# (word2Int# (word16ToWord# b14)) +# (word2Int# (word16ToWord# b15))
      si = (word2Int# (word16ToWord# c0)) +# (word2Int# (word16ToWord# c1)) +# (word2Int# (word16ToWord# c2)) +# (word2Int# (word16ToWord# c3)) +# (word2Int# (word16ToWord# c4)) +# (word2Int# (word16ToWord# c5)) +# (word2Int# (word16ToWord# c6)) +# (word2Int# (word16ToWord# c7)) +# (word2Int# (word16ToWord# c8)) +# (word2Int# (word16ToWord# c9)) +# (word2Int# (word16ToWord# c10)) +# (word2Int# (word16ToWord# c11)) +# (word2Int# (word16ToWord# c12)) +# (word2Int# (word16ToWord# c13)) +# (word2Int# (word16ToWord# c14)) +# (word2Int# (word16ToWord# c15))
      sp = (word2Int# (word16ToWord# p0)) +# (word2Int# (word16ToWord# p1)) +# (word2Int# (word16ToWord# p2)) +# (word2Int# (word16ToWord# p3)) +# (word2Int# (word16ToWord# p4)) +# (word2Int# (word16ToWord# p5)) +# (word2Int# (word16ToWord# p6)) +# (word2Int# (word16ToWord# p7)) +# (word2Int# (word16ToWord# p8)) +# (word2Int# (word16ToWord# p9)) +# (word2Int# (word16ToWord# p10)) +# (word2Int# (word16ToWord# p11)) +# (word2Int# (word16ToWord# p12)) +# (word2Int# (word16ToWord# p13)) +# (word2Int# (word16ToWord# p14)) +# (word2Int# (word16ToWord# p15))
      sh = (word2Int# (word16ToWord# h0)) +# (word2Int# (word16ToWord# h1)) +# (word2Int# (word16ToWord# h2)) +# (word2Int# (word16ToWord# h3)) +# (word2Int# (word16ToWord# h4)) +# (word2Int# (word16ToWord# h5)) +# (word2Int# (word16ToWord# h6)) +# (word2Int# (word16ToWord# h7)) +# (word2Int# (word16ToWord# h8)) +# (word2Int# (word16ToWord# h9)) +# (word2Int# (word16ToWord# h10)) +# (word2Int# (word16ToWord# h11)) +# (word2Int# (word16ToWord# h12)) +# (word2Int# (word16ToWord# h13)) +# (word2Int# (word16ToWord# h14)) +# (word2Int# (word16ToWord# h15))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord32X8 #-}
obsWord32X8 :: Int# -> Int#
obsWord32X8 n =
  let b = broadcastWord32X8# (wordToWord32# (int2Word# (n)))
      c = insertWord32X8# b (wordToWord32# (int2Word# ((n +# 1#)))) 3#
      p = packWord32X8# (# wordToWord32# (int2Word# (n)), wordToWord32# (int2Word# ((n +# 1#))), wordToWord32# (int2Word# ((n +# 2#))), wordToWord32# (int2Word# ((n +# 3#))), wordToWord32# (int2Word# ((n +# 4#))), wordToWord32# (int2Word# ((n +# 5#))), wordToWord32# (int2Word# ((n +# 6#))), wordToWord32# (int2Word# ((n +# 7#))) #)
      h = shuffleWord32X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackWord32X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackWord32X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackWord32X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackWord32X8# h
      sb = (word2Int# (word32ToWord# b0)) +# (word2Int# (word32ToWord# b1)) +# (word2Int# (word32ToWord# b2)) +# (word2Int# (word32ToWord# b3)) +# (word2Int# (word32ToWord# b4)) +# (word2Int# (word32ToWord# b5)) +# (word2Int# (word32ToWord# b6)) +# (word2Int# (word32ToWord# b7))
      si = (word2Int# (word32ToWord# c0)) +# (word2Int# (word32ToWord# c1)) +# (word2Int# (word32ToWord# c2)) +# (word2Int# (word32ToWord# c3)) +# (word2Int# (word32ToWord# c4)) +# (word2Int# (word32ToWord# c5)) +# (word2Int# (word32ToWord# c6)) +# (word2Int# (word32ToWord# c7))
      sp = (word2Int# (word32ToWord# p0)) +# (word2Int# (word32ToWord# p1)) +# (word2Int# (word32ToWord# p2)) +# (word2Int# (word32ToWord# p3)) +# (word2Int# (word32ToWord# p4)) +# (word2Int# (word32ToWord# p5)) +# (word2Int# (word32ToWord# p6)) +# (word2Int# (word32ToWord# p7))
      sh = (word2Int# (word32ToWord# h0)) +# (word2Int# (word32ToWord# h1)) +# (word2Int# (word32ToWord# h2)) +# (word2Int# (word32ToWord# h3)) +# (word2Int# (word32ToWord# h4)) +# (word2Int# (word32ToWord# h5)) +# (word2Int# (word32ToWord# h6)) +# (word2Int# (word32ToWord# h7))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord64X4 #-}
obsWord64X4 :: Int# -> Int#
obsWord64X4 n =
  let b = broadcastWord64X4# (wordToWord64# (int2Word# (n)))
      c = insertWord64X4# b (wordToWord64# (int2Word# ((n +# 1#)))) 3#
      p = packWord64X4# (# wordToWord64# (int2Word# (n)), wordToWord64# (int2Word# ((n +# 1#))), wordToWord64# (int2Word# ((n +# 2#))), wordToWord64# (int2Word# ((n +# 3#))) #)
      h = shuffleWord64X4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackWord64X4# b
      (# c0, c1, c2, c3 #) = unpackWord64X4# c
      (# p0, p1, p2, p3 #) = unpackWord64X4# p
      (# h0, h1, h2, h3 #) = unpackWord64X4# h
      sb = (word2Int# (word64ToWord# b0)) +# (word2Int# (word64ToWord# b1)) +# (word2Int# (word64ToWord# b2)) +# (word2Int# (word64ToWord# b3))
      si = (word2Int# (word64ToWord# c0)) +# (word2Int# (word64ToWord# c1)) +# (word2Int# (word64ToWord# c2)) +# (word2Int# (word64ToWord# c3))
      sp = (word2Int# (word64ToWord# p0)) +# (word2Int# (word64ToWord# p1)) +# (word2Int# (word64ToWord# p2)) +# (word2Int# (word64ToWord# p3))
      sh = (word2Int# (word64ToWord# h0)) +# (word2Int# (word64ToWord# h1)) +# (word2Int# (word64ToWord# h2)) +# (word2Int# (word64ToWord# h3))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord8X64 #-}
obsWord8X64 :: Int# -> Int#
obsWord8X64 n =
  let b = broadcastWord8X64# (wordToWord8# (int2Word# (n)))
      c = insertWord8X64# b (wordToWord8# (int2Word# ((n +# 1#)))) 3#
      p = packWord8X64# (# wordToWord8# (int2Word# (n)), wordToWord8# (int2Word# ((n +# 1#))), wordToWord8# (int2Word# ((n +# 2#))), wordToWord8# (int2Word# ((n +# 3#))), wordToWord8# (int2Word# ((n +# 4#))), wordToWord8# (int2Word# ((n +# 5#))), wordToWord8# (int2Word# ((n +# 6#))), wordToWord8# (int2Word# ((n +# 7#))), wordToWord8# (int2Word# ((n +# 8#))), wordToWord8# (int2Word# ((n +# 9#))), wordToWord8# (int2Word# ((n +# 10#))), wordToWord8# (int2Word# ((n +# 11#))), wordToWord8# (int2Word# ((n +# 12#))), wordToWord8# (int2Word# ((n +# 13#))), wordToWord8# (int2Word# ((n +# 14#))), wordToWord8# (int2Word# ((n +# 15#))), wordToWord8# (int2Word# ((n +# 16#))), wordToWord8# (int2Word# ((n +# 17#))), wordToWord8# (int2Word# ((n +# 18#))), wordToWord8# (int2Word# ((n +# 19#))), wordToWord8# (int2Word# ((n +# 20#))), wordToWord8# (int2Word# ((n +# 21#))), wordToWord8# (int2Word# ((n +# 22#))), wordToWord8# (int2Word# ((n +# 23#))), wordToWord8# (int2Word# ((n +# 24#))), wordToWord8# (int2Word# ((n +# 25#))), wordToWord8# (int2Word# ((n +# 26#))), wordToWord8# (int2Word# ((n +# 27#))), wordToWord8# (int2Word# ((n +# 28#))), wordToWord8# (int2Word# ((n +# 29#))), wordToWord8# (int2Word# ((n +# 30#))), wordToWord8# (int2Word# ((n +# 31#))), wordToWord8# (int2Word# ((n +# 32#))), wordToWord8# (int2Word# ((n +# 33#))), wordToWord8# (int2Word# ((n +# 34#))), wordToWord8# (int2Word# ((n +# 35#))), wordToWord8# (int2Word# ((n +# 36#))), wordToWord8# (int2Word# ((n +# 37#))), wordToWord8# (int2Word# ((n +# 38#))), wordToWord8# (int2Word# ((n +# 39#))), wordToWord8# (int2Word# ((n +# 40#))), wordToWord8# (int2Word# ((n +# 41#))), wordToWord8# (int2Word# ((n +# 42#))), wordToWord8# (int2Word# ((n +# 43#))), wordToWord8# (int2Word# ((n +# 44#))), wordToWord8# (int2Word# ((n +# 45#))), wordToWord8# (int2Word# ((n +# 46#))), wordToWord8# (int2Word# ((n +# 47#))), wordToWord8# (int2Word# ((n +# 48#))), wordToWord8# (int2Word# ((n +# 49#))), wordToWord8# (int2Word# ((n +# 50#))), wordToWord8# (int2Word# ((n +# 51#))), wordToWord8# (int2Word# ((n +# 52#))), wordToWord8# (int2Word# ((n +# 53#))), wordToWord8# (int2Word# ((n +# 54#))), wordToWord8# (int2Word# ((n +# 55#))), wordToWord8# (int2Word# ((n +# 56#))), wordToWord8# (int2Word# ((n +# 57#))), wordToWord8# (int2Word# ((n +# 58#))), wordToWord8# (int2Word# ((n +# 59#))), wordToWord8# (int2Word# ((n +# 60#))), wordToWord8# (int2Word# ((n +# 61#))), wordToWord8# (int2Word# ((n +# 62#))), wordToWord8# (int2Word# ((n +# 63#))) #)
      h = shuffleWord8X64# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63#, 65#, 67#, 69#, 71#, 73#, 75#, 77#, 79#, 81#, 83#, 85#, 87#, 89#, 91#, 93#, 95#, 97#, 99#, 101#, 103#, 105#, 107#, 109#, 111#, 113#, 115#, 117#, 119#, 121#, 123#, 125#, 127# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31, b32, b33, b34, b35, b36, b37, b38, b39, b40, b41, b42, b43, b44, b45, b46, b47, b48, b49, b50, b51, b52, b53, b54, b55, b56, b57, b58, b59, b60, b61, b62, b63 #) = unpackWord8X64# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31, c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47, c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63 #) = unpackWord8X64# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33, p34, p35, p36, p37, p38, p39, p40, p41, p42, p43, p44, p45, p46, p47, p48, p49, p50, p51, p52, p53, p54, p55, p56, p57, p58, p59, p60, p61, p62, p63 #) = unpackWord8X64# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31, h32, h33, h34, h35, h36, h37, h38, h39, h40, h41, h42, h43, h44, h45, h46, h47, h48, h49, h50, h51, h52, h53, h54, h55, h56, h57, h58, h59, h60, h61, h62, h63 #) = unpackWord8X64# h
      sb = (word2Int# (word8ToWord# b0)) +# (word2Int# (word8ToWord# b1)) +# (word2Int# (word8ToWord# b2)) +# (word2Int# (word8ToWord# b3)) +# (word2Int# (word8ToWord# b4)) +# (word2Int# (word8ToWord# b5)) +# (word2Int# (word8ToWord# b6)) +# (word2Int# (word8ToWord# b7)) +# (word2Int# (word8ToWord# b8)) +# (word2Int# (word8ToWord# b9)) +# (word2Int# (word8ToWord# b10)) +# (word2Int# (word8ToWord# b11)) +# (word2Int# (word8ToWord# b12)) +# (word2Int# (word8ToWord# b13)) +# (word2Int# (word8ToWord# b14)) +# (word2Int# (word8ToWord# b15)) +# (word2Int# (word8ToWord# b16)) +# (word2Int# (word8ToWord# b17)) +# (word2Int# (word8ToWord# b18)) +# (word2Int# (word8ToWord# b19)) +# (word2Int# (word8ToWord# b20)) +# (word2Int# (word8ToWord# b21)) +# (word2Int# (word8ToWord# b22)) +# (word2Int# (word8ToWord# b23)) +# (word2Int# (word8ToWord# b24)) +# (word2Int# (word8ToWord# b25)) +# (word2Int# (word8ToWord# b26)) +# (word2Int# (word8ToWord# b27)) +# (word2Int# (word8ToWord# b28)) +# (word2Int# (word8ToWord# b29)) +# (word2Int# (word8ToWord# b30)) +# (word2Int# (word8ToWord# b31)) +# (word2Int# (word8ToWord# b32)) +# (word2Int# (word8ToWord# b33)) +# (word2Int# (word8ToWord# b34)) +# (word2Int# (word8ToWord# b35)) +# (word2Int# (word8ToWord# b36)) +# (word2Int# (word8ToWord# b37)) +# (word2Int# (word8ToWord# b38)) +# (word2Int# (word8ToWord# b39)) +# (word2Int# (word8ToWord# b40)) +# (word2Int# (word8ToWord# b41)) +# (word2Int# (word8ToWord# b42)) +# (word2Int# (word8ToWord# b43)) +# (word2Int# (word8ToWord# b44)) +# (word2Int# (word8ToWord# b45)) +# (word2Int# (word8ToWord# b46)) +# (word2Int# (word8ToWord# b47)) +# (word2Int# (word8ToWord# b48)) +# (word2Int# (word8ToWord# b49)) +# (word2Int# (word8ToWord# b50)) +# (word2Int# (word8ToWord# b51)) +# (word2Int# (word8ToWord# b52)) +# (word2Int# (word8ToWord# b53)) +# (word2Int# (word8ToWord# b54)) +# (word2Int# (word8ToWord# b55)) +# (word2Int# (word8ToWord# b56)) +# (word2Int# (word8ToWord# b57)) +# (word2Int# (word8ToWord# b58)) +# (word2Int# (word8ToWord# b59)) +# (word2Int# (word8ToWord# b60)) +# (word2Int# (word8ToWord# b61)) +# (word2Int# (word8ToWord# b62)) +# (word2Int# (word8ToWord# b63))
      si = (word2Int# (word8ToWord# c0)) +# (word2Int# (word8ToWord# c1)) +# (word2Int# (word8ToWord# c2)) +# (word2Int# (word8ToWord# c3)) +# (word2Int# (word8ToWord# c4)) +# (word2Int# (word8ToWord# c5)) +# (word2Int# (word8ToWord# c6)) +# (word2Int# (word8ToWord# c7)) +# (word2Int# (word8ToWord# c8)) +# (word2Int# (word8ToWord# c9)) +# (word2Int# (word8ToWord# c10)) +# (word2Int# (word8ToWord# c11)) +# (word2Int# (word8ToWord# c12)) +# (word2Int# (word8ToWord# c13)) +# (word2Int# (word8ToWord# c14)) +# (word2Int# (word8ToWord# c15)) +# (word2Int# (word8ToWord# c16)) +# (word2Int# (word8ToWord# c17)) +# (word2Int# (word8ToWord# c18)) +# (word2Int# (word8ToWord# c19)) +# (word2Int# (word8ToWord# c20)) +# (word2Int# (word8ToWord# c21)) +# (word2Int# (word8ToWord# c22)) +# (word2Int# (word8ToWord# c23)) +# (word2Int# (word8ToWord# c24)) +# (word2Int# (word8ToWord# c25)) +# (word2Int# (word8ToWord# c26)) +# (word2Int# (word8ToWord# c27)) +# (word2Int# (word8ToWord# c28)) +# (word2Int# (word8ToWord# c29)) +# (word2Int# (word8ToWord# c30)) +# (word2Int# (word8ToWord# c31)) +# (word2Int# (word8ToWord# c32)) +# (word2Int# (word8ToWord# c33)) +# (word2Int# (word8ToWord# c34)) +# (word2Int# (word8ToWord# c35)) +# (word2Int# (word8ToWord# c36)) +# (word2Int# (word8ToWord# c37)) +# (word2Int# (word8ToWord# c38)) +# (word2Int# (word8ToWord# c39)) +# (word2Int# (word8ToWord# c40)) +# (word2Int# (word8ToWord# c41)) +# (word2Int# (word8ToWord# c42)) +# (word2Int# (word8ToWord# c43)) +# (word2Int# (word8ToWord# c44)) +# (word2Int# (word8ToWord# c45)) +# (word2Int# (word8ToWord# c46)) +# (word2Int# (word8ToWord# c47)) +# (word2Int# (word8ToWord# c48)) +# (word2Int# (word8ToWord# c49)) +# (word2Int# (word8ToWord# c50)) +# (word2Int# (word8ToWord# c51)) +# (word2Int# (word8ToWord# c52)) +# (word2Int# (word8ToWord# c53)) +# (word2Int# (word8ToWord# c54)) +# (word2Int# (word8ToWord# c55)) +# (word2Int# (word8ToWord# c56)) +# (word2Int# (word8ToWord# c57)) +# (word2Int# (word8ToWord# c58)) +# (word2Int# (word8ToWord# c59)) +# (word2Int# (word8ToWord# c60)) +# (word2Int# (word8ToWord# c61)) +# (word2Int# (word8ToWord# c62)) +# (word2Int# (word8ToWord# c63))
      sp = (word2Int# (word8ToWord# p0)) +# (word2Int# (word8ToWord# p1)) +# (word2Int# (word8ToWord# p2)) +# (word2Int# (word8ToWord# p3)) +# (word2Int# (word8ToWord# p4)) +# (word2Int# (word8ToWord# p5)) +# (word2Int# (word8ToWord# p6)) +# (word2Int# (word8ToWord# p7)) +# (word2Int# (word8ToWord# p8)) +# (word2Int# (word8ToWord# p9)) +# (word2Int# (word8ToWord# p10)) +# (word2Int# (word8ToWord# p11)) +# (word2Int# (word8ToWord# p12)) +# (word2Int# (word8ToWord# p13)) +# (word2Int# (word8ToWord# p14)) +# (word2Int# (word8ToWord# p15)) +# (word2Int# (word8ToWord# p16)) +# (word2Int# (word8ToWord# p17)) +# (word2Int# (word8ToWord# p18)) +# (word2Int# (word8ToWord# p19)) +# (word2Int# (word8ToWord# p20)) +# (word2Int# (word8ToWord# p21)) +# (word2Int# (word8ToWord# p22)) +# (word2Int# (word8ToWord# p23)) +# (word2Int# (word8ToWord# p24)) +# (word2Int# (word8ToWord# p25)) +# (word2Int# (word8ToWord# p26)) +# (word2Int# (word8ToWord# p27)) +# (word2Int# (word8ToWord# p28)) +# (word2Int# (word8ToWord# p29)) +# (word2Int# (word8ToWord# p30)) +# (word2Int# (word8ToWord# p31)) +# (word2Int# (word8ToWord# p32)) +# (word2Int# (word8ToWord# p33)) +# (word2Int# (word8ToWord# p34)) +# (word2Int# (word8ToWord# p35)) +# (word2Int# (word8ToWord# p36)) +# (word2Int# (word8ToWord# p37)) +# (word2Int# (word8ToWord# p38)) +# (word2Int# (word8ToWord# p39)) +# (word2Int# (word8ToWord# p40)) +# (word2Int# (word8ToWord# p41)) +# (word2Int# (word8ToWord# p42)) +# (word2Int# (word8ToWord# p43)) +# (word2Int# (word8ToWord# p44)) +# (word2Int# (word8ToWord# p45)) +# (word2Int# (word8ToWord# p46)) +# (word2Int# (word8ToWord# p47)) +# (word2Int# (word8ToWord# p48)) +# (word2Int# (word8ToWord# p49)) +# (word2Int# (word8ToWord# p50)) +# (word2Int# (word8ToWord# p51)) +# (word2Int# (word8ToWord# p52)) +# (word2Int# (word8ToWord# p53)) +# (word2Int# (word8ToWord# p54)) +# (word2Int# (word8ToWord# p55)) +# (word2Int# (word8ToWord# p56)) +# (word2Int# (word8ToWord# p57)) +# (word2Int# (word8ToWord# p58)) +# (word2Int# (word8ToWord# p59)) +# (word2Int# (word8ToWord# p60)) +# (word2Int# (word8ToWord# p61)) +# (word2Int# (word8ToWord# p62)) +# (word2Int# (word8ToWord# p63))
      sh = (word2Int# (word8ToWord# h0)) +# (word2Int# (word8ToWord# h1)) +# (word2Int# (word8ToWord# h2)) +# (word2Int# (word8ToWord# h3)) +# (word2Int# (word8ToWord# h4)) +# (word2Int# (word8ToWord# h5)) +# (word2Int# (word8ToWord# h6)) +# (word2Int# (word8ToWord# h7)) +# (word2Int# (word8ToWord# h8)) +# (word2Int# (word8ToWord# h9)) +# (word2Int# (word8ToWord# h10)) +# (word2Int# (word8ToWord# h11)) +# (word2Int# (word8ToWord# h12)) +# (word2Int# (word8ToWord# h13)) +# (word2Int# (word8ToWord# h14)) +# (word2Int# (word8ToWord# h15)) +# (word2Int# (word8ToWord# h16)) +# (word2Int# (word8ToWord# h17)) +# (word2Int# (word8ToWord# h18)) +# (word2Int# (word8ToWord# h19)) +# (word2Int# (word8ToWord# h20)) +# (word2Int# (word8ToWord# h21)) +# (word2Int# (word8ToWord# h22)) +# (word2Int# (word8ToWord# h23)) +# (word2Int# (word8ToWord# h24)) +# (word2Int# (word8ToWord# h25)) +# (word2Int# (word8ToWord# h26)) +# (word2Int# (word8ToWord# h27)) +# (word2Int# (word8ToWord# h28)) +# (word2Int# (word8ToWord# h29)) +# (word2Int# (word8ToWord# h30)) +# (word2Int# (word8ToWord# h31)) +# (word2Int# (word8ToWord# h32)) +# (word2Int# (word8ToWord# h33)) +# (word2Int# (word8ToWord# h34)) +# (word2Int# (word8ToWord# h35)) +# (word2Int# (word8ToWord# h36)) +# (word2Int# (word8ToWord# h37)) +# (word2Int# (word8ToWord# h38)) +# (word2Int# (word8ToWord# h39)) +# (word2Int# (word8ToWord# h40)) +# (word2Int# (word8ToWord# h41)) +# (word2Int# (word8ToWord# h42)) +# (word2Int# (word8ToWord# h43)) +# (word2Int# (word8ToWord# h44)) +# (word2Int# (word8ToWord# h45)) +# (word2Int# (word8ToWord# h46)) +# (word2Int# (word8ToWord# h47)) +# (word2Int# (word8ToWord# h48)) +# (word2Int# (word8ToWord# h49)) +# (word2Int# (word8ToWord# h50)) +# (word2Int# (word8ToWord# h51)) +# (word2Int# (word8ToWord# h52)) +# (word2Int# (word8ToWord# h53)) +# (word2Int# (word8ToWord# h54)) +# (word2Int# (word8ToWord# h55)) +# (word2Int# (word8ToWord# h56)) +# (word2Int# (word8ToWord# h57)) +# (word2Int# (word8ToWord# h58)) +# (word2Int# (word8ToWord# h59)) +# (word2Int# (word8ToWord# h60)) +# (word2Int# (word8ToWord# h61)) +# (word2Int# (word8ToWord# h62)) +# (word2Int# (word8ToWord# h63))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord16X32 #-}
obsWord16X32 :: Int# -> Int#
obsWord16X32 n =
  let b = broadcastWord16X32# (wordToWord16# (int2Word# (n)))
      c = insertWord16X32# b (wordToWord16# (int2Word# ((n +# 1#)))) 3#
      p = packWord16X32# (# wordToWord16# (int2Word# (n)), wordToWord16# (int2Word# ((n +# 1#))), wordToWord16# (int2Word# ((n +# 2#))), wordToWord16# (int2Word# ((n +# 3#))), wordToWord16# (int2Word# ((n +# 4#))), wordToWord16# (int2Word# ((n +# 5#))), wordToWord16# (int2Word# ((n +# 6#))), wordToWord16# (int2Word# ((n +# 7#))), wordToWord16# (int2Word# ((n +# 8#))), wordToWord16# (int2Word# ((n +# 9#))), wordToWord16# (int2Word# ((n +# 10#))), wordToWord16# (int2Word# ((n +# 11#))), wordToWord16# (int2Word# ((n +# 12#))), wordToWord16# (int2Word# ((n +# 13#))), wordToWord16# (int2Word# ((n +# 14#))), wordToWord16# (int2Word# ((n +# 15#))), wordToWord16# (int2Word# ((n +# 16#))), wordToWord16# (int2Word# ((n +# 17#))), wordToWord16# (int2Word# ((n +# 18#))), wordToWord16# (int2Word# ((n +# 19#))), wordToWord16# (int2Word# ((n +# 20#))), wordToWord16# (int2Word# ((n +# 21#))), wordToWord16# (int2Word# ((n +# 22#))), wordToWord16# (int2Word# ((n +# 23#))), wordToWord16# (int2Word# ((n +# 24#))), wordToWord16# (int2Word# ((n +# 25#))), wordToWord16# (int2Word# ((n +# 26#))), wordToWord16# (int2Word# ((n +# 27#))), wordToWord16# (int2Word# ((n +# 28#))), wordToWord16# (int2Word# ((n +# 29#))), wordToWord16# (int2Word# ((n +# 30#))), wordToWord16# (int2Word# ((n +# 31#))) #)
      h = shuffleWord16X32# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31#, 33#, 35#, 37#, 39#, 41#, 43#, 45#, 47#, 49#, 51#, 53#, 55#, 57#, 59#, 61#, 63# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15, b16, b17, b18, b19, b20, b21, b22, b23, b24, b25, b26, b27, b28, b29, b30, b31 #) = unpackWord16X32# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15, c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31 #) = unpackWord16X32# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31 #) = unpackWord16X32# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16, h17, h18, h19, h20, h21, h22, h23, h24, h25, h26, h27, h28, h29, h30, h31 #) = unpackWord16X32# h
      sb = (word2Int# (word16ToWord# b0)) +# (word2Int# (word16ToWord# b1)) +# (word2Int# (word16ToWord# b2)) +# (word2Int# (word16ToWord# b3)) +# (word2Int# (word16ToWord# b4)) +# (word2Int# (word16ToWord# b5)) +# (word2Int# (word16ToWord# b6)) +# (word2Int# (word16ToWord# b7)) +# (word2Int# (word16ToWord# b8)) +# (word2Int# (word16ToWord# b9)) +# (word2Int# (word16ToWord# b10)) +# (word2Int# (word16ToWord# b11)) +# (word2Int# (word16ToWord# b12)) +# (word2Int# (word16ToWord# b13)) +# (word2Int# (word16ToWord# b14)) +# (word2Int# (word16ToWord# b15)) +# (word2Int# (word16ToWord# b16)) +# (word2Int# (word16ToWord# b17)) +# (word2Int# (word16ToWord# b18)) +# (word2Int# (word16ToWord# b19)) +# (word2Int# (word16ToWord# b20)) +# (word2Int# (word16ToWord# b21)) +# (word2Int# (word16ToWord# b22)) +# (word2Int# (word16ToWord# b23)) +# (word2Int# (word16ToWord# b24)) +# (word2Int# (word16ToWord# b25)) +# (word2Int# (word16ToWord# b26)) +# (word2Int# (word16ToWord# b27)) +# (word2Int# (word16ToWord# b28)) +# (word2Int# (word16ToWord# b29)) +# (word2Int# (word16ToWord# b30)) +# (word2Int# (word16ToWord# b31))
      si = (word2Int# (word16ToWord# c0)) +# (word2Int# (word16ToWord# c1)) +# (word2Int# (word16ToWord# c2)) +# (word2Int# (word16ToWord# c3)) +# (word2Int# (word16ToWord# c4)) +# (word2Int# (word16ToWord# c5)) +# (word2Int# (word16ToWord# c6)) +# (word2Int# (word16ToWord# c7)) +# (word2Int# (word16ToWord# c8)) +# (word2Int# (word16ToWord# c9)) +# (word2Int# (word16ToWord# c10)) +# (word2Int# (word16ToWord# c11)) +# (word2Int# (word16ToWord# c12)) +# (word2Int# (word16ToWord# c13)) +# (word2Int# (word16ToWord# c14)) +# (word2Int# (word16ToWord# c15)) +# (word2Int# (word16ToWord# c16)) +# (word2Int# (word16ToWord# c17)) +# (word2Int# (word16ToWord# c18)) +# (word2Int# (word16ToWord# c19)) +# (word2Int# (word16ToWord# c20)) +# (word2Int# (word16ToWord# c21)) +# (word2Int# (word16ToWord# c22)) +# (word2Int# (word16ToWord# c23)) +# (word2Int# (word16ToWord# c24)) +# (word2Int# (word16ToWord# c25)) +# (word2Int# (word16ToWord# c26)) +# (word2Int# (word16ToWord# c27)) +# (word2Int# (word16ToWord# c28)) +# (word2Int# (word16ToWord# c29)) +# (word2Int# (word16ToWord# c30)) +# (word2Int# (word16ToWord# c31))
      sp = (word2Int# (word16ToWord# p0)) +# (word2Int# (word16ToWord# p1)) +# (word2Int# (word16ToWord# p2)) +# (word2Int# (word16ToWord# p3)) +# (word2Int# (word16ToWord# p4)) +# (word2Int# (word16ToWord# p5)) +# (word2Int# (word16ToWord# p6)) +# (word2Int# (word16ToWord# p7)) +# (word2Int# (word16ToWord# p8)) +# (word2Int# (word16ToWord# p9)) +# (word2Int# (word16ToWord# p10)) +# (word2Int# (word16ToWord# p11)) +# (word2Int# (word16ToWord# p12)) +# (word2Int# (word16ToWord# p13)) +# (word2Int# (word16ToWord# p14)) +# (word2Int# (word16ToWord# p15)) +# (word2Int# (word16ToWord# p16)) +# (word2Int# (word16ToWord# p17)) +# (word2Int# (word16ToWord# p18)) +# (word2Int# (word16ToWord# p19)) +# (word2Int# (word16ToWord# p20)) +# (word2Int# (word16ToWord# p21)) +# (word2Int# (word16ToWord# p22)) +# (word2Int# (word16ToWord# p23)) +# (word2Int# (word16ToWord# p24)) +# (word2Int# (word16ToWord# p25)) +# (word2Int# (word16ToWord# p26)) +# (word2Int# (word16ToWord# p27)) +# (word2Int# (word16ToWord# p28)) +# (word2Int# (word16ToWord# p29)) +# (word2Int# (word16ToWord# p30)) +# (word2Int# (word16ToWord# p31))
      sh = (word2Int# (word16ToWord# h0)) +# (word2Int# (word16ToWord# h1)) +# (word2Int# (word16ToWord# h2)) +# (word2Int# (word16ToWord# h3)) +# (word2Int# (word16ToWord# h4)) +# (word2Int# (word16ToWord# h5)) +# (word2Int# (word16ToWord# h6)) +# (word2Int# (word16ToWord# h7)) +# (word2Int# (word16ToWord# h8)) +# (word2Int# (word16ToWord# h9)) +# (word2Int# (word16ToWord# h10)) +# (word2Int# (word16ToWord# h11)) +# (word2Int# (word16ToWord# h12)) +# (word2Int# (word16ToWord# h13)) +# (word2Int# (word16ToWord# h14)) +# (word2Int# (word16ToWord# h15)) +# (word2Int# (word16ToWord# h16)) +# (word2Int# (word16ToWord# h17)) +# (word2Int# (word16ToWord# h18)) +# (word2Int# (word16ToWord# h19)) +# (word2Int# (word16ToWord# h20)) +# (word2Int# (word16ToWord# h21)) +# (word2Int# (word16ToWord# h22)) +# (word2Int# (word16ToWord# h23)) +# (word2Int# (word16ToWord# h24)) +# (word2Int# (word16ToWord# h25)) +# (word2Int# (word16ToWord# h26)) +# (word2Int# (word16ToWord# h27)) +# (word2Int# (word16ToWord# h28)) +# (word2Int# (word16ToWord# h29)) +# (word2Int# (word16ToWord# h30)) +# (word2Int# (word16ToWord# h31))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord32X16 #-}
obsWord32X16 :: Int# -> Int#
obsWord32X16 n =
  let b = broadcastWord32X16# (wordToWord32# (int2Word# (n)))
      c = insertWord32X16# b (wordToWord32# (int2Word# ((n +# 1#)))) 3#
      p = packWord32X16# (# wordToWord32# (int2Word# (n)), wordToWord32# (int2Word# ((n +# 1#))), wordToWord32# (int2Word# ((n +# 2#))), wordToWord32# (int2Word# ((n +# 3#))), wordToWord32# (int2Word# ((n +# 4#))), wordToWord32# (int2Word# ((n +# 5#))), wordToWord32# (int2Word# ((n +# 6#))), wordToWord32# (int2Word# ((n +# 7#))), wordToWord32# (int2Word# ((n +# 8#))), wordToWord32# (int2Word# ((n +# 9#))), wordToWord32# (int2Word# ((n +# 10#))), wordToWord32# (int2Word# ((n +# 11#))), wordToWord32# (int2Word# ((n +# 12#))), wordToWord32# (int2Word# ((n +# 13#))), wordToWord32# (int2Word# ((n +# 14#))), wordToWord32# (int2Word# ((n +# 15#))) #)
      h = shuffleWord32X16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackWord32X16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackWord32X16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackWord32X16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackWord32X16# h
      sb = (word2Int# (word32ToWord# b0)) +# (word2Int# (word32ToWord# b1)) +# (word2Int# (word32ToWord# b2)) +# (word2Int# (word32ToWord# b3)) +# (word2Int# (word32ToWord# b4)) +# (word2Int# (word32ToWord# b5)) +# (word2Int# (word32ToWord# b6)) +# (word2Int# (word32ToWord# b7)) +# (word2Int# (word32ToWord# b8)) +# (word2Int# (word32ToWord# b9)) +# (word2Int# (word32ToWord# b10)) +# (word2Int# (word32ToWord# b11)) +# (word2Int# (word32ToWord# b12)) +# (word2Int# (word32ToWord# b13)) +# (word2Int# (word32ToWord# b14)) +# (word2Int# (word32ToWord# b15))
      si = (word2Int# (word32ToWord# c0)) +# (word2Int# (word32ToWord# c1)) +# (word2Int# (word32ToWord# c2)) +# (word2Int# (word32ToWord# c3)) +# (word2Int# (word32ToWord# c4)) +# (word2Int# (word32ToWord# c5)) +# (word2Int# (word32ToWord# c6)) +# (word2Int# (word32ToWord# c7)) +# (word2Int# (word32ToWord# c8)) +# (word2Int# (word32ToWord# c9)) +# (word2Int# (word32ToWord# c10)) +# (word2Int# (word32ToWord# c11)) +# (word2Int# (word32ToWord# c12)) +# (word2Int# (word32ToWord# c13)) +# (word2Int# (word32ToWord# c14)) +# (word2Int# (word32ToWord# c15))
      sp = (word2Int# (word32ToWord# p0)) +# (word2Int# (word32ToWord# p1)) +# (word2Int# (word32ToWord# p2)) +# (word2Int# (word32ToWord# p3)) +# (word2Int# (word32ToWord# p4)) +# (word2Int# (word32ToWord# p5)) +# (word2Int# (word32ToWord# p6)) +# (word2Int# (word32ToWord# p7)) +# (word2Int# (word32ToWord# p8)) +# (word2Int# (word32ToWord# p9)) +# (word2Int# (word32ToWord# p10)) +# (word2Int# (word32ToWord# p11)) +# (word2Int# (word32ToWord# p12)) +# (word2Int# (word32ToWord# p13)) +# (word2Int# (word32ToWord# p14)) +# (word2Int# (word32ToWord# p15))
      sh = (word2Int# (word32ToWord# h0)) +# (word2Int# (word32ToWord# h1)) +# (word2Int# (word32ToWord# h2)) +# (word2Int# (word32ToWord# h3)) +# (word2Int# (word32ToWord# h4)) +# (word2Int# (word32ToWord# h5)) +# (word2Int# (word32ToWord# h6)) +# (word2Int# (word32ToWord# h7)) +# (word2Int# (word32ToWord# h8)) +# (word2Int# (word32ToWord# h9)) +# (word2Int# (word32ToWord# h10)) +# (word2Int# (word32ToWord# h11)) +# (word2Int# (word32ToWord# h12)) +# (word2Int# (word32ToWord# h13)) +# (word2Int# (word32ToWord# h14)) +# (word2Int# (word32ToWord# h15))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsWord64X8 #-}
obsWord64X8 :: Int# -> Int#
obsWord64X8 n =
  let b = broadcastWord64X8# (wordToWord64# (int2Word# (n)))
      c = insertWord64X8# b (wordToWord64# (int2Word# ((n +# 1#)))) 3#
      p = packWord64X8# (# wordToWord64# (int2Word# (n)), wordToWord64# (int2Word# ((n +# 1#))), wordToWord64# (int2Word# ((n +# 2#))), wordToWord64# (int2Word# ((n +# 3#))), wordToWord64# (int2Word# ((n +# 4#))), wordToWord64# (int2Word# ((n +# 5#))), wordToWord64# (int2Word# ((n +# 6#))), wordToWord64# (int2Word# ((n +# 7#))) #)
      h = shuffleWord64X8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackWord64X8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackWord64X8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackWord64X8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackWord64X8# h
      sb = (word2Int# (word64ToWord# b0)) +# (word2Int# (word64ToWord# b1)) +# (word2Int# (word64ToWord# b2)) +# (word2Int# (word64ToWord# b3)) +# (word2Int# (word64ToWord# b4)) +# (word2Int# (word64ToWord# b5)) +# (word2Int# (word64ToWord# b6)) +# (word2Int# (word64ToWord# b7))
      si = (word2Int# (word64ToWord# c0)) +# (word2Int# (word64ToWord# c1)) +# (word2Int# (word64ToWord# c2)) +# (word2Int# (word64ToWord# c3)) +# (word2Int# (word64ToWord# c4)) +# (word2Int# (word64ToWord# c5)) +# (word2Int# (word64ToWord# c6)) +# (word2Int# (word64ToWord# c7))
      sp = (word2Int# (word64ToWord# p0)) +# (word2Int# (word64ToWord# p1)) +# (word2Int# (word64ToWord# p2)) +# (word2Int# (word64ToWord# p3)) +# (word2Int# (word64ToWord# p4)) +# (word2Int# (word64ToWord# p5)) +# (word2Int# (word64ToWord# p6)) +# (word2Int# (word64ToWord# p7))
      sh = (word2Int# (word64ToWord# h0)) +# (word2Int# (word64ToWord# h1)) +# (word2Int# (word64ToWord# h2)) +# (word2Int# (word64ToWord# h3)) +# (word2Int# (word64ToWord# h4)) +# (word2Int# (word64ToWord# h5)) +# (word2Int# (word64ToWord# h6)) +# (word2Int# (word64ToWord# h7))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsFloatX4 #-}
obsFloatX4 :: Int# -> Int#
obsFloatX4 n =
  let b = broadcastFloatX4# (plusFloat# (int2Float# (n)) 0.5#)
      c = insertFloatX4# b (plusFloat# (int2Float# ((n +# 1#))) 0.5#) 3#
      p = packFloatX4# (# plusFloat# (int2Float# (n)) 0.5#, plusFloat# (int2Float# ((n +# 1#))) 0.5#, plusFloat# (int2Float# ((n +# 2#))) 0.5#, plusFloat# (int2Float# ((n +# 3#))) 0.5# #)
      h = shuffleFloatX4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackFloatX4# b
      (# c0, c1, c2, c3 #) = unpackFloatX4# c
      (# p0, p1, p2, p3 #) = unpackFloatX4# p
      (# h0, h1, h2, h3 #) = unpackFloatX4# h
      sb = float2Int# (plusFloat# (plusFloat# (plusFloat# (b0) (b1)) (b2)) (b3))
      si = float2Int# (plusFloat# (plusFloat# (plusFloat# (c0) (c1)) (c2)) (c3))
      sp = float2Int# (plusFloat# (plusFloat# (plusFloat# (p0) (p1)) (p2)) (p3))
      sh = float2Int# (plusFloat# (plusFloat# (plusFloat# (h0) (h1)) (h2)) (h3))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsDoubleX2 #-}
obsDoubleX2 :: Int# -> Int#
obsDoubleX2 n =
  let b = broadcastDoubleX2# ((+##) (int2Double# (n)) 0.5##)
      c = insertDoubleX2# b ((+##) (int2Double# ((n +# 1#))) 0.5##) 1#
      p = packDoubleX2# (# (+##) (int2Double# (n)) 0.5##, (+##) (int2Double# ((n +# 1#))) 0.5## #)
      h = shuffleDoubleX2# b p (# 1#, 3# #)
      (# b0, b1 #) = unpackDoubleX2# b
      (# c0, c1 #) = unpackDoubleX2# c
      (# p0, p1 #) = unpackDoubleX2# p
      (# h0, h1 #) = unpackDoubleX2# h
      sb = double2Int# ((+##) (b0) (b1))
      si = double2Int# ((+##) (c0) (c1))
      sp = double2Int# ((+##) (p0) (p1))
      sh = double2Int# ((+##) (h0) (h1))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsFloatX8 #-}
obsFloatX8 :: Int# -> Int#
obsFloatX8 n =
  let b = broadcastFloatX8# (plusFloat# (int2Float# (n)) 0.5#)
      c = insertFloatX8# b (plusFloat# (int2Float# ((n +# 1#))) 0.5#) 3#
      p = packFloatX8# (# plusFloat# (int2Float# (n)) 0.5#, plusFloat# (int2Float# ((n +# 1#))) 0.5#, plusFloat# (int2Float# ((n +# 2#))) 0.5#, plusFloat# (int2Float# ((n +# 3#))) 0.5#, plusFloat# (int2Float# ((n +# 4#))) 0.5#, plusFloat# (int2Float# ((n +# 5#))) 0.5#, plusFloat# (int2Float# ((n +# 6#))) 0.5#, plusFloat# (int2Float# ((n +# 7#))) 0.5# #)
      h = shuffleFloatX8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackFloatX8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackFloatX8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackFloatX8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackFloatX8# h
      sb = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (b0) (b1)) (b2)) (b3)) (b4)) (b5)) (b6)) (b7))
      si = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (c0) (c1)) (c2)) (c3)) (c4)) (c5)) (c6)) (c7))
      sp = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (p0) (p1)) (p2)) (p3)) (p4)) (p5)) (p6)) (p7))
      sh = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (h0) (h1)) (h2)) (h3)) (h4)) (h5)) (h6)) (h7))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsDoubleX4 #-}
obsDoubleX4 :: Int# -> Int#
obsDoubleX4 n =
  let b = broadcastDoubleX4# ((+##) (int2Double# (n)) 0.5##)
      c = insertDoubleX4# b ((+##) (int2Double# ((n +# 1#))) 0.5##) 3#
      p = packDoubleX4# (# (+##) (int2Double# (n)) 0.5##, (+##) (int2Double# ((n +# 1#))) 0.5##, (+##) (int2Double# ((n +# 2#))) 0.5##, (+##) (int2Double# ((n +# 3#))) 0.5## #)
      h = shuffleDoubleX4# b p (# 1#, 3#, 5#, 7# #)
      (# b0, b1, b2, b3 #) = unpackDoubleX4# b
      (# c0, c1, c2, c3 #) = unpackDoubleX4# c
      (# p0, p1, p2, p3 #) = unpackDoubleX4# p
      (# h0, h1, h2, h3 #) = unpackDoubleX4# h
      sb = double2Int# ((+##) ((+##) ((+##) (b0) (b1)) (b2)) (b3))
      si = double2Int# ((+##) ((+##) ((+##) (c0) (c1)) (c2)) (c3))
      sp = double2Int# ((+##) ((+##) ((+##) (p0) (p1)) (p2)) (p3))
      sh = double2Int# ((+##) ((+##) ((+##) (h0) (h1)) (h2)) (h3))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsFloatX16 #-}
obsFloatX16 :: Int# -> Int#
obsFloatX16 n =
  let b = broadcastFloatX16# (plusFloat# (int2Float# (n)) 0.5#)
      c = insertFloatX16# b (plusFloat# (int2Float# ((n +# 1#))) 0.5#) 3#
      p = packFloatX16# (# plusFloat# (int2Float# (n)) 0.5#, plusFloat# (int2Float# ((n +# 1#))) 0.5#, plusFloat# (int2Float# ((n +# 2#))) 0.5#, plusFloat# (int2Float# ((n +# 3#))) 0.5#, plusFloat# (int2Float# ((n +# 4#))) 0.5#, plusFloat# (int2Float# ((n +# 5#))) 0.5#, plusFloat# (int2Float# ((n +# 6#))) 0.5#, plusFloat# (int2Float# ((n +# 7#))) 0.5#, plusFloat# (int2Float# ((n +# 8#))) 0.5#, plusFloat# (int2Float# ((n +# 9#))) 0.5#, plusFloat# (int2Float# ((n +# 10#))) 0.5#, plusFloat# (int2Float# ((n +# 11#))) 0.5#, plusFloat# (int2Float# ((n +# 12#))) 0.5#, plusFloat# (int2Float# ((n +# 13#))) 0.5#, plusFloat# (int2Float# ((n +# 14#))) 0.5#, plusFloat# (int2Float# ((n +# 15#))) 0.5# #)
      h = shuffleFloatX16# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15#, 17#, 19#, 21#, 23#, 25#, 27#, 29#, 31# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7, b8, b9, b10, b11, b12, b13, b14, b15 #) = unpackFloatX16# b
      (# c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15 #) = unpackFloatX16# c
      (# p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, p10, p11, p12, p13, p14, p15 #) = unpackFloatX16# p
      (# h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15 #) = unpackFloatX16# h
      sb = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (b0) (b1)) (b2)) (b3)) (b4)) (b5)) (b6)) (b7)) (b8)) (b9)) (b10)) (b11)) (b12)) (b13)) (b14)) (b15))
      si = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (c0) (c1)) (c2)) (c3)) (c4)) (c5)) (c6)) (c7)) (c8)) (c9)) (c10)) (c11)) (c12)) (c13)) (c14)) (c15))
      sp = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (p0) (p1)) (p2)) (p3)) (p4)) (p5)) (p6)) (p7)) (p8)) (p9)) (p10)) (p11)) (p12)) (p13)) (p14)) (p15))
      sh = float2Int# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (plusFloat# (h0) (h1)) (h2)) (h3)) (h4)) (h5)) (h6)) (h7)) (h8)) (h9)) (h10)) (h11)) (h12)) (h13)) (h14)) (h15))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE obsDoubleX8 #-}
obsDoubleX8 :: Int# -> Int#
obsDoubleX8 n =
  let b = broadcastDoubleX8# ((+##) (int2Double# (n)) 0.5##)
      c = insertDoubleX8# b ((+##) (int2Double# ((n +# 1#))) 0.5##) 3#
      p = packDoubleX8# (# (+##) (int2Double# (n)) 0.5##, (+##) (int2Double# ((n +# 1#))) 0.5##, (+##) (int2Double# ((n +# 2#))) 0.5##, (+##) (int2Double# ((n +# 3#))) 0.5##, (+##) (int2Double# ((n +# 4#))) 0.5##, (+##) (int2Double# ((n +# 5#))) 0.5##, (+##) (int2Double# ((n +# 6#))) 0.5##, (+##) (int2Double# ((n +# 7#))) 0.5## #)
      h = shuffleDoubleX8# b p (# 1#, 3#, 5#, 7#, 9#, 11#, 13#, 15# #)
      (# b0, b1, b2, b3, b4, b5, b6, b7 #) = unpackDoubleX8# b
      (# c0, c1, c2, c3, c4, c5, c6, c7 #) = unpackDoubleX8# c
      (# p0, p1, p2, p3, p4, p5, p6, p7 #) = unpackDoubleX8# p
      (# h0, h1, h2, h3, h4, h5, h6, h7 #) = unpackDoubleX8# h
      sb = double2Int# ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) (b0) (b1)) (b2)) (b3)) (b4)) (b5)) (b6)) (b7))
      si = double2Int# ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) (c0) (c1)) (c2)) (c3)) (c4)) (c5)) (c6)) (c7))
      sp = double2Int# ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) (p0) (p1)) (p2)) (p3)) (p4)) (p5)) (p6)) (p7))
      sh = double2Int# ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) ((+##) (h0) (h1)) (h2)) (h3)) (h4)) (h5)) (h6)) (h7))
  in sb +# 3# *# si +# 5# *# sp +# 7# *# sh
{-# NOINLINE entry #-}
-- | Combined checksum over all 30 observers (febuild entry).
entry :: Int# -> Int#
entry n = (obsInt8X16 n) +# (obsInt16X8 n) +# (obsInt32X4 n) +# (obsInt64X2 n) +# (obsInt8X32 n) +# (obsInt16X16 n) +# (obsInt32X8 n) +# (obsInt64X4 n) +# (obsInt8X64 n) +# (obsInt16X32 n) +# (obsInt32X16 n) +# (obsInt64X8 n) +# (obsWord8X16 n) +# (obsWord16X8 n) +# (obsWord32X4 n) +# (obsWord64X2 n) +# (obsWord8X32 n) +# (obsWord16X16 n) +# (obsWord32X8 n) +# (obsWord64X4 n) +# (obsWord8X64 n) +# (obsWord16X32 n) +# (obsWord32X16 n) +# (obsWord64X8 n) +# (obsFloatX4 n) +# (obsDoubleX2 n) +# (obsFloatX8 n) +# (obsDoubleX4 n) +# (obsFloatX16 n) +# (obsDoubleX8 n)
