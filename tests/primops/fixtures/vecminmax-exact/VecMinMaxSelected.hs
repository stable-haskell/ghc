-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- MINMAX exact-acceptance fixture, lineage FP 01a13f53-cede (sources only,
-- coordinator runs the GHC/native legs). 60 NOINLINE workers cover every
-- concrete vector min/max name over all 30 shapes; each worker takes a
-- runtime case selector and a lane selector and applies the real vector
-- primop to packed vectors built from those selectors (never top-level
-- unlifted constants) so every primop application survives to JSTG.
--
-- Selection policy (frozen before capture; NOT the vecfmaminmax weighted
-- aggregate): selector s = lane*2 + kind selects one result lane as
-- bits-or-NaN. Kind 0 returns the lane result bits as Int#: integer lanes
-- sign/zero-extended scalars, float/double lanes raw IEEE bits with NaN
-- lanes mapped to the canonical NaN (exact comparison). Kind 1 returns the
-- NaN flag (float/double self-inequality; integer lanes 0). Integer shapes
-- use 4 cases, float/double shapes 8 cases incl. mixed-zero (both orders),
-- NaN-in-A, NaN-in-B, NaN-in-both, and infinities rows.
--
-- MINMAX-FP-001 (frozen, preserved exactly): either-operand-NaN -> NaN
-- (payload/sign classification-only); mixed +0/-0 -> -0 bits for min, +0
-- bits for max; otherwise exact smaller/larger finite/infinite bits; ties
-- select the shared value. No native-vector-parity claim is made here:
-- float vector min/max are backend-undefined for signed-zero/NaN inputs,
-- so edge rows are target-defined legs. Independent predeclared scalar
-- expectations live in VecMinMaxExactCheck.java, emitted from the same case
-- table as this file (shared by construction; the independent leg is the
-- scalar expectation path versus the vector primop path). STRUCT
-- pack/unpack and the producer route are integrator execution deps.
module VecMinMaxSelected (entry, caseCount) where

import GHC.Exts
import GHC.Prim

caseCount :: Int
caseCount = 8064
-- wMinInt8X16: cases 0-127
-- wMaxInt8X16: cases 128-255
-- wMinInt8X32: cases 256-511
-- wMaxInt8X32: cases 512-767
-- wMinInt8X64: cases 768-1279
-- wMaxInt8X64: cases 1280-1791
-- wMinInt16X8: cases 1792-1855
-- wMaxInt16X8: cases 1856-1919
-- wMinInt16X16: cases 1920-2047
-- wMaxInt16X16: cases 2048-2175
-- wMinInt16X32: cases 2176-2431
-- wMaxInt16X32: cases 2432-2687
-- wMinInt32X4: cases 2688-2719
-- wMaxInt32X4: cases 2720-2751
-- wMinInt32X8: cases 2752-2815
-- wMaxInt32X8: cases 2816-2879
-- wMinInt32X16: cases 2880-3007
-- wMaxInt32X16: cases 3008-3135
-- wMinInt64X2: cases 3136-3151
-- wMaxInt64X2: cases 3152-3167
-- wMinInt64X4: cases 3168-3199
-- wMaxInt64X4: cases 3200-3231
-- wMinInt64X8: cases 3232-3295
-- wMaxInt64X8: cases 3296-3359
-- wMinWord8X16: cases 3360-3487
-- wMaxWord8X16: cases 3488-3615
-- wMinWord8X32: cases 3616-3871
-- wMaxWord8X32: cases 3872-4127
-- wMinWord8X64: cases 4128-4639
-- wMaxWord8X64: cases 4640-5151
-- wMinWord16X8: cases 5152-5215
-- wMaxWord16X8: cases 5216-5279
-- wMinWord16X16: cases 5280-5407
-- wMaxWord16X16: cases 5408-5535
-- wMinWord16X32: cases 5536-5791
-- wMaxWord16X32: cases 5792-6047
-- wMinWord32X4: cases 6048-6079
-- wMaxWord32X4: cases 6080-6111
-- wMinWord32X8: cases 6112-6175
-- wMaxWord32X8: cases 6176-6239
-- wMinWord32X16: cases 6240-6367
-- wMaxWord32X16: cases 6368-6495
-- wMinWord64X2: cases 6496-6511
-- wMaxWord64X2: cases 6512-6527
-- wMinWord64X4: cases 6528-6559
-- wMaxWord64X4: cases 6560-6591
-- wMinWord64X8: cases 6592-6655
-- wMaxWord64X8: cases 6656-6719
-- wMinFloatX4: cases 6720-6783
-- wMaxFloatX4: cases 6784-6847
-- wMinFloatX8: cases 6848-6975
-- wMaxFloatX8: cases 6976-7103
-- wMinFloatX16: cases 7104-7359
-- wMaxFloatX16: cases 7360-7615
-- wMinDoubleX2: cases 7616-7647
-- wMaxDoubleX2: cases 7648-7679
-- wMinDoubleX4: cases 7680-7743
-- wMaxDoubleX4: cases 7744-7807
-- wMinDoubleX8: cases 7808-7935
-- wMaxDoubleX8: cases 7936-8063

bSelAInt8X16 :: Int# -> Int# -> Word#
bSelAInt8X16 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X16 :: Int# -> Int# -> Word#
bSelBInt8X16 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt8X16 #-}
wMinInt8X16 :: Int# -> Int# -> Int#
wMinInt8X16 c s =
  case unpackInt8X16# (minInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bSelAInt8X16 c 0#)), intToInt8# (word2Int# (bSelAInt8X16 c 1#)), intToInt8# (word2Int# (bSelAInt8X16 c 2#)), intToInt8# (word2Int# (bSelAInt8X16 c 3#)), intToInt8# (word2Int# (bSelAInt8X16 c 4#)), intToInt8# (word2Int# (bSelAInt8X16 c 5#)), intToInt8# (word2Int# (bSelAInt8X16 c 6#)), intToInt8# (word2Int# (bSelAInt8X16 c 7#)), intToInt8# (word2Int# (bSelAInt8X16 c 8#)), intToInt8# (word2Int# (bSelAInt8X16 c 9#)), intToInt8# (word2Int# (bSelAInt8X16 c 10#)), intToInt8# (word2Int# (bSelAInt8X16 c 11#)), intToInt8# (word2Int# (bSelAInt8X16 c 12#)), intToInt8# (word2Int# (bSelAInt8X16 c 13#)), intToInt8# (word2Int# (bSelAInt8X16 c 14#)), intToInt8# (word2Int# (bSelAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bSelBInt8X16 c 0#)), intToInt8# (word2Int# (bSelBInt8X16 c 1#)), intToInt8# (word2Int# (bSelBInt8X16 c 2#)), intToInt8# (word2Int# (bSelBInt8X16 c 3#)), intToInt8# (word2Int# (bSelBInt8X16 c 4#)), intToInt8# (word2Int# (bSelBInt8X16 c 5#)), intToInt8# (word2Int# (bSelBInt8X16 c 6#)), intToInt8# (word2Int# (bSelBInt8X16 c 7#)), intToInt8# (word2Int# (bSelBInt8X16 c 8#)), intToInt8# (word2Int# (bSelBInt8X16 c 9#)), intToInt8# (word2Int# (bSelBInt8X16 c 10#)), intToInt8# (word2Int# (bSelBInt8X16 c 11#)), intToInt8# (word2Int# (bSelBInt8X16 c 12#)), intToInt8# (word2Int# (bSelBInt8X16 c 13#)), intToInt8# (word2Int# (bSelBInt8X16 c 14#)), intToInt8# (word2Int# (bSelBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt8X16 #-}
wMaxInt8X16 :: Int# -> Int# -> Int#
wMaxInt8X16 c s =
  case unpackInt8X16# (maxInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bSelAInt8X16 c 0#)), intToInt8# (word2Int# (bSelAInt8X16 c 1#)), intToInt8# (word2Int# (bSelAInt8X16 c 2#)), intToInt8# (word2Int# (bSelAInt8X16 c 3#)), intToInt8# (word2Int# (bSelAInt8X16 c 4#)), intToInt8# (word2Int# (bSelAInt8X16 c 5#)), intToInt8# (word2Int# (bSelAInt8X16 c 6#)), intToInt8# (word2Int# (bSelAInt8X16 c 7#)), intToInt8# (word2Int# (bSelAInt8X16 c 8#)), intToInt8# (word2Int# (bSelAInt8X16 c 9#)), intToInt8# (word2Int# (bSelAInt8X16 c 10#)), intToInt8# (word2Int# (bSelAInt8X16 c 11#)), intToInt8# (word2Int# (bSelAInt8X16 c 12#)), intToInt8# (word2Int# (bSelAInt8X16 c 13#)), intToInt8# (word2Int# (bSelAInt8X16 c 14#)), intToInt8# (word2Int# (bSelAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bSelBInt8X16 c 0#)), intToInt8# (word2Int# (bSelBInt8X16 c 1#)), intToInt8# (word2Int# (bSelBInt8X16 c 2#)), intToInt8# (word2Int# (bSelBInt8X16 c 3#)), intToInt8# (word2Int# (bSelBInt8X16 c 4#)), intToInt8# (word2Int# (bSelBInt8X16 c 5#)), intToInt8# (word2Int# (bSelBInt8X16 c 6#)), intToInt8# (word2Int# (bSelBInt8X16 c 7#)), intToInt8# (word2Int# (bSelBInt8X16 c 8#)), intToInt8# (word2Int# (bSelBInt8X16 c 9#)), intToInt8# (word2Int# (bSelBInt8X16 c 10#)), intToInt8# (word2Int# (bSelBInt8X16 c 11#)), intToInt8# (word2Int# (bSelBInt8X16 c 12#)), intToInt8# (word2Int# (bSelBInt8X16 c 13#)), intToInt8# (word2Int# (bSelBInt8X16 c 14#)), intToInt8# (word2Int# (bSelBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        _ -> -1#

bSelAInt8X32 :: Int# -> Int# -> Word#
bSelAInt8X32 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X32 :: Int# -> Int# -> Word#
bSelBInt8X32 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt8X32 #-}
wMinInt8X32 :: Int# -> Int# -> Int#
wMinInt8X32 c s =
  case unpackInt8X32# (minInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bSelAInt8X32 c 0#)), intToInt8# (word2Int# (bSelAInt8X32 c 1#)), intToInt8# (word2Int# (bSelAInt8X32 c 2#)), intToInt8# (word2Int# (bSelAInt8X32 c 3#)), intToInt8# (word2Int# (bSelAInt8X32 c 4#)), intToInt8# (word2Int# (bSelAInt8X32 c 5#)), intToInt8# (word2Int# (bSelAInt8X32 c 6#)), intToInt8# (word2Int# (bSelAInt8X32 c 7#)), intToInt8# (word2Int# (bSelAInt8X32 c 8#)), intToInt8# (word2Int# (bSelAInt8X32 c 9#)), intToInt8# (word2Int# (bSelAInt8X32 c 10#)), intToInt8# (word2Int# (bSelAInt8X32 c 11#)), intToInt8# (word2Int# (bSelAInt8X32 c 12#)), intToInt8# (word2Int# (bSelAInt8X32 c 13#)), intToInt8# (word2Int# (bSelAInt8X32 c 14#)), intToInt8# (word2Int# (bSelAInt8X32 c 15#)), intToInt8# (word2Int# (bSelAInt8X32 c 16#)), intToInt8# (word2Int# (bSelAInt8X32 c 17#)), intToInt8# (word2Int# (bSelAInt8X32 c 18#)), intToInt8# (word2Int# (bSelAInt8X32 c 19#)), intToInt8# (word2Int# (bSelAInt8X32 c 20#)), intToInt8# (word2Int# (bSelAInt8X32 c 21#)), intToInt8# (word2Int# (bSelAInt8X32 c 22#)), intToInt8# (word2Int# (bSelAInt8X32 c 23#)), intToInt8# (word2Int# (bSelAInt8X32 c 24#)), intToInt8# (word2Int# (bSelAInt8X32 c 25#)), intToInt8# (word2Int# (bSelAInt8X32 c 26#)), intToInt8# (word2Int# (bSelAInt8X32 c 27#)), intToInt8# (word2Int# (bSelAInt8X32 c 28#)), intToInt8# (word2Int# (bSelAInt8X32 c 29#)), intToInt8# (word2Int# (bSelAInt8X32 c 30#)), intToInt8# (word2Int# (bSelAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bSelBInt8X32 c 0#)), intToInt8# (word2Int# (bSelBInt8X32 c 1#)), intToInt8# (word2Int# (bSelBInt8X32 c 2#)), intToInt8# (word2Int# (bSelBInt8X32 c 3#)), intToInt8# (word2Int# (bSelBInt8X32 c 4#)), intToInt8# (word2Int# (bSelBInt8X32 c 5#)), intToInt8# (word2Int# (bSelBInt8X32 c 6#)), intToInt8# (word2Int# (bSelBInt8X32 c 7#)), intToInt8# (word2Int# (bSelBInt8X32 c 8#)), intToInt8# (word2Int# (bSelBInt8X32 c 9#)), intToInt8# (word2Int# (bSelBInt8X32 c 10#)), intToInt8# (word2Int# (bSelBInt8X32 c 11#)), intToInt8# (word2Int# (bSelBInt8X32 c 12#)), intToInt8# (word2Int# (bSelBInt8X32 c 13#)), intToInt8# (word2Int# (bSelBInt8X32 c 14#)), intToInt8# (word2Int# (bSelBInt8X32 c 15#)), intToInt8# (word2Int# (bSelBInt8X32 c 16#)), intToInt8# (word2Int# (bSelBInt8X32 c 17#)), intToInt8# (word2Int# (bSelBInt8X32 c 18#)), intToInt8# (word2Int# (bSelBInt8X32 c 19#)), intToInt8# (word2Int# (bSelBInt8X32 c 20#)), intToInt8# (word2Int# (bSelBInt8X32 c 21#)), intToInt8# (word2Int# (bSelBInt8X32 c 22#)), intToInt8# (word2Int# (bSelBInt8X32 c 23#)), intToInt8# (word2Int# (bSelBInt8X32 c 24#)), intToInt8# (word2Int# (bSelBInt8X32 c 25#)), intToInt8# (word2Int# (bSelBInt8X32 c 26#)), intToInt8# (word2Int# (bSelBInt8X32 c 27#)), intToInt8# (word2Int# (bSelBInt8X32 c 28#)), intToInt8# (word2Int# (bSelBInt8X32 c 29#)), intToInt8# (word2Int# (bSelBInt8X32 c 30#)), intToInt8# (word2Int# (bSelBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt8X32 #-}
wMaxInt8X32 :: Int# -> Int# -> Int#
wMaxInt8X32 c s =
  case unpackInt8X32# (maxInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bSelAInt8X32 c 0#)), intToInt8# (word2Int# (bSelAInt8X32 c 1#)), intToInt8# (word2Int# (bSelAInt8X32 c 2#)), intToInt8# (word2Int# (bSelAInt8X32 c 3#)), intToInt8# (word2Int# (bSelAInt8X32 c 4#)), intToInt8# (word2Int# (bSelAInt8X32 c 5#)), intToInt8# (word2Int# (bSelAInt8X32 c 6#)), intToInt8# (word2Int# (bSelAInt8X32 c 7#)), intToInt8# (word2Int# (bSelAInt8X32 c 8#)), intToInt8# (word2Int# (bSelAInt8X32 c 9#)), intToInt8# (word2Int# (bSelAInt8X32 c 10#)), intToInt8# (word2Int# (bSelAInt8X32 c 11#)), intToInt8# (word2Int# (bSelAInt8X32 c 12#)), intToInt8# (word2Int# (bSelAInt8X32 c 13#)), intToInt8# (word2Int# (bSelAInt8X32 c 14#)), intToInt8# (word2Int# (bSelAInt8X32 c 15#)), intToInt8# (word2Int# (bSelAInt8X32 c 16#)), intToInt8# (word2Int# (bSelAInt8X32 c 17#)), intToInt8# (word2Int# (bSelAInt8X32 c 18#)), intToInt8# (word2Int# (bSelAInt8X32 c 19#)), intToInt8# (word2Int# (bSelAInt8X32 c 20#)), intToInt8# (word2Int# (bSelAInt8X32 c 21#)), intToInt8# (word2Int# (bSelAInt8X32 c 22#)), intToInt8# (word2Int# (bSelAInt8X32 c 23#)), intToInt8# (word2Int# (bSelAInt8X32 c 24#)), intToInt8# (word2Int# (bSelAInt8X32 c 25#)), intToInt8# (word2Int# (bSelAInt8X32 c 26#)), intToInt8# (word2Int# (bSelAInt8X32 c 27#)), intToInt8# (word2Int# (bSelAInt8X32 c 28#)), intToInt8# (word2Int# (bSelAInt8X32 c 29#)), intToInt8# (word2Int# (bSelAInt8X32 c 30#)), intToInt8# (word2Int# (bSelAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bSelBInt8X32 c 0#)), intToInt8# (word2Int# (bSelBInt8X32 c 1#)), intToInt8# (word2Int# (bSelBInt8X32 c 2#)), intToInt8# (word2Int# (bSelBInt8X32 c 3#)), intToInt8# (word2Int# (bSelBInt8X32 c 4#)), intToInt8# (word2Int# (bSelBInt8X32 c 5#)), intToInt8# (word2Int# (bSelBInt8X32 c 6#)), intToInt8# (word2Int# (bSelBInt8X32 c 7#)), intToInt8# (word2Int# (bSelBInt8X32 c 8#)), intToInt8# (word2Int# (bSelBInt8X32 c 9#)), intToInt8# (word2Int# (bSelBInt8X32 c 10#)), intToInt8# (word2Int# (bSelBInt8X32 c 11#)), intToInt8# (word2Int# (bSelBInt8X32 c 12#)), intToInt8# (word2Int# (bSelBInt8X32 c 13#)), intToInt8# (word2Int# (bSelBInt8X32 c 14#)), intToInt8# (word2Int# (bSelBInt8X32 c 15#)), intToInt8# (word2Int# (bSelBInt8X32 c 16#)), intToInt8# (word2Int# (bSelBInt8X32 c 17#)), intToInt8# (word2Int# (bSelBInt8X32 c 18#)), intToInt8# (word2Int# (bSelBInt8X32 c 19#)), intToInt8# (word2Int# (bSelBInt8X32 c 20#)), intToInt8# (word2Int# (bSelBInt8X32 c 21#)), intToInt8# (word2Int# (bSelBInt8X32 c 22#)), intToInt8# (word2Int# (bSelBInt8X32 c 23#)), intToInt8# (word2Int# (bSelBInt8X32 c 24#)), intToInt8# (word2Int# (bSelBInt8X32 c 25#)), intToInt8# (word2Int# (bSelBInt8X32 c 26#)), intToInt8# (word2Int# (bSelBInt8X32 c 27#)), intToInt8# (word2Int# (bSelBInt8X32 c 28#)), intToInt8# (word2Int# (bSelBInt8X32 c 29#)), intToInt8# (word2Int# (bSelBInt8X32 c 30#)), intToInt8# (word2Int# (bSelBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        _ -> -1#

bSelAInt8X64 :: Int# -> Int# -> Word#
bSelAInt8X64 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt8X64 :: Int# -> Int# -> Word#
bSelBInt8X64 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt8X64 #-}
wMinInt8X64 :: Int# -> Int# -> Int#
wMinInt8X64 c s =
  case unpackInt8X64# (minInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bSelAInt8X64 c 0#)), intToInt8# (word2Int# (bSelAInt8X64 c 1#)), intToInt8# (word2Int# (bSelAInt8X64 c 2#)), intToInt8# (word2Int# (bSelAInt8X64 c 3#)), intToInt8# (word2Int# (bSelAInt8X64 c 4#)), intToInt8# (word2Int# (bSelAInt8X64 c 5#)), intToInt8# (word2Int# (bSelAInt8X64 c 6#)), intToInt8# (word2Int# (bSelAInt8X64 c 7#)), intToInt8# (word2Int# (bSelAInt8X64 c 8#)), intToInt8# (word2Int# (bSelAInt8X64 c 9#)), intToInt8# (word2Int# (bSelAInt8X64 c 10#)), intToInt8# (word2Int# (bSelAInt8X64 c 11#)), intToInt8# (word2Int# (bSelAInt8X64 c 12#)), intToInt8# (word2Int# (bSelAInt8X64 c 13#)), intToInt8# (word2Int# (bSelAInt8X64 c 14#)), intToInt8# (word2Int# (bSelAInt8X64 c 15#)), intToInt8# (word2Int# (bSelAInt8X64 c 16#)), intToInt8# (word2Int# (bSelAInt8X64 c 17#)), intToInt8# (word2Int# (bSelAInt8X64 c 18#)), intToInt8# (word2Int# (bSelAInt8X64 c 19#)), intToInt8# (word2Int# (bSelAInt8X64 c 20#)), intToInt8# (word2Int# (bSelAInt8X64 c 21#)), intToInt8# (word2Int# (bSelAInt8X64 c 22#)), intToInt8# (word2Int# (bSelAInt8X64 c 23#)), intToInt8# (word2Int# (bSelAInt8X64 c 24#)), intToInt8# (word2Int# (bSelAInt8X64 c 25#)), intToInt8# (word2Int# (bSelAInt8X64 c 26#)), intToInt8# (word2Int# (bSelAInt8X64 c 27#)), intToInt8# (word2Int# (bSelAInt8X64 c 28#)), intToInt8# (word2Int# (bSelAInt8X64 c 29#)), intToInt8# (word2Int# (bSelAInt8X64 c 30#)), intToInt8# (word2Int# (bSelAInt8X64 c 31#)), intToInt8# (word2Int# (bSelAInt8X64 c 32#)), intToInt8# (word2Int# (bSelAInt8X64 c 33#)), intToInt8# (word2Int# (bSelAInt8X64 c 34#)), intToInt8# (word2Int# (bSelAInt8X64 c 35#)), intToInt8# (word2Int# (bSelAInt8X64 c 36#)), intToInt8# (word2Int# (bSelAInt8X64 c 37#)), intToInt8# (word2Int# (bSelAInt8X64 c 38#)), intToInt8# (word2Int# (bSelAInt8X64 c 39#)), intToInt8# (word2Int# (bSelAInt8X64 c 40#)), intToInt8# (word2Int# (bSelAInt8X64 c 41#)), intToInt8# (word2Int# (bSelAInt8X64 c 42#)), intToInt8# (word2Int# (bSelAInt8X64 c 43#)), intToInt8# (word2Int# (bSelAInt8X64 c 44#)), intToInt8# (word2Int# (bSelAInt8X64 c 45#)), intToInt8# (word2Int# (bSelAInt8X64 c 46#)), intToInt8# (word2Int# (bSelAInt8X64 c 47#)), intToInt8# (word2Int# (bSelAInt8X64 c 48#)), intToInt8# (word2Int# (bSelAInt8X64 c 49#)), intToInt8# (word2Int# (bSelAInt8X64 c 50#)), intToInt8# (word2Int# (bSelAInt8X64 c 51#)), intToInt8# (word2Int# (bSelAInt8X64 c 52#)), intToInt8# (word2Int# (bSelAInt8X64 c 53#)), intToInt8# (word2Int# (bSelAInt8X64 c 54#)), intToInt8# (word2Int# (bSelAInt8X64 c 55#)), intToInt8# (word2Int# (bSelAInt8X64 c 56#)), intToInt8# (word2Int# (bSelAInt8X64 c 57#)), intToInt8# (word2Int# (bSelAInt8X64 c 58#)), intToInt8# (word2Int# (bSelAInt8X64 c 59#)), intToInt8# (word2Int# (bSelAInt8X64 c 60#)), intToInt8# (word2Int# (bSelAInt8X64 c 61#)), intToInt8# (word2Int# (bSelAInt8X64 c 62#)), intToInt8# (word2Int# (bSelAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bSelBInt8X64 c 0#)), intToInt8# (word2Int# (bSelBInt8X64 c 1#)), intToInt8# (word2Int# (bSelBInt8X64 c 2#)), intToInt8# (word2Int# (bSelBInt8X64 c 3#)), intToInt8# (word2Int# (bSelBInt8X64 c 4#)), intToInt8# (word2Int# (bSelBInt8X64 c 5#)), intToInt8# (word2Int# (bSelBInt8X64 c 6#)), intToInt8# (word2Int# (bSelBInt8X64 c 7#)), intToInt8# (word2Int# (bSelBInt8X64 c 8#)), intToInt8# (word2Int# (bSelBInt8X64 c 9#)), intToInt8# (word2Int# (bSelBInt8X64 c 10#)), intToInt8# (word2Int# (bSelBInt8X64 c 11#)), intToInt8# (word2Int# (bSelBInt8X64 c 12#)), intToInt8# (word2Int# (bSelBInt8X64 c 13#)), intToInt8# (word2Int# (bSelBInt8X64 c 14#)), intToInt8# (word2Int# (bSelBInt8X64 c 15#)), intToInt8# (word2Int# (bSelBInt8X64 c 16#)), intToInt8# (word2Int# (bSelBInt8X64 c 17#)), intToInt8# (word2Int# (bSelBInt8X64 c 18#)), intToInt8# (word2Int# (bSelBInt8X64 c 19#)), intToInt8# (word2Int# (bSelBInt8X64 c 20#)), intToInt8# (word2Int# (bSelBInt8X64 c 21#)), intToInt8# (word2Int# (bSelBInt8X64 c 22#)), intToInt8# (word2Int# (bSelBInt8X64 c 23#)), intToInt8# (word2Int# (bSelBInt8X64 c 24#)), intToInt8# (word2Int# (bSelBInt8X64 c 25#)), intToInt8# (word2Int# (bSelBInt8X64 c 26#)), intToInt8# (word2Int# (bSelBInt8X64 c 27#)), intToInt8# (word2Int# (bSelBInt8X64 c 28#)), intToInt8# (word2Int# (bSelBInt8X64 c 29#)), intToInt8# (word2Int# (bSelBInt8X64 c 30#)), intToInt8# (word2Int# (bSelBInt8X64 c 31#)), intToInt8# (word2Int# (bSelBInt8X64 c 32#)), intToInt8# (word2Int# (bSelBInt8X64 c 33#)), intToInt8# (word2Int# (bSelBInt8X64 c 34#)), intToInt8# (word2Int# (bSelBInt8X64 c 35#)), intToInt8# (word2Int# (bSelBInt8X64 c 36#)), intToInt8# (word2Int# (bSelBInt8X64 c 37#)), intToInt8# (word2Int# (bSelBInt8X64 c 38#)), intToInt8# (word2Int# (bSelBInt8X64 c 39#)), intToInt8# (word2Int# (bSelBInt8X64 c 40#)), intToInt8# (word2Int# (bSelBInt8X64 c 41#)), intToInt8# (word2Int# (bSelBInt8X64 c 42#)), intToInt8# (word2Int# (bSelBInt8X64 c 43#)), intToInt8# (word2Int# (bSelBInt8X64 c 44#)), intToInt8# (word2Int# (bSelBInt8X64 c 45#)), intToInt8# (word2Int# (bSelBInt8X64 c 46#)), intToInt8# (word2Int# (bSelBInt8X64 c 47#)), intToInt8# (word2Int# (bSelBInt8X64 c 48#)), intToInt8# (word2Int# (bSelBInt8X64 c 49#)), intToInt8# (word2Int# (bSelBInt8X64 c 50#)), intToInt8# (word2Int# (bSelBInt8X64 c 51#)), intToInt8# (word2Int# (bSelBInt8X64 c 52#)), intToInt8# (word2Int# (bSelBInt8X64 c 53#)), intToInt8# (word2Int# (bSelBInt8X64 c 54#)), intToInt8# (word2Int# (bSelBInt8X64 c 55#)), intToInt8# (word2Int# (bSelBInt8X64 c 56#)), intToInt8# (word2Int# (bSelBInt8X64 c 57#)), intToInt8# (word2Int# (bSelBInt8X64 c 58#)), intToInt8# (word2Int# (bSelBInt8X64 c 59#)), intToInt8# (word2Int# (bSelBInt8X64 c 60#)), intToInt8# (word2Int# (bSelBInt8X64 c 61#)), intToInt8# (word2Int# (bSelBInt8X64 c 62#)), intToInt8# (word2Int# (bSelBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        64# -> word2Int# (int2Word# (int8ToInt# a32))
        65# -> 0#
        66# -> word2Int# (int2Word# (int8ToInt# a33))
        67# -> 0#
        68# -> word2Int# (int2Word# (int8ToInt# a34))
        69# -> 0#
        70# -> word2Int# (int2Word# (int8ToInt# a35))
        71# -> 0#
        72# -> word2Int# (int2Word# (int8ToInt# a36))
        73# -> 0#
        74# -> word2Int# (int2Word# (int8ToInt# a37))
        75# -> 0#
        76# -> word2Int# (int2Word# (int8ToInt# a38))
        77# -> 0#
        78# -> word2Int# (int2Word# (int8ToInt# a39))
        79# -> 0#
        80# -> word2Int# (int2Word# (int8ToInt# a40))
        81# -> 0#
        82# -> word2Int# (int2Word# (int8ToInt# a41))
        83# -> 0#
        84# -> word2Int# (int2Word# (int8ToInt# a42))
        85# -> 0#
        86# -> word2Int# (int2Word# (int8ToInt# a43))
        87# -> 0#
        88# -> word2Int# (int2Word# (int8ToInt# a44))
        89# -> 0#
        90# -> word2Int# (int2Word# (int8ToInt# a45))
        91# -> 0#
        92# -> word2Int# (int2Word# (int8ToInt# a46))
        93# -> 0#
        94# -> word2Int# (int2Word# (int8ToInt# a47))
        95# -> 0#
        96# -> word2Int# (int2Word# (int8ToInt# a48))
        97# -> 0#
        98# -> word2Int# (int2Word# (int8ToInt# a49))
        99# -> 0#
        100# -> word2Int# (int2Word# (int8ToInt# a50))
        101# -> 0#
        102# -> word2Int# (int2Word# (int8ToInt# a51))
        103# -> 0#
        104# -> word2Int# (int2Word# (int8ToInt# a52))
        105# -> 0#
        106# -> word2Int# (int2Word# (int8ToInt# a53))
        107# -> 0#
        108# -> word2Int# (int2Word# (int8ToInt# a54))
        109# -> 0#
        110# -> word2Int# (int2Word# (int8ToInt# a55))
        111# -> 0#
        112# -> word2Int# (int2Word# (int8ToInt# a56))
        113# -> 0#
        114# -> word2Int# (int2Word# (int8ToInt# a57))
        115# -> 0#
        116# -> word2Int# (int2Word# (int8ToInt# a58))
        117# -> 0#
        118# -> word2Int# (int2Word# (int8ToInt# a59))
        119# -> 0#
        120# -> word2Int# (int2Word# (int8ToInt# a60))
        121# -> 0#
        122# -> word2Int# (int2Word# (int8ToInt# a61))
        123# -> 0#
        124# -> word2Int# (int2Word# (int8ToInt# a62))
        125# -> 0#
        126# -> word2Int# (int2Word# (int8ToInt# a63))
        127# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt8X64 #-}
wMaxInt8X64 :: Int# -> Int# -> Int#
wMaxInt8X64 c s =
  case unpackInt8X64# (maxInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bSelAInt8X64 c 0#)), intToInt8# (word2Int# (bSelAInt8X64 c 1#)), intToInt8# (word2Int# (bSelAInt8X64 c 2#)), intToInt8# (word2Int# (bSelAInt8X64 c 3#)), intToInt8# (word2Int# (bSelAInt8X64 c 4#)), intToInt8# (word2Int# (bSelAInt8X64 c 5#)), intToInt8# (word2Int# (bSelAInt8X64 c 6#)), intToInt8# (word2Int# (bSelAInt8X64 c 7#)), intToInt8# (word2Int# (bSelAInt8X64 c 8#)), intToInt8# (word2Int# (bSelAInt8X64 c 9#)), intToInt8# (word2Int# (bSelAInt8X64 c 10#)), intToInt8# (word2Int# (bSelAInt8X64 c 11#)), intToInt8# (word2Int# (bSelAInt8X64 c 12#)), intToInt8# (word2Int# (bSelAInt8X64 c 13#)), intToInt8# (word2Int# (bSelAInt8X64 c 14#)), intToInt8# (word2Int# (bSelAInt8X64 c 15#)), intToInt8# (word2Int# (bSelAInt8X64 c 16#)), intToInt8# (word2Int# (bSelAInt8X64 c 17#)), intToInt8# (word2Int# (bSelAInt8X64 c 18#)), intToInt8# (word2Int# (bSelAInt8X64 c 19#)), intToInt8# (word2Int# (bSelAInt8X64 c 20#)), intToInt8# (word2Int# (bSelAInt8X64 c 21#)), intToInt8# (word2Int# (bSelAInt8X64 c 22#)), intToInt8# (word2Int# (bSelAInt8X64 c 23#)), intToInt8# (word2Int# (bSelAInt8X64 c 24#)), intToInt8# (word2Int# (bSelAInt8X64 c 25#)), intToInt8# (word2Int# (bSelAInt8X64 c 26#)), intToInt8# (word2Int# (bSelAInt8X64 c 27#)), intToInt8# (word2Int# (bSelAInt8X64 c 28#)), intToInt8# (word2Int# (bSelAInt8X64 c 29#)), intToInt8# (word2Int# (bSelAInt8X64 c 30#)), intToInt8# (word2Int# (bSelAInt8X64 c 31#)), intToInt8# (word2Int# (bSelAInt8X64 c 32#)), intToInt8# (word2Int# (bSelAInt8X64 c 33#)), intToInt8# (word2Int# (bSelAInt8X64 c 34#)), intToInt8# (word2Int# (bSelAInt8X64 c 35#)), intToInt8# (word2Int# (bSelAInt8X64 c 36#)), intToInt8# (word2Int# (bSelAInt8X64 c 37#)), intToInt8# (word2Int# (bSelAInt8X64 c 38#)), intToInt8# (word2Int# (bSelAInt8X64 c 39#)), intToInt8# (word2Int# (bSelAInt8X64 c 40#)), intToInt8# (word2Int# (bSelAInt8X64 c 41#)), intToInt8# (word2Int# (bSelAInt8X64 c 42#)), intToInt8# (word2Int# (bSelAInt8X64 c 43#)), intToInt8# (word2Int# (bSelAInt8X64 c 44#)), intToInt8# (word2Int# (bSelAInt8X64 c 45#)), intToInt8# (word2Int# (bSelAInt8X64 c 46#)), intToInt8# (word2Int# (bSelAInt8X64 c 47#)), intToInt8# (word2Int# (bSelAInt8X64 c 48#)), intToInt8# (word2Int# (bSelAInt8X64 c 49#)), intToInt8# (word2Int# (bSelAInt8X64 c 50#)), intToInt8# (word2Int# (bSelAInt8X64 c 51#)), intToInt8# (word2Int# (bSelAInt8X64 c 52#)), intToInt8# (word2Int# (bSelAInt8X64 c 53#)), intToInt8# (word2Int# (bSelAInt8X64 c 54#)), intToInt8# (word2Int# (bSelAInt8X64 c 55#)), intToInt8# (word2Int# (bSelAInt8X64 c 56#)), intToInt8# (word2Int# (bSelAInt8X64 c 57#)), intToInt8# (word2Int# (bSelAInt8X64 c 58#)), intToInt8# (word2Int# (bSelAInt8X64 c 59#)), intToInt8# (word2Int# (bSelAInt8X64 c 60#)), intToInt8# (word2Int# (bSelAInt8X64 c 61#)), intToInt8# (word2Int# (bSelAInt8X64 c 62#)), intToInt8# (word2Int# (bSelAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bSelBInt8X64 c 0#)), intToInt8# (word2Int# (bSelBInt8X64 c 1#)), intToInt8# (word2Int# (bSelBInt8X64 c 2#)), intToInt8# (word2Int# (bSelBInt8X64 c 3#)), intToInt8# (word2Int# (bSelBInt8X64 c 4#)), intToInt8# (word2Int# (bSelBInt8X64 c 5#)), intToInt8# (word2Int# (bSelBInt8X64 c 6#)), intToInt8# (word2Int# (bSelBInt8X64 c 7#)), intToInt8# (word2Int# (bSelBInt8X64 c 8#)), intToInt8# (word2Int# (bSelBInt8X64 c 9#)), intToInt8# (word2Int# (bSelBInt8X64 c 10#)), intToInt8# (word2Int# (bSelBInt8X64 c 11#)), intToInt8# (word2Int# (bSelBInt8X64 c 12#)), intToInt8# (word2Int# (bSelBInt8X64 c 13#)), intToInt8# (word2Int# (bSelBInt8X64 c 14#)), intToInt8# (word2Int# (bSelBInt8X64 c 15#)), intToInt8# (word2Int# (bSelBInt8X64 c 16#)), intToInt8# (word2Int# (bSelBInt8X64 c 17#)), intToInt8# (word2Int# (bSelBInt8X64 c 18#)), intToInt8# (word2Int# (bSelBInt8X64 c 19#)), intToInt8# (word2Int# (bSelBInt8X64 c 20#)), intToInt8# (word2Int# (bSelBInt8X64 c 21#)), intToInt8# (word2Int# (bSelBInt8X64 c 22#)), intToInt8# (word2Int# (bSelBInt8X64 c 23#)), intToInt8# (word2Int# (bSelBInt8X64 c 24#)), intToInt8# (word2Int# (bSelBInt8X64 c 25#)), intToInt8# (word2Int# (bSelBInt8X64 c 26#)), intToInt8# (word2Int# (bSelBInt8X64 c 27#)), intToInt8# (word2Int# (bSelBInt8X64 c 28#)), intToInt8# (word2Int# (bSelBInt8X64 c 29#)), intToInt8# (word2Int# (bSelBInt8X64 c 30#)), intToInt8# (word2Int# (bSelBInt8X64 c 31#)), intToInt8# (word2Int# (bSelBInt8X64 c 32#)), intToInt8# (word2Int# (bSelBInt8X64 c 33#)), intToInt8# (word2Int# (bSelBInt8X64 c 34#)), intToInt8# (word2Int# (bSelBInt8X64 c 35#)), intToInt8# (word2Int# (bSelBInt8X64 c 36#)), intToInt8# (word2Int# (bSelBInt8X64 c 37#)), intToInt8# (word2Int# (bSelBInt8X64 c 38#)), intToInt8# (word2Int# (bSelBInt8X64 c 39#)), intToInt8# (word2Int# (bSelBInt8X64 c 40#)), intToInt8# (word2Int# (bSelBInt8X64 c 41#)), intToInt8# (word2Int# (bSelBInt8X64 c 42#)), intToInt8# (word2Int# (bSelBInt8X64 c 43#)), intToInt8# (word2Int# (bSelBInt8X64 c 44#)), intToInt8# (word2Int# (bSelBInt8X64 c 45#)), intToInt8# (word2Int# (bSelBInt8X64 c 46#)), intToInt8# (word2Int# (bSelBInt8X64 c 47#)), intToInt8# (word2Int# (bSelBInt8X64 c 48#)), intToInt8# (word2Int# (bSelBInt8X64 c 49#)), intToInt8# (word2Int# (bSelBInt8X64 c 50#)), intToInt8# (word2Int# (bSelBInt8X64 c 51#)), intToInt8# (word2Int# (bSelBInt8X64 c 52#)), intToInt8# (word2Int# (bSelBInt8X64 c 53#)), intToInt8# (word2Int# (bSelBInt8X64 c 54#)), intToInt8# (word2Int# (bSelBInt8X64 c 55#)), intToInt8# (word2Int# (bSelBInt8X64 c 56#)), intToInt8# (word2Int# (bSelBInt8X64 c 57#)), intToInt8# (word2Int# (bSelBInt8X64 c 58#)), intToInt8# (word2Int# (bSelBInt8X64 c 59#)), intToInt8# (word2Int# (bSelBInt8X64 c 60#)), intToInt8# (word2Int# (bSelBInt8X64 c 61#)), intToInt8# (word2Int# (bSelBInt8X64 c 62#)), intToInt8# (word2Int# (bSelBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
        0# -> word2Int# (int2Word# (int8ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int8ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int8ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int8ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int8ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int8ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int8ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int8ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int8ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int8ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int8ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int8ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int8ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int8ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int8ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int8ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int8ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int8ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int8ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int8ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int8ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int8ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int8ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int8ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int8ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int8ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int8ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int8ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int8ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int8ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int8ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int8ToInt# a31))
        63# -> 0#
        64# -> word2Int# (int2Word# (int8ToInt# a32))
        65# -> 0#
        66# -> word2Int# (int2Word# (int8ToInt# a33))
        67# -> 0#
        68# -> word2Int# (int2Word# (int8ToInt# a34))
        69# -> 0#
        70# -> word2Int# (int2Word# (int8ToInt# a35))
        71# -> 0#
        72# -> word2Int# (int2Word# (int8ToInt# a36))
        73# -> 0#
        74# -> word2Int# (int2Word# (int8ToInt# a37))
        75# -> 0#
        76# -> word2Int# (int2Word# (int8ToInt# a38))
        77# -> 0#
        78# -> word2Int# (int2Word# (int8ToInt# a39))
        79# -> 0#
        80# -> word2Int# (int2Word# (int8ToInt# a40))
        81# -> 0#
        82# -> word2Int# (int2Word# (int8ToInt# a41))
        83# -> 0#
        84# -> word2Int# (int2Word# (int8ToInt# a42))
        85# -> 0#
        86# -> word2Int# (int2Word# (int8ToInt# a43))
        87# -> 0#
        88# -> word2Int# (int2Word# (int8ToInt# a44))
        89# -> 0#
        90# -> word2Int# (int2Word# (int8ToInt# a45))
        91# -> 0#
        92# -> word2Int# (int2Word# (int8ToInt# a46))
        93# -> 0#
        94# -> word2Int# (int2Word# (int8ToInt# a47))
        95# -> 0#
        96# -> word2Int# (int2Word# (int8ToInt# a48))
        97# -> 0#
        98# -> word2Int# (int2Word# (int8ToInt# a49))
        99# -> 0#
        100# -> word2Int# (int2Word# (int8ToInt# a50))
        101# -> 0#
        102# -> word2Int# (int2Word# (int8ToInt# a51))
        103# -> 0#
        104# -> word2Int# (int2Word# (int8ToInt# a52))
        105# -> 0#
        106# -> word2Int# (int2Word# (int8ToInt# a53))
        107# -> 0#
        108# -> word2Int# (int2Word# (int8ToInt# a54))
        109# -> 0#
        110# -> word2Int# (int2Word# (int8ToInt# a55))
        111# -> 0#
        112# -> word2Int# (int2Word# (int8ToInt# a56))
        113# -> 0#
        114# -> word2Int# (int2Word# (int8ToInt# a57))
        115# -> 0#
        116# -> word2Int# (int2Word# (int8ToInt# a58))
        117# -> 0#
        118# -> word2Int# (int2Word# (int8ToInt# a59))
        119# -> 0#
        120# -> word2Int# (int2Word# (int8ToInt# a60))
        121# -> 0#
        122# -> word2Int# (int2Word# (int8ToInt# a61))
        123# -> 0#
        124# -> word2Int# (int2Word# (int8ToInt# a62))
        125# -> 0#
        126# -> word2Int# (int2Word# (int8ToInt# a63))
        127# -> 0#
        _ -> -1#

bSelAInt16X8 :: Int# -> Int# -> Word#
bSelAInt16X8 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt16X8 :: Int# -> Int# -> Word#
bSelBInt16X8 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt16X8 #-}
wMinInt16X8 :: Int# -> Int# -> Int#
wMinInt16X8 c s =
  case unpackInt16X8# (minInt16X8# (packInt16X8# (# intToInt16# (word2Int# (bSelAInt16X8 c 0#)), intToInt16# (word2Int# (bSelAInt16X8 c 1#)), intToInt16# (word2Int# (bSelAInt16X8 c 2#)), intToInt16# (word2Int# (bSelAInt16X8 c 3#)), intToInt16# (word2Int# (bSelAInt16X8 c 4#)), intToInt16# (word2Int# (bSelAInt16X8 c 5#)), intToInt16# (word2Int# (bSelAInt16X8 c 6#)), intToInt16# (word2Int# (bSelAInt16X8 c 7#)) #)) (packInt16X8# (# intToInt16# (word2Int# (bSelBInt16X8 c 0#)), intToInt16# (word2Int# (bSelBInt16X8 c 1#)), intToInt16# (word2Int# (bSelBInt16X8 c 2#)), intToInt16# (word2Int# (bSelBInt16X8 c 3#)), intToInt16# (word2Int# (bSelBInt16X8 c 4#)), intToInt16# (word2Int# (bSelBInt16X8 c 5#)), intToInt16# (word2Int# (bSelBInt16X8 c 6#)), intToInt16# (word2Int# (bSelBInt16X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt16X8 #-}
wMaxInt16X8 :: Int# -> Int# -> Int#
wMaxInt16X8 c s =
  case unpackInt16X8# (maxInt16X8# (packInt16X8# (# intToInt16# (word2Int# (bSelAInt16X8 c 0#)), intToInt16# (word2Int# (bSelAInt16X8 c 1#)), intToInt16# (word2Int# (bSelAInt16X8 c 2#)), intToInt16# (word2Int# (bSelAInt16X8 c 3#)), intToInt16# (word2Int# (bSelAInt16X8 c 4#)), intToInt16# (word2Int# (bSelAInt16X8 c 5#)), intToInt16# (word2Int# (bSelAInt16X8 c 6#)), intToInt16# (word2Int# (bSelAInt16X8 c 7#)) #)) (packInt16X8# (# intToInt16# (word2Int# (bSelBInt16X8 c 0#)), intToInt16# (word2Int# (bSelBInt16X8 c 1#)), intToInt16# (word2Int# (bSelBInt16X8 c 2#)), intToInt16# (word2Int# (bSelBInt16X8 c 3#)), intToInt16# (word2Int# (bSelBInt16X8 c 4#)), intToInt16# (word2Int# (bSelBInt16X8 c 5#)), intToInt16# (word2Int# (bSelBInt16X8 c 6#)), intToInt16# (word2Int# (bSelBInt16X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        _ -> -1#

bSelAInt16X16 :: Int# -> Int# -> Word#
bSelAInt16X16 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt16X16 :: Int# -> Int# -> Word#
bSelBInt16X16 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt16X16 #-}
wMinInt16X16 :: Int# -> Int# -> Int#
wMinInt16X16 c s =
  case unpackInt16X16# (minInt16X16# (packInt16X16# (# intToInt16# (word2Int# (bSelAInt16X16 c 0#)), intToInt16# (word2Int# (bSelAInt16X16 c 1#)), intToInt16# (word2Int# (bSelAInt16X16 c 2#)), intToInt16# (word2Int# (bSelAInt16X16 c 3#)), intToInt16# (word2Int# (bSelAInt16X16 c 4#)), intToInt16# (word2Int# (bSelAInt16X16 c 5#)), intToInt16# (word2Int# (bSelAInt16X16 c 6#)), intToInt16# (word2Int# (bSelAInt16X16 c 7#)), intToInt16# (word2Int# (bSelAInt16X16 c 8#)), intToInt16# (word2Int# (bSelAInt16X16 c 9#)), intToInt16# (word2Int# (bSelAInt16X16 c 10#)), intToInt16# (word2Int# (bSelAInt16X16 c 11#)), intToInt16# (word2Int# (bSelAInt16X16 c 12#)), intToInt16# (word2Int# (bSelAInt16X16 c 13#)), intToInt16# (word2Int# (bSelAInt16X16 c 14#)), intToInt16# (word2Int# (bSelAInt16X16 c 15#)) #)) (packInt16X16# (# intToInt16# (word2Int# (bSelBInt16X16 c 0#)), intToInt16# (word2Int# (bSelBInt16X16 c 1#)), intToInt16# (word2Int# (bSelBInt16X16 c 2#)), intToInt16# (word2Int# (bSelBInt16X16 c 3#)), intToInt16# (word2Int# (bSelBInt16X16 c 4#)), intToInt16# (word2Int# (bSelBInt16X16 c 5#)), intToInt16# (word2Int# (bSelBInt16X16 c 6#)), intToInt16# (word2Int# (bSelBInt16X16 c 7#)), intToInt16# (word2Int# (bSelBInt16X16 c 8#)), intToInt16# (word2Int# (bSelBInt16X16 c 9#)), intToInt16# (word2Int# (bSelBInt16X16 c 10#)), intToInt16# (word2Int# (bSelBInt16X16 c 11#)), intToInt16# (word2Int# (bSelBInt16X16 c 12#)), intToInt16# (word2Int# (bSelBInt16X16 c 13#)), intToInt16# (word2Int# (bSelBInt16X16 c 14#)), intToInt16# (word2Int# (bSelBInt16X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt16X16 #-}
wMaxInt16X16 :: Int# -> Int# -> Int#
wMaxInt16X16 c s =
  case unpackInt16X16# (maxInt16X16# (packInt16X16# (# intToInt16# (word2Int# (bSelAInt16X16 c 0#)), intToInt16# (word2Int# (bSelAInt16X16 c 1#)), intToInt16# (word2Int# (bSelAInt16X16 c 2#)), intToInt16# (word2Int# (bSelAInt16X16 c 3#)), intToInt16# (word2Int# (bSelAInt16X16 c 4#)), intToInt16# (word2Int# (bSelAInt16X16 c 5#)), intToInt16# (word2Int# (bSelAInt16X16 c 6#)), intToInt16# (word2Int# (bSelAInt16X16 c 7#)), intToInt16# (word2Int# (bSelAInt16X16 c 8#)), intToInt16# (word2Int# (bSelAInt16X16 c 9#)), intToInt16# (word2Int# (bSelAInt16X16 c 10#)), intToInt16# (word2Int# (bSelAInt16X16 c 11#)), intToInt16# (word2Int# (bSelAInt16X16 c 12#)), intToInt16# (word2Int# (bSelAInt16X16 c 13#)), intToInt16# (word2Int# (bSelAInt16X16 c 14#)), intToInt16# (word2Int# (bSelAInt16X16 c 15#)) #)) (packInt16X16# (# intToInt16# (word2Int# (bSelBInt16X16 c 0#)), intToInt16# (word2Int# (bSelBInt16X16 c 1#)), intToInt16# (word2Int# (bSelBInt16X16 c 2#)), intToInt16# (word2Int# (bSelBInt16X16 c 3#)), intToInt16# (word2Int# (bSelBInt16X16 c 4#)), intToInt16# (word2Int# (bSelBInt16X16 c 5#)), intToInt16# (word2Int# (bSelBInt16X16 c 6#)), intToInt16# (word2Int# (bSelBInt16X16 c 7#)), intToInt16# (word2Int# (bSelBInt16X16 c 8#)), intToInt16# (word2Int# (bSelBInt16X16 c 9#)), intToInt16# (word2Int# (bSelBInt16X16 c 10#)), intToInt16# (word2Int# (bSelBInt16X16 c 11#)), intToInt16# (word2Int# (bSelBInt16X16 c 12#)), intToInt16# (word2Int# (bSelBInt16X16 c 13#)), intToInt16# (word2Int# (bSelBInt16X16 c 14#)), intToInt16# (word2Int# (bSelBInt16X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        _ -> -1#

bSelAInt16X32 :: Int# -> Int# -> Word#
bSelAInt16X32 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt16X32 :: Int# -> Int# -> Word#
bSelBInt16X32 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt16X32 #-}
wMinInt16X32 :: Int# -> Int# -> Int#
wMinInt16X32 c s =
  case unpackInt16X32# (minInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bSelAInt16X32 c 0#)), intToInt16# (word2Int# (bSelAInt16X32 c 1#)), intToInt16# (word2Int# (bSelAInt16X32 c 2#)), intToInt16# (word2Int# (bSelAInt16X32 c 3#)), intToInt16# (word2Int# (bSelAInt16X32 c 4#)), intToInt16# (word2Int# (bSelAInt16X32 c 5#)), intToInt16# (word2Int# (bSelAInt16X32 c 6#)), intToInt16# (word2Int# (bSelAInt16X32 c 7#)), intToInt16# (word2Int# (bSelAInt16X32 c 8#)), intToInt16# (word2Int# (bSelAInt16X32 c 9#)), intToInt16# (word2Int# (bSelAInt16X32 c 10#)), intToInt16# (word2Int# (bSelAInt16X32 c 11#)), intToInt16# (word2Int# (bSelAInt16X32 c 12#)), intToInt16# (word2Int# (bSelAInt16X32 c 13#)), intToInt16# (word2Int# (bSelAInt16X32 c 14#)), intToInt16# (word2Int# (bSelAInt16X32 c 15#)), intToInt16# (word2Int# (bSelAInt16X32 c 16#)), intToInt16# (word2Int# (bSelAInt16X32 c 17#)), intToInt16# (word2Int# (bSelAInt16X32 c 18#)), intToInt16# (word2Int# (bSelAInt16X32 c 19#)), intToInt16# (word2Int# (bSelAInt16X32 c 20#)), intToInt16# (word2Int# (bSelAInt16X32 c 21#)), intToInt16# (word2Int# (bSelAInt16X32 c 22#)), intToInt16# (word2Int# (bSelAInt16X32 c 23#)), intToInt16# (word2Int# (bSelAInt16X32 c 24#)), intToInt16# (word2Int# (bSelAInt16X32 c 25#)), intToInt16# (word2Int# (bSelAInt16X32 c 26#)), intToInt16# (word2Int# (bSelAInt16X32 c 27#)), intToInt16# (word2Int# (bSelAInt16X32 c 28#)), intToInt16# (word2Int# (bSelAInt16X32 c 29#)), intToInt16# (word2Int# (bSelAInt16X32 c 30#)), intToInt16# (word2Int# (bSelAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bSelBInt16X32 c 0#)), intToInt16# (word2Int# (bSelBInt16X32 c 1#)), intToInt16# (word2Int# (bSelBInt16X32 c 2#)), intToInt16# (word2Int# (bSelBInt16X32 c 3#)), intToInt16# (word2Int# (bSelBInt16X32 c 4#)), intToInt16# (word2Int# (bSelBInt16X32 c 5#)), intToInt16# (word2Int# (bSelBInt16X32 c 6#)), intToInt16# (word2Int# (bSelBInt16X32 c 7#)), intToInt16# (word2Int# (bSelBInt16X32 c 8#)), intToInt16# (word2Int# (bSelBInt16X32 c 9#)), intToInt16# (word2Int# (bSelBInt16X32 c 10#)), intToInt16# (word2Int# (bSelBInt16X32 c 11#)), intToInt16# (word2Int# (bSelBInt16X32 c 12#)), intToInt16# (word2Int# (bSelBInt16X32 c 13#)), intToInt16# (word2Int# (bSelBInt16X32 c 14#)), intToInt16# (word2Int# (bSelBInt16X32 c 15#)), intToInt16# (word2Int# (bSelBInt16X32 c 16#)), intToInt16# (word2Int# (bSelBInt16X32 c 17#)), intToInt16# (word2Int# (bSelBInt16X32 c 18#)), intToInt16# (word2Int# (bSelBInt16X32 c 19#)), intToInt16# (word2Int# (bSelBInt16X32 c 20#)), intToInt16# (word2Int# (bSelBInt16X32 c 21#)), intToInt16# (word2Int# (bSelBInt16X32 c 22#)), intToInt16# (word2Int# (bSelBInt16X32 c 23#)), intToInt16# (word2Int# (bSelBInt16X32 c 24#)), intToInt16# (word2Int# (bSelBInt16X32 c 25#)), intToInt16# (word2Int# (bSelBInt16X32 c 26#)), intToInt16# (word2Int# (bSelBInt16X32 c 27#)), intToInt16# (word2Int# (bSelBInt16X32 c 28#)), intToInt16# (word2Int# (bSelBInt16X32 c 29#)), intToInt16# (word2Int# (bSelBInt16X32 c 30#)), intToInt16# (word2Int# (bSelBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int16ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int16ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int16ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int16ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int16ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int16ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int16ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int16ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int16ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int16ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int16ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int16ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int16ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int16ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int16ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int16ToInt# a31))
        63# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt16X32 #-}
wMaxInt16X32 :: Int# -> Int# -> Int#
wMaxInt16X32 c s =
  case unpackInt16X32# (maxInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bSelAInt16X32 c 0#)), intToInt16# (word2Int# (bSelAInt16X32 c 1#)), intToInt16# (word2Int# (bSelAInt16X32 c 2#)), intToInt16# (word2Int# (bSelAInt16X32 c 3#)), intToInt16# (word2Int# (bSelAInt16X32 c 4#)), intToInt16# (word2Int# (bSelAInt16X32 c 5#)), intToInt16# (word2Int# (bSelAInt16X32 c 6#)), intToInt16# (word2Int# (bSelAInt16X32 c 7#)), intToInt16# (word2Int# (bSelAInt16X32 c 8#)), intToInt16# (word2Int# (bSelAInt16X32 c 9#)), intToInt16# (word2Int# (bSelAInt16X32 c 10#)), intToInt16# (word2Int# (bSelAInt16X32 c 11#)), intToInt16# (word2Int# (bSelAInt16X32 c 12#)), intToInt16# (word2Int# (bSelAInt16X32 c 13#)), intToInt16# (word2Int# (bSelAInt16X32 c 14#)), intToInt16# (word2Int# (bSelAInt16X32 c 15#)), intToInt16# (word2Int# (bSelAInt16X32 c 16#)), intToInt16# (word2Int# (bSelAInt16X32 c 17#)), intToInt16# (word2Int# (bSelAInt16X32 c 18#)), intToInt16# (word2Int# (bSelAInt16X32 c 19#)), intToInt16# (word2Int# (bSelAInt16X32 c 20#)), intToInt16# (word2Int# (bSelAInt16X32 c 21#)), intToInt16# (word2Int# (bSelAInt16X32 c 22#)), intToInt16# (word2Int# (bSelAInt16X32 c 23#)), intToInt16# (word2Int# (bSelAInt16X32 c 24#)), intToInt16# (word2Int# (bSelAInt16X32 c 25#)), intToInt16# (word2Int# (bSelAInt16X32 c 26#)), intToInt16# (word2Int# (bSelAInt16X32 c 27#)), intToInt16# (word2Int# (bSelAInt16X32 c 28#)), intToInt16# (word2Int# (bSelAInt16X32 c 29#)), intToInt16# (word2Int# (bSelAInt16X32 c 30#)), intToInt16# (word2Int# (bSelAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bSelBInt16X32 c 0#)), intToInt16# (word2Int# (bSelBInt16X32 c 1#)), intToInt16# (word2Int# (bSelBInt16X32 c 2#)), intToInt16# (word2Int# (bSelBInt16X32 c 3#)), intToInt16# (word2Int# (bSelBInt16X32 c 4#)), intToInt16# (word2Int# (bSelBInt16X32 c 5#)), intToInt16# (word2Int# (bSelBInt16X32 c 6#)), intToInt16# (word2Int# (bSelBInt16X32 c 7#)), intToInt16# (word2Int# (bSelBInt16X32 c 8#)), intToInt16# (word2Int# (bSelBInt16X32 c 9#)), intToInt16# (word2Int# (bSelBInt16X32 c 10#)), intToInt16# (word2Int# (bSelBInt16X32 c 11#)), intToInt16# (word2Int# (bSelBInt16X32 c 12#)), intToInt16# (word2Int# (bSelBInt16X32 c 13#)), intToInt16# (word2Int# (bSelBInt16X32 c 14#)), intToInt16# (word2Int# (bSelBInt16X32 c 15#)), intToInt16# (word2Int# (bSelBInt16X32 c 16#)), intToInt16# (word2Int# (bSelBInt16X32 c 17#)), intToInt16# (word2Int# (bSelBInt16X32 c 18#)), intToInt16# (word2Int# (bSelBInt16X32 c 19#)), intToInt16# (word2Int# (bSelBInt16X32 c 20#)), intToInt16# (word2Int# (bSelBInt16X32 c 21#)), intToInt16# (word2Int# (bSelBInt16X32 c 22#)), intToInt16# (word2Int# (bSelBInt16X32 c 23#)), intToInt16# (word2Int# (bSelBInt16X32 c 24#)), intToInt16# (word2Int# (bSelBInt16X32 c 25#)), intToInt16# (word2Int# (bSelBInt16X32 c 26#)), intToInt16# (word2Int# (bSelBInt16X32 c 27#)), intToInt16# (word2Int# (bSelBInt16X32 c 28#)), intToInt16# (word2Int# (bSelBInt16X32 c 29#)), intToInt16# (word2Int# (bSelBInt16X32 c 30#)), intToInt16# (word2Int# (bSelBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (int2Word# (int16ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int16ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int16ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int16ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int16ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int16ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int16ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int16ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int16ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int16ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int16ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int16ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int16ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int16ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int16ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int16ToInt# a15))
        31# -> 0#
        32# -> word2Int# (int2Word# (int16ToInt# a16))
        33# -> 0#
        34# -> word2Int# (int2Word# (int16ToInt# a17))
        35# -> 0#
        36# -> word2Int# (int2Word# (int16ToInt# a18))
        37# -> 0#
        38# -> word2Int# (int2Word# (int16ToInt# a19))
        39# -> 0#
        40# -> word2Int# (int2Word# (int16ToInt# a20))
        41# -> 0#
        42# -> word2Int# (int2Word# (int16ToInt# a21))
        43# -> 0#
        44# -> word2Int# (int2Word# (int16ToInt# a22))
        45# -> 0#
        46# -> word2Int# (int2Word# (int16ToInt# a23))
        47# -> 0#
        48# -> word2Int# (int2Word# (int16ToInt# a24))
        49# -> 0#
        50# -> word2Int# (int2Word# (int16ToInt# a25))
        51# -> 0#
        52# -> word2Int# (int2Word# (int16ToInt# a26))
        53# -> 0#
        54# -> word2Int# (int2Word# (int16ToInt# a27))
        55# -> 0#
        56# -> word2Int# (int2Word# (int16ToInt# a28))
        57# -> 0#
        58# -> word2Int# (int2Word# (int16ToInt# a29))
        59# -> 0#
        60# -> word2Int# (int2Word# (int16ToInt# a30))
        61# -> 0#
        62# -> word2Int# (int2Word# (int16ToInt# a31))
        63# -> 0#
        _ -> -1#

bSelAInt32X4 :: Int# -> Int# -> Word#
bSelAInt32X4 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt32X4 :: Int# -> Int# -> Word#
bSelBInt32X4 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt32X4 #-}
wMinInt32X4 :: Int# -> Int# -> Int#
wMinInt32X4 c s =
  case unpackInt32X4# (minInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bSelAInt32X4 c 0#)), intToInt32# (word2Int# (bSelAInt32X4 c 1#)), intToInt32# (word2Int# (bSelAInt32X4 c 2#)), intToInt32# (word2Int# (bSelAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bSelBInt32X4 c 0#)), intToInt32# (word2Int# (bSelBInt32X4 c 1#)), intToInt32# (word2Int# (bSelBInt32X4 c 2#)), intToInt32# (word2Int# (bSelBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt32X4 #-}
wMaxInt32X4 :: Int# -> Int# -> Int#
wMaxInt32X4 c s =
  case unpackInt32X4# (maxInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bSelAInt32X4 c 0#)), intToInt32# (word2Int# (bSelAInt32X4 c 1#)), intToInt32# (word2Int# (bSelAInt32X4 c 2#)), intToInt32# (word2Int# (bSelAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bSelBInt32X4 c 0#)), intToInt32# (word2Int# (bSelBInt32X4 c 1#)), intToInt32# (word2Int# (bSelBInt32X4 c 2#)), intToInt32# (word2Int# (bSelBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        _ -> -1#

bSelAInt32X8 :: Int# -> Int# -> Word#
bSelAInt32X8 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt32X8 :: Int# -> Int# -> Word#
bSelBInt32X8 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt32X8 #-}
wMinInt32X8 :: Int# -> Int# -> Int#
wMinInt32X8 c s =
  case unpackInt32X8# (minInt32X8# (packInt32X8# (# intToInt32# (word2Int# (bSelAInt32X8 c 0#)), intToInt32# (word2Int# (bSelAInt32X8 c 1#)), intToInt32# (word2Int# (bSelAInt32X8 c 2#)), intToInt32# (word2Int# (bSelAInt32X8 c 3#)), intToInt32# (word2Int# (bSelAInt32X8 c 4#)), intToInt32# (word2Int# (bSelAInt32X8 c 5#)), intToInt32# (word2Int# (bSelAInt32X8 c 6#)), intToInt32# (word2Int# (bSelAInt32X8 c 7#)) #)) (packInt32X8# (# intToInt32# (word2Int# (bSelBInt32X8 c 0#)), intToInt32# (word2Int# (bSelBInt32X8 c 1#)), intToInt32# (word2Int# (bSelBInt32X8 c 2#)), intToInt32# (word2Int# (bSelBInt32X8 c 3#)), intToInt32# (word2Int# (bSelBInt32X8 c 4#)), intToInt32# (word2Int# (bSelBInt32X8 c 5#)), intToInt32# (word2Int# (bSelBInt32X8 c 6#)), intToInt32# (word2Int# (bSelBInt32X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt32X8 #-}
wMaxInt32X8 :: Int# -> Int# -> Int#
wMaxInt32X8 c s =
  case unpackInt32X8# (maxInt32X8# (packInt32X8# (# intToInt32# (word2Int# (bSelAInt32X8 c 0#)), intToInt32# (word2Int# (bSelAInt32X8 c 1#)), intToInt32# (word2Int# (bSelAInt32X8 c 2#)), intToInt32# (word2Int# (bSelAInt32X8 c 3#)), intToInt32# (word2Int# (bSelAInt32X8 c 4#)), intToInt32# (word2Int# (bSelAInt32X8 c 5#)), intToInt32# (word2Int# (bSelAInt32X8 c 6#)), intToInt32# (word2Int# (bSelAInt32X8 c 7#)) #)) (packInt32X8# (# intToInt32# (word2Int# (bSelBInt32X8 c 0#)), intToInt32# (word2Int# (bSelBInt32X8 c 1#)), intToInt32# (word2Int# (bSelBInt32X8 c 2#)), intToInt32# (word2Int# (bSelBInt32X8 c 3#)), intToInt32# (word2Int# (bSelBInt32X8 c 4#)), intToInt32# (word2Int# (bSelBInt32X8 c 5#)), intToInt32# (word2Int# (bSelBInt32X8 c 6#)), intToInt32# (word2Int# (bSelBInt32X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        _ -> -1#

bSelAInt32X16 :: Int# -> Int# -> Word#
bSelAInt32X16 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt32X16 :: Int# -> Int# -> Word#
bSelBInt32X16 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt32X16 #-}
wMinInt32X16 :: Int# -> Int# -> Int#
wMinInt32X16 c s =
  case unpackInt32X16# (minInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bSelAInt32X16 c 0#)), intToInt32# (word2Int# (bSelAInt32X16 c 1#)), intToInt32# (word2Int# (bSelAInt32X16 c 2#)), intToInt32# (word2Int# (bSelAInt32X16 c 3#)), intToInt32# (word2Int# (bSelAInt32X16 c 4#)), intToInt32# (word2Int# (bSelAInt32X16 c 5#)), intToInt32# (word2Int# (bSelAInt32X16 c 6#)), intToInt32# (word2Int# (bSelAInt32X16 c 7#)), intToInt32# (word2Int# (bSelAInt32X16 c 8#)), intToInt32# (word2Int# (bSelAInt32X16 c 9#)), intToInt32# (word2Int# (bSelAInt32X16 c 10#)), intToInt32# (word2Int# (bSelAInt32X16 c 11#)), intToInt32# (word2Int# (bSelAInt32X16 c 12#)), intToInt32# (word2Int# (bSelAInt32X16 c 13#)), intToInt32# (word2Int# (bSelAInt32X16 c 14#)), intToInt32# (word2Int# (bSelAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bSelBInt32X16 c 0#)), intToInt32# (word2Int# (bSelBInt32X16 c 1#)), intToInt32# (word2Int# (bSelBInt32X16 c 2#)), intToInt32# (word2Int# (bSelBInt32X16 c 3#)), intToInt32# (word2Int# (bSelBInt32X16 c 4#)), intToInt32# (word2Int# (bSelBInt32X16 c 5#)), intToInt32# (word2Int# (bSelBInt32X16 c 6#)), intToInt32# (word2Int# (bSelBInt32X16 c 7#)), intToInt32# (word2Int# (bSelBInt32X16 c 8#)), intToInt32# (word2Int# (bSelBInt32X16 c 9#)), intToInt32# (word2Int# (bSelBInt32X16 c 10#)), intToInt32# (word2Int# (bSelBInt32X16 c 11#)), intToInt32# (word2Int# (bSelBInt32X16 c 12#)), intToInt32# (word2Int# (bSelBInt32X16 c 13#)), intToInt32# (word2Int# (bSelBInt32X16 c 14#)), intToInt32# (word2Int# (bSelBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int32ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int32ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int32ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int32ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int32ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int32ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int32ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int32ToInt# a15))
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt32X16 #-}
wMaxInt32X16 :: Int# -> Int# -> Int#
wMaxInt32X16 c s =
  case unpackInt32X16# (maxInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bSelAInt32X16 c 0#)), intToInt32# (word2Int# (bSelAInt32X16 c 1#)), intToInt32# (word2Int# (bSelAInt32X16 c 2#)), intToInt32# (word2Int# (bSelAInt32X16 c 3#)), intToInt32# (word2Int# (bSelAInt32X16 c 4#)), intToInt32# (word2Int# (bSelAInt32X16 c 5#)), intToInt32# (word2Int# (bSelAInt32X16 c 6#)), intToInt32# (word2Int# (bSelAInt32X16 c 7#)), intToInt32# (word2Int# (bSelAInt32X16 c 8#)), intToInt32# (word2Int# (bSelAInt32X16 c 9#)), intToInt32# (word2Int# (bSelAInt32X16 c 10#)), intToInt32# (word2Int# (bSelAInt32X16 c 11#)), intToInt32# (word2Int# (bSelAInt32X16 c 12#)), intToInt32# (word2Int# (bSelAInt32X16 c 13#)), intToInt32# (word2Int# (bSelAInt32X16 c 14#)), intToInt32# (word2Int# (bSelAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bSelBInt32X16 c 0#)), intToInt32# (word2Int# (bSelBInt32X16 c 1#)), intToInt32# (word2Int# (bSelBInt32X16 c 2#)), intToInt32# (word2Int# (bSelBInt32X16 c 3#)), intToInt32# (word2Int# (bSelBInt32X16 c 4#)), intToInt32# (word2Int# (bSelBInt32X16 c 5#)), intToInt32# (word2Int# (bSelBInt32X16 c 6#)), intToInt32# (word2Int# (bSelBInt32X16 c 7#)), intToInt32# (word2Int# (bSelBInt32X16 c 8#)), intToInt32# (word2Int# (bSelBInt32X16 c 9#)), intToInt32# (word2Int# (bSelBInt32X16 c 10#)), intToInt32# (word2Int# (bSelBInt32X16 c 11#)), intToInt32# (word2Int# (bSelBInt32X16 c 12#)), intToInt32# (word2Int# (bSelBInt32X16 c 13#)), intToInt32# (word2Int# (bSelBInt32X16 c 14#)), intToInt32# (word2Int# (bSelBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (int2Word# (int32ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int32ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int32ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int32ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int32ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int32ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int32ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int32ToInt# a7))
        15# -> 0#
        16# -> word2Int# (int2Word# (int32ToInt# a8))
        17# -> 0#
        18# -> word2Int# (int2Word# (int32ToInt# a9))
        19# -> 0#
        20# -> word2Int# (int2Word# (int32ToInt# a10))
        21# -> 0#
        22# -> word2Int# (int2Word# (int32ToInt# a11))
        23# -> 0#
        24# -> word2Int# (int2Word# (int32ToInt# a12))
        25# -> 0#
        26# -> word2Int# (int2Word# (int32ToInt# a13))
        27# -> 0#
        28# -> word2Int# (int2Word# (int32ToInt# a14))
        29# -> 0#
        30# -> word2Int# (int2Word# (int32ToInt# a15))
        31# -> 0#
        _ -> -1#

bSelAInt64X2 :: Int# -> Int# -> Word#
bSelAInt64X2 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X2 :: Int# -> Int# -> Word#
bSelBInt64X2 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt64X2 #-}
wMinInt64X2 :: Int# -> Int# -> Int#
wMinInt64X2 c s =
  case unpackInt64X2# (minInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bSelAInt64X2 c 0#)), intToInt64# (word2Int# (bSelAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bSelBInt64X2 c 0#)), intToInt64# (word2Int# (bSelBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt64X2 #-}
wMaxInt64X2 :: Int# -> Int# -> Int#
wMaxInt64X2 c s =
  case unpackInt64X2# (maxInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bSelAInt64X2 c 0#)), intToInt64# (word2Int# (bSelAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bSelBInt64X2 c 0#)), intToInt64# (word2Int# (bSelBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        _ -> -1#

bSelAInt64X4 :: Int# -> Int# -> Word#
bSelAInt64X4 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X4 :: Int# -> Int# -> Word#
bSelBInt64X4 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt64X4 #-}
wMinInt64X4 :: Int# -> Int# -> Int#
wMinInt64X4 c s =
  case unpackInt64X4# (minInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bSelAInt64X4 c 0#)), intToInt64# (word2Int# (bSelAInt64X4 c 1#)), intToInt64# (word2Int# (bSelAInt64X4 c 2#)), intToInt64# (word2Int# (bSelAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bSelBInt64X4 c 0#)), intToInt64# (word2Int# (bSelBInt64X4 c 1#)), intToInt64# (word2Int# (bSelBInt64X4 c 2#)), intToInt64# (word2Int# (bSelBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt64X4 #-}
wMaxInt64X4 :: Int# -> Int# -> Int#
wMaxInt64X4 c s =
  case unpackInt64X4# (maxInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bSelAInt64X4 c 0#)), intToInt64# (word2Int# (bSelAInt64X4 c 1#)), intToInt64# (word2Int# (bSelAInt64X4 c 2#)), intToInt64# (word2Int# (bSelAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bSelBInt64X4 c 0#)), intToInt64# (word2Int# (bSelBInt64X4 c 1#)), intToInt64# (word2Int# (bSelBInt64X4 c 2#)), intToInt64# (word2Int# (bSelBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        _ -> -1#

bSelAInt64X8 :: Int# -> Int# -> Word#
bSelAInt64X8 c i = case c of
  0# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBInt64X8 :: Int# -> Int# -> Word#
bSelBInt64X8 c i = case c of
  0# -> plusWord# 11## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# ((int2Word# (negateInt# 7#))) (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinInt64X8 #-}
wMinInt64X8 :: Int# -> Int# -> Int#
wMinInt64X8 c s =
  case unpackInt64X8# (minInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bSelAInt64X8 c 0#)), intToInt64# (word2Int# (bSelAInt64X8 c 1#)), intToInt64# (word2Int# (bSelAInt64X8 c 2#)), intToInt64# (word2Int# (bSelAInt64X8 c 3#)), intToInt64# (word2Int# (bSelAInt64X8 c 4#)), intToInt64# (word2Int# (bSelAInt64X8 c 5#)), intToInt64# (word2Int# (bSelAInt64X8 c 6#)), intToInt64# (word2Int# (bSelAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bSelBInt64X8 c 0#)), intToInt64# (word2Int# (bSelBInt64X8 c 1#)), intToInt64# (word2Int# (bSelBInt64X8 c 2#)), intToInt64# (word2Int# (bSelBInt64X8 c 3#)), intToInt64# (word2Int# (bSelBInt64X8 c 4#)), intToInt64# (word2Int# (bSelBInt64X8 c 5#)), intToInt64# (word2Int# (bSelBInt64X8 c 6#)), intToInt64# (word2Int# (bSelBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int64ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int64ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int64ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int64ToInt# a7))
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxInt64X8 #-}
wMaxInt64X8 :: Int# -> Int# -> Int#
wMaxInt64X8 c s =
  case unpackInt64X8# (maxInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bSelAInt64X8 c 0#)), intToInt64# (word2Int# (bSelAInt64X8 c 1#)), intToInt64# (word2Int# (bSelAInt64X8 c 2#)), intToInt64# (word2Int# (bSelAInt64X8 c 3#)), intToInt64# (word2Int# (bSelAInt64X8 c 4#)), intToInt64# (word2Int# (bSelAInt64X8 c 5#)), intToInt64# (word2Int# (bSelAInt64X8 c 6#)), intToInt64# (word2Int# (bSelAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bSelBInt64X8 c 0#)), intToInt64# (word2Int# (bSelBInt64X8 c 1#)), intToInt64# (word2Int# (bSelBInt64X8 c 2#)), intToInt64# (word2Int# (bSelBInt64X8 c 3#)), intToInt64# (word2Int# (bSelBInt64X8 c 4#)), intToInt64# (word2Int# (bSelBInt64X8 c 5#)), intToInt64# (word2Int# (bSelBInt64X8 c 6#)), intToInt64# (word2Int# (bSelBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (int2Word# (int64ToInt# a0))
        1# -> 0#
        2# -> word2Int# (int2Word# (int64ToInt# a1))
        3# -> 0#
        4# -> word2Int# (int2Word# (int64ToInt# a2))
        5# -> 0#
        6# -> word2Int# (int2Word# (int64ToInt# a3))
        7# -> 0#
        8# -> word2Int# (int2Word# (int64ToInt# a4))
        9# -> 0#
        10# -> word2Int# (int2Word# (int64ToInt# a5))
        11# -> 0#
        12# -> word2Int# (int2Word# (int64ToInt# a6))
        13# -> 0#
        14# -> word2Int# (int2Word# (int64ToInt# a7))
        15# -> 0#
        _ -> -1#

bSelAWord8X16 :: Int# -> Int# -> Word#
bSelAWord8X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X16 :: Int# -> Int# -> Word#
bSelBWord8X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord8X16 #-}
wMinWord8X16 :: Int# -> Int# -> Int#
wMinWord8X16 c s =
  case unpackWord8X16# (minWord8X16# (packWord8X16# (# wordToWord8# (bSelAWord8X16 c 0#), wordToWord8# (bSelAWord8X16 c 1#), wordToWord8# (bSelAWord8X16 c 2#), wordToWord8# (bSelAWord8X16 c 3#), wordToWord8# (bSelAWord8X16 c 4#), wordToWord8# (bSelAWord8X16 c 5#), wordToWord8# (bSelAWord8X16 c 6#), wordToWord8# (bSelAWord8X16 c 7#), wordToWord8# (bSelAWord8X16 c 8#), wordToWord8# (bSelAWord8X16 c 9#), wordToWord8# (bSelAWord8X16 c 10#), wordToWord8# (bSelAWord8X16 c 11#), wordToWord8# (bSelAWord8X16 c 12#), wordToWord8# (bSelAWord8X16 c 13#), wordToWord8# (bSelAWord8X16 c 14#), wordToWord8# (bSelAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bSelBWord8X16 c 0#), wordToWord8# (bSelBWord8X16 c 1#), wordToWord8# (bSelBWord8X16 c 2#), wordToWord8# (bSelBWord8X16 c 3#), wordToWord8# (bSelBWord8X16 c 4#), wordToWord8# (bSelBWord8X16 c 5#), wordToWord8# (bSelBWord8X16 c 6#), wordToWord8# (bSelBWord8X16 c 7#), wordToWord8# (bSelBWord8X16 c 8#), wordToWord8# (bSelBWord8X16 c 9#), wordToWord8# (bSelBWord8X16 c 10#), wordToWord8# (bSelBWord8X16 c 11#), wordToWord8# (bSelBWord8X16 c 12#), wordToWord8# (bSelBWord8X16 c 13#), wordToWord8# (bSelBWord8X16 c 14#), wordToWord8# (bSelBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord8X16 #-}
wMaxWord8X16 :: Int# -> Int# -> Int#
wMaxWord8X16 c s =
  case unpackWord8X16# (maxWord8X16# (packWord8X16# (# wordToWord8# (bSelAWord8X16 c 0#), wordToWord8# (bSelAWord8X16 c 1#), wordToWord8# (bSelAWord8X16 c 2#), wordToWord8# (bSelAWord8X16 c 3#), wordToWord8# (bSelAWord8X16 c 4#), wordToWord8# (bSelAWord8X16 c 5#), wordToWord8# (bSelAWord8X16 c 6#), wordToWord8# (bSelAWord8X16 c 7#), wordToWord8# (bSelAWord8X16 c 8#), wordToWord8# (bSelAWord8X16 c 9#), wordToWord8# (bSelAWord8X16 c 10#), wordToWord8# (bSelAWord8X16 c 11#), wordToWord8# (bSelAWord8X16 c 12#), wordToWord8# (bSelAWord8X16 c 13#), wordToWord8# (bSelAWord8X16 c 14#), wordToWord8# (bSelAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bSelBWord8X16 c 0#), wordToWord8# (bSelBWord8X16 c 1#), wordToWord8# (bSelBWord8X16 c 2#), wordToWord8# (bSelBWord8X16 c 3#), wordToWord8# (bSelBWord8X16 c 4#), wordToWord8# (bSelBWord8X16 c 5#), wordToWord8# (bSelBWord8X16 c 6#), wordToWord8# (bSelBWord8X16 c 7#), wordToWord8# (bSelBWord8X16 c 8#), wordToWord8# (bSelBWord8X16 c 9#), wordToWord8# (bSelBWord8X16 c 10#), wordToWord8# (bSelBWord8X16 c 11#), wordToWord8# (bSelBWord8X16 c 12#), wordToWord8# (bSelBWord8X16 c 13#), wordToWord8# (bSelBWord8X16 c 14#), wordToWord8# (bSelBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        _ -> -1#

bSelAWord8X32 :: Int# -> Int# -> Word#
bSelAWord8X32 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X32 :: Int# -> Int# -> Word#
bSelBWord8X32 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord8X32 #-}
wMinWord8X32 :: Int# -> Int# -> Int#
wMinWord8X32 c s =
  case unpackWord8X32# (minWord8X32# (packWord8X32# (# wordToWord8# (bSelAWord8X32 c 0#), wordToWord8# (bSelAWord8X32 c 1#), wordToWord8# (bSelAWord8X32 c 2#), wordToWord8# (bSelAWord8X32 c 3#), wordToWord8# (bSelAWord8X32 c 4#), wordToWord8# (bSelAWord8X32 c 5#), wordToWord8# (bSelAWord8X32 c 6#), wordToWord8# (bSelAWord8X32 c 7#), wordToWord8# (bSelAWord8X32 c 8#), wordToWord8# (bSelAWord8X32 c 9#), wordToWord8# (bSelAWord8X32 c 10#), wordToWord8# (bSelAWord8X32 c 11#), wordToWord8# (bSelAWord8X32 c 12#), wordToWord8# (bSelAWord8X32 c 13#), wordToWord8# (bSelAWord8X32 c 14#), wordToWord8# (bSelAWord8X32 c 15#), wordToWord8# (bSelAWord8X32 c 16#), wordToWord8# (bSelAWord8X32 c 17#), wordToWord8# (bSelAWord8X32 c 18#), wordToWord8# (bSelAWord8X32 c 19#), wordToWord8# (bSelAWord8X32 c 20#), wordToWord8# (bSelAWord8X32 c 21#), wordToWord8# (bSelAWord8X32 c 22#), wordToWord8# (bSelAWord8X32 c 23#), wordToWord8# (bSelAWord8X32 c 24#), wordToWord8# (bSelAWord8X32 c 25#), wordToWord8# (bSelAWord8X32 c 26#), wordToWord8# (bSelAWord8X32 c 27#), wordToWord8# (bSelAWord8X32 c 28#), wordToWord8# (bSelAWord8X32 c 29#), wordToWord8# (bSelAWord8X32 c 30#), wordToWord8# (bSelAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bSelBWord8X32 c 0#), wordToWord8# (bSelBWord8X32 c 1#), wordToWord8# (bSelBWord8X32 c 2#), wordToWord8# (bSelBWord8X32 c 3#), wordToWord8# (bSelBWord8X32 c 4#), wordToWord8# (bSelBWord8X32 c 5#), wordToWord8# (bSelBWord8X32 c 6#), wordToWord8# (bSelBWord8X32 c 7#), wordToWord8# (bSelBWord8X32 c 8#), wordToWord8# (bSelBWord8X32 c 9#), wordToWord8# (bSelBWord8X32 c 10#), wordToWord8# (bSelBWord8X32 c 11#), wordToWord8# (bSelBWord8X32 c 12#), wordToWord8# (bSelBWord8X32 c 13#), wordToWord8# (bSelBWord8X32 c 14#), wordToWord8# (bSelBWord8X32 c 15#), wordToWord8# (bSelBWord8X32 c 16#), wordToWord8# (bSelBWord8X32 c 17#), wordToWord8# (bSelBWord8X32 c 18#), wordToWord8# (bSelBWord8X32 c 19#), wordToWord8# (bSelBWord8X32 c 20#), wordToWord8# (bSelBWord8X32 c 21#), wordToWord8# (bSelBWord8X32 c 22#), wordToWord8# (bSelBWord8X32 c 23#), wordToWord8# (bSelBWord8X32 c 24#), wordToWord8# (bSelBWord8X32 c 25#), wordToWord8# (bSelBWord8X32 c 26#), wordToWord8# (bSelBWord8X32 c 27#), wordToWord8# (bSelBWord8X32 c 28#), wordToWord8# (bSelBWord8X32 c 29#), wordToWord8# (bSelBWord8X32 c 30#), wordToWord8# (bSelBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord8X32 #-}
wMaxWord8X32 :: Int# -> Int# -> Int#
wMaxWord8X32 c s =
  case unpackWord8X32# (maxWord8X32# (packWord8X32# (# wordToWord8# (bSelAWord8X32 c 0#), wordToWord8# (bSelAWord8X32 c 1#), wordToWord8# (bSelAWord8X32 c 2#), wordToWord8# (bSelAWord8X32 c 3#), wordToWord8# (bSelAWord8X32 c 4#), wordToWord8# (bSelAWord8X32 c 5#), wordToWord8# (bSelAWord8X32 c 6#), wordToWord8# (bSelAWord8X32 c 7#), wordToWord8# (bSelAWord8X32 c 8#), wordToWord8# (bSelAWord8X32 c 9#), wordToWord8# (bSelAWord8X32 c 10#), wordToWord8# (bSelAWord8X32 c 11#), wordToWord8# (bSelAWord8X32 c 12#), wordToWord8# (bSelAWord8X32 c 13#), wordToWord8# (bSelAWord8X32 c 14#), wordToWord8# (bSelAWord8X32 c 15#), wordToWord8# (bSelAWord8X32 c 16#), wordToWord8# (bSelAWord8X32 c 17#), wordToWord8# (bSelAWord8X32 c 18#), wordToWord8# (bSelAWord8X32 c 19#), wordToWord8# (bSelAWord8X32 c 20#), wordToWord8# (bSelAWord8X32 c 21#), wordToWord8# (bSelAWord8X32 c 22#), wordToWord8# (bSelAWord8X32 c 23#), wordToWord8# (bSelAWord8X32 c 24#), wordToWord8# (bSelAWord8X32 c 25#), wordToWord8# (bSelAWord8X32 c 26#), wordToWord8# (bSelAWord8X32 c 27#), wordToWord8# (bSelAWord8X32 c 28#), wordToWord8# (bSelAWord8X32 c 29#), wordToWord8# (bSelAWord8X32 c 30#), wordToWord8# (bSelAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bSelBWord8X32 c 0#), wordToWord8# (bSelBWord8X32 c 1#), wordToWord8# (bSelBWord8X32 c 2#), wordToWord8# (bSelBWord8X32 c 3#), wordToWord8# (bSelBWord8X32 c 4#), wordToWord8# (bSelBWord8X32 c 5#), wordToWord8# (bSelBWord8X32 c 6#), wordToWord8# (bSelBWord8X32 c 7#), wordToWord8# (bSelBWord8X32 c 8#), wordToWord8# (bSelBWord8X32 c 9#), wordToWord8# (bSelBWord8X32 c 10#), wordToWord8# (bSelBWord8X32 c 11#), wordToWord8# (bSelBWord8X32 c 12#), wordToWord8# (bSelBWord8X32 c 13#), wordToWord8# (bSelBWord8X32 c 14#), wordToWord8# (bSelBWord8X32 c 15#), wordToWord8# (bSelBWord8X32 c 16#), wordToWord8# (bSelBWord8X32 c 17#), wordToWord8# (bSelBWord8X32 c 18#), wordToWord8# (bSelBWord8X32 c 19#), wordToWord8# (bSelBWord8X32 c 20#), wordToWord8# (bSelBWord8X32 c 21#), wordToWord8# (bSelBWord8X32 c 22#), wordToWord8# (bSelBWord8X32 c 23#), wordToWord8# (bSelBWord8X32 c 24#), wordToWord8# (bSelBWord8X32 c 25#), wordToWord8# (bSelBWord8X32 c 26#), wordToWord8# (bSelBWord8X32 c 27#), wordToWord8# (bSelBWord8X32 c 28#), wordToWord8# (bSelBWord8X32 c 29#), wordToWord8# (bSelBWord8X32 c 30#), wordToWord8# (bSelBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        _ -> -1#

bSelAWord8X64 :: Int# -> Int# -> Word#
bSelAWord8X64 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord8X64 :: Int# -> Int# -> Word#
bSelBWord8X64 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord8X64 #-}
wMinWord8X64 :: Int# -> Int# -> Int#
wMinWord8X64 c s =
  case unpackWord8X64# (minWord8X64# (packWord8X64# (# wordToWord8# (bSelAWord8X64 c 0#), wordToWord8# (bSelAWord8X64 c 1#), wordToWord8# (bSelAWord8X64 c 2#), wordToWord8# (bSelAWord8X64 c 3#), wordToWord8# (bSelAWord8X64 c 4#), wordToWord8# (bSelAWord8X64 c 5#), wordToWord8# (bSelAWord8X64 c 6#), wordToWord8# (bSelAWord8X64 c 7#), wordToWord8# (bSelAWord8X64 c 8#), wordToWord8# (bSelAWord8X64 c 9#), wordToWord8# (bSelAWord8X64 c 10#), wordToWord8# (bSelAWord8X64 c 11#), wordToWord8# (bSelAWord8X64 c 12#), wordToWord8# (bSelAWord8X64 c 13#), wordToWord8# (bSelAWord8X64 c 14#), wordToWord8# (bSelAWord8X64 c 15#), wordToWord8# (bSelAWord8X64 c 16#), wordToWord8# (bSelAWord8X64 c 17#), wordToWord8# (bSelAWord8X64 c 18#), wordToWord8# (bSelAWord8X64 c 19#), wordToWord8# (bSelAWord8X64 c 20#), wordToWord8# (bSelAWord8X64 c 21#), wordToWord8# (bSelAWord8X64 c 22#), wordToWord8# (bSelAWord8X64 c 23#), wordToWord8# (bSelAWord8X64 c 24#), wordToWord8# (bSelAWord8X64 c 25#), wordToWord8# (bSelAWord8X64 c 26#), wordToWord8# (bSelAWord8X64 c 27#), wordToWord8# (bSelAWord8X64 c 28#), wordToWord8# (bSelAWord8X64 c 29#), wordToWord8# (bSelAWord8X64 c 30#), wordToWord8# (bSelAWord8X64 c 31#), wordToWord8# (bSelAWord8X64 c 32#), wordToWord8# (bSelAWord8X64 c 33#), wordToWord8# (bSelAWord8X64 c 34#), wordToWord8# (bSelAWord8X64 c 35#), wordToWord8# (bSelAWord8X64 c 36#), wordToWord8# (bSelAWord8X64 c 37#), wordToWord8# (bSelAWord8X64 c 38#), wordToWord8# (bSelAWord8X64 c 39#), wordToWord8# (bSelAWord8X64 c 40#), wordToWord8# (bSelAWord8X64 c 41#), wordToWord8# (bSelAWord8X64 c 42#), wordToWord8# (bSelAWord8X64 c 43#), wordToWord8# (bSelAWord8X64 c 44#), wordToWord8# (bSelAWord8X64 c 45#), wordToWord8# (bSelAWord8X64 c 46#), wordToWord8# (bSelAWord8X64 c 47#), wordToWord8# (bSelAWord8X64 c 48#), wordToWord8# (bSelAWord8X64 c 49#), wordToWord8# (bSelAWord8X64 c 50#), wordToWord8# (bSelAWord8X64 c 51#), wordToWord8# (bSelAWord8X64 c 52#), wordToWord8# (bSelAWord8X64 c 53#), wordToWord8# (bSelAWord8X64 c 54#), wordToWord8# (bSelAWord8X64 c 55#), wordToWord8# (bSelAWord8X64 c 56#), wordToWord8# (bSelAWord8X64 c 57#), wordToWord8# (bSelAWord8X64 c 58#), wordToWord8# (bSelAWord8X64 c 59#), wordToWord8# (bSelAWord8X64 c 60#), wordToWord8# (bSelAWord8X64 c 61#), wordToWord8# (bSelAWord8X64 c 62#), wordToWord8# (bSelAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bSelBWord8X64 c 0#), wordToWord8# (bSelBWord8X64 c 1#), wordToWord8# (bSelBWord8X64 c 2#), wordToWord8# (bSelBWord8X64 c 3#), wordToWord8# (bSelBWord8X64 c 4#), wordToWord8# (bSelBWord8X64 c 5#), wordToWord8# (bSelBWord8X64 c 6#), wordToWord8# (bSelBWord8X64 c 7#), wordToWord8# (bSelBWord8X64 c 8#), wordToWord8# (bSelBWord8X64 c 9#), wordToWord8# (bSelBWord8X64 c 10#), wordToWord8# (bSelBWord8X64 c 11#), wordToWord8# (bSelBWord8X64 c 12#), wordToWord8# (bSelBWord8X64 c 13#), wordToWord8# (bSelBWord8X64 c 14#), wordToWord8# (bSelBWord8X64 c 15#), wordToWord8# (bSelBWord8X64 c 16#), wordToWord8# (bSelBWord8X64 c 17#), wordToWord8# (bSelBWord8X64 c 18#), wordToWord8# (bSelBWord8X64 c 19#), wordToWord8# (bSelBWord8X64 c 20#), wordToWord8# (bSelBWord8X64 c 21#), wordToWord8# (bSelBWord8X64 c 22#), wordToWord8# (bSelBWord8X64 c 23#), wordToWord8# (bSelBWord8X64 c 24#), wordToWord8# (bSelBWord8X64 c 25#), wordToWord8# (bSelBWord8X64 c 26#), wordToWord8# (bSelBWord8X64 c 27#), wordToWord8# (bSelBWord8X64 c 28#), wordToWord8# (bSelBWord8X64 c 29#), wordToWord8# (bSelBWord8X64 c 30#), wordToWord8# (bSelBWord8X64 c 31#), wordToWord8# (bSelBWord8X64 c 32#), wordToWord8# (bSelBWord8X64 c 33#), wordToWord8# (bSelBWord8X64 c 34#), wordToWord8# (bSelBWord8X64 c 35#), wordToWord8# (bSelBWord8X64 c 36#), wordToWord8# (bSelBWord8X64 c 37#), wordToWord8# (bSelBWord8X64 c 38#), wordToWord8# (bSelBWord8X64 c 39#), wordToWord8# (bSelBWord8X64 c 40#), wordToWord8# (bSelBWord8X64 c 41#), wordToWord8# (bSelBWord8X64 c 42#), wordToWord8# (bSelBWord8X64 c 43#), wordToWord8# (bSelBWord8X64 c 44#), wordToWord8# (bSelBWord8X64 c 45#), wordToWord8# (bSelBWord8X64 c 46#), wordToWord8# (bSelBWord8X64 c 47#), wordToWord8# (bSelBWord8X64 c 48#), wordToWord8# (bSelBWord8X64 c 49#), wordToWord8# (bSelBWord8X64 c 50#), wordToWord8# (bSelBWord8X64 c 51#), wordToWord8# (bSelBWord8X64 c 52#), wordToWord8# (bSelBWord8X64 c 53#), wordToWord8# (bSelBWord8X64 c 54#), wordToWord8# (bSelBWord8X64 c 55#), wordToWord8# (bSelBWord8X64 c 56#), wordToWord8# (bSelBWord8X64 c 57#), wordToWord8# (bSelBWord8X64 c 58#), wordToWord8# (bSelBWord8X64 c 59#), wordToWord8# (bSelBWord8X64 c 60#), wordToWord8# (bSelBWord8X64 c 61#), wordToWord8# (bSelBWord8X64 c 62#), wordToWord8# (bSelBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        64# -> word2Int# (word8ToWord# a32)
        65# -> 0#
        66# -> word2Int# (word8ToWord# a33)
        67# -> 0#
        68# -> word2Int# (word8ToWord# a34)
        69# -> 0#
        70# -> word2Int# (word8ToWord# a35)
        71# -> 0#
        72# -> word2Int# (word8ToWord# a36)
        73# -> 0#
        74# -> word2Int# (word8ToWord# a37)
        75# -> 0#
        76# -> word2Int# (word8ToWord# a38)
        77# -> 0#
        78# -> word2Int# (word8ToWord# a39)
        79# -> 0#
        80# -> word2Int# (word8ToWord# a40)
        81# -> 0#
        82# -> word2Int# (word8ToWord# a41)
        83# -> 0#
        84# -> word2Int# (word8ToWord# a42)
        85# -> 0#
        86# -> word2Int# (word8ToWord# a43)
        87# -> 0#
        88# -> word2Int# (word8ToWord# a44)
        89# -> 0#
        90# -> word2Int# (word8ToWord# a45)
        91# -> 0#
        92# -> word2Int# (word8ToWord# a46)
        93# -> 0#
        94# -> word2Int# (word8ToWord# a47)
        95# -> 0#
        96# -> word2Int# (word8ToWord# a48)
        97# -> 0#
        98# -> word2Int# (word8ToWord# a49)
        99# -> 0#
        100# -> word2Int# (word8ToWord# a50)
        101# -> 0#
        102# -> word2Int# (word8ToWord# a51)
        103# -> 0#
        104# -> word2Int# (word8ToWord# a52)
        105# -> 0#
        106# -> word2Int# (word8ToWord# a53)
        107# -> 0#
        108# -> word2Int# (word8ToWord# a54)
        109# -> 0#
        110# -> word2Int# (word8ToWord# a55)
        111# -> 0#
        112# -> word2Int# (word8ToWord# a56)
        113# -> 0#
        114# -> word2Int# (word8ToWord# a57)
        115# -> 0#
        116# -> word2Int# (word8ToWord# a58)
        117# -> 0#
        118# -> word2Int# (word8ToWord# a59)
        119# -> 0#
        120# -> word2Int# (word8ToWord# a60)
        121# -> 0#
        122# -> word2Int# (word8ToWord# a61)
        123# -> 0#
        124# -> word2Int# (word8ToWord# a62)
        125# -> 0#
        126# -> word2Int# (word8ToWord# a63)
        127# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord8X64 #-}
wMaxWord8X64 :: Int# -> Int# -> Int#
wMaxWord8X64 c s =
  case unpackWord8X64# (maxWord8X64# (packWord8X64# (# wordToWord8# (bSelAWord8X64 c 0#), wordToWord8# (bSelAWord8X64 c 1#), wordToWord8# (bSelAWord8X64 c 2#), wordToWord8# (bSelAWord8X64 c 3#), wordToWord8# (bSelAWord8X64 c 4#), wordToWord8# (bSelAWord8X64 c 5#), wordToWord8# (bSelAWord8X64 c 6#), wordToWord8# (bSelAWord8X64 c 7#), wordToWord8# (bSelAWord8X64 c 8#), wordToWord8# (bSelAWord8X64 c 9#), wordToWord8# (bSelAWord8X64 c 10#), wordToWord8# (bSelAWord8X64 c 11#), wordToWord8# (bSelAWord8X64 c 12#), wordToWord8# (bSelAWord8X64 c 13#), wordToWord8# (bSelAWord8X64 c 14#), wordToWord8# (bSelAWord8X64 c 15#), wordToWord8# (bSelAWord8X64 c 16#), wordToWord8# (bSelAWord8X64 c 17#), wordToWord8# (bSelAWord8X64 c 18#), wordToWord8# (bSelAWord8X64 c 19#), wordToWord8# (bSelAWord8X64 c 20#), wordToWord8# (bSelAWord8X64 c 21#), wordToWord8# (bSelAWord8X64 c 22#), wordToWord8# (bSelAWord8X64 c 23#), wordToWord8# (bSelAWord8X64 c 24#), wordToWord8# (bSelAWord8X64 c 25#), wordToWord8# (bSelAWord8X64 c 26#), wordToWord8# (bSelAWord8X64 c 27#), wordToWord8# (bSelAWord8X64 c 28#), wordToWord8# (bSelAWord8X64 c 29#), wordToWord8# (bSelAWord8X64 c 30#), wordToWord8# (bSelAWord8X64 c 31#), wordToWord8# (bSelAWord8X64 c 32#), wordToWord8# (bSelAWord8X64 c 33#), wordToWord8# (bSelAWord8X64 c 34#), wordToWord8# (bSelAWord8X64 c 35#), wordToWord8# (bSelAWord8X64 c 36#), wordToWord8# (bSelAWord8X64 c 37#), wordToWord8# (bSelAWord8X64 c 38#), wordToWord8# (bSelAWord8X64 c 39#), wordToWord8# (bSelAWord8X64 c 40#), wordToWord8# (bSelAWord8X64 c 41#), wordToWord8# (bSelAWord8X64 c 42#), wordToWord8# (bSelAWord8X64 c 43#), wordToWord8# (bSelAWord8X64 c 44#), wordToWord8# (bSelAWord8X64 c 45#), wordToWord8# (bSelAWord8X64 c 46#), wordToWord8# (bSelAWord8X64 c 47#), wordToWord8# (bSelAWord8X64 c 48#), wordToWord8# (bSelAWord8X64 c 49#), wordToWord8# (bSelAWord8X64 c 50#), wordToWord8# (bSelAWord8X64 c 51#), wordToWord8# (bSelAWord8X64 c 52#), wordToWord8# (bSelAWord8X64 c 53#), wordToWord8# (bSelAWord8X64 c 54#), wordToWord8# (bSelAWord8X64 c 55#), wordToWord8# (bSelAWord8X64 c 56#), wordToWord8# (bSelAWord8X64 c 57#), wordToWord8# (bSelAWord8X64 c 58#), wordToWord8# (bSelAWord8X64 c 59#), wordToWord8# (bSelAWord8X64 c 60#), wordToWord8# (bSelAWord8X64 c 61#), wordToWord8# (bSelAWord8X64 c 62#), wordToWord8# (bSelAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bSelBWord8X64 c 0#), wordToWord8# (bSelBWord8X64 c 1#), wordToWord8# (bSelBWord8X64 c 2#), wordToWord8# (bSelBWord8X64 c 3#), wordToWord8# (bSelBWord8X64 c 4#), wordToWord8# (bSelBWord8X64 c 5#), wordToWord8# (bSelBWord8X64 c 6#), wordToWord8# (bSelBWord8X64 c 7#), wordToWord8# (bSelBWord8X64 c 8#), wordToWord8# (bSelBWord8X64 c 9#), wordToWord8# (bSelBWord8X64 c 10#), wordToWord8# (bSelBWord8X64 c 11#), wordToWord8# (bSelBWord8X64 c 12#), wordToWord8# (bSelBWord8X64 c 13#), wordToWord8# (bSelBWord8X64 c 14#), wordToWord8# (bSelBWord8X64 c 15#), wordToWord8# (bSelBWord8X64 c 16#), wordToWord8# (bSelBWord8X64 c 17#), wordToWord8# (bSelBWord8X64 c 18#), wordToWord8# (bSelBWord8X64 c 19#), wordToWord8# (bSelBWord8X64 c 20#), wordToWord8# (bSelBWord8X64 c 21#), wordToWord8# (bSelBWord8X64 c 22#), wordToWord8# (bSelBWord8X64 c 23#), wordToWord8# (bSelBWord8X64 c 24#), wordToWord8# (bSelBWord8X64 c 25#), wordToWord8# (bSelBWord8X64 c 26#), wordToWord8# (bSelBWord8X64 c 27#), wordToWord8# (bSelBWord8X64 c 28#), wordToWord8# (bSelBWord8X64 c 29#), wordToWord8# (bSelBWord8X64 c 30#), wordToWord8# (bSelBWord8X64 c 31#), wordToWord8# (bSelBWord8X64 c 32#), wordToWord8# (bSelBWord8X64 c 33#), wordToWord8# (bSelBWord8X64 c 34#), wordToWord8# (bSelBWord8X64 c 35#), wordToWord8# (bSelBWord8X64 c 36#), wordToWord8# (bSelBWord8X64 c 37#), wordToWord8# (bSelBWord8X64 c 38#), wordToWord8# (bSelBWord8X64 c 39#), wordToWord8# (bSelBWord8X64 c 40#), wordToWord8# (bSelBWord8X64 c 41#), wordToWord8# (bSelBWord8X64 c 42#), wordToWord8# (bSelBWord8X64 c 43#), wordToWord8# (bSelBWord8X64 c 44#), wordToWord8# (bSelBWord8X64 c 45#), wordToWord8# (bSelBWord8X64 c 46#), wordToWord8# (bSelBWord8X64 c 47#), wordToWord8# (bSelBWord8X64 c 48#), wordToWord8# (bSelBWord8X64 c 49#), wordToWord8# (bSelBWord8X64 c 50#), wordToWord8# (bSelBWord8X64 c 51#), wordToWord8# (bSelBWord8X64 c 52#), wordToWord8# (bSelBWord8X64 c 53#), wordToWord8# (bSelBWord8X64 c 54#), wordToWord8# (bSelBWord8X64 c 55#), wordToWord8# (bSelBWord8X64 c 56#), wordToWord8# (bSelBWord8X64 c 57#), wordToWord8# (bSelBWord8X64 c 58#), wordToWord8# (bSelBWord8X64 c 59#), wordToWord8# (bSelBWord8X64 c 60#), wordToWord8# (bSelBWord8X64 c 61#), wordToWord8# (bSelBWord8X64 c 62#), wordToWord8# (bSelBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case s of
        0# -> word2Int# (word8ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word8ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word8ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word8ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word8ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word8ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word8ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word8ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word8ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word8ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word8ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word8ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word8ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word8ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word8ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word8ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word8ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word8ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word8ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word8ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word8ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word8ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word8ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word8ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word8ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word8ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word8ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word8ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word8ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word8ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word8ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word8ToWord# a31)
        63# -> 0#
        64# -> word2Int# (word8ToWord# a32)
        65# -> 0#
        66# -> word2Int# (word8ToWord# a33)
        67# -> 0#
        68# -> word2Int# (word8ToWord# a34)
        69# -> 0#
        70# -> word2Int# (word8ToWord# a35)
        71# -> 0#
        72# -> word2Int# (word8ToWord# a36)
        73# -> 0#
        74# -> word2Int# (word8ToWord# a37)
        75# -> 0#
        76# -> word2Int# (word8ToWord# a38)
        77# -> 0#
        78# -> word2Int# (word8ToWord# a39)
        79# -> 0#
        80# -> word2Int# (word8ToWord# a40)
        81# -> 0#
        82# -> word2Int# (word8ToWord# a41)
        83# -> 0#
        84# -> word2Int# (word8ToWord# a42)
        85# -> 0#
        86# -> word2Int# (word8ToWord# a43)
        87# -> 0#
        88# -> word2Int# (word8ToWord# a44)
        89# -> 0#
        90# -> word2Int# (word8ToWord# a45)
        91# -> 0#
        92# -> word2Int# (word8ToWord# a46)
        93# -> 0#
        94# -> word2Int# (word8ToWord# a47)
        95# -> 0#
        96# -> word2Int# (word8ToWord# a48)
        97# -> 0#
        98# -> word2Int# (word8ToWord# a49)
        99# -> 0#
        100# -> word2Int# (word8ToWord# a50)
        101# -> 0#
        102# -> word2Int# (word8ToWord# a51)
        103# -> 0#
        104# -> word2Int# (word8ToWord# a52)
        105# -> 0#
        106# -> word2Int# (word8ToWord# a53)
        107# -> 0#
        108# -> word2Int# (word8ToWord# a54)
        109# -> 0#
        110# -> word2Int# (word8ToWord# a55)
        111# -> 0#
        112# -> word2Int# (word8ToWord# a56)
        113# -> 0#
        114# -> word2Int# (word8ToWord# a57)
        115# -> 0#
        116# -> word2Int# (word8ToWord# a58)
        117# -> 0#
        118# -> word2Int# (word8ToWord# a59)
        119# -> 0#
        120# -> word2Int# (word8ToWord# a60)
        121# -> 0#
        122# -> word2Int# (word8ToWord# a61)
        123# -> 0#
        124# -> word2Int# (word8ToWord# a62)
        125# -> 0#
        126# -> word2Int# (word8ToWord# a63)
        127# -> 0#
        _ -> -1#

bSelAWord16X8 :: Int# -> Int# -> Word#
bSelAWord16X8 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord16X8 :: Int# -> Int# -> Word#
bSelBWord16X8 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord16X8 #-}
wMinWord16X8 :: Int# -> Int# -> Int#
wMinWord16X8 c s =
  case unpackWord16X8# (minWord16X8# (packWord16X8# (# wordToWord16# (bSelAWord16X8 c 0#), wordToWord16# (bSelAWord16X8 c 1#), wordToWord16# (bSelAWord16X8 c 2#), wordToWord16# (bSelAWord16X8 c 3#), wordToWord16# (bSelAWord16X8 c 4#), wordToWord16# (bSelAWord16X8 c 5#), wordToWord16# (bSelAWord16X8 c 6#), wordToWord16# (bSelAWord16X8 c 7#) #)) (packWord16X8# (# wordToWord16# (bSelBWord16X8 c 0#), wordToWord16# (bSelBWord16X8 c 1#), wordToWord16# (bSelBWord16X8 c 2#), wordToWord16# (bSelBWord16X8 c 3#), wordToWord16# (bSelBWord16X8 c 4#), wordToWord16# (bSelBWord16X8 c 5#), wordToWord16# (bSelBWord16X8 c 6#), wordToWord16# (bSelBWord16X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord16X8 #-}
wMaxWord16X8 :: Int# -> Int# -> Int#
wMaxWord16X8 c s =
  case unpackWord16X8# (maxWord16X8# (packWord16X8# (# wordToWord16# (bSelAWord16X8 c 0#), wordToWord16# (bSelAWord16X8 c 1#), wordToWord16# (bSelAWord16X8 c 2#), wordToWord16# (bSelAWord16X8 c 3#), wordToWord16# (bSelAWord16X8 c 4#), wordToWord16# (bSelAWord16X8 c 5#), wordToWord16# (bSelAWord16X8 c 6#), wordToWord16# (bSelAWord16X8 c 7#) #)) (packWord16X8# (# wordToWord16# (bSelBWord16X8 c 0#), wordToWord16# (bSelBWord16X8 c 1#), wordToWord16# (bSelBWord16X8 c 2#), wordToWord16# (bSelBWord16X8 c 3#), wordToWord16# (bSelBWord16X8 c 4#), wordToWord16# (bSelBWord16X8 c 5#), wordToWord16# (bSelBWord16X8 c 6#), wordToWord16# (bSelBWord16X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        _ -> -1#

bSelAWord16X16 :: Int# -> Int# -> Word#
bSelAWord16X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord16X16 :: Int# -> Int# -> Word#
bSelBWord16X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord16X16 #-}
wMinWord16X16 :: Int# -> Int# -> Int#
wMinWord16X16 c s =
  case unpackWord16X16# (minWord16X16# (packWord16X16# (# wordToWord16# (bSelAWord16X16 c 0#), wordToWord16# (bSelAWord16X16 c 1#), wordToWord16# (bSelAWord16X16 c 2#), wordToWord16# (bSelAWord16X16 c 3#), wordToWord16# (bSelAWord16X16 c 4#), wordToWord16# (bSelAWord16X16 c 5#), wordToWord16# (bSelAWord16X16 c 6#), wordToWord16# (bSelAWord16X16 c 7#), wordToWord16# (bSelAWord16X16 c 8#), wordToWord16# (bSelAWord16X16 c 9#), wordToWord16# (bSelAWord16X16 c 10#), wordToWord16# (bSelAWord16X16 c 11#), wordToWord16# (bSelAWord16X16 c 12#), wordToWord16# (bSelAWord16X16 c 13#), wordToWord16# (bSelAWord16X16 c 14#), wordToWord16# (bSelAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bSelBWord16X16 c 0#), wordToWord16# (bSelBWord16X16 c 1#), wordToWord16# (bSelBWord16X16 c 2#), wordToWord16# (bSelBWord16X16 c 3#), wordToWord16# (bSelBWord16X16 c 4#), wordToWord16# (bSelBWord16X16 c 5#), wordToWord16# (bSelBWord16X16 c 6#), wordToWord16# (bSelBWord16X16 c 7#), wordToWord16# (bSelBWord16X16 c 8#), wordToWord16# (bSelBWord16X16 c 9#), wordToWord16# (bSelBWord16X16 c 10#), wordToWord16# (bSelBWord16X16 c 11#), wordToWord16# (bSelBWord16X16 c 12#), wordToWord16# (bSelBWord16X16 c 13#), wordToWord16# (bSelBWord16X16 c 14#), wordToWord16# (bSelBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord16X16 #-}
wMaxWord16X16 :: Int# -> Int# -> Int#
wMaxWord16X16 c s =
  case unpackWord16X16# (maxWord16X16# (packWord16X16# (# wordToWord16# (bSelAWord16X16 c 0#), wordToWord16# (bSelAWord16X16 c 1#), wordToWord16# (bSelAWord16X16 c 2#), wordToWord16# (bSelAWord16X16 c 3#), wordToWord16# (bSelAWord16X16 c 4#), wordToWord16# (bSelAWord16X16 c 5#), wordToWord16# (bSelAWord16X16 c 6#), wordToWord16# (bSelAWord16X16 c 7#), wordToWord16# (bSelAWord16X16 c 8#), wordToWord16# (bSelAWord16X16 c 9#), wordToWord16# (bSelAWord16X16 c 10#), wordToWord16# (bSelAWord16X16 c 11#), wordToWord16# (bSelAWord16X16 c 12#), wordToWord16# (bSelAWord16X16 c 13#), wordToWord16# (bSelAWord16X16 c 14#), wordToWord16# (bSelAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bSelBWord16X16 c 0#), wordToWord16# (bSelBWord16X16 c 1#), wordToWord16# (bSelBWord16X16 c 2#), wordToWord16# (bSelBWord16X16 c 3#), wordToWord16# (bSelBWord16X16 c 4#), wordToWord16# (bSelBWord16X16 c 5#), wordToWord16# (bSelBWord16X16 c 6#), wordToWord16# (bSelBWord16X16 c 7#), wordToWord16# (bSelBWord16X16 c 8#), wordToWord16# (bSelBWord16X16 c 9#), wordToWord16# (bSelBWord16X16 c 10#), wordToWord16# (bSelBWord16X16 c 11#), wordToWord16# (bSelBWord16X16 c 12#), wordToWord16# (bSelBWord16X16 c 13#), wordToWord16# (bSelBWord16X16 c 14#), wordToWord16# (bSelBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        _ -> -1#

bSelAWord16X32 :: Int# -> Int# -> Word#
bSelAWord16X32 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord16X32 :: Int# -> Int# -> Word#
bSelBWord16X32 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord16X32 #-}
wMinWord16X32 :: Int# -> Int# -> Int#
wMinWord16X32 c s =
  case unpackWord16X32# (minWord16X32# (packWord16X32# (# wordToWord16# (bSelAWord16X32 c 0#), wordToWord16# (bSelAWord16X32 c 1#), wordToWord16# (bSelAWord16X32 c 2#), wordToWord16# (bSelAWord16X32 c 3#), wordToWord16# (bSelAWord16X32 c 4#), wordToWord16# (bSelAWord16X32 c 5#), wordToWord16# (bSelAWord16X32 c 6#), wordToWord16# (bSelAWord16X32 c 7#), wordToWord16# (bSelAWord16X32 c 8#), wordToWord16# (bSelAWord16X32 c 9#), wordToWord16# (bSelAWord16X32 c 10#), wordToWord16# (bSelAWord16X32 c 11#), wordToWord16# (bSelAWord16X32 c 12#), wordToWord16# (bSelAWord16X32 c 13#), wordToWord16# (bSelAWord16X32 c 14#), wordToWord16# (bSelAWord16X32 c 15#), wordToWord16# (bSelAWord16X32 c 16#), wordToWord16# (bSelAWord16X32 c 17#), wordToWord16# (bSelAWord16X32 c 18#), wordToWord16# (bSelAWord16X32 c 19#), wordToWord16# (bSelAWord16X32 c 20#), wordToWord16# (bSelAWord16X32 c 21#), wordToWord16# (bSelAWord16X32 c 22#), wordToWord16# (bSelAWord16X32 c 23#), wordToWord16# (bSelAWord16X32 c 24#), wordToWord16# (bSelAWord16X32 c 25#), wordToWord16# (bSelAWord16X32 c 26#), wordToWord16# (bSelAWord16X32 c 27#), wordToWord16# (bSelAWord16X32 c 28#), wordToWord16# (bSelAWord16X32 c 29#), wordToWord16# (bSelAWord16X32 c 30#), wordToWord16# (bSelAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bSelBWord16X32 c 0#), wordToWord16# (bSelBWord16X32 c 1#), wordToWord16# (bSelBWord16X32 c 2#), wordToWord16# (bSelBWord16X32 c 3#), wordToWord16# (bSelBWord16X32 c 4#), wordToWord16# (bSelBWord16X32 c 5#), wordToWord16# (bSelBWord16X32 c 6#), wordToWord16# (bSelBWord16X32 c 7#), wordToWord16# (bSelBWord16X32 c 8#), wordToWord16# (bSelBWord16X32 c 9#), wordToWord16# (bSelBWord16X32 c 10#), wordToWord16# (bSelBWord16X32 c 11#), wordToWord16# (bSelBWord16X32 c 12#), wordToWord16# (bSelBWord16X32 c 13#), wordToWord16# (bSelBWord16X32 c 14#), wordToWord16# (bSelBWord16X32 c 15#), wordToWord16# (bSelBWord16X32 c 16#), wordToWord16# (bSelBWord16X32 c 17#), wordToWord16# (bSelBWord16X32 c 18#), wordToWord16# (bSelBWord16X32 c 19#), wordToWord16# (bSelBWord16X32 c 20#), wordToWord16# (bSelBWord16X32 c 21#), wordToWord16# (bSelBWord16X32 c 22#), wordToWord16# (bSelBWord16X32 c 23#), wordToWord16# (bSelBWord16X32 c 24#), wordToWord16# (bSelBWord16X32 c 25#), wordToWord16# (bSelBWord16X32 c 26#), wordToWord16# (bSelBWord16X32 c 27#), wordToWord16# (bSelBWord16X32 c 28#), wordToWord16# (bSelBWord16X32 c 29#), wordToWord16# (bSelBWord16X32 c 30#), wordToWord16# (bSelBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word16ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word16ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word16ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word16ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word16ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word16ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word16ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word16ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word16ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word16ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word16ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word16ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word16ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word16ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word16ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word16ToWord# a31)
        63# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord16X32 #-}
wMaxWord16X32 :: Int# -> Int# -> Int#
wMaxWord16X32 c s =
  case unpackWord16X32# (maxWord16X32# (packWord16X32# (# wordToWord16# (bSelAWord16X32 c 0#), wordToWord16# (bSelAWord16X32 c 1#), wordToWord16# (bSelAWord16X32 c 2#), wordToWord16# (bSelAWord16X32 c 3#), wordToWord16# (bSelAWord16X32 c 4#), wordToWord16# (bSelAWord16X32 c 5#), wordToWord16# (bSelAWord16X32 c 6#), wordToWord16# (bSelAWord16X32 c 7#), wordToWord16# (bSelAWord16X32 c 8#), wordToWord16# (bSelAWord16X32 c 9#), wordToWord16# (bSelAWord16X32 c 10#), wordToWord16# (bSelAWord16X32 c 11#), wordToWord16# (bSelAWord16X32 c 12#), wordToWord16# (bSelAWord16X32 c 13#), wordToWord16# (bSelAWord16X32 c 14#), wordToWord16# (bSelAWord16X32 c 15#), wordToWord16# (bSelAWord16X32 c 16#), wordToWord16# (bSelAWord16X32 c 17#), wordToWord16# (bSelAWord16X32 c 18#), wordToWord16# (bSelAWord16X32 c 19#), wordToWord16# (bSelAWord16X32 c 20#), wordToWord16# (bSelAWord16X32 c 21#), wordToWord16# (bSelAWord16X32 c 22#), wordToWord16# (bSelAWord16X32 c 23#), wordToWord16# (bSelAWord16X32 c 24#), wordToWord16# (bSelAWord16X32 c 25#), wordToWord16# (bSelAWord16X32 c 26#), wordToWord16# (bSelAWord16X32 c 27#), wordToWord16# (bSelAWord16X32 c 28#), wordToWord16# (bSelAWord16X32 c 29#), wordToWord16# (bSelAWord16X32 c 30#), wordToWord16# (bSelAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bSelBWord16X32 c 0#), wordToWord16# (bSelBWord16X32 c 1#), wordToWord16# (bSelBWord16X32 c 2#), wordToWord16# (bSelBWord16X32 c 3#), wordToWord16# (bSelBWord16X32 c 4#), wordToWord16# (bSelBWord16X32 c 5#), wordToWord16# (bSelBWord16X32 c 6#), wordToWord16# (bSelBWord16X32 c 7#), wordToWord16# (bSelBWord16X32 c 8#), wordToWord16# (bSelBWord16X32 c 9#), wordToWord16# (bSelBWord16X32 c 10#), wordToWord16# (bSelBWord16X32 c 11#), wordToWord16# (bSelBWord16X32 c 12#), wordToWord16# (bSelBWord16X32 c 13#), wordToWord16# (bSelBWord16X32 c 14#), wordToWord16# (bSelBWord16X32 c 15#), wordToWord16# (bSelBWord16X32 c 16#), wordToWord16# (bSelBWord16X32 c 17#), wordToWord16# (bSelBWord16X32 c 18#), wordToWord16# (bSelBWord16X32 c 19#), wordToWord16# (bSelBWord16X32 c 20#), wordToWord16# (bSelBWord16X32 c 21#), wordToWord16# (bSelBWord16X32 c 22#), wordToWord16# (bSelBWord16X32 c 23#), wordToWord16# (bSelBWord16X32 c 24#), wordToWord16# (bSelBWord16X32 c 25#), wordToWord16# (bSelBWord16X32 c 26#), wordToWord16# (bSelBWord16X32 c 27#), wordToWord16# (bSelBWord16X32 c 28#), wordToWord16# (bSelBWord16X32 c 29#), wordToWord16# (bSelBWord16X32 c 30#), wordToWord16# (bSelBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case s of
        0# -> word2Int# (word16ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word16ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word16ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word16ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word16ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word16ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word16ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word16ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word16ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word16ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word16ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word16ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word16ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word16ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word16ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word16ToWord# a15)
        31# -> 0#
        32# -> word2Int# (word16ToWord# a16)
        33# -> 0#
        34# -> word2Int# (word16ToWord# a17)
        35# -> 0#
        36# -> word2Int# (word16ToWord# a18)
        37# -> 0#
        38# -> word2Int# (word16ToWord# a19)
        39# -> 0#
        40# -> word2Int# (word16ToWord# a20)
        41# -> 0#
        42# -> word2Int# (word16ToWord# a21)
        43# -> 0#
        44# -> word2Int# (word16ToWord# a22)
        45# -> 0#
        46# -> word2Int# (word16ToWord# a23)
        47# -> 0#
        48# -> word2Int# (word16ToWord# a24)
        49# -> 0#
        50# -> word2Int# (word16ToWord# a25)
        51# -> 0#
        52# -> word2Int# (word16ToWord# a26)
        53# -> 0#
        54# -> word2Int# (word16ToWord# a27)
        55# -> 0#
        56# -> word2Int# (word16ToWord# a28)
        57# -> 0#
        58# -> word2Int# (word16ToWord# a29)
        59# -> 0#
        60# -> word2Int# (word16ToWord# a30)
        61# -> 0#
        62# -> word2Int# (word16ToWord# a31)
        63# -> 0#
        _ -> -1#

bSelAWord32X4 :: Int# -> Int# -> Word#
bSelAWord32X4 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X4 :: Int# -> Int# -> Word#
bSelBWord32X4 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord32X4 #-}
wMinWord32X4 :: Int# -> Int# -> Int#
wMinWord32X4 c s =
  case unpackWord32X4# (minWord32X4# (packWord32X4# (# wordToWord32# (bSelAWord32X4 c 0#), wordToWord32# (bSelAWord32X4 c 1#), wordToWord32# (bSelAWord32X4 c 2#), wordToWord32# (bSelAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bSelBWord32X4 c 0#), wordToWord32# (bSelBWord32X4 c 1#), wordToWord32# (bSelBWord32X4 c 2#), wordToWord32# (bSelBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord32X4 #-}
wMaxWord32X4 :: Int# -> Int# -> Int#
wMaxWord32X4 c s =
  case unpackWord32X4# (maxWord32X4# (packWord32X4# (# wordToWord32# (bSelAWord32X4 c 0#), wordToWord32# (bSelAWord32X4 c 1#), wordToWord32# (bSelAWord32X4 c 2#), wordToWord32# (bSelAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bSelBWord32X4 c 0#), wordToWord32# (bSelBWord32X4 c 1#), wordToWord32# (bSelBWord32X4 c 2#), wordToWord32# (bSelBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        _ -> -1#

bSelAWord32X8 :: Int# -> Int# -> Word#
bSelAWord32X8 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X8 :: Int# -> Int# -> Word#
bSelBWord32X8 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord32X8 #-}
wMinWord32X8 :: Int# -> Int# -> Int#
wMinWord32X8 c s =
  case unpackWord32X8# (minWord32X8# (packWord32X8# (# wordToWord32# (bSelAWord32X8 c 0#), wordToWord32# (bSelAWord32X8 c 1#), wordToWord32# (bSelAWord32X8 c 2#), wordToWord32# (bSelAWord32X8 c 3#), wordToWord32# (bSelAWord32X8 c 4#), wordToWord32# (bSelAWord32X8 c 5#), wordToWord32# (bSelAWord32X8 c 6#), wordToWord32# (bSelAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bSelBWord32X8 c 0#), wordToWord32# (bSelBWord32X8 c 1#), wordToWord32# (bSelBWord32X8 c 2#), wordToWord32# (bSelBWord32X8 c 3#), wordToWord32# (bSelBWord32X8 c 4#), wordToWord32# (bSelBWord32X8 c 5#), wordToWord32# (bSelBWord32X8 c 6#), wordToWord32# (bSelBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord32X8 #-}
wMaxWord32X8 :: Int# -> Int# -> Int#
wMaxWord32X8 c s =
  case unpackWord32X8# (maxWord32X8# (packWord32X8# (# wordToWord32# (bSelAWord32X8 c 0#), wordToWord32# (bSelAWord32X8 c 1#), wordToWord32# (bSelAWord32X8 c 2#), wordToWord32# (bSelAWord32X8 c 3#), wordToWord32# (bSelAWord32X8 c 4#), wordToWord32# (bSelAWord32X8 c 5#), wordToWord32# (bSelAWord32X8 c 6#), wordToWord32# (bSelAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bSelBWord32X8 c 0#), wordToWord32# (bSelBWord32X8 c 1#), wordToWord32# (bSelBWord32X8 c 2#), wordToWord32# (bSelBWord32X8 c 3#), wordToWord32# (bSelBWord32X8 c 4#), wordToWord32# (bSelBWord32X8 c 5#), wordToWord32# (bSelBWord32X8 c 6#), wordToWord32# (bSelBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        _ -> -1#

bSelAWord32X16 :: Int# -> Int# -> Word#
bSelAWord32X16 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord32X16 :: Int# -> Int# -> Word#
bSelBWord32X16 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord32X16 #-}
wMinWord32X16 :: Int# -> Int# -> Int#
wMinWord32X16 c s =
  case unpackWord32X16# (minWord32X16# (packWord32X16# (# wordToWord32# (bSelAWord32X16 c 0#), wordToWord32# (bSelAWord32X16 c 1#), wordToWord32# (bSelAWord32X16 c 2#), wordToWord32# (bSelAWord32X16 c 3#), wordToWord32# (bSelAWord32X16 c 4#), wordToWord32# (bSelAWord32X16 c 5#), wordToWord32# (bSelAWord32X16 c 6#), wordToWord32# (bSelAWord32X16 c 7#), wordToWord32# (bSelAWord32X16 c 8#), wordToWord32# (bSelAWord32X16 c 9#), wordToWord32# (bSelAWord32X16 c 10#), wordToWord32# (bSelAWord32X16 c 11#), wordToWord32# (bSelAWord32X16 c 12#), wordToWord32# (bSelAWord32X16 c 13#), wordToWord32# (bSelAWord32X16 c 14#), wordToWord32# (bSelAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bSelBWord32X16 c 0#), wordToWord32# (bSelBWord32X16 c 1#), wordToWord32# (bSelBWord32X16 c 2#), wordToWord32# (bSelBWord32X16 c 3#), wordToWord32# (bSelBWord32X16 c 4#), wordToWord32# (bSelBWord32X16 c 5#), wordToWord32# (bSelBWord32X16 c 6#), wordToWord32# (bSelBWord32X16 c 7#), wordToWord32# (bSelBWord32X16 c 8#), wordToWord32# (bSelBWord32X16 c 9#), wordToWord32# (bSelBWord32X16 c 10#), wordToWord32# (bSelBWord32X16 c 11#), wordToWord32# (bSelBWord32X16 c 12#), wordToWord32# (bSelBWord32X16 c 13#), wordToWord32# (bSelBWord32X16 c 14#), wordToWord32# (bSelBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word32ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word32ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word32ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word32ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word32ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word32ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word32ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word32ToWord# a15)
        31# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord32X16 #-}
wMaxWord32X16 :: Int# -> Int# -> Int#
wMaxWord32X16 c s =
  case unpackWord32X16# (maxWord32X16# (packWord32X16# (# wordToWord32# (bSelAWord32X16 c 0#), wordToWord32# (bSelAWord32X16 c 1#), wordToWord32# (bSelAWord32X16 c 2#), wordToWord32# (bSelAWord32X16 c 3#), wordToWord32# (bSelAWord32X16 c 4#), wordToWord32# (bSelAWord32X16 c 5#), wordToWord32# (bSelAWord32X16 c 6#), wordToWord32# (bSelAWord32X16 c 7#), wordToWord32# (bSelAWord32X16 c 8#), wordToWord32# (bSelAWord32X16 c 9#), wordToWord32# (bSelAWord32X16 c 10#), wordToWord32# (bSelAWord32X16 c 11#), wordToWord32# (bSelAWord32X16 c 12#), wordToWord32# (bSelAWord32X16 c 13#), wordToWord32# (bSelAWord32X16 c 14#), wordToWord32# (bSelAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bSelBWord32X16 c 0#), wordToWord32# (bSelBWord32X16 c 1#), wordToWord32# (bSelBWord32X16 c 2#), wordToWord32# (bSelBWord32X16 c 3#), wordToWord32# (bSelBWord32X16 c 4#), wordToWord32# (bSelBWord32X16 c 5#), wordToWord32# (bSelBWord32X16 c 6#), wordToWord32# (bSelBWord32X16 c 7#), wordToWord32# (bSelBWord32X16 c 8#), wordToWord32# (bSelBWord32X16 c 9#), wordToWord32# (bSelBWord32X16 c 10#), wordToWord32# (bSelBWord32X16 c 11#), wordToWord32# (bSelBWord32X16 c 12#), wordToWord32# (bSelBWord32X16 c 13#), wordToWord32# (bSelBWord32X16 c 14#), wordToWord32# (bSelBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (word32ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word32ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word32ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word32ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word32ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word32ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word32ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word32ToWord# a7)
        15# -> 0#
        16# -> word2Int# (word32ToWord# a8)
        17# -> 0#
        18# -> word2Int# (word32ToWord# a9)
        19# -> 0#
        20# -> word2Int# (word32ToWord# a10)
        21# -> 0#
        22# -> word2Int# (word32ToWord# a11)
        23# -> 0#
        24# -> word2Int# (word32ToWord# a12)
        25# -> 0#
        26# -> word2Int# (word32ToWord# a13)
        27# -> 0#
        28# -> word2Int# (word32ToWord# a14)
        29# -> 0#
        30# -> word2Int# (word32ToWord# a15)
        31# -> 0#
        _ -> -1#

bSelAWord64X2 :: Int# -> Int# -> Word#
bSelAWord64X2 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X2 :: Int# -> Int# -> Word#
bSelBWord64X2 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord64X2 #-}
wMinWord64X2 :: Int# -> Int# -> Int#
wMinWord64X2 c s =
  case unpackWord64X2# (minWord64X2# (packWord64X2# (# wordToWord64# (bSelAWord64X2 c 0#), wordToWord64# (bSelAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bSelBWord64X2 c 0#), wordToWord64# (bSelBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord64X2 #-}
wMaxWord64X2 :: Int# -> Int# -> Int#
wMaxWord64X2 c s =
  case unpackWord64X2# (maxWord64X2# (packWord64X2# (# wordToWord64# (bSelAWord64X2 c 0#), wordToWord64# (bSelAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bSelBWord64X2 c 0#), wordToWord64# (bSelBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        _ -> -1#

bSelAWord64X4 :: Int# -> Int# -> Word#
bSelAWord64X4 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X4 :: Int# -> Int# -> Word#
bSelBWord64X4 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord64X4 #-}
wMinWord64X4 :: Int# -> Int# -> Int#
wMinWord64X4 c s =
  case unpackWord64X4# (minWord64X4# (packWord64X4# (# wordToWord64# (bSelAWord64X4 c 0#), wordToWord64# (bSelAWord64X4 c 1#), wordToWord64# (bSelAWord64X4 c 2#), wordToWord64# (bSelAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bSelBWord64X4 c 0#), wordToWord64# (bSelBWord64X4 c 1#), wordToWord64# (bSelBWord64X4 c 2#), wordToWord64# (bSelBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord64X4 #-}
wMaxWord64X4 :: Int# -> Int# -> Int#
wMaxWord64X4 c s =
  case unpackWord64X4# (maxWord64X4# (packWord64X4# (# wordToWord64# (bSelAWord64X4 c 0#), wordToWord64# (bSelAWord64X4 c 1#), wordToWord64# (bSelAWord64X4 c 2#), wordToWord64# (bSelAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bSelBWord64X4 c 0#), wordToWord64# (bSelBWord64X4 c 1#), wordToWord64# (bSelBWord64X4 c 2#), wordToWord64# (bSelBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        _ -> -1#

bSelAWord64X8 :: Int# -> Int# -> Word#
bSelAWord64X8 c i = case c of
  0# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 1##) 0x9E3779B9##
  _ -> 0##

bSelBWord64X8 :: Int# -> Int# -> Word#
bSelBWord64X8 c i = case c of
  0# -> plusWord# 64## (timesWord# ((int2Word# i)) ((int2Word# (negateInt# 5#))))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# ((int2Word# i)) 3##)
  3# -> timesWord# (plusWord# ((int2Word# i)) 3##) 0x85EBCA6B##
  _ -> 0##
{-# NOINLINE wMinWord64X8 #-}
wMinWord64X8 :: Int# -> Int# -> Int#
wMinWord64X8 c s =
  case unpackWord64X8# (minWord64X8# (packWord64X8# (# wordToWord64# (bSelAWord64X8 c 0#), wordToWord64# (bSelAWord64X8 c 1#), wordToWord64# (bSelAWord64X8 c 2#), wordToWord64# (bSelAWord64X8 c 3#), wordToWord64# (bSelAWord64X8 c 4#), wordToWord64# (bSelAWord64X8 c 5#), wordToWord64# (bSelAWord64X8 c 6#), wordToWord64# (bSelAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bSelBWord64X8 c 0#), wordToWord64# (bSelBWord64X8 c 1#), wordToWord64# (bSelBWord64X8 c 2#), wordToWord64# (bSelBWord64X8 c 3#), wordToWord64# (bSelBWord64X8 c 4#), wordToWord64# (bSelBWord64X8 c 5#), wordToWord64# (bSelBWord64X8 c 6#), wordToWord64# (bSelBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word64ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word64ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word64ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word64ToWord# a7)
        15# -> 0#
        _ -> -1#
{-# NOINLINE wMaxWord64X8 #-}
wMaxWord64X8 :: Int# -> Int# -> Int#
wMaxWord64X8 c s =
  case unpackWord64X8# (maxWord64X8# (packWord64X8# (# wordToWord64# (bSelAWord64X8 c 0#), wordToWord64# (bSelAWord64X8 c 1#), wordToWord64# (bSelAWord64X8 c 2#), wordToWord64# (bSelAWord64X8 c 3#), wordToWord64# (bSelAWord64X8 c 4#), wordToWord64# (bSelAWord64X8 c 5#), wordToWord64# (bSelAWord64X8 c 6#), wordToWord64# (bSelAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bSelBWord64X8 c 0#), wordToWord64# (bSelBWord64X8 c 1#), wordToWord64# (bSelBWord64X8 c 2#), wordToWord64# (bSelBWord64X8 c 3#), wordToWord64# (bSelBWord64X8 c 4#), wordToWord64# (bSelBWord64X8 c 5#), wordToWord64# (bSelBWord64X8 c 6#), wordToWord64# (bSelBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (word64ToWord# a0)
        1# -> 0#
        2# -> word2Int# (word64ToWord# a1)
        3# -> 0#
        4# -> word2Int# (word64ToWord# a2)
        5# -> 0#
        6# -> word2Int# (word64ToWord# a3)
        7# -> 0#
        8# -> word2Int# (word64ToWord# a4)
        9# -> 0#
        10# -> word2Int# (word64ToWord# a5)
        11# -> 0#
        12# -> word2Int# (word64ToWord# a6)
        13# -> 0#
        14# -> word2Int# (word64ToWord# a7)
        15# -> 0#
        _ -> -1#

bSelAFloatX4 :: Int# -> Int# -> Word#
bSelAFloatX4 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX4 :: Int# -> Int# -> Word#
bSelBFloatX4 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##
{-# NOINLINE wMinFloatX4 #-}
wMinFloatX4 :: Int# -> Int# -> Int#
wMinFloatX4 c s =
  case unpackFloatX4# (minFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        _ -> -1#
{-# NOINLINE wMaxFloatX4 #-}
wMaxFloatX4 :: Int# -> Int# -> Int#
wMaxFloatX4 c s =
  case unpackFloatX4# (maxFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        _ -> -1#

bSelAFloatX8 :: Int# -> Int# -> Word#
bSelAFloatX8 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX8 :: Int# -> Int# -> Word#
bSelBFloatX8 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##
{-# NOINLINE wMinFloatX8 #-}
wMinFloatX8 :: Int# -> Int# -> Int#
wMinFloatX8 c s =
  case unpackFloatX8# (minFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        _ -> -1#
{-# NOINLINE wMaxFloatX8 #-}
wMaxFloatX8 :: Int# -> Int# -> Int#
wMaxFloatX8 c s =
  case unpackFloatX8# (maxFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        _ -> -1#

bSelAFloatX16 :: Int# -> Int# -> Word#
bSelAFloatX16 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## ((int2Word# i)); _ -> plusWord# 0xBF800000## (timesWord# ((int2Word# i)) 0x10##) }
  4# -> plusWord# 0x3F800000## (timesWord# ((int2Word# i)) 0x200##)
  5# -> plusWord# 0x7FC00000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##

bSelBFloatX16 :: Int# -> Int# -> Word#
bSelBFloatX16 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0##; 2# -> 0xFF800000##; _ -> 0x7F800000## }
  3# -> plusWord# 0x40400000## (timesWord# ((int2Word# i)) 0x100##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC0400000## (timesWord# ((int2Word# i)) 0x100##); _ -> plusWord# 0x7FC00000## ((int2Word# i)) }
  5# -> plusWord# 0xFFC00000## ((int2Word# i))
  6# -> plusWord# 0x3F800000## ((int2Word# i))
  7# -> plusWord# 0x40000000## (timesWord# ((int2Word# i)) 0x321##)
  _ -> 0##
{-# NOINLINE wMinFloatX16 #-}
wMinFloatX16 :: Int# -> Int# -> Int#
wMinFloatX16 c s =
  case unpackFloatX16# (minFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        16# -> word2Int# (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })
        17# -> neFloat# a8 a8
        18# -> word2Int# (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })
        19# -> neFloat# a9 a9
        20# -> word2Int# (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })
        21# -> neFloat# a10 a10
        22# -> word2Int# (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })
        23# -> neFloat# a11 a11
        24# -> word2Int# (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })
        25# -> neFloat# a12 a12
        26# -> word2Int# (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })
        27# -> neFloat# a13 a13
        28# -> word2Int# (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })
        29# -> neFloat# a14 a14
        30# -> word2Int# (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) })
        31# -> neFloat# a15 a15
        _ -> -1#
{-# NOINLINE wMaxFloatX16 #-}
wMaxFloatX16 :: Int# -> Int# -> Int#
wMaxFloatX16 c s =
  case unpackFloatX16# (maxFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bSelBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case s of
        0# -> word2Int# (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })
        1# -> neFloat# a0 a0
        2# -> word2Int# (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })
        3# -> neFloat# a1 a1
        4# -> word2Int# (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })
        5# -> neFloat# a2 a2
        6# -> word2Int# (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })
        7# -> neFloat# a3 a3
        8# -> word2Int# (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })
        9# -> neFloat# a4 a4
        10# -> word2Int# (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })
        11# -> neFloat# a5 a5
        12# -> word2Int# (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })
        13# -> neFloat# a6 a6
        14# -> word2Int# (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })
        15# -> neFloat# a7 a7
        16# -> word2Int# (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })
        17# -> neFloat# a8 a8
        18# -> word2Int# (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })
        19# -> neFloat# a9 a9
        20# -> word2Int# (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })
        21# -> neFloat# a10 a10
        22# -> word2Int# (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })
        23# -> neFloat# a11 a11
        24# -> word2Int# (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })
        25# -> neFloat# a12 a12
        26# -> word2Int# (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })
        27# -> neFloat# a13 a13
        28# -> word2Int# (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })
        29# -> neFloat# a14 a14
        30# -> word2Int# (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) })
        31# -> neFloat# a15 a15
        _ -> -1#

bSelADoubleX2 :: Int# -> Int# -> Word#
bSelADoubleX2 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX2 :: Int# -> Int# -> Word#
bSelBDoubleX2 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##
{-# NOINLINE wMinDoubleX2 #-}
wMinDoubleX2 :: Int# -> Int# -> Int#
wMinDoubleX2 c s =
  case unpackDoubleX2# (minDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        _ -> -1#
{-# NOINLINE wMaxDoubleX2 #-}
wMaxDoubleX2 :: Int# -> Int# -> Int#
wMaxDoubleX2 c s =
  case unpackDoubleX2# (maxDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        _ -> -1#

bSelADoubleX4 :: Int# -> Int# -> Word#
bSelADoubleX4 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX4 :: Int# -> Int# -> Word#
bSelBDoubleX4 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##
{-# NOINLINE wMinDoubleX4 #-}
wMinDoubleX4 :: Int# -> Int# -> Int#
wMinDoubleX4 c s =
  case unpackDoubleX4# (minDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        _ -> -1#
{-# NOINLINE wMaxDoubleX4 #-}
wMaxDoubleX4 :: Int# -> Int# -> Int#
wMaxDoubleX4 c s =
  case unpackDoubleX4# (maxDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        _ -> -1#

bSelADoubleX8 :: Int# -> Int# -> Word#
bSelADoubleX8 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## ((int2Word# i)); _ -> plusWord# 0xBFF0000000000000## (timesWord# ((int2Word# i)) 0x10000##) }
  4# -> plusWord# 0x3FF0000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  5# -> plusWord# 0x7FF8000000000000## ((int2Word# i))
  6# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##

bSelBDoubleX8 :: Int# -> Int# -> Word#
bSelBDoubleX8 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0##; 2# -> 0xFFF0000000000000##; _ -> 0x7FF0000000000000## }
  3# -> plusWord# 0x4008000000000000## (timesWord# ((int2Word# i)) 0x100000000##)
  4# -> case andI# i 1# of { 0# -> plusWord# 0xC008000000000000## (timesWord# ((int2Word# i)) 0x100000000##); _ -> plusWord# 0x7FF8000000000000## ((int2Word# i)) }
  5# -> plusWord# 0xFFF8000000000000## ((int2Word# i))
  6# -> plusWord# 0x3FF0000000000000## ((int2Word# i))
  7# -> plusWord# 0x4000000000000000## (timesWord# ((int2Word# i)) 0x10000##)
  _ -> 0##
{-# NOINLINE wMinDoubleX8 #-}
wMinDoubleX8 :: Int# -> Int# -> Int#
wMinDoubleX8 c s =
  case unpackDoubleX8# (minDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        8# -> word2Int# (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })
        9# -> (a4 /=## a4)
        10# -> word2Int# (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })
        11# -> (a5 /=## a5)
        12# -> word2Int# (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })
        13# -> (a6 /=## a6)
        14# -> word2Int# (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) })
        15# -> (a7 /=## a7)
        _ -> -1#
{-# NOINLINE wMaxDoubleX8 #-}
wMaxDoubleX8 :: Int# -> Int# -> Int#
wMaxDoubleX8 c s =
  case unpackDoubleX8# (maxDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bSelBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case s of
        0# -> word2Int# (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })
        1# -> (a0 /=## a0)
        2# -> word2Int# (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })
        3# -> (a1 /=## a1)
        4# -> word2Int# (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })
        5# -> (a2 /=## a2)
        6# -> word2Int# (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })
        7# -> (a3 /=## a3)
        8# -> word2Int# (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })
        9# -> (a4 /=## a4)
        10# -> word2Int# (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })
        11# -> (a5 /=## a5)
        12# -> word2Int# (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })
        13# -> (a6 /=## a6)
        14# -> word2Int# (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) })
        15# -> (a7 /=## a7)
        _ -> -1#
entry :: Int# -> Int#
entry n = case n of
  0# -> wMinInt8X16 0# 0#
  1# -> wMinInt8X16 0# 1#
  2# -> wMinInt8X16 0# 2#
  3# -> wMinInt8X16 0# 3#
  4# -> wMinInt8X16 0# 4#
  5# -> wMinInt8X16 0# 5#
  6# -> wMinInt8X16 0# 6#
  7# -> wMinInt8X16 0# 7#
  8# -> wMinInt8X16 0# 8#
  9# -> wMinInt8X16 0# 9#
  10# -> wMinInt8X16 0# 10#
  11# -> wMinInt8X16 0# 11#
  12# -> wMinInt8X16 0# 12#
  13# -> wMinInt8X16 0# 13#
  14# -> wMinInt8X16 0# 14#
  15# -> wMinInt8X16 0# 15#
  16# -> wMinInt8X16 0# 16#
  17# -> wMinInt8X16 0# 17#
  18# -> wMinInt8X16 0# 18#
  19# -> wMinInt8X16 0# 19#
  20# -> wMinInt8X16 0# 20#
  21# -> wMinInt8X16 0# 21#
  22# -> wMinInt8X16 0# 22#
  23# -> wMinInt8X16 0# 23#
  24# -> wMinInt8X16 0# 24#
  25# -> wMinInt8X16 0# 25#
  26# -> wMinInt8X16 0# 26#
  27# -> wMinInt8X16 0# 27#
  28# -> wMinInt8X16 0# 28#
  29# -> wMinInt8X16 0# 29#
  30# -> wMinInt8X16 0# 30#
  31# -> wMinInt8X16 0# 31#
  32# -> wMinInt8X16 1# 0#
  33# -> wMinInt8X16 1# 1#
  34# -> wMinInt8X16 1# 2#
  35# -> wMinInt8X16 1# 3#
  36# -> wMinInt8X16 1# 4#
  37# -> wMinInt8X16 1# 5#
  38# -> wMinInt8X16 1# 6#
  39# -> wMinInt8X16 1# 7#
  40# -> wMinInt8X16 1# 8#
  41# -> wMinInt8X16 1# 9#
  42# -> wMinInt8X16 1# 10#
  43# -> wMinInt8X16 1# 11#
  44# -> wMinInt8X16 1# 12#
  45# -> wMinInt8X16 1# 13#
  46# -> wMinInt8X16 1# 14#
  47# -> wMinInt8X16 1# 15#
  48# -> wMinInt8X16 1# 16#
  49# -> wMinInt8X16 1# 17#
  50# -> wMinInt8X16 1# 18#
  51# -> wMinInt8X16 1# 19#
  52# -> wMinInt8X16 1# 20#
  53# -> wMinInt8X16 1# 21#
  54# -> wMinInt8X16 1# 22#
  55# -> wMinInt8X16 1# 23#
  56# -> wMinInt8X16 1# 24#
  57# -> wMinInt8X16 1# 25#
  58# -> wMinInt8X16 1# 26#
  59# -> wMinInt8X16 1# 27#
  60# -> wMinInt8X16 1# 28#
  61# -> wMinInt8X16 1# 29#
  62# -> wMinInt8X16 1# 30#
  63# -> wMinInt8X16 1# 31#
  64# -> wMinInt8X16 2# 0#
  65# -> wMinInt8X16 2# 1#
  66# -> wMinInt8X16 2# 2#
  67# -> wMinInt8X16 2# 3#
  68# -> wMinInt8X16 2# 4#
  69# -> wMinInt8X16 2# 5#
  70# -> wMinInt8X16 2# 6#
  71# -> wMinInt8X16 2# 7#
  72# -> wMinInt8X16 2# 8#
  73# -> wMinInt8X16 2# 9#
  74# -> wMinInt8X16 2# 10#
  75# -> wMinInt8X16 2# 11#
  76# -> wMinInt8X16 2# 12#
  77# -> wMinInt8X16 2# 13#
  78# -> wMinInt8X16 2# 14#
  79# -> wMinInt8X16 2# 15#
  80# -> wMinInt8X16 2# 16#
  81# -> wMinInt8X16 2# 17#
  82# -> wMinInt8X16 2# 18#
  83# -> wMinInt8X16 2# 19#
  84# -> wMinInt8X16 2# 20#
  85# -> wMinInt8X16 2# 21#
  86# -> wMinInt8X16 2# 22#
  87# -> wMinInt8X16 2# 23#
  88# -> wMinInt8X16 2# 24#
  89# -> wMinInt8X16 2# 25#
  90# -> wMinInt8X16 2# 26#
  91# -> wMinInt8X16 2# 27#
  92# -> wMinInt8X16 2# 28#
  93# -> wMinInt8X16 2# 29#
  94# -> wMinInt8X16 2# 30#
  95# -> wMinInt8X16 2# 31#
  96# -> wMinInt8X16 3# 0#
  97# -> wMinInt8X16 3# 1#
  98# -> wMinInt8X16 3# 2#
  99# -> wMinInt8X16 3# 3#
  100# -> wMinInt8X16 3# 4#
  101# -> wMinInt8X16 3# 5#
  102# -> wMinInt8X16 3# 6#
  103# -> wMinInt8X16 3# 7#
  104# -> wMinInt8X16 3# 8#
  105# -> wMinInt8X16 3# 9#
  106# -> wMinInt8X16 3# 10#
  107# -> wMinInt8X16 3# 11#
  108# -> wMinInt8X16 3# 12#
  109# -> wMinInt8X16 3# 13#
  110# -> wMinInt8X16 3# 14#
  111# -> wMinInt8X16 3# 15#
  112# -> wMinInt8X16 3# 16#
  113# -> wMinInt8X16 3# 17#
  114# -> wMinInt8X16 3# 18#
  115# -> wMinInt8X16 3# 19#
  116# -> wMinInt8X16 3# 20#
  117# -> wMinInt8X16 3# 21#
  118# -> wMinInt8X16 3# 22#
  119# -> wMinInt8X16 3# 23#
  120# -> wMinInt8X16 3# 24#
  121# -> wMinInt8X16 3# 25#
  122# -> wMinInt8X16 3# 26#
  123# -> wMinInt8X16 3# 27#
  124# -> wMinInt8X16 3# 28#
  125# -> wMinInt8X16 3# 29#
  126# -> wMinInt8X16 3# 30#
  127# -> wMinInt8X16 3# 31#
  128# -> wMaxInt8X16 0# 0#
  129# -> wMaxInt8X16 0# 1#
  130# -> wMaxInt8X16 0# 2#
  131# -> wMaxInt8X16 0# 3#
  132# -> wMaxInt8X16 0# 4#
  133# -> wMaxInt8X16 0# 5#
  134# -> wMaxInt8X16 0# 6#
  135# -> wMaxInt8X16 0# 7#
  136# -> wMaxInt8X16 0# 8#
  137# -> wMaxInt8X16 0# 9#
  138# -> wMaxInt8X16 0# 10#
  139# -> wMaxInt8X16 0# 11#
  140# -> wMaxInt8X16 0# 12#
  141# -> wMaxInt8X16 0# 13#
  142# -> wMaxInt8X16 0# 14#
  143# -> wMaxInt8X16 0# 15#
  144# -> wMaxInt8X16 0# 16#
  145# -> wMaxInt8X16 0# 17#
  146# -> wMaxInt8X16 0# 18#
  147# -> wMaxInt8X16 0# 19#
  148# -> wMaxInt8X16 0# 20#
  149# -> wMaxInt8X16 0# 21#
  150# -> wMaxInt8X16 0# 22#
  151# -> wMaxInt8X16 0# 23#
  152# -> wMaxInt8X16 0# 24#
  153# -> wMaxInt8X16 0# 25#
  154# -> wMaxInt8X16 0# 26#
  155# -> wMaxInt8X16 0# 27#
  156# -> wMaxInt8X16 0# 28#
  157# -> wMaxInt8X16 0# 29#
  158# -> wMaxInt8X16 0# 30#
  159# -> wMaxInt8X16 0# 31#
  160# -> wMaxInt8X16 1# 0#
  161# -> wMaxInt8X16 1# 1#
  162# -> wMaxInt8X16 1# 2#
  163# -> wMaxInt8X16 1# 3#
  164# -> wMaxInt8X16 1# 4#
  165# -> wMaxInt8X16 1# 5#
  166# -> wMaxInt8X16 1# 6#
  167# -> wMaxInt8X16 1# 7#
  168# -> wMaxInt8X16 1# 8#
  169# -> wMaxInt8X16 1# 9#
  170# -> wMaxInt8X16 1# 10#
  171# -> wMaxInt8X16 1# 11#
  172# -> wMaxInt8X16 1# 12#
  173# -> wMaxInt8X16 1# 13#
  174# -> wMaxInt8X16 1# 14#
  175# -> wMaxInt8X16 1# 15#
  176# -> wMaxInt8X16 1# 16#
  177# -> wMaxInt8X16 1# 17#
  178# -> wMaxInt8X16 1# 18#
  179# -> wMaxInt8X16 1# 19#
  180# -> wMaxInt8X16 1# 20#
  181# -> wMaxInt8X16 1# 21#
  182# -> wMaxInt8X16 1# 22#
  183# -> wMaxInt8X16 1# 23#
  184# -> wMaxInt8X16 1# 24#
  185# -> wMaxInt8X16 1# 25#
  186# -> wMaxInt8X16 1# 26#
  187# -> wMaxInt8X16 1# 27#
  188# -> wMaxInt8X16 1# 28#
  189# -> wMaxInt8X16 1# 29#
  190# -> wMaxInt8X16 1# 30#
  191# -> wMaxInt8X16 1# 31#
  192# -> wMaxInt8X16 2# 0#
  193# -> wMaxInt8X16 2# 1#
  194# -> wMaxInt8X16 2# 2#
  195# -> wMaxInt8X16 2# 3#
  196# -> wMaxInt8X16 2# 4#
  197# -> wMaxInt8X16 2# 5#
  198# -> wMaxInt8X16 2# 6#
  199# -> wMaxInt8X16 2# 7#
  200# -> wMaxInt8X16 2# 8#
  201# -> wMaxInt8X16 2# 9#
  202# -> wMaxInt8X16 2# 10#
  203# -> wMaxInt8X16 2# 11#
  204# -> wMaxInt8X16 2# 12#
  205# -> wMaxInt8X16 2# 13#
  206# -> wMaxInt8X16 2# 14#
  207# -> wMaxInt8X16 2# 15#
  208# -> wMaxInt8X16 2# 16#
  209# -> wMaxInt8X16 2# 17#
  210# -> wMaxInt8X16 2# 18#
  211# -> wMaxInt8X16 2# 19#
  212# -> wMaxInt8X16 2# 20#
  213# -> wMaxInt8X16 2# 21#
  214# -> wMaxInt8X16 2# 22#
  215# -> wMaxInt8X16 2# 23#
  216# -> wMaxInt8X16 2# 24#
  217# -> wMaxInt8X16 2# 25#
  218# -> wMaxInt8X16 2# 26#
  219# -> wMaxInt8X16 2# 27#
  220# -> wMaxInt8X16 2# 28#
  221# -> wMaxInt8X16 2# 29#
  222# -> wMaxInt8X16 2# 30#
  223# -> wMaxInt8X16 2# 31#
  224# -> wMaxInt8X16 3# 0#
  225# -> wMaxInt8X16 3# 1#
  226# -> wMaxInt8X16 3# 2#
  227# -> wMaxInt8X16 3# 3#
  228# -> wMaxInt8X16 3# 4#
  229# -> wMaxInt8X16 3# 5#
  230# -> wMaxInt8X16 3# 6#
  231# -> wMaxInt8X16 3# 7#
  232# -> wMaxInt8X16 3# 8#
  233# -> wMaxInt8X16 3# 9#
  234# -> wMaxInt8X16 3# 10#
  235# -> wMaxInt8X16 3# 11#
  236# -> wMaxInt8X16 3# 12#
  237# -> wMaxInt8X16 3# 13#
  238# -> wMaxInt8X16 3# 14#
  239# -> wMaxInt8X16 3# 15#
  240# -> wMaxInt8X16 3# 16#
  241# -> wMaxInt8X16 3# 17#
  242# -> wMaxInt8X16 3# 18#
  243# -> wMaxInt8X16 3# 19#
  244# -> wMaxInt8X16 3# 20#
  245# -> wMaxInt8X16 3# 21#
  246# -> wMaxInt8X16 3# 22#
  247# -> wMaxInt8X16 3# 23#
  248# -> wMaxInt8X16 3# 24#
  249# -> wMaxInt8X16 3# 25#
  250# -> wMaxInt8X16 3# 26#
  251# -> wMaxInt8X16 3# 27#
  252# -> wMaxInt8X16 3# 28#
  253# -> wMaxInt8X16 3# 29#
  254# -> wMaxInt8X16 3# 30#
  255# -> wMaxInt8X16 3# 31#
  256# -> wMinInt8X32 0# 0#
  257# -> wMinInt8X32 0# 1#
  258# -> wMinInt8X32 0# 2#
  259# -> wMinInt8X32 0# 3#
  260# -> wMinInt8X32 0# 4#
  261# -> wMinInt8X32 0# 5#
  262# -> wMinInt8X32 0# 6#
  263# -> wMinInt8X32 0# 7#
  264# -> wMinInt8X32 0# 8#
  265# -> wMinInt8X32 0# 9#
  266# -> wMinInt8X32 0# 10#
  267# -> wMinInt8X32 0# 11#
  268# -> wMinInt8X32 0# 12#
  269# -> wMinInt8X32 0# 13#
  270# -> wMinInt8X32 0# 14#
  271# -> wMinInt8X32 0# 15#
  272# -> wMinInt8X32 0# 16#
  273# -> wMinInt8X32 0# 17#
  274# -> wMinInt8X32 0# 18#
  275# -> wMinInt8X32 0# 19#
  276# -> wMinInt8X32 0# 20#
  277# -> wMinInt8X32 0# 21#
  278# -> wMinInt8X32 0# 22#
  279# -> wMinInt8X32 0# 23#
  280# -> wMinInt8X32 0# 24#
  281# -> wMinInt8X32 0# 25#
  282# -> wMinInt8X32 0# 26#
  283# -> wMinInt8X32 0# 27#
  284# -> wMinInt8X32 0# 28#
  285# -> wMinInt8X32 0# 29#
  286# -> wMinInt8X32 0# 30#
  287# -> wMinInt8X32 0# 31#
  288# -> wMinInt8X32 0# 32#
  289# -> wMinInt8X32 0# 33#
  290# -> wMinInt8X32 0# 34#
  291# -> wMinInt8X32 0# 35#
  292# -> wMinInt8X32 0# 36#
  293# -> wMinInt8X32 0# 37#
  294# -> wMinInt8X32 0# 38#
  295# -> wMinInt8X32 0# 39#
  296# -> wMinInt8X32 0# 40#
  297# -> wMinInt8X32 0# 41#
  298# -> wMinInt8X32 0# 42#
  299# -> wMinInt8X32 0# 43#
  300# -> wMinInt8X32 0# 44#
  301# -> wMinInt8X32 0# 45#
  302# -> wMinInt8X32 0# 46#
  303# -> wMinInt8X32 0# 47#
  304# -> wMinInt8X32 0# 48#
  305# -> wMinInt8X32 0# 49#
  306# -> wMinInt8X32 0# 50#
  307# -> wMinInt8X32 0# 51#
  308# -> wMinInt8X32 0# 52#
  309# -> wMinInt8X32 0# 53#
  310# -> wMinInt8X32 0# 54#
  311# -> wMinInt8X32 0# 55#
  312# -> wMinInt8X32 0# 56#
  313# -> wMinInt8X32 0# 57#
  314# -> wMinInt8X32 0# 58#
  315# -> wMinInt8X32 0# 59#
  316# -> wMinInt8X32 0# 60#
  317# -> wMinInt8X32 0# 61#
  318# -> wMinInt8X32 0# 62#
  319# -> wMinInt8X32 0# 63#
  320# -> wMinInt8X32 1# 0#
  321# -> wMinInt8X32 1# 1#
  322# -> wMinInt8X32 1# 2#
  323# -> wMinInt8X32 1# 3#
  324# -> wMinInt8X32 1# 4#
  325# -> wMinInt8X32 1# 5#
  326# -> wMinInt8X32 1# 6#
  327# -> wMinInt8X32 1# 7#
  328# -> wMinInt8X32 1# 8#
  329# -> wMinInt8X32 1# 9#
  330# -> wMinInt8X32 1# 10#
  331# -> wMinInt8X32 1# 11#
  332# -> wMinInt8X32 1# 12#
  333# -> wMinInt8X32 1# 13#
  334# -> wMinInt8X32 1# 14#
  335# -> wMinInt8X32 1# 15#
  336# -> wMinInt8X32 1# 16#
  337# -> wMinInt8X32 1# 17#
  338# -> wMinInt8X32 1# 18#
  339# -> wMinInt8X32 1# 19#
  340# -> wMinInt8X32 1# 20#
  341# -> wMinInt8X32 1# 21#
  342# -> wMinInt8X32 1# 22#
  343# -> wMinInt8X32 1# 23#
  344# -> wMinInt8X32 1# 24#
  345# -> wMinInt8X32 1# 25#
  346# -> wMinInt8X32 1# 26#
  347# -> wMinInt8X32 1# 27#
  348# -> wMinInt8X32 1# 28#
  349# -> wMinInt8X32 1# 29#
  350# -> wMinInt8X32 1# 30#
  351# -> wMinInt8X32 1# 31#
  352# -> wMinInt8X32 1# 32#
  353# -> wMinInt8X32 1# 33#
  354# -> wMinInt8X32 1# 34#
  355# -> wMinInt8X32 1# 35#
  356# -> wMinInt8X32 1# 36#
  357# -> wMinInt8X32 1# 37#
  358# -> wMinInt8X32 1# 38#
  359# -> wMinInt8X32 1# 39#
  360# -> wMinInt8X32 1# 40#
  361# -> wMinInt8X32 1# 41#
  362# -> wMinInt8X32 1# 42#
  363# -> wMinInt8X32 1# 43#
  364# -> wMinInt8X32 1# 44#
  365# -> wMinInt8X32 1# 45#
  366# -> wMinInt8X32 1# 46#
  367# -> wMinInt8X32 1# 47#
  368# -> wMinInt8X32 1# 48#
  369# -> wMinInt8X32 1# 49#
  370# -> wMinInt8X32 1# 50#
  371# -> wMinInt8X32 1# 51#
  372# -> wMinInt8X32 1# 52#
  373# -> wMinInt8X32 1# 53#
  374# -> wMinInt8X32 1# 54#
  375# -> wMinInt8X32 1# 55#
  376# -> wMinInt8X32 1# 56#
  377# -> wMinInt8X32 1# 57#
  378# -> wMinInt8X32 1# 58#
  379# -> wMinInt8X32 1# 59#
  380# -> wMinInt8X32 1# 60#
  381# -> wMinInt8X32 1# 61#
  382# -> wMinInt8X32 1# 62#
  383# -> wMinInt8X32 1# 63#
  384# -> wMinInt8X32 2# 0#
  385# -> wMinInt8X32 2# 1#
  386# -> wMinInt8X32 2# 2#
  387# -> wMinInt8X32 2# 3#
  388# -> wMinInt8X32 2# 4#
  389# -> wMinInt8X32 2# 5#
  390# -> wMinInt8X32 2# 6#
  391# -> wMinInt8X32 2# 7#
  392# -> wMinInt8X32 2# 8#
  393# -> wMinInt8X32 2# 9#
  394# -> wMinInt8X32 2# 10#
  395# -> wMinInt8X32 2# 11#
  396# -> wMinInt8X32 2# 12#
  397# -> wMinInt8X32 2# 13#
  398# -> wMinInt8X32 2# 14#
  399# -> wMinInt8X32 2# 15#
  400# -> wMinInt8X32 2# 16#
  401# -> wMinInt8X32 2# 17#
  402# -> wMinInt8X32 2# 18#
  403# -> wMinInt8X32 2# 19#
  404# -> wMinInt8X32 2# 20#
  405# -> wMinInt8X32 2# 21#
  406# -> wMinInt8X32 2# 22#
  407# -> wMinInt8X32 2# 23#
  408# -> wMinInt8X32 2# 24#
  409# -> wMinInt8X32 2# 25#
  410# -> wMinInt8X32 2# 26#
  411# -> wMinInt8X32 2# 27#
  412# -> wMinInt8X32 2# 28#
  413# -> wMinInt8X32 2# 29#
  414# -> wMinInt8X32 2# 30#
  415# -> wMinInt8X32 2# 31#
  416# -> wMinInt8X32 2# 32#
  417# -> wMinInt8X32 2# 33#
  418# -> wMinInt8X32 2# 34#
  419# -> wMinInt8X32 2# 35#
  420# -> wMinInt8X32 2# 36#
  421# -> wMinInt8X32 2# 37#
  422# -> wMinInt8X32 2# 38#
  423# -> wMinInt8X32 2# 39#
  424# -> wMinInt8X32 2# 40#
  425# -> wMinInt8X32 2# 41#
  426# -> wMinInt8X32 2# 42#
  427# -> wMinInt8X32 2# 43#
  428# -> wMinInt8X32 2# 44#
  429# -> wMinInt8X32 2# 45#
  430# -> wMinInt8X32 2# 46#
  431# -> wMinInt8X32 2# 47#
  432# -> wMinInt8X32 2# 48#
  433# -> wMinInt8X32 2# 49#
  434# -> wMinInt8X32 2# 50#
  435# -> wMinInt8X32 2# 51#
  436# -> wMinInt8X32 2# 52#
  437# -> wMinInt8X32 2# 53#
  438# -> wMinInt8X32 2# 54#
  439# -> wMinInt8X32 2# 55#
  440# -> wMinInt8X32 2# 56#
  441# -> wMinInt8X32 2# 57#
  442# -> wMinInt8X32 2# 58#
  443# -> wMinInt8X32 2# 59#
  444# -> wMinInt8X32 2# 60#
  445# -> wMinInt8X32 2# 61#
  446# -> wMinInt8X32 2# 62#
  447# -> wMinInt8X32 2# 63#
  448# -> wMinInt8X32 3# 0#
  449# -> wMinInt8X32 3# 1#
  450# -> wMinInt8X32 3# 2#
  451# -> wMinInt8X32 3# 3#
  452# -> wMinInt8X32 3# 4#
  453# -> wMinInt8X32 3# 5#
  454# -> wMinInt8X32 3# 6#
  455# -> wMinInt8X32 3# 7#
  456# -> wMinInt8X32 3# 8#
  457# -> wMinInt8X32 3# 9#
  458# -> wMinInt8X32 3# 10#
  459# -> wMinInt8X32 3# 11#
  460# -> wMinInt8X32 3# 12#
  461# -> wMinInt8X32 3# 13#
  462# -> wMinInt8X32 3# 14#
  463# -> wMinInt8X32 3# 15#
  464# -> wMinInt8X32 3# 16#
  465# -> wMinInt8X32 3# 17#
  466# -> wMinInt8X32 3# 18#
  467# -> wMinInt8X32 3# 19#
  468# -> wMinInt8X32 3# 20#
  469# -> wMinInt8X32 3# 21#
  470# -> wMinInt8X32 3# 22#
  471# -> wMinInt8X32 3# 23#
  472# -> wMinInt8X32 3# 24#
  473# -> wMinInt8X32 3# 25#
  474# -> wMinInt8X32 3# 26#
  475# -> wMinInt8X32 3# 27#
  476# -> wMinInt8X32 3# 28#
  477# -> wMinInt8X32 3# 29#
  478# -> wMinInt8X32 3# 30#
  479# -> wMinInt8X32 3# 31#
  480# -> wMinInt8X32 3# 32#
  481# -> wMinInt8X32 3# 33#
  482# -> wMinInt8X32 3# 34#
  483# -> wMinInt8X32 3# 35#
  484# -> wMinInt8X32 3# 36#
  485# -> wMinInt8X32 3# 37#
  486# -> wMinInt8X32 3# 38#
  487# -> wMinInt8X32 3# 39#
  488# -> wMinInt8X32 3# 40#
  489# -> wMinInt8X32 3# 41#
  490# -> wMinInt8X32 3# 42#
  491# -> wMinInt8X32 3# 43#
  492# -> wMinInt8X32 3# 44#
  493# -> wMinInt8X32 3# 45#
  494# -> wMinInt8X32 3# 46#
  495# -> wMinInt8X32 3# 47#
  496# -> wMinInt8X32 3# 48#
  497# -> wMinInt8X32 3# 49#
  498# -> wMinInt8X32 3# 50#
  499# -> wMinInt8X32 3# 51#
  500# -> wMinInt8X32 3# 52#
  501# -> wMinInt8X32 3# 53#
  502# -> wMinInt8X32 3# 54#
  503# -> wMinInt8X32 3# 55#
  504# -> wMinInt8X32 3# 56#
  505# -> wMinInt8X32 3# 57#
  506# -> wMinInt8X32 3# 58#
  507# -> wMinInt8X32 3# 59#
  508# -> wMinInt8X32 3# 60#
  509# -> wMinInt8X32 3# 61#
  510# -> wMinInt8X32 3# 62#
  511# -> wMinInt8X32 3# 63#
  512# -> wMaxInt8X32 0# 0#
  513# -> wMaxInt8X32 0# 1#
  514# -> wMaxInt8X32 0# 2#
  515# -> wMaxInt8X32 0# 3#
  516# -> wMaxInt8X32 0# 4#
  517# -> wMaxInt8X32 0# 5#
  518# -> wMaxInt8X32 0# 6#
  519# -> wMaxInt8X32 0# 7#
  520# -> wMaxInt8X32 0# 8#
  521# -> wMaxInt8X32 0# 9#
  522# -> wMaxInt8X32 0# 10#
  523# -> wMaxInt8X32 0# 11#
  524# -> wMaxInt8X32 0# 12#
  525# -> wMaxInt8X32 0# 13#
  526# -> wMaxInt8X32 0# 14#
  527# -> wMaxInt8X32 0# 15#
  528# -> wMaxInt8X32 0# 16#
  529# -> wMaxInt8X32 0# 17#
  530# -> wMaxInt8X32 0# 18#
  531# -> wMaxInt8X32 0# 19#
  532# -> wMaxInt8X32 0# 20#
  533# -> wMaxInt8X32 0# 21#
  534# -> wMaxInt8X32 0# 22#
  535# -> wMaxInt8X32 0# 23#
  536# -> wMaxInt8X32 0# 24#
  537# -> wMaxInt8X32 0# 25#
  538# -> wMaxInt8X32 0# 26#
  539# -> wMaxInt8X32 0# 27#
  540# -> wMaxInt8X32 0# 28#
  541# -> wMaxInt8X32 0# 29#
  542# -> wMaxInt8X32 0# 30#
  543# -> wMaxInt8X32 0# 31#
  544# -> wMaxInt8X32 0# 32#
  545# -> wMaxInt8X32 0# 33#
  546# -> wMaxInt8X32 0# 34#
  547# -> wMaxInt8X32 0# 35#
  548# -> wMaxInt8X32 0# 36#
  549# -> wMaxInt8X32 0# 37#
  550# -> wMaxInt8X32 0# 38#
  551# -> wMaxInt8X32 0# 39#
  552# -> wMaxInt8X32 0# 40#
  553# -> wMaxInt8X32 0# 41#
  554# -> wMaxInt8X32 0# 42#
  555# -> wMaxInt8X32 0# 43#
  556# -> wMaxInt8X32 0# 44#
  557# -> wMaxInt8X32 0# 45#
  558# -> wMaxInt8X32 0# 46#
  559# -> wMaxInt8X32 0# 47#
  560# -> wMaxInt8X32 0# 48#
  561# -> wMaxInt8X32 0# 49#
  562# -> wMaxInt8X32 0# 50#
  563# -> wMaxInt8X32 0# 51#
  564# -> wMaxInt8X32 0# 52#
  565# -> wMaxInt8X32 0# 53#
  566# -> wMaxInt8X32 0# 54#
  567# -> wMaxInt8X32 0# 55#
  568# -> wMaxInt8X32 0# 56#
  569# -> wMaxInt8X32 0# 57#
  570# -> wMaxInt8X32 0# 58#
  571# -> wMaxInt8X32 0# 59#
  572# -> wMaxInt8X32 0# 60#
  573# -> wMaxInt8X32 0# 61#
  574# -> wMaxInt8X32 0# 62#
  575# -> wMaxInt8X32 0# 63#
  576# -> wMaxInt8X32 1# 0#
  577# -> wMaxInt8X32 1# 1#
  578# -> wMaxInt8X32 1# 2#
  579# -> wMaxInt8X32 1# 3#
  580# -> wMaxInt8X32 1# 4#
  581# -> wMaxInt8X32 1# 5#
  582# -> wMaxInt8X32 1# 6#
  583# -> wMaxInt8X32 1# 7#
  584# -> wMaxInt8X32 1# 8#
  585# -> wMaxInt8X32 1# 9#
  586# -> wMaxInt8X32 1# 10#
  587# -> wMaxInt8X32 1# 11#
  588# -> wMaxInt8X32 1# 12#
  589# -> wMaxInt8X32 1# 13#
  590# -> wMaxInt8X32 1# 14#
  591# -> wMaxInt8X32 1# 15#
  592# -> wMaxInt8X32 1# 16#
  593# -> wMaxInt8X32 1# 17#
  594# -> wMaxInt8X32 1# 18#
  595# -> wMaxInt8X32 1# 19#
  596# -> wMaxInt8X32 1# 20#
  597# -> wMaxInt8X32 1# 21#
  598# -> wMaxInt8X32 1# 22#
  599# -> wMaxInt8X32 1# 23#
  600# -> wMaxInt8X32 1# 24#
  601# -> wMaxInt8X32 1# 25#
  602# -> wMaxInt8X32 1# 26#
  603# -> wMaxInt8X32 1# 27#
  604# -> wMaxInt8X32 1# 28#
  605# -> wMaxInt8X32 1# 29#
  606# -> wMaxInt8X32 1# 30#
  607# -> wMaxInt8X32 1# 31#
  608# -> wMaxInt8X32 1# 32#
  609# -> wMaxInt8X32 1# 33#
  610# -> wMaxInt8X32 1# 34#
  611# -> wMaxInt8X32 1# 35#
  612# -> wMaxInt8X32 1# 36#
  613# -> wMaxInt8X32 1# 37#
  614# -> wMaxInt8X32 1# 38#
  615# -> wMaxInt8X32 1# 39#
  616# -> wMaxInt8X32 1# 40#
  617# -> wMaxInt8X32 1# 41#
  618# -> wMaxInt8X32 1# 42#
  619# -> wMaxInt8X32 1# 43#
  620# -> wMaxInt8X32 1# 44#
  621# -> wMaxInt8X32 1# 45#
  622# -> wMaxInt8X32 1# 46#
  623# -> wMaxInt8X32 1# 47#
  624# -> wMaxInt8X32 1# 48#
  625# -> wMaxInt8X32 1# 49#
  626# -> wMaxInt8X32 1# 50#
  627# -> wMaxInt8X32 1# 51#
  628# -> wMaxInt8X32 1# 52#
  629# -> wMaxInt8X32 1# 53#
  630# -> wMaxInt8X32 1# 54#
  631# -> wMaxInt8X32 1# 55#
  632# -> wMaxInt8X32 1# 56#
  633# -> wMaxInt8X32 1# 57#
  634# -> wMaxInt8X32 1# 58#
  635# -> wMaxInt8X32 1# 59#
  636# -> wMaxInt8X32 1# 60#
  637# -> wMaxInt8X32 1# 61#
  638# -> wMaxInt8X32 1# 62#
  639# -> wMaxInt8X32 1# 63#
  640# -> wMaxInt8X32 2# 0#
  641# -> wMaxInt8X32 2# 1#
  642# -> wMaxInt8X32 2# 2#
  643# -> wMaxInt8X32 2# 3#
  644# -> wMaxInt8X32 2# 4#
  645# -> wMaxInt8X32 2# 5#
  646# -> wMaxInt8X32 2# 6#
  647# -> wMaxInt8X32 2# 7#
  648# -> wMaxInt8X32 2# 8#
  649# -> wMaxInt8X32 2# 9#
  650# -> wMaxInt8X32 2# 10#
  651# -> wMaxInt8X32 2# 11#
  652# -> wMaxInt8X32 2# 12#
  653# -> wMaxInt8X32 2# 13#
  654# -> wMaxInt8X32 2# 14#
  655# -> wMaxInt8X32 2# 15#
  656# -> wMaxInt8X32 2# 16#
  657# -> wMaxInt8X32 2# 17#
  658# -> wMaxInt8X32 2# 18#
  659# -> wMaxInt8X32 2# 19#
  660# -> wMaxInt8X32 2# 20#
  661# -> wMaxInt8X32 2# 21#
  662# -> wMaxInt8X32 2# 22#
  663# -> wMaxInt8X32 2# 23#
  664# -> wMaxInt8X32 2# 24#
  665# -> wMaxInt8X32 2# 25#
  666# -> wMaxInt8X32 2# 26#
  667# -> wMaxInt8X32 2# 27#
  668# -> wMaxInt8X32 2# 28#
  669# -> wMaxInt8X32 2# 29#
  670# -> wMaxInt8X32 2# 30#
  671# -> wMaxInt8X32 2# 31#
  672# -> wMaxInt8X32 2# 32#
  673# -> wMaxInt8X32 2# 33#
  674# -> wMaxInt8X32 2# 34#
  675# -> wMaxInt8X32 2# 35#
  676# -> wMaxInt8X32 2# 36#
  677# -> wMaxInt8X32 2# 37#
  678# -> wMaxInt8X32 2# 38#
  679# -> wMaxInt8X32 2# 39#
  680# -> wMaxInt8X32 2# 40#
  681# -> wMaxInt8X32 2# 41#
  682# -> wMaxInt8X32 2# 42#
  683# -> wMaxInt8X32 2# 43#
  684# -> wMaxInt8X32 2# 44#
  685# -> wMaxInt8X32 2# 45#
  686# -> wMaxInt8X32 2# 46#
  687# -> wMaxInt8X32 2# 47#
  688# -> wMaxInt8X32 2# 48#
  689# -> wMaxInt8X32 2# 49#
  690# -> wMaxInt8X32 2# 50#
  691# -> wMaxInt8X32 2# 51#
  692# -> wMaxInt8X32 2# 52#
  693# -> wMaxInt8X32 2# 53#
  694# -> wMaxInt8X32 2# 54#
  695# -> wMaxInt8X32 2# 55#
  696# -> wMaxInt8X32 2# 56#
  697# -> wMaxInt8X32 2# 57#
  698# -> wMaxInt8X32 2# 58#
  699# -> wMaxInt8X32 2# 59#
  700# -> wMaxInt8X32 2# 60#
  701# -> wMaxInt8X32 2# 61#
  702# -> wMaxInt8X32 2# 62#
  703# -> wMaxInt8X32 2# 63#
  704# -> wMaxInt8X32 3# 0#
  705# -> wMaxInt8X32 3# 1#
  706# -> wMaxInt8X32 3# 2#
  707# -> wMaxInt8X32 3# 3#
  708# -> wMaxInt8X32 3# 4#
  709# -> wMaxInt8X32 3# 5#
  710# -> wMaxInt8X32 3# 6#
  711# -> wMaxInt8X32 3# 7#
  712# -> wMaxInt8X32 3# 8#
  713# -> wMaxInt8X32 3# 9#
  714# -> wMaxInt8X32 3# 10#
  715# -> wMaxInt8X32 3# 11#
  716# -> wMaxInt8X32 3# 12#
  717# -> wMaxInt8X32 3# 13#
  718# -> wMaxInt8X32 3# 14#
  719# -> wMaxInt8X32 3# 15#
  720# -> wMaxInt8X32 3# 16#
  721# -> wMaxInt8X32 3# 17#
  722# -> wMaxInt8X32 3# 18#
  723# -> wMaxInt8X32 3# 19#
  724# -> wMaxInt8X32 3# 20#
  725# -> wMaxInt8X32 3# 21#
  726# -> wMaxInt8X32 3# 22#
  727# -> wMaxInt8X32 3# 23#
  728# -> wMaxInt8X32 3# 24#
  729# -> wMaxInt8X32 3# 25#
  730# -> wMaxInt8X32 3# 26#
  731# -> wMaxInt8X32 3# 27#
  732# -> wMaxInt8X32 3# 28#
  733# -> wMaxInt8X32 3# 29#
  734# -> wMaxInt8X32 3# 30#
  735# -> wMaxInt8X32 3# 31#
  736# -> wMaxInt8X32 3# 32#
  737# -> wMaxInt8X32 3# 33#
  738# -> wMaxInt8X32 3# 34#
  739# -> wMaxInt8X32 3# 35#
  740# -> wMaxInt8X32 3# 36#
  741# -> wMaxInt8X32 3# 37#
  742# -> wMaxInt8X32 3# 38#
  743# -> wMaxInt8X32 3# 39#
  744# -> wMaxInt8X32 3# 40#
  745# -> wMaxInt8X32 3# 41#
  746# -> wMaxInt8X32 3# 42#
  747# -> wMaxInt8X32 3# 43#
  748# -> wMaxInt8X32 3# 44#
  749# -> wMaxInt8X32 3# 45#
  750# -> wMaxInt8X32 3# 46#
  751# -> wMaxInt8X32 3# 47#
  752# -> wMaxInt8X32 3# 48#
  753# -> wMaxInt8X32 3# 49#
  754# -> wMaxInt8X32 3# 50#
  755# -> wMaxInt8X32 3# 51#
  756# -> wMaxInt8X32 3# 52#
  757# -> wMaxInt8X32 3# 53#
  758# -> wMaxInt8X32 3# 54#
  759# -> wMaxInt8X32 3# 55#
  760# -> wMaxInt8X32 3# 56#
  761# -> wMaxInt8X32 3# 57#
  762# -> wMaxInt8X32 3# 58#
  763# -> wMaxInt8X32 3# 59#
  764# -> wMaxInt8X32 3# 60#
  765# -> wMaxInt8X32 3# 61#
  766# -> wMaxInt8X32 3# 62#
  767# -> wMaxInt8X32 3# 63#
  768# -> wMinInt8X64 0# 0#
  769# -> wMinInt8X64 0# 1#
  770# -> wMinInt8X64 0# 2#
  771# -> wMinInt8X64 0# 3#
  772# -> wMinInt8X64 0# 4#
  773# -> wMinInt8X64 0# 5#
  774# -> wMinInt8X64 0# 6#
  775# -> wMinInt8X64 0# 7#
  776# -> wMinInt8X64 0# 8#
  777# -> wMinInt8X64 0# 9#
  778# -> wMinInt8X64 0# 10#
  779# -> wMinInt8X64 0# 11#
  780# -> wMinInt8X64 0# 12#
  781# -> wMinInt8X64 0# 13#
  782# -> wMinInt8X64 0# 14#
  783# -> wMinInt8X64 0# 15#
  784# -> wMinInt8X64 0# 16#
  785# -> wMinInt8X64 0# 17#
  786# -> wMinInt8X64 0# 18#
  787# -> wMinInt8X64 0# 19#
  788# -> wMinInt8X64 0# 20#
  789# -> wMinInt8X64 0# 21#
  790# -> wMinInt8X64 0# 22#
  791# -> wMinInt8X64 0# 23#
  792# -> wMinInt8X64 0# 24#
  793# -> wMinInt8X64 0# 25#
  794# -> wMinInt8X64 0# 26#
  795# -> wMinInt8X64 0# 27#
  796# -> wMinInt8X64 0# 28#
  797# -> wMinInt8X64 0# 29#
  798# -> wMinInt8X64 0# 30#
  799# -> wMinInt8X64 0# 31#
  800# -> wMinInt8X64 0# 32#
  801# -> wMinInt8X64 0# 33#
  802# -> wMinInt8X64 0# 34#
  803# -> wMinInt8X64 0# 35#
  804# -> wMinInt8X64 0# 36#
  805# -> wMinInt8X64 0# 37#
  806# -> wMinInt8X64 0# 38#
  807# -> wMinInt8X64 0# 39#
  808# -> wMinInt8X64 0# 40#
  809# -> wMinInt8X64 0# 41#
  810# -> wMinInt8X64 0# 42#
  811# -> wMinInt8X64 0# 43#
  812# -> wMinInt8X64 0# 44#
  813# -> wMinInt8X64 0# 45#
  814# -> wMinInt8X64 0# 46#
  815# -> wMinInt8X64 0# 47#
  816# -> wMinInt8X64 0# 48#
  817# -> wMinInt8X64 0# 49#
  818# -> wMinInt8X64 0# 50#
  819# -> wMinInt8X64 0# 51#
  820# -> wMinInt8X64 0# 52#
  821# -> wMinInt8X64 0# 53#
  822# -> wMinInt8X64 0# 54#
  823# -> wMinInt8X64 0# 55#
  824# -> wMinInt8X64 0# 56#
  825# -> wMinInt8X64 0# 57#
  826# -> wMinInt8X64 0# 58#
  827# -> wMinInt8X64 0# 59#
  828# -> wMinInt8X64 0# 60#
  829# -> wMinInt8X64 0# 61#
  830# -> wMinInt8X64 0# 62#
  831# -> wMinInt8X64 0# 63#
  832# -> wMinInt8X64 0# 64#
  833# -> wMinInt8X64 0# 65#
  834# -> wMinInt8X64 0# 66#
  835# -> wMinInt8X64 0# 67#
  836# -> wMinInt8X64 0# 68#
  837# -> wMinInt8X64 0# 69#
  838# -> wMinInt8X64 0# 70#
  839# -> wMinInt8X64 0# 71#
  840# -> wMinInt8X64 0# 72#
  841# -> wMinInt8X64 0# 73#
  842# -> wMinInt8X64 0# 74#
  843# -> wMinInt8X64 0# 75#
  844# -> wMinInt8X64 0# 76#
  845# -> wMinInt8X64 0# 77#
  846# -> wMinInt8X64 0# 78#
  847# -> wMinInt8X64 0# 79#
  848# -> wMinInt8X64 0# 80#
  849# -> wMinInt8X64 0# 81#
  850# -> wMinInt8X64 0# 82#
  851# -> wMinInt8X64 0# 83#
  852# -> wMinInt8X64 0# 84#
  853# -> wMinInt8X64 0# 85#
  854# -> wMinInt8X64 0# 86#
  855# -> wMinInt8X64 0# 87#
  856# -> wMinInt8X64 0# 88#
  857# -> wMinInt8X64 0# 89#
  858# -> wMinInt8X64 0# 90#
  859# -> wMinInt8X64 0# 91#
  860# -> wMinInt8X64 0# 92#
  861# -> wMinInt8X64 0# 93#
  862# -> wMinInt8X64 0# 94#
  863# -> wMinInt8X64 0# 95#
  864# -> wMinInt8X64 0# 96#
  865# -> wMinInt8X64 0# 97#
  866# -> wMinInt8X64 0# 98#
  867# -> wMinInt8X64 0# 99#
  868# -> wMinInt8X64 0# 100#
  869# -> wMinInt8X64 0# 101#
  870# -> wMinInt8X64 0# 102#
  871# -> wMinInt8X64 0# 103#
  872# -> wMinInt8X64 0# 104#
  873# -> wMinInt8X64 0# 105#
  874# -> wMinInt8X64 0# 106#
  875# -> wMinInt8X64 0# 107#
  876# -> wMinInt8X64 0# 108#
  877# -> wMinInt8X64 0# 109#
  878# -> wMinInt8X64 0# 110#
  879# -> wMinInt8X64 0# 111#
  880# -> wMinInt8X64 0# 112#
  881# -> wMinInt8X64 0# 113#
  882# -> wMinInt8X64 0# 114#
  883# -> wMinInt8X64 0# 115#
  884# -> wMinInt8X64 0# 116#
  885# -> wMinInt8X64 0# 117#
  886# -> wMinInt8X64 0# 118#
  887# -> wMinInt8X64 0# 119#
  888# -> wMinInt8X64 0# 120#
  889# -> wMinInt8X64 0# 121#
  890# -> wMinInt8X64 0# 122#
  891# -> wMinInt8X64 0# 123#
  892# -> wMinInt8X64 0# 124#
  893# -> wMinInt8X64 0# 125#
  894# -> wMinInt8X64 0# 126#
  895# -> wMinInt8X64 0# 127#
  896# -> wMinInt8X64 1# 0#
  897# -> wMinInt8X64 1# 1#
  898# -> wMinInt8X64 1# 2#
  899# -> wMinInt8X64 1# 3#
  900# -> wMinInt8X64 1# 4#
  901# -> wMinInt8X64 1# 5#
  902# -> wMinInt8X64 1# 6#
  903# -> wMinInt8X64 1# 7#
  904# -> wMinInt8X64 1# 8#
  905# -> wMinInt8X64 1# 9#
  906# -> wMinInt8X64 1# 10#
  907# -> wMinInt8X64 1# 11#
  908# -> wMinInt8X64 1# 12#
  909# -> wMinInt8X64 1# 13#
  910# -> wMinInt8X64 1# 14#
  911# -> wMinInt8X64 1# 15#
  912# -> wMinInt8X64 1# 16#
  913# -> wMinInt8X64 1# 17#
  914# -> wMinInt8X64 1# 18#
  915# -> wMinInt8X64 1# 19#
  916# -> wMinInt8X64 1# 20#
  917# -> wMinInt8X64 1# 21#
  918# -> wMinInt8X64 1# 22#
  919# -> wMinInt8X64 1# 23#
  920# -> wMinInt8X64 1# 24#
  921# -> wMinInt8X64 1# 25#
  922# -> wMinInt8X64 1# 26#
  923# -> wMinInt8X64 1# 27#
  924# -> wMinInt8X64 1# 28#
  925# -> wMinInt8X64 1# 29#
  926# -> wMinInt8X64 1# 30#
  927# -> wMinInt8X64 1# 31#
  928# -> wMinInt8X64 1# 32#
  929# -> wMinInt8X64 1# 33#
  930# -> wMinInt8X64 1# 34#
  931# -> wMinInt8X64 1# 35#
  932# -> wMinInt8X64 1# 36#
  933# -> wMinInt8X64 1# 37#
  934# -> wMinInt8X64 1# 38#
  935# -> wMinInt8X64 1# 39#
  936# -> wMinInt8X64 1# 40#
  937# -> wMinInt8X64 1# 41#
  938# -> wMinInt8X64 1# 42#
  939# -> wMinInt8X64 1# 43#
  940# -> wMinInt8X64 1# 44#
  941# -> wMinInt8X64 1# 45#
  942# -> wMinInt8X64 1# 46#
  943# -> wMinInt8X64 1# 47#
  944# -> wMinInt8X64 1# 48#
  945# -> wMinInt8X64 1# 49#
  946# -> wMinInt8X64 1# 50#
  947# -> wMinInt8X64 1# 51#
  948# -> wMinInt8X64 1# 52#
  949# -> wMinInt8X64 1# 53#
  950# -> wMinInt8X64 1# 54#
  951# -> wMinInt8X64 1# 55#
  952# -> wMinInt8X64 1# 56#
  953# -> wMinInt8X64 1# 57#
  954# -> wMinInt8X64 1# 58#
  955# -> wMinInt8X64 1# 59#
  956# -> wMinInt8X64 1# 60#
  957# -> wMinInt8X64 1# 61#
  958# -> wMinInt8X64 1# 62#
  959# -> wMinInt8X64 1# 63#
  960# -> wMinInt8X64 1# 64#
  961# -> wMinInt8X64 1# 65#
  962# -> wMinInt8X64 1# 66#
  963# -> wMinInt8X64 1# 67#
  964# -> wMinInt8X64 1# 68#
  965# -> wMinInt8X64 1# 69#
  966# -> wMinInt8X64 1# 70#
  967# -> wMinInt8X64 1# 71#
  968# -> wMinInt8X64 1# 72#
  969# -> wMinInt8X64 1# 73#
  970# -> wMinInt8X64 1# 74#
  971# -> wMinInt8X64 1# 75#
  972# -> wMinInt8X64 1# 76#
  973# -> wMinInt8X64 1# 77#
  974# -> wMinInt8X64 1# 78#
  975# -> wMinInt8X64 1# 79#
  976# -> wMinInt8X64 1# 80#
  977# -> wMinInt8X64 1# 81#
  978# -> wMinInt8X64 1# 82#
  979# -> wMinInt8X64 1# 83#
  980# -> wMinInt8X64 1# 84#
  981# -> wMinInt8X64 1# 85#
  982# -> wMinInt8X64 1# 86#
  983# -> wMinInt8X64 1# 87#
  984# -> wMinInt8X64 1# 88#
  985# -> wMinInt8X64 1# 89#
  986# -> wMinInt8X64 1# 90#
  987# -> wMinInt8X64 1# 91#
  988# -> wMinInt8X64 1# 92#
  989# -> wMinInt8X64 1# 93#
  990# -> wMinInt8X64 1# 94#
  991# -> wMinInt8X64 1# 95#
  992# -> wMinInt8X64 1# 96#
  993# -> wMinInt8X64 1# 97#
  994# -> wMinInt8X64 1# 98#
  995# -> wMinInt8X64 1# 99#
  996# -> wMinInt8X64 1# 100#
  997# -> wMinInt8X64 1# 101#
  998# -> wMinInt8X64 1# 102#
  999# -> wMinInt8X64 1# 103#
  1000# -> wMinInt8X64 1# 104#
  1001# -> wMinInt8X64 1# 105#
  1002# -> wMinInt8X64 1# 106#
  1003# -> wMinInt8X64 1# 107#
  1004# -> wMinInt8X64 1# 108#
  1005# -> wMinInt8X64 1# 109#
  1006# -> wMinInt8X64 1# 110#
  1007# -> wMinInt8X64 1# 111#
  1008# -> wMinInt8X64 1# 112#
  1009# -> wMinInt8X64 1# 113#
  1010# -> wMinInt8X64 1# 114#
  1011# -> wMinInt8X64 1# 115#
  1012# -> wMinInt8X64 1# 116#
  1013# -> wMinInt8X64 1# 117#
  1014# -> wMinInt8X64 1# 118#
  1015# -> wMinInt8X64 1# 119#
  1016# -> wMinInt8X64 1# 120#
  1017# -> wMinInt8X64 1# 121#
  1018# -> wMinInt8X64 1# 122#
  1019# -> wMinInt8X64 1# 123#
  1020# -> wMinInt8X64 1# 124#
  1021# -> wMinInt8X64 1# 125#
  1022# -> wMinInt8X64 1# 126#
  1023# -> wMinInt8X64 1# 127#
  1024# -> wMinInt8X64 2# 0#
  1025# -> wMinInt8X64 2# 1#
  1026# -> wMinInt8X64 2# 2#
  1027# -> wMinInt8X64 2# 3#
  1028# -> wMinInt8X64 2# 4#
  1029# -> wMinInt8X64 2# 5#
  1030# -> wMinInt8X64 2# 6#
  1031# -> wMinInt8X64 2# 7#
  1032# -> wMinInt8X64 2# 8#
  1033# -> wMinInt8X64 2# 9#
  1034# -> wMinInt8X64 2# 10#
  1035# -> wMinInt8X64 2# 11#
  1036# -> wMinInt8X64 2# 12#
  1037# -> wMinInt8X64 2# 13#
  1038# -> wMinInt8X64 2# 14#
  1039# -> wMinInt8X64 2# 15#
  1040# -> wMinInt8X64 2# 16#
  1041# -> wMinInt8X64 2# 17#
  1042# -> wMinInt8X64 2# 18#
  1043# -> wMinInt8X64 2# 19#
  1044# -> wMinInt8X64 2# 20#
  1045# -> wMinInt8X64 2# 21#
  1046# -> wMinInt8X64 2# 22#
  1047# -> wMinInt8X64 2# 23#
  1048# -> wMinInt8X64 2# 24#
  1049# -> wMinInt8X64 2# 25#
  1050# -> wMinInt8X64 2# 26#
  1051# -> wMinInt8X64 2# 27#
  1052# -> wMinInt8X64 2# 28#
  1053# -> wMinInt8X64 2# 29#
  1054# -> wMinInt8X64 2# 30#
  1055# -> wMinInt8X64 2# 31#
  1056# -> wMinInt8X64 2# 32#
  1057# -> wMinInt8X64 2# 33#
  1058# -> wMinInt8X64 2# 34#
  1059# -> wMinInt8X64 2# 35#
  1060# -> wMinInt8X64 2# 36#
  1061# -> wMinInt8X64 2# 37#
  1062# -> wMinInt8X64 2# 38#
  1063# -> wMinInt8X64 2# 39#
  1064# -> wMinInt8X64 2# 40#
  1065# -> wMinInt8X64 2# 41#
  1066# -> wMinInt8X64 2# 42#
  1067# -> wMinInt8X64 2# 43#
  1068# -> wMinInt8X64 2# 44#
  1069# -> wMinInt8X64 2# 45#
  1070# -> wMinInt8X64 2# 46#
  1071# -> wMinInt8X64 2# 47#
  1072# -> wMinInt8X64 2# 48#
  1073# -> wMinInt8X64 2# 49#
  1074# -> wMinInt8X64 2# 50#
  1075# -> wMinInt8X64 2# 51#
  1076# -> wMinInt8X64 2# 52#
  1077# -> wMinInt8X64 2# 53#
  1078# -> wMinInt8X64 2# 54#
  1079# -> wMinInt8X64 2# 55#
  1080# -> wMinInt8X64 2# 56#
  1081# -> wMinInt8X64 2# 57#
  1082# -> wMinInt8X64 2# 58#
  1083# -> wMinInt8X64 2# 59#
  1084# -> wMinInt8X64 2# 60#
  1085# -> wMinInt8X64 2# 61#
  1086# -> wMinInt8X64 2# 62#
  1087# -> wMinInt8X64 2# 63#
  1088# -> wMinInt8X64 2# 64#
  1089# -> wMinInt8X64 2# 65#
  1090# -> wMinInt8X64 2# 66#
  1091# -> wMinInt8X64 2# 67#
  1092# -> wMinInt8X64 2# 68#
  1093# -> wMinInt8X64 2# 69#
  1094# -> wMinInt8X64 2# 70#
  1095# -> wMinInt8X64 2# 71#
  1096# -> wMinInt8X64 2# 72#
  1097# -> wMinInt8X64 2# 73#
  1098# -> wMinInt8X64 2# 74#
  1099# -> wMinInt8X64 2# 75#
  1100# -> wMinInt8X64 2# 76#
  1101# -> wMinInt8X64 2# 77#
  1102# -> wMinInt8X64 2# 78#
  1103# -> wMinInt8X64 2# 79#
  1104# -> wMinInt8X64 2# 80#
  1105# -> wMinInt8X64 2# 81#
  1106# -> wMinInt8X64 2# 82#
  1107# -> wMinInt8X64 2# 83#
  1108# -> wMinInt8X64 2# 84#
  1109# -> wMinInt8X64 2# 85#
  1110# -> wMinInt8X64 2# 86#
  1111# -> wMinInt8X64 2# 87#
  1112# -> wMinInt8X64 2# 88#
  1113# -> wMinInt8X64 2# 89#
  1114# -> wMinInt8X64 2# 90#
  1115# -> wMinInt8X64 2# 91#
  1116# -> wMinInt8X64 2# 92#
  1117# -> wMinInt8X64 2# 93#
  1118# -> wMinInt8X64 2# 94#
  1119# -> wMinInt8X64 2# 95#
  1120# -> wMinInt8X64 2# 96#
  1121# -> wMinInt8X64 2# 97#
  1122# -> wMinInt8X64 2# 98#
  1123# -> wMinInt8X64 2# 99#
  1124# -> wMinInt8X64 2# 100#
  1125# -> wMinInt8X64 2# 101#
  1126# -> wMinInt8X64 2# 102#
  1127# -> wMinInt8X64 2# 103#
  1128# -> wMinInt8X64 2# 104#
  1129# -> wMinInt8X64 2# 105#
  1130# -> wMinInt8X64 2# 106#
  1131# -> wMinInt8X64 2# 107#
  1132# -> wMinInt8X64 2# 108#
  1133# -> wMinInt8X64 2# 109#
  1134# -> wMinInt8X64 2# 110#
  1135# -> wMinInt8X64 2# 111#
  1136# -> wMinInt8X64 2# 112#
  1137# -> wMinInt8X64 2# 113#
  1138# -> wMinInt8X64 2# 114#
  1139# -> wMinInt8X64 2# 115#
  1140# -> wMinInt8X64 2# 116#
  1141# -> wMinInt8X64 2# 117#
  1142# -> wMinInt8X64 2# 118#
  1143# -> wMinInt8X64 2# 119#
  1144# -> wMinInt8X64 2# 120#
  1145# -> wMinInt8X64 2# 121#
  1146# -> wMinInt8X64 2# 122#
  1147# -> wMinInt8X64 2# 123#
  1148# -> wMinInt8X64 2# 124#
  1149# -> wMinInt8X64 2# 125#
  1150# -> wMinInt8X64 2# 126#
  1151# -> wMinInt8X64 2# 127#
  1152# -> wMinInt8X64 3# 0#
  1153# -> wMinInt8X64 3# 1#
  1154# -> wMinInt8X64 3# 2#
  1155# -> wMinInt8X64 3# 3#
  1156# -> wMinInt8X64 3# 4#
  1157# -> wMinInt8X64 3# 5#
  1158# -> wMinInt8X64 3# 6#
  1159# -> wMinInt8X64 3# 7#
  1160# -> wMinInt8X64 3# 8#
  1161# -> wMinInt8X64 3# 9#
  1162# -> wMinInt8X64 3# 10#
  1163# -> wMinInt8X64 3# 11#
  1164# -> wMinInt8X64 3# 12#
  1165# -> wMinInt8X64 3# 13#
  1166# -> wMinInt8X64 3# 14#
  1167# -> wMinInt8X64 3# 15#
  1168# -> wMinInt8X64 3# 16#
  1169# -> wMinInt8X64 3# 17#
  1170# -> wMinInt8X64 3# 18#
  1171# -> wMinInt8X64 3# 19#
  1172# -> wMinInt8X64 3# 20#
  1173# -> wMinInt8X64 3# 21#
  1174# -> wMinInt8X64 3# 22#
  1175# -> wMinInt8X64 3# 23#
  1176# -> wMinInt8X64 3# 24#
  1177# -> wMinInt8X64 3# 25#
  1178# -> wMinInt8X64 3# 26#
  1179# -> wMinInt8X64 3# 27#
  1180# -> wMinInt8X64 3# 28#
  1181# -> wMinInt8X64 3# 29#
  1182# -> wMinInt8X64 3# 30#
  1183# -> wMinInt8X64 3# 31#
  1184# -> wMinInt8X64 3# 32#
  1185# -> wMinInt8X64 3# 33#
  1186# -> wMinInt8X64 3# 34#
  1187# -> wMinInt8X64 3# 35#
  1188# -> wMinInt8X64 3# 36#
  1189# -> wMinInt8X64 3# 37#
  1190# -> wMinInt8X64 3# 38#
  1191# -> wMinInt8X64 3# 39#
  1192# -> wMinInt8X64 3# 40#
  1193# -> wMinInt8X64 3# 41#
  1194# -> wMinInt8X64 3# 42#
  1195# -> wMinInt8X64 3# 43#
  1196# -> wMinInt8X64 3# 44#
  1197# -> wMinInt8X64 3# 45#
  1198# -> wMinInt8X64 3# 46#
  1199# -> wMinInt8X64 3# 47#
  1200# -> wMinInt8X64 3# 48#
  1201# -> wMinInt8X64 3# 49#
  1202# -> wMinInt8X64 3# 50#
  1203# -> wMinInt8X64 3# 51#
  1204# -> wMinInt8X64 3# 52#
  1205# -> wMinInt8X64 3# 53#
  1206# -> wMinInt8X64 3# 54#
  1207# -> wMinInt8X64 3# 55#
  1208# -> wMinInt8X64 3# 56#
  1209# -> wMinInt8X64 3# 57#
  1210# -> wMinInt8X64 3# 58#
  1211# -> wMinInt8X64 3# 59#
  1212# -> wMinInt8X64 3# 60#
  1213# -> wMinInt8X64 3# 61#
  1214# -> wMinInt8X64 3# 62#
  1215# -> wMinInt8X64 3# 63#
  1216# -> wMinInt8X64 3# 64#
  1217# -> wMinInt8X64 3# 65#
  1218# -> wMinInt8X64 3# 66#
  1219# -> wMinInt8X64 3# 67#
  1220# -> wMinInt8X64 3# 68#
  1221# -> wMinInt8X64 3# 69#
  1222# -> wMinInt8X64 3# 70#
  1223# -> wMinInt8X64 3# 71#
  1224# -> wMinInt8X64 3# 72#
  1225# -> wMinInt8X64 3# 73#
  1226# -> wMinInt8X64 3# 74#
  1227# -> wMinInt8X64 3# 75#
  1228# -> wMinInt8X64 3# 76#
  1229# -> wMinInt8X64 3# 77#
  1230# -> wMinInt8X64 3# 78#
  1231# -> wMinInt8X64 3# 79#
  1232# -> wMinInt8X64 3# 80#
  1233# -> wMinInt8X64 3# 81#
  1234# -> wMinInt8X64 3# 82#
  1235# -> wMinInt8X64 3# 83#
  1236# -> wMinInt8X64 3# 84#
  1237# -> wMinInt8X64 3# 85#
  1238# -> wMinInt8X64 3# 86#
  1239# -> wMinInt8X64 3# 87#
  1240# -> wMinInt8X64 3# 88#
  1241# -> wMinInt8X64 3# 89#
  1242# -> wMinInt8X64 3# 90#
  1243# -> wMinInt8X64 3# 91#
  1244# -> wMinInt8X64 3# 92#
  1245# -> wMinInt8X64 3# 93#
  1246# -> wMinInt8X64 3# 94#
  1247# -> wMinInt8X64 3# 95#
  1248# -> wMinInt8X64 3# 96#
  1249# -> wMinInt8X64 3# 97#
  1250# -> wMinInt8X64 3# 98#
  1251# -> wMinInt8X64 3# 99#
  1252# -> wMinInt8X64 3# 100#
  1253# -> wMinInt8X64 3# 101#
  1254# -> wMinInt8X64 3# 102#
  1255# -> wMinInt8X64 3# 103#
  1256# -> wMinInt8X64 3# 104#
  1257# -> wMinInt8X64 3# 105#
  1258# -> wMinInt8X64 3# 106#
  1259# -> wMinInt8X64 3# 107#
  1260# -> wMinInt8X64 3# 108#
  1261# -> wMinInt8X64 3# 109#
  1262# -> wMinInt8X64 3# 110#
  1263# -> wMinInt8X64 3# 111#
  1264# -> wMinInt8X64 3# 112#
  1265# -> wMinInt8X64 3# 113#
  1266# -> wMinInt8X64 3# 114#
  1267# -> wMinInt8X64 3# 115#
  1268# -> wMinInt8X64 3# 116#
  1269# -> wMinInt8X64 3# 117#
  1270# -> wMinInt8X64 3# 118#
  1271# -> wMinInt8X64 3# 119#
  1272# -> wMinInt8X64 3# 120#
  1273# -> wMinInt8X64 3# 121#
  1274# -> wMinInt8X64 3# 122#
  1275# -> wMinInt8X64 3# 123#
  1276# -> wMinInt8X64 3# 124#
  1277# -> wMinInt8X64 3# 125#
  1278# -> wMinInt8X64 3# 126#
  1279# -> wMinInt8X64 3# 127#
  1280# -> wMaxInt8X64 0# 0#
  1281# -> wMaxInt8X64 0# 1#
  1282# -> wMaxInt8X64 0# 2#
  1283# -> wMaxInt8X64 0# 3#
  1284# -> wMaxInt8X64 0# 4#
  1285# -> wMaxInt8X64 0# 5#
  1286# -> wMaxInt8X64 0# 6#
  1287# -> wMaxInt8X64 0# 7#
  1288# -> wMaxInt8X64 0# 8#
  1289# -> wMaxInt8X64 0# 9#
  1290# -> wMaxInt8X64 0# 10#
  1291# -> wMaxInt8X64 0# 11#
  1292# -> wMaxInt8X64 0# 12#
  1293# -> wMaxInt8X64 0# 13#
  1294# -> wMaxInt8X64 0# 14#
  1295# -> wMaxInt8X64 0# 15#
  1296# -> wMaxInt8X64 0# 16#
  1297# -> wMaxInt8X64 0# 17#
  1298# -> wMaxInt8X64 0# 18#
  1299# -> wMaxInt8X64 0# 19#
  1300# -> wMaxInt8X64 0# 20#
  1301# -> wMaxInt8X64 0# 21#
  1302# -> wMaxInt8X64 0# 22#
  1303# -> wMaxInt8X64 0# 23#
  1304# -> wMaxInt8X64 0# 24#
  1305# -> wMaxInt8X64 0# 25#
  1306# -> wMaxInt8X64 0# 26#
  1307# -> wMaxInt8X64 0# 27#
  1308# -> wMaxInt8X64 0# 28#
  1309# -> wMaxInt8X64 0# 29#
  1310# -> wMaxInt8X64 0# 30#
  1311# -> wMaxInt8X64 0# 31#
  1312# -> wMaxInt8X64 0# 32#
  1313# -> wMaxInt8X64 0# 33#
  1314# -> wMaxInt8X64 0# 34#
  1315# -> wMaxInt8X64 0# 35#
  1316# -> wMaxInt8X64 0# 36#
  1317# -> wMaxInt8X64 0# 37#
  1318# -> wMaxInt8X64 0# 38#
  1319# -> wMaxInt8X64 0# 39#
  1320# -> wMaxInt8X64 0# 40#
  1321# -> wMaxInt8X64 0# 41#
  1322# -> wMaxInt8X64 0# 42#
  1323# -> wMaxInt8X64 0# 43#
  1324# -> wMaxInt8X64 0# 44#
  1325# -> wMaxInt8X64 0# 45#
  1326# -> wMaxInt8X64 0# 46#
  1327# -> wMaxInt8X64 0# 47#
  1328# -> wMaxInt8X64 0# 48#
  1329# -> wMaxInt8X64 0# 49#
  1330# -> wMaxInt8X64 0# 50#
  1331# -> wMaxInt8X64 0# 51#
  1332# -> wMaxInt8X64 0# 52#
  1333# -> wMaxInt8X64 0# 53#
  1334# -> wMaxInt8X64 0# 54#
  1335# -> wMaxInt8X64 0# 55#
  1336# -> wMaxInt8X64 0# 56#
  1337# -> wMaxInt8X64 0# 57#
  1338# -> wMaxInt8X64 0# 58#
  1339# -> wMaxInt8X64 0# 59#
  1340# -> wMaxInt8X64 0# 60#
  1341# -> wMaxInt8X64 0# 61#
  1342# -> wMaxInt8X64 0# 62#
  1343# -> wMaxInt8X64 0# 63#
  1344# -> wMaxInt8X64 0# 64#
  1345# -> wMaxInt8X64 0# 65#
  1346# -> wMaxInt8X64 0# 66#
  1347# -> wMaxInt8X64 0# 67#
  1348# -> wMaxInt8X64 0# 68#
  1349# -> wMaxInt8X64 0# 69#
  1350# -> wMaxInt8X64 0# 70#
  1351# -> wMaxInt8X64 0# 71#
  1352# -> wMaxInt8X64 0# 72#
  1353# -> wMaxInt8X64 0# 73#
  1354# -> wMaxInt8X64 0# 74#
  1355# -> wMaxInt8X64 0# 75#
  1356# -> wMaxInt8X64 0# 76#
  1357# -> wMaxInt8X64 0# 77#
  1358# -> wMaxInt8X64 0# 78#
  1359# -> wMaxInt8X64 0# 79#
  1360# -> wMaxInt8X64 0# 80#
  1361# -> wMaxInt8X64 0# 81#
  1362# -> wMaxInt8X64 0# 82#
  1363# -> wMaxInt8X64 0# 83#
  1364# -> wMaxInt8X64 0# 84#
  1365# -> wMaxInt8X64 0# 85#
  1366# -> wMaxInt8X64 0# 86#
  1367# -> wMaxInt8X64 0# 87#
  1368# -> wMaxInt8X64 0# 88#
  1369# -> wMaxInt8X64 0# 89#
  1370# -> wMaxInt8X64 0# 90#
  1371# -> wMaxInt8X64 0# 91#
  1372# -> wMaxInt8X64 0# 92#
  1373# -> wMaxInt8X64 0# 93#
  1374# -> wMaxInt8X64 0# 94#
  1375# -> wMaxInt8X64 0# 95#
  1376# -> wMaxInt8X64 0# 96#
  1377# -> wMaxInt8X64 0# 97#
  1378# -> wMaxInt8X64 0# 98#
  1379# -> wMaxInt8X64 0# 99#
  1380# -> wMaxInt8X64 0# 100#
  1381# -> wMaxInt8X64 0# 101#
  1382# -> wMaxInt8X64 0# 102#
  1383# -> wMaxInt8X64 0# 103#
  1384# -> wMaxInt8X64 0# 104#
  1385# -> wMaxInt8X64 0# 105#
  1386# -> wMaxInt8X64 0# 106#
  1387# -> wMaxInt8X64 0# 107#
  1388# -> wMaxInt8X64 0# 108#
  1389# -> wMaxInt8X64 0# 109#
  1390# -> wMaxInt8X64 0# 110#
  1391# -> wMaxInt8X64 0# 111#
  1392# -> wMaxInt8X64 0# 112#
  1393# -> wMaxInt8X64 0# 113#
  1394# -> wMaxInt8X64 0# 114#
  1395# -> wMaxInt8X64 0# 115#
  1396# -> wMaxInt8X64 0# 116#
  1397# -> wMaxInt8X64 0# 117#
  1398# -> wMaxInt8X64 0# 118#
  1399# -> wMaxInt8X64 0# 119#
  1400# -> wMaxInt8X64 0# 120#
  1401# -> wMaxInt8X64 0# 121#
  1402# -> wMaxInt8X64 0# 122#
  1403# -> wMaxInt8X64 0# 123#
  1404# -> wMaxInt8X64 0# 124#
  1405# -> wMaxInt8X64 0# 125#
  1406# -> wMaxInt8X64 0# 126#
  1407# -> wMaxInt8X64 0# 127#
  1408# -> wMaxInt8X64 1# 0#
  1409# -> wMaxInt8X64 1# 1#
  1410# -> wMaxInt8X64 1# 2#
  1411# -> wMaxInt8X64 1# 3#
  1412# -> wMaxInt8X64 1# 4#
  1413# -> wMaxInt8X64 1# 5#
  1414# -> wMaxInt8X64 1# 6#
  1415# -> wMaxInt8X64 1# 7#
  1416# -> wMaxInt8X64 1# 8#
  1417# -> wMaxInt8X64 1# 9#
  1418# -> wMaxInt8X64 1# 10#
  1419# -> wMaxInt8X64 1# 11#
  1420# -> wMaxInt8X64 1# 12#
  1421# -> wMaxInt8X64 1# 13#
  1422# -> wMaxInt8X64 1# 14#
  1423# -> wMaxInt8X64 1# 15#
  1424# -> wMaxInt8X64 1# 16#
  1425# -> wMaxInt8X64 1# 17#
  1426# -> wMaxInt8X64 1# 18#
  1427# -> wMaxInt8X64 1# 19#
  1428# -> wMaxInt8X64 1# 20#
  1429# -> wMaxInt8X64 1# 21#
  1430# -> wMaxInt8X64 1# 22#
  1431# -> wMaxInt8X64 1# 23#
  1432# -> wMaxInt8X64 1# 24#
  1433# -> wMaxInt8X64 1# 25#
  1434# -> wMaxInt8X64 1# 26#
  1435# -> wMaxInt8X64 1# 27#
  1436# -> wMaxInt8X64 1# 28#
  1437# -> wMaxInt8X64 1# 29#
  1438# -> wMaxInt8X64 1# 30#
  1439# -> wMaxInt8X64 1# 31#
  1440# -> wMaxInt8X64 1# 32#
  1441# -> wMaxInt8X64 1# 33#
  1442# -> wMaxInt8X64 1# 34#
  1443# -> wMaxInt8X64 1# 35#
  1444# -> wMaxInt8X64 1# 36#
  1445# -> wMaxInt8X64 1# 37#
  1446# -> wMaxInt8X64 1# 38#
  1447# -> wMaxInt8X64 1# 39#
  1448# -> wMaxInt8X64 1# 40#
  1449# -> wMaxInt8X64 1# 41#
  1450# -> wMaxInt8X64 1# 42#
  1451# -> wMaxInt8X64 1# 43#
  1452# -> wMaxInt8X64 1# 44#
  1453# -> wMaxInt8X64 1# 45#
  1454# -> wMaxInt8X64 1# 46#
  1455# -> wMaxInt8X64 1# 47#
  1456# -> wMaxInt8X64 1# 48#
  1457# -> wMaxInt8X64 1# 49#
  1458# -> wMaxInt8X64 1# 50#
  1459# -> wMaxInt8X64 1# 51#
  1460# -> wMaxInt8X64 1# 52#
  1461# -> wMaxInt8X64 1# 53#
  1462# -> wMaxInt8X64 1# 54#
  1463# -> wMaxInt8X64 1# 55#
  1464# -> wMaxInt8X64 1# 56#
  1465# -> wMaxInt8X64 1# 57#
  1466# -> wMaxInt8X64 1# 58#
  1467# -> wMaxInt8X64 1# 59#
  1468# -> wMaxInt8X64 1# 60#
  1469# -> wMaxInt8X64 1# 61#
  1470# -> wMaxInt8X64 1# 62#
  1471# -> wMaxInt8X64 1# 63#
  1472# -> wMaxInt8X64 1# 64#
  1473# -> wMaxInt8X64 1# 65#
  1474# -> wMaxInt8X64 1# 66#
  1475# -> wMaxInt8X64 1# 67#
  1476# -> wMaxInt8X64 1# 68#
  1477# -> wMaxInt8X64 1# 69#
  1478# -> wMaxInt8X64 1# 70#
  1479# -> wMaxInt8X64 1# 71#
  1480# -> wMaxInt8X64 1# 72#
  1481# -> wMaxInt8X64 1# 73#
  1482# -> wMaxInt8X64 1# 74#
  1483# -> wMaxInt8X64 1# 75#
  1484# -> wMaxInt8X64 1# 76#
  1485# -> wMaxInt8X64 1# 77#
  1486# -> wMaxInt8X64 1# 78#
  1487# -> wMaxInt8X64 1# 79#
  1488# -> wMaxInt8X64 1# 80#
  1489# -> wMaxInt8X64 1# 81#
  1490# -> wMaxInt8X64 1# 82#
  1491# -> wMaxInt8X64 1# 83#
  1492# -> wMaxInt8X64 1# 84#
  1493# -> wMaxInt8X64 1# 85#
  1494# -> wMaxInt8X64 1# 86#
  1495# -> wMaxInt8X64 1# 87#
  1496# -> wMaxInt8X64 1# 88#
  1497# -> wMaxInt8X64 1# 89#
  1498# -> wMaxInt8X64 1# 90#
  1499# -> wMaxInt8X64 1# 91#
  1500# -> wMaxInt8X64 1# 92#
  1501# -> wMaxInt8X64 1# 93#
  1502# -> wMaxInt8X64 1# 94#
  1503# -> wMaxInt8X64 1# 95#
  1504# -> wMaxInt8X64 1# 96#
  1505# -> wMaxInt8X64 1# 97#
  1506# -> wMaxInt8X64 1# 98#
  1507# -> wMaxInt8X64 1# 99#
  1508# -> wMaxInt8X64 1# 100#
  1509# -> wMaxInt8X64 1# 101#
  1510# -> wMaxInt8X64 1# 102#
  1511# -> wMaxInt8X64 1# 103#
  1512# -> wMaxInt8X64 1# 104#
  1513# -> wMaxInt8X64 1# 105#
  1514# -> wMaxInt8X64 1# 106#
  1515# -> wMaxInt8X64 1# 107#
  1516# -> wMaxInt8X64 1# 108#
  1517# -> wMaxInt8X64 1# 109#
  1518# -> wMaxInt8X64 1# 110#
  1519# -> wMaxInt8X64 1# 111#
  1520# -> wMaxInt8X64 1# 112#
  1521# -> wMaxInt8X64 1# 113#
  1522# -> wMaxInt8X64 1# 114#
  1523# -> wMaxInt8X64 1# 115#
  1524# -> wMaxInt8X64 1# 116#
  1525# -> wMaxInt8X64 1# 117#
  1526# -> wMaxInt8X64 1# 118#
  1527# -> wMaxInt8X64 1# 119#
  1528# -> wMaxInt8X64 1# 120#
  1529# -> wMaxInt8X64 1# 121#
  1530# -> wMaxInt8X64 1# 122#
  1531# -> wMaxInt8X64 1# 123#
  1532# -> wMaxInt8X64 1# 124#
  1533# -> wMaxInt8X64 1# 125#
  1534# -> wMaxInt8X64 1# 126#
  1535# -> wMaxInt8X64 1# 127#
  1536# -> wMaxInt8X64 2# 0#
  1537# -> wMaxInt8X64 2# 1#
  1538# -> wMaxInt8X64 2# 2#
  1539# -> wMaxInt8X64 2# 3#
  1540# -> wMaxInt8X64 2# 4#
  1541# -> wMaxInt8X64 2# 5#
  1542# -> wMaxInt8X64 2# 6#
  1543# -> wMaxInt8X64 2# 7#
  1544# -> wMaxInt8X64 2# 8#
  1545# -> wMaxInt8X64 2# 9#
  1546# -> wMaxInt8X64 2# 10#
  1547# -> wMaxInt8X64 2# 11#
  1548# -> wMaxInt8X64 2# 12#
  1549# -> wMaxInt8X64 2# 13#
  1550# -> wMaxInt8X64 2# 14#
  1551# -> wMaxInt8X64 2# 15#
  1552# -> wMaxInt8X64 2# 16#
  1553# -> wMaxInt8X64 2# 17#
  1554# -> wMaxInt8X64 2# 18#
  1555# -> wMaxInt8X64 2# 19#
  1556# -> wMaxInt8X64 2# 20#
  1557# -> wMaxInt8X64 2# 21#
  1558# -> wMaxInt8X64 2# 22#
  1559# -> wMaxInt8X64 2# 23#
  1560# -> wMaxInt8X64 2# 24#
  1561# -> wMaxInt8X64 2# 25#
  1562# -> wMaxInt8X64 2# 26#
  1563# -> wMaxInt8X64 2# 27#
  1564# -> wMaxInt8X64 2# 28#
  1565# -> wMaxInt8X64 2# 29#
  1566# -> wMaxInt8X64 2# 30#
  1567# -> wMaxInt8X64 2# 31#
  1568# -> wMaxInt8X64 2# 32#
  1569# -> wMaxInt8X64 2# 33#
  1570# -> wMaxInt8X64 2# 34#
  1571# -> wMaxInt8X64 2# 35#
  1572# -> wMaxInt8X64 2# 36#
  1573# -> wMaxInt8X64 2# 37#
  1574# -> wMaxInt8X64 2# 38#
  1575# -> wMaxInt8X64 2# 39#
  1576# -> wMaxInt8X64 2# 40#
  1577# -> wMaxInt8X64 2# 41#
  1578# -> wMaxInt8X64 2# 42#
  1579# -> wMaxInt8X64 2# 43#
  1580# -> wMaxInt8X64 2# 44#
  1581# -> wMaxInt8X64 2# 45#
  1582# -> wMaxInt8X64 2# 46#
  1583# -> wMaxInt8X64 2# 47#
  1584# -> wMaxInt8X64 2# 48#
  1585# -> wMaxInt8X64 2# 49#
  1586# -> wMaxInt8X64 2# 50#
  1587# -> wMaxInt8X64 2# 51#
  1588# -> wMaxInt8X64 2# 52#
  1589# -> wMaxInt8X64 2# 53#
  1590# -> wMaxInt8X64 2# 54#
  1591# -> wMaxInt8X64 2# 55#
  1592# -> wMaxInt8X64 2# 56#
  1593# -> wMaxInt8X64 2# 57#
  1594# -> wMaxInt8X64 2# 58#
  1595# -> wMaxInt8X64 2# 59#
  1596# -> wMaxInt8X64 2# 60#
  1597# -> wMaxInt8X64 2# 61#
  1598# -> wMaxInt8X64 2# 62#
  1599# -> wMaxInt8X64 2# 63#
  1600# -> wMaxInt8X64 2# 64#
  1601# -> wMaxInt8X64 2# 65#
  1602# -> wMaxInt8X64 2# 66#
  1603# -> wMaxInt8X64 2# 67#
  1604# -> wMaxInt8X64 2# 68#
  1605# -> wMaxInt8X64 2# 69#
  1606# -> wMaxInt8X64 2# 70#
  1607# -> wMaxInt8X64 2# 71#
  1608# -> wMaxInt8X64 2# 72#
  1609# -> wMaxInt8X64 2# 73#
  1610# -> wMaxInt8X64 2# 74#
  1611# -> wMaxInt8X64 2# 75#
  1612# -> wMaxInt8X64 2# 76#
  1613# -> wMaxInt8X64 2# 77#
  1614# -> wMaxInt8X64 2# 78#
  1615# -> wMaxInt8X64 2# 79#
  1616# -> wMaxInt8X64 2# 80#
  1617# -> wMaxInt8X64 2# 81#
  1618# -> wMaxInt8X64 2# 82#
  1619# -> wMaxInt8X64 2# 83#
  1620# -> wMaxInt8X64 2# 84#
  1621# -> wMaxInt8X64 2# 85#
  1622# -> wMaxInt8X64 2# 86#
  1623# -> wMaxInt8X64 2# 87#
  1624# -> wMaxInt8X64 2# 88#
  1625# -> wMaxInt8X64 2# 89#
  1626# -> wMaxInt8X64 2# 90#
  1627# -> wMaxInt8X64 2# 91#
  1628# -> wMaxInt8X64 2# 92#
  1629# -> wMaxInt8X64 2# 93#
  1630# -> wMaxInt8X64 2# 94#
  1631# -> wMaxInt8X64 2# 95#
  1632# -> wMaxInt8X64 2# 96#
  1633# -> wMaxInt8X64 2# 97#
  1634# -> wMaxInt8X64 2# 98#
  1635# -> wMaxInt8X64 2# 99#
  1636# -> wMaxInt8X64 2# 100#
  1637# -> wMaxInt8X64 2# 101#
  1638# -> wMaxInt8X64 2# 102#
  1639# -> wMaxInt8X64 2# 103#
  1640# -> wMaxInt8X64 2# 104#
  1641# -> wMaxInt8X64 2# 105#
  1642# -> wMaxInt8X64 2# 106#
  1643# -> wMaxInt8X64 2# 107#
  1644# -> wMaxInt8X64 2# 108#
  1645# -> wMaxInt8X64 2# 109#
  1646# -> wMaxInt8X64 2# 110#
  1647# -> wMaxInt8X64 2# 111#
  1648# -> wMaxInt8X64 2# 112#
  1649# -> wMaxInt8X64 2# 113#
  1650# -> wMaxInt8X64 2# 114#
  1651# -> wMaxInt8X64 2# 115#
  1652# -> wMaxInt8X64 2# 116#
  1653# -> wMaxInt8X64 2# 117#
  1654# -> wMaxInt8X64 2# 118#
  1655# -> wMaxInt8X64 2# 119#
  1656# -> wMaxInt8X64 2# 120#
  1657# -> wMaxInt8X64 2# 121#
  1658# -> wMaxInt8X64 2# 122#
  1659# -> wMaxInt8X64 2# 123#
  1660# -> wMaxInt8X64 2# 124#
  1661# -> wMaxInt8X64 2# 125#
  1662# -> wMaxInt8X64 2# 126#
  1663# -> wMaxInt8X64 2# 127#
  1664# -> wMaxInt8X64 3# 0#
  1665# -> wMaxInt8X64 3# 1#
  1666# -> wMaxInt8X64 3# 2#
  1667# -> wMaxInt8X64 3# 3#
  1668# -> wMaxInt8X64 3# 4#
  1669# -> wMaxInt8X64 3# 5#
  1670# -> wMaxInt8X64 3# 6#
  1671# -> wMaxInt8X64 3# 7#
  1672# -> wMaxInt8X64 3# 8#
  1673# -> wMaxInt8X64 3# 9#
  1674# -> wMaxInt8X64 3# 10#
  1675# -> wMaxInt8X64 3# 11#
  1676# -> wMaxInt8X64 3# 12#
  1677# -> wMaxInt8X64 3# 13#
  1678# -> wMaxInt8X64 3# 14#
  1679# -> wMaxInt8X64 3# 15#
  1680# -> wMaxInt8X64 3# 16#
  1681# -> wMaxInt8X64 3# 17#
  1682# -> wMaxInt8X64 3# 18#
  1683# -> wMaxInt8X64 3# 19#
  1684# -> wMaxInt8X64 3# 20#
  1685# -> wMaxInt8X64 3# 21#
  1686# -> wMaxInt8X64 3# 22#
  1687# -> wMaxInt8X64 3# 23#
  1688# -> wMaxInt8X64 3# 24#
  1689# -> wMaxInt8X64 3# 25#
  1690# -> wMaxInt8X64 3# 26#
  1691# -> wMaxInt8X64 3# 27#
  1692# -> wMaxInt8X64 3# 28#
  1693# -> wMaxInt8X64 3# 29#
  1694# -> wMaxInt8X64 3# 30#
  1695# -> wMaxInt8X64 3# 31#
  1696# -> wMaxInt8X64 3# 32#
  1697# -> wMaxInt8X64 3# 33#
  1698# -> wMaxInt8X64 3# 34#
  1699# -> wMaxInt8X64 3# 35#
  1700# -> wMaxInt8X64 3# 36#
  1701# -> wMaxInt8X64 3# 37#
  1702# -> wMaxInt8X64 3# 38#
  1703# -> wMaxInt8X64 3# 39#
  1704# -> wMaxInt8X64 3# 40#
  1705# -> wMaxInt8X64 3# 41#
  1706# -> wMaxInt8X64 3# 42#
  1707# -> wMaxInt8X64 3# 43#
  1708# -> wMaxInt8X64 3# 44#
  1709# -> wMaxInt8X64 3# 45#
  1710# -> wMaxInt8X64 3# 46#
  1711# -> wMaxInt8X64 3# 47#
  1712# -> wMaxInt8X64 3# 48#
  1713# -> wMaxInt8X64 3# 49#
  1714# -> wMaxInt8X64 3# 50#
  1715# -> wMaxInt8X64 3# 51#
  1716# -> wMaxInt8X64 3# 52#
  1717# -> wMaxInt8X64 3# 53#
  1718# -> wMaxInt8X64 3# 54#
  1719# -> wMaxInt8X64 3# 55#
  1720# -> wMaxInt8X64 3# 56#
  1721# -> wMaxInt8X64 3# 57#
  1722# -> wMaxInt8X64 3# 58#
  1723# -> wMaxInt8X64 3# 59#
  1724# -> wMaxInt8X64 3# 60#
  1725# -> wMaxInt8X64 3# 61#
  1726# -> wMaxInt8X64 3# 62#
  1727# -> wMaxInt8X64 3# 63#
  1728# -> wMaxInt8X64 3# 64#
  1729# -> wMaxInt8X64 3# 65#
  1730# -> wMaxInt8X64 3# 66#
  1731# -> wMaxInt8X64 3# 67#
  1732# -> wMaxInt8X64 3# 68#
  1733# -> wMaxInt8X64 3# 69#
  1734# -> wMaxInt8X64 3# 70#
  1735# -> wMaxInt8X64 3# 71#
  1736# -> wMaxInt8X64 3# 72#
  1737# -> wMaxInt8X64 3# 73#
  1738# -> wMaxInt8X64 3# 74#
  1739# -> wMaxInt8X64 3# 75#
  1740# -> wMaxInt8X64 3# 76#
  1741# -> wMaxInt8X64 3# 77#
  1742# -> wMaxInt8X64 3# 78#
  1743# -> wMaxInt8X64 3# 79#
  1744# -> wMaxInt8X64 3# 80#
  1745# -> wMaxInt8X64 3# 81#
  1746# -> wMaxInt8X64 3# 82#
  1747# -> wMaxInt8X64 3# 83#
  1748# -> wMaxInt8X64 3# 84#
  1749# -> wMaxInt8X64 3# 85#
  1750# -> wMaxInt8X64 3# 86#
  1751# -> wMaxInt8X64 3# 87#
  1752# -> wMaxInt8X64 3# 88#
  1753# -> wMaxInt8X64 3# 89#
  1754# -> wMaxInt8X64 3# 90#
  1755# -> wMaxInt8X64 3# 91#
  1756# -> wMaxInt8X64 3# 92#
  1757# -> wMaxInt8X64 3# 93#
  1758# -> wMaxInt8X64 3# 94#
  1759# -> wMaxInt8X64 3# 95#
  1760# -> wMaxInt8X64 3# 96#
  1761# -> wMaxInt8X64 3# 97#
  1762# -> wMaxInt8X64 3# 98#
  1763# -> wMaxInt8X64 3# 99#
  1764# -> wMaxInt8X64 3# 100#
  1765# -> wMaxInt8X64 3# 101#
  1766# -> wMaxInt8X64 3# 102#
  1767# -> wMaxInt8X64 3# 103#
  1768# -> wMaxInt8X64 3# 104#
  1769# -> wMaxInt8X64 3# 105#
  1770# -> wMaxInt8X64 3# 106#
  1771# -> wMaxInt8X64 3# 107#
  1772# -> wMaxInt8X64 3# 108#
  1773# -> wMaxInt8X64 3# 109#
  1774# -> wMaxInt8X64 3# 110#
  1775# -> wMaxInt8X64 3# 111#
  1776# -> wMaxInt8X64 3# 112#
  1777# -> wMaxInt8X64 3# 113#
  1778# -> wMaxInt8X64 3# 114#
  1779# -> wMaxInt8X64 3# 115#
  1780# -> wMaxInt8X64 3# 116#
  1781# -> wMaxInt8X64 3# 117#
  1782# -> wMaxInt8X64 3# 118#
  1783# -> wMaxInt8X64 3# 119#
  1784# -> wMaxInt8X64 3# 120#
  1785# -> wMaxInt8X64 3# 121#
  1786# -> wMaxInt8X64 3# 122#
  1787# -> wMaxInt8X64 3# 123#
  1788# -> wMaxInt8X64 3# 124#
  1789# -> wMaxInt8X64 3# 125#
  1790# -> wMaxInt8X64 3# 126#
  1791# -> wMaxInt8X64 3# 127#
  1792# -> wMinInt16X8 0# 0#
  1793# -> wMinInt16X8 0# 1#
  1794# -> wMinInt16X8 0# 2#
  1795# -> wMinInt16X8 0# 3#
  1796# -> wMinInt16X8 0# 4#
  1797# -> wMinInt16X8 0# 5#
  1798# -> wMinInt16X8 0# 6#
  1799# -> wMinInt16X8 0# 7#
  1800# -> wMinInt16X8 0# 8#
  1801# -> wMinInt16X8 0# 9#
  1802# -> wMinInt16X8 0# 10#
  1803# -> wMinInt16X8 0# 11#
  1804# -> wMinInt16X8 0# 12#
  1805# -> wMinInt16X8 0# 13#
  1806# -> wMinInt16X8 0# 14#
  1807# -> wMinInt16X8 0# 15#
  1808# -> wMinInt16X8 1# 0#
  1809# -> wMinInt16X8 1# 1#
  1810# -> wMinInt16X8 1# 2#
  1811# -> wMinInt16X8 1# 3#
  1812# -> wMinInt16X8 1# 4#
  1813# -> wMinInt16X8 1# 5#
  1814# -> wMinInt16X8 1# 6#
  1815# -> wMinInt16X8 1# 7#
  1816# -> wMinInt16X8 1# 8#
  1817# -> wMinInt16X8 1# 9#
  1818# -> wMinInt16X8 1# 10#
  1819# -> wMinInt16X8 1# 11#
  1820# -> wMinInt16X8 1# 12#
  1821# -> wMinInt16X8 1# 13#
  1822# -> wMinInt16X8 1# 14#
  1823# -> wMinInt16X8 1# 15#
  1824# -> wMinInt16X8 2# 0#
  1825# -> wMinInt16X8 2# 1#
  1826# -> wMinInt16X8 2# 2#
  1827# -> wMinInt16X8 2# 3#
  1828# -> wMinInt16X8 2# 4#
  1829# -> wMinInt16X8 2# 5#
  1830# -> wMinInt16X8 2# 6#
  1831# -> wMinInt16X8 2# 7#
  1832# -> wMinInt16X8 2# 8#
  1833# -> wMinInt16X8 2# 9#
  1834# -> wMinInt16X8 2# 10#
  1835# -> wMinInt16X8 2# 11#
  1836# -> wMinInt16X8 2# 12#
  1837# -> wMinInt16X8 2# 13#
  1838# -> wMinInt16X8 2# 14#
  1839# -> wMinInt16X8 2# 15#
  1840# -> wMinInt16X8 3# 0#
  1841# -> wMinInt16X8 3# 1#
  1842# -> wMinInt16X8 3# 2#
  1843# -> wMinInt16X8 3# 3#
  1844# -> wMinInt16X8 3# 4#
  1845# -> wMinInt16X8 3# 5#
  1846# -> wMinInt16X8 3# 6#
  1847# -> wMinInt16X8 3# 7#
  1848# -> wMinInt16X8 3# 8#
  1849# -> wMinInt16X8 3# 9#
  1850# -> wMinInt16X8 3# 10#
  1851# -> wMinInt16X8 3# 11#
  1852# -> wMinInt16X8 3# 12#
  1853# -> wMinInt16X8 3# 13#
  1854# -> wMinInt16X8 3# 14#
  1855# -> wMinInt16X8 3# 15#
  1856# -> wMaxInt16X8 0# 0#
  1857# -> wMaxInt16X8 0# 1#
  1858# -> wMaxInt16X8 0# 2#
  1859# -> wMaxInt16X8 0# 3#
  1860# -> wMaxInt16X8 0# 4#
  1861# -> wMaxInt16X8 0# 5#
  1862# -> wMaxInt16X8 0# 6#
  1863# -> wMaxInt16X8 0# 7#
  1864# -> wMaxInt16X8 0# 8#
  1865# -> wMaxInt16X8 0# 9#
  1866# -> wMaxInt16X8 0# 10#
  1867# -> wMaxInt16X8 0# 11#
  1868# -> wMaxInt16X8 0# 12#
  1869# -> wMaxInt16X8 0# 13#
  1870# -> wMaxInt16X8 0# 14#
  1871# -> wMaxInt16X8 0# 15#
  1872# -> wMaxInt16X8 1# 0#
  1873# -> wMaxInt16X8 1# 1#
  1874# -> wMaxInt16X8 1# 2#
  1875# -> wMaxInt16X8 1# 3#
  1876# -> wMaxInt16X8 1# 4#
  1877# -> wMaxInt16X8 1# 5#
  1878# -> wMaxInt16X8 1# 6#
  1879# -> wMaxInt16X8 1# 7#
  1880# -> wMaxInt16X8 1# 8#
  1881# -> wMaxInt16X8 1# 9#
  1882# -> wMaxInt16X8 1# 10#
  1883# -> wMaxInt16X8 1# 11#
  1884# -> wMaxInt16X8 1# 12#
  1885# -> wMaxInt16X8 1# 13#
  1886# -> wMaxInt16X8 1# 14#
  1887# -> wMaxInt16X8 1# 15#
  1888# -> wMaxInt16X8 2# 0#
  1889# -> wMaxInt16X8 2# 1#
  1890# -> wMaxInt16X8 2# 2#
  1891# -> wMaxInt16X8 2# 3#
  1892# -> wMaxInt16X8 2# 4#
  1893# -> wMaxInt16X8 2# 5#
  1894# -> wMaxInt16X8 2# 6#
  1895# -> wMaxInt16X8 2# 7#
  1896# -> wMaxInt16X8 2# 8#
  1897# -> wMaxInt16X8 2# 9#
  1898# -> wMaxInt16X8 2# 10#
  1899# -> wMaxInt16X8 2# 11#
  1900# -> wMaxInt16X8 2# 12#
  1901# -> wMaxInt16X8 2# 13#
  1902# -> wMaxInt16X8 2# 14#
  1903# -> wMaxInt16X8 2# 15#
  1904# -> wMaxInt16X8 3# 0#
  1905# -> wMaxInt16X8 3# 1#
  1906# -> wMaxInt16X8 3# 2#
  1907# -> wMaxInt16X8 3# 3#
  1908# -> wMaxInt16X8 3# 4#
  1909# -> wMaxInt16X8 3# 5#
  1910# -> wMaxInt16X8 3# 6#
  1911# -> wMaxInt16X8 3# 7#
  1912# -> wMaxInt16X8 3# 8#
  1913# -> wMaxInt16X8 3# 9#
  1914# -> wMaxInt16X8 3# 10#
  1915# -> wMaxInt16X8 3# 11#
  1916# -> wMaxInt16X8 3# 12#
  1917# -> wMaxInt16X8 3# 13#
  1918# -> wMaxInt16X8 3# 14#
  1919# -> wMaxInt16X8 3# 15#
  1920# -> wMinInt16X16 0# 0#
  1921# -> wMinInt16X16 0# 1#
  1922# -> wMinInt16X16 0# 2#
  1923# -> wMinInt16X16 0# 3#
  1924# -> wMinInt16X16 0# 4#
  1925# -> wMinInt16X16 0# 5#
  1926# -> wMinInt16X16 0# 6#
  1927# -> wMinInt16X16 0# 7#
  1928# -> wMinInt16X16 0# 8#
  1929# -> wMinInt16X16 0# 9#
  1930# -> wMinInt16X16 0# 10#
  1931# -> wMinInt16X16 0# 11#
  1932# -> wMinInt16X16 0# 12#
  1933# -> wMinInt16X16 0# 13#
  1934# -> wMinInt16X16 0# 14#
  1935# -> wMinInt16X16 0# 15#
  1936# -> wMinInt16X16 0# 16#
  1937# -> wMinInt16X16 0# 17#
  1938# -> wMinInt16X16 0# 18#
  1939# -> wMinInt16X16 0# 19#
  1940# -> wMinInt16X16 0# 20#
  1941# -> wMinInt16X16 0# 21#
  1942# -> wMinInt16X16 0# 22#
  1943# -> wMinInt16X16 0# 23#
  1944# -> wMinInt16X16 0# 24#
  1945# -> wMinInt16X16 0# 25#
  1946# -> wMinInt16X16 0# 26#
  1947# -> wMinInt16X16 0# 27#
  1948# -> wMinInt16X16 0# 28#
  1949# -> wMinInt16X16 0# 29#
  1950# -> wMinInt16X16 0# 30#
  1951# -> wMinInt16X16 0# 31#
  1952# -> wMinInt16X16 1# 0#
  1953# -> wMinInt16X16 1# 1#
  1954# -> wMinInt16X16 1# 2#
  1955# -> wMinInt16X16 1# 3#
  1956# -> wMinInt16X16 1# 4#
  1957# -> wMinInt16X16 1# 5#
  1958# -> wMinInt16X16 1# 6#
  1959# -> wMinInt16X16 1# 7#
  1960# -> wMinInt16X16 1# 8#
  1961# -> wMinInt16X16 1# 9#
  1962# -> wMinInt16X16 1# 10#
  1963# -> wMinInt16X16 1# 11#
  1964# -> wMinInt16X16 1# 12#
  1965# -> wMinInt16X16 1# 13#
  1966# -> wMinInt16X16 1# 14#
  1967# -> wMinInt16X16 1# 15#
  1968# -> wMinInt16X16 1# 16#
  1969# -> wMinInt16X16 1# 17#
  1970# -> wMinInt16X16 1# 18#
  1971# -> wMinInt16X16 1# 19#
  1972# -> wMinInt16X16 1# 20#
  1973# -> wMinInt16X16 1# 21#
  1974# -> wMinInt16X16 1# 22#
  1975# -> wMinInt16X16 1# 23#
  1976# -> wMinInt16X16 1# 24#
  1977# -> wMinInt16X16 1# 25#
  1978# -> wMinInt16X16 1# 26#
  1979# -> wMinInt16X16 1# 27#
  1980# -> wMinInt16X16 1# 28#
  1981# -> wMinInt16X16 1# 29#
  1982# -> wMinInt16X16 1# 30#
  1983# -> wMinInt16X16 1# 31#
  1984# -> wMinInt16X16 2# 0#
  1985# -> wMinInt16X16 2# 1#
  1986# -> wMinInt16X16 2# 2#
  1987# -> wMinInt16X16 2# 3#
  1988# -> wMinInt16X16 2# 4#
  1989# -> wMinInt16X16 2# 5#
  1990# -> wMinInt16X16 2# 6#
  1991# -> wMinInt16X16 2# 7#
  1992# -> wMinInt16X16 2# 8#
  1993# -> wMinInt16X16 2# 9#
  1994# -> wMinInt16X16 2# 10#
  1995# -> wMinInt16X16 2# 11#
  1996# -> wMinInt16X16 2# 12#
  1997# -> wMinInt16X16 2# 13#
  1998# -> wMinInt16X16 2# 14#
  1999# -> wMinInt16X16 2# 15#
  2000# -> wMinInt16X16 2# 16#
  2001# -> wMinInt16X16 2# 17#
  2002# -> wMinInt16X16 2# 18#
  2003# -> wMinInt16X16 2# 19#
  2004# -> wMinInt16X16 2# 20#
  2005# -> wMinInt16X16 2# 21#
  2006# -> wMinInt16X16 2# 22#
  2007# -> wMinInt16X16 2# 23#
  2008# -> wMinInt16X16 2# 24#
  2009# -> wMinInt16X16 2# 25#
  2010# -> wMinInt16X16 2# 26#
  2011# -> wMinInt16X16 2# 27#
  2012# -> wMinInt16X16 2# 28#
  2013# -> wMinInt16X16 2# 29#
  2014# -> wMinInt16X16 2# 30#
  2015# -> wMinInt16X16 2# 31#
  2016# -> wMinInt16X16 3# 0#
  2017# -> wMinInt16X16 3# 1#
  2018# -> wMinInt16X16 3# 2#
  2019# -> wMinInt16X16 3# 3#
  2020# -> wMinInt16X16 3# 4#
  2021# -> wMinInt16X16 3# 5#
  2022# -> wMinInt16X16 3# 6#
  2023# -> wMinInt16X16 3# 7#
  2024# -> wMinInt16X16 3# 8#
  2025# -> wMinInt16X16 3# 9#
  2026# -> wMinInt16X16 3# 10#
  2027# -> wMinInt16X16 3# 11#
  2028# -> wMinInt16X16 3# 12#
  2029# -> wMinInt16X16 3# 13#
  2030# -> wMinInt16X16 3# 14#
  2031# -> wMinInt16X16 3# 15#
  2032# -> wMinInt16X16 3# 16#
  2033# -> wMinInt16X16 3# 17#
  2034# -> wMinInt16X16 3# 18#
  2035# -> wMinInt16X16 3# 19#
  2036# -> wMinInt16X16 3# 20#
  2037# -> wMinInt16X16 3# 21#
  2038# -> wMinInt16X16 3# 22#
  2039# -> wMinInt16X16 3# 23#
  2040# -> wMinInt16X16 3# 24#
  2041# -> wMinInt16X16 3# 25#
  2042# -> wMinInt16X16 3# 26#
  2043# -> wMinInt16X16 3# 27#
  2044# -> wMinInt16X16 3# 28#
  2045# -> wMinInt16X16 3# 29#
  2046# -> wMinInt16X16 3# 30#
  2047# -> wMinInt16X16 3# 31#
  2048# -> wMaxInt16X16 0# 0#
  2049# -> wMaxInt16X16 0# 1#
  2050# -> wMaxInt16X16 0# 2#
  2051# -> wMaxInt16X16 0# 3#
  2052# -> wMaxInt16X16 0# 4#
  2053# -> wMaxInt16X16 0# 5#
  2054# -> wMaxInt16X16 0# 6#
  2055# -> wMaxInt16X16 0# 7#
  2056# -> wMaxInt16X16 0# 8#
  2057# -> wMaxInt16X16 0# 9#
  2058# -> wMaxInt16X16 0# 10#
  2059# -> wMaxInt16X16 0# 11#
  2060# -> wMaxInt16X16 0# 12#
  2061# -> wMaxInt16X16 0# 13#
  2062# -> wMaxInt16X16 0# 14#
  2063# -> wMaxInt16X16 0# 15#
  2064# -> wMaxInt16X16 0# 16#
  2065# -> wMaxInt16X16 0# 17#
  2066# -> wMaxInt16X16 0# 18#
  2067# -> wMaxInt16X16 0# 19#
  2068# -> wMaxInt16X16 0# 20#
  2069# -> wMaxInt16X16 0# 21#
  2070# -> wMaxInt16X16 0# 22#
  2071# -> wMaxInt16X16 0# 23#
  2072# -> wMaxInt16X16 0# 24#
  2073# -> wMaxInt16X16 0# 25#
  2074# -> wMaxInt16X16 0# 26#
  2075# -> wMaxInt16X16 0# 27#
  2076# -> wMaxInt16X16 0# 28#
  2077# -> wMaxInt16X16 0# 29#
  2078# -> wMaxInt16X16 0# 30#
  2079# -> wMaxInt16X16 0# 31#
  2080# -> wMaxInt16X16 1# 0#
  2081# -> wMaxInt16X16 1# 1#
  2082# -> wMaxInt16X16 1# 2#
  2083# -> wMaxInt16X16 1# 3#
  2084# -> wMaxInt16X16 1# 4#
  2085# -> wMaxInt16X16 1# 5#
  2086# -> wMaxInt16X16 1# 6#
  2087# -> wMaxInt16X16 1# 7#
  2088# -> wMaxInt16X16 1# 8#
  2089# -> wMaxInt16X16 1# 9#
  2090# -> wMaxInt16X16 1# 10#
  2091# -> wMaxInt16X16 1# 11#
  2092# -> wMaxInt16X16 1# 12#
  2093# -> wMaxInt16X16 1# 13#
  2094# -> wMaxInt16X16 1# 14#
  2095# -> wMaxInt16X16 1# 15#
  2096# -> wMaxInt16X16 1# 16#
  2097# -> wMaxInt16X16 1# 17#
  2098# -> wMaxInt16X16 1# 18#
  2099# -> wMaxInt16X16 1# 19#
  2100# -> wMaxInt16X16 1# 20#
  2101# -> wMaxInt16X16 1# 21#
  2102# -> wMaxInt16X16 1# 22#
  2103# -> wMaxInt16X16 1# 23#
  2104# -> wMaxInt16X16 1# 24#
  2105# -> wMaxInt16X16 1# 25#
  2106# -> wMaxInt16X16 1# 26#
  2107# -> wMaxInt16X16 1# 27#
  2108# -> wMaxInt16X16 1# 28#
  2109# -> wMaxInt16X16 1# 29#
  2110# -> wMaxInt16X16 1# 30#
  2111# -> wMaxInt16X16 1# 31#
  2112# -> wMaxInt16X16 2# 0#
  2113# -> wMaxInt16X16 2# 1#
  2114# -> wMaxInt16X16 2# 2#
  2115# -> wMaxInt16X16 2# 3#
  2116# -> wMaxInt16X16 2# 4#
  2117# -> wMaxInt16X16 2# 5#
  2118# -> wMaxInt16X16 2# 6#
  2119# -> wMaxInt16X16 2# 7#
  2120# -> wMaxInt16X16 2# 8#
  2121# -> wMaxInt16X16 2# 9#
  2122# -> wMaxInt16X16 2# 10#
  2123# -> wMaxInt16X16 2# 11#
  2124# -> wMaxInt16X16 2# 12#
  2125# -> wMaxInt16X16 2# 13#
  2126# -> wMaxInt16X16 2# 14#
  2127# -> wMaxInt16X16 2# 15#
  2128# -> wMaxInt16X16 2# 16#
  2129# -> wMaxInt16X16 2# 17#
  2130# -> wMaxInt16X16 2# 18#
  2131# -> wMaxInt16X16 2# 19#
  2132# -> wMaxInt16X16 2# 20#
  2133# -> wMaxInt16X16 2# 21#
  2134# -> wMaxInt16X16 2# 22#
  2135# -> wMaxInt16X16 2# 23#
  2136# -> wMaxInt16X16 2# 24#
  2137# -> wMaxInt16X16 2# 25#
  2138# -> wMaxInt16X16 2# 26#
  2139# -> wMaxInt16X16 2# 27#
  2140# -> wMaxInt16X16 2# 28#
  2141# -> wMaxInt16X16 2# 29#
  2142# -> wMaxInt16X16 2# 30#
  2143# -> wMaxInt16X16 2# 31#
  2144# -> wMaxInt16X16 3# 0#
  2145# -> wMaxInt16X16 3# 1#
  2146# -> wMaxInt16X16 3# 2#
  2147# -> wMaxInt16X16 3# 3#
  2148# -> wMaxInt16X16 3# 4#
  2149# -> wMaxInt16X16 3# 5#
  2150# -> wMaxInt16X16 3# 6#
  2151# -> wMaxInt16X16 3# 7#
  2152# -> wMaxInt16X16 3# 8#
  2153# -> wMaxInt16X16 3# 9#
  2154# -> wMaxInt16X16 3# 10#
  2155# -> wMaxInt16X16 3# 11#
  2156# -> wMaxInt16X16 3# 12#
  2157# -> wMaxInt16X16 3# 13#
  2158# -> wMaxInt16X16 3# 14#
  2159# -> wMaxInt16X16 3# 15#
  2160# -> wMaxInt16X16 3# 16#
  2161# -> wMaxInt16X16 3# 17#
  2162# -> wMaxInt16X16 3# 18#
  2163# -> wMaxInt16X16 3# 19#
  2164# -> wMaxInt16X16 3# 20#
  2165# -> wMaxInt16X16 3# 21#
  2166# -> wMaxInt16X16 3# 22#
  2167# -> wMaxInt16X16 3# 23#
  2168# -> wMaxInt16X16 3# 24#
  2169# -> wMaxInt16X16 3# 25#
  2170# -> wMaxInt16X16 3# 26#
  2171# -> wMaxInt16X16 3# 27#
  2172# -> wMaxInt16X16 3# 28#
  2173# -> wMaxInt16X16 3# 29#
  2174# -> wMaxInt16X16 3# 30#
  2175# -> wMaxInt16X16 3# 31#
  2176# -> wMinInt16X32 0# 0#
  2177# -> wMinInt16X32 0# 1#
  2178# -> wMinInt16X32 0# 2#
  2179# -> wMinInt16X32 0# 3#
  2180# -> wMinInt16X32 0# 4#
  2181# -> wMinInt16X32 0# 5#
  2182# -> wMinInt16X32 0# 6#
  2183# -> wMinInt16X32 0# 7#
  2184# -> wMinInt16X32 0# 8#
  2185# -> wMinInt16X32 0# 9#
  2186# -> wMinInt16X32 0# 10#
  2187# -> wMinInt16X32 0# 11#
  2188# -> wMinInt16X32 0# 12#
  2189# -> wMinInt16X32 0# 13#
  2190# -> wMinInt16X32 0# 14#
  2191# -> wMinInt16X32 0# 15#
  2192# -> wMinInt16X32 0# 16#
  2193# -> wMinInt16X32 0# 17#
  2194# -> wMinInt16X32 0# 18#
  2195# -> wMinInt16X32 0# 19#
  2196# -> wMinInt16X32 0# 20#
  2197# -> wMinInt16X32 0# 21#
  2198# -> wMinInt16X32 0# 22#
  2199# -> wMinInt16X32 0# 23#
  2200# -> wMinInt16X32 0# 24#
  2201# -> wMinInt16X32 0# 25#
  2202# -> wMinInt16X32 0# 26#
  2203# -> wMinInt16X32 0# 27#
  2204# -> wMinInt16X32 0# 28#
  2205# -> wMinInt16X32 0# 29#
  2206# -> wMinInt16X32 0# 30#
  2207# -> wMinInt16X32 0# 31#
  2208# -> wMinInt16X32 0# 32#
  2209# -> wMinInt16X32 0# 33#
  2210# -> wMinInt16X32 0# 34#
  2211# -> wMinInt16X32 0# 35#
  2212# -> wMinInt16X32 0# 36#
  2213# -> wMinInt16X32 0# 37#
  2214# -> wMinInt16X32 0# 38#
  2215# -> wMinInt16X32 0# 39#
  2216# -> wMinInt16X32 0# 40#
  2217# -> wMinInt16X32 0# 41#
  2218# -> wMinInt16X32 0# 42#
  2219# -> wMinInt16X32 0# 43#
  2220# -> wMinInt16X32 0# 44#
  2221# -> wMinInt16X32 0# 45#
  2222# -> wMinInt16X32 0# 46#
  2223# -> wMinInt16X32 0# 47#
  2224# -> wMinInt16X32 0# 48#
  2225# -> wMinInt16X32 0# 49#
  2226# -> wMinInt16X32 0# 50#
  2227# -> wMinInt16X32 0# 51#
  2228# -> wMinInt16X32 0# 52#
  2229# -> wMinInt16X32 0# 53#
  2230# -> wMinInt16X32 0# 54#
  2231# -> wMinInt16X32 0# 55#
  2232# -> wMinInt16X32 0# 56#
  2233# -> wMinInt16X32 0# 57#
  2234# -> wMinInt16X32 0# 58#
  2235# -> wMinInt16X32 0# 59#
  2236# -> wMinInt16X32 0# 60#
  2237# -> wMinInt16X32 0# 61#
  2238# -> wMinInt16X32 0# 62#
  2239# -> wMinInt16X32 0# 63#
  2240# -> wMinInt16X32 1# 0#
  2241# -> wMinInt16X32 1# 1#
  2242# -> wMinInt16X32 1# 2#
  2243# -> wMinInt16X32 1# 3#
  2244# -> wMinInt16X32 1# 4#
  2245# -> wMinInt16X32 1# 5#
  2246# -> wMinInt16X32 1# 6#
  2247# -> wMinInt16X32 1# 7#
  2248# -> wMinInt16X32 1# 8#
  2249# -> wMinInt16X32 1# 9#
  2250# -> wMinInt16X32 1# 10#
  2251# -> wMinInt16X32 1# 11#
  2252# -> wMinInt16X32 1# 12#
  2253# -> wMinInt16X32 1# 13#
  2254# -> wMinInt16X32 1# 14#
  2255# -> wMinInt16X32 1# 15#
  2256# -> wMinInt16X32 1# 16#
  2257# -> wMinInt16X32 1# 17#
  2258# -> wMinInt16X32 1# 18#
  2259# -> wMinInt16X32 1# 19#
  2260# -> wMinInt16X32 1# 20#
  2261# -> wMinInt16X32 1# 21#
  2262# -> wMinInt16X32 1# 22#
  2263# -> wMinInt16X32 1# 23#
  2264# -> wMinInt16X32 1# 24#
  2265# -> wMinInt16X32 1# 25#
  2266# -> wMinInt16X32 1# 26#
  2267# -> wMinInt16X32 1# 27#
  2268# -> wMinInt16X32 1# 28#
  2269# -> wMinInt16X32 1# 29#
  2270# -> wMinInt16X32 1# 30#
  2271# -> wMinInt16X32 1# 31#
  2272# -> wMinInt16X32 1# 32#
  2273# -> wMinInt16X32 1# 33#
  2274# -> wMinInt16X32 1# 34#
  2275# -> wMinInt16X32 1# 35#
  2276# -> wMinInt16X32 1# 36#
  2277# -> wMinInt16X32 1# 37#
  2278# -> wMinInt16X32 1# 38#
  2279# -> wMinInt16X32 1# 39#
  2280# -> wMinInt16X32 1# 40#
  2281# -> wMinInt16X32 1# 41#
  2282# -> wMinInt16X32 1# 42#
  2283# -> wMinInt16X32 1# 43#
  2284# -> wMinInt16X32 1# 44#
  2285# -> wMinInt16X32 1# 45#
  2286# -> wMinInt16X32 1# 46#
  2287# -> wMinInt16X32 1# 47#
  2288# -> wMinInt16X32 1# 48#
  2289# -> wMinInt16X32 1# 49#
  2290# -> wMinInt16X32 1# 50#
  2291# -> wMinInt16X32 1# 51#
  2292# -> wMinInt16X32 1# 52#
  2293# -> wMinInt16X32 1# 53#
  2294# -> wMinInt16X32 1# 54#
  2295# -> wMinInt16X32 1# 55#
  2296# -> wMinInt16X32 1# 56#
  2297# -> wMinInt16X32 1# 57#
  2298# -> wMinInt16X32 1# 58#
  2299# -> wMinInt16X32 1# 59#
  2300# -> wMinInt16X32 1# 60#
  2301# -> wMinInt16X32 1# 61#
  2302# -> wMinInt16X32 1# 62#
  2303# -> wMinInt16X32 1# 63#
  2304# -> wMinInt16X32 2# 0#
  2305# -> wMinInt16X32 2# 1#
  2306# -> wMinInt16X32 2# 2#
  2307# -> wMinInt16X32 2# 3#
  2308# -> wMinInt16X32 2# 4#
  2309# -> wMinInt16X32 2# 5#
  2310# -> wMinInt16X32 2# 6#
  2311# -> wMinInt16X32 2# 7#
  2312# -> wMinInt16X32 2# 8#
  2313# -> wMinInt16X32 2# 9#
  2314# -> wMinInt16X32 2# 10#
  2315# -> wMinInt16X32 2# 11#
  2316# -> wMinInt16X32 2# 12#
  2317# -> wMinInt16X32 2# 13#
  2318# -> wMinInt16X32 2# 14#
  2319# -> wMinInt16X32 2# 15#
  2320# -> wMinInt16X32 2# 16#
  2321# -> wMinInt16X32 2# 17#
  2322# -> wMinInt16X32 2# 18#
  2323# -> wMinInt16X32 2# 19#
  2324# -> wMinInt16X32 2# 20#
  2325# -> wMinInt16X32 2# 21#
  2326# -> wMinInt16X32 2# 22#
  2327# -> wMinInt16X32 2# 23#
  2328# -> wMinInt16X32 2# 24#
  2329# -> wMinInt16X32 2# 25#
  2330# -> wMinInt16X32 2# 26#
  2331# -> wMinInt16X32 2# 27#
  2332# -> wMinInt16X32 2# 28#
  2333# -> wMinInt16X32 2# 29#
  2334# -> wMinInt16X32 2# 30#
  2335# -> wMinInt16X32 2# 31#
  2336# -> wMinInt16X32 2# 32#
  2337# -> wMinInt16X32 2# 33#
  2338# -> wMinInt16X32 2# 34#
  2339# -> wMinInt16X32 2# 35#
  2340# -> wMinInt16X32 2# 36#
  2341# -> wMinInt16X32 2# 37#
  2342# -> wMinInt16X32 2# 38#
  2343# -> wMinInt16X32 2# 39#
  2344# -> wMinInt16X32 2# 40#
  2345# -> wMinInt16X32 2# 41#
  2346# -> wMinInt16X32 2# 42#
  2347# -> wMinInt16X32 2# 43#
  2348# -> wMinInt16X32 2# 44#
  2349# -> wMinInt16X32 2# 45#
  2350# -> wMinInt16X32 2# 46#
  2351# -> wMinInt16X32 2# 47#
  2352# -> wMinInt16X32 2# 48#
  2353# -> wMinInt16X32 2# 49#
  2354# -> wMinInt16X32 2# 50#
  2355# -> wMinInt16X32 2# 51#
  2356# -> wMinInt16X32 2# 52#
  2357# -> wMinInt16X32 2# 53#
  2358# -> wMinInt16X32 2# 54#
  2359# -> wMinInt16X32 2# 55#
  2360# -> wMinInt16X32 2# 56#
  2361# -> wMinInt16X32 2# 57#
  2362# -> wMinInt16X32 2# 58#
  2363# -> wMinInt16X32 2# 59#
  2364# -> wMinInt16X32 2# 60#
  2365# -> wMinInt16X32 2# 61#
  2366# -> wMinInt16X32 2# 62#
  2367# -> wMinInt16X32 2# 63#
  2368# -> wMinInt16X32 3# 0#
  2369# -> wMinInt16X32 3# 1#
  2370# -> wMinInt16X32 3# 2#
  2371# -> wMinInt16X32 3# 3#
  2372# -> wMinInt16X32 3# 4#
  2373# -> wMinInt16X32 3# 5#
  2374# -> wMinInt16X32 3# 6#
  2375# -> wMinInt16X32 3# 7#
  2376# -> wMinInt16X32 3# 8#
  2377# -> wMinInt16X32 3# 9#
  2378# -> wMinInt16X32 3# 10#
  2379# -> wMinInt16X32 3# 11#
  2380# -> wMinInt16X32 3# 12#
  2381# -> wMinInt16X32 3# 13#
  2382# -> wMinInt16X32 3# 14#
  2383# -> wMinInt16X32 3# 15#
  2384# -> wMinInt16X32 3# 16#
  2385# -> wMinInt16X32 3# 17#
  2386# -> wMinInt16X32 3# 18#
  2387# -> wMinInt16X32 3# 19#
  2388# -> wMinInt16X32 3# 20#
  2389# -> wMinInt16X32 3# 21#
  2390# -> wMinInt16X32 3# 22#
  2391# -> wMinInt16X32 3# 23#
  2392# -> wMinInt16X32 3# 24#
  2393# -> wMinInt16X32 3# 25#
  2394# -> wMinInt16X32 3# 26#
  2395# -> wMinInt16X32 3# 27#
  2396# -> wMinInt16X32 3# 28#
  2397# -> wMinInt16X32 3# 29#
  2398# -> wMinInt16X32 3# 30#
  2399# -> wMinInt16X32 3# 31#
  2400# -> wMinInt16X32 3# 32#
  2401# -> wMinInt16X32 3# 33#
  2402# -> wMinInt16X32 3# 34#
  2403# -> wMinInt16X32 3# 35#
  2404# -> wMinInt16X32 3# 36#
  2405# -> wMinInt16X32 3# 37#
  2406# -> wMinInt16X32 3# 38#
  2407# -> wMinInt16X32 3# 39#
  2408# -> wMinInt16X32 3# 40#
  2409# -> wMinInt16X32 3# 41#
  2410# -> wMinInt16X32 3# 42#
  2411# -> wMinInt16X32 3# 43#
  2412# -> wMinInt16X32 3# 44#
  2413# -> wMinInt16X32 3# 45#
  2414# -> wMinInt16X32 3# 46#
  2415# -> wMinInt16X32 3# 47#
  2416# -> wMinInt16X32 3# 48#
  2417# -> wMinInt16X32 3# 49#
  2418# -> wMinInt16X32 3# 50#
  2419# -> wMinInt16X32 3# 51#
  2420# -> wMinInt16X32 3# 52#
  2421# -> wMinInt16X32 3# 53#
  2422# -> wMinInt16X32 3# 54#
  2423# -> wMinInt16X32 3# 55#
  2424# -> wMinInt16X32 3# 56#
  2425# -> wMinInt16X32 3# 57#
  2426# -> wMinInt16X32 3# 58#
  2427# -> wMinInt16X32 3# 59#
  2428# -> wMinInt16X32 3# 60#
  2429# -> wMinInt16X32 3# 61#
  2430# -> wMinInt16X32 3# 62#
  2431# -> wMinInt16X32 3# 63#
  2432# -> wMaxInt16X32 0# 0#
  2433# -> wMaxInt16X32 0# 1#
  2434# -> wMaxInt16X32 0# 2#
  2435# -> wMaxInt16X32 0# 3#
  2436# -> wMaxInt16X32 0# 4#
  2437# -> wMaxInt16X32 0# 5#
  2438# -> wMaxInt16X32 0# 6#
  2439# -> wMaxInt16X32 0# 7#
  2440# -> wMaxInt16X32 0# 8#
  2441# -> wMaxInt16X32 0# 9#
  2442# -> wMaxInt16X32 0# 10#
  2443# -> wMaxInt16X32 0# 11#
  2444# -> wMaxInt16X32 0# 12#
  2445# -> wMaxInt16X32 0# 13#
  2446# -> wMaxInt16X32 0# 14#
  2447# -> wMaxInt16X32 0# 15#
  2448# -> wMaxInt16X32 0# 16#
  2449# -> wMaxInt16X32 0# 17#
  2450# -> wMaxInt16X32 0# 18#
  2451# -> wMaxInt16X32 0# 19#
  2452# -> wMaxInt16X32 0# 20#
  2453# -> wMaxInt16X32 0# 21#
  2454# -> wMaxInt16X32 0# 22#
  2455# -> wMaxInt16X32 0# 23#
  2456# -> wMaxInt16X32 0# 24#
  2457# -> wMaxInt16X32 0# 25#
  2458# -> wMaxInt16X32 0# 26#
  2459# -> wMaxInt16X32 0# 27#
  2460# -> wMaxInt16X32 0# 28#
  2461# -> wMaxInt16X32 0# 29#
  2462# -> wMaxInt16X32 0# 30#
  2463# -> wMaxInt16X32 0# 31#
  2464# -> wMaxInt16X32 0# 32#
  2465# -> wMaxInt16X32 0# 33#
  2466# -> wMaxInt16X32 0# 34#
  2467# -> wMaxInt16X32 0# 35#
  2468# -> wMaxInt16X32 0# 36#
  2469# -> wMaxInt16X32 0# 37#
  2470# -> wMaxInt16X32 0# 38#
  2471# -> wMaxInt16X32 0# 39#
  2472# -> wMaxInt16X32 0# 40#
  2473# -> wMaxInt16X32 0# 41#
  2474# -> wMaxInt16X32 0# 42#
  2475# -> wMaxInt16X32 0# 43#
  2476# -> wMaxInt16X32 0# 44#
  2477# -> wMaxInt16X32 0# 45#
  2478# -> wMaxInt16X32 0# 46#
  2479# -> wMaxInt16X32 0# 47#
  2480# -> wMaxInt16X32 0# 48#
  2481# -> wMaxInt16X32 0# 49#
  2482# -> wMaxInt16X32 0# 50#
  2483# -> wMaxInt16X32 0# 51#
  2484# -> wMaxInt16X32 0# 52#
  2485# -> wMaxInt16X32 0# 53#
  2486# -> wMaxInt16X32 0# 54#
  2487# -> wMaxInt16X32 0# 55#
  2488# -> wMaxInt16X32 0# 56#
  2489# -> wMaxInt16X32 0# 57#
  2490# -> wMaxInt16X32 0# 58#
  2491# -> wMaxInt16X32 0# 59#
  2492# -> wMaxInt16X32 0# 60#
  2493# -> wMaxInt16X32 0# 61#
  2494# -> wMaxInt16X32 0# 62#
  2495# -> wMaxInt16X32 0# 63#
  2496# -> wMaxInt16X32 1# 0#
  2497# -> wMaxInt16X32 1# 1#
  2498# -> wMaxInt16X32 1# 2#
  2499# -> wMaxInt16X32 1# 3#
  2500# -> wMaxInt16X32 1# 4#
  2501# -> wMaxInt16X32 1# 5#
  2502# -> wMaxInt16X32 1# 6#
  2503# -> wMaxInt16X32 1# 7#
  2504# -> wMaxInt16X32 1# 8#
  2505# -> wMaxInt16X32 1# 9#
  2506# -> wMaxInt16X32 1# 10#
  2507# -> wMaxInt16X32 1# 11#
  2508# -> wMaxInt16X32 1# 12#
  2509# -> wMaxInt16X32 1# 13#
  2510# -> wMaxInt16X32 1# 14#
  2511# -> wMaxInt16X32 1# 15#
  2512# -> wMaxInt16X32 1# 16#
  2513# -> wMaxInt16X32 1# 17#
  2514# -> wMaxInt16X32 1# 18#
  2515# -> wMaxInt16X32 1# 19#
  2516# -> wMaxInt16X32 1# 20#
  2517# -> wMaxInt16X32 1# 21#
  2518# -> wMaxInt16X32 1# 22#
  2519# -> wMaxInt16X32 1# 23#
  2520# -> wMaxInt16X32 1# 24#
  2521# -> wMaxInt16X32 1# 25#
  2522# -> wMaxInt16X32 1# 26#
  2523# -> wMaxInt16X32 1# 27#
  2524# -> wMaxInt16X32 1# 28#
  2525# -> wMaxInt16X32 1# 29#
  2526# -> wMaxInt16X32 1# 30#
  2527# -> wMaxInt16X32 1# 31#
  2528# -> wMaxInt16X32 1# 32#
  2529# -> wMaxInt16X32 1# 33#
  2530# -> wMaxInt16X32 1# 34#
  2531# -> wMaxInt16X32 1# 35#
  2532# -> wMaxInt16X32 1# 36#
  2533# -> wMaxInt16X32 1# 37#
  2534# -> wMaxInt16X32 1# 38#
  2535# -> wMaxInt16X32 1# 39#
  2536# -> wMaxInt16X32 1# 40#
  2537# -> wMaxInt16X32 1# 41#
  2538# -> wMaxInt16X32 1# 42#
  2539# -> wMaxInt16X32 1# 43#
  2540# -> wMaxInt16X32 1# 44#
  2541# -> wMaxInt16X32 1# 45#
  2542# -> wMaxInt16X32 1# 46#
  2543# -> wMaxInt16X32 1# 47#
  2544# -> wMaxInt16X32 1# 48#
  2545# -> wMaxInt16X32 1# 49#
  2546# -> wMaxInt16X32 1# 50#
  2547# -> wMaxInt16X32 1# 51#
  2548# -> wMaxInt16X32 1# 52#
  2549# -> wMaxInt16X32 1# 53#
  2550# -> wMaxInt16X32 1# 54#
  2551# -> wMaxInt16X32 1# 55#
  2552# -> wMaxInt16X32 1# 56#
  2553# -> wMaxInt16X32 1# 57#
  2554# -> wMaxInt16X32 1# 58#
  2555# -> wMaxInt16X32 1# 59#
  2556# -> wMaxInt16X32 1# 60#
  2557# -> wMaxInt16X32 1# 61#
  2558# -> wMaxInt16X32 1# 62#
  2559# -> wMaxInt16X32 1# 63#
  2560# -> wMaxInt16X32 2# 0#
  2561# -> wMaxInt16X32 2# 1#
  2562# -> wMaxInt16X32 2# 2#
  2563# -> wMaxInt16X32 2# 3#
  2564# -> wMaxInt16X32 2# 4#
  2565# -> wMaxInt16X32 2# 5#
  2566# -> wMaxInt16X32 2# 6#
  2567# -> wMaxInt16X32 2# 7#
  2568# -> wMaxInt16X32 2# 8#
  2569# -> wMaxInt16X32 2# 9#
  2570# -> wMaxInt16X32 2# 10#
  2571# -> wMaxInt16X32 2# 11#
  2572# -> wMaxInt16X32 2# 12#
  2573# -> wMaxInt16X32 2# 13#
  2574# -> wMaxInt16X32 2# 14#
  2575# -> wMaxInt16X32 2# 15#
  2576# -> wMaxInt16X32 2# 16#
  2577# -> wMaxInt16X32 2# 17#
  2578# -> wMaxInt16X32 2# 18#
  2579# -> wMaxInt16X32 2# 19#
  2580# -> wMaxInt16X32 2# 20#
  2581# -> wMaxInt16X32 2# 21#
  2582# -> wMaxInt16X32 2# 22#
  2583# -> wMaxInt16X32 2# 23#
  2584# -> wMaxInt16X32 2# 24#
  2585# -> wMaxInt16X32 2# 25#
  2586# -> wMaxInt16X32 2# 26#
  2587# -> wMaxInt16X32 2# 27#
  2588# -> wMaxInt16X32 2# 28#
  2589# -> wMaxInt16X32 2# 29#
  2590# -> wMaxInt16X32 2# 30#
  2591# -> wMaxInt16X32 2# 31#
  2592# -> wMaxInt16X32 2# 32#
  2593# -> wMaxInt16X32 2# 33#
  2594# -> wMaxInt16X32 2# 34#
  2595# -> wMaxInt16X32 2# 35#
  2596# -> wMaxInt16X32 2# 36#
  2597# -> wMaxInt16X32 2# 37#
  2598# -> wMaxInt16X32 2# 38#
  2599# -> wMaxInt16X32 2# 39#
  2600# -> wMaxInt16X32 2# 40#
  2601# -> wMaxInt16X32 2# 41#
  2602# -> wMaxInt16X32 2# 42#
  2603# -> wMaxInt16X32 2# 43#
  2604# -> wMaxInt16X32 2# 44#
  2605# -> wMaxInt16X32 2# 45#
  2606# -> wMaxInt16X32 2# 46#
  2607# -> wMaxInt16X32 2# 47#
  2608# -> wMaxInt16X32 2# 48#
  2609# -> wMaxInt16X32 2# 49#
  2610# -> wMaxInt16X32 2# 50#
  2611# -> wMaxInt16X32 2# 51#
  2612# -> wMaxInt16X32 2# 52#
  2613# -> wMaxInt16X32 2# 53#
  2614# -> wMaxInt16X32 2# 54#
  2615# -> wMaxInt16X32 2# 55#
  2616# -> wMaxInt16X32 2# 56#
  2617# -> wMaxInt16X32 2# 57#
  2618# -> wMaxInt16X32 2# 58#
  2619# -> wMaxInt16X32 2# 59#
  2620# -> wMaxInt16X32 2# 60#
  2621# -> wMaxInt16X32 2# 61#
  2622# -> wMaxInt16X32 2# 62#
  2623# -> wMaxInt16X32 2# 63#
  2624# -> wMaxInt16X32 3# 0#
  2625# -> wMaxInt16X32 3# 1#
  2626# -> wMaxInt16X32 3# 2#
  2627# -> wMaxInt16X32 3# 3#
  2628# -> wMaxInt16X32 3# 4#
  2629# -> wMaxInt16X32 3# 5#
  2630# -> wMaxInt16X32 3# 6#
  2631# -> wMaxInt16X32 3# 7#
  2632# -> wMaxInt16X32 3# 8#
  2633# -> wMaxInt16X32 3# 9#
  2634# -> wMaxInt16X32 3# 10#
  2635# -> wMaxInt16X32 3# 11#
  2636# -> wMaxInt16X32 3# 12#
  2637# -> wMaxInt16X32 3# 13#
  2638# -> wMaxInt16X32 3# 14#
  2639# -> wMaxInt16X32 3# 15#
  2640# -> wMaxInt16X32 3# 16#
  2641# -> wMaxInt16X32 3# 17#
  2642# -> wMaxInt16X32 3# 18#
  2643# -> wMaxInt16X32 3# 19#
  2644# -> wMaxInt16X32 3# 20#
  2645# -> wMaxInt16X32 3# 21#
  2646# -> wMaxInt16X32 3# 22#
  2647# -> wMaxInt16X32 3# 23#
  2648# -> wMaxInt16X32 3# 24#
  2649# -> wMaxInt16X32 3# 25#
  2650# -> wMaxInt16X32 3# 26#
  2651# -> wMaxInt16X32 3# 27#
  2652# -> wMaxInt16X32 3# 28#
  2653# -> wMaxInt16X32 3# 29#
  2654# -> wMaxInt16X32 3# 30#
  2655# -> wMaxInt16X32 3# 31#
  2656# -> wMaxInt16X32 3# 32#
  2657# -> wMaxInt16X32 3# 33#
  2658# -> wMaxInt16X32 3# 34#
  2659# -> wMaxInt16X32 3# 35#
  2660# -> wMaxInt16X32 3# 36#
  2661# -> wMaxInt16X32 3# 37#
  2662# -> wMaxInt16X32 3# 38#
  2663# -> wMaxInt16X32 3# 39#
  2664# -> wMaxInt16X32 3# 40#
  2665# -> wMaxInt16X32 3# 41#
  2666# -> wMaxInt16X32 3# 42#
  2667# -> wMaxInt16X32 3# 43#
  2668# -> wMaxInt16X32 3# 44#
  2669# -> wMaxInt16X32 3# 45#
  2670# -> wMaxInt16X32 3# 46#
  2671# -> wMaxInt16X32 3# 47#
  2672# -> wMaxInt16X32 3# 48#
  2673# -> wMaxInt16X32 3# 49#
  2674# -> wMaxInt16X32 3# 50#
  2675# -> wMaxInt16X32 3# 51#
  2676# -> wMaxInt16X32 3# 52#
  2677# -> wMaxInt16X32 3# 53#
  2678# -> wMaxInt16X32 3# 54#
  2679# -> wMaxInt16X32 3# 55#
  2680# -> wMaxInt16X32 3# 56#
  2681# -> wMaxInt16X32 3# 57#
  2682# -> wMaxInt16X32 3# 58#
  2683# -> wMaxInt16X32 3# 59#
  2684# -> wMaxInt16X32 3# 60#
  2685# -> wMaxInt16X32 3# 61#
  2686# -> wMaxInt16X32 3# 62#
  2687# -> wMaxInt16X32 3# 63#
  2688# -> wMinInt32X4 0# 0#
  2689# -> wMinInt32X4 0# 1#
  2690# -> wMinInt32X4 0# 2#
  2691# -> wMinInt32X4 0# 3#
  2692# -> wMinInt32X4 0# 4#
  2693# -> wMinInt32X4 0# 5#
  2694# -> wMinInt32X4 0# 6#
  2695# -> wMinInt32X4 0# 7#
  2696# -> wMinInt32X4 1# 0#
  2697# -> wMinInt32X4 1# 1#
  2698# -> wMinInt32X4 1# 2#
  2699# -> wMinInt32X4 1# 3#
  2700# -> wMinInt32X4 1# 4#
  2701# -> wMinInt32X4 1# 5#
  2702# -> wMinInt32X4 1# 6#
  2703# -> wMinInt32X4 1# 7#
  2704# -> wMinInt32X4 2# 0#
  2705# -> wMinInt32X4 2# 1#
  2706# -> wMinInt32X4 2# 2#
  2707# -> wMinInt32X4 2# 3#
  2708# -> wMinInt32X4 2# 4#
  2709# -> wMinInt32X4 2# 5#
  2710# -> wMinInt32X4 2# 6#
  2711# -> wMinInt32X4 2# 7#
  2712# -> wMinInt32X4 3# 0#
  2713# -> wMinInt32X4 3# 1#
  2714# -> wMinInt32X4 3# 2#
  2715# -> wMinInt32X4 3# 3#
  2716# -> wMinInt32X4 3# 4#
  2717# -> wMinInt32X4 3# 5#
  2718# -> wMinInt32X4 3# 6#
  2719# -> wMinInt32X4 3# 7#
  2720# -> wMaxInt32X4 0# 0#
  2721# -> wMaxInt32X4 0# 1#
  2722# -> wMaxInt32X4 0# 2#
  2723# -> wMaxInt32X4 0# 3#
  2724# -> wMaxInt32X4 0# 4#
  2725# -> wMaxInt32X4 0# 5#
  2726# -> wMaxInt32X4 0# 6#
  2727# -> wMaxInt32X4 0# 7#
  2728# -> wMaxInt32X4 1# 0#
  2729# -> wMaxInt32X4 1# 1#
  2730# -> wMaxInt32X4 1# 2#
  2731# -> wMaxInt32X4 1# 3#
  2732# -> wMaxInt32X4 1# 4#
  2733# -> wMaxInt32X4 1# 5#
  2734# -> wMaxInt32X4 1# 6#
  2735# -> wMaxInt32X4 1# 7#
  2736# -> wMaxInt32X4 2# 0#
  2737# -> wMaxInt32X4 2# 1#
  2738# -> wMaxInt32X4 2# 2#
  2739# -> wMaxInt32X4 2# 3#
  2740# -> wMaxInt32X4 2# 4#
  2741# -> wMaxInt32X4 2# 5#
  2742# -> wMaxInt32X4 2# 6#
  2743# -> wMaxInt32X4 2# 7#
  2744# -> wMaxInt32X4 3# 0#
  2745# -> wMaxInt32X4 3# 1#
  2746# -> wMaxInt32X4 3# 2#
  2747# -> wMaxInt32X4 3# 3#
  2748# -> wMaxInt32X4 3# 4#
  2749# -> wMaxInt32X4 3# 5#
  2750# -> wMaxInt32X4 3# 6#
  2751# -> wMaxInt32X4 3# 7#
  2752# -> wMinInt32X8 0# 0#
  2753# -> wMinInt32X8 0# 1#
  2754# -> wMinInt32X8 0# 2#
  2755# -> wMinInt32X8 0# 3#
  2756# -> wMinInt32X8 0# 4#
  2757# -> wMinInt32X8 0# 5#
  2758# -> wMinInt32X8 0# 6#
  2759# -> wMinInt32X8 0# 7#
  2760# -> wMinInt32X8 0# 8#
  2761# -> wMinInt32X8 0# 9#
  2762# -> wMinInt32X8 0# 10#
  2763# -> wMinInt32X8 0# 11#
  2764# -> wMinInt32X8 0# 12#
  2765# -> wMinInt32X8 0# 13#
  2766# -> wMinInt32X8 0# 14#
  2767# -> wMinInt32X8 0# 15#
  2768# -> wMinInt32X8 1# 0#
  2769# -> wMinInt32X8 1# 1#
  2770# -> wMinInt32X8 1# 2#
  2771# -> wMinInt32X8 1# 3#
  2772# -> wMinInt32X8 1# 4#
  2773# -> wMinInt32X8 1# 5#
  2774# -> wMinInt32X8 1# 6#
  2775# -> wMinInt32X8 1# 7#
  2776# -> wMinInt32X8 1# 8#
  2777# -> wMinInt32X8 1# 9#
  2778# -> wMinInt32X8 1# 10#
  2779# -> wMinInt32X8 1# 11#
  2780# -> wMinInt32X8 1# 12#
  2781# -> wMinInt32X8 1# 13#
  2782# -> wMinInt32X8 1# 14#
  2783# -> wMinInt32X8 1# 15#
  2784# -> wMinInt32X8 2# 0#
  2785# -> wMinInt32X8 2# 1#
  2786# -> wMinInt32X8 2# 2#
  2787# -> wMinInt32X8 2# 3#
  2788# -> wMinInt32X8 2# 4#
  2789# -> wMinInt32X8 2# 5#
  2790# -> wMinInt32X8 2# 6#
  2791# -> wMinInt32X8 2# 7#
  2792# -> wMinInt32X8 2# 8#
  2793# -> wMinInt32X8 2# 9#
  2794# -> wMinInt32X8 2# 10#
  2795# -> wMinInt32X8 2# 11#
  2796# -> wMinInt32X8 2# 12#
  2797# -> wMinInt32X8 2# 13#
  2798# -> wMinInt32X8 2# 14#
  2799# -> wMinInt32X8 2# 15#
  2800# -> wMinInt32X8 3# 0#
  2801# -> wMinInt32X8 3# 1#
  2802# -> wMinInt32X8 3# 2#
  2803# -> wMinInt32X8 3# 3#
  2804# -> wMinInt32X8 3# 4#
  2805# -> wMinInt32X8 3# 5#
  2806# -> wMinInt32X8 3# 6#
  2807# -> wMinInt32X8 3# 7#
  2808# -> wMinInt32X8 3# 8#
  2809# -> wMinInt32X8 3# 9#
  2810# -> wMinInt32X8 3# 10#
  2811# -> wMinInt32X8 3# 11#
  2812# -> wMinInt32X8 3# 12#
  2813# -> wMinInt32X8 3# 13#
  2814# -> wMinInt32X8 3# 14#
  2815# -> wMinInt32X8 3# 15#
  2816# -> wMaxInt32X8 0# 0#
  2817# -> wMaxInt32X8 0# 1#
  2818# -> wMaxInt32X8 0# 2#
  2819# -> wMaxInt32X8 0# 3#
  2820# -> wMaxInt32X8 0# 4#
  2821# -> wMaxInt32X8 0# 5#
  2822# -> wMaxInt32X8 0# 6#
  2823# -> wMaxInt32X8 0# 7#
  2824# -> wMaxInt32X8 0# 8#
  2825# -> wMaxInt32X8 0# 9#
  2826# -> wMaxInt32X8 0# 10#
  2827# -> wMaxInt32X8 0# 11#
  2828# -> wMaxInt32X8 0# 12#
  2829# -> wMaxInt32X8 0# 13#
  2830# -> wMaxInt32X8 0# 14#
  2831# -> wMaxInt32X8 0# 15#
  2832# -> wMaxInt32X8 1# 0#
  2833# -> wMaxInt32X8 1# 1#
  2834# -> wMaxInt32X8 1# 2#
  2835# -> wMaxInt32X8 1# 3#
  2836# -> wMaxInt32X8 1# 4#
  2837# -> wMaxInt32X8 1# 5#
  2838# -> wMaxInt32X8 1# 6#
  2839# -> wMaxInt32X8 1# 7#
  2840# -> wMaxInt32X8 1# 8#
  2841# -> wMaxInt32X8 1# 9#
  2842# -> wMaxInt32X8 1# 10#
  2843# -> wMaxInt32X8 1# 11#
  2844# -> wMaxInt32X8 1# 12#
  2845# -> wMaxInt32X8 1# 13#
  2846# -> wMaxInt32X8 1# 14#
  2847# -> wMaxInt32X8 1# 15#
  2848# -> wMaxInt32X8 2# 0#
  2849# -> wMaxInt32X8 2# 1#
  2850# -> wMaxInt32X8 2# 2#
  2851# -> wMaxInt32X8 2# 3#
  2852# -> wMaxInt32X8 2# 4#
  2853# -> wMaxInt32X8 2# 5#
  2854# -> wMaxInt32X8 2# 6#
  2855# -> wMaxInt32X8 2# 7#
  2856# -> wMaxInt32X8 2# 8#
  2857# -> wMaxInt32X8 2# 9#
  2858# -> wMaxInt32X8 2# 10#
  2859# -> wMaxInt32X8 2# 11#
  2860# -> wMaxInt32X8 2# 12#
  2861# -> wMaxInt32X8 2# 13#
  2862# -> wMaxInt32X8 2# 14#
  2863# -> wMaxInt32X8 2# 15#
  2864# -> wMaxInt32X8 3# 0#
  2865# -> wMaxInt32X8 3# 1#
  2866# -> wMaxInt32X8 3# 2#
  2867# -> wMaxInt32X8 3# 3#
  2868# -> wMaxInt32X8 3# 4#
  2869# -> wMaxInt32X8 3# 5#
  2870# -> wMaxInt32X8 3# 6#
  2871# -> wMaxInt32X8 3# 7#
  2872# -> wMaxInt32X8 3# 8#
  2873# -> wMaxInt32X8 3# 9#
  2874# -> wMaxInt32X8 3# 10#
  2875# -> wMaxInt32X8 3# 11#
  2876# -> wMaxInt32X8 3# 12#
  2877# -> wMaxInt32X8 3# 13#
  2878# -> wMaxInt32X8 3# 14#
  2879# -> wMaxInt32X8 3# 15#
  2880# -> wMinInt32X16 0# 0#
  2881# -> wMinInt32X16 0# 1#
  2882# -> wMinInt32X16 0# 2#
  2883# -> wMinInt32X16 0# 3#
  2884# -> wMinInt32X16 0# 4#
  2885# -> wMinInt32X16 0# 5#
  2886# -> wMinInt32X16 0# 6#
  2887# -> wMinInt32X16 0# 7#
  2888# -> wMinInt32X16 0# 8#
  2889# -> wMinInt32X16 0# 9#
  2890# -> wMinInt32X16 0# 10#
  2891# -> wMinInt32X16 0# 11#
  2892# -> wMinInt32X16 0# 12#
  2893# -> wMinInt32X16 0# 13#
  2894# -> wMinInt32X16 0# 14#
  2895# -> wMinInt32X16 0# 15#
  2896# -> wMinInt32X16 0# 16#
  2897# -> wMinInt32X16 0# 17#
  2898# -> wMinInt32X16 0# 18#
  2899# -> wMinInt32X16 0# 19#
  2900# -> wMinInt32X16 0# 20#
  2901# -> wMinInt32X16 0# 21#
  2902# -> wMinInt32X16 0# 22#
  2903# -> wMinInt32X16 0# 23#
  2904# -> wMinInt32X16 0# 24#
  2905# -> wMinInt32X16 0# 25#
  2906# -> wMinInt32X16 0# 26#
  2907# -> wMinInt32X16 0# 27#
  2908# -> wMinInt32X16 0# 28#
  2909# -> wMinInt32X16 0# 29#
  2910# -> wMinInt32X16 0# 30#
  2911# -> wMinInt32X16 0# 31#
  2912# -> wMinInt32X16 1# 0#
  2913# -> wMinInt32X16 1# 1#
  2914# -> wMinInt32X16 1# 2#
  2915# -> wMinInt32X16 1# 3#
  2916# -> wMinInt32X16 1# 4#
  2917# -> wMinInt32X16 1# 5#
  2918# -> wMinInt32X16 1# 6#
  2919# -> wMinInt32X16 1# 7#
  2920# -> wMinInt32X16 1# 8#
  2921# -> wMinInt32X16 1# 9#
  2922# -> wMinInt32X16 1# 10#
  2923# -> wMinInt32X16 1# 11#
  2924# -> wMinInt32X16 1# 12#
  2925# -> wMinInt32X16 1# 13#
  2926# -> wMinInt32X16 1# 14#
  2927# -> wMinInt32X16 1# 15#
  2928# -> wMinInt32X16 1# 16#
  2929# -> wMinInt32X16 1# 17#
  2930# -> wMinInt32X16 1# 18#
  2931# -> wMinInt32X16 1# 19#
  2932# -> wMinInt32X16 1# 20#
  2933# -> wMinInt32X16 1# 21#
  2934# -> wMinInt32X16 1# 22#
  2935# -> wMinInt32X16 1# 23#
  2936# -> wMinInt32X16 1# 24#
  2937# -> wMinInt32X16 1# 25#
  2938# -> wMinInt32X16 1# 26#
  2939# -> wMinInt32X16 1# 27#
  2940# -> wMinInt32X16 1# 28#
  2941# -> wMinInt32X16 1# 29#
  2942# -> wMinInt32X16 1# 30#
  2943# -> wMinInt32X16 1# 31#
  2944# -> wMinInt32X16 2# 0#
  2945# -> wMinInt32X16 2# 1#
  2946# -> wMinInt32X16 2# 2#
  2947# -> wMinInt32X16 2# 3#
  2948# -> wMinInt32X16 2# 4#
  2949# -> wMinInt32X16 2# 5#
  2950# -> wMinInt32X16 2# 6#
  2951# -> wMinInt32X16 2# 7#
  2952# -> wMinInt32X16 2# 8#
  2953# -> wMinInt32X16 2# 9#
  2954# -> wMinInt32X16 2# 10#
  2955# -> wMinInt32X16 2# 11#
  2956# -> wMinInt32X16 2# 12#
  2957# -> wMinInt32X16 2# 13#
  2958# -> wMinInt32X16 2# 14#
  2959# -> wMinInt32X16 2# 15#
  2960# -> wMinInt32X16 2# 16#
  2961# -> wMinInt32X16 2# 17#
  2962# -> wMinInt32X16 2# 18#
  2963# -> wMinInt32X16 2# 19#
  2964# -> wMinInt32X16 2# 20#
  2965# -> wMinInt32X16 2# 21#
  2966# -> wMinInt32X16 2# 22#
  2967# -> wMinInt32X16 2# 23#
  2968# -> wMinInt32X16 2# 24#
  2969# -> wMinInt32X16 2# 25#
  2970# -> wMinInt32X16 2# 26#
  2971# -> wMinInt32X16 2# 27#
  2972# -> wMinInt32X16 2# 28#
  2973# -> wMinInt32X16 2# 29#
  2974# -> wMinInt32X16 2# 30#
  2975# -> wMinInt32X16 2# 31#
  2976# -> wMinInt32X16 3# 0#
  2977# -> wMinInt32X16 3# 1#
  2978# -> wMinInt32X16 3# 2#
  2979# -> wMinInt32X16 3# 3#
  2980# -> wMinInt32X16 3# 4#
  2981# -> wMinInt32X16 3# 5#
  2982# -> wMinInt32X16 3# 6#
  2983# -> wMinInt32X16 3# 7#
  2984# -> wMinInt32X16 3# 8#
  2985# -> wMinInt32X16 3# 9#
  2986# -> wMinInt32X16 3# 10#
  2987# -> wMinInt32X16 3# 11#
  2988# -> wMinInt32X16 3# 12#
  2989# -> wMinInt32X16 3# 13#
  2990# -> wMinInt32X16 3# 14#
  2991# -> wMinInt32X16 3# 15#
  2992# -> wMinInt32X16 3# 16#
  2993# -> wMinInt32X16 3# 17#
  2994# -> wMinInt32X16 3# 18#
  2995# -> wMinInt32X16 3# 19#
  2996# -> wMinInt32X16 3# 20#
  2997# -> wMinInt32X16 3# 21#
  2998# -> wMinInt32X16 3# 22#
  2999# -> wMinInt32X16 3# 23#
  3000# -> wMinInt32X16 3# 24#
  3001# -> wMinInt32X16 3# 25#
  3002# -> wMinInt32X16 3# 26#
  3003# -> wMinInt32X16 3# 27#
  3004# -> wMinInt32X16 3# 28#
  3005# -> wMinInt32X16 3# 29#
  3006# -> wMinInt32X16 3# 30#
  3007# -> wMinInt32X16 3# 31#
  3008# -> wMaxInt32X16 0# 0#
  3009# -> wMaxInt32X16 0# 1#
  3010# -> wMaxInt32X16 0# 2#
  3011# -> wMaxInt32X16 0# 3#
  3012# -> wMaxInt32X16 0# 4#
  3013# -> wMaxInt32X16 0# 5#
  3014# -> wMaxInt32X16 0# 6#
  3015# -> wMaxInt32X16 0# 7#
  3016# -> wMaxInt32X16 0# 8#
  3017# -> wMaxInt32X16 0# 9#
  3018# -> wMaxInt32X16 0# 10#
  3019# -> wMaxInt32X16 0# 11#
  3020# -> wMaxInt32X16 0# 12#
  3021# -> wMaxInt32X16 0# 13#
  3022# -> wMaxInt32X16 0# 14#
  3023# -> wMaxInt32X16 0# 15#
  3024# -> wMaxInt32X16 0# 16#
  3025# -> wMaxInt32X16 0# 17#
  3026# -> wMaxInt32X16 0# 18#
  3027# -> wMaxInt32X16 0# 19#
  3028# -> wMaxInt32X16 0# 20#
  3029# -> wMaxInt32X16 0# 21#
  3030# -> wMaxInt32X16 0# 22#
  3031# -> wMaxInt32X16 0# 23#
  3032# -> wMaxInt32X16 0# 24#
  3033# -> wMaxInt32X16 0# 25#
  3034# -> wMaxInt32X16 0# 26#
  3035# -> wMaxInt32X16 0# 27#
  3036# -> wMaxInt32X16 0# 28#
  3037# -> wMaxInt32X16 0# 29#
  3038# -> wMaxInt32X16 0# 30#
  3039# -> wMaxInt32X16 0# 31#
  3040# -> wMaxInt32X16 1# 0#
  3041# -> wMaxInt32X16 1# 1#
  3042# -> wMaxInt32X16 1# 2#
  3043# -> wMaxInt32X16 1# 3#
  3044# -> wMaxInt32X16 1# 4#
  3045# -> wMaxInt32X16 1# 5#
  3046# -> wMaxInt32X16 1# 6#
  3047# -> wMaxInt32X16 1# 7#
  3048# -> wMaxInt32X16 1# 8#
  3049# -> wMaxInt32X16 1# 9#
  3050# -> wMaxInt32X16 1# 10#
  3051# -> wMaxInt32X16 1# 11#
  3052# -> wMaxInt32X16 1# 12#
  3053# -> wMaxInt32X16 1# 13#
  3054# -> wMaxInt32X16 1# 14#
  3055# -> wMaxInt32X16 1# 15#
  3056# -> wMaxInt32X16 1# 16#
  3057# -> wMaxInt32X16 1# 17#
  3058# -> wMaxInt32X16 1# 18#
  3059# -> wMaxInt32X16 1# 19#
  3060# -> wMaxInt32X16 1# 20#
  3061# -> wMaxInt32X16 1# 21#
  3062# -> wMaxInt32X16 1# 22#
  3063# -> wMaxInt32X16 1# 23#
  3064# -> wMaxInt32X16 1# 24#
  3065# -> wMaxInt32X16 1# 25#
  3066# -> wMaxInt32X16 1# 26#
  3067# -> wMaxInt32X16 1# 27#
  3068# -> wMaxInt32X16 1# 28#
  3069# -> wMaxInt32X16 1# 29#
  3070# -> wMaxInt32X16 1# 30#
  3071# -> wMaxInt32X16 1# 31#
  3072# -> wMaxInt32X16 2# 0#
  3073# -> wMaxInt32X16 2# 1#
  3074# -> wMaxInt32X16 2# 2#
  3075# -> wMaxInt32X16 2# 3#
  3076# -> wMaxInt32X16 2# 4#
  3077# -> wMaxInt32X16 2# 5#
  3078# -> wMaxInt32X16 2# 6#
  3079# -> wMaxInt32X16 2# 7#
  3080# -> wMaxInt32X16 2# 8#
  3081# -> wMaxInt32X16 2# 9#
  3082# -> wMaxInt32X16 2# 10#
  3083# -> wMaxInt32X16 2# 11#
  3084# -> wMaxInt32X16 2# 12#
  3085# -> wMaxInt32X16 2# 13#
  3086# -> wMaxInt32X16 2# 14#
  3087# -> wMaxInt32X16 2# 15#
  3088# -> wMaxInt32X16 2# 16#
  3089# -> wMaxInt32X16 2# 17#
  3090# -> wMaxInt32X16 2# 18#
  3091# -> wMaxInt32X16 2# 19#
  3092# -> wMaxInt32X16 2# 20#
  3093# -> wMaxInt32X16 2# 21#
  3094# -> wMaxInt32X16 2# 22#
  3095# -> wMaxInt32X16 2# 23#
  3096# -> wMaxInt32X16 2# 24#
  3097# -> wMaxInt32X16 2# 25#
  3098# -> wMaxInt32X16 2# 26#
  3099# -> wMaxInt32X16 2# 27#
  3100# -> wMaxInt32X16 2# 28#
  3101# -> wMaxInt32X16 2# 29#
  3102# -> wMaxInt32X16 2# 30#
  3103# -> wMaxInt32X16 2# 31#
  3104# -> wMaxInt32X16 3# 0#
  3105# -> wMaxInt32X16 3# 1#
  3106# -> wMaxInt32X16 3# 2#
  3107# -> wMaxInt32X16 3# 3#
  3108# -> wMaxInt32X16 3# 4#
  3109# -> wMaxInt32X16 3# 5#
  3110# -> wMaxInt32X16 3# 6#
  3111# -> wMaxInt32X16 3# 7#
  3112# -> wMaxInt32X16 3# 8#
  3113# -> wMaxInt32X16 3# 9#
  3114# -> wMaxInt32X16 3# 10#
  3115# -> wMaxInt32X16 3# 11#
  3116# -> wMaxInt32X16 3# 12#
  3117# -> wMaxInt32X16 3# 13#
  3118# -> wMaxInt32X16 3# 14#
  3119# -> wMaxInt32X16 3# 15#
  3120# -> wMaxInt32X16 3# 16#
  3121# -> wMaxInt32X16 3# 17#
  3122# -> wMaxInt32X16 3# 18#
  3123# -> wMaxInt32X16 3# 19#
  3124# -> wMaxInt32X16 3# 20#
  3125# -> wMaxInt32X16 3# 21#
  3126# -> wMaxInt32X16 3# 22#
  3127# -> wMaxInt32X16 3# 23#
  3128# -> wMaxInt32X16 3# 24#
  3129# -> wMaxInt32X16 3# 25#
  3130# -> wMaxInt32X16 3# 26#
  3131# -> wMaxInt32X16 3# 27#
  3132# -> wMaxInt32X16 3# 28#
  3133# -> wMaxInt32X16 3# 29#
  3134# -> wMaxInt32X16 3# 30#
  3135# -> wMaxInt32X16 3# 31#
  3136# -> wMinInt64X2 0# 0#
  3137# -> wMinInt64X2 0# 1#
  3138# -> wMinInt64X2 0# 2#
  3139# -> wMinInt64X2 0# 3#
  3140# -> wMinInt64X2 1# 0#
  3141# -> wMinInt64X2 1# 1#
  3142# -> wMinInt64X2 1# 2#
  3143# -> wMinInt64X2 1# 3#
  3144# -> wMinInt64X2 2# 0#
  3145# -> wMinInt64X2 2# 1#
  3146# -> wMinInt64X2 2# 2#
  3147# -> wMinInt64X2 2# 3#
  3148# -> wMinInt64X2 3# 0#
  3149# -> wMinInt64X2 3# 1#
  3150# -> wMinInt64X2 3# 2#
  3151# -> wMinInt64X2 3# 3#
  3152# -> wMaxInt64X2 0# 0#
  3153# -> wMaxInt64X2 0# 1#
  3154# -> wMaxInt64X2 0# 2#
  3155# -> wMaxInt64X2 0# 3#
  3156# -> wMaxInt64X2 1# 0#
  3157# -> wMaxInt64X2 1# 1#
  3158# -> wMaxInt64X2 1# 2#
  3159# -> wMaxInt64X2 1# 3#
  3160# -> wMaxInt64X2 2# 0#
  3161# -> wMaxInt64X2 2# 1#
  3162# -> wMaxInt64X2 2# 2#
  3163# -> wMaxInt64X2 2# 3#
  3164# -> wMaxInt64X2 3# 0#
  3165# -> wMaxInt64X2 3# 1#
  3166# -> wMaxInt64X2 3# 2#
  3167# -> wMaxInt64X2 3# 3#
  3168# -> wMinInt64X4 0# 0#
  3169# -> wMinInt64X4 0# 1#
  3170# -> wMinInt64X4 0# 2#
  3171# -> wMinInt64X4 0# 3#
  3172# -> wMinInt64X4 0# 4#
  3173# -> wMinInt64X4 0# 5#
  3174# -> wMinInt64X4 0# 6#
  3175# -> wMinInt64X4 0# 7#
  3176# -> wMinInt64X4 1# 0#
  3177# -> wMinInt64X4 1# 1#
  3178# -> wMinInt64X4 1# 2#
  3179# -> wMinInt64X4 1# 3#
  3180# -> wMinInt64X4 1# 4#
  3181# -> wMinInt64X4 1# 5#
  3182# -> wMinInt64X4 1# 6#
  3183# -> wMinInt64X4 1# 7#
  3184# -> wMinInt64X4 2# 0#
  3185# -> wMinInt64X4 2# 1#
  3186# -> wMinInt64X4 2# 2#
  3187# -> wMinInt64X4 2# 3#
  3188# -> wMinInt64X4 2# 4#
  3189# -> wMinInt64X4 2# 5#
  3190# -> wMinInt64X4 2# 6#
  3191# -> wMinInt64X4 2# 7#
  3192# -> wMinInt64X4 3# 0#
  3193# -> wMinInt64X4 3# 1#
  3194# -> wMinInt64X4 3# 2#
  3195# -> wMinInt64X4 3# 3#
  3196# -> wMinInt64X4 3# 4#
  3197# -> wMinInt64X4 3# 5#
  3198# -> wMinInt64X4 3# 6#
  3199# -> wMinInt64X4 3# 7#
  3200# -> wMaxInt64X4 0# 0#
  3201# -> wMaxInt64X4 0# 1#
  3202# -> wMaxInt64X4 0# 2#
  3203# -> wMaxInt64X4 0# 3#
  3204# -> wMaxInt64X4 0# 4#
  3205# -> wMaxInt64X4 0# 5#
  3206# -> wMaxInt64X4 0# 6#
  3207# -> wMaxInt64X4 0# 7#
  3208# -> wMaxInt64X4 1# 0#
  3209# -> wMaxInt64X4 1# 1#
  3210# -> wMaxInt64X4 1# 2#
  3211# -> wMaxInt64X4 1# 3#
  3212# -> wMaxInt64X4 1# 4#
  3213# -> wMaxInt64X4 1# 5#
  3214# -> wMaxInt64X4 1# 6#
  3215# -> wMaxInt64X4 1# 7#
  3216# -> wMaxInt64X4 2# 0#
  3217# -> wMaxInt64X4 2# 1#
  3218# -> wMaxInt64X4 2# 2#
  3219# -> wMaxInt64X4 2# 3#
  3220# -> wMaxInt64X4 2# 4#
  3221# -> wMaxInt64X4 2# 5#
  3222# -> wMaxInt64X4 2# 6#
  3223# -> wMaxInt64X4 2# 7#
  3224# -> wMaxInt64X4 3# 0#
  3225# -> wMaxInt64X4 3# 1#
  3226# -> wMaxInt64X4 3# 2#
  3227# -> wMaxInt64X4 3# 3#
  3228# -> wMaxInt64X4 3# 4#
  3229# -> wMaxInt64X4 3# 5#
  3230# -> wMaxInt64X4 3# 6#
  3231# -> wMaxInt64X4 3# 7#
  3232# -> wMinInt64X8 0# 0#
  3233# -> wMinInt64X8 0# 1#
  3234# -> wMinInt64X8 0# 2#
  3235# -> wMinInt64X8 0# 3#
  3236# -> wMinInt64X8 0# 4#
  3237# -> wMinInt64X8 0# 5#
  3238# -> wMinInt64X8 0# 6#
  3239# -> wMinInt64X8 0# 7#
  3240# -> wMinInt64X8 0# 8#
  3241# -> wMinInt64X8 0# 9#
  3242# -> wMinInt64X8 0# 10#
  3243# -> wMinInt64X8 0# 11#
  3244# -> wMinInt64X8 0# 12#
  3245# -> wMinInt64X8 0# 13#
  3246# -> wMinInt64X8 0# 14#
  3247# -> wMinInt64X8 0# 15#
  3248# -> wMinInt64X8 1# 0#
  3249# -> wMinInt64X8 1# 1#
  3250# -> wMinInt64X8 1# 2#
  3251# -> wMinInt64X8 1# 3#
  3252# -> wMinInt64X8 1# 4#
  3253# -> wMinInt64X8 1# 5#
  3254# -> wMinInt64X8 1# 6#
  3255# -> wMinInt64X8 1# 7#
  3256# -> wMinInt64X8 1# 8#
  3257# -> wMinInt64X8 1# 9#
  3258# -> wMinInt64X8 1# 10#
  3259# -> wMinInt64X8 1# 11#
  3260# -> wMinInt64X8 1# 12#
  3261# -> wMinInt64X8 1# 13#
  3262# -> wMinInt64X8 1# 14#
  3263# -> wMinInt64X8 1# 15#
  3264# -> wMinInt64X8 2# 0#
  3265# -> wMinInt64X8 2# 1#
  3266# -> wMinInt64X8 2# 2#
  3267# -> wMinInt64X8 2# 3#
  3268# -> wMinInt64X8 2# 4#
  3269# -> wMinInt64X8 2# 5#
  3270# -> wMinInt64X8 2# 6#
  3271# -> wMinInt64X8 2# 7#
  3272# -> wMinInt64X8 2# 8#
  3273# -> wMinInt64X8 2# 9#
  3274# -> wMinInt64X8 2# 10#
  3275# -> wMinInt64X8 2# 11#
  3276# -> wMinInt64X8 2# 12#
  3277# -> wMinInt64X8 2# 13#
  3278# -> wMinInt64X8 2# 14#
  3279# -> wMinInt64X8 2# 15#
  3280# -> wMinInt64X8 3# 0#
  3281# -> wMinInt64X8 3# 1#
  3282# -> wMinInt64X8 3# 2#
  3283# -> wMinInt64X8 3# 3#
  3284# -> wMinInt64X8 3# 4#
  3285# -> wMinInt64X8 3# 5#
  3286# -> wMinInt64X8 3# 6#
  3287# -> wMinInt64X8 3# 7#
  3288# -> wMinInt64X8 3# 8#
  3289# -> wMinInt64X8 3# 9#
  3290# -> wMinInt64X8 3# 10#
  3291# -> wMinInt64X8 3# 11#
  3292# -> wMinInt64X8 3# 12#
  3293# -> wMinInt64X8 3# 13#
  3294# -> wMinInt64X8 3# 14#
  3295# -> wMinInt64X8 3# 15#
  3296# -> wMaxInt64X8 0# 0#
  3297# -> wMaxInt64X8 0# 1#
  3298# -> wMaxInt64X8 0# 2#
  3299# -> wMaxInt64X8 0# 3#
  3300# -> wMaxInt64X8 0# 4#
  3301# -> wMaxInt64X8 0# 5#
  3302# -> wMaxInt64X8 0# 6#
  3303# -> wMaxInt64X8 0# 7#
  3304# -> wMaxInt64X8 0# 8#
  3305# -> wMaxInt64X8 0# 9#
  3306# -> wMaxInt64X8 0# 10#
  3307# -> wMaxInt64X8 0# 11#
  3308# -> wMaxInt64X8 0# 12#
  3309# -> wMaxInt64X8 0# 13#
  3310# -> wMaxInt64X8 0# 14#
  3311# -> wMaxInt64X8 0# 15#
  3312# -> wMaxInt64X8 1# 0#
  3313# -> wMaxInt64X8 1# 1#
  3314# -> wMaxInt64X8 1# 2#
  3315# -> wMaxInt64X8 1# 3#
  3316# -> wMaxInt64X8 1# 4#
  3317# -> wMaxInt64X8 1# 5#
  3318# -> wMaxInt64X8 1# 6#
  3319# -> wMaxInt64X8 1# 7#
  3320# -> wMaxInt64X8 1# 8#
  3321# -> wMaxInt64X8 1# 9#
  3322# -> wMaxInt64X8 1# 10#
  3323# -> wMaxInt64X8 1# 11#
  3324# -> wMaxInt64X8 1# 12#
  3325# -> wMaxInt64X8 1# 13#
  3326# -> wMaxInt64X8 1# 14#
  3327# -> wMaxInt64X8 1# 15#
  3328# -> wMaxInt64X8 2# 0#
  3329# -> wMaxInt64X8 2# 1#
  3330# -> wMaxInt64X8 2# 2#
  3331# -> wMaxInt64X8 2# 3#
  3332# -> wMaxInt64X8 2# 4#
  3333# -> wMaxInt64X8 2# 5#
  3334# -> wMaxInt64X8 2# 6#
  3335# -> wMaxInt64X8 2# 7#
  3336# -> wMaxInt64X8 2# 8#
  3337# -> wMaxInt64X8 2# 9#
  3338# -> wMaxInt64X8 2# 10#
  3339# -> wMaxInt64X8 2# 11#
  3340# -> wMaxInt64X8 2# 12#
  3341# -> wMaxInt64X8 2# 13#
  3342# -> wMaxInt64X8 2# 14#
  3343# -> wMaxInt64X8 2# 15#
  3344# -> wMaxInt64X8 3# 0#
  3345# -> wMaxInt64X8 3# 1#
  3346# -> wMaxInt64X8 3# 2#
  3347# -> wMaxInt64X8 3# 3#
  3348# -> wMaxInt64X8 3# 4#
  3349# -> wMaxInt64X8 3# 5#
  3350# -> wMaxInt64X8 3# 6#
  3351# -> wMaxInt64X8 3# 7#
  3352# -> wMaxInt64X8 3# 8#
  3353# -> wMaxInt64X8 3# 9#
  3354# -> wMaxInt64X8 3# 10#
  3355# -> wMaxInt64X8 3# 11#
  3356# -> wMaxInt64X8 3# 12#
  3357# -> wMaxInt64X8 3# 13#
  3358# -> wMaxInt64X8 3# 14#
  3359# -> wMaxInt64X8 3# 15#
  3360# -> wMinWord8X16 0# 0#
  3361# -> wMinWord8X16 0# 1#
  3362# -> wMinWord8X16 0# 2#
  3363# -> wMinWord8X16 0# 3#
  3364# -> wMinWord8X16 0# 4#
  3365# -> wMinWord8X16 0# 5#
  3366# -> wMinWord8X16 0# 6#
  3367# -> wMinWord8X16 0# 7#
  3368# -> wMinWord8X16 0# 8#
  3369# -> wMinWord8X16 0# 9#
  3370# -> wMinWord8X16 0# 10#
  3371# -> wMinWord8X16 0# 11#
  3372# -> wMinWord8X16 0# 12#
  3373# -> wMinWord8X16 0# 13#
  3374# -> wMinWord8X16 0# 14#
  3375# -> wMinWord8X16 0# 15#
  3376# -> wMinWord8X16 0# 16#
  3377# -> wMinWord8X16 0# 17#
  3378# -> wMinWord8X16 0# 18#
  3379# -> wMinWord8X16 0# 19#
  3380# -> wMinWord8X16 0# 20#
  3381# -> wMinWord8X16 0# 21#
  3382# -> wMinWord8X16 0# 22#
  3383# -> wMinWord8X16 0# 23#
  3384# -> wMinWord8X16 0# 24#
  3385# -> wMinWord8X16 0# 25#
  3386# -> wMinWord8X16 0# 26#
  3387# -> wMinWord8X16 0# 27#
  3388# -> wMinWord8X16 0# 28#
  3389# -> wMinWord8X16 0# 29#
  3390# -> wMinWord8X16 0# 30#
  3391# -> wMinWord8X16 0# 31#
  3392# -> wMinWord8X16 1# 0#
  3393# -> wMinWord8X16 1# 1#
  3394# -> wMinWord8X16 1# 2#
  3395# -> wMinWord8X16 1# 3#
  3396# -> wMinWord8X16 1# 4#
  3397# -> wMinWord8X16 1# 5#
  3398# -> wMinWord8X16 1# 6#
  3399# -> wMinWord8X16 1# 7#
  3400# -> wMinWord8X16 1# 8#
  3401# -> wMinWord8X16 1# 9#
  3402# -> wMinWord8X16 1# 10#
  3403# -> wMinWord8X16 1# 11#
  3404# -> wMinWord8X16 1# 12#
  3405# -> wMinWord8X16 1# 13#
  3406# -> wMinWord8X16 1# 14#
  3407# -> wMinWord8X16 1# 15#
  3408# -> wMinWord8X16 1# 16#
  3409# -> wMinWord8X16 1# 17#
  3410# -> wMinWord8X16 1# 18#
  3411# -> wMinWord8X16 1# 19#
  3412# -> wMinWord8X16 1# 20#
  3413# -> wMinWord8X16 1# 21#
  3414# -> wMinWord8X16 1# 22#
  3415# -> wMinWord8X16 1# 23#
  3416# -> wMinWord8X16 1# 24#
  3417# -> wMinWord8X16 1# 25#
  3418# -> wMinWord8X16 1# 26#
  3419# -> wMinWord8X16 1# 27#
  3420# -> wMinWord8X16 1# 28#
  3421# -> wMinWord8X16 1# 29#
  3422# -> wMinWord8X16 1# 30#
  3423# -> wMinWord8X16 1# 31#
  3424# -> wMinWord8X16 2# 0#
  3425# -> wMinWord8X16 2# 1#
  3426# -> wMinWord8X16 2# 2#
  3427# -> wMinWord8X16 2# 3#
  3428# -> wMinWord8X16 2# 4#
  3429# -> wMinWord8X16 2# 5#
  3430# -> wMinWord8X16 2# 6#
  3431# -> wMinWord8X16 2# 7#
  3432# -> wMinWord8X16 2# 8#
  3433# -> wMinWord8X16 2# 9#
  3434# -> wMinWord8X16 2# 10#
  3435# -> wMinWord8X16 2# 11#
  3436# -> wMinWord8X16 2# 12#
  3437# -> wMinWord8X16 2# 13#
  3438# -> wMinWord8X16 2# 14#
  3439# -> wMinWord8X16 2# 15#
  3440# -> wMinWord8X16 2# 16#
  3441# -> wMinWord8X16 2# 17#
  3442# -> wMinWord8X16 2# 18#
  3443# -> wMinWord8X16 2# 19#
  3444# -> wMinWord8X16 2# 20#
  3445# -> wMinWord8X16 2# 21#
  3446# -> wMinWord8X16 2# 22#
  3447# -> wMinWord8X16 2# 23#
  3448# -> wMinWord8X16 2# 24#
  3449# -> wMinWord8X16 2# 25#
  3450# -> wMinWord8X16 2# 26#
  3451# -> wMinWord8X16 2# 27#
  3452# -> wMinWord8X16 2# 28#
  3453# -> wMinWord8X16 2# 29#
  3454# -> wMinWord8X16 2# 30#
  3455# -> wMinWord8X16 2# 31#
  3456# -> wMinWord8X16 3# 0#
  3457# -> wMinWord8X16 3# 1#
  3458# -> wMinWord8X16 3# 2#
  3459# -> wMinWord8X16 3# 3#
  3460# -> wMinWord8X16 3# 4#
  3461# -> wMinWord8X16 3# 5#
  3462# -> wMinWord8X16 3# 6#
  3463# -> wMinWord8X16 3# 7#
  3464# -> wMinWord8X16 3# 8#
  3465# -> wMinWord8X16 3# 9#
  3466# -> wMinWord8X16 3# 10#
  3467# -> wMinWord8X16 3# 11#
  3468# -> wMinWord8X16 3# 12#
  3469# -> wMinWord8X16 3# 13#
  3470# -> wMinWord8X16 3# 14#
  3471# -> wMinWord8X16 3# 15#
  3472# -> wMinWord8X16 3# 16#
  3473# -> wMinWord8X16 3# 17#
  3474# -> wMinWord8X16 3# 18#
  3475# -> wMinWord8X16 3# 19#
  3476# -> wMinWord8X16 3# 20#
  3477# -> wMinWord8X16 3# 21#
  3478# -> wMinWord8X16 3# 22#
  3479# -> wMinWord8X16 3# 23#
  3480# -> wMinWord8X16 3# 24#
  3481# -> wMinWord8X16 3# 25#
  3482# -> wMinWord8X16 3# 26#
  3483# -> wMinWord8X16 3# 27#
  3484# -> wMinWord8X16 3# 28#
  3485# -> wMinWord8X16 3# 29#
  3486# -> wMinWord8X16 3# 30#
  3487# -> wMinWord8X16 3# 31#
  3488# -> wMaxWord8X16 0# 0#
  3489# -> wMaxWord8X16 0# 1#
  3490# -> wMaxWord8X16 0# 2#
  3491# -> wMaxWord8X16 0# 3#
  3492# -> wMaxWord8X16 0# 4#
  3493# -> wMaxWord8X16 0# 5#
  3494# -> wMaxWord8X16 0# 6#
  3495# -> wMaxWord8X16 0# 7#
  3496# -> wMaxWord8X16 0# 8#
  3497# -> wMaxWord8X16 0# 9#
  3498# -> wMaxWord8X16 0# 10#
  3499# -> wMaxWord8X16 0# 11#
  3500# -> wMaxWord8X16 0# 12#
  3501# -> wMaxWord8X16 0# 13#
  3502# -> wMaxWord8X16 0# 14#
  3503# -> wMaxWord8X16 0# 15#
  3504# -> wMaxWord8X16 0# 16#
  3505# -> wMaxWord8X16 0# 17#
  3506# -> wMaxWord8X16 0# 18#
  3507# -> wMaxWord8X16 0# 19#
  3508# -> wMaxWord8X16 0# 20#
  3509# -> wMaxWord8X16 0# 21#
  3510# -> wMaxWord8X16 0# 22#
  3511# -> wMaxWord8X16 0# 23#
  3512# -> wMaxWord8X16 0# 24#
  3513# -> wMaxWord8X16 0# 25#
  3514# -> wMaxWord8X16 0# 26#
  3515# -> wMaxWord8X16 0# 27#
  3516# -> wMaxWord8X16 0# 28#
  3517# -> wMaxWord8X16 0# 29#
  3518# -> wMaxWord8X16 0# 30#
  3519# -> wMaxWord8X16 0# 31#
  3520# -> wMaxWord8X16 1# 0#
  3521# -> wMaxWord8X16 1# 1#
  3522# -> wMaxWord8X16 1# 2#
  3523# -> wMaxWord8X16 1# 3#
  3524# -> wMaxWord8X16 1# 4#
  3525# -> wMaxWord8X16 1# 5#
  3526# -> wMaxWord8X16 1# 6#
  3527# -> wMaxWord8X16 1# 7#
  3528# -> wMaxWord8X16 1# 8#
  3529# -> wMaxWord8X16 1# 9#
  3530# -> wMaxWord8X16 1# 10#
  3531# -> wMaxWord8X16 1# 11#
  3532# -> wMaxWord8X16 1# 12#
  3533# -> wMaxWord8X16 1# 13#
  3534# -> wMaxWord8X16 1# 14#
  3535# -> wMaxWord8X16 1# 15#
  3536# -> wMaxWord8X16 1# 16#
  3537# -> wMaxWord8X16 1# 17#
  3538# -> wMaxWord8X16 1# 18#
  3539# -> wMaxWord8X16 1# 19#
  3540# -> wMaxWord8X16 1# 20#
  3541# -> wMaxWord8X16 1# 21#
  3542# -> wMaxWord8X16 1# 22#
  3543# -> wMaxWord8X16 1# 23#
  3544# -> wMaxWord8X16 1# 24#
  3545# -> wMaxWord8X16 1# 25#
  3546# -> wMaxWord8X16 1# 26#
  3547# -> wMaxWord8X16 1# 27#
  3548# -> wMaxWord8X16 1# 28#
  3549# -> wMaxWord8X16 1# 29#
  3550# -> wMaxWord8X16 1# 30#
  3551# -> wMaxWord8X16 1# 31#
  3552# -> wMaxWord8X16 2# 0#
  3553# -> wMaxWord8X16 2# 1#
  3554# -> wMaxWord8X16 2# 2#
  3555# -> wMaxWord8X16 2# 3#
  3556# -> wMaxWord8X16 2# 4#
  3557# -> wMaxWord8X16 2# 5#
  3558# -> wMaxWord8X16 2# 6#
  3559# -> wMaxWord8X16 2# 7#
  3560# -> wMaxWord8X16 2# 8#
  3561# -> wMaxWord8X16 2# 9#
  3562# -> wMaxWord8X16 2# 10#
  3563# -> wMaxWord8X16 2# 11#
  3564# -> wMaxWord8X16 2# 12#
  3565# -> wMaxWord8X16 2# 13#
  3566# -> wMaxWord8X16 2# 14#
  3567# -> wMaxWord8X16 2# 15#
  3568# -> wMaxWord8X16 2# 16#
  3569# -> wMaxWord8X16 2# 17#
  3570# -> wMaxWord8X16 2# 18#
  3571# -> wMaxWord8X16 2# 19#
  3572# -> wMaxWord8X16 2# 20#
  3573# -> wMaxWord8X16 2# 21#
  3574# -> wMaxWord8X16 2# 22#
  3575# -> wMaxWord8X16 2# 23#
  3576# -> wMaxWord8X16 2# 24#
  3577# -> wMaxWord8X16 2# 25#
  3578# -> wMaxWord8X16 2# 26#
  3579# -> wMaxWord8X16 2# 27#
  3580# -> wMaxWord8X16 2# 28#
  3581# -> wMaxWord8X16 2# 29#
  3582# -> wMaxWord8X16 2# 30#
  3583# -> wMaxWord8X16 2# 31#
  3584# -> wMaxWord8X16 3# 0#
  3585# -> wMaxWord8X16 3# 1#
  3586# -> wMaxWord8X16 3# 2#
  3587# -> wMaxWord8X16 3# 3#
  3588# -> wMaxWord8X16 3# 4#
  3589# -> wMaxWord8X16 3# 5#
  3590# -> wMaxWord8X16 3# 6#
  3591# -> wMaxWord8X16 3# 7#
  3592# -> wMaxWord8X16 3# 8#
  3593# -> wMaxWord8X16 3# 9#
  3594# -> wMaxWord8X16 3# 10#
  3595# -> wMaxWord8X16 3# 11#
  3596# -> wMaxWord8X16 3# 12#
  3597# -> wMaxWord8X16 3# 13#
  3598# -> wMaxWord8X16 3# 14#
  3599# -> wMaxWord8X16 3# 15#
  3600# -> wMaxWord8X16 3# 16#
  3601# -> wMaxWord8X16 3# 17#
  3602# -> wMaxWord8X16 3# 18#
  3603# -> wMaxWord8X16 3# 19#
  3604# -> wMaxWord8X16 3# 20#
  3605# -> wMaxWord8X16 3# 21#
  3606# -> wMaxWord8X16 3# 22#
  3607# -> wMaxWord8X16 3# 23#
  3608# -> wMaxWord8X16 3# 24#
  3609# -> wMaxWord8X16 3# 25#
  3610# -> wMaxWord8X16 3# 26#
  3611# -> wMaxWord8X16 3# 27#
  3612# -> wMaxWord8X16 3# 28#
  3613# -> wMaxWord8X16 3# 29#
  3614# -> wMaxWord8X16 3# 30#
  3615# -> wMaxWord8X16 3# 31#
  3616# -> wMinWord8X32 0# 0#
  3617# -> wMinWord8X32 0# 1#
  3618# -> wMinWord8X32 0# 2#
  3619# -> wMinWord8X32 0# 3#
  3620# -> wMinWord8X32 0# 4#
  3621# -> wMinWord8X32 0# 5#
  3622# -> wMinWord8X32 0# 6#
  3623# -> wMinWord8X32 0# 7#
  3624# -> wMinWord8X32 0# 8#
  3625# -> wMinWord8X32 0# 9#
  3626# -> wMinWord8X32 0# 10#
  3627# -> wMinWord8X32 0# 11#
  3628# -> wMinWord8X32 0# 12#
  3629# -> wMinWord8X32 0# 13#
  3630# -> wMinWord8X32 0# 14#
  3631# -> wMinWord8X32 0# 15#
  3632# -> wMinWord8X32 0# 16#
  3633# -> wMinWord8X32 0# 17#
  3634# -> wMinWord8X32 0# 18#
  3635# -> wMinWord8X32 0# 19#
  3636# -> wMinWord8X32 0# 20#
  3637# -> wMinWord8X32 0# 21#
  3638# -> wMinWord8X32 0# 22#
  3639# -> wMinWord8X32 0# 23#
  3640# -> wMinWord8X32 0# 24#
  3641# -> wMinWord8X32 0# 25#
  3642# -> wMinWord8X32 0# 26#
  3643# -> wMinWord8X32 0# 27#
  3644# -> wMinWord8X32 0# 28#
  3645# -> wMinWord8X32 0# 29#
  3646# -> wMinWord8X32 0# 30#
  3647# -> wMinWord8X32 0# 31#
  3648# -> wMinWord8X32 0# 32#
  3649# -> wMinWord8X32 0# 33#
  3650# -> wMinWord8X32 0# 34#
  3651# -> wMinWord8X32 0# 35#
  3652# -> wMinWord8X32 0# 36#
  3653# -> wMinWord8X32 0# 37#
  3654# -> wMinWord8X32 0# 38#
  3655# -> wMinWord8X32 0# 39#
  3656# -> wMinWord8X32 0# 40#
  3657# -> wMinWord8X32 0# 41#
  3658# -> wMinWord8X32 0# 42#
  3659# -> wMinWord8X32 0# 43#
  3660# -> wMinWord8X32 0# 44#
  3661# -> wMinWord8X32 0# 45#
  3662# -> wMinWord8X32 0# 46#
  3663# -> wMinWord8X32 0# 47#
  3664# -> wMinWord8X32 0# 48#
  3665# -> wMinWord8X32 0# 49#
  3666# -> wMinWord8X32 0# 50#
  3667# -> wMinWord8X32 0# 51#
  3668# -> wMinWord8X32 0# 52#
  3669# -> wMinWord8X32 0# 53#
  3670# -> wMinWord8X32 0# 54#
  3671# -> wMinWord8X32 0# 55#
  3672# -> wMinWord8X32 0# 56#
  3673# -> wMinWord8X32 0# 57#
  3674# -> wMinWord8X32 0# 58#
  3675# -> wMinWord8X32 0# 59#
  3676# -> wMinWord8X32 0# 60#
  3677# -> wMinWord8X32 0# 61#
  3678# -> wMinWord8X32 0# 62#
  3679# -> wMinWord8X32 0# 63#
  3680# -> wMinWord8X32 1# 0#
  3681# -> wMinWord8X32 1# 1#
  3682# -> wMinWord8X32 1# 2#
  3683# -> wMinWord8X32 1# 3#
  3684# -> wMinWord8X32 1# 4#
  3685# -> wMinWord8X32 1# 5#
  3686# -> wMinWord8X32 1# 6#
  3687# -> wMinWord8X32 1# 7#
  3688# -> wMinWord8X32 1# 8#
  3689# -> wMinWord8X32 1# 9#
  3690# -> wMinWord8X32 1# 10#
  3691# -> wMinWord8X32 1# 11#
  3692# -> wMinWord8X32 1# 12#
  3693# -> wMinWord8X32 1# 13#
  3694# -> wMinWord8X32 1# 14#
  3695# -> wMinWord8X32 1# 15#
  3696# -> wMinWord8X32 1# 16#
  3697# -> wMinWord8X32 1# 17#
  3698# -> wMinWord8X32 1# 18#
  3699# -> wMinWord8X32 1# 19#
  3700# -> wMinWord8X32 1# 20#
  3701# -> wMinWord8X32 1# 21#
  3702# -> wMinWord8X32 1# 22#
  3703# -> wMinWord8X32 1# 23#
  3704# -> wMinWord8X32 1# 24#
  3705# -> wMinWord8X32 1# 25#
  3706# -> wMinWord8X32 1# 26#
  3707# -> wMinWord8X32 1# 27#
  3708# -> wMinWord8X32 1# 28#
  3709# -> wMinWord8X32 1# 29#
  3710# -> wMinWord8X32 1# 30#
  3711# -> wMinWord8X32 1# 31#
  3712# -> wMinWord8X32 1# 32#
  3713# -> wMinWord8X32 1# 33#
  3714# -> wMinWord8X32 1# 34#
  3715# -> wMinWord8X32 1# 35#
  3716# -> wMinWord8X32 1# 36#
  3717# -> wMinWord8X32 1# 37#
  3718# -> wMinWord8X32 1# 38#
  3719# -> wMinWord8X32 1# 39#
  3720# -> wMinWord8X32 1# 40#
  3721# -> wMinWord8X32 1# 41#
  3722# -> wMinWord8X32 1# 42#
  3723# -> wMinWord8X32 1# 43#
  3724# -> wMinWord8X32 1# 44#
  3725# -> wMinWord8X32 1# 45#
  3726# -> wMinWord8X32 1# 46#
  3727# -> wMinWord8X32 1# 47#
  3728# -> wMinWord8X32 1# 48#
  3729# -> wMinWord8X32 1# 49#
  3730# -> wMinWord8X32 1# 50#
  3731# -> wMinWord8X32 1# 51#
  3732# -> wMinWord8X32 1# 52#
  3733# -> wMinWord8X32 1# 53#
  3734# -> wMinWord8X32 1# 54#
  3735# -> wMinWord8X32 1# 55#
  3736# -> wMinWord8X32 1# 56#
  3737# -> wMinWord8X32 1# 57#
  3738# -> wMinWord8X32 1# 58#
  3739# -> wMinWord8X32 1# 59#
  3740# -> wMinWord8X32 1# 60#
  3741# -> wMinWord8X32 1# 61#
  3742# -> wMinWord8X32 1# 62#
  3743# -> wMinWord8X32 1# 63#
  3744# -> wMinWord8X32 2# 0#
  3745# -> wMinWord8X32 2# 1#
  3746# -> wMinWord8X32 2# 2#
  3747# -> wMinWord8X32 2# 3#
  3748# -> wMinWord8X32 2# 4#
  3749# -> wMinWord8X32 2# 5#
  3750# -> wMinWord8X32 2# 6#
  3751# -> wMinWord8X32 2# 7#
  3752# -> wMinWord8X32 2# 8#
  3753# -> wMinWord8X32 2# 9#
  3754# -> wMinWord8X32 2# 10#
  3755# -> wMinWord8X32 2# 11#
  3756# -> wMinWord8X32 2# 12#
  3757# -> wMinWord8X32 2# 13#
  3758# -> wMinWord8X32 2# 14#
  3759# -> wMinWord8X32 2# 15#
  3760# -> wMinWord8X32 2# 16#
  3761# -> wMinWord8X32 2# 17#
  3762# -> wMinWord8X32 2# 18#
  3763# -> wMinWord8X32 2# 19#
  3764# -> wMinWord8X32 2# 20#
  3765# -> wMinWord8X32 2# 21#
  3766# -> wMinWord8X32 2# 22#
  3767# -> wMinWord8X32 2# 23#
  3768# -> wMinWord8X32 2# 24#
  3769# -> wMinWord8X32 2# 25#
  3770# -> wMinWord8X32 2# 26#
  3771# -> wMinWord8X32 2# 27#
  3772# -> wMinWord8X32 2# 28#
  3773# -> wMinWord8X32 2# 29#
  3774# -> wMinWord8X32 2# 30#
  3775# -> wMinWord8X32 2# 31#
  3776# -> wMinWord8X32 2# 32#
  3777# -> wMinWord8X32 2# 33#
  3778# -> wMinWord8X32 2# 34#
  3779# -> wMinWord8X32 2# 35#
  3780# -> wMinWord8X32 2# 36#
  3781# -> wMinWord8X32 2# 37#
  3782# -> wMinWord8X32 2# 38#
  3783# -> wMinWord8X32 2# 39#
  3784# -> wMinWord8X32 2# 40#
  3785# -> wMinWord8X32 2# 41#
  3786# -> wMinWord8X32 2# 42#
  3787# -> wMinWord8X32 2# 43#
  3788# -> wMinWord8X32 2# 44#
  3789# -> wMinWord8X32 2# 45#
  3790# -> wMinWord8X32 2# 46#
  3791# -> wMinWord8X32 2# 47#
  3792# -> wMinWord8X32 2# 48#
  3793# -> wMinWord8X32 2# 49#
  3794# -> wMinWord8X32 2# 50#
  3795# -> wMinWord8X32 2# 51#
  3796# -> wMinWord8X32 2# 52#
  3797# -> wMinWord8X32 2# 53#
  3798# -> wMinWord8X32 2# 54#
  3799# -> wMinWord8X32 2# 55#
  3800# -> wMinWord8X32 2# 56#
  3801# -> wMinWord8X32 2# 57#
  3802# -> wMinWord8X32 2# 58#
  3803# -> wMinWord8X32 2# 59#
  3804# -> wMinWord8X32 2# 60#
  3805# -> wMinWord8X32 2# 61#
  3806# -> wMinWord8X32 2# 62#
  3807# -> wMinWord8X32 2# 63#
  3808# -> wMinWord8X32 3# 0#
  3809# -> wMinWord8X32 3# 1#
  3810# -> wMinWord8X32 3# 2#
  3811# -> wMinWord8X32 3# 3#
  3812# -> wMinWord8X32 3# 4#
  3813# -> wMinWord8X32 3# 5#
  3814# -> wMinWord8X32 3# 6#
  3815# -> wMinWord8X32 3# 7#
  3816# -> wMinWord8X32 3# 8#
  3817# -> wMinWord8X32 3# 9#
  3818# -> wMinWord8X32 3# 10#
  3819# -> wMinWord8X32 3# 11#
  3820# -> wMinWord8X32 3# 12#
  3821# -> wMinWord8X32 3# 13#
  3822# -> wMinWord8X32 3# 14#
  3823# -> wMinWord8X32 3# 15#
  3824# -> wMinWord8X32 3# 16#
  3825# -> wMinWord8X32 3# 17#
  3826# -> wMinWord8X32 3# 18#
  3827# -> wMinWord8X32 3# 19#
  3828# -> wMinWord8X32 3# 20#
  3829# -> wMinWord8X32 3# 21#
  3830# -> wMinWord8X32 3# 22#
  3831# -> wMinWord8X32 3# 23#
  3832# -> wMinWord8X32 3# 24#
  3833# -> wMinWord8X32 3# 25#
  3834# -> wMinWord8X32 3# 26#
  3835# -> wMinWord8X32 3# 27#
  3836# -> wMinWord8X32 3# 28#
  3837# -> wMinWord8X32 3# 29#
  3838# -> wMinWord8X32 3# 30#
  3839# -> wMinWord8X32 3# 31#
  3840# -> wMinWord8X32 3# 32#
  3841# -> wMinWord8X32 3# 33#
  3842# -> wMinWord8X32 3# 34#
  3843# -> wMinWord8X32 3# 35#
  3844# -> wMinWord8X32 3# 36#
  3845# -> wMinWord8X32 3# 37#
  3846# -> wMinWord8X32 3# 38#
  3847# -> wMinWord8X32 3# 39#
  3848# -> wMinWord8X32 3# 40#
  3849# -> wMinWord8X32 3# 41#
  3850# -> wMinWord8X32 3# 42#
  3851# -> wMinWord8X32 3# 43#
  3852# -> wMinWord8X32 3# 44#
  3853# -> wMinWord8X32 3# 45#
  3854# -> wMinWord8X32 3# 46#
  3855# -> wMinWord8X32 3# 47#
  3856# -> wMinWord8X32 3# 48#
  3857# -> wMinWord8X32 3# 49#
  3858# -> wMinWord8X32 3# 50#
  3859# -> wMinWord8X32 3# 51#
  3860# -> wMinWord8X32 3# 52#
  3861# -> wMinWord8X32 3# 53#
  3862# -> wMinWord8X32 3# 54#
  3863# -> wMinWord8X32 3# 55#
  3864# -> wMinWord8X32 3# 56#
  3865# -> wMinWord8X32 3# 57#
  3866# -> wMinWord8X32 3# 58#
  3867# -> wMinWord8X32 3# 59#
  3868# -> wMinWord8X32 3# 60#
  3869# -> wMinWord8X32 3# 61#
  3870# -> wMinWord8X32 3# 62#
  3871# -> wMinWord8X32 3# 63#
  3872# -> wMaxWord8X32 0# 0#
  3873# -> wMaxWord8X32 0# 1#
  3874# -> wMaxWord8X32 0# 2#
  3875# -> wMaxWord8X32 0# 3#
  3876# -> wMaxWord8X32 0# 4#
  3877# -> wMaxWord8X32 0# 5#
  3878# -> wMaxWord8X32 0# 6#
  3879# -> wMaxWord8X32 0# 7#
  3880# -> wMaxWord8X32 0# 8#
  3881# -> wMaxWord8X32 0# 9#
  3882# -> wMaxWord8X32 0# 10#
  3883# -> wMaxWord8X32 0# 11#
  3884# -> wMaxWord8X32 0# 12#
  3885# -> wMaxWord8X32 0# 13#
  3886# -> wMaxWord8X32 0# 14#
  3887# -> wMaxWord8X32 0# 15#
  3888# -> wMaxWord8X32 0# 16#
  3889# -> wMaxWord8X32 0# 17#
  3890# -> wMaxWord8X32 0# 18#
  3891# -> wMaxWord8X32 0# 19#
  3892# -> wMaxWord8X32 0# 20#
  3893# -> wMaxWord8X32 0# 21#
  3894# -> wMaxWord8X32 0# 22#
  3895# -> wMaxWord8X32 0# 23#
  3896# -> wMaxWord8X32 0# 24#
  3897# -> wMaxWord8X32 0# 25#
  3898# -> wMaxWord8X32 0# 26#
  3899# -> wMaxWord8X32 0# 27#
  3900# -> wMaxWord8X32 0# 28#
  3901# -> wMaxWord8X32 0# 29#
  3902# -> wMaxWord8X32 0# 30#
  3903# -> wMaxWord8X32 0# 31#
  3904# -> wMaxWord8X32 0# 32#
  3905# -> wMaxWord8X32 0# 33#
  3906# -> wMaxWord8X32 0# 34#
  3907# -> wMaxWord8X32 0# 35#
  3908# -> wMaxWord8X32 0# 36#
  3909# -> wMaxWord8X32 0# 37#
  3910# -> wMaxWord8X32 0# 38#
  3911# -> wMaxWord8X32 0# 39#
  3912# -> wMaxWord8X32 0# 40#
  3913# -> wMaxWord8X32 0# 41#
  3914# -> wMaxWord8X32 0# 42#
  3915# -> wMaxWord8X32 0# 43#
  3916# -> wMaxWord8X32 0# 44#
  3917# -> wMaxWord8X32 0# 45#
  3918# -> wMaxWord8X32 0# 46#
  3919# -> wMaxWord8X32 0# 47#
  3920# -> wMaxWord8X32 0# 48#
  3921# -> wMaxWord8X32 0# 49#
  3922# -> wMaxWord8X32 0# 50#
  3923# -> wMaxWord8X32 0# 51#
  3924# -> wMaxWord8X32 0# 52#
  3925# -> wMaxWord8X32 0# 53#
  3926# -> wMaxWord8X32 0# 54#
  3927# -> wMaxWord8X32 0# 55#
  3928# -> wMaxWord8X32 0# 56#
  3929# -> wMaxWord8X32 0# 57#
  3930# -> wMaxWord8X32 0# 58#
  3931# -> wMaxWord8X32 0# 59#
  3932# -> wMaxWord8X32 0# 60#
  3933# -> wMaxWord8X32 0# 61#
  3934# -> wMaxWord8X32 0# 62#
  3935# -> wMaxWord8X32 0# 63#
  3936# -> wMaxWord8X32 1# 0#
  3937# -> wMaxWord8X32 1# 1#
  3938# -> wMaxWord8X32 1# 2#
  3939# -> wMaxWord8X32 1# 3#
  3940# -> wMaxWord8X32 1# 4#
  3941# -> wMaxWord8X32 1# 5#
  3942# -> wMaxWord8X32 1# 6#
  3943# -> wMaxWord8X32 1# 7#
  3944# -> wMaxWord8X32 1# 8#
  3945# -> wMaxWord8X32 1# 9#
  3946# -> wMaxWord8X32 1# 10#
  3947# -> wMaxWord8X32 1# 11#
  3948# -> wMaxWord8X32 1# 12#
  3949# -> wMaxWord8X32 1# 13#
  3950# -> wMaxWord8X32 1# 14#
  3951# -> wMaxWord8X32 1# 15#
  3952# -> wMaxWord8X32 1# 16#
  3953# -> wMaxWord8X32 1# 17#
  3954# -> wMaxWord8X32 1# 18#
  3955# -> wMaxWord8X32 1# 19#
  3956# -> wMaxWord8X32 1# 20#
  3957# -> wMaxWord8X32 1# 21#
  3958# -> wMaxWord8X32 1# 22#
  3959# -> wMaxWord8X32 1# 23#
  3960# -> wMaxWord8X32 1# 24#
  3961# -> wMaxWord8X32 1# 25#
  3962# -> wMaxWord8X32 1# 26#
  3963# -> wMaxWord8X32 1# 27#
  3964# -> wMaxWord8X32 1# 28#
  3965# -> wMaxWord8X32 1# 29#
  3966# -> wMaxWord8X32 1# 30#
  3967# -> wMaxWord8X32 1# 31#
  3968# -> wMaxWord8X32 1# 32#
  3969# -> wMaxWord8X32 1# 33#
  3970# -> wMaxWord8X32 1# 34#
  3971# -> wMaxWord8X32 1# 35#
  3972# -> wMaxWord8X32 1# 36#
  3973# -> wMaxWord8X32 1# 37#
  3974# -> wMaxWord8X32 1# 38#
  3975# -> wMaxWord8X32 1# 39#
  3976# -> wMaxWord8X32 1# 40#
  3977# -> wMaxWord8X32 1# 41#
  3978# -> wMaxWord8X32 1# 42#
  3979# -> wMaxWord8X32 1# 43#
  3980# -> wMaxWord8X32 1# 44#
  3981# -> wMaxWord8X32 1# 45#
  3982# -> wMaxWord8X32 1# 46#
  3983# -> wMaxWord8X32 1# 47#
  3984# -> wMaxWord8X32 1# 48#
  3985# -> wMaxWord8X32 1# 49#
  3986# -> wMaxWord8X32 1# 50#
  3987# -> wMaxWord8X32 1# 51#
  3988# -> wMaxWord8X32 1# 52#
  3989# -> wMaxWord8X32 1# 53#
  3990# -> wMaxWord8X32 1# 54#
  3991# -> wMaxWord8X32 1# 55#
  3992# -> wMaxWord8X32 1# 56#
  3993# -> wMaxWord8X32 1# 57#
  3994# -> wMaxWord8X32 1# 58#
  3995# -> wMaxWord8X32 1# 59#
  3996# -> wMaxWord8X32 1# 60#
  3997# -> wMaxWord8X32 1# 61#
  3998# -> wMaxWord8X32 1# 62#
  3999# -> wMaxWord8X32 1# 63#
  4000# -> wMaxWord8X32 2# 0#
  4001# -> wMaxWord8X32 2# 1#
  4002# -> wMaxWord8X32 2# 2#
  4003# -> wMaxWord8X32 2# 3#
  4004# -> wMaxWord8X32 2# 4#
  4005# -> wMaxWord8X32 2# 5#
  4006# -> wMaxWord8X32 2# 6#
  4007# -> wMaxWord8X32 2# 7#
  4008# -> wMaxWord8X32 2# 8#
  4009# -> wMaxWord8X32 2# 9#
  4010# -> wMaxWord8X32 2# 10#
  4011# -> wMaxWord8X32 2# 11#
  4012# -> wMaxWord8X32 2# 12#
  4013# -> wMaxWord8X32 2# 13#
  4014# -> wMaxWord8X32 2# 14#
  4015# -> wMaxWord8X32 2# 15#
  4016# -> wMaxWord8X32 2# 16#
  4017# -> wMaxWord8X32 2# 17#
  4018# -> wMaxWord8X32 2# 18#
  4019# -> wMaxWord8X32 2# 19#
  4020# -> wMaxWord8X32 2# 20#
  4021# -> wMaxWord8X32 2# 21#
  4022# -> wMaxWord8X32 2# 22#
  4023# -> wMaxWord8X32 2# 23#
  4024# -> wMaxWord8X32 2# 24#
  4025# -> wMaxWord8X32 2# 25#
  4026# -> wMaxWord8X32 2# 26#
  4027# -> wMaxWord8X32 2# 27#
  4028# -> wMaxWord8X32 2# 28#
  4029# -> wMaxWord8X32 2# 29#
  4030# -> wMaxWord8X32 2# 30#
  4031# -> wMaxWord8X32 2# 31#
  4032# -> wMaxWord8X32 2# 32#
  4033# -> wMaxWord8X32 2# 33#
  4034# -> wMaxWord8X32 2# 34#
  4035# -> wMaxWord8X32 2# 35#
  4036# -> wMaxWord8X32 2# 36#
  4037# -> wMaxWord8X32 2# 37#
  4038# -> wMaxWord8X32 2# 38#
  4039# -> wMaxWord8X32 2# 39#
  4040# -> wMaxWord8X32 2# 40#
  4041# -> wMaxWord8X32 2# 41#
  4042# -> wMaxWord8X32 2# 42#
  4043# -> wMaxWord8X32 2# 43#
  4044# -> wMaxWord8X32 2# 44#
  4045# -> wMaxWord8X32 2# 45#
  4046# -> wMaxWord8X32 2# 46#
  4047# -> wMaxWord8X32 2# 47#
  4048# -> wMaxWord8X32 2# 48#
  4049# -> wMaxWord8X32 2# 49#
  4050# -> wMaxWord8X32 2# 50#
  4051# -> wMaxWord8X32 2# 51#
  4052# -> wMaxWord8X32 2# 52#
  4053# -> wMaxWord8X32 2# 53#
  4054# -> wMaxWord8X32 2# 54#
  4055# -> wMaxWord8X32 2# 55#
  4056# -> wMaxWord8X32 2# 56#
  4057# -> wMaxWord8X32 2# 57#
  4058# -> wMaxWord8X32 2# 58#
  4059# -> wMaxWord8X32 2# 59#
  4060# -> wMaxWord8X32 2# 60#
  4061# -> wMaxWord8X32 2# 61#
  4062# -> wMaxWord8X32 2# 62#
  4063# -> wMaxWord8X32 2# 63#
  4064# -> wMaxWord8X32 3# 0#
  4065# -> wMaxWord8X32 3# 1#
  4066# -> wMaxWord8X32 3# 2#
  4067# -> wMaxWord8X32 3# 3#
  4068# -> wMaxWord8X32 3# 4#
  4069# -> wMaxWord8X32 3# 5#
  4070# -> wMaxWord8X32 3# 6#
  4071# -> wMaxWord8X32 3# 7#
  4072# -> wMaxWord8X32 3# 8#
  4073# -> wMaxWord8X32 3# 9#
  4074# -> wMaxWord8X32 3# 10#
  4075# -> wMaxWord8X32 3# 11#
  4076# -> wMaxWord8X32 3# 12#
  4077# -> wMaxWord8X32 3# 13#
  4078# -> wMaxWord8X32 3# 14#
  4079# -> wMaxWord8X32 3# 15#
  4080# -> wMaxWord8X32 3# 16#
  4081# -> wMaxWord8X32 3# 17#
  4082# -> wMaxWord8X32 3# 18#
  4083# -> wMaxWord8X32 3# 19#
  4084# -> wMaxWord8X32 3# 20#
  4085# -> wMaxWord8X32 3# 21#
  4086# -> wMaxWord8X32 3# 22#
  4087# -> wMaxWord8X32 3# 23#
  4088# -> wMaxWord8X32 3# 24#
  4089# -> wMaxWord8X32 3# 25#
  4090# -> wMaxWord8X32 3# 26#
  4091# -> wMaxWord8X32 3# 27#
  4092# -> wMaxWord8X32 3# 28#
  4093# -> wMaxWord8X32 3# 29#
  4094# -> wMaxWord8X32 3# 30#
  4095# -> wMaxWord8X32 3# 31#
  4096# -> wMaxWord8X32 3# 32#
  4097# -> wMaxWord8X32 3# 33#
  4098# -> wMaxWord8X32 3# 34#
  4099# -> wMaxWord8X32 3# 35#
  4100# -> wMaxWord8X32 3# 36#
  4101# -> wMaxWord8X32 3# 37#
  4102# -> wMaxWord8X32 3# 38#
  4103# -> wMaxWord8X32 3# 39#
  4104# -> wMaxWord8X32 3# 40#
  4105# -> wMaxWord8X32 3# 41#
  4106# -> wMaxWord8X32 3# 42#
  4107# -> wMaxWord8X32 3# 43#
  4108# -> wMaxWord8X32 3# 44#
  4109# -> wMaxWord8X32 3# 45#
  4110# -> wMaxWord8X32 3# 46#
  4111# -> wMaxWord8X32 3# 47#
  4112# -> wMaxWord8X32 3# 48#
  4113# -> wMaxWord8X32 3# 49#
  4114# -> wMaxWord8X32 3# 50#
  4115# -> wMaxWord8X32 3# 51#
  4116# -> wMaxWord8X32 3# 52#
  4117# -> wMaxWord8X32 3# 53#
  4118# -> wMaxWord8X32 3# 54#
  4119# -> wMaxWord8X32 3# 55#
  4120# -> wMaxWord8X32 3# 56#
  4121# -> wMaxWord8X32 3# 57#
  4122# -> wMaxWord8X32 3# 58#
  4123# -> wMaxWord8X32 3# 59#
  4124# -> wMaxWord8X32 3# 60#
  4125# -> wMaxWord8X32 3# 61#
  4126# -> wMaxWord8X32 3# 62#
  4127# -> wMaxWord8X32 3# 63#
  4128# -> wMinWord8X64 0# 0#
  4129# -> wMinWord8X64 0# 1#
  4130# -> wMinWord8X64 0# 2#
  4131# -> wMinWord8X64 0# 3#
  4132# -> wMinWord8X64 0# 4#
  4133# -> wMinWord8X64 0# 5#
  4134# -> wMinWord8X64 0# 6#
  4135# -> wMinWord8X64 0# 7#
  4136# -> wMinWord8X64 0# 8#
  4137# -> wMinWord8X64 0# 9#
  4138# -> wMinWord8X64 0# 10#
  4139# -> wMinWord8X64 0# 11#
  4140# -> wMinWord8X64 0# 12#
  4141# -> wMinWord8X64 0# 13#
  4142# -> wMinWord8X64 0# 14#
  4143# -> wMinWord8X64 0# 15#
  4144# -> wMinWord8X64 0# 16#
  4145# -> wMinWord8X64 0# 17#
  4146# -> wMinWord8X64 0# 18#
  4147# -> wMinWord8X64 0# 19#
  4148# -> wMinWord8X64 0# 20#
  4149# -> wMinWord8X64 0# 21#
  4150# -> wMinWord8X64 0# 22#
  4151# -> wMinWord8X64 0# 23#
  4152# -> wMinWord8X64 0# 24#
  4153# -> wMinWord8X64 0# 25#
  4154# -> wMinWord8X64 0# 26#
  4155# -> wMinWord8X64 0# 27#
  4156# -> wMinWord8X64 0# 28#
  4157# -> wMinWord8X64 0# 29#
  4158# -> wMinWord8X64 0# 30#
  4159# -> wMinWord8X64 0# 31#
  4160# -> wMinWord8X64 0# 32#
  4161# -> wMinWord8X64 0# 33#
  4162# -> wMinWord8X64 0# 34#
  4163# -> wMinWord8X64 0# 35#
  4164# -> wMinWord8X64 0# 36#
  4165# -> wMinWord8X64 0# 37#
  4166# -> wMinWord8X64 0# 38#
  4167# -> wMinWord8X64 0# 39#
  4168# -> wMinWord8X64 0# 40#
  4169# -> wMinWord8X64 0# 41#
  4170# -> wMinWord8X64 0# 42#
  4171# -> wMinWord8X64 0# 43#
  4172# -> wMinWord8X64 0# 44#
  4173# -> wMinWord8X64 0# 45#
  4174# -> wMinWord8X64 0# 46#
  4175# -> wMinWord8X64 0# 47#
  4176# -> wMinWord8X64 0# 48#
  4177# -> wMinWord8X64 0# 49#
  4178# -> wMinWord8X64 0# 50#
  4179# -> wMinWord8X64 0# 51#
  4180# -> wMinWord8X64 0# 52#
  4181# -> wMinWord8X64 0# 53#
  4182# -> wMinWord8X64 0# 54#
  4183# -> wMinWord8X64 0# 55#
  4184# -> wMinWord8X64 0# 56#
  4185# -> wMinWord8X64 0# 57#
  4186# -> wMinWord8X64 0# 58#
  4187# -> wMinWord8X64 0# 59#
  4188# -> wMinWord8X64 0# 60#
  4189# -> wMinWord8X64 0# 61#
  4190# -> wMinWord8X64 0# 62#
  4191# -> wMinWord8X64 0# 63#
  4192# -> wMinWord8X64 0# 64#
  4193# -> wMinWord8X64 0# 65#
  4194# -> wMinWord8X64 0# 66#
  4195# -> wMinWord8X64 0# 67#
  4196# -> wMinWord8X64 0# 68#
  4197# -> wMinWord8X64 0# 69#
  4198# -> wMinWord8X64 0# 70#
  4199# -> wMinWord8X64 0# 71#
  4200# -> wMinWord8X64 0# 72#
  4201# -> wMinWord8X64 0# 73#
  4202# -> wMinWord8X64 0# 74#
  4203# -> wMinWord8X64 0# 75#
  4204# -> wMinWord8X64 0# 76#
  4205# -> wMinWord8X64 0# 77#
  4206# -> wMinWord8X64 0# 78#
  4207# -> wMinWord8X64 0# 79#
  4208# -> wMinWord8X64 0# 80#
  4209# -> wMinWord8X64 0# 81#
  4210# -> wMinWord8X64 0# 82#
  4211# -> wMinWord8X64 0# 83#
  4212# -> wMinWord8X64 0# 84#
  4213# -> wMinWord8X64 0# 85#
  4214# -> wMinWord8X64 0# 86#
  4215# -> wMinWord8X64 0# 87#
  4216# -> wMinWord8X64 0# 88#
  4217# -> wMinWord8X64 0# 89#
  4218# -> wMinWord8X64 0# 90#
  4219# -> wMinWord8X64 0# 91#
  4220# -> wMinWord8X64 0# 92#
  4221# -> wMinWord8X64 0# 93#
  4222# -> wMinWord8X64 0# 94#
  4223# -> wMinWord8X64 0# 95#
  4224# -> wMinWord8X64 0# 96#
  4225# -> wMinWord8X64 0# 97#
  4226# -> wMinWord8X64 0# 98#
  4227# -> wMinWord8X64 0# 99#
  4228# -> wMinWord8X64 0# 100#
  4229# -> wMinWord8X64 0# 101#
  4230# -> wMinWord8X64 0# 102#
  4231# -> wMinWord8X64 0# 103#
  4232# -> wMinWord8X64 0# 104#
  4233# -> wMinWord8X64 0# 105#
  4234# -> wMinWord8X64 0# 106#
  4235# -> wMinWord8X64 0# 107#
  4236# -> wMinWord8X64 0# 108#
  4237# -> wMinWord8X64 0# 109#
  4238# -> wMinWord8X64 0# 110#
  4239# -> wMinWord8X64 0# 111#
  4240# -> wMinWord8X64 0# 112#
  4241# -> wMinWord8X64 0# 113#
  4242# -> wMinWord8X64 0# 114#
  4243# -> wMinWord8X64 0# 115#
  4244# -> wMinWord8X64 0# 116#
  4245# -> wMinWord8X64 0# 117#
  4246# -> wMinWord8X64 0# 118#
  4247# -> wMinWord8X64 0# 119#
  4248# -> wMinWord8X64 0# 120#
  4249# -> wMinWord8X64 0# 121#
  4250# -> wMinWord8X64 0# 122#
  4251# -> wMinWord8X64 0# 123#
  4252# -> wMinWord8X64 0# 124#
  4253# -> wMinWord8X64 0# 125#
  4254# -> wMinWord8X64 0# 126#
  4255# -> wMinWord8X64 0# 127#
  4256# -> wMinWord8X64 1# 0#
  4257# -> wMinWord8X64 1# 1#
  4258# -> wMinWord8X64 1# 2#
  4259# -> wMinWord8X64 1# 3#
  4260# -> wMinWord8X64 1# 4#
  4261# -> wMinWord8X64 1# 5#
  4262# -> wMinWord8X64 1# 6#
  4263# -> wMinWord8X64 1# 7#
  4264# -> wMinWord8X64 1# 8#
  4265# -> wMinWord8X64 1# 9#
  4266# -> wMinWord8X64 1# 10#
  4267# -> wMinWord8X64 1# 11#
  4268# -> wMinWord8X64 1# 12#
  4269# -> wMinWord8X64 1# 13#
  4270# -> wMinWord8X64 1# 14#
  4271# -> wMinWord8X64 1# 15#
  4272# -> wMinWord8X64 1# 16#
  4273# -> wMinWord8X64 1# 17#
  4274# -> wMinWord8X64 1# 18#
  4275# -> wMinWord8X64 1# 19#
  4276# -> wMinWord8X64 1# 20#
  4277# -> wMinWord8X64 1# 21#
  4278# -> wMinWord8X64 1# 22#
  4279# -> wMinWord8X64 1# 23#
  4280# -> wMinWord8X64 1# 24#
  4281# -> wMinWord8X64 1# 25#
  4282# -> wMinWord8X64 1# 26#
  4283# -> wMinWord8X64 1# 27#
  4284# -> wMinWord8X64 1# 28#
  4285# -> wMinWord8X64 1# 29#
  4286# -> wMinWord8X64 1# 30#
  4287# -> wMinWord8X64 1# 31#
  4288# -> wMinWord8X64 1# 32#
  4289# -> wMinWord8X64 1# 33#
  4290# -> wMinWord8X64 1# 34#
  4291# -> wMinWord8X64 1# 35#
  4292# -> wMinWord8X64 1# 36#
  4293# -> wMinWord8X64 1# 37#
  4294# -> wMinWord8X64 1# 38#
  4295# -> wMinWord8X64 1# 39#
  4296# -> wMinWord8X64 1# 40#
  4297# -> wMinWord8X64 1# 41#
  4298# -> wMinWord8X64 1# 42#
  4299# -> wMinWord8X64 1# 43#
  4300# -> wMinWord8X64 1# 44#
  4301# -> wMinWord8X64 1# 45#
  4302# -> wMinWord8X64 1# 46#
  4303# -> wMinWord8X64 1# 47#
  4304# -> wMinWord8X64 1# 48#
  4305# -> wMinWord8X64 1# 49#
  4306# -> wMinWord8X64 1# 50#
  4307# -> wMinWord8X64 1# 51#
  4308# -> wMinWord8X64 1# 52#
  4309# -> wMinWord8X64 1# 53#
  4310# -> wMinWord8X64 1# 54#
  4311# -> wMinWord8X64 1# 55#
  4312# -> wMinWord8X64 1# 56#
  4313# -> wMinWord8X64 1# 57#
  4314# -> wMinWord8X64 1# 58#
  4315# -> wMinWord8X64 1# 59#
  4316# -> wMinWord8X64 1# 60#
  4317# -> wMinWord8X64 1# 61#
  4318# -> wMinWord8X64 1# 62#
  4319# -> wMinWord8X64 1# 63#
  4320# -> wMinWord8X64 1# 64#
  4321# -> wMinWord8X64 1# 65#
  4322# -> wMinWord8X64 1# 66#
  4323# -> wMinWord8X64 1# 67#
  4324# -> wMinWord8X64 1# 68#
  4325# -> wMinWord8X64 1# 69#
  4326# -> wMinWord8X64 1# 70#
  4327# -> wMinWord8X64 1# 71#
  4328# -> wMinWord8X64 1# 72#
  4329# -> wMinWord8X64 1# 73#
  4330# -> wMinWord8X64 1# 74#
  4331# -> wMinWord8X64 1# 75#
  4332# -> wMinWord8X64 1# 76#
  4333# -> wMinWord8X64 1# 77#
  4334# -> wMinWord8X64 1# 78#
  4335# -> wMinWord8X64 1# 79#
  4336# -> wMinWord8X64 1# 80#
  4337# -> wMinWord8X64 1# 81#
  4338# -> wMinWord8X64 1# 82#
  4339# -> wMinWord8X64 1# 83#
  4340# -> wMinWord8X64 1# 84#
  4341# -> wMinWord8X64 1# 85#
  4342# -> wMinWord8X64 1# 86#
  4343# -> wMinWord8X64 1# 87#
  4344# -> wMinWord8X64 1# 88#
  4345# -> wMinWord8X64 1# 89#
  4346# -> wMinWord8X64 1# 90#
  4347# -> wMinWord8X64 1# 91#
  4348# -> wMinWord8X64 1# 92#
  4349# -> wMinWord8X64 1# 93#
  4350# -> wMinWord8X64 1# 94#
  4351# -> wMinWord8X64 1# 95#
  4352# -> wMinWord8X64 1# 96#
  4353# -> wMinWord8X64 1# 97#
  4354# -> wMinWord8X64 1# 98#
  4355# -> wMinWord8X64 1# 99#
  4356# -> wMinWord8X64 1# 100#
  4357# -> wMinWord8X64 1# 101#
  4358# -> wMinWord8X64 1# 102#
  4359# -> wMinWord8X64 1# 103#
  4360# -> wMinWord8X64 1# 104#
  4361# -> wMinWord8X64 1# 105#
  4362# -> wMinWord8X64 1# 106#
  4363# -> wMinWord8X64 1# 107#
  4364# -> wMinWord8X64 1# 108#
  4365# -> wMinWord8X64 1# 109#
  4366# -> wMinWord8X64 1# 110#
  4367# -> wMinWord8X64 1# 111#
  4368# -> wMinWord8X64 1# 112#
  4369# -> wMinWord8X64 1# 113#
  4370# -> wMinWord8X64 1# 114#
  4371# -> wMinWord8X64 1# 115#
  4372# -> wMinWord8X64 1# 116#
  4373# -> wMinWord8X64 1# 117#
  4374# -> wMinWord8X64 1# 118#
  4375# -> wMinWord8X64 1# 119#
  4376# -> wMinWord8X64 1# 120#
  4377# -> wMinWord8X64 1# 121#
  4378# -> wMinWord8X64 1# 122#
  4379# -> wMinWord8X64 1# 123#
  4380# -> wMinWord8X64 1# 124#
  4381# -> wMinWord8X64 1# 125#
  4382# -> wMinWord8X64 1# 126#
  4383# -> wMinWord8X64 1# 127#
  4384# -> wMinWord8X64 2# 0#
  4385# -> wMinWord8X64 2# 1#
  4386# -> wMinWord8X64 2# 2#
  4387# -> wMinWord8X64 2# 3#
  4388# -> wMinWord8X64 2# 4#
  4389# -> wMinWord8X64 2# 5#
  4390# -> wMinWord8X64 2# 6#
  4391# -> wMinWord8X64 2# 7#
  4392# -> wMinWord8X64 2# 8#
  4393# -> wMinWord8X64 2# 9#
  4394# -> wMinWord8X64 2# 10#
  4395# -> wMinWord8X64 2# 11#
  4396# -> wMinWord8X64 2# 12#
  4397# -> wMinWord8X64 2# 13#
  4398# -> wMinWord8X64 2# 14#
  4399# -> wMinWord8X64 2# 15#
  4400# -> wMinWord8X64 2# 16#
  4401# -> wMinWord8X64 2# 17#
  4402# -> wMinWord8X64 2# 18#
  4403# -> wMinWord8X64 2# 19#
  4404# -> wMinWord8X64 2# 20#
  4405# -> wMinWord8X64 2# 21#
  4406# -> wMinWord8X64 2# 22#
  4407# -> wMinWord8X64 2# 23#
  4408# -> wMinWord8X64 2# 24#
  4409# -> wMinWord8X64 2# 25#
  4410# -> wMinWord8X64 2# 26#
  4411# -> wMinWord8X64 2# 27#
  4412# -> wMinWord8X64 2# 28#
  4413# -> wMinWord8X64 2# 29#
  4414# -> wMinWord8X64 2# 30#
  4415# -> wMinWord8X64 2# 31#
  4416# -> wMinWord8X64 2# 32#
  4417# -> wMinWord8X64 2# 33#
  4418# -> wMinWord8X64 2# 34#
  4419# -> wMinWord8X64 2# 35#
  4420# -> wMinWord8X64 2# 36#
  4421# -> wMinWord8X64 2# 37#
  4422# -> wMinWord8X64 2# 38#
  4423# -> wMinWord8X64 2# 39#
  4424# -> wMinWord8X64 2# 40#
  4425# -> wMinWord8X64 2# 41#
  4426# -> wMinWord8X64 2# 42#
  4427# -> wMinWord8X64 2# 43#
  4428# -> wMinWord8X64 2# 44#
  4429# -> wMinWord8X64 2# 45#
  4430# -> wMinWord8X64 2# 46#
  4431# -> wMinWord8X64 2# 47#
  4432# -> wMinWord8X64 2# 48#
  4433# -> wMinWord8X64 2# 49#
  4434# -> wMinWord8X64 2# 50#
  4435# -> wMinWord8X64 2# 51#
  4436# -> wMinWord8X64 2# 52#
  4437# -> wMinWord8X64 2# 53#
  4438# -> wMinWord8X64 2# 54#
  4439# -> wMinWord8X64 2# 55#
  4440# -> wMinWord8X64 2# 56#
  4441# -> wMinWord8X64 2# 57#
  4442# -> wMinWord8X64 2# 58#
  4443# -> wMinWord8X64 2# 59#
  4444# -> wMinWord8X64 2# 60#
  4445# -> wMinWord8X64 2# 61#
  4446# -> wMinWord8X64 2# 62#
  4447# -> wMinWord8X64 2# 63#
  4448# -> wMinWord8X64 2# 64#
  4449# -> wMinWord8X64 2# 65#
  4450# -> wMinWord8X64 2# 66#
  4451# -> wMinWord8X64 2# 67#
  4452# -> wMinWord8X64 2# 68#
  4453# -> wMinWord8X64 2# 69#
  4454# -> wMinWord8X64 2# 70#
  4455# -> wMinWord8X64 2# 71#
  4456# -> wMinWord8X64 2# 72#
  4457# -> wMinWord8X64 2# 73#
  4458# -> wMinWord8X64 2# 74#
  4459# -> wMinWord8X64 2# 75#
  4460# -> wMinWord8X64 2# 76#
  4461# -> wMinWord8X64 2# 77#
  4462# -> wMinWord8X64 2# 78#
  4463# -> wMinWord8X64 2# 79#
  4464# -> wMinWord8X64 2# 80#
  4465# -> wMinWord8X64 2# 81#
  4466# -> wMinWord8X64 2# 82#
  4467# -> wMinWord8X64 2# 83#
  4468# -> wMinWord8X64 2# 84#
  4469# -> wMinWord8X64 2# 85#
  4470# -> wMinWord8X64 2# 86#
  4471# -> wMinWord8X64 2# 87#
  4472# -> wMinWord8X64 2# 88#
  4473# -> wMinWord8X64 2# 89#
  4474# -> wMinWord8X64 2# 90#
  4475# -> wMinWord8X64 2# 91#
  4476# -> wMinWord8X64 2# 92#
  4477# -> wMinWord8X64 2# 93#
  4478# -> wMinWord8X64 2# 94#
  4479# -> wMinWord8X64 2# 95#
  4480# -> wMinWord8X64 2# 96#
  4481# -> wMinWord8X64 2# 97#
  4482# -> wMinWord8X64 2# 98#
  4483# -> wMinWord8X64 2# 99#
  4484# -> wMinWord8X64 2# 100#
  4485# -> wMinWord8X64 2# 101#
  4486# -> wMinWord8X64 2# 102#
  4487# -> wMinWord8X64 2# 103#
  4488# -> wMinWord8X64 2# 104#
  4489# -> wMinWord8X64 2# 105#
  4490# -> wMinWord8X64 2# 106#
  4491# -> wMinWord8X64 2# 107#
  4492# -> wMinWord8X64 2# 108#
  4493# -> wMinWord8X64 2# 109#
  4494# -> wMinWord8X64 2# 110#
  4495# -> wMinWord8X64 2# 111#
  4496# -> wMinWord8X64 2# 112#
  4497# -> wMinWord8X64 2# 113#
  4498# -> wMinWord8X64 2# 114#
  4499# -> wMinWord8X64 2# 115#
  4500# -> wMinWord8X64 2# 116#
  4501# -> wMinWord8X64 2# 117#
  4502# -> wMinWord8X64 2# 118#
  4503# -> wMinWord8X64 2# 119#
  4504# -> wMinWord8X64 2# 120#
  4505# -> wMinWord8X64 2# 121#
  4506# -> wMinWord8X64 2# 122#
  4507# -> wMinWord8X64 2# 123#
  4508# -> wMinWord8X64 2# 124#
  4509# -> wMinWord8X64 2# 125#
  4510# -> wMinWord8X64 2# 126#
  4511# -> wMinWord8X64 2# 127#
  4512# -> wMinWord8X64 3# 0#
  4513# -> wMinWord8X64 3# 1#
  4514# -> wMinWord8X64 3# 2#
  4515# -> wMinWord8X64 3# 3#
  4516# -> wMinWord8X64 3# 4#
  4517# -> wMinWord8X64 3# 5#
  4518# -> wMinWord8X64 3# 6#
  4519# -> wMinWord8X64 3# 7#
  4520# -> wMinWord8X64 3# 8#
  4521# -> wMinWord8X64 3# 9#
  4522# -> wMinWord8X64 3# 10#
  4523# -> wMinWord8X64 3# 11#
  4524# -> wMinWord8X64 3# 12#
  4525# -> wMinWord8X64 3# 13#
  4526# -> wMinWord8X64 3# 14#
  4527# -> wMinWord8X64 3# 15#
  4528# -> wMinWord8X64 3# 16#
  4529# -> wMinWord8X64 3# 17#
  4530# -> wMinWord8X64 3# 18#
  4531# -> wMinWord8X64 3# 19#
  4532# -> wMinWord8X64 3# 20#
  4533# -> wMinWord8X64 3# 21#
  4534# -> wMinWord8X64 3# 22#
  4535# -> wMinWord8X64 3# 23#
  4536# -> wMinWord8X64 3# 24#
  4537# -> wMinWord8X64 3# 25#
  4538# -> wMinWord8X64 3# 26#
  4539# -> wMinWord8X64 3# 27#
  4540# -> wMinWord8X64 3# 28#
  4541# -> wMinWord8X64 3# 29#
  4542# -> wMinWord8X64 3# 30#
  4543# -> wMinWord8X64 3# 31#
  4544# -> wMinWord8X64 3# 32#
  4545# -> wMinWord8X64 3# 33#
  4546# -> wMinWord8X64 3# 34#
  4547# -> wMinWord8X64 3# 35#
  4548# -> wMinWord8X64 3# 36#
  4549# -> wMinWord8X64 3# 37#
  4550# -> wMinWord8X64 3# 38#
  4551# -> wMinWord8X64 3# 39#
  4552# -> wMinWord8X64 3# 40#
  4553# -> wMinWord8X64 3# 41#
  4554# -> wMinWord8X64 3# 42#
  4555# -> wMinWord8X64 3# 43#
  4556# -> wMinWord8X64 3# 44#
  4557# -> wMinWord8X64 3# 45#
  4558# -> wMinWord8X64 3# 46#
  4559# -> wMinWord8X64 3# 47#
  4560# -> wMinWord8X64 3# 48#
  4561# -> wMinWord8X64 3# 49#
  4562# -> wMinWord8X64 3# 50#
  4563# -> wMinWord8X64 3# 51#
  4564# -> wMinWord8X64 3# 52#
  4565# -> wMinWord8X64 3# 53#
  4566# -> wMinWord8X64 3# 54#
  4567# -> wMinWord8X64 3# 55#
  4568# -> wMinWord8X64 3# 56#
  4569# -> wMinWord8X64 3# 57#
  4570# -> wMinWord8X64 3# 58#
  4571# -> wMinWord8X64 3# 59#
  4572# -> wMinWord8X64 3# 60#
  4573# -> wMinWord8X64 3# 61#
  4574# -> wMinWord8X64 3# 62#
  4575# -> wMinWord8X64 3# 63#
  4576# -> wMinWord8X64 3# 64#
  4577# -> wMinWord8X64 3# 65#
  4578# -> wMinWord8X64 3# 66#
  4579# -> wMinWord8X64 3# 67#
  4580# -> wMinWord8X64 3# 68#
  4581# -> wMinWord8X64 3# 69#
  4582# -> wMinWord8X64 3# 70#
  4583# -> wMinWord8X64 3# 71#
  4584# -> wMinWord8X64 3# 72#
  4585# -> wMinWord8X64 3# 73#
  4586# -> wMinWord8X64 3# 74#
  4587# -> wMinWord8X64 3# 75#
  4588# -> wMinWord8X64 3# 76#
  4589# -> wMinWord8X64 3# 77#
  4590# -> wMinWord8X64 3# 78#
  4591# -> wMinWord8X64 3# 79#
  4592# -> wMinWord8X64 3# 80#
  4593# -> wMinWord8X64 3# 81#
  4594# -> wMinWord8X64 3# 82#
  4595# -> wMinWord8X64 3# 83#
  4596# -> wMinWord8X64 3# 84#
  4597# -> wMinWord8X64 3# 85#
  4598# -> wMinWord8X64 3# 86#
  4599# -> wMinWord8X64 3# 87#
  4600# -> wMinWord8X64 3# 88#
  4601# -> wMinWord8X64 3# 89#
  4602# -> wMinWord8X64 3# 90#
  4603# -> wMinWord8X64 3# 91#
  4604# -> wMinWord8X64 3# 92#
  4605# -> wMinWord8X64 3# 93#
  4606# -> wMinWord8X64 3# 94#
  4607# -> wMinWord8X64 3# 95#
  4608# -> wMinWord8X64 3# 96#
  4609# -> wMinWord8X64 3# 97#
  4610# -> wMinWord8X64 3# 98#
  4611# -> wMinWord8X64 3# 99#
  4612# -> wMinWord8X64 3# 100#
  4613# -> wMinWord8X64 3# 101#
  4614# -> wMinWord8X64 3# 102#
  4615# -> wMinWord8X64 3# 103#
  4616# -> wMinWord8X64 3# 104#
  4617# -> wMinWord8X64 3# 105#
  4618# -> wMinWord8X64 3# 106#
  4619# -> wMinWord8X64 3# 107#
  4620# -> wMinWord8X64 3# 108#
  4621# -> wMinWord8X64 3# 109#
  4622# -> wMinWord8X64 3# 110#
  4623# -> wMinWord8X64 3# 111#
  4624# -> wMinWord8X64 3# 112#
  4625# -> wMinWord8X64 3# 113#
  4626# -> wMinWord8X64 3# 114#
  4627# -> wMinWord8X64 3# 115#
  4628# -> wMinWord8X64 3# 116#
  4629# -> wMinWord8X64 3# 117#
  4630# -> wMinWord8X64 3# 118#
  4631# -> wMinWord8X64 3# 119#
  4632# -> wMinWord8X64 3# 120#
  4633# -> wMinWord8X64 3# 121#
  4634# -> wMinWord8X64 3# 122#
  4635# -> wMinWord8X64 3# 123#
  4636# -> wMinWord8X64 3# 124#
  4637# -> wMinWord8X64 3# 125#
  4638# -> wMinWord8X64 3# 126#
  4639# -> wMinWord8X64 3# 127#
  4640# -> wMaxWord8X64 0# 0#
  4641# -> wMaxWord8X64 0# 1#
  4642# -> wMaxWord8X64 0# 2#
  4643# -> wMaxWord8X64 0# 3#
  4644# -> wMaxWord8X64 0# 4#
  4645# -> wMaxWord8X64 0# 5#
  4646# -> wMaxWord8X64 0# 6#
  4647# -> wMaxWord8X64 0# 7#
  4648# -> wMaxWord8X64 0# 8#
  4649# -> wMaxWord8X64 0# 9#
  4650# -> wMaxWord8X64 0# 10#
  4651# -> wMaxWord8X64 0# 11#
  4652# -> wMaxWord8X64 0# 12#
  4653# -> wMaxWord8X64 0# 13#
  4654# -> wMaxWord8X64 0# 14#
  4655# -> wMaxWord8X64 0# 15#
  4656# -> wMaxWord8X64 0# 16#
  4657# -> wMaxWord8X64 0# 17#
  4658# -> wMaxWord8X64 0# 18#
  4659# -> wMaxWord8X64 0# 19#
  4660# -> wMaxWord8X64 0# 20#
  4661# -> wMaxWord8X64 0# 21#
  4662# -> wMaxWord8X64 0# 22#
  4663# -> wMaxWord8X64 0# 23#
  4664# -> wMaxWord8X64 0# 24#
  4665# -> wMaxWord8X64 0# 25#
  4666# -> wMaxWord8X64 0# 26#
  4667# -> wMaxWord8X64 0# 27#
  4668# -> wMaxWord8X64 0# 28#
  4669# -> wMaxWord8X64 0# 29#
  4670# -> wMaxWord8X64 0# 30#
  4671# -> wMaxWord8X64 0# 31#
  4672# -> wMaxWord8X64 0# 32#
  4673# -> wMaxWord8X64 0# 33#
  4674# -> wMaxWord8X64 0# 34#
  4675# -> wMaxWord8X64 0# 35#
  4676# -> wMaxWord8X64 0# 36#
  4677# -> wMaxWord8X64 0# 37#
  4678# -> wMaxWord8X64 0# 38#
  4679# -> wMaxWord8X64 0# 39#
  4680# -> wMaxWord8X64 0# 40#
  4681# -> wMaxWord8X64 0# 41#
  4682# -> wMaxWord8X64 0# 42#
  4683# -> wMaxWord8X64 0# 43#
  4684# -> wMaxWord8X64 0# 44#
  4685# -> wMaxWord8X64 0# 45#
  4686# -> wMaxWord8X64 0# 46#
  4687# -> wMaxWord8X64 0# 47#
  4688# -> wMaxWord8X64 0# 48#
  4689# -> wMaxWord8X64 0# 49#
  4690# -> wMaxWord8X64 0# 50#
  4691# -> wMaxWord8X64 0# 51#
  4692# -> wMaxWord8X64 0# 52#
  4693# -> wMaxWord8X64 0# 53#
  4694# -> wMaxWord8X64 0# 54#
  4695# -> wMaxWord8X64 0# 55#
  4696# -> wMaxWord8X64 0# 56#
  4697# -> wMaxWord8X64 0# 57#
  4698# -> wMaxWord8X64 0# 58#
  4699# -> wMaxWord8X64 0# 59#
  4700# -> wMaxWord8X64 0# 60#
  4701# -> wMaxWord8X64 0# 61#
  4702# -> wMaxWord8X64 0# 62#
  4703# -> wMaxWord8X64 0# 63#
  4704# -> wMaxWord8X64 0# 64#
  4705# -> wMaxWord8X64 0# 65#
  4706# -> wMaxWord8X64 0# 66#
  4707# -> wMaxWord8X64 0# 67#
  4708# -> wMaxWord8X64 0# 68#
  4709# -> wMaxWord8X64 0# 69#
  4710# -> wMaxWord8X64 0# 70#
  4711# -> wMaxWord8X64 0# 71#
  4712# -> wMaxWord8X64 0# 72#
  4713# -> wMaxWord8X64 0# 73#
  4714# -> wMaxWord8X64 0# 74#
  4715# -> wMaxWord8X64 0# 75#
  4716# -> wMaxWord8X64 0# 76#
  4717# -> wMaxWord8X64 0# 77#
  4718# -> wMaxWord8X64 0# 78#
  4719# -> wMaxWord8X64 0# 79#
  4720# -> wMaxWord8X64 0# 80#
  4721# -> wMaxWord8X64 0# 81#
  4722# -> wMaxWord8X64 0# 82#
  4723# -> wMaxWord8X64 0# 83#
  4724# -> wMaxWord8X64 0# 84#
  4725# -> wMaxWord8X64 0# 85#
  4726# -> wMaxWord8X64 0# 86#
  4727# -> wMaxWord8X64 0# 87#
  4728# -> wMaxWord8X64 0# 88#
  4729# -> wMaxWord8X64 0# 89#
  4730# -> wMaxWord8X64 0# 90#
  4731# -> wMaxWord8X64 0# 91#
  4732# -> wMaxWord8X64 0# 92#
  4733# -> wMaxWord8X64 0# 93#
  4734# -> wMaxWord8X64 0# 94#
  4735# -> wMaxWord8X64 0# 95#
  4736# -> wMaxWord8X64 0# 96#
  4737# -> wMaxWord8X64 0# 97#
  4738# -> wMaxWord8X64 0# 98#
  4739# -> wMaxWord8X64 0# 99#
  4740# -> wMaxWord8X64 0# 100#
  4741# -> wMaxWord8X64 0# 101#
  4742# -> wMaxWord8X64 0# 102#
  4743# -> wMaxWord8X64 0# 103#
  4744# -> wMaxWord8X64 0# 104#
  4745# -> wMaxWord8X64 0# 105#
  4746# -> wMaxWord8X64 0# 106#
  4747# -> wMaxWord8X64 0# 107#
  4748# -> wMaxWord8X64 0# 108#
  4749# -> wMaxWord8X64 0# 109#
  4750# -> wMaxWord8X64 0# 110#
  4751# -> wMaxWord8X64 0# 111#
  4752# -> wMaxWord8X64 0# 112#
  4753# -> wMaxWord8X64 0# 113#
  4754# -> wMaxWord8X64 0# 114#
  4755# -> wMaxWord8X64 0# 115#
  4756# -> wMaxWord8X64 0# 116#
  4757# -> wMaxWord8X64 0# 117#
  4758# -> wMaxWord8X64 0# 118#
  4759# -> wMaxWord8X64 0# 119#
  4760# -> wMaxWord8X64 0# 120#
  4761# -> wMaxWord8X64 0# 121#
  4762# -> wMaxWord8X64 0# 122#
  4763# -> wMaxWord8X64 0# 123#
  4764# -> wMaxWord8X64 0# 124#
  4765# -> wMaxWord8X64 0# 125#
  4766# -> wMaxWord8X64 0# 126#
  4767# -> wMaxWord8X64 0# 127#
  4768# -> wMaxWord8X64 1# 0#
  4769# -> wMaxWord8X64 1# 1#
  4770# -> wMaxWord8X64 1# 2#
  4771# -> wMaxWord8X64 1# 3#
  4772# -> wMaxWord8X64 1# 4#
  4773# -> wMaxWord8X64 1# 5#
  4774# -> wMaxWord8X64 1# 6#
  4775# -> wMaxWord8X64 1# 7#
  4776# -> wMaxWord8X64 1# 8#
  4777# -> wMaxWord8X64 1# 9#
  4778# -> wMaxWord8X64 1# 10#
  4779# -> wMaxWord8X64 1# 11#
  4780# -> wMaxWord8X64 1# 12#
  4781# -> wMaxWord8X64 1# 13#
  4782# -> wMaxWord8X64 1# 14#
  4783# -> wMaxWord8X64 1# 15#
  4784# -> wMaxWord8X64 1# 16#
  4785# -> wMaxWord8X64 1# 17#
  4786# -> wMaxWord8X64 1# 18#
  4787# -> wMaxWord8X64 1# 19#
  4788# -> wMaxWord8X64 1# 20#
  4789# -> wMaxWord8X64 1# 21#
  4790# -> wMaxWord8X64 1# 22#
  4791# -> wMaxWord8X64 1# 23#
  4792# -> wMaxWord8X64 1# 24#
  4793# -> wMaxWord8X64 1# 25#
  4794# -> wMaxWord8X64 1# 26#
  4795# -> wMaxWord8X64 1# 27#
  4796# -> wMaxWord8X64 1# 28#
  4797# -> wMaxWord8X64 1# 29#
  4798# -> wMaxWord8X64 1# 30#
  4799# -> wMaxWord8X64 1# 31#
  4800# -> wMaxWord8X64 1# 32#
  4801# -> wMaxWord8X64 1# 33#
  4802# -> wMaxWord8X64 1# 34#
  4803# -> wMaxWord8X64 1# 35#
  4804# -> wMaxWord8X64 1# 36#
  4805# -> wMaxWord8X64 1# 37#
  4806# -> wMaxWord8X64 1# 38#
  4807# -> wMaxWord8X64 1# 39#
  4808# -> wMaxWord8X64 1# 40#
  4809# -> wMaxWord8X64 1# 41#
  4810# -> wMaxWord8X64 1# 42#
  4811# -> wMaxWord8X64 1# 43#
  4812# -> wMaxWord8X64 1# 44#
  4813# -> wMaxWord8X64 1# 45#
  4814# -> wMaxWord8X64 1# 46#
  4815# -> wMaxWord8X64 1# 47#
  4816# -> wMaxWord8X64 1# 48#
  4817# -> wMaxWord8X64 1# 49#
  4818# -> wMaxWord8X64 1# 50#
  4819# -> wMaxWord8X64 1# 51#
  4820# -> wMaxWord8X64 1# 52#
  4821# -> wMaxWord8X64 1# 53#
  4822# -> wMaxWord8X64 1# 54#
  4823# -> wMaxWord8X64 1# 55#
  4824# -> wMaxWord8X64 1# 56#
  4825# -> wMaxWord8X64 1# 57#
  4826# -> wMaxWord8X64 1# 58#
  4827# -> wMaxWord8X64 1# 59#
  4828# -> wMaxWord8X64 1# 60#
  4829# -> wMaxWord8X64 1# 61#
  4830# -> wMaxWord8X64 1# 62#
  4831# -> wMaxWord8X64 1# 63#
  4832# -> wMaxWord8X64 1# 64#
  4833# -> wMaxWord8X64 1# 65#
  4834# -> wMaxWord8X64 1# 66#
  4835# -> wMaxWord8X64 1# 67#
  4836# -> wMaxWord8X64 1# 68#
  4837# -> wMaxWord8X64 1# 69#
  4838# -> wMaxWord8X64 1# 70#
  4839# -> wMaxWord8X64 1# 71#
  4840# -> wMaxWord8X64 1# 72#
  4841# -> wMaxWord8X64 1# 73#
  4842# -> wMaxWord8X64 1# 74#
  4843# -> wMaxWord8X64 1# 75#
  4844# -> wMaxWord8X64 1# 76#
  4845# -> wMaxWord8X64 1# 77#
  4846# -> wMaxWord8X64 1# 78#
  4847# -> wMaxWord8X64 1# 79#
  4848# -> wMaxWord8X64 1# 80#
  4849# -> wMaxWord8X64 1# 81#
  4850# -> wMaxWord8X64 1# 82#
  4851# -> wMaxWord8X64 1# 83#
  4852# -> wMaxWord8X64 1# 84#
  4853# -> wMaxWord8X64 1# 85#
  4854# -> wMaxWord8X64 1# 86#
  4855# -> wMaxWord8X64 1# 87#
  4856# -> wMaxWord8X64 1# 88#
  4857# -> wMaxWord8X64 1# 89#
  4858# -> wMaxWord8X64 1# 90#
  4859# -> wMaxWord8X64 1# 91#
  4860# -> wMaxWord8X64 1# 92#
  4861# -> wMaxWord8X64 1# 93#
  4862# -> wMaxWord8X64 1# 94#
  4863# -> wMaxWord8X64 1# 95#
  4864# -> wMaxWord8X64 1# 96#
  4865# -> wMaxWord8X64 1# 97#
  4866# -> wMaxWord8X64 1# 98#
  4867# -> wMaxWord8X64 1# 99#
  4868# -> wMaxWord8X64 1# 100#
  4869# -> wMaxWord8X64 1# 101#
  4870# -> wMaxWord8X64 1# 102#
  4871# -> wMaxWord8X64 1# 103#
  4872# -> wMaxWord8X64 1# 104#
  4873# -> wMaxWord8X64 1# 105#
  4874# -> wMaxWord8X64 1# 106#
  4875# -> wMaxWord8X64 1# 107#
  4876# -> wMaxWord8X64 1# 108#
  4877# -> wMaxWord8X64 1# 109#
  4878# -> wMaxWord8X64 1# 110#
  4879# -> wMaxWord8X64 1# 111#
  4880# -> wMaxWord8X64 1# 112#
  4881# -> wMaxWord8X64 1# 113#
  4882# -> wMaxWord8X64 1# 114#
  4883# -> wMaxWord8X64 1# 115#
  4884# -> wMaxWord8X64 1# 116#
  4885# -> wMaxWord8X64 1# 117#
  4886# -> wMaxWord8X64 1# 118#
  4887# -> wMaxWord8X64 1# 119#
  4888# -> wMaxWord8X64 1# 120#
  4889# -> wMaxWord8X64 1# 121#
  4890# -> wMaxWord8X64 1# 122#
  4891# -> wMaxWord8X64 1# 123#
  4892# -> wMaxWord8X64 1# 124#
  4893# -> wMaxWord8X64 1# 125#
  4894# -> wMaxWord8X64 1# 126#
  4895# -> wMaxWord8X64 1# 127#
  4896# -> wMaxWord8X64 2# 0#
  4897# -> wMaxWord8X64 2# 1#
  4898# -> wMaxWord8X64 2# 2#
  4899# -> wMaxWord8X64 2# 3#
  4900# -> wMaxWord8X64 2# 4#
  4901# -> wMaxWord8X64 2# 5#
  4902# -> wMaxWord8X64 2# 6#
  4903# -> wMaxWord8X64 2# 7#
  4904# -> wMaxWord8X64 2# 8#
  4905# -> wMaxWord8X64 2# 9#
  4906# -> wMaxWord8X64 2# 10#
  4907# -> wMaxWord8X64 2# 11#
  4908# -> wMaxWord8X64 2# 12#
  4909# -> wMaxWord8X64 2# 13#
  4910# -> wMaxWord8X64 2# 14#
  4911# -> wMaxWord8X64 2# 15#
  4912# -> wMaxWord8X64 2# 16#
  4913# -> wMaxWord8X64 2# 17#
  4914# -> wMaxWord8X64 2# 18#
  4915# -> wMaxWord8X64 2# 19#
  4916# -> wMaxWord8X64 2# 20#
  4917# -> wMaxWord8X64 2# 21#
  4918# -> wMaxWord8X64 2# 22#
  4919# -> wMaxWord8X64 2# 23#
  4920# -> wMaxWord8X64 2# 24#
  4921# -> wMaxWord8X64 2# 25#
  4922# -> wMaxWord8X64 2# 26#
  4923# -> wMaxWord8X64 2# 27#
  4924# -> wMaxWord8X64 2# 28#
  4925# -> wMaxWord8X64 2# 29#
  4926# -> wMaxWord8X64 2# 30#
  4927# -> wMaxWord8X64 2# 31#
  4928# -> wMaxWord8X64 2# 32#
  4929# -> wMaxWord8X64 2# 33#
  4930# -> wMaxWord8X64 2# 34#
  4931# -> wMaxWord8X64 2# 35#
  4932# -> wMaxWord8X64 2# 36#
  4933# -> wMaxWord8X64 2# 37#
  4934# -> wMaxWord8X64 2# 38#
  4935# -> wMaxWord8X64 2# 39#
  4936# -> wMaxWord8X64 2# 40#
  4937# -> wMaxWord8X64 2# 41#
  4938# -> wMaxWord8X64 2# 42#
  4939# -> wMaxWord8X64 2# 43#
  4940# -> wMaxWord8X64 2# 44#
  4941# -> wMaxWord8X64 2# 45#
  4942# -> wMaxWord8X64 2# 46#
  4943# -> wMaxWord8X64 2# 47#
  4944# -> wMaxWord8X64 2# 48#
  4945# -> wMaxWord8X64 2# 49#
  4946# -> wMaxWord8X64 2# 50#
  4947# -> wMaxWord8X64 2# 51#
  4948# -> wMaxWord8X64 2# 52#
  4949# -> wMaxWord8X64 2# 53#
  4950# -> wMaxWord8X64 2# 54#
  4951# -> wMaxWord8X64 2# 55#
  4952# -> wMaxWord8X64 2# 56#
  4953# -> wMaxWord8X64 2# 57#
  4954# -> wMaxWord8X64 2# 58#
  4955# -> wMaxWord8X64 2# 59#
  4956# -> wMaxWord8X64 2# 60#
  4957# -> wMaxWord8X64 2# 61#
  4958# -> wMaxWord8X64 2# 62#
  4959# -> wMaxWord8X64 2# 63#
  4960# -> wMaxWord8X64 2# 64#
  4961# -> wMaxWord8X64 2# 65#
  4962# -> wMaxWord8X64 2# 66#
  4963# -> wMaxWord8X64 2# 67#
  4964# -> wMaxWord8X64 2# 68#
  4965# -> wMaxWord8X64 2# 69#
  4966# -> wMaxWord8X64 2# 70#
  4967# -> wMaxWord8X64 2# 71#
  4968# -> wMaxWord8X64 2# 72#
  4969# -> wMaxWord8X64 2# 73#
  4970# -> wMaxWord8X64 2# 74#
  4971# -> wMaxWord8X64 2# 75#
  4972# -> wMaxWord8X64 2# 76#
  4973# -> wMaxWord8X64 2# 77#
  4974# -> wMaxWord8X64 2# 78#
  4975# -> wMaxWord8X64 2# 79#
  4976# -> wMaxWord8X64 2# 80#
  4977# -> wMaxWord8X64 2# 81#
  4978# -> wMaxWord8X64 2# 82#
  4979# -> wMaxWord8X64 2# 83#
  4980# -> wMaxWord8X64 2# 84#
  4981# -> wMaxWord8X64 2# 85#
  4982# -> wMaxWord8X64 2# 86#
  4983# -> wMaxWord8X64 2# 87#
  4984# -> wMaxWord8X64 2# 88#
  4985# -> wMaxWord8X64 2# 89#
  4986# -> wMaxWord8X64 2# 90#
  4987# -> wMaxWord8X64 2# 91#
  4988# -> wMaxWord8X64 2# 92#
  4989# -> wMaxWord8X64 2# 93#
  4990# -> wMaxWord8X64 2# 94#
  4991# -> wMaxWord8X64 2# 95#
  4992# -> wMaxWord8X64 2# 96#
  4993# -> wMaxWord8X64 2# 97#
  4994# -> wMaxWord8X64 2# 98#
  4995# -> wMaxWord8X64 2# 99#
  4996# -> wMaxWord8X64 2# 100#
  4997# -> wMaxWord8X64 2# 101#
  4998# -> wMaxWord8X64 2# 102#
  4999# -> wMaxWord8X64 2# 103#
  5000# -> wMaxWord8X64 2# 104#
  5001# -> wMaxWord8X64 2# 105#
  5002# -> wMaxWord8X64 2# 106#
  5003# -> wMaxWord8X64 2# 107#
  5004# -> wMaxWord8X64 2# 108#
  5005# -> wMaxWord8X64 2# 109#
  5006# -> wMaxWord8X64 2# 110#
  5007# -> wMaxWord8X64 2# 111#
  5008# -> wMaxWord8X64 2# 112#
  5009# -> wMaxWord8X64 2# 113#
  5010# -> wMaxWord8X64 2# 114#
  5011# -> wMaxWord8X64 2# 115#
  5012# -> wMaxWord8X64 2# 116#
  5013# -> wMaxWord8X64 2# 117#
  5014# -> wMaxWord8X64 2# 118#
  5015# -> wMaxWord8X64 2# 119#
  5016# -> wMaxWord8X64 2# 120#
  5017# -> wMaxWord8X64 2# 121#
  5018# -> wMaxWord8X64 2# 122#
  5019# -> wMaxWord8X64 2# 123#
  5020# -> wMaxWord8X64 2# 124#
  5021# -> wMaxWord8X64 2# 125#
  5022# -> wMaxWord8X64 2# 126#
  5023# -> wMaxWord8X64 2# 127#
  5024# -> wMaxWord8X64 3# 0#
  5025# -> wMaxWord8X64 3# 1#
  5026# -> wMaxWord8X64 3# 2#
  5027# -> wMaxWord8X64 3# 3#
  5028# -> wMaxWord8X64 3# 4#
  5029# -> wMaxWord8X64 3# 5#
  5030# -> wMaxWord8X64 3# 6#
  5031# -> wMaxWord8X64 3# 7#
  5032# -> wMaxWord8X64 3# 8#
  5033# -> wMaxWord8X64 3# 9#
  5034# -> wMaxWord8X64 3# 10#
  5035# -> wMaxWord8X64 3# 11#
  5036# -> wMaxWord8X64 3# 12#
  5037# -> wMaxWord8X64 3# 13#
  5038# -> wMaxWord8X64 3# 14#
  5039# -> wMaxWord8X64 3# 15#
  5040# -> wMaxWord8X64 3# 16#
  5041# -> wMaxWord8X64 3# 17#
  5042# -> wMaxWord8X64 3# 18#
  5043# -> wMaxWord8X64 3# 19#
  5044# -> wMaxWord8X64 3# 20#
  5045# -> wMaxWord8X64 3# 21#
  5046# -> wMaxWord8X64 3# 22#
  5047# -> wMaxWord8X64 3# 23#
  5048# -> wMaxWord8X64 3# 24#
  5049# -> wMaxWord8X64 3# 25#
  5050# -> wMaxWord8X64 3# 26#
  5051# -> wMaxWord8X64 3# 27#
  5052# -> wMaxWord8X64 3# 28#
  5053# -> wMaxWord8X64 3# 29#
  5054# -> wMaxWord8X64 3# 30#
  5055# -> wMaxWord8X64 3# 31#
  5056# -> wMaxWord8X64 3# 32#
  5057# -> wMaxWord8X64 3# 33#
  5058# -> wMaxWord8X64 3# 34#
  5059# -> wMaxWord8X64 3# 35#
  5060# -> wMaxWord8X64 3# 36#
  5061# -> wMaxWord8X64 3# 37#
  5062# -> wMaxWord8X64 3# 38#
  5063# -> wMaxWord8X64 3# 39#
  5064# -> wMaxWord8X64 3# 40#
  5065# -> wMaxWord8X64 3# 41#
  5066# -> wMaxWord8X64 3# 42#
  5067# -> wMaxWord8X64 3# 43#
  5068# -> wMaxWord8X64 3# 44#
  5069# -> wMaxWord8X64 3# 45#
  5070# -> wMaxWord8X64 3# 46#
  5071# -> wMaxWord8X64 3# 47#
  5072# -> wMaxWord8X64 3# 48#
  5073# -> wMaxWord8X64 3# 49#
  5074# -> wMaxWord8X64 3# 50#
  5075# -> wMaxWord8X64 3# 51#
  5076# -> wMaxWord8X64 3# 52#
  5077# -> wMaxWord8X64 3# 53#
  5078# -> wMaxWord8X64 3# 54#
  5079# -> wMaxWord8X64 3# 55#
  5080# -> wMaxWord8X64 3# 56#
  5081# -> wMaxWord8X64 3# 57#
  5082# -> wMaxWord8X64 3# 58#
  5083# -> wMaxWord8X64 3# 59#
  5084# -> wMaxWord8X64 3# 60#
  5085# -> wMaxWord8X64 3# 61#
  5086# -> wMaxWord8X64 3# 62#
  5087# -> wMaxWord8X64 3# 63#
  5088# -> wMaxWord8X64 3# 64#
  5089# -> wMaxWord8X64 3# 65#
  5090# -> wMaxWord8X64 3# 66#
  5091# -> wMaxWord8X64 3# 67#
  5092# -> wMaxWord8X64 3# 68#
  5093# -> wMaxWord8X64 3# 69#
  5094# -> wMaxWord8X64 3# 70#
  5095# -> wMaxWord8X64 3# 71#
  5096# -> wMaxWord8X64 3# 72#
  5097# -> wMaxWord8X64 3# 73#
  5098# -> wMaxWord8X64 3# 74#
  5099# -> wMaxWord8X64 3# 75#
  5100# -> wMaxWord8X64 3# 76#
  5101# -> wMaxWord8X64 3# 77#
  5102# -> wMaxWord8X64 3# 78#
  5103# -> wMaxWord8X64 3# 79#
  5104# -> wMaxWord8X64 3# 80#
  5105# -> wMaxWord8X64 3# 81#
  5106# -> wMaxWord8X64 3# 82#
  5107# -> wMaxWord8X64 3# 83#
  5108# -> wMaxWord8X64 3# 84#
  5109# -> wMaxWord8X64 3# 85#
  5110# -> wMaxWord8X64 3# 86#
  5111# -> wMaxWord8X64 3# 87#
  5112# -> wMaxWord8X64 3# 88#
  5113# -> wMaxWord8X64 3# 89#
  5114# -> wMaxWord8X64 3# 90#
  5115# -> wMaxWord8X64 3# 91#
  5116# -> wMaxWord8X64 3# 92#
  5117# -> wMaxWord8X64 3# 93#
  5118# -> wMaxWord8X64 3# 94#
  5119# -> wMaxWord8X64 3# 95#
  5120# -> wMaxWord8X64 3# 96#
  5121# -> wMaxWord8X64 3# 97#
  5122# -> wMaxWord8X64 3# 98#
  5123# -> wMaxWord8X64 3# 99#
  5124# -> wMaxWord8X64 3# 100#
  5125# -> wMaxWord8X64 3# 101#
  5126# -> wMaxWord8X64 3# 102#
  5127# -> wMaxWord8X64 3# 103#
  5128# -> wMaxWord8X64 3# 104#
  5129# -> wMaxWord8X64 3# 105#
  5130# -> wMaxWord8X64 3# 106#
  5131# -> wMaxWord8X64 3# 107#
  5132# -> wMaxWord8X64 3# 108#
  5133# -> wMaxWord8X64 3# 109#
  5134# -> wMaxWord8X64 3# 110#
  5135# -> wMaxWord8X64 3# 111#
  5136# -> wMaxWord8X64 3# 112#
  5137# -> wMaxWord8X64 3# 113#
  5138# -> wMaxWord8X64 3# 114#
  5139# -> wMaxWord8X64 3# 115#
  5140# -> wMaxWord8X64 3# 116#
  5141# -> wMaxWord8X64 3# 117#
  5142# -> wMaxWord8X64 3# 118#
  5143# -> wMaxWord8X64 3# 119#
  5144# -> wMaxWord8X64 3# 120#
  5145# -> wMaxWord8X64 3# 121#
  5146# -> wMaxWord8X64 3# 122#
  5147# -> wMaxWord8X64 3# 123#
  5148# -> wMaxWord8X64 3# 124#
  5149# -> wMaxWord8X64 3# 125#
  5150# -> wMaxWord8X64 3# 126#
  5151# -> wMaxWord8X64 3# 127#
  5152# -> wMinWord16X8 0# 0#
  5153# -> wMinWord16X8 0# 1#
  5154# -> wMinWord16X8 0# 2#
  5155# -> wMinWord16X8 0# 3#
  5156# -> wMinWord16X8 0# 4#
  5157# -> wMinWord16X8 0# 5#
  5158# -> wMinWord16X8 0# 6#
  5159# -> wMinWord16X8 0# 7#
  5160# -> wMinWord16X8 0# 8#
  5161# -> wMinWord16X8 0# 9#
  5162# -> wMinWord16X8 0# 10#
  5163# -> wMinWord16X8 0# 11#
  5164# -> wMinWord16X8 0# 12#
  5165# -> wMinWord16X8 0# 13#
  5166# -> wMinWord16X8 0# 14#
  5167# -> wMinWord16X8 0# 15#
  5168# -> wMinWord16X8 1# 0#
  5169# -> wMinWord16X8 1# 1#
  5170# -> wMinWord16X8 1# 2#
  5171# -> wMinWord16X8 1# 3#
  5172# -> wMinWord16X8 1# 4#
  5173# -> wMinWord16X8 1# 5#
  5174# -> wMinWord16X8 1# 6#
  5175# -> wMinWord16X8 1# 7#
  5176# -> wMinWord16X8 1# 8#
  5177# -> wMinWord16X8 1# 9#
  5178# -> wMinWord16X8 1# 10#
  5179# -> wMinWord16X8 1# 11#
  5180# -> wMinWord16X8 1# 12#
  5181# -> wMinWord16X8 1# 13#
  5182# -> wMinWord16X8 1# 14#
  5183# -> wMinWord16X8 1# 15#
  5184# -> wMinWord16X8 2# 0#
  5185# -> wMinWord16X8 2# 1#
  5186# -> wMinWord16X8 2# 2#
  5187# -> wMinWord16X8 2# 3#
  5188# -> wMinWord16X8 2# 4#
  5189# -> wMinWord16X8 2# 5#
  5190# -> wMinWord16X8 2# 6#
  5191# -> wMinWord16X8 2# 7#
  5192# -> wMinWord16X8 2# 8#
  5193# -> wMinWord16X8 2# 9#
  5194# -> wMinWord16X8 2# 10#
  5195# -> wMinWord16X8 2# 11#
  5196# -> wMinWord16X8 2# 12#
  5197# -> wMinWord16X8 2# 13#
  5198# -> wMinWord16X8 2# 14#
  5199# -> wMinWord16X8 2# 15#
  5200# -> wMinWord16X8 3# 0#
  5201# -> wMinWord16X8 3# 1#
  5202# -> wMinWord16X8 3# 2#
  5203# -> wMinWord16X8 3# 3#
  5204# -> wMinWord16X8 3# 4#
  5205# -> wMinWord16X8 3# 5#
  5206# -> wMinWord16X8 3# 6#
  5207# -> wMinWord16X8 3# 7#
  5208# -> wMinWord16X8 3# 8#
  5209# -> wMinWord16X8 3# 9#
  5210# -> wMinWord16X8 3# 10#
  5211# -> wMinWord16X8 3# 11#
  5212# -> wMinWord16X8 3# 12#
  5213# -> wMinWord16X8 3# 13#
  5214# -> wMinWord16X8 3# 14#
  5215# -> wMinWord16X8 3# 15#
  5216# -> wMaxWord16X8 0# 0#
  5217# -> wMaxWord16X8 0# 1#
  5218# -> wMaxWord16X8 0# 2#
  5219# -> wMaxWord16X8 0# 3#
  5220# -> wMaxWord16X8 0# 4#
  5221# -> wMaxWord16X8 0# 5#
  5222# -> wMaxWord16X8 0# 6#
  5223# -> wMaxWord16X8 0# 7#
  5224# -> wMaxWord16X8 0# 8#
  5225# -> wMaxWord16X8 0# 9#
  5226# -> wMaxWord16X8 0# 10#
  5227# -> wMaxWord16X8 0# 11#
  5228# -> wMaxWord16X8 0# 12#
  5229# -> wMaxWord16X8 0# 13#
  5230# -> wMaxWord16X8 0# 14#
  5231# -> wMaxWord16X8 0# 15#
  5232# -> wMaxWord16X8 1# 0#
  5233# -> wMaxWord16X8 1# 1#
  5234# -> wMaxWord16X8 1# 2#
  5235# -> wMaxWord16X8 1# 3#
  5236# -> wMaxWord16X8 1# 4#
  5237# -> wMaxWord16X8 1# 5#
  5238# -> wMaxWord16X8 1# 6#
  5239# -> wMaxWord16X8 1# 7#
  5240# -> wMaxWord16X8 1# 8#
  5241# -> wMaxWord16X8 1# 9#
  5242# -> wMaxWord16X8 1# 10#
  5243# -> wMaxWord16X8 1# 11#
  5244# -> wMaxWord16X8 1# 12#
  5245# -> wMaxWord16X8 1# 13#
  5246# -> wMaxWord16X8 1# 14#
  5247# -> wMaxWord16X8 1# 15#
  5248# -> wMaxWord16X8 2# 0#
  5249# -> wMaxWord16X8 2# 1#
  5250# -> wMaxWord16X8 2# 2#
  5251# -> wMaxWord16X8 2# 3#
  5252# -> wMaxWord16X8 2# 4#
  5253# -> wMaxWord16X8 2# 5#
  5254# -> wMaxWord16X8 2# 6#
  5255# -> wMaxWord16X8 2# 7#
  5256# -> wMaxWord16X8 2# 8#
  5257# -> wMaxWord16X8 2# 9#
  5258# -> wMaxWord16X8 2# 10#
  5259# -> wMaxWord16X8 2# 11#
  5260# -> wMaxWord16X8 2# 12#
  5261# -> wMaxWord16X8 2# 13#
  5262# -> wMaxWord16X8 2# 14#
  5263# -> wMaxWord16X8 2# 15#
  5264# -> wMaxWord16X8 3# 0#
  5265# -> wMaxWord16X8 3# 1#
  5266# -> wMaxWord16X8 3# 2#
  5267# -> wMaxWord16X8 3# 3#
  5268# -> wMaxWord16X8 3# 4#
  5269# -> wMaxWord16X8 3# 5#
  5270# -> wMaxWord16X8 3# 6#
  5271# -> wMaxWord16X8 3# 7#
  5272# -> wMaxWord16X8 3# 8#
  5273# -> wMaxWord16X8 3# 9#
  5274# -> wMaxWord16X8 3# 10#
  5275# -> wMaxWord16X8 3# 11#
  5276# -> wMaxWord16X8 3# 12#
  5277# -> wMaxWord16X8 3# 13#
  5278# -> wMaxWord16X8 3# 14#
  5279# -> wMaxWord16X8 3# 15#
  5280# -> wMinWord16X16 0# 0#
  5281# -> wMinWord16X16 0# 1#
  5282# -> wMinWord16X16 0# 2#
  5283# -> wMinWord16X16 0# 3#
  5284# -> wMinWord16X16 0# 4#
  5285# -> wMinWord16X16 0# 5#
  5286# -> wMinWord16X16 0# 6#
  5287# -> wMinWord16X16 0# 7#
  5288# -> wMinWord16X16 0# 8#
  5289# -> wMinWord16X16 0# 9#
  5290# -> wMinWord16X16 0# 10#
  5291# -> wMinWord16X16 0# 11#
  5292# -> wMinWord16X16 0# 12#
  5293# -> wMinWord16X16 0# 13#
  5294# -> wMinWord16X16 0# 14#
  5295# -> wMinWord16X16 0# 15#
  5296# -> wMinWord16X16 0# 16#
  5297# -> wMinWord16X16 0# 17#
  5298# -> wMinWord16X16 0# 18#
  5299# -> wMinWord16X16 0# 19#
  5300# -> wMinWord16X16 0# 20#
  5301# -> wMinWord16X16 0# 21#
  5302# -> wMinWord16X16 0# 22#
  5303# -> wMinWord16X16 0# 23#
  5304# -> wMinWord16X16 0# 24#
  5305# -> wMinWord16X16 0# 25#
  5306# -> wMinWord16X16 0# 26#
  5307# -> wMinWord16X16 0# 27#
  5308# -> wMinWord16X16 0# 28#
  5309# -> wMinWord16X16 0# 29#
  5310# -> wMinWord16X16 0# 30#
  5311# -> wMinWord16X16 0# 31#
  5312# -> wMinWord16X16 1# 0#
  5313# -> wMinWord16X16 1# 1#
  5314# -> wMinWord16X16 1# 2#
  5315# -> wMinWord16X16 1# 3#
  5316# -> wMinWord16X16 1# 4#
  5317# -> wMinWord16X16 1# 5#
  5318# -> wMinWord16X16 1# 6#
  5319# -> wMinWord16X16 1# 7#
  5320# -> wMinWord16X16 1# 8#
  5321# -> wMinWord16X16 1# 9#
  5322# -> wMinWord16X16 1# 10#
  5323# -> wMinWord16X16 1# 11#
  5324# -> wMinWord16X16 1# 12#
  5325# -> wMinWord16X16 1# 13#
  5326# -> wMinWord16X16 1# 14#
  5327# -> wMinWord16X16 1# 15#
  5328# -> wMinWord16X16 1# 16#
  5329# -> wMinWord16X16 1# 17#
  5330# -> wMinWord16X16 1# 18#
  5331# -> wMinWord16X16 1# 19#
  5332# -> wMinWord16X16 1# 20#
  5333# -> wMinWord16X16 1# 21#
  5334# -> wMinWord16X16 1# 22#
  5335# -> wMinWord16X16 1# 23#
  5336# -> wMinWord16X16 1# 24#
  5337# -> wMinWord16X16 1# 25#
  5338# -> wMinWord16X16 1# 26#
  5339# -> wMinWord16X16 1# 27#
  5340# -> wMinWord16X16 1# 28#
  5341# -> wMinWord16X16 1# 29#
  5342# -> wMinWord16X16 1# 30#
  5343# -> wMinWord16X16 1# 31#
  5344# -> wMinWord16X16 2# 0#
  5345# -> wMinWord16X16 2# 1#
  5346# -> wMinWord16X16 2# 2#
  5347# -> wMinWord16X16 2# 3#
  5348# -> wMinWord16X16 2# 4#
  5349# -> wMinWord16X16 2# 5#
  5350# -> wMinWord16X16 2# 6#
  5351# -> wMinWord16X16 2# 7#
  5352# -> wMinWord16X16 2# 8#
  5353# -> wMinWord16X16 2# 9#
  5354# -> wMinWord16X16 2# 10#
  5355# -> wMinWord16X16 2# 11#
  5356# -> wMinWord16X16 2# 12#
  5357# -> wMinWord16X16 2# 13#
  5358# -> wMinWord16X16 2# 14#
  5359# -> wMinWord16X16 2# 15#
  5360# -> wMinWord16X16 2# 16#
  5361# -> wMinWord16X16 2# 17#
  5362# -> wMinWord16X16 2# 18#
  5363# -> wMinWord16X16 2# 19#
  5364# -> wMinWord16X16 2# 20#
  5365# -> wMinWord16X16 2# 21#
  5366# -> wMinWord16X16 2# 22#
  5367# -> wMinWord16X16 2# 23#
  5368# -> wMinWord16X16 2# 24#
  5369# -> wMinWord16X16 2# 25#
  5370# -> wMinWord16X16 2# 26#
  5371# -> wMinWord16X16 2# 27#
  5372# -> wMinWord16X16 2# 28#
  5373# -> wMinWord16X16 2# 29#
  5374# -> wMinWord16X16 2# 30#
  5375# -> wMinWord16X16 2# 31#
  5376# -> wMinWord16X16 3# 0#
  5377# -> wMinWord16X16 3# 1#
  5378# -> wMinWord16X16 3# 2#
  5379# -> wMinWord16X16 3# 3#
  5380# -> wMinWord16X16 3# 4#
  5381# -> wMinWord16X16 3# 5#
  5382# -> wMinWord16X16 3# 6#
  5383# -> wMinWord16X16 3# 7#
  5384# -> wMinWord16X16 3# 8#
  5385# -> wMinWord16X16 3# 9#
  5386# -> wMinWord16X16 3# 10#
  5387# -> wMinWord16X16 3# 11#
  5388# -> wMinWord16X16 3# 12#
  5389# -> wMinWord16X16 3# 13#
  5390# -> wMinWord16X16 3# 14#
  5391# -> wMinWord16X16 3# 15#
  5392# -> wMinWord16X16 3# 16#
  5393# -> wMinWord16X16 3# 17#
  5394# -> wMinWord16X16 3# 18#
  5395# -> wMinWord16X16 3# 19#
  5396# -> wMinWord16X16 3# 20#
  5397# -> wMinWord16X16 3# 21#
  5398# -> wMinWord16X16 3# 22#
  5399# -> wMinWord16X16 3# 23#
  5400# -> wMinWord16X16 3# 24#
  5401# -> wMinWord16X16 3# 25#
  5402# -> wMinWord16X16 3# 26#
  5403# -> wMinWord16X16 3# 27#
  5404# -> wMinWord16X16 3# 28#
  5405# -> wMinWord16X16 3# 29#
  5406# -> wMinWord16X16 3# 30#
  5407# -> wMinWord16X16 3# 31#
  5408# -> wMaxWord16X16 0# 0#
  5409# -> wMaxWord16X16 0# 1#
  5410# -> wMaxWord16X16 0# 2#
  5411# -> wMaxWord16X16 0# 3#
  5412# -> wMaxWord16X16 0# 4#
  5413# -> wMaxWord16X16 0# 5#
  5414# -> wMaxWord16X16 0# 6#
  5415# -> wMaxWord16X16 0# 7#
  5416# -> wMaxWord16X16 0# 8#
  5417# -> wMaxWord16X16 0# 9#
  5418# -> wMaxWord16X16 0# 10#
  5419# -> wMaxWord16X16 0# 11#
  5420# -> wMaxWord16X16 0# 12#
  5421# -> wMaxWord16X16 0# 13#
  5422# -> wMaxWord16X16 0# 14#
  5423# -> wMaxWord16X16 0# 15#
  5424# -> wMaxWord16X16 0# 16#
  5425# -> wMaxWord16X16 0# 17#
  5426# -> wMaxWord16X16 0# 18#
  5427# -> wMaxWord16X16 0# 19#
  5428# -> wMaxWord16X16 0# 20#
  5429# -> wMaxWord16X16 0# 21#
  5430# -> wMaxWord16X16 0# 22#
  5431# -> wMaxWord16X16 0# 23#
  5432# -> wMaxWord16X16 0# 24#
  5433# -> wMaxWord16X16 0# 25#
  5434# -> wMaxWord16X16 0# 26#
  5435# -> wMaxWord16X16 0# 27#
  5436# -> wMaxWord16X16 0# 28#
  5437# -> wMaxWord16X16 0# 29#
  5438# -> wMaxWord16X16 0# 30#
  5439# -> wMaxWord16X16 0# 31#
  5440# -> wMaxWord16X16 1# 0#
  5441# -> wMaxWord16X16 1# 1#
  5442# -> wMaxWord16X16 1# 2#
  5443# -> wMaxWord16X16 1# 3#
  5444# -> wMaxWord16X16 1# 4#
  5445# -> wMaxWord16X16 1# 5#
  5446# -> wMaxWord16X16 1# 6#
  5447# -> wMaxWord16X16 1# 7#
  5448# -> wMaxWord16X16 1# 8#
  5449# -> wMaxWord16X16 1# 9#
  5450# -> wMaxWord16X16 1# 10#
  5451# -> wMaxWord16X16 1# 11#
  5452# -> wMaxWord16X16 1# 12#
  5453# -> wMaxWord16X16 1# 13#
  5454# -> wMaxWord16X16 1# 14#
  5455# -> wMaxWord16X16 1# 15#
  5456# -> wMaxWord16X16 1# 16#
  5457# -> wMaxWord16X16 1# 17#
  5458# -> wMaxWord16X16 1# 18#
  5459# -> wMaxWord16X16 1# 19#
  5460# -> wMaxWord16X16 1# 20#
  5461# -> wMaxWord16X16 1# 21#
  5462# -> wMaxWord16X16 1# 22#
  5463# -> wMaxWord16X16 1# 23#
  5464# -> wMaxWord16X16 1# 24#
  5465# -> wMaxWord16X16 1# 25#
  5466# -> wMaxWord16X16 1# 26#
  5467# -> wMaxWord16X16 1# 27#
  5468# -> wMaxWord16X16 1# 28#
  5469# -> wMaxWord16X16 1# 29#
  5470# -> wMaxWord16X16 1# 30#
  5471# -> wMaxWord16X16 1# 31#
  5472# -> wMaxWord16X16 2# 0#
  5473# -> wMaxWord16X16 2# 1#
  5474# -> wMaxWord16X16 2# 2#
  5475# -> wMaxWord16X16 2# 3#
  5476# -> wMaxWord16X16 2# 4#
  5477# -> wMaxWord16X16 2# 5#
  5478# -> wMaxWord16X16 2# 6#
  5479# -> wMaxWord16X16 2# 7#
  5480# -> wMaxWord16X16 2# 8#
  5481# -> wMaxWord16X16 2# 9#
  5482# -> wMaxWord16X16 2# 10#
  5483# -> wMaxWord16X16 2# 11#
  5484# -> wMaxWord16X16 2# 12#
  5485# -> wMaxWord16X16 2# 13#
  5486# -> wMaxWord16X16 2# 14#
  5487# -> wMaxWord16X16 2# 15#
  5488# -> wMaxWord16X16 2# 16#
  5489# -> wMaxWord16X16 2# 17#
  5490# -> wMaxWord16X16 2# 18#
  5491# -> wMaxWord16X16 2# 19#
  5492# -> wMaxWord16X16 2# 20#
  5493# -> wMaxWord16X16 2# 21#
  5494# -> wMaxWord16X16 2# 22#
  5495# -> wMaxWord16X16 2# 23#
  5496# -> wMaxWord16X16 2# 24#
  5497# -> wMaxWord16X16 2# 25#
  5498# -> wMaxWord16X16 2# 26#
  5499# -> wMaxWord16X16 2# 27#
  5500# -> wMaxWord16X16 2# 28#
  5501# -> wMaxWord16X16 2# 29#
  5502# -> wMaxWord16X16 2# 30#
  5503# -> wMaxWord16X16 2# 31#
  5504# -> wMaxWord16X16 3# 0#
  5505# -> wMaxWord16X16 3# 1#
  5506# -> wMaxWord16X16 3# 2#
  5507# -> wMaxWord16X16 3# 3#
  5508# -> wMaxWord16X16 3# 4#
  5509# -> wMaxWord16X16 3# 5#
  5510# -> wMaxWord16X16 3# 6#
  5511# -> wMaxWord16X16 3# 7#
  5512# -> wMaxWord16X16 3# 8#
  5513# -> wMaxWord16X16 3# 9#
  5514# -> wMaxWord16X16 3# 10#
  5515# -> wMaxWord16X16 3# 11#
  5516# -> wMaxWord16X16 3# 12#
  5517# -> wMaxWord16X16 3# 13#
  5518# -> wMaxWord16X16 3# 14#
  5519# -> wMaxWord16X16 3# 15#
  5520# -> wMaxWord16X16 3# 16#
  5521# -> wMaxWord16X16 3# 17#
  5522# -> wMaxWord16X16 3# 18#
  5523# -> wMaxWord16X16 3# 19#
  5524# -> wMaxWord16X16 3# 20#
  5525# -> wMaxWord16X16 3# 21#
  5526# -> wMaxWord16X16 3# 22#
  5527# -> wMaxWord16X16 3# 23#
  5528# -> wMaxWord16X16 3# 24#
  5529# -> wMaxWord16X16 3# 25#
  5530# -> wMaxWord16X16 3# 26#
  5531# -> wMaxWord16X16 3# 27#
  5532# -> wMaxWord16X16 3# 28#
  5533# -> wMaxWord16X16 3# 29#
  5534# -> wMaxWord16X16 3# 30#
  5535# -> wMaxWord16X16 3# 31#
  5536# -> wMinWord16X32 0# 0#
  5537# -> wMinWord16X32 0# 1#
  5538# -> wMinWord16X32 0# 2#
  5539# -> wMinWord16X32 0# 3#
  5540# -> wMinWord16X32 0# 4#
  5541# -> wMinWord16X32 0# 5#
  5542# -> wMinWord16X32 0# 6#
  5543# -> wMinWord16X32 0# 7#
  5544# -> wMinWord16X32 0# 8#
  5545# -> wMinWord16X32 0# 9#
  5546# -> wMinWord16X32 0# 10#
  5547# -> wMinWord16X32 0# 11#
  5548# -> wMinWord16X32 0# 12#
  5549# -> wMinWord16X32 0# 13#
  5550# -> wMinWord16X32 0# 14#
  5551# -> wMinWord16X32 0# 15#
  5552# -> wMinWord16X32 0# 16#
  5553# -> wMinWord16X32 0# 17#
  5554# -> wMinWord16X32 0# 18#
  5555# -> wMinWord16X32 0# 19#
  5556# -> wMinWord16X32 0# 20#
  5557# -> wMinWord16X32 0# 21#
  5558# -> wMinWord16X32 0# 22#
  5559# -> wMinWord16X32 0# 23#
  5560# -> wMinWord16X32 0# 24#
  5561# -> wMinWord16X32 0# 25#
  5562# -> wMinWord16X32 0# 26#
  5563# -> wMinWord16X32 0# 27#
  5564# -> wMinWord16X32 0# 28#
  5565# -> wMinWord16X32 0# 29#
  5566# -> wMinWord16X32 0# 30#
  5567# -> wMinWord16X32 0# 31#
  5568# -> wMinWord16X32 0# 32#
  5569# -> wMinWord16X32 0# 33#
  5570# -> wMinWord16X32 0# 34#
  5571# -> wMinWord16X32 0# 35#
  5572# -> wMinWord16X32 0# 36#
  5573# -> wMinWord16X32 0# 37#
  5574# -> wMinWord16X32 0# 38#
  5575# -> wMinWord16X32 0# 39#
  5576# -> wMinWord16X32 0# 40#
  5577# -> wMinWord16X32 0# 41#
  5578# -> wMinWord16X32 0# 42#
  5579# -> wMinWord16X32 0# 43#
  5580# -> wMinWord16X32 0# 44#
  5581# -> wMinWord16X32 0# 45#
  5582# -> wMinWord16X32 0# 46#
  5583# -> wMinWord16X32 0# 47#
  5584# -> wMinWord16X32 0# 48#
  5585# -> wMinWord16X32 0# 49#
  5586# -> wMinWord16X32 0# 50#
  5587# -> wMinWord16X32 0# 51#
  5588# -> wMinWord16X32 0# 52#
  5589# -> wMinWord16X32 0# 53#
  5590# -> wMinWord16X32 0# 54#
  5591# -> wMinWord16X32 0# 55#
  5592# -> wMinWord16X32 0# 56#
  5593# -> wMinWord16X32 0# 57#
  5594# -> wMinWord16X32 0# 58#
  5595# -> wMinWord16X32 0# 59#
  5596# -> wMinWord16X32 0# 60#
  5597# -> wMinWord16X32 0# 61#
  5598# -> wMinWord16X32 0# 62#
  5599# -> wMinWord16X32 0# 63#
  5600# -> wMinWord16X32 1# 0#
  5601# -> wMinWord16X32 1# 1#
  5602# -> wMinWord16X32 1# 2#
  5603# -> wMinWord16X32 1# 3#
  5604# -> wMinWord16X32 1# 4#
  5605# -> wMinWord16X32 1# 5#
  5606# -> wMinWord16X32 1# 6#
  5607# -> wMinWord16X32 1# 7#
  5608# -> wMinWord16X32 1# 8#
  5609# -> wMinWord16X32 1# 9#
  5610# -> wMinWord16X32 1# 10#
  5611# -> wMinWord16X32 1# 11#
  5612# -> wMinWord16X32 1# 12#
  5613# -> wMinWord16X32 1# 13#
  5614# -> wMinWord16X32 1# 14#
  5615# -> wMinWord16X32 1# 15#
  5616# -> wMinWord16X32 1# 16#
  5617# -> wMinWord16X32 1# 17#
  5618# -> wMinWord16X32 1# 18#
  5619# -> wMinWord16X32 1# 19#
  5620# -> wMinWord16X32 1# 20#
  5621# -> wMinWord16X32 1# 21#
  5622# -> wMinWord16X32 1# 22#
  5623# -> wMinWord16X32 1# 23#
  5624# -> wMinWord16X32 1# 24#
  5625# -> wMinWord16X32 1# 25#
  5626# -> wMinWord16X32 1# 26#
  5627# -> wMinWord16X32 1# 27#
  5628# -> wMinWord16X32 1# 28#
  5629# -> wMinWord16X32 1# 29#
  5630# -> wMinWord16X32 1# 30#
  5631# -> wMinWord16X32 1# 31#
  5632# -> wMinWord16X32 1# 32#
  5633# -> wMinWord16X32 1# 33#
  5634# -> wMinWord16X32 1# 34#
  5635# -> wMinWord16X32 1# 35#
  5636# -> wMinWord16X32 1# 36#
  5637# -> wMinWord16X32 1# 37#
  5638# -> wMinWord16X32 1# 38#
  5639# -> wMinWord16X32 1# 39#
  5640# -> wMinWord16X32 1# 40#
  5641# -> wMinWord16X32 1# 41#
  5642# -> wMinWord16X32 1# 42#
  5643# -> wMinWord16X32 1# 43#
  5644# -> wMinWord16X32 1# 44#
  5645# -> wMinWord16X32 1# 45#
  5646# -> wMinWord16X32 1# 46#
  5647# -> wMinWord16X32 1# 47#
  5648# -> wMinWord16X32 1# 48#
  5649# -> wMinWord16X32 1# 49#
  5650# -> wMinWord16X32 1# 50#
  5651# -> wMinWord16X32 1# 51#
  5652# -> wMinWord16X32 1# 52#
  5653# -> wMinWord16X32 1# 53#
  5654# -> wMinWord16X32 1# 54#
  5655# -> wMinWord16X32 1# 55#
  5656# -> wMinWord16X32 1# 56#
  5657# -> wMinWord16X32 1# 57#
  5658# -> wMinWord16X32 1# 58#
  5659# -> wMinWord16X32 1# 59#
  5660# -> wMinWord16X32 1# 60#
  5661# -> wMinWord16X32 1# 61#
  5662# -> wMinWord16X32 1# 62#
  5663# -> wMinWord16X32 1# 63#
  5664# -> wMinWord16X32 2# 0#
  5665# -> wMinWord16X32 2# 1#
  5666# -> wMinWord16X32 2# 2#
  5667# -> wMinWord16X32 2# 3#
  5668# -> wMinWord16X32 2# 4#
  5669# -> wMinWord16X32 2# 5#
  5670# -> wMinWord16X32 2# 6#
  5671# -> wMinWord16X32 2# 7#
  5672# -> wMinWord16X32 2# 8#
  5673# -> wMinWord16X32 2# 9#
  5674# -> wMinWord16X32 2# 10#
  5675# -> wMinWord16X32 2# 11#
  5676# -> wMinWord16X32 2# 12#
  5677# -> wMinWord16X32 2# 13#
  5678# -> wMinWord16X32 2# 14#
  5679# -> wMinWord16X32 2# 15#
  5680# -> wMinWord16X32 2# 16#
  5681# -> wMinWord16X32 2# 17#
  5682# -> wMinWord16X32 2# 18#
  5683# -> wMinWord16X32 2# 19#
  5684# -> wMinWord16X32 2# 20#
  5685# -> wMinWord16X32 2# 21#
  5686# -> wMinWord16X32 2# 22#
  5687# -> wMinWord16X32 2# 23#
  5688# -> wMinWord16X32 2# 24#
  5689# -> wMinWord16X32 2# 25#
  5690# -> wMinWord16X32 2# 26#
  5691# -> wMinWord16X32 2# 27#
  5692# -> wMinWord16X32 2# 28#
  5693# -> wMinWord16X32 2# 29#
  5694# -> wMinWord16X32 2# 30#
  5695# -> wMinWord16X32 2# 31#
  5696# -> wMinWord16X32 2# 32#
  5697# -> wMinWord16X32 2# 33#
  5698# -> wMinWord16X32 2# 34#
  5699# -> wMinWord16X32 2# 35#
  5700# -> wMinWord16X32 2# 36#
  5701# -> wMinWord16X32 2# 37#
  5702# -> wMinWord16X32 2# 38#
  5703# -> wMinWord16X32 2# 39#
  5704# -> wMinWord16X32 2# 40#
  5705# -> wMinWord16X32 2# 41#
  5706# -> wMinWord16X32 2# 42#
  5707# -> wMinWord16X32 2# 43#
  5708# -> wMinWord16X32 2# 44#
  5709# -> wMinWord16X32 2# 45#
  5710# -> wMinWord16X32 2# 46#
  5711# -> wMinWord16X32 2# 47#
  5712# -> wMinWord16X32 2# 48#
  5713# -> wMinWord16X32 2# 49#
  5714# -> wMinWord16X32 2# 50#
  5715# -> wMinWord16X32 2# 51#
  5716# -> wMinWord16X32 2# 52#
  5717# -> wMinWord16X32 2# 53#
  5718# -> wMinWord16X32 2# 54#
  5719# -> wMinWord16X32 2# 55#
  5720# -> wMinWord16X32 2# 56#
  5721# -> wMinWord16X32 2# 57#
  5722# -> wMinWord16X32 2# 58#
  5723# -> wMinWord16X32 2# 59#
  5724# -> wMinWord16X32 2# 60#
  5725# -> wMinWord16X32 2# 61#
  5726# -> wMinWord16X32 2# 62#
  5727# -> wMinWord16X32 2# 63#
  5728# -> wMinWord16X32 3# 0#
  5729# -> wMinWord16X32 3# 1#
  5730# -> wMinWord16X32 3# 2#
  5731# -> wMinWord16X32 3# 3#
  5732# -> wMinWord16X32 3# 4#
  5733# -> wMinWord16X32 3# 5#
  5734# -> wMinWord16X32 3# 6#
  5735# -> wMinWord16X32 3# 7#
  5736# -> wMinWord16X32 3# 8#
  5737# -> wMinWord16X32 3# 9#
  5738# -> wMinWord16X32 3# 10#
  5739# -> wMinWord16X32 3# 11#
  5740# -> wMinWord16X32 3# 12#
  5741# -> wMinWord16X32 3# 13#
  5742# -> wMinWord16X32 3# 14#
  5743# -> wMinWord16X32 3# 15#
  5744# -> wMinWord16X32 3# 16#
  5745# -> wMinWord16X32 3# 17#
  5746# -> wMinWord16X32 3# 18#
  5747# -> wMinWord16X32 3# 19#
  5748# -> wMinWord16X32 3# 20#
  5749# -> wMinWord16X32 3# 21#
  5750# -> wMinWord16X32 3# 22#
  5751# -> wMinWord16X32 3# 23#
  5752# -> wMinWord16X32 3# 24#
  5753# -> wMinWord16X32 3# 25#
  5754# -> wMinWord16X32 3# 26#
  5755# -> wMinWord16X32 3# 27#
  5756# -> wMinWord16X32 3# 28#
  5757# -> wMinWord16X32 3# 29#
  5758# -> wMinWord16X32 3# 30#
  5759# -> wMinWord16X32 3# 31#
  5760# -> wMinWord16X32 3# 32#
  5761# -> wMinWord16X32 3# 33#
  5762# -> wMinWord16X32 3# 34#
  5763# -> wMinWord16X32 3# 35#
  5764# -> wMinWord16X32 3# 36#
  5765# -> wMinWord16X32 3# 37#
  5766# -> wMinWord16X32 3# 38#
  5767# -> wMinWord16X32 3# 39#
  5768# -> wMinWord16X32 3# 40#
  5769# -> wMinWord16X32 3# 41#
  5770# -> wMinWord16X32 3# 42#
  5771# -> wMinWord16X32 3# 43#
  5772# -> wMinWord16X32 3# 44#
  5773# -> wMinWord16X32 3# 45#
  5774# -> wMinWord16X32 3# 46#
  5775# -> wMinWord16X32 3# 47#
  5776# -> wMinWord16X32 3# 48#
  5777# -> wMinWord16X32 3# 49#
  5778# -> wMinWord16X32 3# 50#
  5779# -> wMinWord16X32 3# 51#
  5780# -> wMinWord16X32 3# 52#
  5781# -> wMinWord16X32 3# 53#
  5782# -> wMinWord16X32 3# 54#
  5783# -> wMinWord16X32 3# 55#
  5784# -> wMinWord16X32 3# 56#
  5785# -> wMinWord16X32 3# 57#
  5786# -> wMinWord16X32 3# 58#
  5787# -> wMinWord16X32 3# 59#
  5788# -> wMinWord16X32 3# 60#
  5789# -> wMinWord16X32 3# 61#
  5790# -> wMinWord16X32 3# 62#
  5791# -> wMinWord16X32 3# 63#
  5792# -> wMaxWord16X32 0# 0#
  5793# -> wMaxWord16X32 0# 1#
  5794# -> wMaxWord16X32 0# 2#
  5795# -> wMaxWord16X32 0# 3#
  5796# -> wMaxWord16X32 0# 4#
  5797# -> wMaxWord16X32 0# 5#
  5798# -> wMaxWord16X32 0# 6#
  5799# -> wMaxWord16X32 0# 7#
  5800# -> wMaxWord16X32 0# 8#
  5801# -> wMaxWord16X32 0# 9#
  5802# -> wMaxWord16X32 0# 10#
  5803# -> wMaxWord16X32 0# 11#
  5804# -> wMaxWord16X32 0# 12#
  5805# -> wMaxWord16X32 0# 13#
  5806# -> wMaxWord16X32 0# 14#
  5807# -> wMaxWord16X32 0# 15#
  5808# -> wMaxWord16X32 0# 16#
  5809# -> wMaxWord16X32 0# 17#
  5810# -> wMaxWord16X32 0# 18#
  5811# -> wMaxWord16X32 0# 19#
  5812# -> wMaxWord16X32 0# 20#
  5813# -> wMaxWord16X32 0# 21#
  5814# -> wMaxWord16X32 0# 22#
  5815# -> wMaxWord16X32 0# 23#
  5816# -> wMaxWord16X32 0# 24#
  5817# -> wMaxWord16X32 0# 25#
  5818# -> wMaxWord16X32 0# 26#
  5819# -> wMaxWord16X32 0# 27#
  5820# -> wMaxWord16X32 0# 28#
  5821# -> wMaxWord16X32 0# 29#
  5822# -> wMaxWord16X32 0# 30#
  5823# -> wMaxWord16X32 0# 31#
  5824# -> wMaxWord16X32 0# 32#
  5825# -> wMaxWord16X32 0# 33#
  5826# -> wMaxWord16X32 0# 34#
  5827# -> wMaxWord16X32 0# 35#
  5828# -> wMaxWord16X32 0# 36#
  5829# -> wMaxWord16X32 0# 37#
  5830# -> wMaxWord16X32 0# 38#
  5831# -> wMaxWord16X32 0# 39#
  5832# -> wMaxWord16X32 0# 40#
  5833# -> wMaxWord16X32 0# 41#
  5834# -> wMaxWord16X32 0# 42#
  5835# -> wMaxWord16X32 0# 43#
  5836# -> wMaxWord16X32 0# 44#
  5837# -> wMaxWord16X32 0# 45#
  5838# -> wMaxWord16X32 0# 46#
  5839# -> wMaxWord16X32 0# 47#
  5840# -> wMaxWord16X32 0# 48#
  5841# -> wMaxWord16X32 0# 49#
  5842# -> wMaxWord16X32 0# 50#
  5843# -> wMaxWord16X32 0# 51#
  5844# -> wMaxWord16X32 0# 52#
  5845# -> wMaxWord16X32 0# 53#
  5846# -> wMaxWord16X32 0# 54#
  5847# -> wMaxWord16X32 0# 55#
  5848# -> wMaxWord16X32 0# 56#
  5849# -> wMaxWord16X32 0# 57#
  5850# -> wMaxWord16X32 0# 58#
  5851# -> wMaxWord16X32 0# 59#
  5852# -> wMaxWord16X32 0# 60#
  5853# -> wMaxWord16X32 0# 61#
  5854# -> wMaxWord16X32 0# 62#
  5855# -> wMaxWord16X32 0# 63#
  5856# -> wMaxWord16X32 1# 0#
  5857# -> wMaxWord16X32 1# 1#
  5858# -> wMaxWord16X32 1# 2#
  5859# -> wMaxWord16X32 1# 3#
  5860# -> wMaxWord16X32 1# 4#
  5861# -> wMaxWord16X32 1# 5#
  5862# -> wMaxWord16X32 1# 6#
  5863# -> wMaxWord16X32 1# 7#
  5864# -> wMaxWord16X32 1# 8#
  5865# -> wMaxWord16X32 1# 9#
  5866# -> wMaxWord16X32 1# 10#
  5867# -> wMaxWord16X32 1# 11#
  5868# -> wMaxWord16X32 1# 12#
  5869# -> wMaxWord16X32 1# 13#
  5870# -> wMaxWord16X32 1# 14#
  5871# -> wMaxWord16X32 1# 15#
  5872# -> wMaxWord16X32 1# 16#
  5873# -> wMaxWord16X32 1# 17#
  5874# -> wMaxWord16X32 1# 18#
  5875# -> wMaxWord16X32 1# 19#
  5876# -> wMaxWord16X32 1# 20#
  5877# -> wMaxWord16X32 1# 21#
  5878# -> wMaxWord16X32 1# 22#
  5879# -> wMaxWord16X32 1# 23#
  5880# -> wMaxWord16X32 1# 24#
  5881# -> wMaxWord16X32 1# 25#
  5882# -> wMaxWord16X32 1# 26#
  5883# -> wMaxWord16X32 1# 27#
  5884# -> wMaxWord16X32 1# 28#
  5885# -> wMaxWord16X32 1# 29#
  5886# -> wMaxWord16X32 1# 30#
  5887# -> wMaxWord16X32 1# 31#
  5888# -> wMaxWord16X32 1# 32#
  5889# -> wMaxWord16X32 1# 33#
  5890# -> wMaxWord16X32 1# 34#
  5891# -> wMaxWord16X32 1# 35#
  5892# -> wMaxWord16X32 1# 36#
  5893# -> wMaxWord16X32 1# 37#
  5894# -> wMaxWord16X32 1# 38#
  5895# -> wMaxWord16X32 1# 39#
  5896# -> wMaxWord16X32 1# 40#
  5897# -> wMaxWord16X32 1# 41#
  5898# -> wMaxWord16X32 1# 42#
  5899# -> wMaxWord16X32 1# 43#
  5900# -> wMaxWord16X32 1# 44#
  5901# -> wMaxWord16X32 1# 45#
  5902# -> wMaxWord16X32 1# 46#
  5903# -> wMaxWord16X32 1# 47#
  5904# -> wMaxWord16X32 1# 48#
  5905# -> wMaxWord16X32 1# 49#
  5906# -> wMaxWord16X32 1# 50#
  5907# -> wMaxWord16X32 1# 51#
  5908# -> wMaxWord16X32 1# 52#
  5909# -> wMaxWord16X32 1# 53#
  5910# -> wMaxWord16X32 1# 54#
  5911# -> wMaxWord16X32 1# 55#
  5912# -> wMaxWord16X32 1# 56#
  5913# -> wMaxWord16X32 1# 57#
  5914# -> wMaxWord16X32 1# 58#
  5915# -> wMaxWord16X32 1# 59#
  5916# -> wMaxWord16X32 1# 60#
  5917# -> wMaxWord16X32 1# 61#
  5918# -> wMaxWord16X32 1# 62#
  5919# -> wMaxWord16X32 1# 63#
  5920# -> wMaxWord16X32 2# 0#
  5921# -> wMaxWord16X32 2# 1#
  5922# -> wMaxWord16X32 2# 2#
  5923# -> wMaxWord16X32 2# 3#
  5924# -> wMaxWord16X32 2# 4#
  5925# -> wMaxWord16X32 2# 5#
  5926# -> wMaxWord16X32 2# 6#
  5927# -> wMaxWord16X32 2# 7#
  5928# -> wMaxWord16X32 2# 8#
  5929# -> wMaxWord16X32 2# 9#
  5930# -> wMaxWord16X32 2# 10#
  5931# -> wMaxWord16X32 2# 11#
  5932# -> wMaxWord16X32 2# 12#
  5933# -> wMaxWord16X32 2# 13#
  5934# -> wMaxWord16X32 2# 14#
  5935# -> wMaxWord16X32 2# 15#
  5936# -> wMaxWord16X32 2# 16#
  5937# -> wMaxWord16X32 2# 17#
  5938# -> wMaxWord16X32 2# 18#
  5939# -> wMaxWord16X32 2# 19#
  5940# -> wMaxWord16X32 2# 20#
  5941# -> wMaxWord16X32 2# 21#
  5942# -> wMaxWord16X32 2# 22#
  5943# -> wMaxWord16X32 2# 23#
  5944# -> wMaxWord16X32 2# 24#
  5945# -> wMaxWord16X32 2# 25#
  5946# -> wMaxWord16X32 2# 26#
  5947# -> wMaxWord16X32 2# 27#
  5948# -> wMaxWord16X32 2# 28#
  5949# -> wMaxWord16X32 2# 29#
  5950# -> wMaxWord16X32 2# 30#
  5951# -> wMaxWord16X32 2# 31#
  5952# -> wMaxWord16X32 2# 32#
  5953# -> wMaxWord16X32 2# 33#
  5954# -> wMaxWord16X32 2# 34#
  5955# -> wMaxWord16X32 2# 35#
  5956# -> wMaxWord16X32 2# 36#
  5957# -> wMaxWord16X32 2# 37#
  5958# -> wMaxWord16X32 2# 38#
  5959# -> wMaxWord16X32 2# 39#
  5960# -> wMaxWord16X32 2# 40#
  5961# -> wMaxWord16X32 2# 41#
  5962# -> wMaxWord16X32 2# 42#
  5963# -> wMaxWord16X32 2# 43#
  5964# -> wMaxWord16X32 2# 44#
  5965# -> wMaxWord16X32 2# 45#
  5966# -> wMaxWord16X32 2# 46#
  5967# -> wMaxWord16X32 2# 47#
  5968# -> wMaxWord16X32 2# 48#
  5969# -> wMaxWord16X32 2# 49#
  5970# -> wMaxWord16X32 2# 50#
  5971# -> wMaxWord16X32 2# 51#
  5972# -> wMaxWord16X32 2# 52#
  5973# -> wMaxWord16X32 2# 53#
  5974# -> wMaxWord16X32 2# 54#
  5975# -> wMaxWord16X32 2# 55#
  5976# -> wMaxWord16X32 2# 56#
  5977# -> wMaxWord16X32 2# 57#
  5978# -> wMaxWord16X32 2# 58#
  5979# -> wMaxWord16X32 2# 59#
  5980# -> wMaxWord16X32 2# 60#
  5981# -> wMaxWord16X32 2# 61#
  5982# -> wMaxWord16X32 2# 62#
  5983# -> wMaxWord16X32 2# 63#
  5984# -> wMaxWord16X32 3# 0#
  5985# -> wMaxWord16X32 3# 1#
  5986# -> wMaxWord16X32 3# 2#
  5987# -> wMaxWord16X32 3# 3#
  5988# -> wMaxWord16X32 3# 4#
  5989# -> wMaxWord16X32 3# 5#
  5990# -> wMaxWord16X32 3# 6#
  5991# -> wMaxWord16X32 3# 7#
  5992# -> wMaxWord16X32 3# 8#
  5993# -> wMaxWord16X32 3# 9#
  5994# -> wMaxWord16X32 3# 10#
  5995# -> wMaxWord16X32 3# 11#
  5996# -> wMaxWord16X32 3# 12#
  5997# -> wMaxWord16X32 3# 13#
  5998# -> wMaxWord16X32 3# 14#
  5999# -> wMaxWord16X32 3# 15#
  6000# -> wMaxWord16X32 3# 16#
  6001# -> wMaxWord16X32 3# 17#
  6002# -> wMaxWord16X32 3# 18#
  6003# -> wMaxWord16X32 3# 19#
  6004# -> wMaxWord16X32 3# 20#
  6005# -> wMaxWord16X32 3# 21#
  6006# -> wMaxWord16X32 3# 22#
  6007# -> wMaxWord16X32 3# 23#
  6008# -> wMaxWord16X32 3# 24#
  6009# -> wMaxWord16X32 3# 25#
  6010# -> wMaxWord16X32 3# 26#
  6011# -> wMaxWord16X32 3# 27#
  6012# -> wMaxWord16X32 3# 28#
  6013# -> wMaxWord16X32 3# 29#
  6014# -> wMaxWord16X32 3# 30#
  6015# -> wMaxWord16X32 3# 31#
  6016# -> wMaxWord16X32 3# 32#
  6017# -> wMaxWord16X32 3# 33#
  6018# -> wMaxWord16X32 3# 34#
  6019# -> wMaxWord16X32 3# 35#
  6020# -> wMaxWord16X32 3# 36#
  6021# -> wMaxWord16X32 3# 37#
  6022# -> wMaxWord16X32 3# 38#
  6023# -> wMaxWord16X32 3# 39#
  6024# -> wMaxWord16X32 3# 40#
  6025# -> wMaxWord16X32 3# 41#
  6026# -> wMaxWord16X32 3# 42#
  6027# -> wMaxWord16X32 3# 43#
  6028# -> wMaxWord16X32 3# 44#
  6029# -> wMaxWord16X32 3# 45#
  6030# -> wMaxWord16X32 3# 46#
  6031# -> wMaxWord16X32 3# 47#
  6032# -> wMaxWord16X32 3# 48#
  6033# -> wMaxWord16X32 3# 49#
  6034# -> wMaxWord16X32 3# 50#
  6035# -> wMaxWord16X32 3# 51#
  6036# -> wMaxWord16X32 3# 52#
  6037# -> wMaxWord16X32 3# 53#
  6038# -> wMaxWord16X32 3# 54#
  6039# -> wMaxWord16X32 3# 55#
  6040# -> wMaxWord16X32 3# 56#
  6041# -> wMaxWord16X32 3# 57#
  6042# -> wMaxWord16X32 3# 58#
  6043# -> wMaxWord16X32 3# 59#
  6044# -> wMaxWord16X32 3# 60#
  6045# -> wMaxWord16X32 3# 61#
  6046# -> wMaxWord16X32 3# 62#
  6047# -> wMaxWord16X32 3# 63#
  6048# -> wMinWord32X4 0# 0#
  6049# -> wMinWord32X4 0# 1#
  6050# -> wMinWord32X4 0# 2#
  6051# -> wMinWord32X4 0# 3#
  6052# -> wMinWord32X4 0# 4#
  6053# -> wMinWord32X4 0# 5#
  6054# -> wMinWord32X4 0# 6#
  6055# -> wMinWord32X4 0# 7#
  6056# -> wMinWord32X4 1# 0#
  6057# -> wMinWord32X4 1# 1#
  6058# -> wMinWord32X4 1# 2#
  6059# -> wMinWord32X4 1# 3#
  6060# -> wMinWord32X4 1# 4#
  6061# -> wMinWord32X4 1# 5#
  6062# -> wMinWord32X4 1# 6#
  6063# -> wMinWord32X4 1# 7#
  6064# -> wMinWord32X4 2# 0#
  6065# -> wMinWord32X4 2# 1#
  6066# -> wMinWord32X4 2# 2#
  6067# -> wMinWord32X4 2# 3#
  6068# -> wMinWord32X4 2# 4#
  6069# -> wMinWord32X4 2# 5#
  6070# -> wMinWord32X4 2# 6#
  6071# -> wMinWord32X4 2# 7#
  6072# -> wMinWord32X4 3# 0#
  6073# -> wMinWord32X4 3# 1#
  6074# -> wMinWord32X4 3# 2#
  6075# -> wMinWord32X4 3# 3#
  6076# -> wMinWord32X4 3# 4#
  6077# -> wMinWord32X4 3# 5#
  6078# -> wMinWord32X4 3# 6#
  6079# -> wMinWord32X4 3# 7#
  6080# -> wMaxWord32X4 0# 0#
  6081# -> wMaxWord32X4 0# 1#
  6082# -> wMaxWord32X4 0# 2#
  6083# -> wMaxWord32X4 0# 3#
  6084# -> wMaxWord32X4 0# 4#
  6085# -> wMaxWord32X4 0# 5#
  6086# -> wMaxWord32X4 0# 6#
  6087# -> wMaxWord32X4 0# 7#
  6088# -> wMaxWord32X4 1# 0#
  6089# -> wMaxWord32X4 1# 1#
  6090# -> wMaxWord32X4 1# 2#
  6091# -> wMaxWord32X4 1# 3#
  6092# -> wMaxWord32X4 1# 4#
  6093# -> wMaxWord32X4 1# 5#
  6094# -> wMaxWord32X4 1# 6#
  6095# -> wMaxWord32X4 1# 7#
  6096# -> wMaxWord32X4 2# 0#
  6097# -> wMaxWord32X4 2# 1#
  6098# -> wMaxWord32X4 2# 2#
  6099# -> wMaxWord32X4 2# 3#
  6100# -> wMaxWord32X4 2# 4#
  6101# -> wMaxWord32X4 2# 5#
  6102# -> wMaxWord32X4 2# 6#
  6103# -> wMaxWord32X4 2# 7#
  6104# -> wMaxWord32X4 3# 0#
  6105# -> wMaxWord32X4 3# 1#
  6106# -> wMaxWord32X4 3# 2#
  6107# -> wMaxWord32X4 3# 3#
  6108# -> wMaxWord32X4 3# 4#
  6109# -> wMaxWord32X4 3# 5#
  6110# -> wMaxWord32X4 3# 6#
  6111# -> wMaxWord32X4 3# 7#
  6112# -> wMinWord32X8 0# 0#
  6113# -> wMinWord32X8 0# 1#
  6114# -> wMinWord32X8 0# 2#
  6115# -> wMinWord32X8 0# 3#
  6116# -> wMinWord32X8 0# 4#
  6117# -> wMinWord32X8 0# 5#
  6118# -> wMinWord32X8 0# 6#
  6119# -> wMinWord32X8 0# 7#
  6120# -> wMinWord32X8 0# 8#
  6121# -> wMinWord32X8 0# 9#
  6122# -> wMinWord32X8 0# 10#
  6123# -> wMinWord32X8 0# 11#
  6124# -> wMinWord32X8 0# 12#
  6125# -> wMinWord32X8 0# 13#
  6126# -> wMinWord32X8 0# 14#
  6127# -> wMinWord32X8 0# 15#
  6128# -> wMinWord32X8 1# 0#
  6129# -> wMinWord32X8 1# 1#
  6130# -> wMinWord32X8 1# 2#
  6131# -> wMinWord32X8 1# 3#
  6132# -> wMinWord32X8 1# 4#
  6133# -> wMinWord32X8 1# 5#
  6134# -> wMinWord32X8 1# 6#
  6135# -> wMinWord32X8 1# 7#
  6136# -> wMinWord32X8 1# 8#
  6137# -> wMinWord32X8 1# 9#
  6138# -> wMinWord32X8 1# 10#
  6139# -> wMinWord32X8 1# 11#
  6140# -> wMinWord32X8 1# 12#
  6141# -> wMinWord32X8 1# 13#
  6142# -> wMinWord32X8 1# 14#
  6143# -> wMinWord32X8 1# 15#
  6144# -> wMinWord32X8 2# 0#
  6145# -> wMinWord32X8 2# 1#
  6146# -> wMinWord32X8 2# 2#
  6147# -> wMinWord32X8 2# 3#
  6148# -> wMinWord32X8 2# 4#
  6149# -> wMinWord32X8 2# 5#
  6150# -> wMinWord32X8 2# 6#
  6151# -> wMinWord32X8 2# 7#
  6152# -> wMinWord32X8 2# 8#
  6153# -> wMinWord32X8 2# 9#
  6154# -> wMinWord32X8 2# 10#
  6155# -> wMinWord32X8 2# 11#
  6156# -> wMinWord32X8 2# 12#
  6157# -> wMinWord32X8 2# 13#
  6158# -> wMinWord32X8 2# 14#
  6159# -> wMinWord32X8 2# 15#
  6160# -> wMinWord32X8 3# 0#
  6161# -> wMinWord32X8 3# 1#
  6162# -> wMinWord32X8 3# 2#
  6163# -> wMinWord32X8 3# 3#
  6164# -> wMinWord32X8 3# 4#
  6165# -> wMinWord32X8 3# 5#
  6166# -> wMinWord32X8 3# 6#
  6167# -> wMinWord32X8 3# 7#
  6168# -> wMinWord32X8 3# 8#
  6169# -> wMinWord32X8 3# 9#
  6170# -> wMinWord32X8 3# 10#
  6171# -> wMinWord32X8 3# 11#
  6172# -> wMinWord32X8 3# 12#
  6173# -> wMinWord32X8 3# 13#
  6174# -> wMinWord32X8 3# 14#
  6175# -> wMinWord32X8 3# 15#
  6176# -> wMaxWord32X8 0# 0#
  6177# -> wMaxWord32X8 0# 1#
  6178# -> wMaxWord32X8 0# 2#
  6179# -> wMaxWord32X8 0# 3#
  6180# -> wMaxWord32X8 0# 4#
  6181# -> wMaxWord32X8 0# 5#
  6182# -> wMaxWord32X8 0# 6#
  6183# -> wMaxWord32X8 0# 7#
  6184# -> wMaxWord32X8 0# 8#
  6185# -> wMaxWord32X8 0# 9#
  6186# -> wMaxWord32X8 0# 10#
  6187# -> wMaxWord32X8 0# 11#
  6188# -> wMaxWord32X8 0# 12#
  6189# -> wMaxWord32X8 0# 13#
  6190# -> wMaxWord32X8 0# 14#
  6191# -> wMaxWord32X8 0# 15#
  6192# -> wMaxWord32X8 1# 0#
  6193# -> wMaxWord32X8 1# 1#
  6194# -> wMaxWord32X8 1# 2#
  6195# -> wMaxWord32X8 1# 3#
  6196# -> wMaxWord32X8 1# 4#
  6197# -> wMaxWord32X8 1# 5#
  6198# -> wMaxWord32X8 1# 6#
  6199# -> wMaxWord32X8 1# 7#
  6200# -> wMaxWord32X8 1# 8#
  6201# -> wMaxWord32X8 1# 9#
  6202# -> wMaxWord32X8 1# 10#
  6203# -> wMaxWord32X8 1# 11#
  6204# -> wMaxWord32X8 1# 12#
  6205# -> wMaxWord32X8 1# 13#
  6206# -> wMaxWord32X8 1# 14#
  6207# -> wMaxWord32X8 1# 15#
  6208# -> wMaxWord32X8 2# 0#
  6209# -> wMaxWord32X8 2# 1#
  6210# -> wMaxWord32X8 2# 2#
  6211# -> wMaxWord32X8 2# 3#
  6212# -> wMaxWord32X8 2# 4#
  6213# -> wMaxWord32X8 2# 5#
  6214# -> wMaxWord32X8 2# 6#
  6215# -> wMaxWord32X8 2# 7#
  6216# -> wMaxWord32X8 2# 8#
  6217# -> wMaxWord32X8 2# 9#
  6218# -> wMaxWord32X8 2# 10#
  6219# -> wMaxWord32X8 2# 11#
  6220# -> wMaxWord32X8 2# 12#
  6221# -> wMaxWord32X8 2# 13#
  6222# -> wMaxWord32X8 2# 14#
  6223# -> wMaxWord32X8 2# 15#
  6224# -> wMaxWord32X8 3# 0#
  6225# -> wMaxWord32X8 3# 1#
  6226# -> wMaxWord32X8 3# 2#
  6227# -> wMaxWord32X8 3# 3#
  6228# -> wMaxWord32X8 3# 4#
  6229# -> wMaxWord32X8 3# 5#
  6230# -> wMaxWord32X8 3# 6#
  6231# -> wMaxWord32X8 3# 7#
  6232# -> wMaxWord32X8 3# 8#
  6233# -> wMaxWord32X8 3# 9#
  6234# -> wMaxWord32X8 3# 10#
  6235# -> wMaxWord32X8 3# 11#
  6236# -> wMaxWord32X8 3# 12#
  6237# -> wMaxWord32X8 3# 13#
  6238# -> wMaxWord32X8 3# 14#
  6239# -> wMaxWord32X8 3# 15#
  6240# -> wMinWord32X16 0# 0#
  6241# -> wMinWord32X16 0# 1#
  6242# -> wMinWord32X16 0# 2#
  6243# -> wMinWord32X16 0# 3#
  6244# -> wMinWord32X16 0# 4#
  6245# -> wMinWord32X16 0# 5#
  6246# -> wMinWord32X16 0# 6#
  6247# -> wMinWord32X16 0# 7#
  6248# -> wMinWord32X16 0# 8#
  6249# -> wMinWord32X16 0# 9#
  6250# -> wMinWord32X16 0# 10#
  6251# -> wMinWord32X16 0# 11#
  6252# -> wMinWord32X16 0# 12#
  6253# -> wMinWord32X16 0# 13#
  6254# -> wMinWord32X16 0# 14#
  6255# -> wMinWord32X16 0# 15#
  6256# -> wMinWord32X16 0# 16#
  6257# -> wMinWord32X16 0# 17#
  6258# -> wMinWord32X16 0# 18#
  6259# -> wMinWord32X16 0# 19#
  6260# -> wMinWord32X16 0# 20#
  6261# -> wMinWord32X16 0# 21#
  6262# -> wMinWord32X16 0# 22#
  6263# -> wMinWord32X16 0# 23#
  6264# -> wMinWord32X16 0# 24#
  6265# -> wMinWord32X16 0# 25#
  6266# -> wMinWord32X16 0# 26#
  6267# -> wMinWord32X16 0# 27#
  6268# -> wMinWord32X16 0# 28#
  6269# -> wMinWord32X16 0# 29#
  6270# -> wMinWord32X16 0# 30#
  6271# -> wMinWord32X16 0# 31#
  6272# -> wMinWord32X16 1# 0#
  6273# -> wMinWord32X16 1# 1#
  6274# -> wMinWord32X16 1# 2#
  6275# -> wMinWord32X16 1# 3#
  6276# -> wMinWord32X16 1# 4#
  6277# -> wMinWord32X16 1# 5#
  6278# -> wMinWord32X16 1# 6#
  6279# -> wMinWord32X16 1# 7#
  6280# -> wMinWord32X16 1# 8#
  6281# -> wMinWord32X16 1# 9#
  6282# -> wMinWord32X16 1# 10#
  6283# -> wMinWord32X16 1# 11#
  6284# -> wMinWord32X16 1# 12#
  6285# -> wMinWord32X16 1# 13#
  6286# -> wMinWord32X16 1# 14#
  6287# -> wMinWord32X16 1# 15#
  6288# -> wMinWord32X16 1# 16#
  6289# -> wMinWord32X16 1# 17#
  6290# -> wMinWord32X16 1# 18#
  6291# -> wMinWord32X16 1# 19#
  6292# -> wMinWord32X16 1# 20#
  6293# -> wMinWord32X16 1# 21#
  6294# -> wMinWord32X16 1# 22#
  6295# -> wMinWord32X16 1# 23#
  6296# -> wMinWord32X16 1# 24#
  6297# -> wMinWord32X16 1# 25#
  6298# -> wMinWord32X16 1# 26#
  6299# -> wMinWord32X16 1# 27#
  6300# -> wMinWord32X16 1# 28#
  6301# -> wMinWord32X16 1# 29#
  6302# -> wMinWord32X16 1# 30#
  6303# -> wMinWord32X16 1# 31#
  6304# -> wMinWord32X16 2# 0#
  6305# -> wMinWord32X16 2# 1#
  6306# -> wMinWord32X16 2# 2#
  6307# -> wMinWord32X16 2# 3#
  6308# -> wMinWord32X16 2# 4#
  6309# -> wMinWord32X16 2# 5#
  6310# -> wMinWord32X16 2# 6#
  6311# -> wMinWord32X16 2# 7#
  6312# -> wMinWord32X16 2# 8#
  6313# -> wMinWord32X16 2# 9#
  6314# -> wMinWord32X16 2# 10#
  6315# -> wMinWord32X16 2# 11#
  6316# -> wMinWord32X16 2# 12#
  6317# -> wMinWord32X16 2# 13#
  6318# -> wMinWord32X16 2# 14#
  6319# -> wMinWord32X16 2# 15#
  6320# -> wMinWord32X16 2# 16#
  6321# -> wMinWord32X16 2# 17#
  6322# -> wMinWord32X16 2# 18#
  6323# -> wMinWord32X16 2# 19#
  6324# -> wMinWord32X16 2# 20#
  6325# -> wMinWord32X16 2# 21#
  6326# -> wMinWord32X16 2# 22#
  6327# -> wMinWord32X16 2# 23#
  6328# -> wMinWord32X16 2# 24#
  6329# -> wMinWord32X16 2# 25#
  6330# -> wMinWord32X16 2# 26#
  6331# -> wMinWord32X16 2# 27#
  6332# -> wMinWord32X16 2# 28#
  6333# -> wMinWord32X16 2# 29#
  6334# -> wMinWord32X16 2# 30#
  6335# -> wMinWord32X16 2# 31#
  6336# -> wMinWord32X16 3# 0#
  6337# -> wMinWord32X16 3# 1#
  6338# -> wMinWord32X16 3# 2#
  6339# -> wMinWord32X16 3# 3#
  6340# -> wMinWord32X16 3# 4#
  6341# -> wMinWord32X16 3# 5#
  6342# -> wMinWord32X16 3# 6#
  6343# -> wMinWord32X16 3# 7#
  6344# -> wMinWord32X16 3# 8#
  6345# -> wMinWord32X16 3# 9#
  6346# -> wMinWord32X16 3# 10#
  6347# -> wMinWord32X16 3# 11#
  6348# -> wMinWord32X16 3# 12#
  6349# -> wMinWord32X16 3# 13#
  6350# -> wMinWord32X16 3# 14#
  6351# -> wMinWord32X16 3# 15#
  6352# -> wMinWord32X16 3# 16#
  6353# -> wMinWord32X16 3# 17#
  6354# -> wMinWord32X16 3# 18#
  6355# -> wMinWord32X16 3# 19#
  6356# -> wMinWord32X16 3# 20#
  6357# -> wMinWord32X16 3# 21#
  6358# -> wMinWord32X16 3# 22#
  6359# -> wMinWord32X16 3# 23#
  6360# -> wMinWord32X16 3# 24#
  6361# -> wMinWord32X16 3# 25#
  6362# -> wMinWord32X16 3# 26#
  6363# -> wMinWord32X16 3# 27#
  6364# -> wMinWord32X16 3# 28#
  6365# -> wMinWord32X16 3# 29#
  6366# -> wMinWord32X16 3# 30#
  6367# -> wMinWord32X16 3# 31#
  6368# -> wMaxWord32X16 0# 0#
  6369# -> wMaxWord32X16 0# 1#
  6370# -> wMaxWord32X16 0# 2#
  6371# -> wMaxWord32X16 0# 3#
  6372# -> wMaxWord32X16 0# 4#
  6373# -> wMaxWord32X16 0# 5#
  6374# -> wMaxWord32X16 0# 6#
  6375# -> wMaxWord32X16 0# 7#
  6376# -> wMaxWord32X16 0# 8#
  6377# -> wMaxWord32X16 0# 9#
  6378# -> wMaxWord32X16 0# 10#
  6379# -> wMaxWord32X16 0# 11#
  6380# -> wMaxWord32X16 0# 12#
  6381# -> wMaxWord32X16 0# 13#
  6382# -> wMaxWord32X16 0# 14#
  6383# -> wMaxWord32X16 0# 15#
  6384# -> wMaxWord32X16 0# 16#
  6385# -> wMaxWord32X16 0# 17#
  6386# -> wMaxWord32X16 0# 18#
  6387# -> wMaxWord32X16 0# 19#
  6388# -> wMaxWord32X16 0# 20#
  6389# -> wMaxWord32X16 0# 21#
  6390# -> wMaxWord32X16 0# 22#
  6391# -> wMaxWord32X16 0# 23#
  6392# -> wMaxWord32X16 0# 24#
  6393# -> wMaxWord32X16 0# 25#
  6394# -> wMaxWord32X16 0# 26#
  6395# -> wMaxWord32X16 0# 27#
  6396# -> wMaxWord32X16 0# 28#
  6397# -> wMaxWord32X16 0# 29#
  6398# -> wMaxWord32X16 0# 30#
  6399# -> wMaxWord32X16 0# 31#
  6400# -> wMaxWord32X16 1# 0#
  6401# -> wMaxWord32X16 1# 1#
  6402# -> wMaxWord32X16 1# 2#
  6403# -> wMaxWord32X16 1# 3#
  6404# -> wMaxWord32X16 1# 4#
  6405# -> wMaxWord32X16 1# 5#
  6406# -> wMaxWord32X16 1# 6#
  6407# -> wMaxWord32X16 1# 7#
  6408# -> wMaxWord32X16 1# 8#
  6409# -> wMaxWord32X16 1# 9#
  6410# -> wMaxWord32X16 1# 10#
  6411# -> wMaxWord32X16 1# 11#
  6412# -> wMaxWord32X16 1# 12#
  6413# -> wMaxWord32X16 1# 13#
  6414# -> wMaxWord32X16 1# 14#
  6415# -> wMaxWord32X16 1# 15#
  6416# -> wMaxWord32X16 1# 16#
  6417# -> wMaxWord32X16 1# 17#
  6418# -> wMaxWord32X16 1# 18#
  6419# -> wMaxWord32X16 1# 19#
  6420# -> wMaxWord32X16 1# 20#
  6421# -> wMaxWord32X16 1# 21#
  6422# -> wMaxWord32X16 1# 22#
  6423# -> wMaxWord32X16 1# 23#
  6424# -> wMaxWord32X16 1# 24#
  6425# -> wMaxWord32X16 1# 25#
  6426# -> wMaxWord32X16 1# 26#
  6427# -> wMaxWord32X16 1# 27#
  6428# -> wMaxWord32X16 1# 28#
  6429# -> wMaxWord32X16 1# 29#
  6430# -> wMaxWord32X16 1# 30#
  6431# -> wMaxWord32X16 1# 31#
  6432# -> wMaxWord32X16 2# 0#
  6433# -> wMaxWord32X16 2# 1#
  6434# -> wMaxWord32X16 2# 2#
  6435# -> wMaxWord32X16 2# 3#
  6436# -> wMaxWord32X16 2# 4#
  6437# -> wMaxWord32X16 2# 5#
  6438# -> wMaxWord32X16 2# 6#
  6439# -> wMaxWord32X16 2# 7#
  6440# -> wMaxWord32X16 2# 8#
  6441# -> wMaxWord32X16 2# 9#
  6442# -> wMaxWord32X16 2# 10#
  6443# -> wMaxWord32X16 2# 11#
  6444# -> wMaxWord32X16 2# 12#
  6445# -> wMaxWord32X16 2# 13#
  6446# -> wMaxWord32X16 2# 14#
  6447# -> wMaxWord32X16 2# 15#
  6448# -> wMaxWord32X16 2# 16#
  6449# -> wMaxWord32X16 2# 17#
  6450# -> wMaxWord32X16 2# 18#
  6451# -> wMaxWord32X16 2# 19#
  6452# -> wMaxWord32X16 2# 20#
  6453# -> wMaxWord32X16 2# 21#
  6454# -> wMaxWord32X16 2# 22#
  6455# -> wMaxWord32X16 2# 23#
  6456# -> wMaxWord32X16 2# 24#
  6457# -> wMaxWord32X16 2# 25#
  6458# -> wMaxWord32X16 2# 26#
  6459# -> wMaxWord32X16 2# 27#
  6460# -> wMaxWord32X16 2# 28#
  6461# -> wMaxWord32X16 2# 29#
  6462# -> wMaxWord32X16 2# 30#
  6463# -> wMaxWord32X16 2# 31#
  6464# -> wMaxWord32X16 3# 0#
  6465# -> wMaxWord32X16 3# 1#
  6466# -> wMaxWord32X16 3# 2#
  6467# -> wMaxWord32X16 3# 3#
  6468# -> wMaxWord32X16 3# 4#
  6469# -> wMaxWord32X16 3# 5#
  6470# -> wMaxWord32X16 3# 6#
  6471# -> wMaxWord32X16 3# 7#
  6472# -> wMaxWord32X16 3# 8#
  6473# -> wMaxWord32X16 3# 9#
  6474# -> wMaxWord32X16 3# 10#
  6475# -> wMaxWord32X16 3# 11#
  6476# -> wMaxWord32X16 3# 12#
  6477# -> wMaxWord32X16 3# 13#
  6478# -> wMaxWord32X16 3# 14#
  6479# -> wMaxWord32X16 3# 15#
  6480# -> wMaxWord32X16 3# 16#
  6481# -> wMaxWord32X16 3# 17#
  6482# -> wMaxWord32X16 3# 18#
  6483# -> wMaxWord32X16 3# 19#
  6484# -> wMaxWord32X16 3# 20#
  6485# -> wMaxWord32X16 3# 21#
  6486# -> wMaxWord32X16 3# 22#
  6487# -> wMaxWord32X16 3# 23#
  6488# -> wMaxWord32X16 3# 24#
  6489# -> wMaxWord32X16 3# 25#
  6490# -> wMaxWord32X16 3# 26#
  6491# -> wMaxWord32X16 3# 27#
  6492# -> wMaxWord32X16 3# 28#
  6493# -> wMaxWord32X16 3# 29#
  6494# -> wMaxWord32X16 3# 30#
  6495# -> wMaxWord32X16 3# 31#
  6496# -> wMinWord64X2 0# 0#
  6497# -> wMinWord64X2 0# 1#
  6498# -> wMinWord64X2 0# 2#
  6499# -> wMinWord64X2 0# 3#
  6500# -> wMinWord64X2 1# 0#
  6501# -> wMinWord64X2 1# 1#
  6502# -> wMinWord64X2 1# 2#
  6503# -> wMinWord64X2 1# 3#
  6504# -> wMinWord64X2 2# 0#
  6505# -> wMinWord64X2 2# 1#
  6506# -> wMinWord64X2 2# 2#
  6507# -> wMinWord64X2 2# 3#
  6508# -> wMinWord64X2 3# 0#
  6509# -> wMinWord64X2 3# 1#
  6510# -> wMinWord64X2 3# 2#
  6511# -> wMinWord64X2 3# 3#
  6512# -> wMaxWord64X2 0# 0#
  6513# -> wMaxWord64X2 0# 1#
  6514# -> wMaxWord64X2 0# 2#
  6515# -> wMaxWord64X2 0# 3#
  6516# -> wMaxWord64X2 1# 0#
  6517# -> wMaxWord64X2 1# 1#
  6518# -> wMaxWord64X2 1# 2#
  6519# -> wMaxWord64X2 1# 3#
  6520# -> wMaxWord64X2 2# 0#
  6521# -> wMaxWord64X2 2# 1#
  6522# -> wMaxWord64X2 2# 2#
  6523# -> wMaxWord64X2 2# 3#
  6524# -> wMaxWord64X2 3# 0#
  6525# -> wMaxWord64X2 3# 1#
  6526# -> wMaxWord64X2 3# 2#
  6527# -> wMaxWord64X2 3# 3#
  6528# -> wMinWord64X4 0# 0#
  6529# -> wMinWord64X4 0# 1#
  6530# -> wMinWord64X4 0# 2#
  6531# -> wMinWord64X4 0# 3#
  6532# -> wMinWord64X4 0# 4#
  6533# -> wMinWord64X4 0# 5#
  6534# -> wMinWord64X4 0# 6#
  6535# -> wMinWord64X4 0# 7#
  6536# -> wMinWord64X4 1# 0#
  6537# -> wMinWord64X4 1# 1#
  6538# -> wMinWord64X4 1# 2#
  6539# -> wMinWord64X4 1# 3#
  6540# -> wMinWord64X4 1# 4#
  6541# -> wMinWord64X4 1# 5#
  6542# -> wMinWord64X4 1# 6#
  6543# -> wMinWord64X4 1# 7#
  6544# -> wMinWord64X4 2# 0#
  6545# -> wMinWord64X4 2# 1#
  6546# -> wMinWord64X4 2# 2#
  6547# -> wMinWord64X4 2# 3#
  6548# -> wMinWord64X4 2# 4#
  6549# -> wMinWord64X4 2# 5#
  6550# -> wMinWord64X4 2# 6#
  6551# -> wMinWord64X4 2# 7#
  6552# -> wMinWord64X4 3# 0#
  6553# -> wMinWord64X4 3# 1#
  6554# -> wMinWord64X4 3# 2#
  6555# -> wMinWord64X4 3# 3#
  6556# -> wMinWord64X4 3# 4#
  6557# -> wMinWord64X4 3# 5#
  6558# -> wMinWord64X4 3# 6#
  6559# -> wMinWord64X4 3# 7#
  6560# -> wMaxWord64X4 0# 0#
  6561# -> wMaxWord64X4 0# 1#
  6562# -> wMaxWord64X4 0# 2#
  6563# -> wMaxWord64X4 0# 3#
  6564# -> wMaxWord64X4 0# 4#
  6565# -> wMaxWord64X4 0# 5#
  6566# -> wMaxWord64X4 0# 6#
  6567# -> wMaxWord64X4 0# 7#
  6568# -> wMaxWord64X4 1# 0#
  6569# -> wMaxWord64X4 1# 1#
  6570# -> wMaxWord64X4 1# 2#
  6571# -> wMaxWord64X4 1# 3#
  6572# -> wMaxWord64X4 1# 4#
  6573# -> wMaxWord64X4 1# 5#
  6574# -> wMaxWord64X4 1# 6#
  6575# -> wMaxWord64X4 1# 7#
  6576# -> wMaxWord64X4 2# 0#
  6577# -> wMaxWord64X4 2# 1#
  6578# -> wMaxWord64X4 2# 2#
  6579# -> wMaxWord64X4 2# 3#
  6580# -> wMaxWord64X4 2# 4#
  6581# -> wMaxWord64X4 2# 5#
  6582# -> wMaxWord64X4 2# 6#
  6583# -> wMaxWord64X4 2# 7#
  6584# -> wMaxWord64X4 3# 0#
  6585# -> wMaxWord64X4 3# 1#
  6586# -> wMaxWord64X4 3# 2#
  6587# -> wMaxWord64X4 3# 3#
  6588# -> wMaxWord64X4 3# 4#
  6589# -> wMaxWord64X4 3# 5#
  6590# -> wMaxWord64X4 3# 6#
  6591# -> wMaxWord64X4 3# 7#
  6592# -> wMinWord64X8 0# 0#
  6593# -> wMinWord64X8 0# 1#
  6594# -> wMinWord64X8 0# 2#
  6595# -> wMinWord64X8 0# 3#
  6596# -> wMinWord64X8 0# 4#
  6597# -> wMinWord64X8 0# 5#
  6598# -> wMinWord64X8 0# 6#
  6599# -> wMinWord64X8 0# 7#
  6600# -> wMinWord64X8 0# 8#
  6601# -> wMinWord64X8 0# 9#
  6602# -> wMinWord64X8 0# 10#
  6603# -> wMinWord64X8 0# 11#
  6604# -> wMinWord64X8 0# 12#
  6605# -> wMinWord64X8 0# 13#
  6606# -> wMinWord64X8 0# 14#
  6607# -> wMinWord64X8 0# 15#
  6608# -> wMinWord64X8 1# 0#
  6609# -> wMinWord64X8 1# 1#
  6610# -> wMinWord64X8 1# 2#
  6611# -> wMinWord64X8 1# 3#
  6612# -> wMinWord64X8 1# 4#
  6613# -> wMinWord64X8 1# 5#
  6614# -> wMinWord64X8 1# 6#
  6615# -> wMinWord64X8 1# 7#
  6616# -> wMinWord64X8 1# 8#
  6617# -> wMinWord64X8 1# 9#
  6618# -> wMinWord64X8 1# 10#
  6619# -> wMinWord64X8 1# 11#
  6620# -> wMinWord64X8 1# 12#
  6621# -> wMinWord64X8 1# 13#
  6622# -> wMinWord64X8 1# 14#
  6623# -> wMinWord64X8 1# 15#
  6624# -> wMinWord64X8 2# 0#
  6625# -> wMinWord64X8 2# 1#
  6626# -> wMinWord64X8 2# 2#
  6627# -> wMinWord64X8 2# 3#
  6628# -> wMinWord64X8 2# 4#
  6629# -> wMinWord64X8 2# 5#
  6630# -> wMinWord64X8 2# 6#
  6631# -> wMinWord64X8 2# 7#
  6632# -> wMinWord64X8 2# 8#
  6633# -> wMinWord64X8 2# 9#
  6634# -> wMinWord64X8 2# 10#
  6635# -> wMinWord64X8 2# 11#
  6636# -> wMinWord64X8 2# 12#
  6637# -> wMinWord64X8 2# 13#
  6638# -> wMinWord64X8 2# 14#
  6639# -> wMinWord64X8 2# 15#
  6640# -> wMinWord64X8 3# 0#
  6641# -> wMinWord64X8 3# 1#
  6642# -> wMinWord64X8 3# 2#
  6643# -> wMinWord64X8 3# 3#
  6644# -> wMinWord64X8 3# 4#
  6645# -> wMinWord64X8 3# 5#
  6646# -> wMinWord64X8 3# 6#
  6647# -> wMinWord64X8 3# 7#
  6648# -> wMinWord64X8 3# 8#
  6649# -> wMinWord64X8 3# 9#
  6650# -> wMinWord64X8 3# 10#
  6651# -> wMinWord64X8 3# 11#
  6652# -> wMinWord64X8 3# 12#
  6653# -> wMinWord64X8 3# 13#
  6654# -> wMinWord64X8 3# 14#
  6655# -> wMinWord64X8 3# 15#
  6656# -> wMaxWord64X8 0# 0#
  6657# -> wMaxWord64X8 0# 1#
  6658# -> wMaxWord64X8 0# 2#
  6659# -> wMaxWord64X8 0# 3#
  6660# -> wMaxWord64X8 0# 4#
  6661# -> wMaxWord64X8 0# 5#
  6662# -> wMaxWord64X8 0# 6#
  6663# -> wMaxWord64X8 0# 7#
  6664# -> wMaxWord64X8 0# 8#
  6665# -> wMaxWord64X8 0# 9#
  6666# -> wMaxWord64X8 0# 10#
  6667# -> wMaxWord64X8 0# 11#
  6668# -> wMaxWord64X8 0# 12#
  6669# -> wMaxWord64X8 0# 13#
  6670# -> wMaxWord64X8 0# 14#
  6671# -> wMaxWord64X8 0# 15#
  6672# -> wMaxWord64X8 1# 0#
  6673# -> wMaxWord64X8 1# 1#
  6674# -> wMaxWord64X8 1# 2#
  6675# -> wMaxWord64X8 1# 3#
  6676# -> wMaxWord64X8 1# 4#
  6677# -> wMaxWord64X8 1# 5#
  6678# -> wMaxWord64X8 1# 6#
  6679# -> wMaxWord64X8 1# 7#
  6680# -> wMaxWord64X8 1# 8#
  6681# -> wMaxWord64X8 1# 9#
  6682# -> wMaxWord64X8 1# 10#
  6683# -> wMaxWord64X8 1# 11#
  6684# -> wMaxWord64X8 1# 12#
  6685# -> wMaxWord64X8 1# 13#
  6686# -> wMaxWord64X8 1# 14#
  6687# -> wMaxWord64X8 1# 15#
  6688# -> wMaxWord64X8 2# 0#
  6689# -> wMaxWord64X8 2# 1#
  6690# -> wMaxWord64X8 2# 2#
  6691# -> wMaxWord64X8 2# 3#
  6692# -> wMaxWord64X8 2# 4#
  6693# -> wMaxWord64X8 2# 5#
  6694# -> wMaxWord64X8 2# 6#
  6695# -> wMaxWord64X8 2# 7#
  6696# -> wMaxWord64X8 2# 8#
  6697# -> wMaxWord64X8 2# 9#
  6698# -> wMaxWord64X8 2# 10#
  6699# -> wMaxWord64X8 2# 11#
  6700# -> wMaxWord64X8 2# 12#
  6701# -> wMaxWord64X8 2# 13#
  6702# -> wMaxWord64X8 2# 14#
  6703# -> wMaxWord64X8 2# 15#
  6704# -> wMaxWord64X8 3# 0#
  6705# -> wMaxWord64X8 3# 1#
  6706# -> wMaxWord64X8 3# 2#
  6707# -> wMaxWord64X8 3# 3#
  6708# -> wMaxWord64X8 3# 4#
  6709# -> wMaxWord64X8 3# 5#
  6710# -> wMaxWord64X8 3# 6#
  6711# -> wMaxWord64X8 3# 7#
  6712# -> wMaxWord64X8 3# 8#
  6713# -> wMaxWord64X8 3# 9#
  6714# -> wMaxWord64X8 3# 10#
  6715# -> wMaxWord64X8 3# 11#
  6716# -> wMaxWord64X8 3# 12#
  6717# -> wMaxWord64X8 3# 13#
  6718# -> wMaxWord64X8 3# 14#
  6719# -> wMaxWord64X8 3# 15#
  6720# -> wMinFloatX4 0# 0#
  6721# -> wMinFloatX4 0# 1#
  6722# -> wMinFloatX4 0# 2#
  6723# -> wMinFloatX4 0# 3#
  6724# -> wMinFloatX4 0# 4#
  6725# -> wMinFloatX4 0# 5#
  6726# -> wMinFloatX4 0# 6#
  6727# -> wMinFloatX4 0# 7#
  6728# -> wMinFloatX4 1# 0#
  6729# -> wMinFloatX4 1# 1#
  6730# -> wMinFloatX4 1# 2#
  6731# -> wMinFloatX4 1# 3#
  6732# -> wMinFloatX4 1# 4#
  6733# -> wMinFloatX4 1# 5#
  6734# -> wMinFloatX4 1# 6#
  6735# -> wMinFloatX4 1# 7#
  6736# -> wMinFloatX4 2# 0#
  6737# -> wMinFloatX4 2# 1#
  6738# -> wMinFloatX4 2# 2#
  6739# -> wMinFloatX4 2# 3#
  6740# -> wMinFloatX4 2# 4#
  6741# -> wMinFloatX4 2# 5#
  6742# -> wMinFloatX4 2# 6#
  6743# -> wMinFloatX4 2# 7#
  6744# -> wMinFloatX4 3# 0#
  6745# -> wMinFloatX4 3# 1#
  6746# -> wMinFloatX4 3# 2#
  6747# -> wMinFloatX4 3# 3#
  6748# -> wMinFloatX4 3# 4#
  6749# -> wMinFloatX4 3# 5#
  6750# -> wMinFloatX4 3# 6#
  6751# -> wMinFloatX4 3# 7#
  6752# -> wMinFloatX4 4# 0#
  6753# -> wMinFloatX4 4# 1#
  6754# -> wMinFloatX4 4# 2#
  6755# -> wMinFloatX4 4# 3#
  6756# -> wMinFloatX4 4# 4#
  6757# -> wMinFloatX4 4# 5#
  6758# -> wMinFloatX4 4# 6#
  6759# -> wMinFloatX4 4# 7#
  6760# -> wMinFloatX4 5# 0#
  6761# -> wMinFloatX4 5# 1#
  6762# -> wMinFloatX4 5# 2#
  6763# -> wMinFloatX4 5# 3#
  6764# -> wMinFloatX4 5# 4#
  6765# -> wMinFloatX4 5# 5#
  6766# -> wMinFloatX4 5# 6#
  6767# -> wMinFloatX4 5# 7#
  6768# -> wMinFloatX4 6# 0#
  6769# -> wMinFloatX4 6# 1#
  6770# -> wMinFloatX4 6# 2#
  6771# -> wMinFloatX4 6# 3#
  6772# -> wMinFloatX4 6# 4#
  6773# -> wMinFloatX4 6# 5#
  6774# -> wMinFloatX4 6# 6#
  6775# -> wMinFloatX4 6# 7#
  6776# -> wMinFloatX4 7# 0#
  6777# -> wMinFloatX4 7# 1#
  6778# -> wMinFloatX4 7# 2#
  6779# -> wMinFloatX4 7# 3#
  6780# -> wMinFloatX4 7# 4#
  6781# -> wMinFloatX4 7# 5#
  6782# -> wMinFloatX4 7# 6#
  6783# -> wMinFloatX4 7# 7#
  6784# -> wMaxFloatX4 0# 0#
  6785# -> wMaxFloatX4 0# 1#
  6786# -> wMaxFloatX4 0# 2#
  6787# -> wMaxFloatX4 0# 3#
  6788# -> wMaxFloatX4 0# 4#
  6789# -> wMaxFloatX4 0# 5#
  6790# -> wMaxFloatX4 0# 6#
  6791# -> wMaxFloatX4 0# 7#
  6792# -> wMaxFloatX4 1# 0#
  6793# -> wMaxFloatX4 1# 1#
  6794# -> wMaxFloatX4 1# 2#
  6795# -> wMaxFloatX4 1# 3#
  6796# -> wMaxFloatX4 1# 4#
  6797# -> wMaxFloatX4 1# 5#
  6798# -> wMaxFloatX4 1# 6#
  6799# -> wMaxFloatX4 1# 7#
  6800# -> wMaxFloatX4 2# 0#
  6801# -> wMaxFloatX4 2# 1#
  6802# -> wMaxFloatX4 2# 2#
  6803# -> wMaxFloatX4 2# 3#
  6804# -> wMaxFloatX4 2# 4#
  6805# -> wMaxFloatX4 2# 5#
  6806# -> wMaxFloatX4 2# 6#
  6807# -> wMaxFloatX4 2# 7#
  6808# -> wMaxFloatX4 3# 0#
  6809# -> wMaxFloatX4 3# 1#
  6810# -> wMaxFloatX4 3# 2#
  6811# -> wMaxFloatX4 3# 3#
  6812# -> wMaxFloatX4 3# 4#
  6813# -> wMaxFloatX4 3# 5#
  6814# -> wMaxFloatX4 3# 6#
  6815# -> wMaxFloatX4 3# 7#
  6816# -> wMaxFloatX4 4# 0#
  6817# -> wMaxFloatX4 4# 1#
  6818# -> wMaxFloatX4 4# 2#
  6819# -> wMaxFloatX4 4# 3#
  6820# -> wMaxFloatX4 4# 4#
  6821# -> wMaxFloatX4 4# 5#
  6822# -> wMaxFloatX4 4# 6#
  6823# -> wMaxFloatX4 4# 7#
  6824# -> wMaxFloatX4 5# 0#
  6825# -> wMaxFloatX4 5# 1#
  6826# -> wMaxFloatX4 5# 2#
  6827# -> wMaxFloatX4 5# 3#
  6828# -> wMaxFloatX4 5# 4#
  6829# -> wMaxFloatX4 5# 5#
  6830# -> wMaxFloatX4 5# 6#
  6831# -> wMaxFloatX4 5# 7#
  6832# -> wMaxFloatX4 6# 0#
  6833# -> wMaxFloatX4 6# 1#
  6834# -> wMaxFloatX4 6# 2#
  6835# -> wMaxFloatX4 6# 3#
  6836# -> wMaxFloatX4 6# 4#
  6837# -> wMaxFloatX4 6# 5#
  6838# -> wMaxFloatX4 6# 6#
  6839# -> wMaxFloatX4 6# 7#
  6840# -> wMaxFloatX4 7# 0#
  6841# -> wMaxFloatX4 7# 1#
  6842# -> wMaxFloatX4 7# 2#
  6843# -> wMaxFloatX4 7# 3#
  6844# -> wMaxFloatX4 7# 4#
  6845# -> wMaxFloatX4 7# 5#
  6846# -> wMaxFloatX4 7# 6#
  6847# -> wMaxFloatX4 7# 7#
  6848# -> wMinFloatX8 0# 0#
  6849# -> wMinFloatX8 0# 1#
  6850# -> wMinFloatX8 0# 2#
  6851# -> wMinFloatX8 0# 3#
  6852# -> wMinFloatX8 0# 4#
  6853# -> wMinFloatX8 0# 5#
  6854# -> wMinFloatX8 0# 6#
  6855# -> wMinFloatX8 0# 7#
  6856# -> wMinFloatX8 0# 8#
  6857# -> wMinFloatX8 0# 9#
  6858# -> wMinFloatX8 0# 10#
  6859# -> wMinFloatX8 0# 11#
  6860# -> wMinFloatX8 0# 12#
  6861# -> wMinFloatX8 0# 13#
  6862# -> wMinFloatX8 0# 14#
  6863# -> wMinFloatX8 0# 15#
  6864# -> wMinFloatX8 1# 0#
  6865# -> wMinFloatX8 1# 1#
  6866# -> wMinFloatX8 1# 2#
  6867# -> wMinFloatX8 1# 3#
  6868# -> wMinFloatX8 1# 4#
  6869# -> wMinFloatX8 1# 5#
  6870# -> wMinFloatX8 1# 6#
  6871# -> wMinFloatX8 1# 7#
  6872# -> wMinFloatX8 1# 8#
  6873# -> wMinFloatX8 1# 9#
  6874# -> wMinFloatX8 1# 10#
  6875# -> wMinFloatX8 1# 11#
  6876# -> wMinFloatX8 1# 12#
  6877# -> wMinFloatX8 1# 13#
  6878# -> wMinFloatX8 1# 14#
  6879# -> wMinFloatX8 1# 15#
  6880# -> wMinFloatX8 2# 0#
  6881# -> wMinFloatX8 2# 1#
  6882# -> wMinFloatX8 2# 2#
  6883# -> wMinFloatX8 2# 3#
  6884# -> wMinFloatX8 2# 4#
  6885# -> wMinFloatX8 2# 5#
  6886# -> wMinFloatX8 2# 6#
  6887# -> wMinFloatX8 2# 7#
  6888# -> wMinFloatX8 2# 8#
  6889# -> wMinFloatX8 2# 9#
  6890# -> wMinFloatX8 2# 10#
  6891# -> wMinFloatX8 2# 11#
  6892# -> wMinFloatX8 2# 12#
  6893# -> wMinFloatX8 2# 13#
  6894# -> wMinFloatX8 2# 14#
  6895# -> wMinFloatX8 2# 15#
  6896# -> wMinFloatX8 3# 0#
  6897# -> wMinFloatX8 3# 1#
  6898# -> wMinFloatX8 3# 2#
  6899# -> wMinFloatX8 3# 3#
  6900# -> wMinFloatX8 3# 4#
  6901# -> wMinFloatX8 3# 5#
  6902# -> wMinFloatX8 3# 6#
  6903# -> wMinFloatX8 3# 7#
  6904# -> wMinFloatX8 3# 8#
  6905# -> wMinFloatX8 3# 9#
  6906# -> wMinFloatX8 3# 10#
  6907# -> wMinFloatX8 3# 11#
  6908# -> wMinFloatX8 3# 12#
  6909# -> wMinFloatX8 3# 13#
  6910# -> wMinFloatX8 3# 14#
  6911# -> wMinFloatX8 3# 15#
  6912# -> wMinFloatX8 4# 0#
  6913# -> wMinFloatX8 4# 1#
  6914# -> wMinFloatX8 4# 2#
  6915# -> wMinFloatX8 4# 3#
  6916# -> wMinFloatX8 4# 4#
  6917# -> wMinFloatX8 4# 5#
  6918# -> wMinFloatX8 4# 6#
  6919# -> wMinFloatX8 4# 7#
  6920# -> wMinFloatX8 4# 8#
  6921# -> wMinFloatX8 4# 9#
  6922# -> wMinFloatX8 4# 10#
  6923# -> wMinFloatX8 4# 11#
  6924# -> wMinFloatX8 4# 12#
  6925# -> wMinFloatX8 4# 13#
  6926# -> wMinFloatX8 4# 14#
  6927# -> wMinFloatX8 4# 15#
  6928# -> wMinFloatX8 5# 0#
  6929# -> wMinFloatX8 5# 1#
  6930# -> wMinFloatX8 5# 2#
  6931# -> wMinFloatX8 5# 3#
  6932# -> wMinFloatX8 5# 4#
  6933# -> wMinFloatX8 5# 5#
  6934# -> wMinFloatX8 5# 6#
  6935# -> wMinFloatX8 5# 7#
  6936# -> wMinFloatX8 5# 8#
  6937# -> wMinFloatX8 5# 9#
  6938# -> wMinFloatX8 5# 10#
  6939# -> wMinFloatX8 5# 11#
  6940# -> wMinFloatX8 5# 12#
  6941# -> wMinFloatX8 5# 13#
  6942# -> wMinFloatX8 5# 14#
  6943# -> wMinFloatX8 5# 15#
  6944# -> wMinFloatX8 6# 0#
  6945# -> wMinFloatX8 6# 1#
  6946# -> wMinFloatX8 6# 2#
  6947# -> wMinFloatX8 6# 3#
  6948# -> wMinFloatX8 6# 4#
  6949# -> wMinFloatX8 6# 5#
  6950# -> wMinFloatX8 6# 6#
  6951# -> wMinFloatX8 6# 7#
  6952# -> wMinFloatX8 6# 8#
  6953# -> wMinFloatX8 6# 9#
  6954# -> wMinFloatX8 6# 10#
  6955# -> wMinFloatX8 6# 11#
  6956# -> wMinFloatX8 6# 12#
  6957# -> wMinFloatX8 6# 13#
  6958# -> wMinFloatX8 6# 14#
  6959# -> wMinFloatX8 6# 15#
  6960# -> wMinFloatX8 7# 0#
  6961# -> wMinFloatX8 7# 1#
  6962# -> wMinFloatX8 7# 2#
  6963# -> wMinFloatX8 7# 3#
  6964# -> wMinFloatX8 7# 4#
  6965# -> wMinFloatX8 7# 5#
  6966# -> wMinFloatX8 7# 6#
  6967# -> wMinFloatX8 7# 7#
  6968# -> wMinFloatX8 7# 8#
  6969# -> wMinFloatX8 7# 9#
  6970# -> wMinFloatX8 7# 10#
  6971# -> wMinFloatX8 7# 11#
  6972# -> wMinFloatX8 7# 12#
  6973# -> wMinFloatX8 7# 13#
  6974# -> wMinFloatX8 7# 14#
  6975# -> wMinFloatX8 7# 15#
  6976# -> wMaxFloatX8 0# 0#
  6977# -> wMaxFloatX8 0# 1#
  6978# -> wMaxFloatX8 0# 2#
  6979# -> wMaxFloatX8 0# 3#
  6980# -> wMaxFloatX8 0# 4#
  6981# -> wMaxFloatX8 0# 5#
  6982# -> wMaxFloatX8 0# 6#
  6983# -> wMaxFloatX8 0# 7#
  6984# -> wMaxFloatX8 0# 8#
  6985# -> wMaxFloatX8 0# 9#
  6986# -> wMaxFloatX8 0# 10#
  6987# -> wMaxFloatX8 0# 11#
  6988# -> wMaxFloatX8 0# 12#
  6989# -> wMaxFloatX8 0# 13#
  6990# -> wMaxFloatX8 0# 14#
  6991# -> wMaxFloatX8 0# 15#
  6992# -> wMaxFloatX8 1# 0#
  6993# -> wMaxFloatX8 1# 1#
  6994# -> wMaxFloatX8 1# 2#
  6995# -> wMaxFloatX8 1# 3#
  6996# -> wMaxFloatX8 1# 4#
  6997# -> wMaxFloatX8 1# 5#
  6998# -> wMaxFloatX8 1# 6#
  6999# -> wMaxFloatX8 1# 7#
  7000# -> wMaxFloatX8 1# 8#
  7001# -> wMaxFloatX8 1# 9#
  7002# -> wMaxFloatX8 1# 10#
  7003# -> wMaxFloatX8 1# 11#
  7004# -> wMaxFloatX8 1# 12#
  7005# -> wMaxFloatX8 1# 13#
  7006# -> wMaxFloatX8 1# 14#
  7007# -> wMaxFloatX8 1# 15#
  7008# -> wMaxFloatX8 2# 0#
  7009# -> wMaxFloatX8 2# 1#
  7010# -> wMaxFloatX8 2# 2#
  7011# -> wMaxFloatX8 2# 3#
  7012# -> wMaxFloatX8 2# 4#
  7013# -> wMaxFloatX8 2# 5#
  7014# -> wMaxFloatX8 2# 6#
  7015# -> wMaxFloatX8 2# 7#
  7016# -> wMaxFloatX8 2# 8#
  7017# -> wMaxFloatX8 2# 9#
  7018# -> wMaxFloatX8 2# 10#
  7019# -> wMaxFloatX8 2# 11#
  7020# -> wMaxFloatX8 2# 12#
  7021# -> wMaxFloatX8 2# 13#
  7022# -> wMaxFloatX8 2# 14#
  7023# -> wMaxFloatX8 2# 15#
  7024# -> wMaxFloatX8 3# 0#
  7025# -> wMaxFloatX8 3# 1#
  7026# -> wMaxFloatX8 3# 2#
  7027# -> wMaxFloatX8 3# 3#
  7028# -> wMaxFloatX8 3# 4#
  7029# -> wMaxFloatX8 3# 5#
  7030# -> wMaxFloatX8 3# 6#
  7031# -> wMaxFloatX8 3# 7#
  7032# -> wMaxFloatX8 3# 8#
  7033# -> wMaxFloatX8 3# 9#
  7034# -> wMaxFloatX8 3# 10#
  7035# -> wMaxFloatX8 3# 11#
  7036# -> wMaxFloatX8 3# 12#
  7037# -> wMaxFloatX8 3# 13#
  7038# -> wMaxFloatX8 3# 14#
  7039# -> wMaxFloatX8 3# 15#
  7040# -> wMaxFloatX8 4# 0#
  7041# -> wMaxFloatX8 4# 1#
  7042# -> wMaxFloatX8 4# 2#
  7043# -> wMaxFloatX8 4# 3#
  7044# -> wMaxFloatX8 4# 4#
  7045# -> wMaxFloatX8 4# 5#
  7046# -> wMaxFloatX8 4# 6#
  7047# -> wMaxFloatX8 4# 7#
  7048# -> wMaxFloatX8 4# 8#
  7049# -> wMaxFloatX8 4# 9#
  7050# -> wMaxFloatX8 4# 10#
  7051# -> wMaxFloatX8 4# 11#
  7052# -> wMaxFloatX8 4# 12#
  7053# -> wMaxFloatX8 4# 13#
  7054# -> wMaxFloatX8 4# 14#
  7055# -> wMaxFloatX8 4# 15#
  7056# -> wMaxFloatX8 5# 0#
  7057# -> wMaxFloatX8 5# 1#
  7058# -> wMaxFloatX8 5# 2#
  7059# -> wMaxFloatX8 5# 3#
  7060# -> wMaxFloatX8 5# 4#
  7061# -> wMaxFloatX8 5# 5#
  7062# -> wMaxFloatX8 5# 6#
  7063# -> wMaxFloatX8 5# 7#
  7064# -> wMaxFloatX8 5# 8#
  7065# -> wMaxFloatX8 5# 9#
  7066# -> wMaxFloatX8 5# 10#
  7067# -> wMaxFloatX8 5# 11#
  7068# -> wMaxFloatX8 5# 12#
  7069# -> wMaxFloatX8 5# 13#
  7070# -> wMaxFloatX8 5# 14#
  7071# -> wMaxFloatX8 5# 15#
  7072# -> wMaxFloatX8 6# 0#
  7073# -> wMaxFloatX8 6# 1#
  7074# -> wMaxFloatX8 6# 2#
  7075# -> wMaxFloatX8 6# 3#
  7076# -> wMaxFloatX8 6# 4#
  7077# -> wMaxFloatX8 6# 5#
  7078# -> wMaxFloatX8 6# 6#
  7079# -> wMaxFloatX8 6# 7#
  7080# -> wMaxFloatX8 6# 8#
  7081# -> wMaxFloatX8 6# 9#
  7082# -> wMaxFloatX8 6# 10#
  7083# -> wMaxFloatX8 6# 11#
  7084# -> wMaxFloatX8 6# 12#
  7085# -> wMaxFloatX8 6# 13#
  7086# -> wMaxFloatX8 6# 14#
  7087# -> wMaxFloatX8 6# 15#
  7088# -> wMaxFloatX8 7# 0#
  7089# -> wMaxFloatX8 7# 1#
  7090# -> wMaxFloatX8 7# 2#
  7091# -> wMaxFloatX8 7# 3#
  7092# -> wMaxFloatX8 7# 4#
  7093# -> wMaxFloatX8 7# 5#
  7094# -> wMaxFloatX8 7# 6#
  7095# -> wMaxFloatX8 7# 7#
  7096# -> wMaxFloatX8 7# 8#
  7097# -> wMaxFloatX8 7# 9#
  7098# -> wMaxFloatX8 7# 10#
  7099# -> wMaxFloatX8 7# 11#
  7100# -> wMaxFloatX8 7# 12#
  7101# -> wMaxFloatX8 7# 13#
  7102# -> wMaxFloatX8 7# 14#
  7103# -> wMaxFloatX8 7# 15#
  7104# -> wMinFloatX16 0# 0#
  7105# -> wMinFloatX16 0# 1#
  7106# -> wMinFloatX16 0# 2#
  7107# -> wMinFloatX16 0# 3#
  7108# -> wMinFloatX16 0# 4#
  7109# -> wMinFloatX16 0# 5#
  7110# -> wMinFloatX16 0# 6#
  7111# -> wMinFloatX16 0# 7#
  7112# -> wMinFloatX16 0# 8#
  7113# -> wMinFloatX16 0# 9#
  7114# -> wMinFloatX16 0# 10#
  7115# -> wMinFloatX16 0# 11#
  7116# -> wMinFloatX16 0# 12#
  7117# -> wMinFloatX16 0# 13#
  7118# -> wMinFloatX16 0# 14#
  7119# -> wMinFloatX16 0# 15#
  7120# -> wMinFloatX16 0# 16#
  7121# -> wMinFloatX16 0# 17#
  7122# -> wMinFloatX16 0# 18#
  7123# -> wMinFloatX16 0# 19#
  7124# -> wMinFloatX16 0# 20#
  7125# -> wMinFloatX16 0# 21#
  7126# -> wMinFloatX16 0# 22#
  7127# -> wMinFloatX16 0# 23#
  7128# -> wMinFloatX16 0# 24#
  7129# -> wMinFloatX16 0# 25#
  7130# -> wMinFloatX16 0# 26#
  7131# -> wMinFloatX16 0# 27#
  7132# -> wMinFloatX16 0# 28#
  7133# -> wMinFloatX16 0# 29#
  7134# -> wMinFloatX16 0# 30#
  7135# -> wMinFloatX16 0# 31#
  7136# -> wMinFloatX16 1# 0#
  7137# -> wMinFloatX16 1# 1#
  7138# -> wMinFloatX16 1# 2#
  7139# -> wMinFloatX16 1# 3#
  7140# -> wMinFloatX16 1# 4#
  7141# -> wMinFloatX16 1# 5#
  7142# -> wMinFloatX16 1# 6#
  7143# -> wMinFloatX16 1# 7#
  7144# -> wMinFloatX16 1# 8#
  7145# -> wMinFloatX16 1# 9#
  7146# -> wMinFloatX16 1# 10#
  7147# -> wMinFloatX16 1# 11#
  7148# -> wMinFloatX16 1# 12#
  7149# -> wMinFloatX16 1# 13#
  7150# -> wMinFloatX16 1# 14#
  7151# -> wMinFloatX16 1# 15#
  7152# -> wMinFloatX16 1# 16#
  7153# -> wMinFloatX16 1# 17#
  7154# -> wMinFloatX16 1# 18#
  7155# -> wMinFloatX16 1# 19#
  7156# -> wMinFloatX16 1# 20#
  7157# -> wMinFloatX16 1# 21#
  7158# -> wMinFloatX16 1# 22#
  7159# -> wMinFloatX16 1# 23#
  7160# -> wMinFloatX16 1# 24#
  7161# -> wMinFloatX16 1# 25#
  7162# -> wMinFloatX16 1# 26#
  7163# -> wMinFloatX16 1# 27#
  7164# -> wMinFloatX16 1# 28#
  7165# -> wMinFloatX16 1# 29#
  7166# -> wMinFloatX16 1# 30#
  7167# -> wMinFloatX16 1# 31#
  7168# -> wMinFloatX16 2# 0#
  7169# -> wMinFloatX16 2# 1#
  7170# -> wMinFloatX16 2# 2#
  7171# -> wMinFloatX16 2# 3#
  7172# -> wMinFloatX16 2# 4#
  7173# -> wMinFloatX16 2# 5#
  7174# -> wMinFloatX16 2# 6#
  7175# -> wMinFloatX16 2# 7#
  7176# -> wMinFloatX16 2# 8#
  7177# -> wMinFloatX16 2# 9#
  7178# -> wMinFloatX16 2# 10#
  7179# -> wMinFloatX16 2# 11#
  7180# -> wMinFloatX16 2# 12#
  7181# -> wMinFloatX16 2# 13#
  7182# -> wMinFloatX16 2# 14#
  7183# -> wMinFloatX16 2# 15#
  7184# -> wMinFloatX16 2# 16#
  7185# -> wMinFloatX16 2# 17#
  7186# -> wMinFloatX16 2# 18#
  7187# -> wMinFloatX16 2# 19#
  7188# -> wMinFloatX16 2# 20#
  7189# -> wMinFloatX16 2# 21#
  7190# -> wMinFloatX16 2# 22#
  7191# -> wMinFloatX16 2# 23#
  7192# -> wMinFloatX16 2# 24#
  7193# -> wMinFloatX16 2# 25#
  7194# -> wMinFloatX16 2# 26#
  7195# -> wMinFloatX16 2# 27#
  7196# -> wMinFloatX16 2# 28#
  7197# -> wMinFloatX16 2# 29#
  7198# -> wMinFloatX16 2# 30#
  7199# -> wMinFloatX16 2# 31#
  7200# -> wMinFloatX16 3# 0#
  7201# -> wMinFloatX16 3# 1#
  7202# -> wMinFloatX16 3# 2#
  7203# -> wMinFloatX16 3# 3#
  7204# -> wMinFloatX16 3# 4#
  7205# -> wMinFloatX16 3# 5#
  7206# -> wMinFloatX16 3# 6#
  7207# -> wMinFloatX16 3# 7#
  7208# -> wMinFloatX16 3# 8#
  7209# -> wMinFloatX16 3# 9#
  7210# -> wMinFloatX16 3# 10#
  7211# -> wMinFloatX16 3# 11#
  7212# -> wMinFloatX16 3# 12#
  7213# -> wMinFloatX16 3# 13#
  7214# -> wMinFloatX16 3# 14#
  7215# -> wMinFloatX16 3# 15#
  7216# -> wMinFloatX16 3# 16#
  7217# -> wMinFloatX16 3# 17#
  7218# -> wMinFloatX16 3# 18#
  7219# -> wMinFloatX16 3# 19#
  7220# -> wMinFloatX16 3# 20#
  7221# -> wMinFloatX16 3# 21#
  7222# -> wMinFloatX16 3# 22#
  7223# -> wMinFloatX16 3# 23#
  7224# -> wMinFloatX16 3# 24#
  7225# -> wMinFloatX16 3# 25#
  7226# -> wMinFloatX16 3# 26#
  7227# -> wMinFloatX16 3# 27#
  7228# -> wMinFloatX16 3# 28#
  7229# -> wMinFloatX16 3# 29#
  7230# -> wMinFloatX16 3# 30#
  7231# -> wMinFloatX16 3# 31#
  7232# -> wMinFloatX16 4# 0#
  7233# -> wMinFloatX16 4# 1#
  7234# -> wMinFloatX16 4# 2#
  7235# -> wMinFloatX16 4# 3#
  7236# -> wMinFloatX16 4# 4#
  7237# -> wMinFloatX16 4# 5#
  7238# -> wMinFloatX16 4# 6#
  7239# -> wMinFloatX16 4# 7#
  7240# -> wMinFloatX16 4# 8#
  7241# -> wMinFloatX16 4# 9#
  7242# -> wMinFloatX16 4# 10#
  7243# -> wMinFloatX16 4# 11#
  7244# -> wMinFloatX16 4# 12#
  7245# -> wMinFloatX16 4# 13#
  7246# -> wMinFloatX16 4# 14#
  7247# -> wMinFloatX16 4# 15#
  7248# -> wMinFloatX16 4# 16#
  7249# -> wMinFloatX16 4# 17#
  7250# -> wMinFloatX16 4# 18#
  7251# -> wMinFloatX16 4# 19#
  7252# -> wMinFloatX16 4# 20#
  7253# -> wMinFloatX16 4# 21#
  7254# -> wMinFloatX16 4# 22#
  7255# -> wMinFloatX16 4# 23#
  7256# -> wMinFloatX16 4# 24#
  7257# -> wMinFloatX16 4# 25#
  7258# -> wMinFloatX16 4# 26#
  7259# -> wMinFloatX16 4# 27#
  7260# -> wMinFloatX16 4# 28#
  7261# -> wMinFloatX16 4# 29#
  7262# -> wMinFloatX16 4# 30#
  7263# -> wMinFloatX16 4# 31#
  7264# -> wMinFloatX16 5# 0#
  7265# -> wMinFloatX16 5# 1#
  7266# -> wMinFloatX16 5# 2#
  7267# -> wMinFloatX16 5# 3#
  7268# -> wMinFloatX16 5# 4#
  7269# -> wMinFloatX16 5# 5#
  7270# -> wMinFloatX16 5# 6#
  7271# -> wMinFloatX16 5# 7#
  7272# -> wMinFloatX16 5# 8#
  7273# -> wMinFloatX16 5# 9#
  7274# -> wMinFloatX16 5# 10#
  7275# -> wMinFloatX16 5# 11#
  7276# -> wMinFloatX16 5# 12#
  7277# -> wMinFloatX16 5# 13#
  7278# -> wMinFloatX16 5# 14#
  7279# -> wMinFloatX16 5# 15#
  7280# -> wMinFloatX16 5# 16#
  7281# -> wMinFloatX16 5# 17#
  7282# -> wMinFloatX16 5# 18#
  7283# -> wMinFloatX16 5# 19#
  7284# -> wMinFloatX16 5# 20#
  7285# -> wMinFloatX16 5# 21#
  7286# -> wMinFloatX16 5# 22#
  7287# -> wMinFloatX16 5# 23#
  7288# -> wMinFloatX16 5# 24#
  7289# -> wMinFloatX16 5# 25#
  7290# -> wMinFloatX16 5# 26#
  7291# -> wMinFloatX16 5# 27#
  7292# -> wMinFloatX16 5# 28#
  7293# -> wMinFloatX16 5# 29#
  7294# -> wMinFloatX16 5# 30#
  7295# -> wMinFloatX16 5# 31#
  7296# -> wMinFloatX16 6# 0#
  7297# -> wMinFloatX16 6# 1#
  7298# -> wMinFloatX16 6# 2#
  7299# -> wMinFloatX16 6# 3#
  7300# -> wMinFloatX16 6# 4#
  7301# -> wMinFloatX16 6# 5#
  7302# -> wMinFloatX16 6# 6#
  7303# -> wMinFloatX16 6# 7#
  7304# -> wMinFloatX16 6# 8#
  7305# -> wMinFloatX16 6# 9#
  7306# -> wMinFloatX16 6# 10#
  7307# -> wMinFloatX16 6# 11#
  7308# -> wMinFloatX16 6# 12#
  7309# -> wMinFloatX16 6# 13#
  7310# -> wMinFloatX16 6# 14#
  7311# -> wMinFloatX16 6# 15#
  7312# -> wMinFloatX16 6# 16#
  7313# -> wMinFloatX16 6# 17#
  7314# -> wMinFloatX16 6# 18#
  7315# -> wMinFloatX16 6# 19#
  7316# -> wMinFloatX16 6# 20#
  7317# -> wMinFloatX16 6# 21#
  7318# -> wMinFloatX16 6# 22#
  7319# -> wMinFloatX16 6# 23#
  7320# -> wMinFloatX16 6# 24#
  7321# -> wMinFloatX16 6# 25#
  7322# -> wMinFloatX16 6# 26#
  7323# -> wMinFloatX16 6# 27#
  7324# -> wMinFloatX16 6# 28#
  7325# -> wMinFloatX16 6# 29#
  7326# -> wMinFloatX16 6# 30#
  7327# -> wMinFloatX16 6# 31#
  7328# -> wMinFloatX16 7# 0#
  7329# -> wMinFloatX16 7# 1#
  7330# -> wMinFloatX16 7# 2#
  7331# -> wMinFloatX16 7# 3#
  7332# -> wMinFloatX16 7# 4#
  7333# -> wMinFloatX16 7# 5#
  7334# -> wMinFloatX16 7# 6#
  7335# -> wMinFloatX16 7# 7#
  7336# -> wMinFloatX16 7# 8#
  7337# -> wMinFloatX16 7# 9#
  7338# -> wMinFloatX16 7# 10#
  7339# -> wMinFloatX16 7# 11#
  7340# -> wMinFloatX16 7# 12#
  7341# -> wMinFloatX16 7# 13#
  7342# -> wMinFloatX16 7# 14#
  7343# -> wMinFloatX16 7# 15#
  7344# -> wMinFloatX16 7# 16#
  7345# -> wMinFloatX16 7# 17#
  7346# -> wMinFloatX16 7# 18#
  7347# -> wMinFloatX16 7# 19#
  7348# -> wMinFloatX16 7# 20#
  7349# -> wMinFloatX16 7# 21#
  7350# -> wMinFloatX16 7# 22#
  7351# -> wMinFloatX16 7# 23#
  7352# -> wMinFloatX16 7# 24#
  7353# -> wMinFloatX16 7# 25#
  7354# -> wMinFloatX16 7# 26#
  7355# -> wMinFloatX16 7# 27#
  7356# -> wMinFloatX16 7# 28#
  7357# -> wMinFloatX16 7# 29#
  7358# -> wMinFloatX16 7# 30#
  7359# -> wMinFloatX16 7# 31#
  7360# -> wMaxFloatX16 0# 0#
  7361# -> wMaxFloatX16 0# 1#
  7362# -> wMaxFloatX16 0# 2#
  7363# -> wMaxFloatX16 0# 3#
  7364# -> wMaxFloatX16 0# 4#
  7365# -> wMaxFloatX16 0# 5#
  7366# -> wMaxFloatX16 0# 6#
  7367# -> wMaxFloatX16 0# 7#
  7368# -> wMaxFloatX16 0# 8#
  7369# -> wMaxFloatX16 0# 9#
  7370# -> wMaxFloatX16 0# 10#
  7371# -> wMaxFloatX16 0# 11#
  7372# -> wMaxFloatX16 0# 12#
  7373# -> wMaxFloatX16 0# 13#
  7374# -> wMaxFloatX16 0# 14#
  7375# -> wMaxFloatX16 0# 15#
  7376# -> wMaxFloatX16 0# 16#
  7377# -> wMaxFloatX16 0# 17#
  7378# -> wMaxFloatX16 0# 18#
  7379# -> wMaxFloatX16 0# 19#
  7380# -> wMaxFloatX16 0# 20#
  7381# -> wMaxFloatX16 0# 21#
  7382# -> wMaxFloatX16 0# 22#
  7383# -> wMaxFloatX16 0# 23#
  7384# -> wMaxFloatX16 0# 24#
  7385# -> wMaxFloatX16 0# 25#
  7386# -> wMaxFloatX16 0# 26#
  7387# -> wMaxFloatX16 0# 27#
  7388# -> wMaxFloatX16 0# 28#
  7389# -> wMaxFloatX16 0# 29#
  7390# -> wMaxFloatX16 0# 30#
  7391# -> wMaxFloatX16 0# 31#
  7392# -> wMaxFloatX16 1# 0#
  7393# -> wMaxFloatX16 1# 1#
  7394# -> wMaxFloatX16 1# 2#
  7395# -> wMaxFloatX16 1# 3#
  7396# -> wMaxFloatX16 1# 4#
  7397# -> wMaxFloatX16 1# 5#
  7398# -> wMaxFloatX16 1# 6#
  7399# -> wMaxFloatX16 1# 7#
  7400# -> wMaxFloatX16 1# 8#
  7401# -> wMaxFloatX16 1# 9#
  7402# -> wMaxFloatX16 1# 10#
  7403# -> wMaxFloatX16 1# 11#
  7404# -> wMaxFloatX16 1# 12#
  7405# -> wMaxFloatX16 1# 13#
  7406# -> wMaxFloatX16 1# 14#
  7407# -> wMaxFloatX16 1# 15#
  7408# -> wMaxFloatX16 1# 16#
  7409# -> wMaxFloatX16 1# 17#
  7410# -> wMaxFloatX16 1# 18#
  7411# -> wMaxFloatX16 1# 19#
  7412# -> wMaxFloatX16 1# 20#
  7413# -> wMaxFloatX16 1# 21#
  7414# -> wMaxFloatX16 1# 22#
  7415# -> wMaxFloatX16 1# 23#
  7416# -> wMaxFloatX16 1# 24#
  7417# -> wMaxFloatX16 1# 25#
  7418# -> wMaxFloatX16 1# 26#
  7419# -> wMaxFloatX16 1# 27#
  7420# -> wMaxFloatX16 1# 28#
  7421# -> wMaxFloatX16 1# 29#
  7422# -> wMaxFloatX16 1# 30#
  7423# -> wMaxFloatX16 1# 31#
  7424# -> wMaxFloatX16 2# 0#
  7425# -> wMaxFloatX16 2# 1#
  7426# -> wMaxFloatX16 2# 2#
  7427# -> wMaxFloatX16 2# 3#
  7428# -> wMaxFloatX16 2# 4#
  7429# -> wMaxFloatX16 2# 5#
  7430# -> wMaxFloatX16 2# 6#
  7431# -> wMaxFloatX16 2# 7#
  7432# -> wMaxFloatX16 2# 8#
  7433# -> wMaxFloatX16 2# 9#
  7434# -> wMaxFloatX16 2# 10#
  7435# -> wMaxFloatX16 2# 11#
  7436# -> wMaxFloatX16 2# 12#
  7437# -> wMaxFloatX16 2# 13#
  7438# -> wMaxFloatX16 2# 14#
  7439# -> wMaxFloatX16 2# 15#
  7440# -> wMaxFloatX16 2# 16#
  7441# -> wMaxFloatX16 2# 17#
  7442# -> wMaxFloatX16 2# 18#
  7443# -> wMaxFloatX16 2# 19#
  7444# -> wMaxFloatX16 2# 20#
  7445# -> wMaxFloatX16 2# 21#
  7446# -> wMaxFloatX16 2# 22#
  7447# -> wMaxFloatX16 2# 23#
  7448# -> wMaxFloatX16 2# 24#
  7449# -> wMaxFloatX16 2# 25#
  7450# -> wMaxFloatX16 2# 26#
  7451# -> wMaxFloatX16 2# 27#
  7452# -> wMaxFloatX16 2# 28#
  7453# -> wMaxFloatX16 2# 29#
  7454# -> wMaxFloatX16 2# 30#
  7455# -> wMaxFloatX16 2# 31#
  7456# -> wMaxFloatX16 3# 0#
  7457# -> wMaxFloatX16 3# 1#
  7458# -> wMaxFloatX16 3# 2#
  7459# -> wMaxFloatX16 3# 3#
  7460# -> wMaxFloatX16 3# 4#
  7461# -> wMaxFloatX16 3# 5#
  7462# -> wMaxFloatX16 3# 6#
  7463# -> wMaxFloatX16 3# 7#
  7464# -> wMaxFloatX16 3# 8#
  7465# -> wMaxFloatX16 3# 9#
  7466# -> wMaxFloatX16 3# 10#
  7467# -> wMaxFloatX16 3# 11#
  7468# -> wMaxFloatX16 3# 12#
  7469# -> wMaxFloatX16 3# 13#
  7470# -> wMaxFloatX16 3# 14#
  7471# -> wMaxFloatX16 3# 15#
  7472# -> wMaxFloatX16 3# 16#
  7473# -> wMaxFloatX16 3# 17#
  7474# -> wMaxFloatX16 3# 18#
  7475# -> wMaxFloatX16 3# 19#
  7476# -> wMaxFloatX16 3# 20#
  7477# -> wMaxFloatX16 3# 21#
  7478# -> wMaxFloatX16 3# 22#
  7479# -> wMaxFloatX16 3# 23#
  7480# -> wMaxFloatX16 3# 24#
  7481# -> wMaxFloatX16 3# 25#
  7482# -> wMaxFloatX16 3# 26#
  7483# -> wMaxFloatX16 3# 27#
  7484# -> wMaxFloatX16 3# 28#
  7485# -> wMaxFloatX16 3# 29#
  7486# -> wMaxFloatX16 3# 30#
  7487# -> wMaxFloatX16 3# 31#
  7488# -> wMaxFloatX16 4# 0#
  7489# -> wMaxFloatX16 4# 1#
  7490# -> wMaxFloatX16 4# 2#
  7491# -> wMaxFloatX16 4# 3#
  7492# -> wMaxFloatX16 4# 4#
  7493# -> wMaxFloatX16 4# 5#
  7494# -> wMaxFloatX16 4# 6#
  7495# -> wMaxFloatX16 4# 7#
  7496# -> wMaxFloatX16 4# 8#
  7497# -> wMaxFloatX16 4# 9#
  7498# -> wMaxFloatX16 4# 10#
  7499# -> wMaxFloatX16 4# 11#
  7500# -> wMaxFloatX16 4# 12#
  7501# -> wMaxFloatX16 4# 13#
  7502# -> wMaxFloatX16 4# 14#
  7503# -> wMaxFloatX16 4# 15#
  7504# -> wMaxFloatX16 4# 16#
  7505# -> wMaxFloatX16 4# 17#
  7506# -> wMaxFloatX16 4# 18#
  7507# -> wMaxFloatX16 4# 19#
  7508# -> wMaxFloatX16 4# 20#
  7509# -> wMaxFloatX16 4# 21#
  7510# -> wMaxFloatX16 4# 22#
  7511# -> wMaxFloatX16 4# 23#
  7512# -> wMaxFloatX16 4# 24#
  7513# -> wMaxFloatX16 4# 25#
  7514# -> wMaxFloatX16 4# 26#
  7515# -> wMaxFloatX16 4# 27#
  7516# -> wMaxFloatX16 4# 28#
  7517# -> wMaxFloatX16 4# 29#
  7518# -> wMaxFloatX16 4# 30#
  7519# -> wMaxFloatX16 4# 31#
  7520# -> wMaxFloatX16 5# 0#
  7521# -> wMaxFloatX16 5# 1#
  7522# -> wMaxFloatX16 5# 2#
  7523# -> wMaxFloatX16 5# 3#
  7524# -> wMaxFloatX16 5# 4#
  7525# -> wMaxFloatX16 5# 5#
  7526# -> wMaxFloatX16 5# 6#
  7527# -> wMaxFloatX16 5# 7#
  7528# -> wMaxFloatX16 5# 8#
  7529# -> wMaxFloatX16 5# 9#
  7530# -> wMaxFloatX16 5# 10#
  7531# -> wMaxFloatX16 5# 11#
  7532# -> wMaxFloatX16 5# 12#
  7533# -> wMaxFloatX16 5# 13#
  7534# -> wMaxFloatX16 5# 14#
  7535# -> wMaxFloatX16 5# 15#
  7536# -> wMaxFloatX16 5# 16#
  7537# -> wMaxFloatX16 5# 17#
  7538# -> wMaxFloatX16 5# 18#
  7539# -> wMaxFloatX16 5# 19#
  7540# -> wMaxFloatX16 5# 20#
  7541# -> wMaxFloatX16 5# 21#
  7542# -> wMaxFloatX16 5# 22#
  7543# -> wMaxFloatX16 5# 23#
  7544# -> wMaxFloatX16 5# 24#
  7545# -> wMaxFloatX16 5# 25#
  7546# -> wMaxFloatX16 5# 26#
  7547# -> wMaxFloatX16 5# 27#
  7548# -> wMaxFloatX16 5# 28#
  7549# -> wMaxFloatX16 5# 29#
  7550# -> wMaxFloatX16 5# 30#
  7551# -> wMaxFloatX16 5# 31#
  7552# -> wMaxFloatX16 6# 0#
  7553# -> wMaxFloatX16 6# 1#
  7554# -> wMaxFloatX16 6# 2#
  7555# -> wMaxFloatX16 6# 3#
  7556# -> wMaxFloatX16 6# 4#
  7557# -> wMaxFloatX16 6# 5#
  7558# -> wMaxFloatX16 6# 6#
  7559# -> wMaxFloatX16 6# 7#
  7560# -> wMaxFloatX16 6# 8#
  7561# -> wMaxFloatX16 6# 9#
  7562# -> wMaxFloatX16 6# 10#
  7563# -> wMaxFloatX16 6# 11#
  7564# -> wMaxFloatX16 6# 12#
  7565# -> wMaxFloatX16 6# 13#
  7566# -> wMaxFloatX16 6# 14#
  7567# -> wMaxFloatX16 6# 15#
  7568# -> wMaxFloatX16 6# 16#
  7569# -> wMaxFloatX16 6# 17#
  7570# -> wMaxFloatX16 6# 18#
  7571# -> wMaxFloatX16 6# 19#
  7572# -> wMaxFloatX16 6# 20#
  7573# -> wMaxFloatX16 6# 21#
  7574# -> wMaxFloatX16 6# 22#
  7575# -> wMaxFloatX16 6# 23#
  7576# -> wMaxFloatX16 6# 24#
  7577# -> wMaxFloatX16 6# 25#
  7578# -> wMaxFloatX16 6# 26#
  7579# -> wMaxFloatX16 6# 27#
  7580# -> wMaxFloatX16 6# 28#
  7581# -> wMaxFloatX16 6# 29#
  7582# -> wMaxFloatX16 6# 30#
  7583# -> wMaxFloatX16 6# 31#
  7584# -> wMaxFloatX16 7# 0#
  7585# -> wMaxFloatX16 7# 1#
  7586# -> wMaxFloatX16 7# 2#
  7587# -> wMaxFloatX16 7# 3#
  7588# -> wMaxFloatX16 7# 4#
  7589# -> wMaxFloatX16 7# 5#
  7590# -> wMaxFloatX16 7# 6#
  7591# -> wMaxFloatX16 7# 7#
  7592# -> wMaxFloatX16 7# 8#
  7593# -> wMaxFloatX16 7# 9#
  7594# -> wMaxFloatX16 7# 10#
  7595# -> wMaxFloatX16 7# 11#
  7596# -> wMaxFloatX16 7# 12#
  7597# -> wMaxFloatX16 7# 13#
  7598# -> wMaxFloatX16 7# 14#
  7599# -> wMaxFloatX16 7# 15#
  7600# -> wMaxFloatX16 7# 16#
  7601# -> wMaxFloatX16 7# 17#
  7602# -> wMaxFloatX16 7# 18#
  7603# -> wMaxFloatX16 7# 19#
  7604# -> wMaxFloatX16 7# 20#
  7605# -> wMaxFloatX16 7# 21#
  7606# -> wMaxFloatX16 7# 22#
  7607# -> wMaxFloatX16 7# 23#
  7608# -> wMaxFloatX16 7# 24#
  7609# -> wMaxFloatX16 7# 25#
  7610# -> wMaxFloatX16 7# 26#
  7611# -> wMaxFloatX16 7# 27#
  7612# -> wMaxFloatX16 7# 28#
  7613# -> wMaxFloatX16 7# 29#
  7614# -> wMaxFloatX16 7# 30#
  7615# -> wMaxFloatX16 7# 31#
  7616# -> wMinDoubleX2 0# 0#
  7617# -> wMinDoubleX2 0# 1#
  7618# -> wMinDoubleX2 0# 2#
  7619# -> wMinDoubleX2 0# 3#
  7620# -> wMinDoubleX2 1# 0#
  7621# -> wMinDoubleX2 1# 1#
  7622# -> wMinDoubleX2 1# 2#
  7623# -> wMinDoubleX2 1# 3#
  7624# -> wMinDoubleX2 2# 0#
  7625# -> wMinDoubleX2 2# 1#
  7626# -> wMinDoubleX2 2# 2#
  7627# -> wMinDoubleX2 2# 3#
  7628# -> wMinDoubleX2 3# 0#
  7629# -> wMinDoubleX2 3# 1#
  7630# -> wMinDoubleX2 3# 2#
  7631# -> wMinDoubleX2 3# 3#
  7632# -> wMinDoubleX2 4# 0#
  7633# -> wMinDoubleX2 4# 1#
  7634# -> wMinDoubleX2 4# 2#
  7635# -> wMinDoubleX2 4# 3#
  7636# -> wMinDoubleX2 5# 0#
  7637# -> wMinDoubleX2 5# 1#
  7638# -> wMinDoubleX2 5# 2#
  7639# -> wMinDoubleX2 5# 3#
  7640# -> wMinDoubleX2 6# 0#
  7641# -> wMinDoubleX2 6# 1#
  7642# -> wMinDoubleX2 6# 2#
  7643# -> wMinDoubleX2 6# 3#
  7644# -> wMinDoubleX2 7# 0#
  7645# -> wMinDoubleX2 7# 1#
  7646# -> wMinDoubleX2 7# 2#
  7647# -> wMinDoubleX2 7# 3#
  7648# -> wMaxDoubleX2 0# 0#
  7649# -> wMaxDoubleX2 0# 1#
  7650# -> wMaxDoubleX2 0# 2#
  7651# -> wMaxDoubleX2 0# 3#
  7652# -> wMaxDoubleX2 1# 0#
  7653# -> wMaxDoubleX2 1# 1#
  7654# -> wMaxDoubleX2 1# 2#
  7655# -> wMaxDoubleX2 1# 3#
  7656# -> wMaxDoubleX2 2# 0#
  7657# -> wMaxDoubleX2 2# 1#
  7658# -> wMaxDoubleX2 2# 2#
  7659# -> wMaxDoubleX2 2# 3#
  7660# -> wMaxDoubleX2 3# 0#
  7661# -> wMaxDoubleX2 3# 1#
  7662# -> wMaxDoubleX2 3# 2#
  7663# -> wMaxDoubleX2 3# 3#
  7664# -> wMaxDoubleX2 4# 0#
  7665# -> wMaxDoubleX2 4# 1#
  7666# -> wMaxDoubleX2 4# 2#
  7667# -> wMaxDoubleX2 4# 3#
  7668# -> wMaxDoubleX2 5# 0#
  7669# -> wMaxDoubleX2 5# 1#
  7670# -> wMaxDoubleX2 5# 2#
  7671# -> wMaxDoubleX2 5# 3#
  7672# -> wMaxDoubleX2 6# 0#
  7673# -> wMaxDoubleX2 6# 1#
  7674# -> wMaxDoubleX2 6# 2#
  7675# -> wMaxDoubleX2 6# 3#
  7676# -> wMaxDoubleX2 7# 0#
  7677# -> wMaxDoubleX2 7# 1#
  7678# -> wMaxDoubleX2 7# 2#
  7679# -> wMaxDoubleX2 7# 3#
  7680# -> wMinDoubleX4 0# 0#
  7681# -> wMinDoubleX4 0# 1#
  7682# -> wMinDoubleX4 0# 2#
  7683# -> wMinDoubleX4 0# 3#
  7684# -> wMinDoubleX4 0# 4#
  7685# -> wMinDoubleX4 0# 5#
  7686# -> wMinDoubleX4 0# 6#
  7687# -> wMinDoubleX4 0# 7#
  7688# -> wMinDoubleX4 1# 0#
  7689# -> wMinDoubleX4 1# 1#
  7690# -> wMinDoubleX4 1# 2#
  7691# -> wMinDoubleX4 1# 3#
  7692# -> wMinDoubleX4 1# 4#
  7693# -> wMinDoubleX4 1# 5#
  7694# -> wMinDoubleX4 1# 6#
  7695# -> wMinDoubleX4 1# 7#
  7696# -> wMinDoubleX4 2# 0#
  7697# -> wMinDoubleX4 2# 1#
  7698# -> wMinDoubleX4 2# 2#
  7699# -> wMinDoubleX4 2# 3#
  7700# -> wMinDoubleX4 2# 4#
  7701# -> wMinDoubleX4 2# 5#
  7702# -> wMinDoubleX4 2# 6#
  7703# -> wMinDoubleX4 2# 7#
  7704# -> wMinDoubleX4 3# 0#
  7705# -> wMinDoubleX4 3# 1#
  7706# -> wMinDoubleX4 3# 2#
  7707# -> wMinDoubleX4 3# 3#
  7708# -> wMinDoubleX4 3# 4#
  7709# -> wMinDoubleX4 3# 5#
  7710# -> wMinDoubleX4 3# 6#
  7711# -> wMinDoubleX4 3# 7#
  7712# -> wMinDoubleX4 4# 0#
  7713# -> wMinDoubleX4 4# 1#
  7714# -> wMinDoubleX4 4# 2#
  7715# -> wMinDoubleX4 4# 3#
  7716# -> wMinDoubleX4 4# 4#
  7717# -> wMinDoubleX4 4# 5#
  7718# -> wMinDoubleX4 4# 6#
  7719# -> wMinDoubleX4 4# 7#
  7720# -> wMinDoubleX4 5# 0#
  7721# -> wMinDoubleX4 5# 1#
  7722# -> wMinDoubleX4 5# 2#
  7723# -> wMinDoubleX4 5# 3#
  7724# -> wMinDoubleX4 5# 4#
  7725# -> wMinDoubleX4 5# 5#
  7726# -> wMinDoubleX4 5# 6#
  7727# -> wMinDoubleX4 5# 7#
  7728# -> wMinDoubleX4 6# 0#
  7729# -> wMinDoubleX4 6# 1#
  7730# -> wMinDoubleX4 6# 2#
  7731# -> wMinDoubleX4 6# 3#
  7732# -> wMinDoubleX4 6# 4#
  7733# -> wMinDoubleX4 6# 5#
  7734# -> wMinDoubleX4 6# 6#
  7735# -> wMinDoubleX4 6# 7#
  7736# -> wMinDoubleX4 7# 0#
  7737# -> wMinDoubleX4 7# 1#
  7738# -> wMinDoubleX4 7# 2#
  7739# -> wMinDoubleX4 7# 3#
  7740# -> wMinDoubleX4 7# 4#
  7741# -> wMinDoubleX4 7# 5#
  7742# -> wMinDoubleX4 7# 6#
  7743# -> wMinDoubleX4 7# 7#
  7744# -> wMaxDoubleX4 0# 0#
  7745# -> wMaxDoubleX4 0# 1#
  7746# -> wMaxDoubleX4 0# 2#
  7747# -> wMaxDoubleX4 0# 3#
  7748# -> wMaxDoubleX4 0# 4#
  7749# -> wMaxDoubleX4 0# 5#
  7750# -> wMaxDoubleX4 0# 6#
  7751# -> wMaxDoubleX4 0# 7#
  7752# -> wMaxDoubleX4 1# 0#
  7753# -> wMaxDoubleX4 1# 1#
  7754# -> wMaxDoubleX4 1# 2#
  7755# -> wMaxDoubleX4 1# 3#
  7756# -> wMaxDoubleX4 1# 4#
  7757# -> wMaxDoubleX4 1# 5#
  7758# -> wMaxDoubleX4 1# 6#
  7759# -> wMaxDoubleX4 1# 7#
  7760# -> wMaxDoubleX4 2# 0#
  7761# -> wMaxDoubleX4 2# 1#
  7762# -> wMaxDoubleX4 2# 2#
  7763# -> wMaxDoubleX4 2# 3#
  7764# -> wMaxDoubleX4 2# 4#
  7765# -> wMaxDoubleX4 2# 5#
  7766# -> wMaxDoubleX4 2# 6#
  7767# -> wMaxDoubleX4 2# 7#
  7768# -> wMaxDoubleX4 3# 0#
  7769# -> wMaxDoubleX4 3# 1#
  7770# -> wMaxDoubleX4 3# 2#
  7771# -> wMaxDoubleX4 3# 3#
  7772# -> wMaxDoubleX4 3# 4#
  7773# -> wMaxDoubleX4 3# 5#
  7774# -> wMaxDoubleX4 3# 6#
  7775# -> wMaxDoubleX4 3# 7#
  7776# -> wMaxDoubleX4 4# 0#
  7777# -> wMaxDoubleX4 4# 1#
  7778# -> wMaxDoubleX4 4# 2#
  7779# -> wMaxDoubleX4 4# 3#
  7780# -> wMaxDoubleX4 4# 4#
  7781# -> wMaxDoubleX4 4# 5#
  7782# -> wMaxDoubleX4 4# 6#
  7783# -> wMaxDoubleX4 4# 7#
  7784# -> wMaxDoubleX4 5# 0#
  7785# -> wMaxDoubleX4 5# 1#
  7786# -> wMaxDoubleX4 5# 2#
  7787# -> wMaxDoubleX4 5# 3#
  7788# -> wMaxDoubleX4 5# 4#
  7789# -> wMaxDoubleX4 5# 5#
  7790# -> wMaxDoubleX4 5# 6#
  7791# -> wMaxDoubleX4 5# 7#
  7792# -> wMaxDoubleX4 6# 0#
  7793# -> wMaxDoubleX4 6# 1#
  7794# -> wMaxDoubleX4 6# 2#
  7795# -> wMaxDoubleX4 6# 3#
  7796# -> wMaxDoubleX4 6# 4#
  7797# -> wMaxDoubleX4 6# 5#
  7798# -> wMaxDoubleX4 6# 6#
  7799# -> wMaxDoubleX4 6# 7#
  7800# -> wMaxDoubleX4 7# 0#
  7801# -> wMaxDoubleX4 7# 1#
  7802# -> wMaxDoubleX4 7# 2#
  7803# -> wMaxDoubleX4 7# 3#
  7804# -> wMaxDoubleX4 7# 4#
  7805# -> wMaxDoubleX4 7# 5#
  7806# -> wMaxDoubleX4 7# 6#
  7807# -> wMaxDoubleX4 7# 7#
  7808# -> wMinDoubleX8 0# 0#
  7809# -> wMinDoubleX8 0# 1#
  7810# -> wMinDoubleX8 0# 2#
  7811# -> wMinDoubleX8 0# 3#
  7812# -> wMinDoubleX8 0# 4#
  7813# -> wMinDoubleX8 0# 5#
  7814# -> wMinDoubleX8 0# 6#
  7815# -> wMinDoubleX8 0# 7#
  7816# -> wMinDoubleX8 0# 8#
  7817# -> wMinDoubleX8 0# 9#
  7818# -> wMinDoubleX8 0# 10#
  7819# -> wMinDoubleX8 0# 11#
  7820# -> wMinDoubleX8 0# 12#
  7821# -> wMinDoubleX8 0# 13#
  7822# -> wMinDoubleX8 0# 14#
  7823# -> wMinDoubleX8 0# 15#
  7824# -> wMinDoubleX8 1# 0#
  7825# -> wMinDoubleX8 1# 1#
  7826# -> wMinDoubleX8 1# 2#
  7827# -> wMinDoubleX8 1# 3#
  7828# -> wMinDoubleX8 1# 4#
  7829# -> wMinDoubleX8 1# 5#
  7830# -> wMinDoubleX8 1# 6#
  7831# -> wMinDoubleX8 1# 7#
  7832# -> wMinDoubleX8 1# 8#
  7833# -> wMinDoubleX8 1# 9#
  7834# -> wMinDoubleX8 1# 10#
  7835# -> wMinDoubleX8 1# 11#
  7836# -> wMinDoubleX8 1# 12#
  7837# -> wMinDoubleX8 1# 13#
  7838# -> wMinDoubleX8 1# 14#
  7839# -> wMinDoubleX8 1# 15#
  7840# -> wMinDoubleX8 2# 0#
  7841# -> wMinDoubleX8 2# 1#
  7842# -> wMinDoubleX8 2# 2#
  7843# -> wMinDoubleX8 2# 3#
  7844# -> wMinDoubleX8 2# 4#
  7845# -> wMinDoubleX8 2# 5#
  7846# -> wMinDoubleX8 2# 6#
  7847# -> wMinDoubleX8 2# 7#
  7848# -> wMinDoubleX8 2# 8#
  7849# -> wMinDoubleX8 2# 9#
  7850# -> wMinDoubleX8 2# 10#
  7851# -> wMinDoubleX8 2# 11#
  7852# -> wMinDoubleX8 2# 12#
  7853# -> wMinDoubleX8 2# 13#
  7854# -> wMinDoubleX8 2# 14#
  7855# -> wMinDoubleX8 2# 15#
  7856# -> wMinDoubleX8 3# 0#
  7857# -> wMinDoubleX8 3# 1#
  7858# -> wMinDoubleX8 3# 2#
  7859# -> wMinDoubleX8 3# 3#
  7860# -> wMinDoubleX8 3# 4#
  7861# -> wMinDoubleX8 3# 5#
  7862# -> wMinDoubleX8 3# 6#
  7863# -> wMinDoubleX8 3# 7#
  7864# -> wMinDoubleX8 3# 8#
  7865# -> wMinDoubleX8 3# 9#
  7866# -> wMinDoubleX8 3# 10#
  7867# -> wMinDoubleX8 3# 11#
  7868# -> wMinDoubleX8 3# 12#
  7869# -> wMinDoubleX8 3# 13#
  7870# -> wMinDoubleX8 3# 14#
  7871# -> wMinDoubleX8 3# 15#
  7872# -> wMinDoubleX8 4# 0#
  7873# -> wMinDoubleX8 4# 1#
  7874# -> wMinDoubleX8 4# 2#
  7875# -> wMinDoubleX8 4# 3#
  7876# -> wMinDoubleX8 4# 4#
  7877# -> wMinDoubleX8 4# 5#
  7878# -> wMinDoubleX8 4# 6#
  7879# -> wMinDoubleX8 4# 7#
  7880# -> wMinDoubleX8 4# 8#
  7881# -> wMinDoubleX8 4# 9#
  7882# -> wMinDoubleX8 4# 10#
  7883# -> wMinDoubleX8 4# 11#
  7884# -> wMinDoubleX8 4# 12#
  7885# -> wMinDoubleX8 4# 13#
  7886# -> wMinDoubleX8 4# 14#
  7887# -> wMinDoubleX8 4# 15#
  7888# -> wMinDoubleX8 5# 0#
  7889# -> wMinDoubleX8 5# 1#
  7890# -> wMinDoubleX8 5# 2#
  7891# -> wMinDoubleX8 5# 3#
  7892# -> wMinDoubleX8 5# 4#
  7893# -> wMinDoubleX8 5# 5#
  7894# -> wMinDoubleX8 5# 6#
  7895# -> wMinDoubleX8 5# 7#
  7896# -> wMinDoubleX8 5# 8#
  7897# -> wMinDoubleX8 5# 9#
  7898# -> wMinDoubleX8 5# 10#
  7899# -> wMinDoubleX8 5# 11#
  7900# -> wMinDoubleX8 5# 12#
  7901# -> wMinDoubleX8 5# 13#
  7902# -> wMinDoubleX8 5# 14#
  7903# -> wMinDoubleX8 5# 15#
  7904# -> wMinDoubleX8 6# 0#
  7905# -> wMinDoubleX8 6# 1#
  7906# -> wMinDoubleX8 6# 2#
  7907# -> wMinDoubleX8 6# 3#
  7908# -> wMinDoubleX8 6# 4#
  7909# -> wMinDoubleX8 6# 5#
  7910# -> wMinDoubleX8 6# 6#
  7911# -> wMinDoubleX8 6# 7#
  7912# -> wMinDoubleX8 6# 8#
  7913# -> wMinDoubleX8 6# 9#
  7914# -> wMinDoubleX8 6# 10#
  7915# -> wMinDoubleX8 6# 11#
  7916# -> wMinDoubleX8 6# 12#
  7917# -> wMinDoubleX8 6# 13#
  7918# -> wMinDoubleX8 6# 14#
  7919# -> wMinDoubleX8 6# 15#
  7920# -> wMinDoubleX8 7# 0#
  7921# -> wMinDoubleX8 7# 1#
  7922# -> wMinDoubleX8 7# 2#
  7923# -> wMinDoubleX8 7# 3#
  7924# -> wMinDoubleX8 7# 4#
  7925# -> wMinDoubleX8 7# 5#
  7926# -> wMinDoubleX8 7# 6#
  7927# -> wMinDoubleX8 7# 7#
  7928# -> wMinDoubleX8 7# 8#
  7929# -> wMinDoubleX8 7# 9#
  7930# -> wMinDoubleX8 7# 10#
  7931# -> wMinDoubleX8 7# 11#
  7932# -> wMinDoubleX8 7# 12#
  7933# -> wMinDoubleX8 7# 13#
  7934# -> wMinDoubleX8 7# 14#
  7935# -> wMinDoubleX8 7# 15#
  7936# -> wMaxDoubleX8 0# 0#
  7937# -> wMaxDoubleX8 0# 1#
  7938# -> wMaxDoubleX8 0# 2#
  7939# -> wMaxDoubleX8 0# 3#
  7940# -> wMaxDoubleX8 0# 4#
  7941# -> wMaxDoubleX8 0# 5#
  7942# -> wMaxDoubleX8 0# 6#
  7943# -> wMaxDoubleX8 0# 7#
  7944# -> wMaxDoubleX8 0# 8#
  7945# -> wMaxDoubleX8 0# 9#
  7946# -> wMaxDoubleX8 0# 10#
  7947# -> wMaxDoubleX8 0# 11#
  7948# -> wMaxDoubleX8 0# 12#
  7949# -> wMaxDoubleX8 0# 13#
  7950# -> wMaxDoubleX8 0# 14#
  7951# -> wMaxDoubleX8 0# 15#
  7952# -> wMaxDoubleX8 1# 0#
  7953# -> wMaxDoubleX8 1# 1#
  7954# -> wMaxDoubleX8 1# 2#
  7955# -> wMaxDoubleX8 1# 3#
  7956# -> wMaxDoubleX8 1# 4#
  7957# -> wMaxDoubleX8 1# 5#
  7958# -> wMaxDoubleX8 1# 6#
  7959# -> wMaxDoubleX8 1# 7#
  7960# -> wMaxDoubleX8 1# 8#
  7961# -> wMaxDoubleX8 1# 9#
  7962# -> wMaxDoubleX8 1# 10#
  7963# -> wMaxDoubleX8 1# 11#
  7964# -> wMaxDoubleX8 1# 12#
  7965# -> wMaxDoubleX8 1# 13#
  7966# -> wMaxDoubleX8 1# 14#
  7967# -> wMaxDoubleX8 1# 15#
  7968# -> wMaxDoubleX8 2# 0#
  7969# -> wMaxDoubleX8 2# 1#
  7970# -> wMaxDoubleX8 2# 2#
  7971# -> wMaxDoubleX8 2# 3#
  7972# -> wMaxDoubleX8 2# 4#
  7973# -> wMaxDoubleX8 2# 5#
  7974# -> wMaxDoubleX8 2# 6#
  7975# -> wMaxDoubleX8 2# 7#
  7976# -> wMaxDoubleX8 2# 8#
  7977# -> wMaxDoubleX8 2# 9#
  7978# -> wMaxDoubleX8 2# 10#
  7979# -> wMaxDoubleX8 2# 11#
  7980# -> wMaxDoubleX8 2# 12#
  7981# -> wMaxDoubleX8 2# 13#
  7982# -> wMaxDoubleX8 2# 14#
  7983# -> wMaxDoubleX8 2# 15#
  7984# -> wMaxDoubleX8 3# 0#
  7985# -> wMaxDoubleX8 3# 1#
  7986# -> wMaxDoubleX8 3# 2#
  7987# -> wMaxDoubleX8 3# 3#
  7988# -> wMaxDoubleX8 3# 4#
  7989# -> wMaxDoubleX8 3# 5#
  7990# -> wMaxDoubleX8 3# 6#
  7991# -> wMaxDoubleX8 3# 7#
  7992# -> wMaxDoubleX8 3# 8#
  7993# -> wMaxDoubleX8 3# 9#
  7994# -> wMaxDoubleX8 3# 10#
  7995# -> wMaxDoubleX8 3# 11#
  7996# -> wMaxDoubleX8 3# 12#
  7997# -> wMaxDoubleX8 3# 13#
  7998# -> wMaxDoubleX8 3# 14#
  7999# -> wMaxDoubleX8 3# 15#
  8000# -> wMaxDoubleX8 4# 0#
  8001# -> wMaxDoubleX8 4# 1#
  8002# -> wMaxDoubleX8 4# 2#
  8003# -> wMaxDoubleX8 4# 3#
  8004# -> wMaxDoubleX8 4# 4#
  8005# -> wMaxDoubleX8 4# 5#
  8006# -> wMaxDoubleX8 4# 6#
  8007# -> wMaxDoubleX8 4# 7#
  8008# -> wMaxDoubleX8 4# 8#
  8009# -> wMaxDoubleX8 4# 9#
  8010# -> wMaxDoubleX8 4# 10#
  8011# -> wMaxDoubleX8 4# 11#
  8012# -> wMaxDoubleX8 4# 12#
  8013# -> wMaxDoubleX8 4# 13#
  8014# -> wMaxDoubleX8 4# 14#
  8015# -> wMaxDoubleX8 4# 15#
  8016# -> wMaxDoubleX8 5# 0#
  8017# -> wMaxDoubleX8 5# 1#
  8018# -> wMaxDoubleX8 5# 2#
  8019# -> wMaxDoubleX8 5# 3#
  8020# -> wMaxDoubleX8 5# 4#
  8021# -> wMaxDoubleX8 5# 5#
  8022# -> wMaxDoubleX8 5# 6#
  8023# -> wMaxDoubleX8 5# 7#
  8024# -> wMaxDoubleX8 5# 8#
  8025# -> wMaxDoubleX8 5# 9#
  8026# -> wMaxDoubleX8 5# 10#
  8027# -> wMaxDoubleX8 5# 11#
  8028# -> wMaxDoubleX8 5# 12#
  8029# -> wMaxDoubleX8 5# 13#
  8030# -> wMaxDoubleX8 5# 14#
  8031# -> wMaxDoubleX8 5# 15#
  8032# -> wMaxDoubleX8 6# 0#
  8033# -> wMaxDoubleX8 6# 1#
  8034# -> wMaxDoubleX8 6# 2#
  8035# -> wMaxDoubleX8 6# 3#
  8036# -> wMaxDoubleX8 6# 4#
  8037# -> wMaxDoubleX8 6# 5#
  8038# -> wMaxDoubleX8 6# 6#
  8039# -> wMaxDoubleX8 6# 7#
  8040# -> wMaxDoubleX8 6# 8#
  8041# -> wMaxDoubleX8 6# 9#
  8042# -> wMaxDoubleX8 6# 10#
  8043# -> wMaxDoubleX8 6# 11#
  8044# -> wMaxDoubleX8 6# 12#
  8045# -> wMaxDoubleX8 6# 13#
  8046# -> wMaxDoubleX8 6# 14#
  8047# -> wMaxDoubleX8 6# 15#
  8048# -> wMaxDoubleX8 7# 0#
  8049# -> wMaxDoubleX8 7# 1#
  8050# -> wMaxDoubleX8 7# 2#
  8051# -> wMaxDoubleX8 7# 3#
  8052# -> wMaxDoubleX8 7# 4#
  8053# -> wMaxDoubleX8 7# 5#
  8054# -> wMaxDoubleX8 7# 6#
  8055# -> wMaxDoubleX8 7# 7#
  8056# -> wMaxDoubleX8 7# 8#
  8057# -> wMaxDoubleX8 7# 9#
  8058# -> wMaxDoubleX8 7# 10#
  8059# -> wMaxDoubleX8 7# 11#
  8060# -> wMaxDoubleX8 7# 12#
  8061# -> wMaxDoubleX8 7# 13#
  8062# -> wMaxDoubleX8 7# 14#
  8063# -> wMaxDoubleX8 7# 15#
  _ -> -1#
