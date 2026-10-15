-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD-ARITH JVM-leg focused edge program (coordinator heavy legs).
--
-- Same index encoding as VecArithEdges (n = sel*1000 + tier*100 + lane,
-- sel 0..9): packs one mixed-lane operand pair per (selector, FP kind)
-- from the SHARED edgeA/edgeB truth (imported, so operands cannot skew
-- between legs), applies one concrete floating divide, unpacks, and
-- returns the selected lane as canonical bits. Six tiers cover all six FP
-- kinds (FloatX4, DoubleX2, FloatX8, DoubleX4, FloatX16, DoubleX8); each
-- tier traverses the full 10-case corpus across its 10 selector
-- observations, so every width sees +/-0, quiet/signaling NaN, +/-subnormal,
-- +/-infinity and normal patterns (narrow F64x2 included).
--
-- bounceEntry keeps one arithmetic vector live across an opaque call
-- boundary (opaqueStep, the identity, NOINLINE so the call survives)
-- before observation; its scalar twin is edgeEntry (m -# 10000#).
-- Forcing a guaranteed RTS safe point inside that boundary plus the
-- spill/ref-root audit is Main-owned integration work; the executed
-- differential agreement on all 420 bounce lines proves the value
-- survived the boundary intact.
--
-- Constructors are real NOINLINE functions of the selector Int# (never
-- top-level zero-argument unlifted values, which pinned GHC rejects).
module VecArithEdgeVector (edgeEntry, bounceEntry) where

import GHC.Exts
import GHC.Prim
import VecArithEdges (edgeA, edgeB, laneOfE, selOf, tierOf, validEdge)

packAE32x4 :: Int# -> FloatX4#
{-# NOINLINE packAE32x4 #-}
packAE32x4 s = packFloatX4# (# castWord32ToFloat# (wordToWord32# (edgeA s 0# 0#)), castWord32ToFloat# (wordToWord32# (edgeA s 0# 1#)), castWord32ToFloat# (wordToWord32# (edgeA s 0# 2#)), castWord32ToFloat# (wordToWord32# (edgeA s 0# 3#)) #)

packBE32x4 :: Int# -> FloatX4#
{-# NOINLINE packBE32x4 #-}
packBE32x4 s = packFloatX4# (# castWord32ToFloat# (wordToWord32# (edgeB s 0# 0#)), castWord32ToFloat# (wordToWord32# (edgeB s 0# 1#)), castWord32ToFloat# (wordToWord32# (edgeB s 0# 2#)), castWord32ToFloat# (wordToWord32# (edgeB s 0# 3#)) #)

packAE64x2 :: Int# -> DoubleX2#
{-# NOINLINE packAE64x2 #-}
packAE64x2 s = packDoubleX2# (# castWord64ToDouble# (wordToWord64# (edgeA s 1# 0#)), castWord64ToDouble# (wordToWord64# (edgeA s 1# 1#)) #)

packBE64x2 :: Int# -> DoubleX2#
{-# NOINLINE packBE64x2 #-}
packBE64x2 s = packDoubleX2# (# castWord64ToDouble# (wordToWord64# (edgeB s 1# 0#)), castWord64ToDouble# (wordToWord64# (edgeB s 1# 1#)) #)

packAE32x8 :: Int# -> FloatX8#
{-# NOINLINE packAE32x8 #-}
packAE32x8 s = packFloatX8# (# castWord32ToFloat# (wordToWord32# (edgeA s 2# 0#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 1#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 2#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 3#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 4#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 5#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 6#)), castWord32ToFloat# (wordToWord32# (edgeA s 2# 7#)) #)

packBE32x8 :: Int# -> FloatX8#
{-# NOINLINE packBE32x8 #-}
packBE32x8 s = packFloatX8# (# castWord32ToFloat# (wordToWord32# (edgeB s 2# 0#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 1#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 2#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 3#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 4#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 5#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 6#)), castWord32ToFloat# (wordToWord32# (edgeB s 2# 7#)) #)

packAE64x4 :: Int# -> DoubleX4#
{-# NOINLINE packAE64x4 #-}
packAE64x4 s = packDoubleX4# (# castWord64ToDouble# (wordToWord64# (edgeA s 3# 0#)), castWord64ToDouble# (wordToWord64# (edgeA s 3# 1#)), castWord64ToDouble# (wordToWord64# (edgeA s 3# 2#)), castWord64ToDouble# (wordToWord64# (edgeA s 3# 3#)) #)

packBE64x4 :: Int# -> DoubleX4#
{-# NOINLINE packBE64x4 #-}
packBE64x4 s = packDoubleX4# (# castWord64ToDouble# (wordToWord64# (edgeB s 3# 0#)), castWord64ToDouble# (wordToWord64# (edgeB s 3# 1#)), castWord64ToDouble# (wordToWord64# (edgeB s 3# 2#)), castWord64ToDouble# (wordToWord64# (edgeB s 3# 3#)) #)

packAE32x16 :: Int# -> FloatX16#
{-# NOINLINE packAE32x16 #-}
packAE32x16 s = packFloatX16# (# castWord32ToFloat# (wordToWord32# (edgeA s 4# 0#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 1#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 2#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 3#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 4#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 5#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 6#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 7#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 8#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 9#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 10#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 11#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 12#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 13#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 14#)), castWord32ToFloat# (wordToWord32# (edgeA s 4# 15#)) #)

packBE32x16 :: Int# -> FloatX16#
{-# NOINLINE packBE32x16 #-}
packBE32x16 s = packFloatX16# (# castWord32ToFloat# (wordToWord32# (edgeB s 4# 0#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 1#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 2#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 3#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 4#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 5#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 6#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 7#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 8#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 9#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 10#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 11#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 12#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 13#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 14#)), castWord32ToFloat# (wordToWord32# (edgeB s 4# 15#)) #)

packAE64x8 :: Int# -> DoubleX8#
{-# NOINLINE packAE64x8 #-}
packAE64x8 s = packDoubleX8# (# castWord64ToDouble# (wordToWord64# (edgeA s 5# 0#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 1#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 2#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 3#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 4#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 5#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 6#)), castWord64ToDouble# (wordToWord64# (edgeA s 5# 7#)) #)

packBE64x8 :: Int# -> DoubleX8#
{-# NOINLINE packBE64x8 #-}
packBE64x8 s = packDoubleX8# (# castWord64ToDouble# (wordToWord64# (edgeB s 5# 0#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 1#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 2#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 3#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 4#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 5#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 6#)), castWord64ToDouble# (wordToWord64# (edgeB s 5# 7#)) #)

selE32x4 :: FloatX4# -> Int# -> Int#
selE32x4 v lane = case unpackFloatX4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word32ToWord# (castFloatToWord32# e0))
    1# -> word2Int# (word32ToWord# (castFloatToWord32# e1))
    2# -> word2Int# (word32ToWord# (castFloatToWord32# e2))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# e3))

selE64x2 :: DoubleX2# -> Int# -> Int#
selE64x2 v lane = case unpackDoubleX2# v of
  (# e0, e1 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e1))

selE32x8 :: FloatX8# -> Int# -> Int#
selE32x8 v lane = case unpackFloatX8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word32ToWord# (castFloatToWord32# e0))
    1# -> word2Int# (word32ToWord# (castFloatToWord32# e1))
    2# -> word2Int# (word32ToWord# (castFloatToWord32# e2))
    3# -> word2Int# (word32ToWord# (castFloatToWord32# e3))
    4# -> word2Int# (word32ToWord# (castFloatToWord32# e4))
    5# -> word2Int# (word32ToWord# (castFloatToWord32# e5))
    6# -> word2Int# (word32ToWord# (castFloatToWord32# e6))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# e7))

selE64x4 :: DoubleX4# -> Int# -> Int#
selE64x4 v lane = case unpackDoubleX4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    1# -> word2Int# (word64ToWord# (castDoubleToWord64# e1))
    2# -> word2Int# (word64ToWord# (castDoubleToWord64# e2))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e3))

selE32x16 :: FloatX16# -> Int# -> Int#
selE32x16 v lane = case unpackFloatX16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> word2Int# (word32ToWord# (castFloatToWord32# e0))
    1# -> word2Int# (word32ToWord# (castFloatToWord32# e1))
    2# -> word2Int# (word32ToWord# (castFloatToWord32# e2))
    3# -> word2Int# (word32ToWord# (castFloatToWord32# e3))
    4# -> word2Int# (word32ToWord# (castFloatToWord32# e4))
    5# -> word2Int# (word32ToWord# (castFloatToWord32# e5))
    6# -> word2Int# (word32ToWord# (castFloatToWord32# e6))
    7# -> word2Int# (word32ToWord# (castFloatToWord32# e7))
    8# -> word2Int# (word32ToWord# (castFloatToWord32# e8))
    9# -> word2Int# (word32ToWord# (castFloatToWord32# e9))
    10# -> word2Int# (word32ToWord# (castFloatToWord32# e10))
    11# -> word2Int# (word32ToWord# (castFloatToWord32# e11))
    12# -> word2Int# (word32ToWord# (castFloatToWord32# e12))
    13# -> word2Int# (word32ToWord# (castFloatToWord32# e13))
    14# -> word2Int# (word32ToWord# (castFloatToWord32# e14))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# e15))

selE64x8 :: DoubleX8# -> Int# -> Int#
selE64x8 v lane = case unpackDoubleX8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    1# -> word2Int# (word64ToWord# (castDoubleToWord64# e1))
    2# -> word2Int# (word64ToWord# (castDoubleToWord64# e2))
    3# -> word2Int# (word64ToWord# (castDoubleToWord64# e3))
    4# -> word2Int# (word64ToWord# (castDoubleToWord64# e4))
    5# -> word2Int# (word64ToWord# (castDoubleToWord64# e5))
    6# -> word2Int# (word64ToWord# (castDoubleToWord64# e6))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e7))

{-# NOINLINE opaqueStep #-}
opaqueStep :: Int# -> Int#
opaqueStep n = n +# 0#

{-# NOINLINE edgeEntry #-}
edgeEntry :: Int# -> Int#
edgeEntry n = case validEdge n of
  0# -> 0#
  _ -> case selOf n of
    s -> case laneOfE n of
      l -> case tierOf n of
        0# -> selE32x4 (divideFloatX4# (packAE32x4 s) (packBE32x4 s)) l
        1# -> selE64x2 (divideDoubleX2# (packAE64x2 s) (packBE64x2 s)) l
        2# -> selE32x8 (divideFloatX8# (packAE32x8 s) (packBE32x8 s)) l
        3# -> selE64x4 (divideDoubleX4# (packAE64x4 s) (packBE64x4 s)) l
        4# -> selE32x16 (divideFloatX16# (packAE32x16 s) (packBE32x16 s)) l
        _ -> selE64x8 (divideDoubleX8# (packAE64x8 s) (packBE64x8 s)) l

{-# NOINLINE bounceEntry #-}
bounceEntry :: Int# -> Int#
bounceEntry m = case m -# 10000# of
  n -> case validEdge n of
    0# -> 0#
    _ -> case selOf n of
      s -> case laneOfE n of
        l -> case tierOf n of
          0# -> let v = divideFloatX4# (packAE32x4 s) (packBE32x4 s)
                in case opaqueStep m of _ -> selE32x4 v l
          1# -> let v = divideDoubleX2# (packAE64x2 s) (packBE64x2 s)
                in case opaqueStep m of _ -> selE64x2 v l
          2# -> let v = divideFloatX8# (packAE32x8 s) (packBE32x8 s)
                in case opaqueStep m of _ -> selE32x8 v l
          3# -> let v = divideDoubleX4# (packAE64x4 s) (packBE64x4 s)
                in case opaqueStep m of _ -> selE64x4 v l
          4# -> let v = divideFloatX16# (packAE32x16 s) (packBE32x16 s)
                in case opaqueStep m of _ -> selE32x16 v l
          _ -> let v = divideDoubleX8# (packAE64x8 s) (packBE64x8 s)
               in case opaqueStep m of _ -> selE64x8 v l
