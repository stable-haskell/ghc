-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD FMA edge-case scalar model (sources only, coordinator
-- runs the GHC/native legs). Mirrors VecFmaEdgeSlice.entry over the same
-- flat case index (0-191) with lane-at-a-time scalar execution: scalar
-- fmadd/fmsub/fnmadd/fnmsub primops per FMA lane and the identical
-- index-weighted observation fold (NaN lanes mapped to the canonical NaN
-- for obs 0; NaN lane count for obs 1). Input builders are shared by
-- construction (the same eBld edge-class definitions as the Slice); the
-- independent leg is the scalar execution path versus the vector primop
-- path. k-prefixed workers keep this namespace disjoint from the
-- delivered vecfmaminmax m- namespace. Direct nested application only,
-- never (.) composition inside primop applications (retained repair).
module VecFmaEdgeModel (modelEntry, caseCount) where

import GHC.Exts

caseCount :: Int
caseCount = 192

-- eFmaddFloatX4 / kFmaddFloatX4: cases 0-7
-- eFmsubFloatX4 / kFmsubFloatX4: cases 8-15
-- eFnmaddFloatX4 / kFnmaddFloatX4: cases 16-23
-- eFnmsubFloatX4 / kFnmsubFloatX4: cases 24-31
-- eFmaddFloatX8 / kFmaddFloatX8: cases 32-39
-- eFmsubFloatX8 / kFmsubFloatX8: cases 40-47
-- eFnmaddFloatX8 / kFnmaddFloatX8: cases 48-55
-- eFnmsubFloatX8 / kFnmsubFloatX8: cases 56-63
-- eFmaddFloatX16 / kFmaddFloatX16: cases 64-71
-- eFmsubFloatX16 / kFmsubFloatX16: cases 72-79
-- eFnmaddFloatX16 / kFnmaddFloatX16: cases 80-87
-- eFnmsubFloatX16 / kFnmsubFloatX16: cases 88-95
-- eFmaddDoubleX2 / kFmaddDoubleX2: cases 96-103
-- eFmsubDoubleX2 / kFmsubDoubleX2: cases 104-111
-- eFnmaddDoubleX2 / kFnmaddDoubleX2: cases 112-119
-- eFnmsubDoubleX2 / kFnmsubDoubleX2: cases 120-127
-- eFmaddDoubleX4 / kFmaddDoubleX4: cases 128-135
-- eFmsubDoubleX4 / kFmsubDoubleX4: cases 136-143
-- eFnmaddDoubleX4 / kFnmaddDoubleX4: cases 144-151
-- eFnmsubDoubleX4 / kFnmsubDoubleX4: cases 152-159
-- eFmaddDoubleX8 / kFmaddDoubleX8: cases 160-167
-- eFmsubDoubleX8 / kFmsubDoubleX8: cases 168-175
-- eFnmaddDoubleX8 / kFnmaddDoubleX8: cases 176-183
-- eFnmsubDoubleX8 / kFnmsubDoubleX8: cases 184-191

eBldXFloatX4 :: Int# -> Int# -> Word#
eBldXFloatX4 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); 1# -> 0x3F800000##; 2# -> plusWord# 0xFFC00000## (int2Word# i); _ -> 0x40000000## }
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0x7FFFFF##; 2# -> 0x800000##; _ -> 0x33800000## }
  3# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  _ -> 0##

eBldYFloatX4 :: Int# -> Int# -> Word#
eBldYFloatX4 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x40400000##; 1# -> plusWord# 0x7FC00000## (int2Word# i); 2# -> 0x40800000##; _ -> plusWord# 0xFFC00000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x3F000000##; _ -> 0x3F800000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3F800000## }
  _ -> 0##

eBldZFloatX4 :: Int# -> Int# -> Word#
eBldZFloatX4 c i = case c of
  0# -> plusWord# 0x7FC00000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x80000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7F800000## }
  _ -> 0##

eBldXFloatX8 :: Int# -> Int# -> Word#
eBldXFloatX8 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); 1# -> 0x3F800000##; 2# -> plusWord# 0xFFC00000## (int2Word# i); _ -> 0x40000000## }
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0x7FFFFF##; 2# -> 0x800000##; _ -> 0x33800000## }
  3# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  _ -> 0##

eBldYFloatX8 :: Int# -> Int# -> Word#
eBldYFloatX8 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x40400000##; 1# -> plusWord# 0x7FC00000## (int2Word# i); 2# -> 0x40800000##; _ -> plusWord# 0xFFC00000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x3F000000##; _ -> 0x3F800000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3F800000## }
  _ -> 0##

eBldZFloatX8 :: Int# -> Int# -> Word#
eBldZFloatX8 c i = case c of
  0# -> plusWord# 0x7FC00000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x80000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7F800000## }
  _ -> 0##

eBldXFloatX16 :: Int# -> Int# -> Word#
eBldXFloatX16 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); 1# -> 0x3F800000##; 2# -> plusWord# 0xFFC00000## (int2Word# i); _ -> 0x40000000## }
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0x7FFFFF##; 2# -> 0x800000##; _ -> 0x33800000## }
  3# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  _ -> 0##

eBldYFloatX16 :: Int# -> Int# -> Word#
eBldYFloatX16 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x40400000##; 1# -> plusWord# 0x7FC00000## (int2Word# i); 2# -> 0x40800000##; _ -> plusWord# 0xFFC00000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x3F000000##; _ -> 0x3F800000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3F800000## }
  _ -> 0##

eBldZFloatX16 :: Int# -> Int# -> Word#
eBldZFloatX16 c i = case c of
  0# -> plusWord# 0x7FC00000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x80000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7F800000## }
  _ -> 0##

eBldXDoubleX2 :: Int# -> Int# -> Word#
eBldXDoubleX2 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); 1# -> 0x3FF0000000000000##; 2# -> plusWord# 0xFFF8000000000000## (int2Word# i); _ -> 0x4000000000000000## }
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0xFFFFFFFFFFFFF##; 2# -> 0x10000000000000##; _ -> 0x3E70000000000000## }
  3# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  _ -> 0##

eBldYDoubleX2 :: Int# -> Int# -> Word#
eBldYDoubleX2 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x4008000000000000##; 1# -> plusWord# 0x7FF8000000000000## (int2Word# i); 2# -> 0x4010000000000000##; _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x3FE0000000000000##; _ -> 0x3FF0000000000000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3FF0000000000000## }
  _ -> 0##

eBldZDoubleX2 :: Int# -> Int# -> Word#
eBldZDoubleX2 c i = case c of
  0# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x8000000000000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7FF0000000000000## }
  _ -> 0##

eBldXDoubleX4 :: Int# -> Int# -> Word#
eBldXDoubleX4 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); 1# -> 0x3FF0000000000000##; 2# -> plusWord# 0xFFF8000000000000## (int2Word# i); _ -> 0x4000000000000000## }
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0xFFFFFFFFFFFFF##; 2# -> 0x10000000000000##; _ -> 0x3E70000000000000## }
  3# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  _ -> 0##

eBldYDoubleX4 :: Int# -> Int# -> Word#
eBldYDoubleX4 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x4008000000000000##; 1# -> plusWord# 0x7FF8000000000000## (int2Word# i); 2# -> 0x4010000000000000##; _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x3FE0000000000000##; _ -> 0x3FF0000000000000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3FF0000000000000## }
  _ -> 0##

eBldZDoubleX4 :: Int# -> Int# -> Word#
eBldZDoubleX4 c i = case c of
  0# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x8000000000000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7FF0000000000000## }
  _ -> 0##

eBldXDoubleX8 :: Int# -> Int# -> Word#
eBldXDoubleX8 c i = case c of
  0# -> case andI# i 3# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); 1# -> 0x3FF0000000000000##; 2# -> plusWord# 0xFFF8000000000000## (int2Word# i); _ -> 0x4000000000000000## }
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x1##; 1# -> 0xFFFFFFFFFFFFF##; 2# -> 0x10000000000000##; _ -> 0x3E70000000000000## }
  3# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  _ -> 0##

eBldYDoubleX8 :: Int# -> Int# -> Word#
eBldYDoubleX8 c i = case c of
  0# -> case andI# i 3# of { 0# -> 0x4008000000000000##; 1# -> plusWord# 0x7FF8000000000000## (int2Word# i); 2# -> 0x4010000000000000##; _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x3FE0000000000000##; _ -> 0x3FF0000000000000## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x3FF0000000000000## }
  _ -> 0##

eBldZDoubleX8 :: Int# -> Int# -> Word#
eBldZDoubleX8 c i = case c of
  0# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x1##; _ -> 0x8000000000000001## }
  3# -> case andI# i 1# of { 0# -> 0##; _ -> 0x7FF0000000000000## }
  _ -> 0##

kFmaddFloatX4 :: Int# -> Int# -> Int#
kFmaddFloatX4 c obs = kFmaddFloatX4Go c obs 0# 0## 0#
kFmaddFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> kFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFmsubFloatX4 :: Int# -> Int# -> Int#
kFmsubFloatX4 c obs = kFmsubFloatX4Go c obs 0# 0## 0#
kFmsubFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> kFmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmaddFloatX4 :: Int# -> Int# -> Int#
kFnmaddFloatX4 c obs = kFnmaddFloatX4Go c obs 0# 0## 0#
kFnmaddFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> kFnmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmsubFloatX4 :: Int# -> Int# -> Int#
kFnmsubFloatX4 c obs = kFnmsubFloatX4Go c obs 0# 0## 0#
kFnmsubFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> kFnmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }

kFmaddFloatX8 :: Int# -> Int# -> Int#
kFmaddFloatX8 c obs = kFmaddFloatX8Go c obs 0# 0## 0#
kFmaddFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> kFmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFmsubFloatX8 :: Int# -> Int# -> Int#
kFmsubFloatX8 c obs = kFmsubFloatX8Go c obs 0# 0## 0#
kFmsubFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> kFmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmaddFloatX8 :: Int# -> Int# -> Int#
kFnmaddFloatX8 c obs = kFnmaddFloatX8Go c obs 0# 0## 0#
kFnmaddFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> kFnmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmsubFloatX8 :: Int# -> Int# -> Int#
kFnmsubFloatX8 c obs = kFnmsubFloatX8Go c obs 0# 0## 0#
kFnmsubFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> kFnmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }

kFmaddFloatX16 :: Int# -> Int# -> Int#
kFmaddFloatX16 c obs = kFmaddFloatX16Go c obs 0# 0## 0#
kFmaddFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> kFmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFmsubFloatX16 :: Int# -> Int# -> Int#
kFmsubFloatX16 c obs = kFmsubFloatX16Go c obs 0# 0## 0#
kFmsubFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> kFmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmaddFloatX16 :: Int# -> Int# -> Int#
kFnmaddFloatX16 c obs = kFnmaddFloatX16Go c obs 0# 0## 0#
kFnmaddFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> kFnmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
kFnmsubFloatX16 :: Int# -> Int# -> Int#
kFnmsubFloatX16 c obs = kFnmsubFloatX16Go c obs 0# 0## 0#
kFnmsubFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> kFnmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> kFnmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }

kFmaddDoubleX2 :: Int# -> Int# -> Int#
kFmaddDoubleX2 c obs = kFmaddDoubleX2Go c obs 0# 0## 0#
kFmaddDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> kFmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFmsubDoubleX2 :: Int# -> Int# -> Int#
kFmsubDoubleX2 c obs = kFmsubDoubleX2Go c obs 0# 0## 0#
kFmsubDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> kFmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmaddDoubleX2 :: Int# -> Int# -> Int#
kFnmaddDoubleX2 c obs = kFnmaddDoubleX2Go c obs 0# 0## 0#
kFnmaddDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> kFnmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmsubDoubleX2 :: Int# -> Int# -> Int#
kFnmsubDoubleX2 c obs = kFnmsubDoubleX2Go c obs 0# 0## 0#
kFnmsubDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> kFnmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }

kFmaddDoubleX4 :: Int# -> Int# -> Int#
kFmaddDoubleX4 c obs = kFmaddDoubleX4Go c obs 0# 0## 0#
kFmaddDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> kFmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFmsubDoubleX4 :: Int# -> Int# -> Int#
kFmsubDoubleX4 c obs = kFmsubDoubleX4Go c obs 0# 0## 0#
kFmsubDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> kFmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmaddDoubleX4 :: Int# -> Int# -> Int#
kFnmaddDoubleX4 c obs = kFnmaddDoubleX4Go c obs 0# 0## 0#
kFnmaddDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> kFnmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmsubDoubleX4 :: Int# -> Int# -> Int#
kFnmsubDoubleX4 c obs = kFnmsubDoubleX4Go c obs 0# 0## 0#
kFnmsubDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> kFnmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }

kFmaddDoubleX8 :: Int# -> Int# -> Int#
kFmaddDoubleX8 c obs = kFmaddDoubleX8Go c obs 0# 0## 0#
kFmaddDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmaddDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> kFmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFmsubDoubleX8 :: Int# -> Int# -> Int#
kFmsubDoubleX8 c obs = kFmsubDoubleX8Go c obs 0# 0## 0#
kFmsubDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFmsubDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> kFmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmaddDoubleX8 :: Int# -> Int# -> Int#
kFnmaddDoubleX8 c obs = kFnmaddDoubleX8Go c obs 0# 0## 0#
kFnmaddDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmaddDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> kFnmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
kFnmsubDoubleX8 :: Int# -> Int# -> Int#
kFnmsubDoubleX8 c obs = kFnmsubDoubleX8Go c obs 0# 0## 0#
kFnmsubDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
kFnmsubDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> kFnmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> kFnmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }

modelEntry :: Int# -> Int#
modelEntry n = case n of
  0# -> kFmaddFloatX4 0# 0#
  1# -> kFmaddFloatX4 0# 1#
  2# -> kFmaddFloatX4 1# 0#
  3# -> kFmaddFloatX4 1# 1#
  4# -> kFmaddFloatX4 2# 0#
  5# -> kFmaddFloatX4 2# 1#
  6# -> kFmaddFloatX4 3# 0#
  7# -> kFmaddFloatX4 3# 1#
  8# -> kFmsubFloatX4 0# 0#
  9# -> kFmsubFloatX4 0# 1#
  10# -> kFmsubFloatX4 1# 0#
  11# -> kFmsubFloatX4 1# 1#
  12# -> kFmsubFloatX4 2# 0#
  13# -> kFmsubFloatX4 2# 1#
  14# -> kFmsubFloatX4 3# 0#
  15# -> kFmsubFloatX4 3# 1#
  16# -> kFnmaddFloatX4 0# 0#
  17# -> kFnmaddFloatX4 0# 1#
  18# -> kFnmaddFloatX4 1# 0#
  19# -> kFnmaddFloatX4 1# 1#
  20# -> kFnmaddFloatX4 2# 0#
  21# -> kFnmaddFloatX4 2# 1#
  22# -> kFnmaddFloatX4 3# 0#
  23# -> kFnmaddFloatX4 3# 1#
  24# -> kFnmsubFloatX4 0# 0#
  25# -> kFnmsubFloatX4 0# 1#
  26# -> kFnmsubFloatX4 1# 0#
  27# -> kFnmsubFloatX4 1# 1#
  28# -> kFnmsubFloatX4 2# 0#
  29# -> kFnmsubFloatX4 2# 1#
  30# -> kFnmsubFloatX4 3# 0#
  31# -> kFnmsubFloatX4 3# 1#
  32# -> kFmaddFloatX8 0# 0#
  33# -> kFmaddFloatX8 0# 1#
  34# -> kFmaddFloatX8 1# 0#
  35# -> kFmaddFloatX8 1# 1#
  36# -> kFmaddFloatX8 2# 0#
  37# -> kFmaddFloatX8 2# 1#
  38# -> kFmaddFloatX8 3# 0#
  39# -> kFmaddFloatX8 3# 1#
  40# -> kFmsubFloatX8 0# 0#
  41# -> kFmsubFloatX8 0# 1#
  42# -> kFmsubFloatX8 1# 0#
  43# -> kFmsubFloatX8 1# 1#
  44# -> kFmsubFloatX8 2# 0#
  45# -> kFmsubFloatX8 2# 1#
  46# -> kFmsubFloatX8 3# 0#
  47# -> kFmsubFloatX8 3# 1#
  48# -> kFnmaddFloatX8 0# 0#
  49# -> kFnmaddFloatX8 0# 1#
  50# -> kFnmaddFloatX8 1# 0#
  51# -> kFnmaddFloatX8 1# 1#
  52# -> kFnmaddFloatX8 2# 0#
  53# -> kFnmaddFloatX8 2# 1#
  54# -> kFnmaddFloatX8 3# 0#
  55# -> kFnmaddFloatX8 3# 1#
  56# -> kFnmsubFloatX8 0# 0#
  57# -> kFnmsubFloatX8 0# 1#
  58# -> kFnmsubFloatX8 1# 0#
  59# -> kFnmsubFloatX8 1# 1#
  60# -> kFnmsubFloatX8 2# 0#
  61# -> kFnmsubFloatX8 2# 1#
  62# -> kFnmsubFloatX8 3# 0#
  63# -> kFnmsubFloatX8 3# 1#
  64# -> kFmaddFloatX16 0# 0#
  65# -> kFmaddFloatX16 0# 1#
  66# -> kFmaddFloatX16 1# 0#
  67# -> kFmaddFloatX16 1# 1#
  68# -> kFmaddFloatX16 2# 0#
  69# -> kFmaddFloatX16 2# 1#
  70# -> kFmaddFloatX16 3# 0#
  71# -> kFmaddFloatX16 3# 1#
  72# -> kFmsubFloatX16 0# 0#
  73# -> kFmsubFloatX16 0# 1#
  74# -> kFmsubFloatX16 1# 0#
  75# -> kFmsubFloatX16 1# 1#
  76# -> kFmsubFloatX16 2# 0#
  77# -> kFmsubFloatX16 2# 1#
  78# -> kFmsubFloatX16 3# 0#
  79# -> kFmsubFloatX16 3# 1#
  80# -> kFnmaddFloatX16 0# 0#
  81# -> kFnmaddFloatX16 0# 1#
  82# -> kFnmaddFloatX16 1# 0#
  83# -> kFnmaddFloatX16 1# 1#
  84# -> kFnmaddFloatX16 2# 0#
  85# -> kFnmaddFloatX16 2# 1#
  86# -> kFnmaddFloatX16 3# 0#
  87# -> kFnmaddFloatX16 3# 1#
  88# -> kFnmsubFloatX16 0# 0#
  89# -> kFnmsubFloatX16 0# 1#
  90# -> kFnmsubFloatX16 1# 0#
  91# -> kFnmsubFloatX16 1# 1#
  92# -> kFnmsubFloatX16 2# 0#
  93# -> kFnmsubFloatX16 2# 1#
  94# -> kFnmsubFloatX16 3# 0#
  95# -> kFnmsubFloatX16 3# 1#
  96# -> kFmaddDoubleX2 0# 0#
  97# -> kFmaddDoubleX2 0# 1#
  98# -> kFmaddDoubleX2 1# 0#
  99# -> kFmaddDoubleX2 1# 1#
  100# -> kFmaddDoubleX2 2# 0#
  101# -> kFmaddDoubleX2 2# 1#
  102# -> kFmaddDoubleX2 3# 0#
  103# -> kFmaddDoubleX2 3# 1#
  104# -> kFmsubDoubleX2 0# 0#
  105# -> kFmsubDoubleX2 0# 1#
  106# -> kFmsubDoubleX2 1# 0#
  107# -> kFmsubDoubleX2 1# 1#
  108# -> kFmsubDoubleX2 2# 0#
  109# -> kFmsubDoubleX2 2# 1#
  110# -> kFmsubDoubleX2 3# 0#
  111# -> kFmsubDoubleX2 3# 1#
  112# -> kFnmaddDoubleX2 0# 0#
  113# -> kFnmaddDoubleX2 0# 1#
  114# -> kFnmaddDoubleX2 1# 0#
  115# -> kFnmaddDoubleX2 1# 1#
  116# -> kFnmaddDoubleX2 2# 0#
  117# -> kFnmaddDoubleX2 2# 1#
  118# -> kFnmaddDoubleX2 3# 0#
  119# -> kFnmaddDoubleX2 3# 1#
  120# -> kFnmsubDoubleX2 0# 0#
  121# -> kFnmsubDoubleX2 0# 1#
  122# -> kFnmsubDoubleX2 1# 0#
  123# -> kFnmsubDoubleX2 1# 1#
  124# -> kFnmsubDoubleX2 2# 0#
  125# -> kFnmsubDoubleX2 2# 1#
  126# -> kFnmsubDoubleX2 3# 0#
  127# -> kFnmsubDoubleX2 3# 1#
  128# -> kFmaddDoubleX4 0# 0#
  129# -> kFmaddDoubleX4 0# 1#
  130# -> kFmaddDoubleX4 1# 0#
  131# -> kFmaddDoubleX4 1# 1#
  132# -> kFmaddDoubleX4 2# 0#
  133# -> kFmaddDoubleX4 2# 1#
  134# -> kFmaddDoubleX4 3# 0#
  135# -> kFmaddDoubleX4 3# 1#
  136# -> kFmsubDoubleX4 0# 0#
  137# -> kFmsubDoubleX4 0# 1#
  138# -> kFmsubDoubleX4 1# 0#
  139# -> kFmsubDoubleX4 1# 1#
  140# -> kFmsubDoubleX4 2# 0#
  141# -> kFmsubDoubleX4 2# 1#
  142# -> kFmsubDoubleX4 3# 0#
  143# -> kFmsubDoubleX4 3# 1#
  144# -> kFnmaddDoubleX4 0# 0#
  145# -> kFnmaddDoubleX4 0# 1#
  146# -> kFnmaddDoubleX4 1# 0#
  147# -> kFnmaddDoubleX4 1# 1#
  148# -> kFnmaddDoubleX4 2# 0#
  149# -> kFnmaddDoubleX4 2# 1#
  150# -> kFnmaddDoubleX4 3# 0#
  151# -> kFnmaddDoubleX4 3# 1#
  152# -> kFnmsubDoubleX4 0# 0#
  153# -> kFnmsubDoubleX4 0# 1#
  154# -> kFnmsubDoubleX4 1# 0#
  155# -> kFnmsubDoubleX4 1# 1#
  156# -> kFnmsubDoubleX4 2# 0#
  157# -> kFnmsubDoubleX4 2# 1#
  158# -> kFnmsubDoubleX4 3# 0#
  159# -> kFnmsubDoubleX4 3# 1#
  160# -> kFmaddDoubleX8 0# 0#
  161# -> kFmaddDoubleX8 0# 1#
  162# -> kFmaddDoubleX8 1# 0#
  163# -> kFmaddDoubleX8 1# 1#
  164# -> kFmaddDoubleX8 2# 0#
  165# -> kFmaddDoubleX8 2# 1#
  166# -> kFmaddDoubleX8 3# 0#
  167# -> kFmaddDoubleX8 3# 1#
  168# -> kFmsubDoubleX8 0# 0#
  169# -> kFmsubDoubleX8 0# 1#
  170# -> kFmsubDoubleX8 1# 0#
  171# -> kFmsubDoubleX8 1# 1#
  172# -> kFmsubDoubleX8 2# 0#
  173# -> kFmsubDoubleX8 2# 1#
  174# -> kFmsubDoubleX8 3# 0#
  175# -> kFmsubDoubleX8 3# 1#
  176# -> kFnmaddDoubleX8 0# 0#
  177# -> kFnmaddDoubleX8 0# 1#
  178# -> kFnmaddDoubleX8 1# 0#
  179# -> kFnmaddDoubleX8 1# 1#
  180# -> kFnmaddDoubleX8 2# 0#
  181# -> kFnmaddDoubleX8 2# 1#
  182# -> kFnmaddDoubleX8 3# 0#
  183# -> kFnmaddDoubleX8 3# 1#
  184# -> kFnmsubDoubleX8 0# 0#
  185# -> kFnmsubDoubleX8 0# 1#
  186# -> kFnmsubDoubleX8 1# 0#
  187# -> kFnmsubDoubleX8 1# 1#
  188# -> kFnmsubDoubleX8 2# 0#
  189# -> kFnmsubDoubleX8 2# 1#
  190# -> kFnmsubDoubleX8 3# 0#
  191# -> kFnmsubDoubleX8 3# 1#
  _ -> -1#
