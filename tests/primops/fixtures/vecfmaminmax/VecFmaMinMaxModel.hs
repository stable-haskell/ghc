-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD FMA + min/max scalar model (sources only). Mirrors
-- VecFmaMinMaxSlice.entry over the same flat case index with lane-at-a-time
-- scalar execution: scalar fmadd/fmsub/fnmadd/fnmsub primops per FMA lane,
-- comparison-selected lanes per min/max lane (signed order for Int,
-- unsigned for Word, MINMAX-FP-001 for Float/Double), and the identical
-- index-weighted observation fold. Input builders are shared by
-- construction (one case table emits both files); the independent leg is
-- the scalar execution path versus the vector primop path.
-- Mirror: the same bytes ship under jvm/compiler/.../fixtures/vecfmaminmax/
-- and tests/primops/fixtures/vecfmaminmax/; the primops copy is canonical.
module VecFmaMinMaxModel (modelEntry, caseCount) where

import GHC.Exts

caseCount :: Int
caseCount = 600

-- wFmaddFloatX4 / mFmaddFloatX4: cases 0-11
-- wFmsubFloatX4 / mFmsubFloatX4: cases 12-23
-- wFnmaddFloatX4 / mFnmaddFloatX4: cases 24-35
-- wFnmsubFloatX4 / mFnmsubFloatX4: cases 36-47
-- wFmaddFloatX8 / mFmaddFloatX8: cases 48-59
-- wFmsubFloatX8 / mFmsubFloatX8: cases 60-71
-- wFnmaddFloatX8 / mFnmaddFloatX8: cases 72-83
-- wFnmsubFloatX8 / mFnmsubFloatX8: cases 84-95
-- wFmaddFloatX16 / mFmaddFloatX16: cases 96-107
-- wFmsubFloatX16 / mFmsubFloatX16: cases 108-119
-- wFnmaddFloatX16 / mFnmaddFloatX16: cases 120-131
-- wFnmsubFloatX16 / mFnmsubFloatX16: cases 132-143
-- wFmaddDoubleX2 / mFmaddDoubleX2: cases 144-155
-- wFmsubDoubleX2 / mFmsubDoubleX2: cases 156-167
-- wFnmaddDoubleX2 / mFnmaddDoubleX2: cases 168-179
-- wFnmsubDoubleX2 / mFnmsubDoubleX2: cases 180-191
-- wFmaddDoubleX4 / mFmaddDoubleX4: cases 192-203
-- wFmsubDoubleX4 / mFmsubDoubleX4: cases 204-215
-- wFnmaddDoubleX4 / mFnmaddDoubleX4: cases 216-227
-- wFnmsubDoubleX4 / mFnmsubDoubleX4: cases 228-239
-- wFmaddDoubleX8 / mFmaddDoubleX8: cases 240-251
-- wFmsubDoubleX8 / mFmsubDoubleX8: cases 252-263
-- wFnmaddDoubleX8 / mFnmaddDoubleX8: cases 264-275
-- wFnmsubDoubleX8 / mFnmsubDoubleX8: cases 276-287
-- wMinInt8X16 / mMinInt8X16: cases 288-291
-- wMaxInt8X16 / mMaxInt8X16: cases 292-295
-- wMinInt16X8 / mMinInt16X8: cases 296-299
-- wMaxInt16X8 / mMaxInt16X8: cases 300-303
-- wMinInt32X4 / mMinInt32X4: cases 304-307
-- wMaxInt32X4 / mMaxInt32X4: cases 308-311
-- wMinInt64X2 / mMinInt64X2: cases 312-315
-- wMaxInt64X2 / mMaxInt64X2: cases 316-319
-- wMinWord8X16 / mMinWord8X16: cases 320-323
-- wMaxWord8X16 / mMaxWord8X16: cases 324-327
-- wMinWord16X8 / mMinWord16X8: cases 328-331
-- wMaxWord16X8 / mMaxWord16X8: cases 332-335
-- wMinWord32X4 / mMinWord32X4: cases 336-339
-- wMaxWord32X4 / mMaxWord32X4: cases 340-343
-- wMinWord64X2 / mMinWord64X2: cases 344-347
-- wMaxWord64X2 / mMaxWord64X2: cases 348-351
-- wMinFloatX4 / mMinFloatX4: cases 352-361
-- wMaxFloatX4 / mMaxFloatX4: cases 362-371
-- wMinDoubleX2 / mMinDoubleX2: cases 372-381
-- wMaxDoubleX2 / mMaxDoubleX2: cases 382-391
-- wMinInt8X32 / mMinInt8X32: cases 392-395
-- wMaxInt8X32 / mMaxInt8X32: cases 396-399
-- wMinInt16X16 / mMinInt16X16: cases 400-403
-- wMaxInt16X16 / mMaxInt16X16: cases 404-407
-- wMinInt32X8 / mMinInt32X8: cases 408-411
-- wMaxInt32X8 / mMaxInt32X8: cases 412-415
-- wMinInt64X4 / mMinInt64X4: cases 416-419
-- wMaxInt64X4 / mMaxInt64X4: cases 420-423
-- wMinWord8X32 / mMinWord8X32: cases 424-427
-- wMaxWord8X32 / mMaxWord8X32: cases 428-431
-- wMinWord16X16 / mMinWord16X16: cases 432-435
-- wMaxWord16X16 / mMaxWord16X16: cases 436-439
-- wMinWord32X8 / mMinWord32X8: cases 440-443
-- wMaxWord32X8 / mMaxWord32X8: cases 444-447
-- wMinWord64X4 / mMinWord64X4: cases 448-451
-- wMaxWord64X4 / mMaxWord64X4: cases 452-455
-- wMinFloatX8 / mMinFloatX8: cases 456-465
-- wMaxFloatX8 / mMaxFloatX8: cases 466-475
-- wMinDoubleX4 / mMinDoubleX4: cases 476-485
-- wMaxDoubleX4 / mMaxDoubleX4: cases 486-495
-- wMinInt8X64 / mMinInt8X64: cases 496-499
-- wMaxInt8X64 / mMaxInt8X64: cases 500-503
-- wMinInt16X32 / mMinInt16X32: cases 504-507
-- wMaxInt16X32 / mMaxInt16X32: cases 508-511
-- wMinInt32X16 / mMinInt32X16: cases 512-515
-- wMaxInt32X16 / mMaxInt32X16: cases 516-519
-- wMinInt64X8 / mMinInt64X8: cases 520-523
-- wMaxInt64X8 / mMaxInt64X8: cases 524-527
-- wMinWord8X64 / mMinWord8X64: cases 528-531
-- wMaxWord8X64 / mMaxWord8X64: cases 532-535
-- wMinWord16X32 / mMinWord16X32: cases 536-539
-- wMaxWord16X32 / mMaxWord16X32: cases 540-543
-- wMinWord32X16 / mMinWord32X16: cases 544-547
-- wMaxWord32X16 / mMaxWord32X16: cases 548-551
-- wMinWord64X8 / mMinWord64X8: cases 552-555
-- wMaxWord64X8 / mMaxWord64X8: cases 556-559
-- wMinFloatX16 / mMinFloatX16: cases 560-569
-- wMaxFloatX16 / mMaxFloatX16: cases 570-579
-- wMinDoubleX8 / mMinDoubleX8: cases 580-589
-- wMaxDoubleX8 / mMaxDoubleX8: cases 590-599

bFmaXFloatX4 :: Int# -> Int# -> Word#
bFmaXFloatX4 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> plusWord# 0x7FC00000## (int2Word# i)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaYFloatX4 :: Int# -> Int# -> Word#
bFmaYFloatX4 c i = case c of
  0# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0xABCD##)
  1# -> plusWord# 0x3F800000## (int2Word# i)
  2# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaZFloatX4 :: Int# -> Int# -> Word#
bFmaZFloatX4 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0xD77FFFFE##
  5# -> 0x577FFFFE##
  _ -> 0##
mFmaddFloatX4 :: Int# -> Int# -> Int#
mFmaddFloatX4 c obs = mFmaddFloatX4Go c obs 0# 0## 0#
mFmaddFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> mFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFmsubFloatX4 :: Int# -> Int# -> Int#
mFmsubFloatX4 c obs = mFmsubFloatX4Go c obs 0# 0## 0#
mFmsubFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> mFmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmaddFloatX4 :: Int# -> Int# -> Int#
mFnmaddFloatX4 c obs = mFnmaddFloatX4Go c obs 0# 0## 0#
mFnmaddFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> mFnmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmsubFloatX4 :: Int# -> Int# -> Int#
mFnmsubFloatX4 c obs = mFnmsubFloatX4Go c obs 0# 0## 0#
mFnmsubFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> mFnmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmsubFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
bFmaXFloatX8 :: Int# -> Int# -> Word#
bFmaXFloatX8 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> plusWord# 0x7FC00000## (int2Word# i)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaYFloatX8 :: Int# -> Int# -> Word#
bFmaYFloatX8 c i = case c of
  0# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0xABCD##)
  1# -> plusWord# 0x3F800000## (int2Word# i)
  2# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaZFloatX8 :: Int# -> Int# -> Word#
bFmaZFloatX8 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0xD77FFFFE##
  5# -> 0x577FFFFE##
  _ -> 0##
mFmaddFloatX8 :: Int# -> Int# -> Int#
mFmaddFloatX8 c obs = mFmaddFloatX8Go c obs 0# 0## 0#
mFmaddFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> mFmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFmsubFloatX8 :: Int# -> Int# -> Int#
mFmsubFloatX8 c obs = mFmsubFloatX8Go c obs 0# 0## 0#
mFmsubFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> mFmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmaddFloatX8 :: Int# -> Int# -> Int#
mFnmaddFloatX8 c obs = mFnmaddFloatX8Go c obs 0# 0## 0#
mFnmaddFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> mFnmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmaddFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmsubFloatX8 :: Int# -> Int# -> Int#
mFnmsubFloatX8 c obs = mFnmsubFloatX8Go c obs 0# 0## 0#
mFnmsubFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c i))) of { r -> case neFloat# r r of { 1# -> mFnmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmsubFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
bFmaXFloatX16 :: Int# -> Int# -> Word#
bFmaXFloatX16 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> plusWord# 0x7FC00000## (int2Word# i)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaYFloatX16 :: Int# -> Int# -> Word#
bFmaYFloatX16 c i = case c of
  0# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0xABCD##)
  1# -> plusWord# 0x3F800000## (int2Word# i)
  2# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##
bFmaZFloatX16 :: Int# -> Int# -> Word#
bFmaZFloatX16 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0xD77FFFFE##
  5# -> 0x577FFFFE##
  _ -> 0##
mFmaddFloatX16 :: Int# -> Int# -> Int#
mFmaddFloatX16 c obs = mFmaddFloatX16Go c obs 0# 0## 0#
mFmaddFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> mFmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFmsubFloatX16 :: Int# -> Int# -> Int#
mFmsubFloatX16 c obs = mFmsubFloatX16Go c obs 0# 0## 0#
mFmsubFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> mFmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmaddFloatX16 :: Int# -> Int# -> Int#
mFnmaddFloatX16 c obs = mFnmaddFloatX16Go c obs 0# 0## 0#
mFnmaddFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> mFnmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmaddFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
mFnmsubFloatX16 :: Int# -> Int# -> Int#
mFnmsubFloatX16 c obs = mFnmsubFloatX16Go c obs 0# 0## 0#
mFnmsubFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubFloat# (castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c i))) of { r -> case neFloat# r r of { 1# -> mFnmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mFnmsubFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
bFmaXDoubleX2 :: Int# -> Int# -> Word#
bFmaXDoubleX2 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaYDoubleX2 :: Int# -> Int# -> Word#
bFmaYDoubleX2 c i = case c of
  0# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x3FF0000000000000## (int2Word# i)
  2# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaZDoubleX2 :: Int# -> Int# -> Word#
bFmaZDoubleX2 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0xC68FFFFFFFFFFFFE##
  5# -> 0x468FFFFFFFFFFFFE##
  _ -> 0##
mFmaddDoubleX2 :: Int# -> Int# -> Int#
mFmaddDoubleX2 c obs = mFmaddDoubleX2Go c obs 0# 0## 0#
mFmaddDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> mFmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFmsubDoubleX2 :: Int# -> Int# -> Int#
mFmsubDoubleX2 c obs = mFmsubDoubleX2Go c obs 0# 0## 0#
mFmsubDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> mFmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmaddDoubleX2 :: Int# -> Int# -> Int#
mFnmaddDoubleX2 c obs = mFnmaddDoubleX2Go c obs 0# 0## 0#
mFnmaddDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> mFnmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmaddDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmsubDoubleX2 :: Int# -> Int# -> Int#
mFnmsubDoubleX2 c obs = mFnmsubDoubleX2Go c obs 0# 0## 0#
mFnmsubDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c i))) of { r -> case (r /=## r) of { 1# -> mFnmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmsubDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
bFmaXDoubleX4 :: Int# -> Int# -> Word#
bFmaXDoubleX4 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaYDoubleX4 :: Int# -> Int# -> Word#
bFmaYDoubleX4 c i = case c of
  0# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x3FF0000000000000## (int2Word# i)
  2# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaZDoubleX4 :: Int# -> Int# -> Word#
bFmaZDoubleX4 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0xC68FFFFFFFFFFFFE##
  5# -> 0x468FFFFFFFFFFFFE##
  _ -> 0##
mFmaddDoubleX4 :: Int# -> Int# -> Int#
mFmaddDoubleX4 c obs = mFmaddDoubleX4Go c obs 0# 0## 0#
mFmaddDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> mFmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFmsubDoubleX4 :: Int# -> Int# -> Int#
mFmsubDoubleX4 c obs = mFmsubDoubleX4Go c obs 0# 0## 0#
mFmsubDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> mFmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmaddDoubleX4 :: Int# -> Int# -> Int#
mFnmaddDoubleX4 c obs = mFnmaddDoubleX4Go c obs 0# 0## 0#
mFnmaddDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> mFnmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmaddDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmsubDoubleX4 :: Int# -> Int# -> Int#
mFnmsubDoubleX4 c obs = mFnmsubDoubleX4Go c obs 0# 0## 0#
mFnmsubDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c i))) of { r -> case (r /=## r) of { 1# -> mFnmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmsubDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
bFmaXDoubleX8 :: Int# -> Int# -> Word#
bFmaXDoubleX8 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 1# of { 0# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> plusWord# 0x7FF8000000000000## (int2Word# i)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaYDoubleX8 :: Int# -> Int# -> Word#
bFmaYDoubleX8 c i = case c of
  0# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x3FF0000000000000## (int2Word# i)
  2# -> plusWord# 0x4008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0x433FFFFFFFFFFFFF##
  5# -> 0x433FFFFFFFFFFFFF##
  _ -> 0##
bFmaZDoubleX8 :: Int# -> Int# -> Word#
bFmaZDoubleX8 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  3# -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  4# -> 0xC68FFFFFFFFFFFFE##
  5# -> 0x468FFFFFFFFFFFFE##
  _ -> 0##
mFmaddDoubleX8 :: Int# -> Int# -> Int#
mFmaddDoubleX8 c obs = mFmaddDoubleX8Go c obs 0# 0## 0#
mFmaddDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmaddDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> mFmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFmsubDoubleX8 :: Int# -> Int# -> Int#
mFmsubDoubleX8 c obs = mFmsubDoubleX8Go c obs 0# 0## 0#
mFmsubDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFmsubDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> mFmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmaddDoubleX8 :: Int# -> Int# -> Int#
mFnmaddDoubleX8 c obs = mFnmaddDoubleX8Go c obs 0# 0## 0#
mFnmaddDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmaddDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmaddDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> mFnmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmaddDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
mFnmsubDoubleX8 :: Int# -> Int# -> Int#
mFnmsubDoubleX8 c obs = mFnmsubDoubleX8Go c obs 0# 0## 0#
mFnmsubDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mFnmsubDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fnmsubDouble# (castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c i))) (castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c i))) of { r -> case (r /=## r) of { 1# -> mFnmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mFnmsubDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word64ToWord# (castDoubleToWord64# r)))) nn } }
bMmAInt8X16 :: Int# -> Int# -> Word#
bMmAInt8X16 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt8X16 :: Int# -> Int# -> Word#
bMmBInt8X16 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt8X16 :: Int# -> Int# -> Int#
mMinInt8X16 c obs = case obs of { _ -> mMinInt8X16Go c 0# 0## }
mMinInt8X16Go :: Int# -> Int# -> Word# -> Int#
mMinInt8X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinInt8X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X16 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X16 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X16 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X16 c i)))) }))))
mMaxInt8X16 :: Int# -> Int# -> Int#
mMaxInt8X16 c obs = case obs of { _ -> mMaxInt8X16Go c 0# 0## }
mMaxInt8X16Go :: Int# -> Int# -> Word# -> Int#
mMaxInt8X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxInt8X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X16 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X16 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X16 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X16 c i)))) }))))
bMmAInt16X8 :: Int# -> Int# -> Word#
bMmAInt16X8 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt16X8 :: Int# -> Int# -> Word#
bMmBInt16X8 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt16X8 :: Int# -> Int# -> Int#
mMinInt16X8 c obs = case obs of { _ -> mMinInt16X8Go c 0# 0## }
mMinInt16X8Go :: Int# -> Int# -> Word# -> Int#
mMinInt16X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinInt16X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X8 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X8 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X8 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X8 c i)))) }))))
mMaxInt16X8 :: Int# -> Int# -> Int#
mMaxInt16X8 c obs = case obs of { _ -> mMaxInt16X8Go c 0# 0## }
mMaxInt16X8Go :: Int# -> Int# -> Word# -> Int#
mMaxInt16X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxInt16X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X8 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X8 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X8 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X8 c i)))) }))))
bMmAInt32X4 :: Int# -> Int# -> Word#
bMmAInt32X4 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt32X4 :: Int# -> Int# -> Word#
bMmBInt32X4 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt32X4 :: Int# -> Int# -> Int#
mMinInt32X4 c obs = case obs of { _ -> mMinInt32X4Go c 0# 0## }
mMinInt32X4Go :: Int# -> Int# -> Word# -> Int#
mMinInt32X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMinInt32X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X4 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X4 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X4 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X4 c i)))) }))))
mMaxInt32X4 :: Int# -> Int# -> Int#
mMaxInt32X4 c obs = case obs of { _ -> mMaxInt32X4Go c 0# 0## }
mMaxInt32X4Go :: Int# -> Int# -> Word# -> Int#
mMaxInt32X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMaxInt32X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X4 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X4 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X4 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X4 c i)))) }))))
bMmAInt64X2 :: Int# -> Int# -> Word#
bMmAInt64X2 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt64X2 :: Int# -> Int# -> Word#
bMmBInt64X2 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt64X2 :: Int# -> Int# -> Int#
mMinInt64X2 c obs = case obs of { _ -> mMinInt64X2Go c 0# 0## }
mMinInt64X2Go :: Int# -> Int# -> Word# -> Int#
mMinInt64X2Go c i acc = case i ==# 2# of
  1# -> word2Int# acc
  _ -> mMinInt64X2Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X2 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X2 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X2 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X2 c i)))) }))))
mMaxInt64X2 :: Int# -> Int# -> Int#
mMaxInt64X2 c obs = case obs of { _ -> mMaxInt64X2Go c 0# 0## }
mMaxInt64X2Go :: Int# -> Int# -> Word# -> Int#
mMaxInt64X2Go c i acc = case i ==# 2# of
  1# -> word2Int# acc
  _ -> mMaxInt64X2Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X2 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X2 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X2 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X2 c i)))) }))))
bMmAWord8X16 :: Int# -> Int# -> Word#
bMmAWord8X16 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord8X16 :: Int# -> Int# -> Word#
bMmBWord8X16 c i = case c of
  0# -> plusWord# 0xFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord8X16 :: Int# -> Int# -> Int#
mMinWord8X16 c obs = case obs of { _ -> mMinWord8X16Go c 0# 0## }
mMinWord8X16Go :: Int# -> Int# -> Word# -> Int#
mMinWord8X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinWord8X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X16 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X16 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmBWord8X16 c i))); _ -> (word8ToWord# (wordToWord8# (bMmAWord8X16 c i))) })))
mMaxWord8X16 :: Int# -> Int# -> Int#
mMaxWord8X16 c obs = case obs of { _ -> mMaxWord8X16Go c 0# 0## }
mMaxWord8X16Go :: Int# -> Int# -> Word# -> Int#
mMaxWord8X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxWord8X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X16 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X16 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmAWord8X16 c i))); _ -> (word8ToWord# (wordToWord8# (bMmBWord8X16 c i))) })))
bMmAWord16X8 :: Int# -> Int# -> Word#
bMmAWord16X8 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord16X8 :: Int# -> Int# -> Word#
bMmBWord16X8 c i = case c of
  0# -> plusWord# 0xFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord16X8 :: Int# -> Int# -> Int#
mMinWord16X8 c obs = case obs of { _ -> mMinWord16X8Go c 0# 0## }
mMinWord16X8Go :: Int# -> Int# -> Word# -> Int#
mMinWord16X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinWord16X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X8 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X8 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmBWord16X8 c i))); _ -> (word16ToWord# (wordToWord16# (bMmAWord16X8 c i))) })))
mMaxWord16X8 :: Int# -> Int# -> Int#
mMaxWord16X8 c obs = case obs of { _ -> mMaxWord16X8Go c 0# 0## }
mMaxWord16X8Go :: Int# -> Int# -> Word# -> Int#
mMaxWord16X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxWord16X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X8 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X8 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmAWord16X8 c i))); _ -> (word16ToWord# (wordToWord16# (bMmBWord16X8 c i))) })))
bMmAWord32X4 :: Int# -> Int# -> Word#
bMmAWord32X4 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord32X4 :: Int# -> Int# -> Word#
bMmBWord32X4 c i = case c of
  0# -> plusWord# 0xFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord32X4 :: Int# -> Int# -> Int#
mMinWord32X4 c obs = case obs of { _ -> mMinWord32X4Go c 0# 0## }
mMinWord32X4Go :: Int# -> Int# -> Word# -> Int#
mMinWord32X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMinWord32X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X4 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X4 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmBWord32X4 c i))); _ -> (word32ToWord# (wordToWord32# (bMmAWord32X4 c i))) })))
mMaxWord32X4 :: Int# -> Int# -> Int#
mMaxWord32X4 c obs = case obs of { _ -> mMaxWord32X4Go c 0# 0## }
mMaxWord32X4Go :: Int# -> Int# -> Word# -> Int#
mMaxWord32X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMaxWord32X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X4 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X4 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmAWord32X4 c i))); _ -> (word32ToWord# (wordToWord32# (bMmBWord32X4 c i))) })))
bMmAWord64X2 :: Int# -> Int# -> Word#
bMmAWord64X2 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord64X2 :: Int# -> Int# -> Word#
bMmBWord64X2 c i = case c of
  0# -> plusWord# 0xFFFFFFFFFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord64X2 :: Int# -> Int# -> Int#
mMinWord64X2 c obs = case obs of { _ -> mMinWord64X2Go c 0# 0## }
mMinWord64X2Go :: Int# -> Int# -> Word# -> Int#
mMinWord64X2Go c i acc = case i ==# 2# of
  1# -> word2Int# acc
  _ -> mMinWord64X2Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X2 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X2 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmBWord64X2 c i))); _ -> (word64ToWord# (wordToWord64# (bMmAWord64X2 c i))) })))
mMaxWord64X2 :: Int# -> Int# -> Int#
mMaxWord64X2 c obs = case obs of { _ -> mMaxWord64X2Go c 0# 0## }
mMaxWord64X2Go :: Int# -> Int# -> Word# -> Int#
mMaxWord64X2Go c i acc = case i ==# 2# of
  1# -> word2Int# acc
  _ -> mMaxWord64X2Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X2 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X2 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmAWord64X2 c i))); _ -> (word64ToWord# (wordToWord64# (bMmBWord64X2 c i))) })))
bMmAFloatX4 :: Int# -> Int# -> Word#
bMmAFloatX4 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); _ -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x10##) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
bMmBFloatX4 :: Int# -> Int# -> Word#
bMmBFloatX4 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0x7F800000##; 2# -> 0xFF800000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x10##); _ -> plusWord# 0xFFC00000## (int2Word# i) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
mMinFloatX4 :: Int# -> Int# -> Int#
mMinFloatX4 c obs = mMinFloatX4Go c obs 0# 0## 0#
mMinFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) of { 1# -> mMinFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> mMinFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMinFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) 0.0# of { 1# -> (case and# (or# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i)))))) 0x80000000## of { 0## -> 0##; _ -> 0x80000000## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))) }) }))) nn } }
mMaxFloatX4 :: Int# -> Int# -> Int#
mMaxFloatX4 c obs = mMaxFloatX4Go c obs 0# 0## 0#
mMaxFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) of { 1# -> mMaxFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> mMaxFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMaxFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) 0.0# of { 1# -> (case eqWord# (and# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i)))))) 0x80000000## of { 1# -> 0x80000000##; _ -> 0## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c i))))) }) }))) nn } }
bMmADoubleX2 :: Int# -> Int# -> Word#
bMmADoubleX2 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); _ -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x10000##) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
bMmBDoubleX2 :: Int# -> Int# -> Word#
bMmBDoubleX2 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0x7FF0000000000000##; 2# -> 0xFFF0000000000000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x10000##); _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
mMinDoubleX2 :: Int# -> Int# -> Int#
mMinDoubleX2 c obs = mMinDoubleX2Go c obs 0# 0## 0#
mMinDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i)))) of { 1# -> mMinDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> mMinDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMinDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))) ==## 0.0##) of { 1# -> (case and# (or# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))))) 0x8000000000000000## of { 0## -> 0##; _ -> 0x8000000000000000## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))) }) }))) nn } }
mMaxDoubleX2 :: Int# -> Int# -> Int#
mMaxDoubleX2 c obs = mMaxDoubleX2Go c obs 0# 0## 0#
mMaxDoubleX2Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxDoubleX2Go c obs i acc nn = case i ==# 2# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i)))) of { 1# -> mMaxDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> mMaxDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMaxDoubleX2Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))) ==## 0.0##) of { 1# -> (case eqWord# (and# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))))) 0x8000000000000000## of { 1# -> 0x8000000000000000##; _ -> 0## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c i))))) }) }))) nn } }
bMmAInt8X32 :: Int# -> Int# -> Word#
bMmAInt8X32 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt8X32 :: Int# -> Int# -> Word#
bMmBInt8X32 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt8X32 :: Int# -> Int# -> Int#
mMinInt8X32 c obs = case obs of { _ -> mMinInt8X32Go c 0# 0## }
mMinInt8X32Go :: Int# -> Int# -> Word# -> Int#
mMinInt8X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMinInt8X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X32 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X32 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X32 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X32 c i)))) }))))
mMaxInt8X32 :: Int# -> Int# -> Int#
mMaxInt8X32 c obs = case obs of { _ -> mMaxInt8X32Go c 0# 0## }
mMaxInt8X32Go :: Int# -> Int# -> Word# -> Int#
mMaxInt8X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMaxInt8X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X32 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X32 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X32 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X32 c i)))) }))))
bMmAInt16X16 :: Int# -> Int# -> Word#
bMmAInt16X16 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt16X16 :: Int# -> Int# -> Word#
bMmBInt16X16 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt16X16 :: Int# -> Int# -> Int#
mMinInt16X16 c obs = case obs of { _ -> mMinInt16X16Go c 0# 0## }
mMinInt16X16Go :: Int# -> Int# -> Word# -> Int#
mMinInt16X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinInt16X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X16 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X16 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X16 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X16 c i)))) }))))
mMaxInt16X16 :: Int# -> Int# -> Int#
mMaxInt16X16 c obs = case obs of { _ -> mMaxInt16X16Go c 0# 0## }
mMaxInt16X16Go :: Int# -> Int# -> Word# -> Int#
mMaxInt16X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxInt16X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X16 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X16 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X16 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X16 c i)))) }))))
bMmAInt32X8 :: Int# -> Int# -> Word#
bMmAInt32X8 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt32X8 :: Int# -> Int# -> Word#
bMmBInt32X8 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt32X8 :: Int# -> Int# -> Int#
mMinInt32X8 c obs = case obs of { _ -> mMinInt32X8Go c 0# 0## }
mMinInt32X8Go :: Int# -> Int# -> Word# -> Int#
mMinInt32X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinInt32X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X8 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X8 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X8 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X8 c i)))) }))))
mMaxInt32X8 :: Int# -> Int# -> Int#
mMaxInt32X8 c obs = case obs of { _ -> mMaxInt32X8Go c 0# 0## }
mMaxInt32X8Go :: Int# -> Int# -> Word# -> Int#
mMaxInt32X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxInt32X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X8 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X8 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X8 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X8 c i)))) }))))
bMmAInt64X4 :: Int# -> Int# -> Word#
bMmAInt64X4 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt64X4 :: Int# -> Int# -> Word#
bMmBInt64X4 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt64X4 :: Int# -> Int# -> Int#
mMinInt64X4 c obs = case obs of { _ -> mMinInt64X4Go c 0# 0## }
mMinInt64X4Go :: Int# -> Int# -> Word# -> Int#
mMinInt64X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMinInt64X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X4 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X4 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X4 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X4 c i)))) }))))
mMaxInt64X4 :: Int# -> Int# -> Int#
mMaxInt64X4 c obs = case obs of { _ -> mMaxInt64X4Go c 0# 0## }
mMaxInt64X4Go :: Int# -> Int# -> Word# -> Int#
mMaxInt64X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMaxInt64X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X4 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X4 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X4 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X4 c i)))) }))))
bMmAWord8X32 :: Int# -> Int# -> Word#
bMmAWord8X32 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord8X32 :: Int# -> Int# -> Word#
bMmBWord8X32 c i = case c of
  0# -> plusWord# 0xFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord8X32 :: Int# -> Int# -> Int#
mMinWord8X32 c obs = case obs of { _ -> mMinWord8X32Go c 0# 0## }
mMinWord8X32Go :: Int# -> Int# -> Word# -> Int#
mMinWord8X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMinWord8X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X32 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X32 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmBWord8X32 c i))); _ -> (word8ToWord# (wordToWord8# (bMmAWord8X32 c i))) })))
mMaxWord8X32 :: Int# -> Int# -> Int#
mMaxWord8X32 c obs = case obs of { _ -> mMaxWord8X32Go c 0# 0## }
mMaxWord8X32Go :: Int# -> Int# -> Word# -> Int#
mMaxWord8X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMaxWord8X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X32 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X32 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmAWord8X32 c i))); _ -> (word8ToWord# (wordToWord8# (bMmBWord8X32 c i))) })))
bMmAWord16X16 :: Int# -> Int# -> Word#
bMmAWord16X16 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord16X16 :: Int# -> Int# -> Word#
bMmBWord16X16 c i = case c of
  0# -> plusWord# 0xFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord16X16 :: Int# -> Int# -> Int#
mMinWord16X16 c obs = case obs of { _ -> mMinWord16X16Go c 0# 0## }
mMinWord16X16Go :: Int# -> Int# -> Word# -> Int#
mMinWord16X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinWord16X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X16 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X16 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmBWord16X16 c i))); _ -> (word16ToWord# (wordToWord16# (bMmAWord16X16 c i))) })))
mMaxWord16X16 :: Int# -> Int# -> Int#
mMaxWord16X16 c obs = case obs of { _ -> mMaxWord16X16Go c 0# 0## }
mMaxWord16X16Go :: Int# -> Int# -> Word# -> Int#
mMaxWord16X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxWord16X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X16 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X16 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmAWord16X16 c i))); _ -> (word16ToWord# (wordToWord16# (bMmBWord16X16 c i))) })))
bMmAWord32X8 :: Int# -> Int# -> Word#
bMmAWord32X8 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord32X8 :: Int# -> Int# -> Word#
bMmBWord32X8 c i = case c of
  0# -> plusWord# 0xFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord32X8 :: Int# -> Int# -> Int#
mMinWord32X8 c obs = case obs of { _ -> mMinWord32X8Go c 0# 0## }
mMinWord32X8Go :: Int# -> Int# -> Word# -> Int#
mMinWord32X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinWord32X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X8 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X8 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmBWord32X8 c i))); _ -> (word32ToWord# (wordToWord32# (bMmAWord32X8 c i))) })))
mMaxWord32X8 :: Int# -> Int# -> Int#
mMaxWord32X8 c obs = case obs of { _ -> mMaxWord32X8Go c 0# 0## }
mMaxWord32X8Go :: Int# -> Int# -> Word# -> Int#
mMaxWord32X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxWord32X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X8 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X8 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmAWord32X8 c i))); _ -> (word32ToWord# (wordToWord32# (bMmBWord32X8 c i))) })))
bMmAWord64X4 :: Int# -> Int# -> Word#
bMmAWord64X4 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord64X4 :: Int# -> Int# -> Word#
bMmBWord64X4 c i = case c of
  0# -> plusWord# 0xFFFFFFFFFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord64X4 :: Int# -> Int# -> Int#
mMinWord64X4 c obs = case obs of { _ -> mMinWord64X4Go c 0# 0## }
mMinWord64X4Go :: Int# -> Int# -> Word# -> Int#
mMinWord64X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMinWord64X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X4 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X4 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmBWord64X4 c i))); _ -> (word64ToWord# (wordToWord64# (bMmAWord64X4 c i))) })))
mMaxWord64X4 :: Int# -> Int# -> Int#
mMaxWord64X4 c obs = case obs of { _ -> mMaxWord64X4Go c 0# 0## }
mMaxWord64X4Go :: Int# -> Int# -> Word# -> Int#
mMaxWord64X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> mMaxWord64X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X4 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X4 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmAWord64X4 c i))); _ -> (word64ToWord# (wordToWord64# (bMmBWord64X4 c i))) })))
bMmAFloatX8 :: Int# -> Int# -> Word#
bMmAFloatX8 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); _ -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x10##) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
bMmBFloatX8 :: Int# -> Int# -> Word#
bMmBFloatX8 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0x7F800000##; 2# -> 0xFF800000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x10##); _ -> plusWord# 0xFFC00000## (int2Word# i) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
mMinFloatX8 :: Int# -> Int# -> Int#
mMinFloatX8 c obs = mMinFloatX8Go c obs 0# 0## 0#
mMinFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) of { 1# -> mMinFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> mMinFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMinFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) 0.0# of { 1# -> (case and# (or# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i)))))) 0x80000000## of { 0## -> 0##; _ -> 0x80000000## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))) }) }))) nn } }
mMaxFloatX8 :: Int# -> Int# -> Int#
mMaxFloatX8 c obs = mMaxFloatX8Go c obs 0# 0## 0#
mMaxFloatX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxFloatX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) of { 1# -> mMaxFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> mMaxFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMaxFloatX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) 0.0# of { 1# -> (case eqWord# (and# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i)))))) 0x80000000## of { 1# -> 0x80000000##; _ -> 0## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c i))))) }) }))) nn } }
bMmADoubleX4 :: Int# -> Int# -> Word#
bMmADoubleX4 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); _ -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x10000##) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
bMmBDoubleX4 :: Int# -> Int# -> Word#
bMmBDoubleX4 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0x7FF0000000000000##; 2# -> 0xFFF0000000000000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x10000##); _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
mMinDoubleX4 :: Int# -> Int# -> Int#
mMinDoubleX4 c obs = mMinDoubleX4Go c obs 0# 0## 0#
mMinDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i)))) of { 1# -> mMinDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> mMinDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMinDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))) ==## 0.0##) of { 1# -> (case and# (or# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))))) 0x8000000000000000## of { 0## -> 0##; _ -> 0x8000000000000000## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))) }) }))) nn } }
mMaxDoubleX4 :: Int# -> Int# -> Int#
mMaxDoubleX4 c obs = mMaxDoubleX4Go c obs 0# 0## 0#
mMaxDoubleX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxDoubleX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i)))) of { 1# -> mMaxDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> mMaxDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMaxDoubleX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))) ==## 0.0##) of { 1# -> (case eqWord# (and# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))))) 0x8000000000000000## of { 1# -> 0x8000000000000000##; _ -> 0## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c i))))) }) }))) nn } }
bMmAInt8X64 :: Int# -> Int# -> Word#
bMmAInt8X64 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80##; _ -> 0x7F## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt8X64 :: Int# -> Int# -> Word#
bMmBInt8X64 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7F##; _ -> 0x80## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt8X64 :: Int# -> Int# -> Int#
mMinInt8X64 c obs = case obs of { _ -> mMinInt8X64Go c 0# 0## }
mMinInt8X64Go :: Int# -> Int# -> Word# -> Int#
mMinInt8X64Go c i acc = case i ==# 64# of
  1# -> word2Int# acc
  _ -> mMinInt8X64Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X64 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X64 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X64 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X64 c i)))) }))))
mMaxInt8X64 :: Int# -> Int# -> Int#
mMaxInt8X64 c obs = case obs of { _ -> mMaxInt8X64Go c 0# 0## }
mMaxInt8X64Go :: Int# -> Int# -> Word# -> Int#
mMaxInt8X64Go c i acc = case i ==# 64# of
  1# -> word2Int# acc
  _ -> mMaxInt8X64Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int8ToInt# (intToInt8# (word2Int# (bMmAInt8X64 c i))) ># int8ToInt# (intToInt8# (word2Int# (bMmBInt8X64 c i))) of { 1# -> (int8ToInt# (intToInt8# (word2Int# (bMmAInt8X64 c i)))); _ -> (int8ToInt# (intToInt8# (word2Int# (bMmBInt8X64 c i)))) }))))
bMmAInt16X32 :: Int# -> Int# -> Word#
bMmAInt16X32 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000##; _ -> 0x7FFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt16X32 :: Int# -> Int# -> Word#
bMmBInt16X32 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFF##; _ -> 0x8000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt16X32 :: Int# -> Int# -> Int#
mMinInt16X32 c obs = case obs of { _ -> mMinInt16X32Go c 0# 0## }
mMinInt16X32Go :: Int# -> Int# -> Word# -> Int#
mMinInt16X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMinInt16X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X32 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X32 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X32 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X32 c i)))) }))))
mMaxInt16X32 :: Int# -> Int# -> Int#
mMaxInt16X32 c obs = case obs of { _ -> mMaxInt16X32Go c 0# 0## }
mMaxInt16X32Go :: Int# -> Int# -> Word# -> Int#
mMaxInt16X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMaxInt16X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int16ToInt# (intToInt16# (word2Int# (bMmAInt16X32 c i))) ># int16ToInt# (intToInt16# (word2Int# (bMmBInt16X32 c i))) of { 1# -> (int16ToInt# (intToInt16# (word2Int# (bMmAInt16X32 c i)))); _ -> (int16ToInt# (intToInt16# (word2Int# (bMmBInt16X32 c i)))) }))))
bMmAInt32X16 :: Int# -> Int# -> Word#
bMmAInt32X16 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt32X16 :: Int# -> Int# -> Word#
bMmBInt32X16 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt32X16 :: Int# -> Int# -> Int#
mMinInt32X16 c obs = case obs of { _ -> mMinInt32X16Go c 0# 0## }
mMinInt32X16Go :: Int# -> Int# -> Word# -> Int#
mMinInt32X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinInt32X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X16 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X16 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X16 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X16 c i)))) }))))
mMaxInt32X16 :: Int# -> Int# -> Int#
mMaxInt32X16 c obs = case obs of { _ -> mMaxInt32X16Go c 0# 0## }
mMaxInt32X16Go :: Int# -> Int# -> Word# -> Int#
mMaxInt32X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxInt32X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (bMmAInt32X16 c i))) ># int32ToInt# (intToInt32# (word2Int# (bMmBInt32X16 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (bMmAInt32X16 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (bMmBInt32X16 c i)))) }))))
bMmAInt64X8 :: Int# -> Int# -> Word#
bMmAInt64X8 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0x7FFFFFFFFFFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBInt64X8 :: Int# -> Int# -> Word#
bMmBInt64X8 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFFFFFFFFFF##; _ -> 0x8000000000000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinInt64X8 :: Int# -> Int# -> Int#
mMinInt64X8 c obs = case obs of { _ -> mMinInt64X8Go c 0# 0## }
mMinInt64X8Go :: Int# -> Int# -> Word# -> Int#
mMinInt64X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinInt64X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X8 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X8 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X8 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X8 c i)))) }))))
mMaxInt64X8 :: Int# -> Int# -> Int#
mMaxInt64X8 c obs = case obs of { _ -> mMaxInt64X8Go c 0# 0## }
mMaxInt64X8Go :: Int# -> Int# -> Word# -> Int#
mMaxInt64X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxInt64X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int64ToInt# (intToInt64# (word2Int# (bMmAInt64X8 c i))) ># int64ToInt# (intToInt64# (word2Int# (bMmBInt64X8 c i))) of { 1# -> (int64ToInt# (intToInt64# (word2Int# (bMmAInt64X8 c i)))); _ -> (int64ToInt# (intToInt64# (word2Int# (bMmBInt64X8 c i)))) }))))
bMmAWord8X64 :: Int# -> Int# -> Word#
bMmAWord8X64 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord8X64 :: Int# -> Int# -> Word#
bMmBWord8X64 c i = case c of
  0# -> plusWord# 0xFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord8X64 :: Int# -> Int# -> Int#
mMinWord8X64 c obs = case obs of { _ -> mMinWord8X64Go c 0# 0## }
mMinWord8X64Go :: Int# -> Int# -> Word# -> Int#
mMinWord8X64Go c i acc = case i ==# 64# of
  1# -> word2Int# acc
  _ -> mMinWord8X64Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X64 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X64 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmBWord8X64 c i))); _ -> (word8ToWord# (wordToWord8# (bMmAWord8X64 c i))) })))
mMaxWord8X64 :: Int# -> Int# -> Int#
mMaxWord8X64 c obs = case obs of { _ -> mMaxWord8X64Go c 0# 0## }
mMaxWord8X64Go :: Int# -> Int# -> Word# -> Int#
mMaxWord8X64Go c i acc = case i ==# 64# of
  1# -> word2Int# acc
  _ -> mMaxWord8X64Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word8ToWord# (wordToWord8# (bMmAWord8X64 c i))) (word8ToWord# (wordToWord8# (bMmBWord8X64 c i))) of { 1# -> (word8ToWord# (wordToWord8# (bMmAWord8X64 c i))); _ -> (word8ToWord# (wordToWord8# (bMmBWord8X64 c i))) })))
bMmAWord16X32 :: Int# -> Int# -> Word#
bMmAWord16X32 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord16X32 :: Int# -> Int# -> Word#
bMmBWord16X32 c i = case c of
  0# -> plusWord# 0xFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord16X32 :: Int# -> Int# -> Int#
mMinWord16X32 c obs = case obs of { _ -> mMinWord16X32Go c 0# 0## }
mMinWord16X32Go :: Int# -> Int# -> Word# -> Int#
mMinWord16X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMinWord16X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X32 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X32 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmBWord16X32 c i))); _ -> (word16ToWord# (wordToWord16# (bMmAWord16X32 c i))) })))
mMaxWord16X32 :: Int# -> Int# -> Int#
mMaxWord16X32 c obs = case obs of { _ -> mMaxWord16X32Go c 0# 0## }
mMaxWord16X32Go :: Int# -> Int# -> Word# -> Int#
mMaxWord16X32Go c i acc = case i ==# 32# of
  1# -> word2Int# acc
  _ -> mMaxWord16X32Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word16ToWord# (wordToWord16# (bMmAWord16X32 c i))) (word16ToWord# (wordToWord16# (bMmBWord16X32 c i))) of { 1# -> (word16ToWord# (wordToWord16# (bMmAWord16X32 c i))); _ -> (word16ToWord# (wordToWord16# (bMmBWord16X32 c i))) })))
bMmAWord32X16 :: Int# -> Int# -> Word#
bMmAWord32X16 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord32X16 :: Int# -> Int# -> Word#
bMmBWord32X16 c i = case c of
  0# -> plusWord# 0xFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord32X16 :: Int# -> Int# -> Int#
mMinWord32X16 c obs = case obs of { _ -> mMinWord32X16Go c 0# 0## }
mMinWord32X16Go :: Int# -> Int# -> Word# -> Int#
mMinWord32X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMinWord32X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X16 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X16 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmBWord32X16 c i))); _ -> (word32ToWord# (wordToWord32# (bMmAWord32X16 c i))) })))
mMaxWord32X16 :: Int# -> Int# -> Int#
mMaxWord32X16 c obs = case obs of { _ -> mMaxWord32X16Go c 0# 0## }
mMaxWord32X16Go :: Int# -> Int# -> Word# -> Int#
mMaxWord32X16Go c i acc = case i ==# 16# of
  1# -> word2Int# acc
  _ -> mMaxWord32X16Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word32ToWord# (wordToWord32# (bMmAWord32X16 c i))) (word32ToWord# (wordToWord32# (bMmBWord32X16 c i))) of { 1# -> (word32ToWord# (wordToWord32# (bMmAWord32X16 c i))); _ -> (word32ToWord# (wordToWord32# (bMmBWord32X16 c i))) })))
bMmAWord64X8 :: Int# -> Int# -> Word#
bMmAWord64X8 c i = case c of
  0# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0xFFFFFFFFFFFFFFFF## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##
bMmBWord64X8 :: Int# -> Int# -> Word#
bMmBWord64X8 c i = case c of
  0# -> plusWord# 0xFFFFFFFFFFFFFFFF## (timesWord# (int2Word# i) (int2Word# (negateInt# 7#)))
  1# -> case andI# i 1# of { 0# -> 0xFFFFFFFFFFFFFFFF##; _ -> 0## }
  2# -> plusWord# 1## (timesWord# (int2Word# i) 5##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##
mMinWord64X8 :: Int# -> Int# -> Int#
mMinWord64X8 c obs = case obs of { _ -> mMinWord64X8Go c 0# 0## }
mMinWord64X8Go :: Int# -> Int# -> Word# -> Int#
mMinWord64X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMinWord64X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X8 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X8 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmBWord64X8 c i))); _ -> (word64ToWord# (wordToWord64# (bMmAWord64X8 c i))) })))
mMaxWord64X8 :: Int# -> Int# -> Int#
mMaxWord64X8 c obs = case obs of { _ -> mMaxWord64X8Go c 0# 0## }
mMaxWord64X8Go :: Int# -> Int# -> Word# -> Int#
mMaxWord64X8Go c i acc = case i ==# 8# of
  1# -> word2Int# acc
  _ -> mMaxWord64X8Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case gtWord# (word64ToWord# (wordToWord64# (bMmAWord64X8 c i))) (word64ToWord# (wordToWord64# (bMmBWord64X8 c i))) of { 1# -> (word64ToWord# (wordToWord64# (bMmAWord64X8 c i))); _ -> (word64ToWord# (wordToWord64# (bMmBWord64X8 c i))) })))
bMmAFloatX16 :: Int# -> Int# -> Word#
bMmAFloatX16 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x80000000##; 2# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FC00000## (int2Word# i); _ -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x10##) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
bMmBFloatX16 :: Int# -> Int# -> Word#
bMmBFloatX16 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x80000000##; 1# -> 0x7F800000##; 2# -> 0xFF800000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x10##); _ -> plusWord# 0xFFC00000## (int2Word# i) }
  4# -> plusWord# 0x40000000## (timesWord# (int2Word# i) 0x321##)
  _ -> 0##
mMinFloatX16 :: Int# -> Int# -> Int#
mMinFloatX16 c obs = mMinFloatX16Go c obs 0# 0## 0#
mMinFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) of { 1# -> mMinFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> mMinFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMinFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) 0.0# of { 1# -> (case and# (or# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i)))))) 0x80000000## of { 0## -> 0##; _ -> 0x80000000## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))) }) }))) nn } }
mMaxFloatX16 :: Int# -> Int# -> Int#
mMaxFloatX16 c obs = mMaxFloatX16Go c obs 0# 0## 0#
mMaxFloatX16Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxFloatX16Go c obs i acc nn = case i ==# 16# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) of { 1# -> mMaxFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> case neFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> mMaxFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> mMaxFloatX16Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) 0.0# of { 1# -> case eqFloat# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) 0.0# of { 1# -> (case eqWord# (and# (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))) (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i)))))) 0x80000000## of { 1# -> 0x80000000##; _ -> 0## }); _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))))) }) }; _ -> (case geFloat# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))) (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))) of { 1# -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c i))))); _ -> (word32ToWord# (castFloatToWord32# (castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c i))))) }) }))) nn } }
bMmADoubleX8 :: Int# -> Int# -> Word#
bMmADoubleX8 c i = case c of
  0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x8000000000000000## }
  2# -> case andI# i 3# of { 0# -> 0##; 1# -> 0x8000000000000000##; 2# -> 0x7FF0000000000000##; _ -> 0xFFF0000000000000## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x7FF8000000000000## (int2Word# i); _ -> plusWord# 0xBFF0000000000000## (timesWord# (int2Word# i) 0x10000##) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
bMmBDoubleX8 :: Int# -> Int# -> Word#
bMmBDoubleX8 c i = case c of
  0# -> plusWord# 0xC008000000000000## (timesWord# (int2Word# i) 0x100000000##)
  1# -> case andI# i 1# of { 0# -> 0x8000000000000000##; _ -> 0## }
  2# -> case andI# i 3# of { 0# -> 0x8000000000000000##; 1# -> 0x7FF0000000000000##; 2# -> 0xFFF0000000000000##; _ -> 0## }
  3# -> case andI# i 1# of { 0# -> plusWord# 0x3FF0000000000000## (timesWord# (int2Word# i) 0x10000##); _ -> plusWord# 0xFFF8000000000000## (int2Word# i) }
  4# -> plusWord# 0x4000000000000000## (timesWord# (int2Word# i) 0x10000##)
  _ -> 0##
mMinDoubleX8 :: Int# -> Int# -> Int#
mMinDoubleX8 c obs = mMinDoubleX8Go c obs 0# 0## 0#
mMinDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMinDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i)))) of { 1# -> mMinDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> mMinDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMinDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))) ==## 0.0##) of { 1# -> (case and# (or# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))))) 0x8000000000000000## of { 0## -> 0##; _ -> 0x8000000000000000## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))) }) }))) nn } }
mMaxDoubleX8 :: Int# -> Int# -> Int#
mMaxDoubleX8 c obs = mMaxDoubleX8Go c obs 0# 0## 0#
mMaxDoubleX8Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
mMaxDoubleX8Go c obs i acc nn = case i ==# 8# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i)))) of { 1# -> mMaxDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))) /=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> mMaxDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FF8000000000000##)) (nn +# 1#); _ -> mMaxDoubleX8Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) ==## 0.0##) of { 1# -> case ((castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))) ==## 0.0##) of { 1# -> (case eqWord# (and# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))) (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))))) 0x8000000000000000## of { 1# -> 0x8000000000000000##; _ -> 0## }); _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))))) }) }; _ -> (case ((castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))) >=## (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i)))) of { 1# -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c i))))); _ -> (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c i))))) }) }))) nn } }

modelEntry :: Int# -> Int#
modelEntry n = case n of
  0# -> mFmaddFloatX4 0# 0#
  1# -> mFmaddFloatX4 0# 1#
  2# -> mFmaddFloatX4 1# 0#
  3# -> mFmaddFloatX4 1# 1#
  4# -> mFmaddFloatX4 2# 0#
  5# -> mFmaddFloatX4 2# 1#
  6# -> mFmaddFloatX4 3# 0#
  7# -> mFmaddFloatX4 3# 1#
  8# -> mFmaddFloatX4 4# 0#
  9# -> mFmaddFloatX4 4# 1#
  10# -> mFmaddFloatX4 5# 0#
  11# -> mFmaddFloatX4 5# 1#
  12# -> mFmsubFloatX4 0# 0#
  13# -> mFmsubFloatX4 0# 1#
  14# -> mFmsubFloatX4 1# 0#
  15# -> mFmsubFloatX4 1# 1#
  16# -> mFmsubFloatX4 2# 0#
  17# -> mFmsubFloatX4 2# 1#
  18# -> mFmsubFloatX4 3# 0#
  19# -> mFmsubFloatX4 3# 1#
  20# -> mFmsubFloatX4 4# 0#
  21# -> mFmsubFloatX4 4# 1#
  22# -> mFmsubFloatX4 5# 0#
  23# -> mFmsubFloatX4 5# 1#
  24# -> mFnmaddFloatX4 0# 0#
  25# -> mFnmaddFloatX4 0# 1#
  26# -> mFnmaddFloatX4 1# 0#
  27# -> mFnmaddFloatX4 1# 1#
  28# -> mFnmaddFloatX4 2# 0#
  29# -> mFnmaddFloatX4 2# 1#
  30# -> mFnmaddFloatX4 3# 0#
  31# -> mFnmaddFloatX4 3# 1#
  32# -> mFnmaddFloatX4 4# 0#
  33# -> mFnmaddFloatX4 4# 1#
  34# -> mFnmaddFloatX4 5# 0#
  35# -> mFnmaddFloatX4 5# 1#
  36# -> mFnmsubFloatX4 0# 0#
  37# -> mFnmsubFloatX4 0# 1#
  38# -> mFnmsubFloatX4 1# 0#
  39# -> mFnmsubFloatX4 1# 1#
  40# -> mFnmsubFloatX4 2# 0#
  41# -> mFnmsubFloatX4 2# 1#
  42# -> mFnmsubFloatX4 3# 0#
  43# -> mFnmsubFloatX4 3# 1#
  44# -> mFnmsubFloatX4 4# 0#
  45# -> mFnmsubFloatX4 4# 1#
  46# -> mFnmsubFloatX4 5# 0#
  47# -> mFnmsubFloatX4 5# 1#
  48# -> mFmaddFloatX8 0# 0#
  49# -> mFmaddFloatX8 0# 1#
  50# -> mFmaddFloatX8 1# 0#
  51# -> mFmaddFloatX8 1# 1#
  52# -> mFmaddFloatX8 2# 0#
  53# -> mFmaddFloatX8 2# 1#
  54# -> mFmaddFloatX8 3# 0#
  55# -> mFmaddFloatX8 3# 1#
  56# -> mFmaddFloatX8 4# 0#
  57# -> mFmaddFloatX8 4# 1#
  58# -> mFmaddFloatX8 5# 0#
  59# -> mFmaddFloatX8 5# 1#
  60# -> mFmsubFloatX8 0# 0#
  61# -> mFmsubFloatX8 0# 1#
  62# -> mFmsubFloatX8 1# 0#
  63# -> mFmsubFloatX8 1# 1#
  64# -> mFmsubFloatX8 2# 0#
  65# -> mFmsubFloatX8 2# 1#
  66# -> mFmsubFloatX8 3# 0#
  67# -> mFmsubFloatX8 3# 1#
  68# -> mFmsubFloatX8 4# 0#
  69# -> mFmsubFloatX8 4# 1#
  70# -> mFmsubFloatX8 5# 0#
  71# -> mFmsubFloatX8 5# 1#
  72# -> mFnmaddFloatX8 0# 0#
  73# -> mFnmaddFloatX8 0# 1#
  74# -> mFnmaddFloatX8 1# 0#
  75# -> mFnmaddFloatX8 1# 1#
  76# -> mFnmaddFloatX8 2# 0#
  77# -> mFnmaddFloatX8 2# 1#
  78# -> mFnmaddFloatX8 3# 0#
  79# -> mFnmaddFloatX8 3# 1#
  80# -> mFnmaddFloatX8 4# 0#
  81# -> mFnmaddFloatX8 4# 1#
  82# -> mFnmaddFloatX8 5# 0#
  83# -> mFnmaddFloatX8 5# 1#
  84# -> mFnmsubFloatX8 0# 0#
  85# -> mFnmsubFloatX8 0# 1#
  86# -> mFnmsubFloatX8 1# 0#
  87# -> mFnmsubFloatX8 1# 1#
  88# -> mFnmsubFloatX8 2# 0#
  89# -> mFnmsubFloatX8 2# 1#
  90# -> mFnmsubFloatX8 3# 0#
  91# -> mFnmsubFloatX8 3# 1#
  92# -> mFnmsubFloatX8 4# 0#
  93# -> mFnmsubFloatX8 4# 1#
  94# -> mFnmsubFloatX8 5# 0#
  95# -> mFnmsubFloatX8 5# 1#
  96# -> mFmaddFloatX16 0# 0#
  97# -> mFmaddFloatX16 0# 1#
  98# -> mFmaddFloatX16 1# 0#
  99# -> mFmaddFloatX16 1# 1#
  100# -> mFmaddFloatX16 2# 0#
  101# -> mFmaddFloatX16 2# 1#
  102# -> mFmaddFloatX16 3# 0#
  103# -> mFmaddFloatX16 3# 1#
  104# -> mFmaddFloatX16 4# 0#
  105# -> mFmaddFloatX16 4# 1#
  106# -> mFmaddFloatX16 5# 0#
  107# -> mFmaddFloatX16 5# 1#
  108# -> mFmsubFloatX16 0# 0#
  109# -> mFmsubFloatX16 0# 1#
  110# -> mFmsubFloatX16 1# 0#
  111# -> mFmsubFloatX16 1# 1#
  112# -> mFmsubFloatX16 2# 0#
  113# -> mFmsubFloatX16 2# 1#
  114# -> mFmsubFloatX16 3# 0#
  115# -> mFmsubFloatX16 3# 1#
  116# -> mFmsubFloatX16 4# 0#
  117# -> mFmsubFloatX16 4# 1#
  118# -> mFmsubFloatX16 5# 0#
  119# -> mFmsubFloatX16 5# 1#
  120# -> mFnmaddFloatX16 0# 0#
  121# -> mFnmaddFloatX16 0# 1#
  122# -> mFnmaddFloatX16 1# 0#
  123# -> mFnmaddFloatX16 1# 1#
  124# -> mFnmaddFloatX16 2# 0#
  125# -> mFnmaddFloatX16 2# 1#
  126# -> mFnmaddFloatX16 3# 0#
  127# -> mFnmaddFloatX16 3# 1#
  128# -> mFnmaddFloatX16 4# 0#
  129# -> mFnmaddFloatX16 4# 1#
  130# -> mFnmaddFloatX16 5# 0#
  131# -> mFnmaddFloatX16 5# 1#
  132# -> mFnmsubFloatX16 0# 0#
  133# -> mFnmsubFloatX16 0# 1#
  134# -> mFnmsubFloatX16 1# 0#
  135# -> mFnmsubFloatX16 1# 1#
  136# -> mFnmsubFloatX16 2# 0#
  137# -> mFnmsubFloatX16 2# 1#
  138# -> mFnmsubFloatX16 3# 0#
  139# -> mFnmsubFloatX16 3# 1#
  140# -> mFnmsubFloatX16 4# 0#
  141# -> mFnmsubFloatX16 4# 1#
  142# -> mFnmsubFloatX16 5# 0#
  143# -> mFnmsubFloatX16 5# 1#
  144# -> mFmaddDoubleX2 0# 0#
  145# -> mFmaddDoubleX2 0# 1#
  146# -> mFmaddDoubleX2 1# 0#
  147# -> mFmaddDoubleX2 1# 1#
  148# -> mFmaddDoubleX2 2# 0#
  149# -> mFmaddDoubleX2 2# 1#
  150# -> mFmaddDoubleX2 3# 0#
  151# -> mFmaddDoubleX2 3# 1#
  152# -> mFmaddDoubleX2 4# 0#
  153# -> mFmaddDoubleX2 4# 1#
  154# -> mFmaddDoubleX2 5# 0#
  155# -> mFmaddDoubleX2 5# 1#
  156# -> mFmsubDoubleX2 0# 0#
  157# -> mFmsubDoubleX2 0# 1#
  158# -> mFmsubDoubleX2 1# 0#
  159# -> mFmsubDoubleX2 1# 1#
  160# -> mFmsubDoubleX2 2# 0#
  161# -> mFmsubDoubleX2 2# 1#
  162# -> mFmsubDoubleX2 3# 0#
  163# -> mFmsubDoubleX2 3# 1#
  164# -> mFmsubDoubleX2 4# 0#
  165# -> mFmsubDoubleX2 4# 1#
  166# -> mFmsubDoubleX2 5# 0#
  167# -> mFmsubDoubleX2 5# 1#
  168# -> mFnmaddDoubleX2 0# 0#
  169# -> mFnmaddDoubleX2 0# 1#
  170# -> mFnmaddDoubleX2 1# 0#
  171# -> mFnmaddDoubleX2 1# 1#
  172# -> mFnmaddDoubleX2 2# 0#
  173# -> mFnmaddDoubleX2 2# 1#
  174# -> mFnmaddDoubleX2 3# 0#
  175# -> mFnmaddDoubleX2 3# 1#
  176# -> mFnmaddDoubleX2 4# 0#
  177# -> mFnmaddDoubleX2 4# 1#
  178# -> mFnmaddDoubleX2 5# 0#
  179# -> mFnmaddDoubleX2 5# 1#
  180# -> mFnmsubDoubleX2 0# 0#
  181# -> mFnmsubDoubleX2 0# 1#
  182# -> mFnmsubDoubleX2 1# 0#
  183# -> mFnmsubDoubleX2 1# 1#
  184# -> mFnmsubDoubleX2 2# 0#
  185# -> mFnmsubDoubleX2 2# 1#
  186# -> mFnmsubDoubleX2 3# 0#
  187# -> mFnmsubDoubleX2 3# 1#
  188# -> mFnmsubDoubleX2 4# 0#
  189# -> mFnmsubDoubleX2 4# 1#
  190# -> mFnmsubDoubleX2 5# 0#
  191# -> mFnmsubDoubleX2 5# 1#
  192# -> mFmaddDoubleX4 0# 0#
  193# -> mFmaddDoubleX4 0# 1#
  194# -> mFmaddDoubleX4 1# 0#
  195# -> mFmaddDoubleX4 1# 1#
  196# -> mFmaddDoubleX4 2# 0#
  197# -> mFmaddDoubleX4 2# 1#
  198# -> mFmaddDoubleX4 3# 0#
  199# -> mFmaddDoubleX4 3# 1#
  200# -> mFmaddDoubleX4 4# 0#
  201# -> mFmaddDoubleX4 4# 1#
  202# -> mFmaddDoubleX4 5# 0#
  203# -> mFmaddDoubleX4 5# 1#
  204# -> mFmsubDoubleX4 0# 0#
  205# -> mFmsubDoubleX4 0# 1#
  206# -> mFmsubDoubleX4 1# 0#
  207# -> mFmsubDoubleX4 1# 1#
  208# -> mFmsubDoubleX4 2# 0#
  209# -> mFmsubDoubleX4 2# 1#
  210# -> mFmsubDoubleX4 3# 0#
  211# -> mFmsubDoubleX4 3# 1#
  212# -> mFmsubDoubleX4 4# 0#
  213# -> mFmsubDoubleX4 4# 1#
  214# -> mFmsubDoubleX4 5# 0#
  215# -> mFmsubDoubleX4 5# 1#
  216# -> mFnmaddDoubleX4 0# 0#
  217# -> mFnmaddDoubleX4 0# 1#
  218# -> mFnmaddDoubleX4 1# 0#
  219# -> mFnmaddDoubleX4 1# 1#
  220# -> mFnmaddDoubleX4 2# 0#
  221# -> mFnmaddDoubleX4 2# 1#
  222# -> mFnmaddDoubleX4 3# 0#
  223# -> mFnmaddDoubleX4 3# 1#
  224# -> mFnmaddDoubleX4 4# 0#
  225# -> mFnmaddDoubleX4 4# 1#
  226# -> mFnmaddDoubleX4 5# 0#
  227# -> mFnmaddDoubleX4 5# 1#
  228# -> mFnmsubDoubleX4 0# 0#
  229# -> mFnmsubDoubleX4 0# 1#
  230# -> mFnmsubDoubleX4 1# 0#
  231# -> mFnmsubDoubleX4 1# 1#
  232# -> mFnmsubDoubleX4 2# 0#
  233# -> mFnmsubDoubleX4 2# 1#
  234# -> mFnmsubDoubleX4 3# 0#
  235# -> mFnmsubDoubleX4 3# 1#
  236# -> mFnmsubDoubleX4 4# 0#
  237# -> mFnmsubDoubleX4 4# 1#
  238# -> mFnmsubDoubleX4 5# 0#
  239# -> mFnmsubDoubleX4 5# 1#
  240# -> mFmaddDoubleX8 0# 0#
  241# -> mFmaddDoubleX8 0# 1#
  242# -> mFmaddDoubleX8 1# 0#
  243# -> mFmaddDoubleX8 1# 1#
  244# -> mFmaddDoubleX8 2# 0#
  245# -> mFmaddDoubleX8 2# 1#
  246# -> mFmaddDoubleX8 3# 0#
  247# -> mFmaddDoubleX8 3# 1#
  248# -> mFmaddDoubleX8 4# 0#
  249# -> mFmaddDoubleX8 4# 1#
  250# -> mFmaddDoubleX8 5# 0#
  251# -> mFmaddDoubleX8 5# 1#
  252# -> mFmsubDoubleX8 0# 0#
  253# -> mFmsubDoubleX8 0# 1#
  254# -> mFmsubDoubleX8 1# 0#
  255# -> mFmsubDoubleX8 1# 1#
  256# -> mFmsubDoubleX8 2# 0#
  257# -> mFmsubDoubleX8 2# 1#
  258# -> mFmsubDoubleX8 3# 0#
  259# -> mFmsubDoubleX8 3# 1#
  260# -> mFmsubDoubleX8 4# 0#
  261# -> mFmsubDoubleX8 4# 1#
  262# -> mFmsubDoubleX8 5# 0#
  263# -> mFmsubDoubleX8 5# 1#
  264# -> mFnmaddDoubleX8 0# 0#
  265# -> mFnmaddDoubleX8 0# 1#
  266# -> mFnmaddDoubleX8 1# 0#
  267# -> mFnmaddDoubleX8 1# 1#
  268# -> mFnmaddDoubleX8 2# 0#
  269# -> mFnmaddDoubleX8 2# 1#
  270# -> mFnmaddDoubleX8 3# 0#
  271# -> mFnmaddDoubleX8 3# 1#
  272# -> mFnmaddDoubleX8 4# 0#
  273# -> mFnmaddDoubleX8 4# 1#
  274# -> mFnmaddDoubleX8 5# 0#
  275# -> mFnmaddDoubleX8 5# 1#
  276# -> mFnmsubDoubleX8 0# 0#
  277# -> mFnmsubDoubleX8 0# 1#
  278# -> mFnmsubDoubleX8 1# 0#
  279# -> mFnmsubDoubleX8 1# 1#
  280# -> mFnmsubDoubleX8 2# 0#
  281# -> mFnmsubDoubleX8 2# 1#
  282# -> mFnmsubDoubleX8 3# 0#
  283# -> mFnmsubDoubleX8 3# 1#
  284# -> mFnmsubDoubleX8 4# 0#
  285# -> mFnmsubDoubleX8 4# 1#
  286# -> mFnmsubDoubleX8 5# 0#
  287# -> mFnmsubDoubleX8 5# 1#
  288# -> mMinInt8X16 0# 0#
  289# -> mMinInt8X16 1# 0#
  290# -> mMinInt8X16 2# 0#
  291# -> mMinInt8X16 3# 0#
  292# -> mMaxInt8X16 0# 0#
  293# -> mMaxInt8X16 1# 0#
  294# -> mMaxInt8X16 2# 0#
  295# -> mMaxInt8X16 3# 0#
  296# -> mMinInt16X8 0# 0#
  297# -> mMinInt16X8 1# 0#
  298# -> mMinInt16X8 2# 0#
  299# -> mMinInt16X8 3# 0#
  300# -> mMaxInt16X8 0# 0#
  301# -> mMaxInt16X8 1# 0#
  302# -> mMaxInt16X8 2# 0#
  303# -> mMaxInt16X8 3# 0#
  304# -> mMinInt32X4 0# 0#
  305# -> mMinInt32X4 1# 0#
  306# -> mMinInt32X4 2# 0#
  307# -> mMinInt32X4 3# 0#
  308# -> mMaxInt32X4 0# 0#
  309# -> mMaxInt32X4 1# 0#
  310# -> mMaxInt32X4 2# 0#
  311# -> mMaxInt32X4 3# 0#
  312# -> mMinInt64X2 0# 0#
  313# -> mMinInt64X2 1# 0#
  314# -> mMinInt64X2 2# 0#
  315# -> mMinInt64X2 3# 0#
  316# -> mMaxInt64X2 0# 0#
  317# -> mMaxInt64X2 1# 0#
  318# -> mMaxInt64X2 2# 0#
  319# -> mMaxInt64X2 3# 0#
  320# -> mMinWord8X16 0# 0#
  321# -> mMinWord8X16 1# 0#
  322# -> mMinWord8X16 2# 0#
  323# -> mMinWord8X16 3# 0#
  324# -> mMaxWord8X16 0# 0#
  325# -> mMaxWord8X16 1# 0#
  326# -> mMaxWord8X16 2# 0#
  327# -> mMaxWord8X16 3# 0#
  328# -> mMinWord16X8 0# 0#
  329# -> mMinWord16X8 1# 0#
  330# -> mMinWord16X8 2# 0#
  331# -> mMinWord16X8 3# 0#
  332# -> mMaxWord16X8 0# 0#
  333# -> mMaxWord16X8 1# 0#
  334# -> mMaxWord16X8 2# 0#
  335# -> mMaxWord16X8 3# 0#
  336# -> mMinWord32X4 0# 0#
  337# -> mMinWord32X4 1# 0#
  338# -> mMinWord32X4 2# 0#
  339# -> mMinWord32X4 3# 0#
  340# -> mMaxWord32X4 0# 0#
  341# -> mMaxWord32X4 1# 0#
  342# -> mMaxWord32X4 2# 0#
  343# -> mMaxWord32X4 3# 0#
  344# -> mMinWord64X2 0# 0#
  345# -> mMinWord64X2 1# 0#
  346# -> mMinWord64X2 2# 0#
  347# -> mMinWord64X2 3# 0#
  348# -> mMaxWord64X2 0# 0#
  349# -> mMaxWord64X2 1# 0#
  350# -> mMaxWord64X2 2# 0#
  351# -> mMaxWord64X2 3# 0#
  352# -> mMinFloatX4 0# 0#
  353# -> mMinFloatX4 0# 1#
  354# -> mMinFloatX4 1# 0#
  355# -> mMinFloatX4 1# 1#
  356# -> mMinFloatX4 2# 0#
  357# -> mMinFloatX4 2# 1#
  358# -> mMinFloatX4 3# 0#
  359# -> mMinFloatX4 3# 1#
  360# -> mMinFloatX4 4# 0#
  361# -> mMinFloatX4 4# 1#
  362# -> mMaxFloatX4 0# 0#
  363# -> mMaxFloatX4 0# 1#
  364# -> mMaxFloatX4 1# 0#
  365# -> mMaxFloatX4 1# 1#
  366# -> mMaxFloatX4 2# 0#
  367# -> mMaxFloatX4 2# 1#
  368# -> mMaxFloatX4 3# 0#
  369# -> mMaxFloatX4 3# 1#
  370# -> mMaxFloatX4 4# 0#
  371# -> mMaxFloatX4 4# 1#
  372# -> mMinDoubleX2 0# 0#
  373# -> mMinDoubleX2 0# 1#
  374# -> mMinDoubleX2 1# 0#
  375# -> mMinDoubleX2 1# 1#
  376# -> mMinDoubleX2 2# 0#
  377# -> mMinDoubleX2 2# 1#
  378# -> mMinDoubleX2 3# 0#
  379# -> mMinDoubleX2 3# 1#
  380# -> mMinDoubleX2 4# 0#
  381# -> mMinDoubleX2 4# 1#
  382# -> mMaxDoubleX2 0# 0#
  383# -> mMaxDoubleX2 0# 1#
  384# -> mMaxDoubleX2 1# 0#
  385# -> mMaxDoubleX2 1# 1#
  386# -> mMaxDoubleX2 2# 0#
  387# -> mMaxDoubleX2 2# 1#
  388# -> mMaxDoubleX2 3# 0#
  389# -> mMaxDoubleX2 3# 1#
  390# -> mMaxDoubleX2 4# 0#
  391# -> mMaxDoubleX2 4# 1#
  392# -> mMinInt8X32 0# 0#
  393# -> mMinInt8X32 1# 0#
  394# -> mMinInt8X32 2# 0#
  395# -> mMinInt8X32 3# 0#
  396# -> mMaxInt8X32 0# 0#
  397# -> mMaxInt8X32 1# 0#
  398# -> mMaxInt8X32 2# 0#
  399# -> mMaxInt8X32 3# 0#
  400# -> mMinInt16X16 0# 0#
  401# -> mMinInt16X16 1# 0#
  402# -> mMinInt16X16 2# 0#
  403# -> mMinInt16X16 3# 0#
  404# -> mMaxInt16X16 0# 0#
  405# -> mMaxInt16X16 1# 0#
  406# -> mMaxInt16X16 2# 0#
  407# -> mMaxInt16X16 3# 0#
  408# -> mMinInt32X8 0# 0#
  409# -> mMinInt32X8 1# 0#
  410# -> mMinInt32X8 2# 0#
  411# -> mMinInt32X8 3# 0#
  412# -> mMaxInt32X8 0# 0#
  413# -> mMaxInt32X8 1# 0#
  414# -> mMaxInt32X8 2# 0#
  415# -> mMaxInt32X8 3# 0#
  416# -> mMinInt64X4 0# 0#
  417# -> mMinInt64X4 1# 0#
  418# -> mMinInt64X4 2# 0#
  419# -> mMinInt64X4 3# 0#
  420# -> mMaxInt64X4 0# 0#
  421# -> mMaxInt64X4 1# 0#
  422# -> mMaxInt64X4 2# 0#
  423# -> mMaxInt64X4 3# 0#
  424# -> mMinWord8X32 0# 0#
  425# -> mMinWord8X32 1# 0#
  426# -> mMinWord8X32 2# 0#
  427# -> mMinWord8X32 3# 0#
  428# -> mMaxWord8X32 0# 0#
  429# -> mMaxWord8X32 1# 0#
  430# -> mMaxWord8X32 2# 0#
  431# -> mMaxWord8X32 3# 0#
  432# -> mMinWord16X16 0# 0#
  433# -> mMinWord16X16 1# 0#
  434# -> mMinWord16X16 2# 0#
  435# -> mMinWord16X16 3# 0#
  436# -> mMaxWord16X16 0# 0#
  437# -> mMaxWord16X16 1# 0#
  438# -> mMaxWord16X16 2# 0#
  439# -> mMaxWord16X16 3# 0#
  440# -> mMinWord32X8 0# 0#
  441# -> mMinWord32X8 1# 0#
  442# -> mMinWord32X8 2# 0#
  443# -> mMinWord32X8 3# 0#
  444# -> mMaxWord32X8 0# 0#
  445# -> mMaxWord32X8 1# 0#
  446# -> mMaxWord32X8 2# 0#
  447# -> mMaxWord32X8 3# 0#
  448# -> mMinWord64X4 0# 0#
  449# -> mMinWord64X4 1# 0#
  450# -> mMinWord64X4 2# 0#
  451# -> mMinWord64X4 3# 0#
  452# -> mMaxWord64X4 0# 0#
  453# -> mMaxWord64X4 1# 0#
  454# -> mMaxWord64X4 2# 0#
  455# -> mMaxWord64X4 3# 0#
  456# -> mMinFloatX8 0# 0#
  457# -> mMinFloatX8 0# 1#
  458# -> mMinFloatX8 1# 0#
  459# -> mMinFloatX8 1# 1#
  460# -> mMinFloatX8 2# 0#
  461# -> mMinFloatX8 2# 1#
  462# -> mMinFloatX8 3# 0#
  463# -> mMinFloatX8 3# 1#
  464# -> mMinFloatX8 4# 0#
  465# -> mMinFloatX8 4# 1#
  466# -> mMaxFloatX8 0# 0#
  467# -> mMaxFloatX8 0# 1#
  468# -> mMaxFloatX8 1# 0#
  469# -> mMaxFloatX8 1# 1#
  470# -> mMaxFloatX8 2# 0#
  471# -> mMaxFloatX8 2# 1#
  472# -> mMaxFloatX8 3# 0#
  473# -> mMaxFloatX8 3# 1#
  474# -> mMaxFloatX8 4# 0#
  475# -> mMaxFloatX8 4# 1#
  476# -> mMinDoubleX4 0# 0#
  477# -> mMinDoubleX4 0# 1#
  478# -> mMinDoubleX4 1# 0#
  479# -> mMinDoubleX4 1# 1#
  480# -> mMinDoubleX4 2# 0#
  481# -> mMinDoubleX4 2# 1#
  482# -> mMinDoubleX4 3# 0#
  483# -> mMinDoubleX4 3# 1#
  484# -> mMinDoubleX4 4# 0#
  485# -> mMinDoubleX4 4# 1#
  486# -> mMaxDoubleX4 0# 0#
  487# -> mMaxDoubleX4 0# 1#
  488# -> mMaxDoubleX4 1# 0#
  489# -> mMaxDoubleX4 1# 1#
  490# -> mMaxDoubleX4 2# 0#
  491# -> mMaxDoubleX4 2# 1#
  492# -> mMaxDoubleX4 3# 0#
  493# -> mMaxDoubleX4 3# 1#
  494# -> mMaxDoubleX4 4# 0#
  495# -> mMaxDoubleX4 4# 1#
  496# -> mMinInt8X64 0# 0#
  497# -> mMinInt8X64 1# 0#
  498# -> mMinInt8X64 2# 0#
  499# -> mMinInt8X64 3# 0#
  500# -> mMaxInt8X64 0# 0#
  501# -> mMaxInt8X64 1# 0#
  502# -> mMaxInt8X64 2# 0#
  503# -> mMaxInt8X64 3# 0#
  504# -> mMinInt16X32 0# 0#
  505# -> mMinInt16X32 1# 0#
  506# -> mMinInt16X32 2# 0#
  507# -> mMinInt16X32 3# 0#
  508# -> mMaxInt16X32 0# 0#
  509# -> mMaxInt16X32 1# 0#
  510# -> mMaxInt16X32 2# 0#
  511# -> mMaxInt16X32 3# 0#
  512# -> mMinInt32X16 0# 0#
  513# -> mMinInt32X16 1# 0#
  514# -> mMinInt32X16 2# 0#
  515# -> mMinInt32X16 3# 0#
  516# -> mMaxInt32X16 0# 0#
  517# -> mMaxInt32X16 1# 0#
  518# -> mMaxInt32X16 2# 0#
  519# -> mMaxInt32X16 3# 0#
  520# -> mMinInt64X8 0# 0#
  521# -> mMinInt64X8 1# 0#
  522# -> mMinInt64X8 2# 0#
  523# -> mMinInt64X8 3# 0#
  524# -> mMaxInt64X8 0# 0#
  525# -> mMaxInt64X8 1# 0#
  526# -> mMaxInt64X8 2# 0#
  527# -> mMaxInt64X8 3# 0#
  528# -> mMinWord8X64 0# 0#
  529# -> mMinWord8X64 1# 0#
  530# -> mMinWord8X64 2# 0#
  531# -> mMinWord8X64 3# 0#
  532# -> mMaxWord8X64 0# 0#
  533# -> mMaxWord8X64 1# 0#
  534# -> mMaxWord8X64 2# 0#
  535# -> mMaxWord8X64 3# 0#
  536# -> mMinWord16X32 0# 0#
  537# -> mMinWord16X32 1# 0#
  538# -> mMinWord16X32 2# 0#
  539# -> mMinWord16X32 3# 0#
  540# -> mMaxWord16X32 0# 0#
  541# -> mMaxWord16X32 1# 0#
  542# -> mMaxWord16X32 2# 0#
  543# -> mMaxWord16X32 3# 0#
  544# -> mMinWord32X16 0# 0#
  545# -> mMinWord32X16 1# 0#
  546# -> mMinWord32X16 2# 0#
  547# -> mMinWord32X16 3# 0#
  548# -> mMaxWord32X16 0# 0#
  549# -> mMaxWord32X16 1# 0#
  550# -> mMaxWord32X16 2# 0#
  551# -> mMaxWord32X16 3# 0#
  552# -> mMinWord64X8 0# 0#
  553# -> mMinWord64X8 1# 0#
  554# -> mMinWord64X8 2# 0#
  555# -> mMinWord64X8 3# 0#
  556# -> mMaxWord64X8 0# 0#
  557# -> mMaxWord64X8 1# 0#
  558# -> mMaxWord64X8 2# 0#
  559# -> mMaxWord64X8 3# 0#
  560# -> mMinFloatX16 0# 0#
  561# -> mMinFloatX16 0# 1#
  562# -> mMinFloatX16 1# 0#
  563# -> mMinFloatX16 1# 1#
  564# -> mMinFloatX16 2# 0#
  565# -> mMinFloatX16 2# 1#
  566# -> mMinFloatX16 3# 0#
  567# -> mMinFloatX16 3# 1#
  568# -> mMinFloatX16 4# 0#
  569# -> mMinFloatX16 4# 1#
  570# -> mMaxFloatX16 0# 0#
  571# -> mMaxFloatX16 0# 1#
  572# -> mMaxFloatX16 1# 0#
  573# -> mMaxFloatX16 1# 1#
  574# -> mMaxFloatX16 2# 0#
  575# -> mMaxFloatX16 2# 1#
  576# -> mMaxFloatX16 3# 0#
  577# -> mMaxFloatX16 3# 1#
  578# -> mMaxFloatX16 4# 0#
  579# -> mMaxFloatX16 4# 1#
  580# -> mMinDoubleX8 0# 0#
  581# -> mMinDoubleX8 0# 1#
  582# -> mMinDoubleX8 1# 0#
  583# -> mMinDoubleX8 1# 1#
  584# -> mMinDoubleX8 2# 0#
  585# -> mMinDoubleX8 2# 1#
  586# -> mMinDoubleX8 3# 0#
  587# -> mMinDoubleX8 3# 1#
  588# -> mMinDoubleX8 4# 0#
  589# -> mMinDoubleX8 4# 1#
  590# -> mMaxDoubleX8 0# 0#
  591# -> mMaxDoubleX8 0# 1#
  592# -> mMaxDoubleX8 1# 0#
  593# -> mMaxDoubleX8 1# 1#
  594# -> mMaxDoubleX8 2# 0#
  595# -> mMaxDoubleX8 2# 1#
  596# -> mMaxDoubleX8 3# 0#
  597# -> mMaxDoubleX8 3# 1#
  598# -> mMaxDoubleX8 4# 0#
  599# -> mMaxDoubleX8 4# 1#
  _ -> -1#
