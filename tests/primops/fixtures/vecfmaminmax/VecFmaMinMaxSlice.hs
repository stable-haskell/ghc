-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD FMA + min/max fixture (sources only, coordinator runs the
-- GHC/native legs). 84 NOINLINE workers cover every concrete name: 24 FMA
-- (fmadd/fmsub/fnmadd/fnmsub over FloatX4/X8/X16, DoubleX2/X4/X8) and 60
-- min/max (min/max over all 30 vector shapes). Each worker takes a runtime
-- case selector and an observation selector; lane inputs are computed from
-- those selectors (never top-level unlifted constants) so every primop
-- application survives to JSTG at -O0 and -O1.
--
-- Observation policy (frozen before capture): obs 0 is an index-weighted
-- wrapping Word sum over result-lane raw bits with NaN lanes mapped to the
-- canonical NaN (exact comparison); obs 1 (float shapes only) is the NaN
-- lane count (classification-only: payload/sign unconstrained). Integer
-- lanes observe obs 0 only. The pinned testsuite notes float vector
-- min/max are backend-undefined for signed-zero/NaN inputs, so FP min/max
-- zero/NaN rows compare the frozen MINMAX-FP-001 rule against native as a
-- target-defined leg: divergence there is recorded, not a failure.
-- Mirror: the same bytes ship under jvm/compiler/.../fixtures/vecfmaminmax/
-- and tests/primops/fixtures/vecfmaminmax/; the primops copy is canonical.
module VecFmaMinMaxSlice (entry, caseCount) where

import GHC.Exts
import GHC.Prim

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

{-# NOINLINE wFmaddFloatX4 #-}
wFmaddFloatX4 :: Int# -> Int# -> Int#
wFmaddFloatX4 c obs =
  case unpackFloatX4# (fmaddFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE wFmsubFloatX4 #-}
wFmsubFloatX4 :: Int# -> Int# -> Int#
wFmsubFloatX4 c obs =
  case unpackFloatX4# (fmsubFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE wFnmaddFloatX4 #-}
wFnmaddFloatX4 :: Int# -> Int# -> Int#
wFnmaddFloatX4 c obs =
  case unpackFloatX4# (fnmaddFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE wFnmsubFloatX4 #-}
wFnmsubFloatX4 :: Int# -> Int# -> Int#
wFnmsubFloatX4 c obs =
  case unpackFloatX4# (fnmsubFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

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

{-# NOINLINE wFmaddFloatX8 #-}
wFmaddFloatX8 :: Int# -> Int# -> Int#
wFmaddFloatX8 c obs =
  case unpackFloatX8# (fmaddFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE wFmsubFloatX8 #-}
wFmsubFloatX8 :: Int# -> Int# -> Int#
wFmsubFloatX8 c obs =
  case unpackFloatX8# (fmsubFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE wFnmaddFloatX8 #-}
wFnmaddFloatX8 :: Int# -> Int# -> Int#
wFnmaddFloatX8 c obs =
  case unpackFloatX8# (fnmaddFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE wFnmsubFloatX8 #-}
wFnmsubFloatX8 :: Int# -> Int# -> Int#
wFnmsubFloatX8 c obs =
  case unpackFloatX8# (fnmsubFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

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

{-# NOINLINE wFmaddFloatX16 #-}
wFmaddFloatX16 :: Int# -> Int# -> Int#
wFmaddFloatX16 c obs =
  case unpackFloatX16# (fmaddFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE wFmsubFloatX16 #-}
wFmsubFloatX16 :: Int# -> Int# -> Int#
wFmsubFloatX16 c obs =
  case unpackFloatX16# (fmsubFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE wFnmaddFloatX16 #-}
wFnmaddFloatX16 :: Int# -> Int# -> Int#
wFnmaddFloatX16 c obs =
  case unpackFloatX16# (fnmaddFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE wFnmsubFloatX16 #-}
wFnmsubFloatX16 :: Int# -> Int# -> Int#
wFnmsubFloatX16 c obs =
  case unpackFloatX16# (fnmsubFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bFmaZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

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

{-# NOINLINE wFmaddDoubleX2 #-}
wFmaddDoubleX2 :: Int# -> Int# -> Int#
wFmaddDoubleX2 c obs =
  case unpackDoubleX2# (fmaddDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE wFmsubDoubleX2 #-}
wFmsubDoubleX2 :: Int# -> Int# -> Int#
wFmsubDoubleX2 c obs =
  case unpackDoubleX2# (fmsubDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE wFnmaddDoubleX2 #-}
wFnmaddDoubleX2 :: Int# -> Int# -> Int#
wFnmaddDoubleX2 c obs =
  case unpackDoubleX2# (fnmaddDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE wFnmsubDoubleX2 #-}
wFnmsubDoubleX2 :: Int# -> Int# -> Int#
wFnmsubDoubleX2 c obs =
  case unpackDoubleX2# (fnmsubDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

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

{-# NOINLINE wFmaddDoubleX4 #-}
wFmaddDoubleX4 :: Int# -> Int# -> Int#
wFmaddDoubleX4 c obs =
  case unpackDoubleX4# (fmaddDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE wFmsubDoubleX4 #-}
wFmsubDoubleX4 :: Int# -> Int# -> Int#
wFmsubDoubleX4 c obs =
  case unpackDoubleX4# (fmsubDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE wFnmaddDoubleX4 #-}
wFnmaddDoubleX4 :: Int# -> Int# -> Int#
wFnmaddDoubleX4 c obs =
  case unpackDoubleX4# (fnmaddDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE wFnmsubDoubleX4 #-}
wFnmsubDoubleX4 :: Int# -> Int# -> Int#
wFnmsubDoubleX4 c obs =
  case unpackDoubleX4# (fnmsubDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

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

{-# NOINLINE wFmaddDoubleX8 #-}
wFmaddDoubleX8 :: Int# -> Int# -> Int#
wFmaddDoubleX8 c obs =
  case unpackDoubleX8# (fmaddDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE wFmsubDoubleX8 #-}
wFmsubDoubleX8 :: Int# -> Int# -> Int#
wFmsubDoubleX8 c obs =
  case unpackDoubleX8# (fmsubDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE wFnmaddDoubleX8 #-}
wFnmaddDoubleX8 :: Int# -> Int# -> Int#
wFnmaddDoubleX8 c obs =
  case unpackDoubleX8# (fnmaddDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE wFnmsubDoubleX8 #-}
wFnmsubDoubleX8 :: Int# -> Int# -> Int#
wFnmsubDoubleX8 c obs =
  case unpackDoubleX8# (fnmsubDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bFmaZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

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

{-# NOINLINE wMinInt8X16 #-}
wMinInt8X16 :: Int# -> Int# -> Int#
wMinInt8X16 c obs =
  case unpackInt8X16# (minInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bMmAInt8X16 c 0#)), intToInt8# (word2Int# (bMmAInt8X16 c 1#)), intToInt8# (word2Int# (bMmAInt8X16 c 2#)), intToInt8# (word2Int# (bMmAInt8X16 c 3#)), intToInt8# (word2Int# (bMmAInt8X16 c 4#)), intToInt8# (word2Int# (bMmAInt8X16 c 5#)), intToInt8# (word2Int# (bMmAInt8X16 c 6#)), intToInt8# (word2Int# (bMmAInt8X16 c 7#)), intToInt8# (word2Int# (bMmAInt8X16 c 8#)), intToInt8# (word2Int# (bMmAInt8X16 c 9#)), intToInt8# (word2Int# (bMmAInt8X16 c 10#)), intToInt8# (word2Int# (bMmAInt8X16 c 11#)), intToInt8# (word2Int# (bMmAInt8X16 c 12#)), intToInt8# (word2Int# (bMmAInt8X16 c 13#)), intToInt8# (word2Int# (bMmAInt8X16 c 14#)), intToInt8# (word2Int# (bMmAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bMmBInt8X16 c 0#)), intToInt8# (word2Int# (bMmBInt8X16 c 1#)), intToInt8# (word2Int# (bMmBInt8X16 c 2#)), intToInt8# (word2Int# (bMmBInt8X16 c 3#)), intToInt8# (word2Int# (bMmBInt8X16 c 4#)), intToInt8# (word2Int# (bMmBInt8X16 c 5#)), intToInt8# (word2Int# (bMmBInt8X16 c 6#)), intToInt8# (word2Int# (bMmBInt8X16 c 7#)), intToInt8# (word2Int# (bMmBInt8X16 c 8#)), intToInt8# (word2Int# (bMmBInt8X16 c 9#)), intToInt8# (word2Int# (bMmBInt8X16 c 10#)), intToInt8# (word2Int# (bMmBInt8X16 c 11#)), intToInt8# (word2Int# (bMmBInt8X16 c 12#)), intToInt8# (word2Int# (bMmBInt8X16 c 13#)), intToInt8# (word2Int# (bMmBInt8X16 c 14#)), intToInt8# (word2Int# (bMmBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15)))))))))))))))))) }

{-# NOINLINE wMaxInt8X16 #-}
wMaxInt8X16 :: Int# -> Int# -> Int#
wMaxInt8X16 c obs =
  case unpackInt8X16# (maxInt8X16# (packInt8X16# (# intToInt8# (word2Int# (bMmAInt8X16 c 0#)), intToInt8# (word2Int# (bMmAInt8X16 c 1#)), intToInt8# (word2Int# (bMmAInt8X16 c 2#)), intToInt8# (word2Int# (bMmAInt8X16 c 3#)), intToInt8# (word2Int# (bMmAInt8X16 c 4#)), intToInt8# (word2Int# (bMmAInt8X16 c 5#)), intToInt8# (word2Int# (bMmAInt8X16 c 6#)), intToInt8# (word2Int# (bMmAInt8X16 c 7#)), intToInt8# (word2Int# (bMmAInt8X16 c 8#)), intToInt8# (word2Int# (bMmAInt8X16 c 9#)), intToInt8# (word2Int# (bMmAInt8X16 c 10#)), intToInt8# (word2Int# (bMmAInt8X16 c 11#)), intToInt8# (word2Int# (bMmAInt8X16 c 12#)), intToInt8# (word2Int# (bMmAInt8X16 c 13#)), intToInt8# (word2Int# (bMmAInt8X16 c 14#)), intToInt8# (word2Int# (bMmAInt8X16 c 15#)) #)) (packInt8X16# (# intToInt8# (word2Int# (bMmBInt8X16 c 0#)), intToInt8# (word2Int# (bMmBInt8X16 c 1#)), intToInt8# (word2Int# (bMmBInt8X16 c 2#)), intToInt8# (word2Int# (bMmBInt8X16 c 3#)), intToInt8# (word2Int# (bMmBInt8X16 c 4#)), intToInt8# (word2Int# (bMmBInt8X16 c 5#)), intToInt8# (word2Int# (bMmBInt8X16 c 6#)), intToInt8# (word2Int# (bMmBInt8X16 c 7#)), intToInt8# (word2Int# (bMmBInt8X16 c 8#)), intToInt8# (word2Int# (bMmBInt8X16 c 9#)), intToInt8# (word2Int# (bMmBInt8X16 c 10#)), intToInt8# (word2Int# (bMmBInt8X16 c 11#)), intToInt8# (word2Int# (bMmBInt8X16 c 12#)), intToInt8# (word2Int# (bMmBInt8X16 c 13#)), intToInt8# (word2Int# (bMmBInt8X16 c 14#)), intToInt8# (word2Int# (bMmBInt8X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15)))))))))))))))))) }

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

{-# NOINLINE wMinInt16X8 #-}
wMinInt16X8 :: Int# -> Int# -> Int#
wMinInt16X8 c obs =
  case unpackInt16X8# (minInt16X8# (packInt16X8# (# intToInt16# (word2Int# (bMmAInt16X8 c 0#)), intToInt16# (word2Int# (bMmAInt16X8 c 1#)), intToInt16# (word2Int# (bMmAInt16X8 c 2#)), intToInt16# (word2Int# (bMmAInt16X8 c 3#)), intToInt16# (word2Int# (bMmAInt16X8 c 4#)), intToInt16# (word2Int# (bMmAInt16X8 c 5#)), intToInt16# (word2Int# (bMmAInt16X8 c 6#)), intToInt16# (word2Int# (bMmAInt16X8 c 7#)) #)) (packInt16X8# (# intToInt16# (word2Int# (bMmBInt16X8 c 0#)), intToInt16# (word2Int# (bMmBInt16X8 c 1#)), intToInt16# (word2Int# (bMmBInt16X8 c 2#)), intToInt16# (word2Int# (bMmBInt16X8 c 3#)), intToInt16# (word2Int# (bMmBInt16X8 c 4#)), intToInt16# (word2Int# (bMmBInt16X8 c 5#)), intToInt16# (word2Int# (bMmBInt16X8 c 6#)), intToInt16# (word2Int# (bMmBInt16X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7)))))))))) }

{-# NOINLINE wMaxInt16X8 #-}
wMaxInt16X8 :: Int# -> Int# -> Int#
wMaxInt16X8 c obs =
  case unpackInt16X8# (maxInt16X8# (packInt16X8# (# intToInt16# (word2Int# (bMmAInt16X8 c 0#)), intToInt16# (word2Int# (bMmAInt16X8 c 1#)), intToInt16# (word2Int# (bMmAInt16X8 c 2#)), intToInt16# (word2Int# (bMmAInt16X8 c 3#)), intToInt16# (word2Int# (bMmAInt16X8 c 4#)), intToInt16# (word2Int# (bMmAInt16X8 c 5#)), intToInt16# (word2Int# (bMmAInt16X8 c 6#)), intToInt16# (word2Int# (bMmAInt16X8 c 7#)) #)) (packInt16X8# (# intToInt16# (word2Int# (bMmBInt16X8 c 0#)), intToInt16# (word2Int# (bMmBInt16X8 c 1#)), intToInt16# (word2Int# (bMmBInt16X8 c 2#)), intToInt16# (word2Int# (bMmBInt16X8 c 3#)), intToInt16# (word2Int# (bMmBInt16X8 c 4#)), intToInt16# (word2Int# (bMmBInt16X8 c 5#)), intToInt16# (word2Int# (bMmBInt16X8 c 6#)), intToInt16# (word2Int# (bMmBInt16X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7)))))))))) }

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

{-# NOINLINE wMinInt32X4 #-}
wMinInt32X4 :: Int# -> Int# -> Int#
wMinInt32X4 c obs =
  case unpackInt32X4# (minInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bMmAInt32X4 c 0#)), intToInt32# (word2Int# (bMmAInt32X4 c 1#)), intToInt32# (word2Int# (bMmAInt32X4 c 2#)), intToInt32# (word2Int# (bMmAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bMmBInt32X4 c 0#)), intToInt32# (word2Int# (bMmBInt32X4 c 1#)), intToInt32# (word2Int# (bMmBInt32X4 c 2#)), intToInt32# (word2Int# (bMmBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3)))))) }

{-# NOINLINE wMaxInt32X4 #-}
wMaxInt32X4 :: Int# -> Int# -> Int#
wMaxInt32X4 c obs =
  case unpackInt32X4# (maxInt32X4# (packInt32X4# (# intToInt32# (word2Int# (bMmAInt32X4 c 0#)), intToInt32# (word2Int# (bMmAInt32X4 c 1#)), intToInt32# (word2Int# (bMmAInt32X4 c 2#)), intToInt32# (word2Int# (bMmAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (bMmBInt32X4 c 0#)), intToInt32# (word2Int# (bMmBInt32X4 c 1#)), intToInt32# (word2Int# (bMmBInt32X4 c 2#)), intToInt32# (word2Int# (bMmBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3)))))) }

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

{-# NOINLINE wMinInt64X2 #-}
wMinInt64X2 :: Int# -> Int# -> Int#
wMinInt64X2 c obs =
  case unpackInt64X2# (minInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bMmAInt64X2 c 0#)), intToInt64# (word2Int# (bMmAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bMmBInt64X2 c 0#)), intToInt64# (word2Int# (bMmBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1)))) }

{-# NOINLINE wMaxInt64X2 #-}
wMaxInt64X2 :: Int# -> Int# -> Int#
wMaxInt64X2 c obs =
  case unpackInt64X2# (maxInt64X2# (packInt64X2# (# intToInt64# (word2Int# (bMmAInt64X2 c 0#)), intToInt64# (word2Int# (bMmAInt64X2 c 1#)) #)) (packInt64X2# (# intToInt64# (word2Int# (bMmBInt64X2 c 0#)), intToInt64# (word2Int# (bMmBInt64X2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1)))) }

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

{-# NOINLINE wMinWord8X16 #-}
wMinWord8X16 :: Int# -> Int# -> Int#
wMinWord8X16 c obs =
  case unpackWord8X16# (minWord8X16# (packWord8X16# (# wordToWord8# (bMmAWord8X16 c 0#), wordToWord8# (bMmAWord8X16 c 1#), wordToWord8# (bMmAWord8X16 c 2#), wordToWord8# (bMmAWord8X16 c 3#), wordToWord8# (bMmAWord8X16 c 4#), wordToWord8# (bMmAWord8X16 c 5#), wordToWord8# (bMmAWord8X16 c 6#), wordToWord8# (bMmAWord8X16 c 7#), wordToWord8# (bMmAWord8X16 c 8#), wordToWord8# (bMmAWord8X16 c 9#), wordToWord8# (bMmAWord8X16 c 10#), wordToWord8# (bMmAWord8X16 c 11#), wordToWord8# (bMmAWord8X16 c 12#), wordToWord8# (bMmAWord8X16 c 13#), wordToWord8# (bMmAWord8X16 c 14#), wordToWord8# (bMmAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bMmBWord8X16 c 0#), wordToWord8# (bMmBWord8X16 c 1#), wordToWord8# (bMmBWord8X16 c 2#), wordToWord8# (bMmBWord8X16 c 3#), wordToWord8# (bMmBWord8X16 c 4#), wordToWord8# (bMmBWord8X16 c 5#), wordToWord8# (bMmBWord8X16 c 6#), wordToWord8# (bMmBWord8X16 c 7#), wordToWord8# (bMmBWord8X16 c 8#), wordToWord8# (bMmBWord8X16 c 9#), wordToWord8# (bMmBWord8X16 c 10#), wordToWord8# (bMmBWord8X16 c 11#), wordToWord8# (bMmBWord8X16 c 12#), wordToWord8# (bMmBWord8X16 c 13#), wordToWord8# (bMmBWord8X16 c 14#), wordToWord8# (bMmBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (timesWord# (int2Word# 16#) (word8ToWord# a15))))))))))))))))) }

{-# NOINLINE wMaxWord8X16 #-}
wMaxWord8X16 :: Int# -> Int# -> Int#
wMaxWord8X16 c obs =
  case unpackWord8X16# (maxWord8X16# (packWord8X16# (# wordToWord8# (bMmAWord8X16 c 0#), wordToWord8# (bMmAWord8X16 c 1#), wordToWord8# (bMmAWord8X16 c 2#), wordToWord8# (bMmAWord8X16 c 3#), wordToWord8# (bMmAWord8X16 c 4#), wordToWord8# (bMmAWord8X16 c 5#), wordToWord8# (bMmAWord8X16 c 6#), wordToWord8# (bMmAWord8X16 c 7#), wordToWord8# (bMmAWord8X16 c 8#), wordToWord8# (bMmAWord8X16 c 9#), wordToWord8# (bMmAWord8X16 c 10#), wordToWord8# (bMmAWord8X16 c 11#), wordToWord8# (bMmAWord8X16 c 12#), wordToWord8# (bMmAWord8X16 c 13#), wordToWord8# (bMmAWord8X16 c 14#), wordToWord8# (bMmAWord8X16 c 15#) #)) (packWord8X16# (# wordToWord8# (bMmBWord8X16 c 0#), wordToWord8# (bMmBWord8X16 c 1#), wordToWord8# (bMmBWord8X16 c 2#), wordToWord8# (bMmBWord8X16 c 3#), wordToWord8# (bMmBWord8X16 c 4#), wordToWord8# (bMmBWord8X16 c 5#), wordToWord8# (bMmBWord8X16 c 6#), wordToWord8# (bMmBWord8X16 c 7#), wordToWord8# (bMmBWord8X16 c 8#), wordToWord8# (bMmBWord8X16 c 9#), wordToWord8# (bMmBWord8X16 c 10#), wordToWord8# (bMmBWord8X16 c 11#), wordToWord8# (bMmBWord8X16 c 12#), wordToWord8# (bMmBWord8X16 c 13#), wordToWord8# (bMmBWord8X16 c 14#), wordToWord8# (bMmBWord8X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (timesWord# (int2Word# 16#) (word8ToWord# a15))))))))))))))))) }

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

{-# NOINLINE wMinWord16X8 #-}
wMinWord16X8 :: Int# -> Int# -> Int#
wMinWord16X8 c obs =
  case unpackWord16X8# (minWord16X8# (packWord16X8# (# wordToWord16# (bMmAWord16X8 c 0#), wordToWord16# (bMmAWord16X8 c 1#), wordToWord16# (bMmAWord16X8 c 2#), wordToWord16# (bMmAWord16X8 c 3#), wordToWord16# (bMmAWord16X8 c 4#), wordToWord16# (bMmAWord16X8 c 5#), wordToWord16# (bMmAWord16X8 c 6#), wordToWord16# (bMmAWord16X8 c 7#) #)) (packWord16X8# (# wordToWord16# (bMmBWord16X8 c 0#), wordToWord16# (bMmBWord16X8 c 1#), wordToWord16# (bMmBWord16X8 c 2#), wordToWord16# (bMmBWord16X8 c 3#), wordToWord16# (bMmBWord16X8 c 4#), wordToWord16# (bMmBWord16X8 c 5#), wordToWord16# (bMmBWord16X8 c 6#), wordToWord16# (bMmBWord16X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (timesWord# (int2Word# 8#) (word16ToWord# a7))))))))) }

{-# NOINLINE wMaxWord16X8 #-}
wMaxWord16X8 :: Int# -> Int# -> Int#
wMaxWord16X8 c obs =
  case unpackWord16X8# (maxWord16X8# (packWord16X8# (# wordToWord16# (bMmAWord16X8 c 0#), wordToWord16# (bMmAWord16X8 c 1#), wordToWord16# (bMmAWord16X8 c 2#), wordToWord16# (bMmAWord16X8 c 3#), wordToWord16# (bMmAWord16X8 c 4#), wordToWord16# (bMmAWord16X8 c 5#), wordToWord16# (bMmAWord16X8 c 6#), wordToWord16# (bMmAWord16X8 c 7#) #)) (packWord16X8# (# wordToWord16# (bMmBWord16X8 c 0#), wordToWord16# (bMmBWord16X8 c 1#), wordToWord16# (bMmBWord16X8 c 2#), wordToWord16# (bMmBWord16X8 c 3#), wordToWord16# (bMmBWord16X8 c 4#), wordToWord16# (bMmBWord16X8 c 5#), wordToWord16# (bMmBWord16X8 c 6#), wordToWord16# (bMmBWord16X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (timesWord# (int2Word# 8#) (word16ToWord# a7))))))))) }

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

{-# NOINLINE wMinWord32X4 #-}
wMinWord32X4 :: Int# -> Int# -> Int#
wMinWord32X4 c obs =
  case unpackWord32X4# (minWord32X4# (packWord32X4# (# wordToWord32# (bMmAWord32X4 c 0#), wordToWord32# (bMmAWord32X4 c 1#), wordToWord32# (bMmAWord32X4 c 2#), wordToWord32# (bMmAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bMmBWord32X4 c 0#), wordToWord32# (bMmBWord32X4 c 1#), wordToWord32# (bMmBWord32X4 c 2#), wordToWord32# (bMmBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (timesWord# (int2Word# 4#) (word32ToWord# a3))))) }

{-# NOINLINE wMaxWord32X4 #-}
wMaxWord32X4 :: Int# -> Int# -> Int#
wMaxWord32X4 c obs =
  case unpackWord32X4# (maxWord32X4# (packWord32X4# (# wordToWord32# (bMmAWord32X4 c 0#), wordToWord32# (bMmAWord32X4 c 1#), wordToWord32# (bMmAWord32X4 c 2#), wordToWord32# (bMmAWord32X4 c 3#) #)) (packWord32X4# (# wordToWord32# (bMmBWord32X4 c 0#), wordToWord32# (bMmBWord32X4 c 1#), wordToWord32# (bMmBWord32X4 c 2#), wordToWord32# (bMmBWord32X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (timesWord# (int2Word# 4#) (word32ToWord# a3))))) }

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

{-# NOINLINE wMinWord64X2 #-}
wMinWord64X2 :: Int# -> Int# -> Int#
wMinWord64X2 c obs =
  case unpackWord64X2# (minWord64X2# (packWord64X2# (# wordToWord64# (bMmAWord64X2 c 0#), wordToWord64# (bMmAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bMmBWord64X2 c 0#), wordToWord64# (bMmBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (timesWord# (int2Word# 2#) (word64ToWord# a1))) }

{-# NOINLINE wMaxWord64X2 #-}
wMaxWord64X2 :: Int# -> Int# -> Int#
wMaxWord64X2 c obs =
  case unpackWord64X2# (maxWord64X2# (packWord64X2# (# wordToWord64# (bMmAWord64X2 c 0#), wordToWord64# (bMmAWord64X2 c 1#) #)) (packWord64X2# (# wordToWord64# (bMmBWord64X2 c 0#), wordToWord64# (bMmBWord64X2 c 1#) #))) of
      (# a0, a1 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (timesWord# (int2Word# 2#) (word64ToWord# a1))) }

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

{-# NOINLINE wMinFloatX4 #-}
wMinFloatX4 :: Int# -> Int# -> Int#
wMinFloatX4 c obs =
  case unpackFloatX4# (minFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE wMaxFloatX4 #-}
wMaxFloatX4 :: Int# -> Int# -> Int#
wMaxFloatX4 c obs =
  case unpackFloatX4# (maxFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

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

{-# NOINLINE wMinDoubleX2 #-}
wMinDoubleX2 :: Int# -> Int# -> Int#
wMinDoubleX2 c obs =
  case unpackDoubleX2# (minDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE wMaxDoubleX2 #-}
wMaxDoubleX2 :: Int# -> Int# -> Int#
wMaxDoubleX2 c obs =
  case unpackDoubleX2# (maxDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))); _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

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

{-# NOINLINE wMinInt8X32 #-}
wMinInt8X32 :: Int# -> Int# -> Int#
wMinInt8X32 c obs =
  case unpackInt8X32# (minInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bMmAInt8X32 c 0#)), intToInt8# (word2Int# (bMmAInt8X32 c 1#)), intToInt8# (word2Int# (bMmAInt8X32 c 2#)), intToInt8# (word2Int# (bMmAInt8X32 c 3#)), intToInt8# (word2Int# (bMmAInt8X32 c 4#)), intToInt8# (word2Int# (bMmAInt8X32 c 5#)), intToInt8# (word2Int# (bMmAInt8X32 c 6#)), intToInt8# (word2Int# (bMmAInt8X32 c 7#)), intToInt8# (word2Int# (bMmAInt8X32 c 8#)), intToInt8# (word2Int# (bMmAInt8X32 c 9#)), intToInt8# (word2Int# (bMmAInt8X32 c 10#)), intToInt8# (word2Int# (bMmAInt8X32 c 11#)), intToInt8# (word2Int# (bMmAInt8X32 c 12#)), intToInt8# (word2Int# (bMmAInt8X32 c 13#)), intToInt8# (word2Int# (bMmAInt8X32 c 14#)), intToInt8# (word2Int# (bMmAInt8X32 c 15#)), intToInt8# (word2Int# (bMmAInt8X32 c 16#)), intToInt8# (word2Int# (bMmAInt8X32 c 17#)), intToInt8# (word2Int# (bMmAInt8X32 c 18#)), intToInt8# (word2Int# (bMmAInt8X32 c 19#)), intToInt8# (word2Int# (bMmAInt8X32 c 20#)), intToInt8# (word2Int# (bMmAInt8X32 c 21#)), intToInt8# (word2Int# (bMmAInt8X32 c 22#)), intToInt8# (word2Int# (bMmAInt8X32 c 23#)), intToInt8# (word2Int# (bMmAInt8X32 c 24#)), intToInt8# (word2Int# (bMmAInt8X32 c 25#)), intToInt8# (word2Int# (bMmAInt8X32 c 26#)), intToInt8# (word2Int# (bMmAInt8X32 c 27#)), intToInt8# (word2Int# (bMmAInt8X32 c 28#)), intToInt8# (word2Int# (bMmAInt8X32 c 29#)), intToInt8# (word2Int# (bMmAInt8X32 c 30#)), intToInt8# (word2Int# (bMmAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bMmBInt8X32 c 0#)), intToInt8# (word2Int# (bMmBInt8X32 c 1#)), intToInt8# (word2Int# (bMmBInt8X32 c 2#)), intToInt8# (word2Int# (bMmBInt8X32 c 3#)), intToInt8# (word2Int# (bMmBInt8X32 c 4#)), intToInt8# (word2Int# (bMmBInt8X32 c 5#)), intToInt8# (word2Int# (bMmBInt8X32 c 6#)), intToInt8# (word2Int# (bMmBInt8X32 c 7#)), intToInt8# (word2Int# (bMmBInt8X32 c 8#)), intToInt8# (word2Int# (bMmBInt8X32 c 9#)), intToInt8# (word2Int# (bMmBInt8X32 c 10#)), intToInt8# (word2Int# (bMmBInt8X32 c 11#)), intToInt8# (word2Int# (bMmBInt8X32 c 12#)), intToInt8# (word2Int# (bMmBInt8X32 c 13#)), intToInt8# (word2Int# (bMmBInt8X32 c 14#)), intToInt8# (word2Int# (bMmBInt8X32 c 15#)), intToInt8# (word2Int# (bMmBInt8X32 c 16#)), intToInt8# (word2Int# (bMmBInt8X32 c 17#)), intToInt8# (word2Int# (bMmBInt8X32 c 18#)), intToInt8# (word2Int# (bMmBInt8X32 c 19#)), intToInt8# (word2Int# (bMmBInt8X32 c 20#)), intToInt8# (word2Int# (bMmBInt8X32 c 21#)), intToInt8# (word2Int# (bMmBInt8X32 c 22#)), intToInt8# (word2Int# (bMmBInt8X32 c 23#)), intToInt8# (word2Int# (bMmBInt8X32 c 24#)), intToInt8# (word2Int# (bMmBInt8X32 c 25#)), intToInt8# (word2Int# (bMmBInt8X32 c 26#)), intToInt8# (word2Int# (bMmBInt8X32 c 27#)), intToInt8# (word2Int# (bMmBInt8X32 c 28#)), intToInt8# (word2Int# (bMmBInt8X32 c 29#)), intToInt8# (word2Int# (bMmBInt8X32 c 30#)), intToInt8# (word2Int# (bMmBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int8ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int8ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int8ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int8ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int8ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int8ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int8ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int8ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int8ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int8ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int8ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int8ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int8ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int8ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int8ToInt# a30))) (timesWord# (int2Word# 32#) (int2Word# (int8ToInt# a31)))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxInt8X32 #-}
wMaxInt8X32 :: Int# -> Int# -> Int#
wMaxInt8X32 c obs =
  case unpackInt8X32# (maxInt8X32# (packInt8X32# (# intToInt8# (word2Int# (bMmAInt8X32 c 0#)), intToInt8# (word2Int# (bMmAInt8X32 c 1#)), intToInt8# (word2Int# (bMmAInt8X32 c 2#)), intToInt8# (word2Int# (bMmAInt8X32 c 3#)), intToInt8# (word2Int# (bMmAInt8X32 c 4#)), intToInt8# (word2Int# (bMmAInt8X32 c 5#)), intToInt8# (word2Int# (bMmAInt8X32 c 6#)), intToInt8# (word2Int# (bMmAInt8X32 c 7#)), intToInt8# (word2Int# (bMmAInt8X32 c 8#)), intToInt8# (word2Int# (bMmAInt8X32 c 9#)), intToInt8# (word2Int# (bMmAInt8X32 c 10#)), intToInt8# (word2Int# (bMmAInt8X32 c 11#)), intToInt8# (word2Int# (bMmAInt8X32 c 12#)), intToInt8# (word2Int# (bMmAInt8X32 c 13#)), intToInt8# (word2Int# (bMmAInt8X32 c 14#)), intToInt8# (word2Int# (bMmAInt8X32 c 15#)), intToInt8# (word2Int# (bMmAInt8X32 c 16#)), intToInt8# (word2Int# (bMmAInt8X32 c 17#)), intToInt8# (word2Int# (bMmAInt8X32 c 18#)), intToInt8# (word2Int# (bMmAInt8X32 c 19#)), intToInt8# (word2Int# (bMmAInt8X32 c 20#)), intToInt8# (word2Int# (bMmAInt8X32 c 21#)), intToInt8# (word2Int# (bMmAInt8X32 c 22#)), intToInt8# (word2Int# (bMmAInt8X32 c 23#)), intToInt8# (word2Int# (bMmAInt8X32 c 24#)), intToInt8# (word2Int# (bMmAInt8X32 c 25#)), intToInt8# (word2Int# (bMmAInt8X32 c 26#)), intToInt8# (word2Int# (bMmAInt8X32 c 27#)), intToInt8# (word2Int# (bMmAInt8X32 c 28#)), intToInt8# (word2Int# (bMmAInt8X32 c 29#)), intToInt8# (word2Int# (bMmAInt8X32 c 30#)), intToInt8# (word2Int# (bMmAInt8X32 c 31#)) #)) (packInt8X32# (# intToInt8# (word2Int# (bMmBInt8X32 c 0#)), intToInt8# (word2Int# (bMmBInt8X32 c 1#)), intToInt8# (word2Int# (bMmBInt8X32 c 2#)), intToInt8# (word2Int# (bMmBInt8X32 c 3#)), intToInt8# (word2Int# (bMmBInt8X32 c 4#)), intToInt8# (word2Int# (bMmBInt8X32 c 5#)), intToInt8# (word2Int# (bMmBInt8X32 c 6#)), intToInt8# (word2Int# (bMmBInt8X32 c 7#)), intToInt8# (word2Int# (bMmBInt8X32 c 8#)), intToInt8# (word2Int# (bMmBInt8X32 c 9#)), intToInt8# (word2Int# (bMmBInt8X32 c 10#)), intToInt8# (word2Int# (bMmBInt8X32 c 11#)), intToInt8# (word2Int# (bMmBInt8X32 c 12#)), intToInt8# (word2Int# (bMmBInt8X32 c 13#)), intToInt8# (word2Int# (bMmBInt8X32 c 14#)), intToInt8# (word2Int# (bMmBInt8X32 c 15#)), intToInt8# (word2Int# (bMmBInt8X32 c 16#)), intToInt8# (word2Int# (bMmBInt8X32 c 17#)), intToInt8# (word2Int# (bMmBInt8X32 c 18#)), intToInt8# (word2Int# (bMmBInt8X32 c 19#)), intToInt8# (word2Int# (bMmBInt8X32 c 20#)), intToInt8# (word2Int# (bMmBInt8X32 c 21#)), intToInt8# (word2Int# (bMmBInt8X32 c 22#)), intToInt8# (word2Int# (bMmBInt8X32 c 23#)), intToInt8# (word2Int# (bMmBInt8X32 c 24#)), intToInt8# (word2Int# (bMmBInt8X32 c 25#)), intToInt8# (word2Int# (bMmBInt8X32 c 26#)), intToInt8# (word2Int# (bMmBInt8X32 c 27#)), intToInt8# (word2Int# (bMmBInt8X32 c 28#)), intToInt8# (word2Int# (bMmBInt8X32 c 29#)), intToInt8# (word2Int# (bMmBInt8X32 c 30#)), intToInt8# (word2Int# (bMmBInt8X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int8ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int8ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int8ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int8ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int8ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int8ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int8ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int8ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int8ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int8ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int8ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int8ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int8ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int8ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int8ToInt# a30))) (timesWord# (int2Word# 32#) (int2Word# (int8ToInt# a31)))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinInt16X16 #-}
wMinInt16X16 :: Int# -> Int# -> Int#
wMinInt16X16 c obs =
  case unpackInt16X16# (minInt16X16# (packInt16X16# (# intToInt16# (word2Int# (bMmAInt16X16 c 0#)), intToInt16# (word2Int# (bMmAInt16X16 c 1#)), intToInt16# (word2Int# (bMmAInt16X16 c 2#)), intToInt16# (word2Int# (bMmAInt16X16 c 3#)), intToInt16# (word2Int# (bMmAInt16X16 c 4#)), intToInt16# (word2Int# (bMmAInt16X16 c 5#)), intToInt16# (word2Int# (bMmAInt16X16 c 6#)), intToInt16# (word2Int# (bMmAInt16X16 c 7#)), intToInt16# (word2Int# (bMmAInt16X16 c 8#)), intToInt16# (word2Int# (bMmAInt16X16 c 9#)), intToInt16# (word2Int# (bMmAInt16X16 c 10#)), intToInt16# (word2Int# (bMmAInt16X16 c 11#)), intToInt16# (word2Int# (bMmAInt16X16 c 12#)), intToInt16# (word2Int# (bMmAInt16X16 c 13#)), intToInt16# (word2Int# (bMmAInt16X16 c 14#)), intToInt16# (word2Int# (bMmAInt16X16 c 15#)) #)) (packInt16X16# (# intToInt16# (word2Int# (bMmBInt16X16 c 0#)), intToInt16# (word2Int# (bMmBInt16X16 c 1#)), intToInt16# (word2Int# (bMmBInt16X16 c 2#)), intToInt16# (word2Int# (bMmBInt16X16 c 3#)), intToInt16# (word2Int# (bMmBInt16X16 c 4#)), intToInt16# (word2Int# (bMmBInt16X16 c 5#)), intToInt16# (word2Int# (bMmBInt16X16 c 6#)), intToInt16# (word2Int# (bMmBInt16X16 c 7#)), intToInt16# (word2Int# (bMmBInt16X16 c 8#)), intToInt16# (word2Int# (bMmBInt16X16 c 9#)), intToInt16# (word2Int# (bMmBInt16X16 c 10#)), intToInt16# (word2Int# (bMmBInt16X16 c 11#)), intToInt16# (word2Int# (bMmBInt16X16 c 12#)), intToInt16# (word2Int# (bMmBInt16X16 c 13#)), intToInt16# (word2Int# (bMmBInt16X16 c 14#)), intToInt16# (word2Int# (bMmBInt16X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int16ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int16ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int16ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int16ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int16ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int16ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int16ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int16ToInt# a15)))))))))))))))))) }

{-# NOINLINE wMaxInt16X16 #-}
wMaxInt16X16 :: Int# -> Int# -> Int#
wMaxInt16X16 c obs =
  case unpackInt16X16# (maxInt16X16# (packInt16X16# (# intToInt16# (word2Int# (bMmAInt16X16 c 0#)), intToInt16# (word2Int# (bMmAInt16X16 c 1#)), intToInt16# (word2Int# (bMmAInt16X16 c 2#)), intToInt16# (word2Int# (bMmAInt16X16 c 3#)), intToInt16# (word2Int# (bMmAInt16X16 c 4#)), intToInt16# (word2Int# (bMmAInt16X16 c 5#)), intToInt16# (word2Int# (bMmAInt16X16 c 6#)), intToInt16# (word2Int# (bMmAInt16X16 c 7#)), intToInt16# (word2Int# (bMmAInt16X16 c 8#)), intToInt16# (word2Int# (bMmAInt16X16 c 9#)), intToInt16# (word2Int# (bMmAInt16X16 c 10#)), intToInt16# (word2Int# (bMmAInt16X16 c 11#)), intToInt16# (word2Int# (bMmAInt16X16 c 12#)), intToInt16# (word2Int# (bMmAInt16X16 c 13#)), intToInt16# (word2Int# (bMmAInt16X16 c 14#)), intToInt16# (word2Int# (bMmAInt16X16 c 15#)) #)) (packInt16X16# (# intToInt16# (word2Int# (bMmBInt16X16 c 0#)), intToInt16# (word2Int# (bMmBInt16X16 c 1#)), intToInt16# (word2Int# (bMmBInt16X16 c 2#)), intToInt16# (word2Int# (bMmBInt16X16 c 3#)), intToInt16# (word2Int# (bMmBInt16X16 c 4#)), intToInt16# (word2Int# (bMmBInt16X16 c 5#)), intToInt16# (word2Int# (bMmBInt16X16 c 6#)), intToInt16# (word2Int# (bMmBInt16X16 c 7#)), intToInt16# (word2Int# (bMmBInt16X16 c 8#)), intToInt16# (word2Int# (bMmBInt16X16 c 9#)), intToInt16# (word2Int# (bMmBInt16X16 c 10#)), intToInt16# (word2Int# (bMmBInt16X16 c 11#)), intToInt16# (word2Int# (bMmBInt16X16 c 12#)), intToInt16# (word2Int# (bMmBInt16X16 c 13#)), intToInt16# (word2Int# (bMmBInt16X16 c 14#)), intToInt16# (word2Int# (bMmBInt16X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int16ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int16ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int16ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int16ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int16ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int16ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int16ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int16ToInt# a15)))))))))))))))))) }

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

{-# NOINLINE wMinInt32X8 #-}
wMinInt32X8 :: Int# -> Int# -> Int#
wMinInt32X8 c obs =
  case unpackInt32X8# (minInt32X8# (packInt32X8# (# intToInt32# (word2Int# (bMmAInt32X8 c 0#)), intToInt32# (word2Int# (bMmAInt32X8 c 1#)), intToInt32# (word2Int# (bMmAInt32X8 c 2#)), intToInt32# (word2Int# (bMmAInt32X8 c 3#)), intToInt32# (word2Int# (bMmAInt32X8 c 4#)), intToInt32# (word2Int# (bMmAInt32X8 c 5#)), intToInt32# (word2Int# (bMmAInt32X8 c 6#)), intToInt32# (word2Int# (bMmAInt32X8 c 7#)) #)) (packInt32X8# (# intToInt32# (word2Int# (bMmBInt32X8 c 0#)), intToInt32# (word2Int# (bMmBInt32X8 c 1#)), intToInt32# (word2Int# (bMmBInt32X8 c 2#)), intToInt32# (word2Int# (bMmBInt32X8 c 3#)), intToInt32# (word2Int# (bMmBInt32X8 c 4#)), intToInt32# (word2Int# (bMmBInt32X8 c 5#)), intToInt32# (word2Int# (bMmBInt32X8 c 6#)), intToInt32# (word2Int# (bMmBInt32X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int32ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int32ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int32ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int32ToInt# a7)))))))))) }

{-# NOINLINE wMaxInt32X8 #-}
wMaxInt32X8 :: Int# -> Int# -> Int#
wMaxInt32X8 c obs =
  case unpackInt32X8# (maxInt32X8# (packInt32X8# (# intToInt32# (word2Int# (bMmAInt32X8 c 0#)), intToInt32# (word2Int# (bMmAInt32X8 c 1#)), intToInt32# (word2Int# (bMmAInt32X8 c 2#)), intToInt32# (word2Int# (bMmAInt32X8 c 3#)), intToInt32# (word2Int# (bMmAInt32X8 c 4#)), intToInt32# (word2Int# (bMmAInt32X8 c 5#)), intToInt32# (word2Int# (bMmAInt32X8 c 6#)), intToInt32# (word2Int# (bMmAInt32X8 c 7#)) #)) (packInt32X8# (# intToInt32# (word2Int# (bMmBInt32X8 c 0#)), intToInt32# (word2Int# (bMmBInt32X8 c 1#)), intToInt32# (word2Int# (bMmBInt32X8 c 2#)), intToInt32# (word2Int# (bMmBInt32X8 c 3#)), intToInt32# (word2Int# (bMmBInt32X8 c 4#)), intToInt32# (word2Int# (bMmBInt32X8 c 5#)), intToInt32# (word2Int# (bMmBInt32X8 c 6#)), intToInt32# (word2Int# (bMmBInt32X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int32ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int32ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int32ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int32ToInt# a7)))))))))) }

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

{-# NOINLINE wMinInt64X4 #-}
wMinInt64X4 :: Int# -> Int# -> Int#
wMinInt64X4 c obs =
  case unpackInt64X4# (minInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bMmAInt64X4 c 0#)), intToInt64# (word2Int# (bMmAInt64X4 c 1#)), intToInt64# (word2Int# (bMmAInt64X4 c 2#)), intToInt64# (word2Int# (bMmAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bMmBInt64X4 c 0#)), intToInt64# (word2Int# (bMmBInt64X4 c 1#)), intToInt64# (word2Int# (bMmBInt64X4 c 2#)), intToInt64# (word2Int# (bMmBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int64ToInt# a2))) (timesWord# (int2Word# 4#) (int2Word# (int64ToInt# a3)))))) }

{-# NOINLINE wMaxInt64X4 #-}
wMaxInt64X4 :: Int# -> Int# -> Int#
wMaxInt64X4 c obs =
  case unpackInt64X4# (maxInt64X4# (packInt64X4# (# intToInt64# (word2Int# (bMmAInt64X4 c 0#)), intToInt64# (word2Int# (bMmAInt64X4 c 1#)), intToInt64# (word2Int# (bMmAInt64X4 c 2#)), intToInt64# (word2Int# (bMmAInt64X4 c 3#)) #)) (packInt64X4# (# intToInt64# (word2Int# (bMmBInt64X4 c 0#)), intToInt64# (word2Int# (bMmBInt64X4 c 1#)), intToInt64# (word2Int# (bMmBInt64X4 c 2#)), intToInt64# (word2Int# (bMmBInt64X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int64ToInt# a2))) (timesWord# (int2Word# 4#) (int2Word# (int64ToInt# a3)))))) }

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

{-# NOINLINE wMinWord8X32 #-}
wMinWord8X32 :: Int# -> Int# -> Int#
wMinWord8X32 c obs =
  case unpackWord8X32# (minWord8X32# (packWord8X32# (# wordToWord8# (bMmAWord8X32 c 0#), wordToWord8# (bMmAWord8X32 c 1#), wordToWord8# (bMmAWord8X32 c 2#), wordToWord8# (bMmAWord8X32 c 3#), wordToWord8# (bMmAWord8X32 c 4#), wordToWord8# (bMmAWord8X32 c 5#), wordToWord8# (bMmAWord8X32 c 6#), wordToWord8# (bMmAWord8X32 c 7#), wordToWord8# (bMmAWord8X32 c 8#), wordToWord8# (bMmAWord8X32 c 9#), wordToWord8# (bMmAWord8X32 c 10#), wordToWord8# (bMmAWord8X32 c 11#), wordToWord8# (bMmAWord8X32 c 12#), wordToWord8# (bMmAWord8X32 c 13#), wordToWord8# (bMmAWord8X32 c 14#), wordToWord8# (bMmAWord8X32 c 15#), wordToWord8# (bMmAWord8X32 c 16#), wordToWord8# (bMmAWord8X32 c 17#), wordToWord8# (bMmAWord8X32 c 18#), wordToWord8# (bMmAWord8X32 c 19#), wordToWord8# (bMmAWord8X32 c 20#), wordToWord8# (bMmAWord8X32 c 21#), wordToWord8# (bMmAWord8X32 c 22#), wordToWord8# (bMmAWord8X32 c 23#), wordToWord8# (bMmAWord8X32 c 24#), wordToWord8# (bMmAWord8X32 c 25#), wordToWord8# (bMmAWord8X32 c 26#), wordToWord8# (bMmAWord8X32 c 27#), wordToWord8# (bMmAWord8X32 c 28#), wordToWord8# (bMmAWord8X32 c 29#), wordToWord8# (bMmAWord8X32 c 30#), wordToWord8# (bMmAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bMmBWord8X32 c 0#), wordToWord8# (bMmBWord8X32 c 1#), wordToWord8# (bMmBWord8X32 c 2#), wordToWord8# (bMmBWord8X32 c 3#), wordToWord8# (bMmBWord8X32 c 4#), wordToWord8# (bMmBWord8X32 c 5#), wordToWord8# (bMmBWord8X32 c 6#), wordToWord8# (bMmBWord8X32 c 7#), wordToWord8# (bMmBWord8X32 c 8#), wordToWord8# (bMmBWord8X32 c 9#), wordToWord8# (bMmBWord8X32 c 10#), wordToWord8# (bMmBWord8X32 c 11#), wordToWord8# (bMmBWord8X32 c 12#), wordToWord8# (bMmBWord8X32 c 13#), wordToWord8# (bMmBWord8X32 c 14#), wordToWord8# (bMmBWord8X32 c 15#), wordToWord8# (bMmBWord8X32 c 16#), wordToWord8# (bMmBWord8X32 c 17#), wordToWord8# (bMmBWord8X32 c 18#), wordToWord8# (bMmBWord8X32 c 19#), wordToWord8# (bMmBWord8X32 c 20#), wordToWord8# (bMmBWord8X32 c 21#), wordToWord8# (bMmBWord8X32 c 22#), wordToWord8# (bMmBWord8X32 c 23#), wordToWord8# (bMmBWord8X32 c 24#), wordToWord8# (bMmBWord8X32 c 25#), wordToWord8# (bMmBWord8X32 c 26#), wordToWord8# (bMmBWord8X32 c 27#), wordToWord8# (bMmBWord8X32 c 28#), wordToWord8# (bMmBWord8X32 c 29#), wordToWord8# (bMmBWord8X32 c 30#), wordToWord8# (bMmBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word8ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word8ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word8ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word8ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word8ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word8ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word8ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word8ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word8ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word8ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word8ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word8ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word8ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word8ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word8ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word8ToWord# a30)) (timesWord# (int2Word# 32#) (word8ToWord# a31))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxWord8X32 #-}
wMaxWord8X32 :: Int# -> Int# -> Int#
wMaxWord8X32 c obs =
  case unpackWord8X32# (maxWord8X32# (packWord8X32# (# wordToWord8# (bMmAWord8X32 c 0#), wordToWord8# (bMmAWord8X32 c 1#), wordToWord8# (bMmAWord8X32 c 2#), wordToWord8# (bMmAWord8X32 c 3#), wordToWord8# (bMmAWord8X32 c 4#), wordToWord8# (bMmAWord8X32 c 5#), wordToWord8# (bMmAWord8X32 c 6#), wordToWord8# (bMmAWord8X32 c 7#), wordToWord8# (bMmAWord8X32 c 8#), wordToWord8# (bMmAWord8X32 c 9#), wordToWord8# (bMmAWord8X32 c 10#), wordToWord8# (bMmAWord8X32 c 11#), wordToWord8# (bMmAWord8X32 c 12#), wordToWord8# (bMmAWord8X32 c 13#), wordToWord8# (bMmAWord8X32 c 14#), wordToWord8# (bMmAWord8X32 c 15#), wordToWord8# (bMmAWord8X32 c 16#), wordToWord8# (bMmAWord8X32 c 17#), wordToWord8# (bMmAWord8X32 c 18#), wordToWord8# (bMmAWord8X32 c 19#), wordToWord8# (bMmAWord8X32 c 20#), wordToWord8# (bMmAWord8X32 c 21#), wordToWord8# (bMmAWord8X32 c 22#), wordToWord8# (bMmAWord8X32 c 23#), wordToWord8# (bMmAWord8X32 c 24#), wordToWord8# (bMmAWord8X32 c 25#), wordToWord8# (bMmAWord8X32 c 26#), wordToWord8# (bMmAWord8X32 c 27#), wordToWord8# (bMmAWord8X32 c 28#), wordToWord8# (bMmAWord8X32 c 29#), wordToWord8# (bMmAWord8X32 c 30#), wordToWord8# (bMmAWord8X32 c 31#) #)) (packWord8X32# (# wordToWord8# (bMmBWord8X32 c 0#), wordToWord8# (bMmBWord8X32 c 1#), wordToWord8# (bMmBWord8X32 c 2#), wordToWord8# (bMmBWord8X32 c 3#), wordToWord8# (bMmBWord8X32 c 4#), wordToWord8# (bMmBWord8X32 c 5#), wordToWord8# (bMmBWord8X32 c 6#), wordToWord8# (bMmBWord8X32 c 7#), wordToWord8# (bMmBWord8X32 c 8#), wordToWord8# (bMmBWord8X32 c 9#), wordToWord8# (bMmBWord8X32 c 10#), wordToWord8# (bMmBWord8X32 c 11#), wordToWord8# (bMmBWord8X32 c 12#), wordToWord8# (bMmBWord8X32 c 13#), wordToWord8# (bMmBWord8X32 c 14#), wordToWord8# (bMmBWord8X32 c 15#), wordToWord8# (bMmBWord8X32 c 16#), wordToWord8# (bMmBWord8X32 c 17#), wordToWord8# (bMmBWord8X32 c 18#), wordToWord8# (bMmBWord8X32 c 19#), wordToWord8# (bMmBWord8X32 c 20#), wordToWord8# (bMmBWord8X32 c 21#), wordToWord8# (bMmBWord8X32 c 22#), wordToWord8# (bMmBWord8X32 c 23#), wordToWord8# (bMmBWord8X32 c 24#), wordToWord8# (bMmBWord8X32 c 25#), wordToWord8# (bMmBWord8X32 c 26#), wordToWord8# (bMmBWord8X32 c 27#), wordToWord8# (bMmBWord8X32 c 28#), wordToWord8# (bMmBWord8X32 c 29#), wordToWord8# (bMmBWord8X32 c 30#), wordToWord8# (bMmBWord8X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word8ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word8ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word8ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word8ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word8ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word8ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word8ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word8ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word8ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word8ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word8ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word8ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word8ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word8ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word8ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word8ToWord# a30)) (timesWord# (int2Word# 32#) (word8ToWord# a31))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinWord16X16 #-}
wMinWord16X16 :: Int# -> Int# -> Int#
wMinWord16X16 c obs =
  case unpackWord16X16# (minWord16X16# (packWord16X16# (# wordToWord16# (bMmAWord16X16 c 0#), wordToWord16# (bMmAWord16X16 c 1#), wordToWord16# (bMmAWord16X16 c 2#), wordToWord16# (bMmAWord16X16 c 3#), wordToWord16# (bMmAWord16X16 c 4#), wordToWord16# (bMmAWord16X16 c 5#), wordToWord16# (bMmAWord16X16 c 6#), wordToWord16# (bMmAWord16X16 c 7#), wordToWord16# (bMmAWord16X16 c 8#), wordToWord16# (bMmAWord16X16 c 9#), wordToWord16# (bMmAWord16X16 c 10#), wordToWord16# (bMmAWord16X16 c 11#), wordToWord16# (bMmAWord16X16 c 12#), wordToWord16# (bMmAWord16X16 c 13#), wordToWord16# (bMmAWord16X16 c 14#), wordToWord16# (bMmAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bMmBWord16X16 c 0#), wordToWord16# (bMmBWord16X16 c 1#), wordToWord16# (bMmBWord16X16 c 2#), wordToWord16# (bMmBWord16X16 c 3#), wordToWord16# (bMmBWord16X16 c 4#), wordToWord16# (bMmBWord16X16 c 5#), wordToWord16# (bMmBWord16X16 c 6#), wordToWord16# (bMmBWord16X16 c 7#), wordToWord16# (bMmBWord16X16 c 8#), wordToWord16# (bMmBWord16X16 c 9#), wordToWord16# (bMmBWord16X16 c 10#), wordToWord16# (bMmBWord16X16 c 11#), wordToWord16# (bMmBWord16X16 c 12#), wordToWord16# (bMmBWord16X16 c 13#), wordToWord16# (bMmBWord16X16 c 14#), wordToWord16# (bMmBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word16ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word16ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word16ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word16ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word16ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word16ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word16ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word16ToWord# a14)) (timesWord# (int2Word# 16#) (word16ToWord# a15))))))))))))))))) }

{-# NOINLINE wMaxWord16X16 #-}
wMaxWord16X16 :: Int# -> Int# -> Int#
wMaxWord16X16 c obs =
  case unpackWord16X16# (maxWord16X16# (packWord16X16# (# wordToWord16# (bMmAWord16X16 c 0#), wordToWord16# (bMmAWord16X16 c 1#), wordToWord16# (bMmAWord16X16 c 2#), wordToWord16# (bMmAWord16X16 c 3#), wordToWord16# (bMmAWord16X16 c 4#), wordToWord16# (bMmAWord16X16 c 5#), wordToWord16# (bMmAWord16X16 c 6#), wordToWord16# (bMmAWord16X16 c 7#), wordToWord16# (bMmAWord16X16 c 8#), wordToWord16# (bMmAWord16X16 c 9#), wordToWord16# (bMmAWord16X16 c 10#), wordToWord16# (bMmAWord16X16 c 11#), wordToWord16# (bMmAWord16X16 c 12#), wordToWord16# (bMmAWord16X16 c 13#), wordToWord16# (bMmAWord16X16 c 14#), wordToWord16# (bMmAWord16X16 c 15#) #)) (packWord16X16# (# wordToWord16# (bMmBWord16X16 c 0#), wordToWord16# (bMmBWord16X16 c 1#), wordToWord16# (bMmBWord16X16 c 2#), wordToWord16# (bMmBWord16X16 c 3#), wordToWord16# (bMmBWord16X16 c 4#), wordToWord16# (bMmBWord16X16 c 5#), wordToWord16# (bMmBWord16X16 c 6#), wordToWord16# (bMmBWord16X16 c 7#), wordToWord16# (bMmBWord16X16 c 8#), wordToWord16# (bMmBWord16X16 c 9#), wordToWord16# (bMmBWord16X16 c 10#), wordToWord16# (bMmBWord16X16 c 11#), wordToWord16# (bMmBWord16X16 c 12#), wordToWord16# (bMmBWord16X16 c 13#), wordToWord16# (bMmBWord16X16 c 14#), wordToWord16# (bMmBWord16X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word16ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word16ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word16ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word16ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word16ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word16ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word16ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word16ToWord# a14)) (timesWord# (int2Word# 16#) (word16ToWord# a15))))))))))))))))) }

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

{-# NOINLINE wMinWord32X8 #-}
wMinWord32X8 :: Int# -> Int# -> Int#
wMinWord32X8 c obs =
  case unpackWord32X8# (minWord32X8# (packWord32X8# (# wordToWord32# (bMmAWord32X8 c 0#), wordToWord32# (bMmAWord32X8 c 1#), wordToWord32# (bMmAWord32X8 c 2#), wordToWord32# (bMmAWord32X8 c 3#), wordToWord32# (bMmAWord32X8 c 4#), wordToWord32# (bMmAWord32X8 c 5#), wordToWord32# (bMmAWord32X8 c 6#), wordToWord32# (bMmAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bMmBWord32X8 c 0#), wordToWord32# (bMmBWord32X8 c 1#), wordToWord32# (bMmBWord32X8 c 2#), wordToWord32# (bMmBWord32X8 c 3#), wordToWord32# (bMmBWord32X8 c 4#), wordToWord32# (bMmBWord32X8 c 5#), wordToWord32# (bMmBWord32X8 c 6#), wordToWord32# (bMmBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word32ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word32ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word32ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word32ToWord# a6)) (timesWord# (int2Word# 8#) (word32ToWord# a7))))))))) }

{-# NOINLINE wMaxWord32X8 #-}
wMaxWord32X8 :: Int# -> Int# -> Int#
wMaxWord32X8 c obs =
  case unpackWord32X8# (maxWord32X8# (packWord32X8# (# wordToWord32# (bMmAWord32X8 c 0#), wordToWord32# (bMmAWord32X8 c 1#), wordToWord32# (bMmAWord32X8 c 2#), wordToWord32# (bMmAWord32X8 c 3#), wordToWord32# (bMmAWord32X8 c 4#), wordToWord32# (bMmAWord32X8 c 5#), wordToWord32# (bMmAWord32X8 c 6#), wordToWord32# (bMmAWord32X8 c 7#) #)) (packWord32X8# (# wordToWord32# (bMmBWord32X8 c 0#), wordToWord32# (bMmBWord32X8 c 1#), wordToWord32# (bMmBWord32X8 c 2#), wordToWord32# (bMmBWord32X8 c 3#), wordToWord32# (bMmBWord32X8 c 4#), wordToWord32# (bMmBWord32X8 c 5#), wordToWord32# (bMmBWord32X8 c 6#), wordToWord32# (bMmBWord32X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word32ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word32ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word32ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word32ToWord# a6)) (timesWord# (int2Word# 8#) (word32ToWord# a7))))))))) }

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

{-# NOINLINE wMinWord64X4 #-}
wMinWord64X4 :: Int# -> Int# -> Int#
wMinWord64X4 c obs =
  case unpackWord64X4# (minWord64X4# (packWord64X4# (# wordToWord64# (bMmAWord64X4 c 0#), wordToWord64# (bMmAWord64X4 c 1#), wordToWord64# (bMmAWord64X4 c 2#), wordToWord64# (bMmAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bMmBWord64X4 c 0#), wordToWord64# (bMmBWord64X4 c 1#), wordToWord64# (bMmBWord64X4 c 2#), wordToWord64# (bMmBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word64ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word64ToWord# a2)) (timesWord# (int2Word# 4#) (word64ToWord# a3))))) }

{-# NOINLINE wMaxWord64X4 #-}
wMaxWord64X4 :: Int# -> Int# -> Int#
wMaxWord64X4 c obs =
  case unpackWord64X4# (maxWord64X4# (packWord64X4# (# wordToWord64# (bMmAWord64X4 c 0#), wordToWord64# (bMmAWord64X4 c 1#), wordToWord64# (bMmAWord64X4 c 2#), wordToWord64# (bMmAWord64X4 c 3#) #)) (packWord64X4# (# wordToWord64# (bMmBWord64X4 c 0#), wordToWord64# (bMmBWord64X4 c 1#), wordToWord64# (bMmBWord64X4 c 2#), wordToWord64# (bMmBWord64X4 c 3#) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word64ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word64ToWord# a2)) (timesWord# (int2Word# 4#) (word64ToWord# a3))))) }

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

{-# NOINLINE wMinFloatX8 #-}
wMinFloatX8 :: Int# -> Int# -> Int#
wMinFloatX8 c obs =
  case unpackFloatX8# (minFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE wMaxFloatX8 #-}
wMaxFloatX8 :: Int# -> Int# -> Int#
wMaxFloatX8 c obs =
  case unpackFloatX8# (maxFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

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

{-# NOINLINE wMinDoubleX4 #-}
wMinDoubleX4 :: Int# -> Int# -> Int#
wMinDoubleX4 c obs =
  case unpackDoubleX4# (minDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE wMaxDoubleX4 #-}
wMaxDoubleX4 :: Int# -> Int# -> Int#
wMaxDoubleX4 c obs =
  case unpackDoubleX4# (maxDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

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

{-# NOINLINE wMinInt8X64 #-}
wMinInt8X64 :: Int# -> Int# -> Int#
wMinInt8X64 c obs =
  case unpackInt8X64# (minInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bMmAInt8X64 c 0#)), intToInt8# (word2Int# (bMmAInt8X64 c 1#)), intToInt8# (word2Int# (bMmAInt8X64 c 2#)), intToInt8# (word2Int# (bMmAInt8X64 c 3#)), intToInt8# (word2Int# (bMmAInt8X64 c 4#)), intToInt8# (word2Int# (bMmAInt8X64 c 5#)), intToInt8# (word2Int# (bMmAInt8X64 c 6#)), intToInt8# (word2Int# (bMmAInt8X64 c 7#)), intToInt8# (word2Int# (bMmAInt8X64 c 8#)), intToInt8# (word2Int# (bMmAInt8X64 c 9#)), intToInt8# (word2Int# (bMmAInt8X64 c 10#)), intToInt8# (word2Int# (bMmAInt8X64 c 11#)), intToInt8# (word2Int# (bMmAInt8X64 c 12#)), intToInt8# (word2Int# (bMmAInt8X64 c 13#)), intToInt8# (word2Int# (bMmAInt8X64 c 14#)), intToInt8# (word2Int# (bMmAInt8X64 c 15#)), intToInt8# (word2Int# (bMmAInt8X64 c 16#)), intToInt8# (word2Int# (bMmAInt8X64 c 17#)), intToInt8# (word2Int# (bMmAInt8X64 c 18#)), intToInt8# (word2Int# (bMmAInt8X64 c 19#)), intToInt8# (word2Int# (bMmAInt8X64 c 20#)), intToInt8# (word2Int# (bMmAInt8X64 c 21#)), intToInt8# (word2Int# (bMmAInt8X64 c 22#)), intToInt8# (word2Int# (bMmAInt8X64 c 23#)), intToInt8# (word2Int# (bMmAInt8X64 c 24#)), intToInt8# (word2Int# (bMmAInt8X64 c 25#)), intToInt8# (word2Int# (bMmAInt8X64 c 26#)), intToInt8# (word2Int# (bMmAInt8X64 c 27#)), intToInt8# (word2Int# (bMmAInt8X64 c 28#)), intToInt8# (word2Int# (bMmAInt8X64 c 29#)), intToInt8# (word2Int# (bMmAInt8X64 c 30#)), intToInt8# (word2Int# (bMmAInt8X64 c 31#)), intToInt8# (word2Int# (bMmAInt8X64 c 32#)), intToInt8# (word2Int# (bMmAInt8X64 c 33#)), intToInt8# (word2Int# (bMmAInt8X64 c 34#)), intToInt8# (word2Int# (bMmAInt8X64 c 35#)), intToInt8# (word2Int# (bMmAInt8X64 c 36#)), intToInt8# (word2Int# (bMmAInt8X64 c 37#)), intToInt8# (word2Int# (bMmAInt8X64 c 38#)), intToInt8# (word2Int# (bMmAInt8X64 c 39#)), intToInt8# (word2Int# (bMmAInt8X64 c 40#)), intToInt8# (word2Int# (bMmAInt8X64 c 41#)), intToInt8# (word2Int# (bMmAInt8X64 c 42#)), intToInt8# (word2Int# (bMmAInt8X64 c 43#)), intToInt8# (word2Int# (bMmAInt8X64 c 44#)), intToInt8# (word2Int# (bMmAInt8X64 c 45#)), intToInt8# (word2Int# (bMmAInt8X64 c 46#)), intToInt8# (word2Int# (bMmAInt8X64 c 47#)), intToInt8# (word2Int# (bMmAInt8X64 c 48#)), intToInt8# (word2Int# (bMmAInt8X64 c 49#)), intToInt8# (word2Int# (bMmAInt8X64 c 50#)), intToInt8# (word2Int# (bMmAInt8X64 c 51#)), intToInt8# (word2Int# (bMmAInt8X64 c 52#)), intToInt8# (word2Int# (bMmAInt8X64 c 53#)), intToInt8# (word2Int# (bMmAInt8X64 c 54#)), intToInt8# (word2Int# (bMmAInt8X64 c 55#)), intToInt8# (word2Int# (bMmAInt8X64 c 56#)), intToInt8# (word2Int# (bMmAInt8X64 c 57#)), intToInt8# (word2Int# (bMmAInt8X64 c 58#)), intToInt8# (word2Int# (bMmAInt8X64 c 59#)), intToInt8# (word2Int# (bMmAInt8X64 c 60#)), intToInt8# (word2Int# (bMmAInt8X64 c 61#)), intToInt8# (word2Int# (bMmAInt8X64 c 62#)), intToInt8# (word2Int# (bMmAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bMmBInt8X64 c 0#)), intToInt8# (word2Int# (bMmBInt8X64 c 1#)), intToInt8# (word2Int# (bMmBInt8X64 c 2#)), intToInt8# (word2Int# (bMmBInt8X64 c 3#)), intToInt8# (word2Int# (bMmBInt8X64 c 4#)), intToInt8# (word2Int# (bMmBInt8X64 c 5#)), intToInt8# (word2Int# (bMmBInt8X64 c 6#)), intToInt8# (word2Int# (bMmBInt8X64 c 7#)), intToInt8# (word2Int# (bMmBInt8X64 c 8#)), intToInt8# (word2Int# (bMmBInt8X64 c 9#)), intToInt8# (word2Int# (bMmBInt8X64 c 10#)), intToInt8# (word2Int# (bMmBInt8X64 c 11#)), intToInt8# (word2Int# (bMmBInt8X64 c 12#)), intToInt8# (word2Int# (bMmBInt8X64 c 13#)), intToInt8# (word2Int# (bMmBInt8X64 c 14#)), intToInt8# (word2Int# (bMmBInt8X64 c 15#)), intToInt8# (word2Int# (bMmBInt8X64 c 16#)), intToInt8# (word2Int# (bMmBInt8X64 c 17#)), intToInt8# (word2Int# (bMmBInt8X64 c 18#)), intToInt8# (word2Int# (bMmBInt8X64 c 19#)), intToInt8# (word2Int# (bMmBInt8X64 c 20#)), intToInt8# (word2Int# (bMmBInt8X64 c 21#)), intToInt8# (word2Int# (bMmBInt8X64 c 22#)), intToInt8# (word2Int# (bMmBInt8X64 c 23#)), intToInt8# (word2Int# (bMmBInt8X64 c 24#)), intToInt8# (word2Int# (bMmBInt8X64 c 25#)), intToInt8# (word2Int# (bMmBInt8X64 c 26#)), intToInt8# (word2Int# (bMmBInt8X64 c 27#)), intToInt8# (word2Int# (bMmBInt8X64 c 28#)), intToInt8# (word2Int# (bMmBInt8X64 c 29#)), intToInt8# (word2Int# (bMmBInt8X64 c 30#)), intToInt8# (word2Int# (bMmBInt8X64 c 31#)), intToInt8# (word2Int# (bMmBInt8X64 c 32#)), intToInt8# (word2Int# (bMmBInt8X64 c 33#)), intToInt8# (word2Int# (bMmBInt8X64 c 34#)), intToInt8# (word2Int# (bMmBInt8X64 c 35#)), intToInt8# (word2Int# (bMmBInt8X64 c 36#)), intToInt8# (word2Int# (bMmBInt8X64 c 37#)), intToInt8# (word2Int# (bMmBInt8X64 c 38#)), intToInt8# (word2Int# (bMmBInt8X64 c 39#)), intToInt8# (word2Int# (bMmBInt8X64 c 40#)), intToInt8# (word2Int# (bMmBInt8X64 c 41#)), intToInt8# (word2Int# (bMmBInt8X64 c 42#)), intToInt8# (word2Int# (bMmBInt8X64 c 43#)), intToInt8# (word2Int# (bMmBInt8X64 c 44#)), intToInt8# (word2Int# (bMmBInt8X64 c 45#)), intToInt8# (word2Int# (bMmBInt8X64 c 46#)), intToInt8# (word2Int# (bMmBInt8X64 c 47#)), intToInt8# (word2Int# (bMmBInt8X64 c 48#)), intToInt8# (word2Int# (bMmBInt8X64 c 49#)), intToInt8# (word2Int# (bMmBInt8X64 c 50#)), intToInt8# (word2Int# (bMmBInt8X64 c 51#)), intToInt8# (word2Int# (bMmBInt8X64 c 52#)), intToInt8# (word2Int# (bMmBInt8X64 c 53#)), intToInt8# (word2Int# (bMmBInt8X64 c 54#)), intToInt8# (word2Int# (bMmBInt8X64 c 55#)), intToInt8# (word2Int# (bMmBInt8X64 c 56#)), intToInt8# (word2Int# (bMmBInt8X64 c 57#)), intToInt8# (word2Int# (bMmBInt8X64 c 58#)), intToInt8# (word2Int# (bMmBInt8X64 c 59#)), intToInt8# (word2Int# (bMmBInt8X64 c 60#)), intToInt8# (word2Int# (bMmBInt8X64 c 61#)), intToInt8# (word2Int# (bMmBInt8X64 c 62#)), intToInt8# (word2Int# (bMmBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int8ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int8ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int8ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int8ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int8ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int8ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int8ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int8ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int8ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int8ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int8ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int8ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int8ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int8ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int8ToInt# a30))) (plusWord# (timesWord# (int2Word# 32#) (int2Word# (int8ToInt# a31))) (plusWord# (timesWord# (int2Word# 33#) (int2Word# (int8ToInt# a32))) (plusWord# (timesWord# (int2Word# 34#) (int2Word# (int8ToInt# a33))) (plusWord# (timesWord# (int2Word# 35#) (int2Word# (int8ToInt# a34))) (plusWord# (timesWord# (int2Word# 36#) (int2Word# (int8ToInt# a35))) (plusWord# (timesWord# (int2Word# 37#) (int2Word# (int8ToInt# a36))) (plusWord# (timesWord# (int2Word# 38#) (int2Word# (int8ToInt# a37))) (plusWord# (timesWord# (int2Word# 39#) (int2Word# (int8ToInt# a38))) (plusWord# (timesWord# (int2Word# 40#) (int2Word# (int8ToInt# a39))) (plusWord# (timesWord# (int2Word# 41#) (int2Word# (int8ToInt# a40))) (plusWord# (timesWord# (int2Word# 42#) (int2Word# (int8ToInt# a41))) (plusWord# (timesWord# (int2Word# 43#) (int2Word# (int8ToInt# a42))) (plusWord# (timesWord# (int2Word# 44#) (int2Word# (int8ToInt# a43))) (plusWord# (timesWord# (int2Word# 45#) (int2Word# (int8ToInt# a44))) (plusWord# (timesWord# (int2Word# 46#) (int2Word# (int8ToInt# a45))) (plusWord# (timesWord# (int2Word# 47#) (int2Word# (int8ToInt# a46))) (plusWord# (timesWord# (int2Word# 48#) (int2Word# (int8ToInt# a47))) (plusWord# (timesWord# (int2Word# 49#) (int2Word# (int8ToInt# a48))) (plusWord# (timesWord# (int2Word# 50#) (int2Word# (int8ToInt# a49))) (plusWord# (timesWord# (int2Word# 51#) (int2Word# (int8ToInt# a50))) (plusWord# (timesWord# (int2Word# 52#) (int2Word# (int8ToInt# a51))) (plusWord# (timesWord# (int2Word# 53#) (int2Word# (int8ToInt# a52))) (plusWord# (timesWord# (int2Word# 54#) (int2Word# (int8ToInt# a53))) (plusWord# (timesWord# (int2Word# 55#) (int2Word# (int8ToInt# a54))) (plusWord# (timesWord# (int2Word# 56#) (int2Word# (int8ToInt# a55))) (plusWord# (timesWord# (int2Word# 57#) (int2Word# (int8ToInt# a56))) (plusWord# (timesWord# (int2Word# 58#) (int2Word# (int8ToInt# a57))) (plusWord# (timesWord# (int2Word# 59#) (int2Word# (int8ToInt# a58))) (plusWord# (timesWord# (int2Word# 60#) (int2Word# (int8ToInt# a59))) (plusWord# (timesWord# (int2Word# 61#) (int2Word# (int8ToInt# a60))) (plusWord# (timesWord# (int2Word# 62#) (int2Word# (int8ToInt# a61))) (plusWord# (timesWord# (int2Word# 63#) (int2Word# (int8ToInt# a62))) (timesWord# (int2Word# 64#) (int2Word# (int8ToInt# a63)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxInt8X64 #-}
wMaxInt8X64 :: Int# -> Int# -> Int#
wMaxInt8X64 c obs =
  case unpackInt8X64# (maxInt8X64# (packInt8X64# (# intToInt8# (word2Int# (bMmAInt8X64 c 0#)), intToInt8# (word2Int# (bMmAInt8X64 c 1#)), intToInt8# (word2Int# (bMmAInt8X64 c 2#)), intToInt8# (word2Int# (bMmAInt8X64 c 3#)), intToInt8# (word2Int# (bMmAInt8X64 c 4#)), intToInt8# (word2Int# (bMmAInt8X64 c 5#)), intToInt8# (word2Int# (bMmAInt8X64 c 6#)), intToInt8# (word2Int# (bMmAInt8X64 c 7#)), intToInt8# (word2Int# (bMmAInt8X64 c 8#)), intToInt8# (word2Int# (bMmAInt8X64 c 9#)), intToInt8# (word2Int# (bMmAInt8X64 c 10#)), intToInt8# (word2Int# (bMmAInt8X64 c 11#)), intToInt8# (word2Int# (bMmAInt8X64 c 12#)), intToInt8# (word2Int# (bMmAInt8X64 c 13#)), intToInt8# (word2Int# (bMmAInt8X64 c 14#)), intToInt8# (word2Int# (bMmAInt8X64 c 15#)), intToInt8# (word2Int# (bMmAInt8X64 c 16#)), intToInt8# (word2Int# (bMmAInt8X64 c 17#)), intToInt8# (word2Int# (bMmAInt8X64 c 18#)), intToInt8# (word2Int# (bMmAInt8X64 c 19#)), intToInt8# (word2Int# (bMmAInt8X64 c 20#)), intToInt8# (word2Int# (bMmAInt8X64 c 21#)), intToInt8# (word2Int# (bMmAInt8X64 c 22#)), intToInt8# (word2Int# (bMmAInt8X64 c 23#)), intToInt8# (word2Int# (bMmAInt8X64 c 24#)), intToInt8# (word2Int# (bMmAInt8X64 c 25#)), intToInt8# (word2Int# (bMmAInt8X64 c 26#)), intToInt8# (word2Int# (bMmAInt8X64 c 27#)), intToInt8# (word2Int# (bMmAInt8X64 c 28#)), intToInt8# (word2Int# (bMmAInt8X64 c 29#)), intToInt8# (word2Int# (bMmAInt8X64 c 30#)), intToInt8# (word2Int# (bMmAInt8X64 c 31#)), intToInt8# (word2Int# (bMmAInt8X64 c 32#)), intToInt8# (word2Int# (bMmAInt8X64 c 33#)), intToInt8# (word2Int# (bMmAInt8X64 c 34#)), intToInt8# (word2Int# (bMmAInt8X64 c 35#)), intToInt8# (word2Int# (bMmAInt8X64 c 36#)), intToInt8# (word2Int# (bMmAInt8X64 c 37#)), intToInt8# (word2Int# (bMmAInt8X64 c 38#)), intToInt8# (word2Int# (bMmAInt8X64 c 39#)), intToInt8# (word2Int# (bMmAInt8X64 c 40#)), intToInt8# (word2Int# (bMmAInt8X64 c 41#)), intToInt8# (word2Int# (bMmAInt8X64 c 42#)), intToInt8# (word2Int# (bMmAInt8X64 c 43#)), intToInt8# (word2Int# (bMmAInt8X64 c 44#)), intToInt8# (word2Int# (bMmAInt8X64 c 45#)), intToInt8# (word2Int# (bMmAInt8X64 c 46#)), intToInt8# (word2Int# (bMmAInt8X64 c 47#)), intToInt8# (word2Int# (bMmAInt8X64 c 48#)), intToInt8# (word2Int# (bMmAInt8X64 c 49#)), intToInt8# (word2Int# (bMmAInt8X64 c 50#)), intToInt8# (word2Int# (bMmAInt8X64 c 51#)), intToInt8# (word2Int# (bMmAInt8X64 c 52#)), intToInt8# (word2Int# (bMmAInt8X64 c 53#)), intToInt8# (word2Int# (bMmAInt8X64 c 54#)), intToInt8# (word2Int# (bMmAInt8X64 c 55#)), intToInt8# (word2Int# (bMmAInt8X64 c 56#)), intToInt8# (word2Int# (bMmAInt8X64 c 57#)), intToInt8# (word2Int# (bMmAInt8X64 c 58#)), intToInt8# (word2Int# (bMmAInt8X64 c 59#)), intToInt8# (word2Int# (bMmAInt8X64 c 60#)), intToInt8# (word2Int# (bMmAInt8X64 c 61#)), intToInt8# (word2Int# (bMmAInt8X64 c 62#)), intToInt8# (word2Int# (bMmAInt8X64 c 63#)) #)) (packInt8X64# (# intToInt8# (word2Int# (bMmBInt8X64 c 0#)), intToInt8# (word2Int# (bMmBInt8X64 c 1#)), intToInt8# (word2Int# (bMmBInt8X64 c 2#)), intToInt8# (word2Int# (bMmBInt8X64 c 3#)), intToInt8# (word2Int# (bMmBInt8X64 c 4#)), intToInt8# (word2Int# (bMmBInt8X64 c 5#)), intToInt8# (word2Int# (bMmBInt8X64 c 6#)), intToInt8# (word2Int# (bMmBInt8X64 c 7#)), intToInt8# (word2Int# (bMmBInt8X64 c 8#)), intToInt8# (word2Int# (bMmBInt8X64 c 9#)), intToInt8# (word2Int# (bMmBInt8X64 c 10#)), intToInt8# (word2Int# (bMmBInt8X64 c 11#)), intToInt8# (word2Int# (bMmBInt8X64 c 12#)), intToInt8# (word2Int# (bMmBInt8X64 c 13#)), intToInt8# (word2Int# (bMmBInt8X64 c 14#)), intToInt8# (word2Int# (bMmBInt8X64 c 15#)), intToInt8# (word2Int# (bMmBInt8X64 c 16#)), intToInt8# (word2Int# (bMmBInt8X64 c 17#)), intToInt8# (word2Int# (bMmBInt8X64 c 18#)), intToInt8# (word2Int# (bMmBInt8X64 c 19#)), intToInt8# (word2Int# (bMmBInt8X64 c 20#)), intToInt8# (word2Int# (bMmBInt8X64 c 21#)), intToInt8# (word2Int# (bMmBInt8X64 c 22#)), intToInt8# (word2Int# (bMmBInt8X64 c 23#)), intToInt8# (word2Int# (bMmBInt8X64 c 24#)), intToInt8# (word2Int# (bMmBInt8X64 c 25#)), intToInt8# (word2Int# (bMmBInt8X64 c 26#)), intToInt8# (word2Int# (bMmBInt8X64 c 27#)), intToInt8# (word2Int# (bMmBInt8X64 c 28#)), intToInt8# (word2Int# (bMmBInt8X64 c 29#)), intToInt8# (word2Int# (bMmBInt8X64 c 30#)), intToInt8# (word2Int# (bMmBInt8X64 c 31#)), intToInt8# (word2Int# (bMmBInt8X64 c 32#)), intToInt8# (word2Int# (bMmBInt8X64 c 33#)), intToInt8# (word2Int# (bMmBInt8X64 c 34#)), intToInt8# (word2Int# (bMmBInt8X64 c 35#)), intToInt8# (word2Int# (bMmBInt8X64 c 36#)), intToInt8# (word2Int# (bMmBInt8X64 c 37#)), intToInt8# (word2Int# (bMmBInt8X64 c 38#)), intToInt8# (word2Int# (bMmBInt8X64 c 39#)), intToInt8# (word2Int# (bMmBInt8X64 c 40#)), intToInt8# (word2Int# (bMmBInt8X64 c 41#)), intToInt8# (word2Int# (bMmBInt8X64 c 42#)), intToInt8# (word2Int# (bMmBInt8X64 c 43#)), intToInt8# (word2Int# (bMmBInt8X64 c 44#)), intToInt8# (word2Int# (bMmBInt8X64 c 45#)), intToInt8# (word2Int# (bMmBInt8X64 c 46#)), intToInt8# (word2Int# (bMmBInt8X64 c 47#)), intToInt8# (word2Int# (bMmBInt8X64 c 48#)), intToInt8# (word2Int# (bMmBInt8X64 c 49#)), intToInt8# (word2Int# (bMmBInt8X64 c 50#)), intToInt8# (word2Int# (bMmBInt8X64 c 51#)), intToInt8# (word2Int# (bMmBInt8X64 c 52#)), intToInt8# (word2Int# (bMmBInt8X64 c 53#)), intToInt8# (word2Int# (bMmBInt8X64 c 54#)), intToInt8# (word2Int# (bMmBInt8X64 c 55#)), intToInt8# (word2Int# (bMmBInt8X64 c 56#)), intToInt8# (word2Int# (bMmBInt8X64 c 57#)), intToInt8# (word2Int# (bMmBInt8X64 c 58#)), intToInt8# (word2Int# (bMmBInt8X64 c 59#)), intToInt8# (word2Int# (bMmBInt8X64 c 60#)), intToInt8# (word2Int# (bMmBInt8X64 c 61#)), intToInt8# (word2Int# (bMmBInt8X64 c 62#)), intToInt8# (word2Int# (bMmBInt8X64 c 63#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int8ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int8ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int8ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int8ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int8ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int8ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int8ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int8ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int8ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int8ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int8ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int8ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int8ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int8ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int8ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int8ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int8ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int8ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int8ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int8ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int8ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int8ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int8ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int8ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int8ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int8ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int8ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int8ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int8ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int8ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int8ToInt# a30))) (plusWord# (timesWord# (int2Word# 32#) (int2Word# (int8ToInt# a31))) (plusWord# (timesWord# (int2Word# 33#) (int2Word# (int8ToInt# a32))) (plusWord# (timesWord# (int2Word# 34#) (int2Word# (int8ToInt# a33))) (plusWord# (timesWord# (int2Word# 35#) (int2Word# (int8ToInt# a34))) (plusWord# (timesWord# (int2Word# 36#) (int2Word# (int8ToInt# a35))) (plusWord# (timesWord# (int2Word# 37#) (int2Word# (int8ToInt# a36))) (plusWord# (timesWord# (int2Word# 38#) (int2Word# (int8ToInt# a37))) (plusWord# (timesWord# (int2Word# 39#) (int2Word# (int8ToInt# a38))) (plusWord# (timesWord# (int2Word# 40#) (int2Word# (int8ToInt# a39))) (plusWord# (timesWord# (int2Word# 41#) (int2Word# (int8ToInt# a40))) (plusWord# (timesWord# (int2Word# 42#) (int2Word# (int8ToInt# a41))) (plusWord# (timesWord# (int2Word# 43#) (int2Word# (int8ToInt# a42))) (plusWord# (timesWord# (int2Word# 44#) (int2Word# (int8ToInt# a43))) (plusWord# (timesWord# (int2Word# 45#) (int2Word# (int8ToInt# a44))) (plusWord# (timesWord# (int2Word# 46#) (int2Word# (int8ToInt# a45))) (plusWord# (timesWord# (int2Word# 47#) (int2Word# (int8ToInt# a46))) (plusWord# (timesWord# (int2Word# 48#) (int2Word# (int8ToInt# a47))) (plusWord# (timesWord# (int2Word# 49#) (int2Word# (int8ToInt# a48))) (plusWord# (timesWord# (int2Word# 50#) (int2Word# (int8ToInt# a49))) (plusWord# (timesWord# (int2Word# 51#) (int2Word# (int8ToInt# a50))) (plusWord# (timesWord# (int2Word# 52#) (int2Word# (int8ToInt# a51))) (plusWord# (timesWord# (int2Word# 53#) (int2Word# (int8ToInt# a52))) (plusWord# (timesWord# (int2Word# 54#) (int2Word# (int8ToInt# a53))) (plusWord# (timesWord# (int2Word# 55#) (int2Word# (int8ToInt# a54))) (plusWord# (timesWord# (int2Word# 56#) (int2Word# (int8ToInt# a55))) (plusWord# (timesWord# (int2Word# 57#) (int2Word# (int8ToInt# a56))) (plusWord# (timesWord# (int2Word# 58#) (int2Word# (int8ToInt# a57))) (plusWord# (timesWord# (int2Word# 59#) (int2Word# (int8ToInt# a58))) (plusWord# (timesWord# (int2Word# 60#) (int2Word# (int8ToInt# a59))) (plusWord# (timesWord# (int2Word# 61#) (int2Word# (int8ToInt# a60))) (plusWord# (timesWord# (int2Word# 62#) (int2Word# (int8ToInt# a61))) (plusWord# (timesWord# (int2Word# 63#) (int2Word# (int8ToInt# a62))) (timesWord# (int2Word# 64#) (int2Word# (int8ToInt# a63)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinInt16X32 #-}
wMinInt16X32 :: Int# -> Int# -> Int#
wMinInt16X32 c obs =
  case unpackInt16X32# (minInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bMmAInt16X32 c 0#)), intToInt16# (word2Int# (bMmAInt16X32 c 1#)), intToInt16# (word2Int# (bMmAInt16X32 c 2#)), intToInt16# (word2Int# (bMmAInt16X32 c 3#)), intToInt16# (word2Int# (bMmAInt16X32 c 4#)), intToInt16# (word2Int# (bMmAInt16X32 c 5#)), intToInt16# (word2Int# (bMmAInt16X32 c 6#)), intToInt16# (word2Int# (bMmAInt16X32 c 7#)), intToInt16# (word2Int# (bMmAInt16X32 c 8#)), intToInt16# (word2Int# (bMmAInt16X32 c 9#)), intToInt16# (word2Int# (bMmAInt16X32 c 10#)), intToInt16# (word2Int# (bMmAInt16X32 c 11#)), intToInt16# (word2Int# (bMmAInt16X32 c 12#)), intToInt16# (word2Int# (bMmAInt16X32 c 13#)), intToInt16# (word2Int# (bMmAInt16X32 c 14#)), intToInt16# (word2Int# (bMmAInt16X32 c 15#)), intToInt16# (word2Int# (bMmAInt16X32 c 16#)), intToInt16# (word2Int# (bMmAInt16X32 c 17#)), intToInt16# (word2Int# (bMmAInt16X32 c 18#)), intToInt16# (word2Int# (bMmAInt16X32 c 19#)), intToInt16# (word2Int# (bMmAInt16X32 c 20#)), intToInt16# (word2Int# (bMmAInt16X32 c 21#)), intToInt16# (word2Int# (bMmAInt16X32 c 22#)), intToInt16# (word2Int# (bMmAInt16X32 c 23#)), intToInt16# (word2Int# (bMmAInt16X32 c 24#)), intToInt16# (word2Int# (bMmAInt16X32 c 25#)), intToInt16# (word2Int# (bMmAInt16X32 c 26#)), intToInt16# (word2Int# (bMmAInt16X32 c 27#)), intToInt16# (word2Int# (bMmAInt16X32 c 28#)), intToInt16# (word2Int# (bMmAInt16X32 c 29#)), intToInt16# (word2Int# (bMmAInt16X32 c 30#)), intToInt16# (word2Int# (bMmAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bMmBInt16X32 c 0#)), intToInt16# (word2Int# (bMmBInt16X32 c 1#)), intToInt16# (word2Int# (bMmBInt16X32 c 2#)), intToInt16# (word2Int# (bMmBInt16X32 c 3#)), intToInt16# (word2Int# (bMmBInt16X32 c 4#)), intToInt16# (word2Int# (bMmBInt16X32 c 5#)), intToInt16# (word2Int# (bMmBInt16X32 c 6#)), intToInt16# (word2Int# (bMmBInt16X32 c 7#)), intToInt16# (word2Int# (bMmBInt16X32 c 8#)), intToInt16# (word2Int# (bMmBInt16X32 c 9#)), intToInt16# (word2Int# (bMmBInt16X32 c 10#)), intToInt16# (word2Int# (bMmBInt16X32 c 11#)), intToInt16# (word2Int# (bMmBInt16X32 c 12#)), intToInt16# (word2Int# (bMmBInt16X32 c 13#)), intToInt16# (word2Int# (bMmBInt16X32 c 14#)), intToInt16# (word2Int# (bMmBInt16X32 c 15#)), intToInt16# (word2Int# (bMmBInt16X32 c 16#)), intToInt16# (word2Int# (bMmBInt16X32 c 17#)), intToInt16# (word2Int# (bMmBInt16X32 c 18#)), intToInt16# (word2Int# (bMmBInt16X32 c 19#)), intToInt16# (word2Int# (bMmBInt16X32 c 20#)), intToInt16# (word2Int# (bMmBInt16X32 c 21#)), intToInt16# (word2Int# (bMmBInt16X32 c 22#)), intToInt16# (word2Int# (bMmBInt16X32 c 23#)), intToInt16# (word2Int# (bMmBInt16X32 c 24#)), intToInt16# (word2Int# (bMmBInt16X32 c 25#)), intToInt16# (word2Int# (bMmBInt16X32 c 26#)), intToInt16# (word2Int# (bMmBInt16X32 c 27#)), intToInt16# (word2Int# (bMmBInt16X32 c 28#)), intToInt16# (word2Int# (bMmBInt16X32 c 29#)), intToInt16# (word2Int# (bMmBInt16X32 c 30#)), intToInt16# (word2Int# (bMmBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int16ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int16ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int16ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int16ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int16ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int16ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int16ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int16ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int16ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int16ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int16ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int16ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int16ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int16ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int16ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int16ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int16ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int16ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int16ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int16ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int16ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int16ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int16ToInt# a30))) (timesWord# (int2Word# 32#) (int2Word# (int16ToInt# a31)))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxInt16X32 #-}
wMaxInt16X32 :: Int# -> Int# -> Int#
wMaxInt16X32 c obs =
  case unpackInt16X32# (maxInt16X32# (packInt16X32# (# intToInt16# (word2Int# (bMmAInt16X32 c 0#)), intToInt16# (word2Int# (bMmAInt16X32 c 1#)), intToInt16# (word2Int# (bMmAInt16X32 c 2#)), intToInt16# (word2Int# (bMmAInt16X32 c 3#)), intToInt16# (word2Int# (bMmAInt16X32 c 4#)), intToInt16# (word2Int# (bMmAInt16X32 c 5#)), intToInt16# (word2Int# (bMmAInt16X32 c 6#)), intToInt16# (word2Int# (bMmAInt16X32 c 7#)), intToInt16# (word2Int# (bMmAInt16X32 c 8#)), intToInt16# (word2Int# (bMmAInt16X32 c 9#)), intToInt16# (word2Int# (bMmAInt16X32 c 10#)), intToInt16# (word2Int# (bMmAInt16X32 c 11#)), intToInt16# (word2Int# (bMmAInt16X32 c 12#)), intToInt16# (word2Int# (bMmAInt16X32 c 13#)), intToInt16# (word2Int# (bMmAInt16X32 c 14#)), intToInt16# (word2Int# (bMmAInt16X32 c 15#)), intToInt16# (word2Int# (bMmAInt16X32 c 16#)), intToInt16# (word2Int# (bMmAInt16X32 c 17#)), intToInt16# (word2Int# (bMmAInt16X32 c 18#)), intToInt16# (word2Int# (bMmAInt16X32 c 19#)), intToInt16# (word2Int# (bMmAInt16X32 c 20#)), intToInt16# (word2Int# (bMmAInt16X32 c 21#)), intToInt16# (word2Int# (bMmAInt16X32 c 22#)), intToInt16# (word2Int# (bMmAInt16X32 c 23#)), intToInt16# (word2Int# (bMmAInt16X32 c 24#)), intToInt16# (word2Int# (bMmAInt16X32 c 25#)), intToInt16# (word2Int# (bMmAInt16X32 c 26#)), intToInt16# (word2Int# (bMmAInt16X32 c 27#)), intToInt16# (word2Int# (bMmAInt16X32 c 28#)), intToInt16# (word2Int# (bMmAInt16X32 c 29#)), intToInt16# (word2Int# (bMmAInt16X32 c 30#)), intToInt16# (word2Int# (bMmAInt16X32 c 31#)) #)) (packInt16X32# (# intToInt16# (word2Int# (bMmBInt16X32 c 0#)), intToInt16# (word2Int# (bMmBInt16X32 c 1#)), intToInt16# (word2Int# (bMmBInt16X32 c 2#)), intToInt16# (word2Int# (bMmBInt16X32 c 3#)), intToInt16# (word2Int# (bMmBInt16X32 c 4#)), intToInt16# (word2Int# (bMmBInt16X32 c 5#)), intToInt16# (word2Int# (bMmBInt16X32 c 6#)), intToInt16# (word2Int# (bMmBInt16X32 c 7#)), intToInt16# (word2Int# (bMmBInt16X32 c 8#)), intToInt16# (word2Int# (bMmBInt16X32 c 9#)), intToInt16# (word2Int# (bMmBInt16X32 c 10#)), intToInt16# (word2Int# (bMmBInt16X32 c 11#)), intToInt16# (word2Int# (bMmBInt16X32 c 12#)), intToInt16# (word2Int# (bMmBInt16X32 c 13#)), intToInt16# (word2Int# (bMmBInt16X32 c 14#)), intToInt16# (word2Int# (bMmBInt16X32 c 15#)), intToInt16# (word2Int# (bMmBInt16X32 c 16#)), intToInt16# (word2Int# (bMmBInt16X32 c 17#)), intToInt16# (word2Int# (bMmBInt16X32 c 18#)), intToInt16# (word2Int# (bMmBInt16X32 c 19#)), intToInt16# (word2Int# (bMmBInt16X32 c 20#)), intToInt16# (word2Int# (bMmBInt16X32 c 21#)), intToInt16# (word2Int# (bMmBInt16X32 c 22#)), intToInt16# (word2Int# (bMmBInt16X32 c 23#)), intToInt16# (word2Int# (bMmBInt16X32 c 24#)), intToInt16# (word2Int# (bMmBInt16X32 c 25#)), intToInt16# (word2Int# (bMmBInt16X32 c 26#)), intToInt16# (word2Int# (bMmBInt16X32 c 27#)), intToInt16# (word2Int# (bMmBInt16X32 c 28#)), intToInt16# (word2Int# (bMmBInt16X32 c 29#)), intToInt16# (word2Int# (bMmBInt16X32 c 30#)), intToInt16# (word2Int# (bMmBInt16X32 c 31#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int16ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int16ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int16ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int16ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int16ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int16ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int16ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int16ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int16ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int16ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int16ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int16ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int16ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int16ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int16ToInt# a14))) (plusWord# (timesWord# (int2Word# 16#) (int2Word# (int16ToInt# a15))) (plusWord# (timesWord# (int2Word# 17#) (int2Word# (int16ToInt# a16))) (plusWord# (timesWord# (int2Word# 18#) (int2Word# (int16ToInt# a17))) (plusWord# (timesWord# (int2Word# 19#) (int2Word# (int16ToInt# a18))) (plusWord# (timesWord# (int2Word# 20#) (int2Word# (int16ToInt# a19))) (plusWord# (timesWord# (int2Word# 21#) (int2Word# (int16ToInt# a20))) (plusWord# (timesWord# (int2Word# 22#) (int2Word# (int16ToInt# a21))) (plusWord# (timesWord# (int2Word# 23#) (int2Word# (int16ToInt# a22))) (plusWord# (timesWord# (int2Word# 24#) (int2Word# (int16ToInt# a23))) (plusWord# (timesWord# (int2Word# 25#) (int2Word# (int16ToInt# a24))) (plusWord# (timesWord# (int2Word# 26#) (int2Word# (int16ToInt# a25))) (plusWord# (timesWord# (int2Word# 27#) (int2Word# (int16ToInt# a26))) (plusWord# (timesWord# (int2Word# 28#) (int2Word# (int16ToInt# a27))) (plusWord# (timesWord# (int2Word# 29#) (int2Word# (int16ToInt# a28))) (plusWord# (timesWord# (int2Word# 30#) (int2Word# (int16ToInt# a29))) (plusWord# (timesWord# (int2Word# 31#) (int2Word# (int16ToInt# a30))) (timesWord# (int2Word# 32#) (int2Word# (int16ToInt# a31)))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinInt32X16 #-}
wMinInt32X16 :: Int# -> Int# -> Int#
wMinInt32X16 c obs =
  case unpackInt32X16# (minInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bMmAInt32X16 c 0#)), intToInt32# (word2Int# (bMmAInt32X16 c 1#)), intToInt32# (word2Int# (bMmAInt32X16 c 2#)), intToInt32# (word2Int# (bMmAInt32X16 c 3#)), intToInt32# (word2Int# (bMmAInt32X16 c 4#)), intToInt32# (word2Int# (bMmAInt32X16 c 5#)), intToInt32# (word2Int# (bMmAInt32X16 c 6#)), intToInt32# (word2Int# (bMmAInt32X16 c 7#)), intToInt32# (word2Int# (bMmAInt32X16 c 8#)), intToInt32# (word2Int# (bMmAInt32X16 c 9#)), intToInt32# (word2Int# (bMmAInt32X16 c 10#)), intToInt32# (word2Int# (bMmAInt32X16 c 11#)), intToInt32# (word2Int# (bMmAInt32X16 c 12#)), intToInt32# (word2Int# (bMmAInt32X16 c 13#)), intToInt32# (word2Int# (bMmAInt32X16 c 14#)), intToInt32# (word2Int# (bMmAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bMmBInt32X16 c 0#)), intToInt32# (word2Int# (bMmBInt32X16 c 1#)), intToInt32# (word2Int# (bMmBInt32X16 c 2#)), intToInt32# (word2Int# (bMmBInt32X16 c 3#)), intToInt32# (word2Int# (bMmBInt32X16 c 4#)), intToInt32# (word2Int# (bMmBInt32X16 c 5#)), intToInt32# (word2Int# (bMmBInt32X16 c 6#)), intToInt32# (word2Int# (bMmBInt32X16 c 7#)), intToInt32# (word2Int# (bMmBInt32X16 c 8#)), intToInt32# (word2Int# (bMmBInt32X16 c 9#)), intToInt32# (word2Int# (bMmBInt32X16 c 10#)), intToInt32# (word2Int# (bMmBInt32X16 c 11#)), intToInt32# (word2Int# (bMmBInt32X16 c 12#)), intToInt32# (word2Int# (bMmBInt32X16 c 13#)), intToInt32# (word2Int# (bMmBInt32X16 c 14#)), intToInt32# (word2Int# (bMmBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int32ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int32ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int32ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int32ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int32ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int32ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int32ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int32ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int32ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int32ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int32ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int32ToInt# a15)))))))))))))))))) }

{-# NOINLINE wMaxInt32X16 #-}
wMaxInt32X16 :: Int# -> Int# -> Int#
wMaxInt32X16 c obs =
  case unpackInt32X16# (maxInt32X16# (packInt32X16# (# intToInt32# (word2Int# (bMmAInt32X16 c 0#)), intToInt32# (word2Int# (bMmAInt32X16 c 1#)), intToInt32# (word2Int# (bMmAInt32X16 c 2#)), intToInt32# (word2Int# (bMmAInt32X16 c 3#)), intToInt32# (word2Int# (bMmAInt32X16 c 4#)), intToInt32# (word2Int# (bMmAInt32X16 c 5#)), intToInt32# (word2Int# (bMmAInt32X16 c 6#)), intToInt32# (word2Int# (bMmAInt32X16 c 7#)), intToInt32# (word2Int# (bMmAInt32X16 c 8#)), intToInt32# (word2Int# (bMmAInt32X16 c 9#)), intToInt32# (word2Int# (bMmAInt32X16 c 10#)), intToInt32# (word2Int# (bMmAInt32X16 c 11#)), intToInt32# (word2Int# (bMmAInt32X16 c 12#)), intToInt32# (word2Int# (bMmAInt32X16 c 13#)), intToInt32# (word2Int# (bMmAInt32X16 c 14#)), intToInt32# (word2Int# (bMmAInt32X16 c 15#)) #)) (packInt32X16# (# intToInt32# (word2Int# (bMmBInt32X16 c 0#)), intToInt32# (word2Int# (bMmBInt32X16 c 1#)), intToInt32# (word2Int# (bMmBInt32X16 c 2#)), intToInt32# (word2Int# (bMmBInt32X16 c 3#)), intToInt32# (word2Int# (bMmBInt32X16 c 4#)), intToInt32# (word2Int# (bMmBInt32X16 c 5#)), intToInt32# (word2Int# (bMmBInt32X16 c 6#)), intToInt32# (word2Int# (bMmBInt32X16 c 7#)), intToInt32# (word2Int# (bMmBInt32X16 c 8#)), intToInt32# (word2Int# (bMmBInt32X16 c 9#)), intToInt32# (word2Int# (bMmBInt32X16 c 10#)), intToInt32# (word2Int# (bMmBInt32X16 c 11#)), intToInt32# (word2Int# (bMmBInt32X16 c 12#)), intToInt32# (word2Int# (bMmBInt32X16 c 13#)), intToInt32# (word2Int# (bMmBInt32X16 c 14#)), intToInt32# (word2Int# (bMmBInt32X16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int32ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int32ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int32ToInt# a6))) (plusWord# (timesWord# (int2Word# 8#) (int2Word# (int32ToInt# a7))) (plusWord# (timesWord# (int2Word# 9#) (int2Word# (int32ToInt# a8))) (plusWord# (timesWord# (int2Word# 10#) (int2Word# (int32ToInt# a9))) (plusWord# (timesWord# (int2Word# 11#) (int2Word# (int32ToInt# a10))) (plusWord# (timesWord# (int2Word# 12#) (int2Word# (int32ToInt# a11))) (plusWord# (timesWord# (int2Word# 13#) (int2Word# (int32ToInt# a12))) (plusWord# (timesWord# (int2Word# 14#) (int2Word# (int32ToInt# a13))) (plusWord# (timesWord# (int2Word# 15#) (int2Word# (int32ToInt# a14))) (timesWord# (int2Word# 16#) (int2Word# (int32ToInt# a15)))))))))))))))))) }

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

{-# NOINLINE wMinInt64X8 #-}
wMinInt64X8 :: Int# -> Int# -> Int#
wMinInt64X8 c obs =
  case unpackInt64X8# (minInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bMmAInt64X8 c 0#)), intToInt64# (word2Int# (bMmAInt64X8 c 1#)), intToInt64# (word2Int# (bMmAInt64X8 c 2#)), intToInt64# (word2Int# (bMmAInt64X8 c 3#)), intToInt64# (word2Int# (bMmAInt64X8 c 4#)), intToInt64# (word2Int# (bMmAInt64X8 c 5#)), intToInt64# (word2Int# (bMmAInt64X8 c 6#)), intToInt64# (word2Int# (bMmAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bMmBInt64X8 c 0#)), intToInt64# (word2Int# (bMmBInt64X8 c 1#)), intToInt64# (word2Int# (bMmBInt64X8 c 2#)), intToInt64# (word2Int# (bMmBInt64X8 c 3#)), intToInt64# (word2Int# (bMmBInt64X8 c 4#)), intToInt64# (word2Int# (bMmBInt64X8 c 5#)), intToInt64# (word2Int# (bMmBInt64X8 c 6#)), intToInt64# (word2Int# (bMmBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int64ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int64ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int64ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int64ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int64ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int64ToInt# a7)))))))))) }

{-# NOINLINE wMaxInt64X8 #-}
wMaxInt64X8 :: Int# -> Int# -> Int#
wMaxInt64X8 c obs =
  case unpackInt64X8# (maxInt64X8# (packInt64X8# (# intToInt64# (word2Int# (bMmAInt64X8 c 0#)), intToInt64# (word2Int# (bMmAInt64X8 c 1#)), intToInt64# (word2Int# (bMmAInt64X8 c 2#)), intToInt64# (word2Int# (bMmAInt64X8 c 3#)), intToInt64# (word2Int# (bMmAInt64X8 c 4#)), intToInt64# (word2Int# (bMmAInt64X8 c 5#)), intToInt64# (word2Int# (bMmAInt64X8 c 6#)), intToInt64# (word2Int# (bMmAInt64X8 c 7#)) #)) (packInt64X8# (# intToInt64# (word2Int# (bMmBInt64X8 c 0#)), intToInt64# (word2Int# (bMmBInt64X8 c 1#)), intToInt64# (word2Int# (bMmBInt64X8 c 2#)), intToInt64# (word2Int# (bMmBInt64X8 c 3#)), intToInt64# (word2Int# (bMmBInt64X8 c 4#)), intToInt64# (word2Int# (bMmBInt64X8 c 5#)), intToInt64# (word2Int# (bMmBInt64X8 c 6#)), intToInt64# (word2Int# (bMmBInt64X8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int64ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int64ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int64ToInt# a2))) (plusWord# (timesWord# (int2Word# 4#) (int2Word# (int64ToInt# a3))) (plusWord# (timesWord# (int2Word# 5#) (int2Word# (int64ToInt# a4))) (plusWord# (timesWord# (int2Word# 6#) (int2Word# (int64ToInt# a5))) (plusWord# (timesWord# (int2Word# 7#) (int2Word# (int64ToInt# a6))) (timesWord# (int2Word# 8#) (int2Word# (int64ToInt# a7)))))))))) }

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

{-# NOINLINE wMinWord8X64 #-}
wMinWord8X64 :: Int# -> Int# -> Int#
wMinWord8X64 c obs =
  case unpackWord8X64# (minWord8X64# (packWord8X64# (# wordToWord8# (bMmAWord8X64 c 0#), wordToWord8# (bMmAWord8X64 c 1#), wordToWord8# (bMmAWord8X64 c 2#), wordToWord8# (bMmAWord8X64 c 3#), wordToWord8# (bMmAWord8X64 c 4#), wordToWord8# (bMmAWord8X64 c 5#), wordToWord8# (bMmAWord8X64 c 6#), wordToWord8# (bMmAWord8X64 c 7#), wordToWord8# (bMmAWord8X64 c 8#), wordToWord8# (bMmAWord8X64 c 9#), wordToWord8# (bMmAWord8X64 c 10#), wordToWord8# (bMmAWord8X64 c 11#), wordToWord8# (bMmAWord8X64 c 12#), wordToWord8# (bMmAWord8X64 c 13#), wordToWord8# (bMmAWord8X64 c 14#), wordToWord8# (bMmAWord8X64 c 15#), wordToWord8# (bMmAWord8X64 c 16#), wordToWord8# (bMmAWord8X64 c 17#), wordToWord8# (bMmAWord8X64 c 18#), wordToWord8# (bMmAWord8X64 c 19#), wordToWord8# (bMmAWord8X64 c 20#), wordToWord8# (bMmAWord8X64 c 21#), wordToWord8# (bMmAWord8X64 c 22#), wordToWord8# (bMmAWord8X64 c 23#), wordToWord8# (bMmAWord8X64 c 24#), wordToWord8# (bMmAWord8X64 c 25#), wordToWord8# (bMmAWord8X64 c 26#), wordToWord8# (bMmAWord8X64 c 27#), wordToWord8# (bMmAWord8X64 c 28#), wordToWord8# (bMmAWord8X64 c 29#), wordToWord8# (bMmAWord8X64 c 30#), wordToWord8# (bMmAWord8X64 c 31#), wordToWord8# (bMmAWord8X64 c 32#), wordToWord8# (bMmAWord8X64 c 33#), wordToWord8# (bMmAWord8X64 c 34#), wordToWord8# (bMmAWord8X64 c 35#), wordToWord8# (bMmAWord8X64 c 36#), wordToWord8# (bMmAWord8X64 c 37#), wordToWord8# (bMmAWord8X64 c 38#), wordToWord8# (bMmAWord8X64 c 39#), wordToWord8# (bMmAWord8X64 c 40#), wordToWord8# (bMmAWord8X64 c 41#), wordToWord8# (bMmAWord8X64 c 42#), wordToWord8# (bMmAWord8X64 c 43#), wordToWord8# (bMmAWord8X64 c 44#), wordToWord8# (bMmAWord8X64 c 45#), wordToWord8# (bMmAWord8X64 c 46#), wordToWord8# (bMmAWord8X64 c 47#), wordToWord8# (bMmAWord8X64 c 48#), wordToWord8# (bMmAWord8X64 c 49#), wordToWord8# (bMmAWord8X64 c 50#), wordToWord8# (bMmAWord8X64 c 51#), wordToWord8# (bMmAWord8X64 c 52#), wordToWord8# (bMmAWord8X64 c 53#), wordToWord8# (bMmAWord8X64 c 54#), wordToWord8# (bMmAWord8X64 c 55#), wordToWord8# (bMmAWord8X64 c 56#), wordToWord8# (bMmAWord8X64 c 57#), wordToWord8# (bMmAWord8X64 c 58#), wordToWord8# (bMmAWord8X64 c 59#), wordToWord8# (bMmAWord8X64 c 60#), wordToWord8# (bMmAWord8X64 c 61#), wordToWord8# (bMmAWord8X64 c 62#), wordToWord8# (bMmAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bMmBWord8X64 c 0#), wordToWord8# (bMmBWord8X64 c 1#), wordToWord8# (bMmBWord8X64 c 2#), wordToWord8# (bMmBWord8X64 c 3#), wordToWord8# (bMmBWord8X64 c 4#), wordToWord8# (bMmBWord8X64 c 5#), wordToWord8# (bMmBWord8X64 c 6#), wordToWord8# (bMmBWord8X64 c 7#), wordToWord8# (bMmBWord8X64 c 8#), wordToWord8# (bMmBWord8X64 c 9#), wordToWord8# (bMmBWord8X64 c 10#), wordToWord8# (bMmBWord8X64 c 11#), wordToWord8# (bMmBWord8X64 c 12#), wordToWord8# (bMmBWord8X64 c 13#), wordToWord8# (bMmBWord8X64 c 14#), wordToWord8# (bMmBWord8X64 c 15#), wordToWord8# (bMmBWord8X64 c 16#), wordToWord8# (bMmBWord8X64 c 17#), wordToWord8# (bMmBWord8X64 c 18#), wordToWord8# (bMmBWord8X64 c 19#), wordToWord8# (bMmBWord8X64 c 20#), wordToWord8# (bMmBWord8X64 c 21#), wordToWord8# (bMmBWord8X64 c 22#), wordToWord8# (bMmBWord8X64 c 23#), wordToWord8# (bMmBWord8X64 c 24#), wordToWord8# (bMmBWord8X64 c 25#), wordToWord8# (bMmBWord8X64 c 26#), wordToWord8# (bMmBWord8X64 c 27#), wordToWord8# (bMmBWord8X64 c 28#), wordToWord8# (bMmBWord8X64 c 29#), wordToWord8# (bMmBWord8X64 c 30#), wordToWord8# (bMmBWord8X64 c 31#), wordToWord8# (bMmBWord8X64 c 32#), wordToWord8# (bMmBWord8X64 c 33#), wordToWord8# (bMmBWord8X64 c 34#), wordToWord8# (bMmBWord8X64 c 35#), wordToWord8# (bMmBWord8X64 c 36#), wordToWord8# (bMmBWord8X64 c 37#), wordToWord8# (bMmBWord8X64 c 38#), wordToWord8# (bMmBWord8X64 c 39#), wordToWord8# (bMmBWord8X64 c 40#), wordToWord8# (bMmBWord8X64 c 41#), wordToWord8# (bMmBWord8X64 c 42#), wordToWord8# (bMmBWord8X64 c 43#), wordToWord8# (bMmBWord8X64 c 44#), wordToWord8# (bMmBWord8X64 c 45#), wordToWord8# (bMmBWord8X64 c 46#), wordToWord8# (bMmBWord8X64 c 47#), wordToWord8# (bMmBWord8X64 c 48#), wordToWord8# (bMmBWord8X64 c 49#), wordToWord8# (bMmBWord8X64 c 50#), wordToWord8# (bMmBWord8X64 c 51#), wordToWord8# (bMmBWord8X64 c 52#), wordToWord8# (bMmBWord8X64 c 53#), wordToWord8# (bMmBWord8X64 c 54#), wordToWord8# (bMmBWord8X64 c 55#), wordToWord8# (bMmBWord8X64 c 56#), wordToWord8# (bMmBWord8X64 c 57#), wordToWord8# (bMmBWord8X64 c 58#), wordToWord8# (bMmBWord8X64 c 59#), wordToWord8# (bMmBWord8X64 c 60#), wordToWord8# (bMmBWord8X64 c 61#), wordToWord8# (bMmBWord8X64 c 62#), wordToWord8# (bMmBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word8ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word8ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word8ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word8ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word8ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word8ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word8ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word8ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word8ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word8ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word8ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word8ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word8ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word8ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word8ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word8ToWord# a30)) (plusWord# (timesWord# (int2Word# 32#) (word8ToWord# a31)) (plusWord# (timesWord# (int2Word# 33#) (word8ToWord# a32)) (plusWord# (timesWord# (int2Word# 34#) (word8ToWord# a33)) (plusWord# (timesWord# (int2Word# 35#) (word8ToWord# a34)) (plusWord# (timesWord# (int2Word# 36#) (word8ToWord# a35)) (plusWord# (timesWord# (int2Word# 37#) (word8ToWord# a36)) (plusWord# (timesWord# (int2Word# 38#) (word8ToWord# a37)) (plusWord# (timesWord# (int2Word# 39#) (word8ToWord# a38)) (plusWord# (timesWord# (int2Word# 40#) (word8ToWord# a39)) (plusWord# (timesWord# (int2Word# 41#) (word8ToWord# a40)) (plusWord# (timesWord# (int2Word# 42#) (word8ToWord# a41)) (plusWord# (timesWord# (int2Word# 43#) (word8ToWord# a42)) (plusWord# (timesWord# (int2Word# 44#) (word8ToWord# a43)) (plusWord# (timesWord# (int2Word# 45#) (word8ToWord# a44)) (plusWord# (timesWord# (int2Word# 46#) (word8ToWord# a45)) (plusWord# (timesWord# (int2Word# 47#) (word8ToWord# a46)) (plusWord# (timesWord# (int2Word# 48#) (word8ToWord# a47)) (plusWord# (timesWord# (int2Word# 49#) (word8ToWord# a48)) (plusWord# (timesWord# (int2Word# 50#) (word8ToWord# a49)) (plusWord# (timesWord# (int2Word# 51#) (word8ToWord# a50)) (plusWord# (timesWord# (int2Word# 52#) (word8ToWord# a51)) (plusWord# (timesWord# (int2Word# 53#) (word8ToWord# a52)) (plusWord# (timesWord# (int2Word# 54#) (word8ToWord# a53)) (plusWord# (timesWord# (int2Word# 55#) (word8ToWord# a54)) (plusWord# (timesWord# (int2Word# 56#) (word8ToWord# a55)) (plusWord# (timesWord# (int2Word# 57#) (word8ToWord# a56)) (plusWord# (timesWord# (int2Word# 58#) (word8ToWord# a57)) (plusWord# (timesWord# (int2Word# 59#) (word8ToWord# a58)) (plusWord# (timesWord# (int2Word# 60#) (word8ToWord# a59)) (plusWord# (timesWord# (int2Word# 61#) (word8ToWord# a60)) (plusWord# (timesWord# (int2Word# 62#) (word8ToWord# a61)) (plusWord# (timesWord# (int2Word# 63#) (word8ToWord# a62)) (timesWord# (int2Word# 64#) (word8ToWord# a63))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxWord8X64 #-}
wMaxWord8X64 :: Int# -> Int# -> Int#
wMaxWord8X64 c obs =
  case unpackWord8X64# (maxWord8X64# (packWord8X64# (# wordToWord8# (bMmAWord8X64 c 0#), wordToWord8# (bMmAWord8X64 c 1#), wordToWord8# (bMmAWord8X64 c 2#), wordToWord8# (bMmAWord8X64 c 3#), wordToWord8# (bMmAWord8X64 c 4#), wordToWord8# (bMmAWord8X64 c 5#), wordToWord8# (bMmAWord8X64 c 6#), wordToWord8# (bMmAWord8X64 c 7#), wordToWord8# (bMmAWord8X64 c 8#), wordToWord8# (bMmAWord8X64 c 9#), wordToWord8# (bMmAWord8X64 c 10#), wordToWord8# (bMmAWord8X64 c 11#), wordToWord8# (bMmAWord8X64 c 12#), wordToWord8# (bMmAWord8X64 c 13#), wordToWord8# (bMmAWord8X64 c 14#), wordToWord8# (bMmAWord8X64 c 15#), wordToWord8# (bMmAWord8X64 c 16#), wordToWord8# (bMmAWord8X64 c 17#), wordToWord8# (bMmAWord8X64 c 18#), wordToWord8# (bMmAWord8X64 c 19#), wordToWord8# (bMmAWord8X64 c 20#), wordToWord8# (bMmAWord8X64 c 21#), wordToWord8# (bMmAWord8X64 c 22#), wordToWord8# (bMmAWord8X64 c 23#), wordToWord8# (bMmAWord8X64 c 24#), wordToWord8# (bMmAWord8X64 c 25#), wordToWord8# (bMmAWord8X64 c 26#), wordToWord8# (bMmAWord8X64 c 27#), wordToWord8# (bMmAWord8X64 c 28#), wordToWord8# (bMmAWord8X64 c 29#), wordToWord8# (bMmAWord8X64 c 30#), wordToWord8# (bMmAWord8X64 c 31#), wordToWord8# (bMmAWord8X64 c 32#), wordToWord8# (bMmAWord8X64 c 33#), wordToWord8# (bMmAWord8X64 c 34#), wordToWord8# (bMmAWord8X64 c 35#), wordToWord8# (bMmAWord8X64 c 36#), wordToWord8# (bMmAWord8X64 c 37#), wordToWord8# (bMmAWord8X64 c 38#), wordToWord8# (bMmAWord8X64 c 39#), wordToWord8# (bMmAWord8X64 c 40#), wordToWord8# (bMmAWord8X64 c 41#), wordToWord8# (bMmAWord8X64 c 42#), wordToWord8# (bMmAWord8X64 c 43#), wordToWord8# (bMmAWord8X64 c 44#), wordToWord8# (bMmAWord8X64 c 45#), wordToWord8# (bMmAWord8X64 c 46#), wordToWord8# (bMmAWord8X64 c 47#), wordToWord8# (bMmAWord8X64 c 48#), wordToWord8# (bMmAWord8X64 c 49#), wordToWord8# (bMmAWord8X64 c 50#), wordToWord8# (bMmAWord8X64 c 51#), wordToWord8# (bMmAWord8X64 c 52#), wordToWord8# (bMmAWord8X64 c 53#), wordToWord8# (bMmAWord8X64 c 54#), wordToWord8# (bMmAWord8X64 c 55#), wordToWord8# (bMmAWord8X64 c 56#), wordToWord8# (bMmAWord8X64 c 57#), wordToWord8# (bMmAWord8X64 c 58#), wordToWord8# (bMmAWord8X64 c 59#), wordToWord8# (bMmAWord8X64 c 60#), wordToWord8# (bMmAWord8X64 c 61#), wordToWord8# (bMmAWord8X64 c 62#), wordToWord8# (bMmAWord8X64 c 63#) #)) (packWord8X64# (# wordToWord8# (bMmBWord8X64 c 0#), wordToWord8# (bMmBWord8X64 c 1#), wordToWord8# (bMmBWord8X64 c 2#), wordToWord8# (bMmBWord8X64 c 3#), wordToWord8# (bMmBWord8X64 c 4#), wordToWord8# (bMmBWord8X64 c 5#), wordToWord8# (bMmBWord8X64 c 6#), wordToWord8# (bMmBWord8X64 c 7#), wordToWord8# (bMmBWord8X64 c 8#), wordToWord8# (bMmBWord8X64 c 9#), wordToWord8# (bMmBWord8X64 c 10#), wordToWord8# (bMmBWord8X64 c 11#), wordToWord8# (bMmBWord8X64 c 12#), wordToWord8# (bMmBWord8X64 c 13#), wordToWord8# (bMmBWord8X64 c 14#), wordToWord8# (bMmBWord8X64 c 15#), wordToWord8# (bMmBWord8X64 c 16#), wordToWord8# (bMmBWord8X64 c 17#), wordToWord8# (bMmBWord8X64 c 18#), wordToWord8# (bMmBWord8X64 c 19#), wordToWord8# (bMmBWord8X64 c 20#), wordToWord8# (bMmBWord8X64 c 21#), wordToWord8# (bMmBWord8X64 c 22#), wordToWord8# (bMmBWord8X64 c 23#), wordToWord8# (bMmBWord8X64 c 24#), wordToWord8# (bMmBWord8X64 c 25#), wordToWord8# (bMmBWord8X64 c 26#), wordToWord8# (bMmBWord8X64 c 27#), wordToWord8# (bMmBWord8X64 c 28#), wordToWord8# (bMmBWord8X64 c 29#), wordToWord8# (bMmBWord8X64 c 30#), wordToWord8# (bMmBWord8X64 c 31#), wordToWord8# (bMmBWord8X64 c 32#), wordToWord8# (bMmBWord8X64 c 33#), wordToWord8# (bMmBWord8X64 c 34#), wordToWord8# (bMmBWord8X64 c 35#), wordToWord8# (bMmBWord8X64 c 36#), wordToWord8# (bMmBWord8X64 c 37#), wordToWord8# (bMmBWord8X64 c 38#), wordToWord8# (bMmBWord8X64 c 39#), wordToWord8# (bMmBWord8X64 c 40#), wordToWord8# (bMmBWord8X64 c 41#), wordToWord8# (bMmBWord8X64 c 42#), wordToWord8# (bMmBWord8X64 c 43#), wordToWord8# (bMmBWord8X64 c 44#), wordToWord8# (bMmBWord8X64 c 45#), wordToWord8# (bMmBWord8X64 c 46#), wordToWord8# (bMmBWord8X64 c 47#), wordToWord8# (bMmBWord8X64 c 48#), wordToWord8# (bMmBWord8X64 c 49#), wordToWord8# (bMmBWord8X64 c 50#), wordToWord8# (bMmBWord8X64 c 51#), wordToWord8# (bMmBWord8X64 c 52#), wordToWord8# (bMmBWord8X64 c 53#), wordToWord8# (bMmBWord8X64 c 54#), wordToWord8# (bMmBWord8X64 c 55#), wordToWord8# (bMmBWord8X64 c 56#), wordToWord8# (bMmBWord8X64 c 57#), wordToWord8# (bMmBWord8X64 c 58#), wordToWord8# (bMmBWord8X64 c 59#), wordToWord8# (bMmBWord8X64 c 60#), wordToWord8# (bMmBWord8X64 c 61#), wordToWord8# (bMmBWord8X64 c 62#), wordToWord8# (bMmBWord8X64 c 63#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39, a40, a41, a42, a43, a44, a45, a46, a47, a48, a49, a50, a51, a52, a53, a54, a55, a56, a57, a58, a59, a60, a61, a62, a63 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word8ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word8ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word8ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word8ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word8ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word8ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word8ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word8ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word8ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word8ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word8ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word8ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word8ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word8ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word8ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word8ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word8ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word8ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word8ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word8ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word8ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word8ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word8ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word8ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word8ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word8ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word8ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word8ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word8ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word8ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word8ToWord# a30)) (plusWord# (timesWord# (int2Word# 32#) (word8ToWord# a31)) (plusWord# (timesWord# (int2Word# 33#) (word8ToWord# a32)) (plusWord# (timesWord# (int2Word# 34#) (word8ToWord# a33)) (plusWord# (timesWord# (int2Word# 35#) (word8ToWord# a34)) (plusWord# (timesWord# (int2Word# 36#) (word8ToWord# a35)) (plusWord# (timesWord# (int2Word# 37#) (word8ToWord# a36)) (plusWord# (timesWord# (int2Word# 38#) (word8ToWord# a37)) (plusWord# (timesWord# (int2Word# 39#) (word8ToWord# a38)) (plusWord# (timesWord# (int2Word# 40#) (word8ToWord# a39)) (plusWord# (timesWord# (int2Word# 41#) (word8ToWord# a40)) (plusWord# (timesWord# (int2Word# 42#) (word8ToWord# a41)) (plusWord# (timesWord# (int2Word# 43#) (word8ToWord# a42)) (plusWord# (timesWord# (int2Word# 44#) (word8ToWord# a43)) (plusWord# (timesWord# (int2Word# 45#) (word8ToWord# a44)) (plusWord# (timesWord# (int2Word# 46#) (word8ToWord# a45)) (plusWord# (timesWord# (int2Word# 47#) (word8ToWord# a46)) (plusWord# (timesWord# (int2Word# 48#) (word8ToWord# a47)) (plusWord# (timesWord# (int2Word# 49#) (word8ToWord# a48)) (plusWord# (timesWord# (int2Word# 50#) (word8ToWord# a49)) (plusWord# (timesWord# (int2Word# 51#) (word8ToWord# a50)) (plusWord# (timesWord# (int2Word# 52#) (word8ToWord# a51)) (plusWord# (timesWord# (int2Word# 53#) (word8ToWord# a52)) (plusWord# (timesWord# (int2Word# 54#) (word8ToWord# a53)) (plusWord# (timesWord# (int2Word# 55#) (word8ToWord# a54)) (plusWord# (timesWord# (int2Word# 56#) (word8ToWord# a55)) (plusWord# (timesWord# (int2Word# 57#) (word8ToWord# a56)) (plusWord# (timesWord# (int2Word# 58#) (word8ToWord# a57)) (plusWord# (timesWord# (int2Word# 59#) (word8ToWord# a58)) (plusWord# (timesWord# (int2Word# 60#) (word8ToWord# a59)) (plusWord# (timesWord# (int2Word# 61#) (word8ToWord# a60)) (plusWord# (timesWord# (int2Word# 62#) (word8ToWord# a61)) (plusWord# (timesWord# (int2Word# 63#) (word8ToWord# a62)) (timesWord# (int2Word# 64#) (word8ToWord# a63))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinWord16X32 #-}
wMinWord16X32 :: Int# -> Int# -> Int#
wMinWord16X32 c obs =
  case unpackWord16X32# (minWord16X32# (packWord16X32# (# wordToWord16# (bMmAWord16X32 c 0#), wordToWord16# (bMmAWord16X32 c 1#), wordToWord16# (bMmAWord16X32 c 2#), wordToWord16# (bMmAWord16X32 c 3#), wordToWord16# (bMmAWord16X32 c 4#), wordToWord16# (bMmAWord16X32 c 5#), wordToWord16# (bMmAWord16X32 c 6#), wordToWord16# (bMmAWord16X32 c 7#), wordToWord16# (bMmAWord16X32 c 8#), wordToWord16# (bMmAWord16X32 c 9#), wordToWord16# (bMmAWord16X32 c 10#), wordToWord16# (bMmAWord16X32 c 11#), wordToWord16# (bMmAWord16X32 c 12#), wordToWord16# (bMmAWord16X32 c 13#), wordToWord16# (bMmAWord16X32 c 14#), wordToWord16# (bMmAWord16X32 c 15#), wordToWord16# (bMmAWord16X32 c 16#), wordToWord16# (bMmAWord16X32 c 17#), wordToWord16# (bMmAWord16X32 c 18#), wordToWord16# (bMmAWord16X32 c 19#), wordToWord16# (bMmAWord16X32 c 20#), wordToWord16# (bMmAWord16X32 c 21#), wordToWord16# (bMmAWord16X32 c 22#), wordToWord16# (bMmAWord16X32 c 23#), wordToWord16# (bMmAWord16X32 c 24#), wordToWord16# (bMmAWord16X32 c 25#), wordToWord16# (bMmAWord16X32 c 26#), wordToWord16# (bMmAWord16X32 c 27#), wordToWord16# (bMmAWord16X32 c 28#), wordToWord16# (bMmAWord16X32 c 29#), wordToWord16# (bMmAWord16X32 c 30#), wordToWord16# (bMmAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bMmBWord16X32 c 0#), wordToWord16# (bMmBWord16X32 c 1#), wordToWord16# (bMmBWord16X32 c 2#), wordToWord16# (bMmBWord16X32 c 3#), wordToWord16# (bMmBWord16X32 c 4#), wordToWord16# (bMmBWord16X32 c 5#), wordToWord16# (bMmBWord16X32 c 6#), wordToWord16# (bMmBWord16X32 c 7#), wordToWord16# (bMmBWord16X32 c 8#), wordToWord16# (bMmBWord16X32 c 9#), wordToWord16# (bMmBWord16X32 c 10#), wordToWord16# (bMmBWord16X32 c 11#), wordToWord16# (bMmBWord16X32 c 12#), wordToWord16# (bMmBWord16X32 c 13#), wordToWord16# (bMmBWord16X32 c 14#), wordToWord16# (bMmBWord16X32 c 15#), wordToWord16# (bMmBWord16X32 c 16#), wordToWord16# (bMmBWord16X32 c 17#), wordToWord16# (bMmBWord16X32 c 18#), wordToWord16# (bMmBWord16X32 c 19#), wordToWord16# (bMmBWord16X32 c 20#), wordToWord16# (bMmBWord16X32 c 21#), wordToWord16# (bMmBWord16X32 c 22#), wordToWord16# (bMmBWord16X32 c 23#), wordToWord16# (bMmBWord16X32 c 24#), wordToWord16# (bMmBWord16X32 c 25#), wordToWord16# (bMmBWord16X32 c 26#), wordToWord16# (bMmBWord16X32 c 27#), wordToWord16# (bMmBWord16X32 c 28#), wordToWord16# (bMmBWord16X32 c 29#), wordToWord16# (bMmBWord16X32 c 30#), wordToWord16# (bMmBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word16ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word16ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word16ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word16ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word16ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word16ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word16ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word16ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word16ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word16ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word16ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word16ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word16ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word16ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word16ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word16ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word16ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word16ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word16ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word16ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word16ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word16ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word16ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word16ToWord# a30)) (timesWord# (int2Word# 32#) (word16ToWord# a31))))))))))))))))))))))))))))))))) }

{-# NOINLINE wMaxWord16X32 #-}
wMaxWord16X32 :: Int# -> Int# -> Int#
wMaxWord16X32 c obs =
  case unpackWord16X32# (maxWord16X32# (packWord16X32# (# wordToWord16# (bMmAWord16X32 c 0#), wordToWord16# (bMmAWord16X32 c 1#), wordToWord16# (bMmAWord16X32 c 2#), wordToWord16# (bMmAWord16X32 c 3#), wordToWord16# (bMmAWord16X32 c 4#), wordToWord16# (bMmAWord16X32 c 5#), wordToWord16# (bMmAWord16X32 c 6#), wordToWord16# (bMmAWord16X32 c 7#), wordToWord16# (bMmAWord16X32 c 8#), wordToWord16# (bMmAWord16X32 c 9#), wordToWord16# (bMmAWord16X32 c 10#), wordToWord16# (bMmAWord16X32 c 11#), wordToWord16# (bMmAWord16X32 c 12#), wordToWord16# (bMmAWord16X32 c 13#), wordToWord16# (bMmAWord16X32 c 14#), wordToWord16# (bMmAWord16X32 c 15#), wordToWord16# (bMmAWord16X32 c 16#), wordToWord16# (bMmAWord16X32 c 17#), wordToWord16# (bMmAWord16X32 c 18#), wordToWord16# (bMmAWord16X32 c 19#), wordToWord16# (bMmAWord16X32 c 20#), wordToWord16# (bMmAWord16X32 c 21#), wordToWord16# (bMmAWord16X32 c 22#), wordToWord16# (bMmAWord16X32 c 23#), wordToWord16# (bMmAWord16X32 c 24#), wordToWord16# (bMmAWord16X32 c 25#), wordToWord16# (bMmAWord16X32 c 26#), wordToWord16# (bMmAWord16X32 c 27#), wordToWord16# (bMmAWord16X32 c 28#), wordToWord16# (bMmAWord16X32 c 29#), wordToWord16# (bMmAWord16X32 c 30#), wordToWord16# (bMmAWord16X32 c 31#) #)) (packWord16X32# (# wordToWord16# (bMmBWord16X32 c 0#), wordToWord16# (bMmBWord16X32 c 1#), wordToWord16# (bMmBWord16X32 c 2#), wordToWord16# (bMmBWord16X32 c 3#), wordToWord16# (bMmBWord16X32 c 4#), wordToWord16# (bMmBWord16X32 c 5#), wordToWord16# (bMmBWord16X32 c 6#), wordToWord16# (bMmBWord16X32 c 7#), wordToWord16# (bMmBWord16X32 c 8#), wordToWord16# (bMmBWord16X32 c 9#), wordToWord16# (bMmBWord16X32 c 10#), wordToWord16# (bMmBWord16X32 c 11#), wordToWord16# (bMmBWord16X32 c 12#), wordToWord16# (bMmBWord16X32 c 13#), wordToWord16# (bMmBWord16X32 c 14#), wordToWord16# (bMmBWord16X32 c 15#), wordToWord16# (bMmBWord16X32 c 16#), wordToWord16# (bMmBWord16X32 c 17#), wordToWord16# (bMmBWord16X32 c 18#), wordToWord16# (bMmBWord16X32 c 19#), wordToWord16# (bMmBWord16X32 c 20#), wordToWord16# (bMmBWord16X32 c 21#), wordToWord16# (bMmBWord16X32 c 22#), wordToWord16# (bMmBWord16X32 c 23#), wordToWord16# (bMmBWord16X32 c 24#), wordToWord16# (bMmBWord16X32 c 25#), wordToWord16# (bMmBWord16X32 c 26#), wordToWord16# (bMmBWord16X32 c 27#), wordToWord16# (bMmBWord16X32 c 28#), wordToWord16# (bMmBWord16X32 c 29#), wordToWord16# (bMmBWord16X32 c 30#), wordToWord16# (bMmBWord16X32 c 31#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word16ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word16ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word16ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word16ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word16ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word16ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word16ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word16ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word16ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word16ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word16ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word16ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word16ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word16ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word16ToWord# a14)) (plusWord# (timesWord# (int2Word# 16#) (word16ToWord# a15)) (plusWord# (timesWord# (int2Word# 17#) (word16ToWord# a16)) (plusWord# (timesWord# (int2Word# 18#) (word16ToWord# a17)) (plusWord# (timesWord# (int2Word# 19#) (word16ToWord# a18)) (plusWord# (timesWord# (int2Word# 20#) (word16ToWord# a19)) (plusWord# (timesWord# (int2Word# 21#) (word16ToWord# a20)) (plusWord# (timesWord# (int2Word# 22#) (word16ToWord# a21)) (plusWord# (timesWord# (int2Word# 23#) (word16ToWord# a22)) (plusWord# (timesWord# (int2Word# 24#) (word16ToWord# a23)) (plusWord# (timesWord# (int2Word# 25#) (word16ToWord# a24)) (plusWord# (timesWord# (int2Word# 26#) (word16ToWord# a25)) (plusWord# (timesWord# (int2Word# 27#) (word16ToWord# a26)) (plusWord# (timesWord# (int2Word# 28#) (word16ToWord# a27)) (plusWord# (timesWord# (int2Word# 29#) (word16ToWord# a28)) (plusWord# (timesWord# (int2Word# 30#) (word16ToWord# a29)) (plusWord# (timesWord# (int2Word# 31#) (word16ToWord# a30)) (timesWord# (int2Word# 32#) (word16ToWord# a31))))))))))))))))))))))))))))))))) }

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

{-# NOINLINE wMinWord32X16 #-}
wMinWord32X16 :: Int# -> Int# -> Int#
wMinWord32X16 c obs =
  case unpackWord32X16# (minWord32X16# (packWord32X16# (# wordToWord32# (bMmAWord32X16 c 0#), wordToWord32# (bMmAWord32X16 c 1#), wordToWord32# (bMmAWord32X16 c 2#), wordToWord32# (bMmAWord32X16 c 3#), wordToWord32# (bMmAWord32X16 c 4#), wordToWord32# (bMmAWord32X16 c 5#), wordToWord32# (bMmAWord32X16 c 6#), wordToWord32# (bMmAWord32X16 c 7#), wordToWord32# (bMmAWord32X16 c 8#), wordToWord32# (bMmAWord32X16 c 9#), wordToWord32# (bMmAWord32X16 c 10#), wordToWord32# (bMmAWord32X16 c 11#), wordToWord32# (bMmAWord32X16 c 12#), wordToWord32# (bMmAWord32X16 c 13#), wordToWord32# (bMmAWord32X16 c 14#), wordToWord32# (bMmAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bMmBWord32X16 c 0#), wordToWord32# (bMmBWord32X16 c 1#), wordToWord32# (bMmBWord32X16 c 2#), wordToWord32# (bMmBWord32X16 c 3#), wordToWord32# (bMmBWord32X16 c 4#), wordToWord32# (bMmBWord32X16 c 5#), wordToWord32# (bMmBWord32X16 c 6#), wordToWord32# (bMmBWord32X16 c 7#), wordToWord32# (bMmBWord32X16 c 8#), wordToWord32# (bMmBWord32X16 c 9#), wordToWord32# (bMmBWord32X16 c 10#), wordToWord32# (bMmBWord32X16 c 11#), wordToWord32# (bMmBWord32X16 c 12#), wordToWord32# (bMmBWord32X16 c 13#), wordToWord32# (bMmBWord32X16 c 14#), wordToWord32# (bMmBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word32ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word32ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word32ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word32ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word32ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word32ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word32ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word32ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word32ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word32ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word32ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word32ToWord# a14)) (timesWord# (int2Word# 16#) (word32ToWord# a15))))))))))))))))) }

{-# NOINLINE wMaxWord32X16 #-}
wMaxWord32X16 :: Int# -> Int# -> Int#
wMaxWord32X16 c obs =
  case unpackWord32X16# (maxWord32X16# (packWord32X16# (# wordToWord32# (bMmAWord32X16 c 0#), wordToWord32# (bMmAWord32X16 c 1#), wordToWord32# (bMmAWord32X16 c 2#), wordToWord32# (bMmAWord32X16 c 3#), wordToWord32# (bMmAWord32X16 c 4#), wordToWord32# (bMmAWord32X16 c 5#), wordToWord32# (bMmAWord32X16 c 6#), wordToWord32# (bMmAWord32X16 c 7#), wordToWord32# (bMmAWord32X16 c 8#), wordToWord32# (bMmAWord32X16 c 9#), wordToWord32# (bMmAWord32X16 c 10#), wordToWord32# (bMmAWord32X16 c 11#), wordToWord32# (bMmAWord32X16 c 12#), wordToWord32# (bMmAWord32X16 c 13#), wordToWord32# (bMmAWord32X16 c 14#), wordToWord32# (bMmAWord32X16 c 15#) #)) (packWord32X16# (# wordToWord32# (bMmBWord32X16 c 0#), wordToWord32# (bMmBWord32X16 c 1#), wordToWord32# (bMmBWord32X16 c 2#), wordToWord32# (bMmBWord32X16 c 3#), wordToWord32# (bMmBWord32X16 c 4#), wordToWord32# (bMmBWord32X16 c 5#), wordToWord32# (bMmBWord32X16 c 6#), wordToWord32# (bMmBWord32X16 c 7#), wordToWord32# (bMmBWord32X16 c 8#), wordToWord32# (bMmBWord32X16 c 9#), wordToWord32# (bMmBWord32X16 c 10#), wordToWord32# (bMmBWord32X16 c 11#), wordToWord32# (bMmBWord32X16 c 12#), wordToWord32# (bMmBWord32X16 c 13#), wordToWord32# (bMmBWord32X16 c 14#), wordToWord32# (bMmBWord32X16 c 15#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word32ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word32ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word32ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word32ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word32ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word32ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word32ToWord# a6)) (plusWord# (timesWord# (int2Word# 8#) (word32ToWord# a7)) (plusWord# (timesWord# (int2Word# 9#) (word32ToWord# a8)) (plusWord# (timesWord# (int2Word# 10#) (word32ToWord# a9)) (plusWord# (timesWord# (int2Word# 11#) (word32ToWord# a10)) (plusWord# (timesWord# (int2Word# 12#) (word32ToWord# a11)) (plusWord# (timesWord# (int2Word# 13#) (word32ToWord# a12)) (plusWord# (timesWord# (int2Word# 14#) (word32ToWord# a13)) (plusWord# (timesWord# (int2Word# 15#) (word32ToWord# a14)) (timesWord# (int2Word# 16#) (word32ToWord# a15))))))))))))))))) }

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

{-# NOINLINE wMinWord64X8 #-}
wMinWord64X8 :: Int# -> Int# -> Int#
wMinWord64X8 c obs =
  case unpackWord64X8# (minWord64X8# (packWord64X8# (# wordToWord64# (bMmAWord64X8 c 0#), wordToWord64# (bMmAWord64X8 c 1#), wordToWord64# (bMmAWord64X8 c 2#), wordToWord64# (bMmAWord64X8 c 3#), wordToWord64# (bMmAWord64X8 c 4#), wordToWord64# (bMmAWord64X8 c 5#), wordToWord64# (bMmAWord64X8 c 6#), wordToWord64# (bMmAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bMmBWord64X8 c 0#), wordToWord64# (bMmBWord64X8 c 1#), wordToWord64# (bMmBWord64X8 c 2#), wordToWord64# (bMmBWord64X8 c 3#), wordToWord64# (bMmBWord64X8 c 4#), wordToWord64# (bMmBWord64X8 c 5#), wordToWord64# (bMmBWord64X8 c 6#), wordToWord64# (bMmBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word64ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word64ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word64ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word64ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word64ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word64ToWord# a6)) (timesWord# (int2Word# 8#) (word64ToWord# a7))))))))) }

{-# NOINLINE wMaxWord64X8 #-}
wMaxWord64X8 :: Int# -> Int# -> Int#
wMaxWord64X8 c obs =
  case unpackWord64X8# (maxWord64X8# (packWord64X8# (# wordToWord64# (bMmAWord64X8 c 0#), wordToWord64# (bMmAWord64X8 c 1#), wordToWord64# (bMmAWord64X8 c 2#), wordToWord64# (bMmAWord64X8 c 3#), wordToWord64# (bMmAWord64X8 c 4#), wordToWord64# (bMmAWord64X8 c 5#), wordToWord64# (bMmAWord64X8 c 6#), wordToWord64# (bMmAWord64X8 c 7#) #)) (packWord64X8# (# wordToWord64# (bMmBWord64X8 c 0#), wordToWord64# (bMmBWord64X8 c 1#), wordToWord64# (bMmBWord64X8 c 2#), wordToWord64# (bMmBWord64X8 c 3#), wordToWord64# (bMmBWord64X8 c 4#), wordToWord64# (bMmBWord64X8 c 5#), wordToWord64# (bMmBWord64X8 c 6#), wordToWord64# (bMmBWord64X8 c 7#) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (word64ToWord# a0)) (plusWord# (timesWord# (int2Word# 2#) (word64ToWord# a1)) (plusWord# (timesWord# (int2Word# 3#) (word64ToWord# a2)) (plusWord# (timesWord# (int2Word# 4#) (word64ToWord# a3)) (plusWord# (timesWord# (int2Word# 5#) (word64ToWord# a4)) (plusWord# (timesWord# (int2Word# 6#) (word64ToWord# a5)) (plusWord# (timesWord# (int2Word# 7#) (word64ToWord# a6)) (timesWord# (int2Word# 8#) (word64ToWord# a7))))))))) }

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

{-# NOINLINE wMinFloatX16 #-}
wMinFloatX16 :: Int# -> Int# -> Int#
wMinFloatX16 c obs =
  case unpackFloatX16# (minFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE wMaxFloatX16 #-}
wMaxFloatX16 :: Int# -> Int# -> Int#
wMaxFloatX16 c obs =
  case unpackFloatX16# (maxFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bMmAFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (bMmBFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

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

{-# NOINLINE wMinDoubleX8 #-}
wMinDoubleX8 :: Int# -> Int# -> Int#
wMinDoubleX8 c obs =
  case unpackDoubleX8# (minDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE wMaxDoubleX8 #-}
wMaxDoubleX8 :: Int# -> Int# -> Int#
wMaxDoubleX8 c obs =
  case unpackDoubleX8# (maxDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bMmADoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (bMmBDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))); _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

entry :: Int# -> Int#
entry n = case n of
  0# -> wFmaddFloatX4 0# 0#
  1# -> wFmaddFloatX4 0# 1#
  2# -> wFmaddFloatX4 1# 0#
  3# -> wFmaddFloatX4 1# 1#
  4# -> wFmaddFloatX4 2# 0#
  5# -> wFmaddFloatX4 2# 1#
  6# -> wFmaddFloatX4 3# 0#
  7# -> wFmaddFloatX4 3# 1#
  8# -> wFmaddFloatX4 4# 0#
  9# -> wFmaddFloatX4 4# 1#
  10# -> wFmaddFloatX4 5# 0#
  11# -> wFmaddFloatX4 5# 1#
  12# -> wFmsubFloatX4 0# 0#
  13# -> wFmsubFloatX4 0# 1#
  14# -> wFmsubFloatX4 1# 0#
  15# -> wFmsubFloatX4 1# 1#
  16# -> wFmsubFloatX4 2# 0#
  17# -> wFmsubFloatX4 2# 1#
  18# -> wFmsubFloatX4 3# 0#
  19# -> wFmsubFloatX4 3# 1#
  20# -> wFmsubFloatX4 4# 0#
  21# -> wFmsubFloatX4 4# 1#
  22# -> wFmsubFloatX4 5# 0#
  23# -> wFmsubFloatX4 5# 1#
  24# -> wFnmaddFloatX4 0# 0#
  25# -> wFnmaddFloatX4 0# 1#
  26# -> wFnmaddFloatX4 1# 0#
  27# -> wFnmaddFloatX4 1# 1#
  28# -> wFnmaddFloatX4 2# 0#
  29# -> wFnmaddFloatX4 2# 1#
  30# -> wFnmaddFloatX4 3# 0#
  31# -> wFnmaddFloatX4 3# 1#
  32# -> wFnmaddFloatX4 4# 0#
  33# -> wFnmaddFloatX4 4# 1#
  34# -> wFnmaddFloatX4 5# 0#
  35# -> wFnmaddFloatX4 5# 1#
  36# -> wFnmsubFloatX4 0# 0#
  37# -> wFnmsubFloatX4 0# 1#
  38# -> wFnmsubFloatX4 1# 0#
  39# -> wFnmsubFloatX4 1# 1#
  40# -> wFnmsubFloatX4 2# 0#
  41# -> wFnmsubFloatX4 2# 1#
  42# -> wFnmsubFloatX4 3# 0#
  43# -> wFnmsubFloatX4 3# 1#
  44# -> wFnmsubFloatX4 4# 0#
  45# -> wFnmsubFloatX4 4# 1#
  46# -> wFnmsubFloatX4 5# 0#
  47# -> wFnmsubFloatX4 5# 1#
  48# -> wFmaddFloatX8 0# 0#
  49# -> wFmaddFloatX8 0# 1#
  50# -> wFmaddFloatX8 1# 0#
  51# -> wFmaddFloatX8 1# 1#
  52# -> wFmaddFloatX8 2# 0#
  53# -> wFmaddFloatX8 2# 1#
  54# -> wFmaddFloatX8 3# 0#
  55# -> wFmaddFloatX8 3# 1#
  56# -> wFmaddFloatX8 4# 0#
  57# -> wFmaddFloatX8 4# 1#
  58# -> wFmaddFloatX8 5# 0#
  59# -> wFmaddFloatX8 5# 1#
  60# -> wFmsubFloatX8 0# 0#
  61# -> wFmsubFloatX8 0# 1#
  62# -> wFmsubFloatX8 1# 0#
  63# -> wFmsubFloatX8 1# 1#
  64# -> wFmsubFloatX8 2# 0#
  65# -> wFmsubFloatX8 2# 1#
  66# -> wFmsubFloatX8 3# 0#
  67# -> wFmsubFloatX8 3# 1#
  68# -> wFmsubFloatX8 4# 0#
  69# -> wFmsubFloatX8 4# 1#
  70# -> wFmsubFloatX8 5# 0#
  71# -> wFmsubFloatX8 5# 1#
  72# -> wFnmaddFloatX8 0# 0#
  73# -> wFnmaddFloatX8 0# 1#
  74# -> wFnmaddFloatX8 1# 0#
  75# -> wFnmaddFloatX8 1# 1#
  76# -> wFnmaddFloatX8 2# 0#
  77# -> wFnmaddFloatX8 2# 1#
  78# -> wFnmaddFloatX8 3# 0#
  79# -> wFnmaddFloatX8 3# 1#
  80# -> wFnmaddFloatX8 4# 0#
  81# -> wFnmaddFloatX8 4# 1#
  82# -> wFnmaddFloatX8 5# 0#
  83# -> wFnmaddFloatX8 5# 1#
  84# -> wFnmsubFloatX8 0# 0#
  85# -> wFnmsubFloatX8 0# 1#
  86# -> wFnmsubFloatX8 1# 0#
  87# -> wFnmsubFloatX8 1# 1#
  88# -> wFnmsubFloatX8 2# 0#
  89# -> wFnmsubFloatX8 2# 1#
  90# -> wFnmsubFloatX8 3# 0#
  91# -> wFnmsubFloatX8 3# 1#
  92# -> wFnmsubFloatX8 4# 0#
  93# -> wFnmsubFloatX8 4# 1#
  94# -> wFnmsubFloatX8 5# 0#
  95# -> wFnmsubFloatX8 5# 1#
  96# -> wFmaddFloatX16 0# 0#
  97# -> wFmaddFloatX16 0# 1#
  98# -> wFmaddFloatX16 1# 0#
  99# -> wFmaddFloatX16 1# 1#
  100# -> wFmaddFloatX16 2# 0#
  101# -> wFmaddFloatX16 2# 1#
  102# -> wFmaddFloatX16 3# 0#
  103# -> wFmaddFloatX16 3# 1#
  104# -> wFmaddFloatX16 4# 0#
  105# -> wFmaddFloatX16 4# 1#
  106# -> wFmaddFloatX16 5# 0#
  107# -> wFmaddFloatX16 5# 1#
  108# -> wFmsubFloatX16 0# 0#
  109# -> wFmsubFloatX16 0# 1#
  110# -> wFmsubFloatX16 1# 0#
  111# -> wFmsubFloatX16 1# 1#
  112# -> wFmsubFloatX16 2# 0#
  113# -> wFmsubFloatX16 2# 1#
  114# -> wFmsubFloatX16 3# 0#
  115# -> wFmsubFloatX16 3# 1#
  116# -> wFmsubFloatX16 4# 0#
  117# -> wFmsubFloatX16 4# 1#
  118# -> wFmsubFloatX16 5# 0#
  119# -> wFmsubFloatX16 5# 1#
  120# -> wFnmaddFloatX16 0# 0#
  121# -> wFnmaddFloatX16 0# 1#
  122# -> wFnmaddFloatX16 1# 0#
  123# -> wFnmaddFloatX16 1# 1#
  124# -> wFnmaddFloatX16 2# 0#
  125# -> wFnmaddFloatX16 2# 1#
  126# -> wFnmaddFloatX16 3# 0#
  127# -> wFnmaddFloatX16 3# 1#
  128# -> wFnmaddFloatX16 4# 0#
  129# -> wFnmaddFloatX16 4# 1#
  130# -> wFnmaddFloatX16 5# 0#
  131# -> wFnmaddFloatX16 5# 1#
  132# -> wFnmsubFloatX16 0# 0#
  133# -> wFnmsubFloatX16 0# 1#
  134# -> wFnmsubFloatX16 1# 0#
  135# -> wFnmsubFloatX16 1# 1#
  136# -> wFnmsubFloatX16 2# 0#
  137# -> wFnmsubFloatX16 2# 1#
  138# -> wFnmsubFloatX16 3# 0#
  139# -> wFnmsubFloatX16 3# 1#
  140# -> wFnmsubFloatX16 4# 0#
  141# -> wFnmsubFloatX16 4# 1#
  142# -> wFnmsubFloatX16 5# 0#
  143# -> wFnmsubFloatX16 5# 1#
  144# -> wFmaddDoubleX2 0# 0#
  145# -> wFmaddDoubleX2 0# 1#
  146# -> wFmaddDoubleX2 1# 0#
  147# -> wFmaddDoubleX2 1# 1#
  148# -> wFmaddDoubleX2 2# 0#
  149# -> wFmaddDoubleX2 2# 1#
  150# -> wFmaddDoubleX2 3# 0#
  151# -> wFmaddDoubleX2 3# 1#
  152# -> wFmaddDoubleX2 4# 0#
  153# -> wFmaddDoubleX2 4# 1#
  154# -> wFmaddDoubleX2 5# 0#
  155# -> wFmaddDoubleX2 5# 1#
  156# -> wFmsubDoubleX2 0# 0#
  157# -> wFmsubDoubleX2 0# 1#
  158# -> wFmsubDoubleX2 1# 0#
  159# -> wFmsubDoubleX2 1# 1#
  160# -> wFmsubDoubleX2 2# 0#
  161# -> wFmsubDoubleX2 2# 1#
  162# -> wFmsubDoubleX2 3# 0#
  163# -> wFmsubDoubleX2 3# 1#
  164# -> wFmsubDoubleX2 4# 0#
  165# -> wFmsubDoubleX2 4# 1#
  166# -> wFmsubDoubleX2 5# 0#
  167# -> wFmsubDoubleX2 5# 1#
  168# -> wFnmaddDoubleX2 0# 0#
  169# -> wFnmaddDoubleX2 0# 1#
  170# -> wFnmaddDoubleX2 1# 0#
  171# -> wFnmaddDoubleX2 1# 1#
  172# -> wFnmaddDoubleX2 2# 0#
  173# -> wFnmaddDoubleX2 2# 1#
  174# -> wFnmaddDoubleX2 3# 0#
  175# -> wFnmaddDoubleX2 3# 1#
  176# -> wFnmaddDoubleX2 4# 0#
  177# -> wFnmaddDoubleX2 4# 1#
  178# -> wFnmaddDoubleX2 5# 0#
  179# -> wFnmaddDoubleX2 5# 1#
  180# -> wFnmsubDoubleX2 0# 0#
  181# -> wFnmsubDoubleX2 0# 1#
  182# -> wFnmsubDoubleX2 1# 0#
  183# -> wFnmsubDoubleX2 1# 1#
  184# -> wFnmsubDoubleX2 2# 0#
  185# -> wFnmsubDoubleX2 2# 1#
  186# -> wFnmsubDoubleX2 3# 0#
  187# -> wFnmsubDoubleX2 3# 1#
  188# -> wFnmsubDoubleX2 4# 0#
  189# -> wFnmsubDoubleX2 4# 1#
  190# -> wFnmsubDoubleX2 5# 0#
  191# -> wFnmsubDoubleX2 5# 1#
  192# -> wFmaddDoubleX4 0# 0#
  193# -> wFmaddDoubleX4 0# 1#
  194# -> wFmaddDoubleX4 1# 0#
  195# -> wFmaddDoubleX4 1# 1#
  196# -> wFmaddDoubleX4 2# 0#
  197# -> wFmaddDoubleX4 2# 1#
  198# -> wFmaddDoubleX4 3# 0#
  199# -> wFmaddDoubleX4 3# 1#
  200# -> wFmaddDoubleX4 4# 0#
  201# -> wFmaddDoubleX4 4# 1#
  202# -> wFmaddDoubleX4 5# 0#
  203# -> wFmaddDoubleX4 5# 1#
  204# -> wFmsubDoubleX4 0# 0#
  205# -> wFmsubDoubleX4 0# 1#
  206# -> wFmsubDoubleX4 1# 0#
  207# -> wFmsubDoubleX4 1# 1#
  208# -> wFmsubDoubleX4 2# 0#
  209# -> wFmsubDoubleX4 2# 1#
  210# -> wFmsubDoubleX4 3# 0#
  211# -> wFmsubDoubleX4 3# 1#
  212# -> wFmsubDoubleX4 4# 0#
  213# -> wFmsubDoubleX4 4# 1#
  214# -> wFmsubDoubleX4 5# 0#
  215# -> wFmsubDoubleX4 5# 1#
  216# -> wFnmaddDoubleX4 0# 0#
  217# -> wFnmaddDoubleX4 0# 1#
  218# -> wFnmaddDoubleX4 1# 0#
  219# -> wFnmaddDoubleX4 1# 1#
  220# -> wFnmaddDoubleX4 2# 0#
  221# -> wFnmaddDoubleX4 2# 1#
  222# -> wFnmaddDoubleX4 3# 0#
  223# -> wFnmaddDoubleX4 3# 1#
  224# -> wFnmaddDoubleX4 4# 0#
  225# -> wFnmaddDoubleX4 4# 1#
  226# -> wFnmaddDoubleX4 5# 0#
  227# -> wFnmaddDoubleX4 5# 1#
  228# -> wFnmsubDoubleX4 0# 0#
  229# -> wFnmsubDoubleX4 0# 1#
  230# -> wFnmsubDoubleX4 1# 0#
  231# -> wFnmsubDoubleX4 1# 1#
  232# -> wFnmsubDoubleX4 2# 0#
  233# -> wFnmsubDoubleX4 2# 1#
  234# -> wFnmsubDoubleX4 3# 0#
  235# -> wFnmsubDoubleX4 3# 1#
  236# -> wFnmsubDoubleX4 4# 0#
  237# -> wFnmsubDoubleX4 4# 1#
  238# -> wFnmsubDoubleX4 5# 0#
  239# -> wFnmsubDoubleX4 5# 1#
  240# -> wFmaddDoubleX8 0# 0#
  241# -> wFmaddDoubleX8 0# 1#
  242# -> wFmaddDoubleX8 1# 0#
  243# -> wFmaddDoubleX8 1# 1#
  244# -> wFmaddDoubleX8 2# 0#
  245# -> wFmaddDoubleX8 2# 1#
  246# -> wFmaddDoubleX8 3# 0#
  247# -> wFmaddDoubleX8 3# 1#
  248# -> wFmaddDoubleX8 4# 0#
  249# -> wFmaddDoubleX8 4# 1#
  250# -> wFmaddDoubleX8 5# 0#
  251# -> wFmaddDoubleX8 5# 1#
  252# -> wFmsubDoubleX8 0# 0#
  253# -> wFmsubDoubleX8 0# 1#
  254# -> wFmsubDoubleX8 1# 0#
  255# -> wFmsubDoubleX8 1# 1#
  256# -> wFmsubDoubleX8 2# 0#
  257# -> wFmsubDoubleX8 2# 1#
  258# -> wFmsubDoubleX8 3# 0#
  259# -> wFmsubDoubleX8 3# 1#
  260# -> wFmsubDoubleX8 4# 0#
  261# -> wFmsubDoubleX8 4# 1#
  262# -> wFmsubDoubleX8 5# 0#
  263# -> wFmsubDoubleX8 5# 1#
  264# -> wFnmaddDoubleX8 0# 0#
  265# -> wFnmaddDoubleX8 0# 1#
  266# -> wFnmaddDoubleX8 1# 0#
  267# -> wFnmaddDoubleX8 1# 1#
  268# -> wFnmaddDoubleX8 2# 0#
  269# -> wFnmaddDoubleX8 2# 1#
  270# -> wFnmaddDoubleX8 3# 0#
  271# -> wFnmaddDoubleX8 3# 1#
  272# -> wFnmaddDoubleX8 4# 0#
  273# -> wFnmaddDoubleX8 4# 1#
  274# -> wFnmaddDoubleX8 5# 0#
  275# -> wFnmaddDoubleX8 5# 1#
  276# -> wFnmsubDoubleX8 0# 0#
  277# -> wFnmsubDoubleX8 0# 1#
  278# -> wFnmsubDoubleX8 1# 0#
  279# -> wFnmsubDoubleX8 1# 1#
  280# -> wFnmsubDoubleX8 2# 0#
  281# -> wFnmsubDoubleX8 2# 1#
  282# -> wFnmsubDoubleX8 3# 0#
  283# -> wFnmsubDoubleX8 3# 1#
  284# -> wFnmsubDoubleX8 4# 0#
  285# -> wFnmsubDoubleX8 4# 1#
  286# -> wFnmsubDoubleX8 5# 0#
  287# -> wFnmsubDoubleX8 5# 1#
  288# -> wMinInt8X16 0# 0#
  289# -> wMinInt8X16 1# 0#
  290# -> wMinInt8X16 2# 0#
  291# -> wMinInt8X16 3# 0#
  292# -> wMaxInt8X16 0# 0#
  293# -> wMaxInt8X16 1# 0#
  294# -> wMaxInt8X16 2# 0#
  295# -> wMaxInt8X16 3# 0#
  296# -> wMinInt16X8 0# 0#
  297# -> wMinInt16X8 1# 0#
  298# -> wMinInt16X8 2# 0#
  299# -> wMinInt16X8 3# 0#
  300# -> wMaxInt16X8 0# 0#
  301# -> wMaxInt16X8 1# 0#
  302# -> wMaxInt16X8 2# 0#
  303# -> wMaxInt16X8 3# 0#
  304# -> wMinInt32X4 0# 0#
  305# -> wMinInt32X4 1# 0#
  306# -> wMinInt32X4 2# 0#
  307# -> wMinInt32X4 3# 0#
  308# -> wMaxInt32X4 0# 0#
  309# -> wMaxInt32X4 1# 0#
  310# -> wMaxInt32X4 2# 0#
  311# -> wMaxInt32X4 3# 0#
  312# -> wMinInt64X2 0# 0#
  313# -> wMinInt64X2 1# 0#
  314# -> wMinInt64X2 2# 0#
  315# -> wMinInt64X2 3# 0#
  316# -> wMaxInt64X2 0# 0#
  317# -> wMaxInt64X2 1# 0#
  318# -> wMaxInt64X2 2# 0#
  319# -> wMaxInt64X2 3# 0#
  320# -> wMinWord8X16 0# 0#
  321# -> wMinWord8X16 1# 0#
  322# -> wMinWord8X16 2# 0#
  323# -> wMinWord8X16 3# 0#
  324# -> wMaxWord8X16 0# 0#
  325# -> wMaxWord8X16 1# 0#
  326# -> wMaxWord8X16 2# 0#
  327# -> wMaxWord8X16 3# 0#
  328# -> wMinWord16X8 0# 0#
  329# -> wMinWord16X8 1# 0#
  330# -> wMinWord16X8 2# 0#
  331# -> wMinWord16X8 3# 0#
  332# -> wMaxWord16X8 0# 0#
  333# -> wMaxWord16X8 1# 0#
  334# -> wMaxWord16X8 2# 0#
  335# -> wMaxWord16X8 3# 0#
  336# -> wMinWord32X4 0# 0#
  337# -> wMinWord32X4 1# 0#
  338# -> wMinWord32X4 2# 0#
  339# -> wMinWord32X4 3# 0#
  340# -> wMaxWord32X4 0# 0#
  341# -> wMaxWord32X4 1# 0#
  342# -> wMaxWord32X4 2# 0#
  343# -> wMaxWord32X4 3# 0#
  344# -> wMinWord64X2 0# 0#
  345# -> wMinWord64X2 1# 0#
  346# -> wMinWord64X2 2# 0#
  347# -> wMinWord64X2 3# 0#
  348# -> wMaxWord64X2 0# 0#
  349# -> wMaxWord64X2 1# 0#
  350# -> wMaxWord64X2 2# 0#
  351# -> wMaxWord64X2 3# 0#
  352# -> wMinFloatX4 0# 0#
  353# -> wMinFloatX4 0# 1#
  354# -> wMinFloatX4 1# 0#
  355# -> wMinFloatX4 1# 1#
  356# -> wMinFloatX4 2# 0#
  357# -> wMinFloatX4 2# 1#
  358# -> wMinFloatX4 3# 0#
  359# -> wMinFloatX4 3# 1#
  360# -> wMinFloatX4 4# 0#
  361# -> wMinFloatX4 4# 1#
  362# -> wMaxFloatX4 0# 0#
  363# -> wMaxFloatX4 0# 1#
  364# -> wMaxFloatX4 1# 0#
  365# -> wMaxFloatX4 1# 1#
  366# -> wMaxFloatX4 2# 0#
  367# -> wMaxFloatX4 2# 1#
  368# -> wMaxFloatX4 3# 0#
  369# -> wMaxFloatX4 3# 1#
  370# -> wMaxFloatX4 4# 0#
  371# -> wMaxFloatX4 4# 1#
  372# -> wMinDoubleX2 0# 0#
  373# -> wMinDoubleX2 0# 1#
  374# -> wMinDoubleX2 1# 0#
  375# -> wMinDoubleX2 1# 1#
  376# -> wMinDoubleX2 2# 0#
  377# -> wMinDoubleX2 2# 1#
  378# -> wMinDoubleX2 3# 0#
  379# -> wMinDoubleX2 3# 1#
  380# -> wMinDoubleX2 4# 0#
  381# -> wMinDoubleX2 4# 1#
  382# -> wMaxDoubleX2 0# 0#
  383# -> wMaxDoubleX2 0# 1#
  384# -> wMaxDoubleX2 1# 0#
  385# -> wMaxDoubleX2 1# 1#
  386# -> wMaxDoubleX2 2# 0#
  387# -> wMaxDoubleX2 2# 1#
  388# -> wMaxDoubleX2 3# 0#
  389# -> wMaxDoubleX2 3# 1#
  390# -> wMaxDoubleX2 4# 0#
  391# -> wMaxDoubleX2 4# 1#
  392# -> wMinInt8X32 0# 0#
  393# -> wMinInt8X32 1# 0#
  394# -> wMinInt8X32 2# 0#
  395# -> wMinInt8X32 3# 0#
  396# -> wMaxInt8X32 0# 0#
  397# -> wMaxInt8X32 1# 0#
  398# -> wMaxInt8X32 2# 0#
  399# -> wMaxInt8X32 3# 0#
  400# -> wMinInt16X16 0# 0#
  401# -> wMinInt16X16 1# 0#
  402# -> wMinInt16X16 2# 0#
  403# -> wMinInt16X16 3# 0#
  404# -> wMaxInt16X16 0# 0#
  405# -> wMaxInt16X16 1# 0#
  406# -> wMaxInt16X16 2# 0#
  407# -> wMaxInt16X16 3# 0#
  408# -> wMinInt32X8 0# 0#
  409# -> wMinInt32X8 1# 0#
  410# -> wMinInt32X8 2# 0#
  411# -> wMinInt32X8 3# 0#
  412# -> wMaxInt32X8 0# 0#
  413# -> wMaxInt32X8 1# 0#
  414# -> wMaxInt32X8 2# 0#
  415# -> wMaxInt32X8 3# 0#
  416# -> wMinInt64X4 0# 0#
  417# -> wMinInt64X4 1# 0#
  418# -> wMinInt64X4 2# 0#
  419# -> wMinInt64X4 3# 0#
  420# -> wMaxInt64X4 0# 0#
  421# -> wMaxInt64X4 1# 0#
  422# -> wMaxInt64X4 2# 0#
  423# -> wMaxInt64X4 3# 0#
  424# -> wMinWord8X32 0# 0#
  425# -> wMinWord8X32 1# 0#
  426# -> wMinWord8X32 2# 0#
  427# -> wMinWord8X32 3# 0#
  428# -> wMaxWord8X32 0# 0#
  429# -> wMaxWord8X32 1# 0#
  430# -> wMaxWord8X32 2# 0#
  431# -> wMaxWord8X32 3# 0#
  432# -> wMinWord16X16 0# 0#
  433# -> wMinWord16X16 1# 0#
  434# -> wMinWord16X16 2# 0#
  435# -> wMinWord16X16 3# 0#
  436# -> wMaxWord16X16 0# 0#
  437# -> wMaxWord16X16 1# 0#
  438# -> wMaxWord16X16 2# 0#
  439# -> wMaxWord16X16 3# 0#
  440# -> wMinWord32X8 0# 0#
  441# -> wMinWord32X8 1# 0#
  442# -> wMinWord32X8 2# 0#
  443# -> wMinWord32X8 3# 0#
  444# -> wMaxWord32X8 0# 0#
  445# -> wMaxWord32X8 1# 0#
  446# -> wMaxWord32X8 2# 0#
  447# -> wMaxWord32X8 3# 0#
  448# -> wMinWord64X4 0# 0#
  449# -> wMinWord64X4 1# 0#
  450# -> wMinWord64X4 2# 0#
  451# -> wMinWord64X4 3# 0#
  452# -> wMaxWord64X4 0# 0#
  453# -> wMaxWord64X4 1# 0#
  454# -> wMaxWord64X4 2# 0#
  455# -> wMaxWord64X4 3# 0#
  456# -> wMinFloatX8 0# 0#
  457# -> wMinFloatX8 0# 1#
  458# -> wMinFloatX8 1# 0#
  459# -> wMinFloatX8 1# 1#
  460# -> wMinFloatX8 2# 0#
  461# -> wMinFloatX8 2# 1#
  462# -> wMinFloatX8 3# 0#
  463# -> wMinFloatX8 3# 1#
  464# -> wMinFloatX8 4# 0#
  465# -> wMinFloatX8 4# 1#
  466# -> wMaxFloatX8 0# 0#
  467# -> wMaxFloatX8 0# 1#
  468# -> wMaxFloatX8 1# 0#
  469# -> wMaxFloatX8 1# 1#
  470# -> wMaxFloatX8 2# 0#
  471# -> wMaxFloatX8 2# 1#
  472# -> wMaxFloatX8 3# 0#
  473# -> wMaxFloatX8 3# 1#
  474# -> wMaxFloatX8 4# 0#
  475# -> wMaxFloatX8 4# 1#
  476# -> wMinDoubleX4 0# 0#
  477# -> wMinDoubleX4 0# 1#
  478# -> wMinDoubleX4 1# 0#
  479# -> wMinDoubleX4 1# 1#
  480# -> wMinDoubleX4 2# 0#
  481# -> wMinDoubleX4 2# 1#
  482# -> wMinDoubleX4 3# 0#
  483# -> wMinDoubleX4 3# 1#
  484# -> wMinDoubleX4 4# 0#
  485# -> wMinDoubleX4 4# 1#
  486# -> wMaxDoubleX4 0# 0#
  487# -> wMaxDoubleX4 0# 1#
  488# -> wMaxDoubleX4 1# 0#
  489# -> wMaxDoubleX4 1# 1#
  490# -> wMaxDoubleX4 2# 0#
  491# -> wMaxDoubleX4 2# 1#
  492# -> wMaxDoubleX4 3# 0#
  493# -> wMaxDoubleX4 3# 1#
  494# -> wMaxDoubleX4 4# 0#
  495# -> wMaxDoubleX4 4# 1#
  496# -> wMinInt8X64 0# 0#
  497# -> wMinInt8X64 1# 0#
  498# -> wMinInt8X64 2# 0#
  499# -> wMinInt8X64 3# 0#
  500# -> wMaxInt8X64 0# 0#
  501# -> wMaxInt8X64 1# 0#
  502# -> wMaxInt8X64 2# 0#
  503# -> wMaxInt8X64 3# 0#
  504# -> wMinInt16X32 0# 0#
  505# -> wMinInt16X32 1# 0#
  506# -> wMinInt16X32 2# 0#
  507# -> wMinInt16X32 3# 0#
  508# -> wMaxInt16X32 0# 0#
  509# -> wMaxInt16X32 1# 0#
  510# -> wMaxInt16X32 2# 0#
  511# -> wMaxInt16X32 3# 0#
  512# -> wMinInt32X16 0# 0#
  513# -> wMinInt32X16 1# 0#
  514# -> wMinInt32X16 2# 0#
  515# -> wMinInt32X16 3# 0#
  516# -> wMaxInt32X16 0# 0#
  517# -> wMaxInt32X16 1# 0#
  518# -> wMaxInt32X16 2# 0#
  519# -> wMaxInt32X16 3# 0#
  520# -> wMinInt64X8 0# 0#
  521# -> wMinInt64X8 1# 0#
  522# -> wMinInt64X8 2# 0#
  523# -> wMinInt64X8 3# 0#
  524# -> wMaxInt64X8 0# 0#
  525# -> wMaxInt64X8 1# 0#
  526# -> wMaxInt64X8 2# 0#
  527# -> wMaxInt64X8 3# 0#
  528# -> wMinWord8X64 0# 0#
  529# -> wMinWord8X64 1# 0#
  530# -> wMinWord8X64 2# 0#
  531# -> wMinWord8X64 3# 0#
  532# -> wMaxWord8X64 0# 0#
  533# -> wMaxWord8X64 1# 0#
  534# -> wMaxWord8X64 2# 0#
  535# -> wMaxWord8X64 3# 0#
  536# -> wMinWord16X32 0# 0#
  537# -> wMinWord16X32 1# 0#
  538# -> wMinWord16X32 2# 0#
  539# -> wMinWord16X32 3# 0#
  540# -> wMaxWord16X32 0# 0#
  541# -> wMaxWord16X32 1# 0#
  542# -> wMaxWord16X32 2# 0#
  543# -> wMaxWord16X32 3# 0#
  544# -> wMinWord32X16 0# 0#
  545# -> wMinWord32X16 1# 0#
  546# -> wMinWord32X16 2# 0#
  547# -> wMinWord32X16 3# 0#
  548# -> wMaxWord32X16 0# 0#
  549# -> wMaxWord32X16 1# 0#
  550# -> wMaxWord32X16 2# 0#
  551# -> wMaxWord32X16 3# 0#
  552# -> wMinWord64X8 0# 0#
  553# -> wMinWord64X8 1# 0#
  554# -> wMinWord64X8 2# 0#
  555# -> wMinWord64X8 3# 0#
  556# -> wMaxWord64X8 0# 0#
  557# -> wMaxWord64X8 1# 0#
  558# -> wMaxWord64X8 2# 0#
  559# -> wMaxWord64X8 3# 0#
  560# -> wMinFloatX16 0# 0#
  561# -> wMinFloatX16 0# 1#
  562# -> wMinFloatX16 1# 0#
  563# -> wMinFloatX16 1# 1#
  564# -> wMinFloatX16 2# 0#
  565# -> wMinFloatX16 2# 1#
  566# -> wMinFloatX16 3# 0#
  567# -> wMinFloatX16 3# 1#
  568# -> wMinFloatX16 4# 0#
  569# -> wMinFloatX16 4# 1#
  570# -> wMaxFloatX16 0# 0#
  571# -> wMaxFloatX16 0# 1#
  572# -> wMaxFloatX16 1# 0#
  573# -> wMaxFloatX16 1# 1#
  574# -> wMaxFloatX16 2# 0#
  575# -> wMaxFloatX16 2# 1#
  576# -> wMaxFloatX16 3# 0#
  577# -> wMaxFloatX16 3# 1#
  578# -> wMaxFloatX16 4# 0#
  579# -> wMaxFloatX16 4# 1#
  580# -> wMinDoubleX8 0# 0#
  581# -> wMinDoubleX8 0# 1#
  582# -> wMinDoubleX8 1# 0#
  583# -> wMinDoubleX8 1# 1#
  584# -> wMinDoubleX8 2# 0#
  585# -> wMinDoubleX8 2# 1#
  586# -> wMinDoubleX8 3# 0#
  587# -> wMinDoubleX8 3# 1#
  588# -> wMinDoubleX8 4# 0#
  589# -> wMinDoubleX8 4# 1#
  590# -> wMaxDoubleX8 0# 0#
  591# -> wMaxDoubleX8 0# 1#
  592# -> wMaxDoubleX8 1# 0#
  593# -> wMaxDoubleX8 1# 1#
  594# -> wMaxDoubleX8 2# 0#
  595# -> wMaxDoubleX8 2# 1#
  596# -> wMaxDoubleX8 3# 0#
  597# -> wMaxDoubleX8 3# 1#
  598# -> wMaxDoubleX8 4# 0#
  599# -> wMaxDoubleX8 4# 1#
  _ -> -1#
