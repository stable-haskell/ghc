-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD FMA edge-case consumers (sources only, coordinator runs the
-- GHC/native legs). 24 NOINLINE workers cover every concrete FMA name:
-- fmadd/fmsub/fnmadd/fnmsub over FloatX4/X8/X16, DoubleX2/X4/X8. Each worker
-- takes a runtime edge-class selector (c) and an observation selector (obs);
-- lane inputs are computed from those selectors (never top-level unlifted
-- constants) so every primop application survives to JSTG at -O0 and -O1.
--
-- Edge classes (frozen before capture): c 0 is a NaN mix (payload/sign
-- variety on X/Y, all-NaN Z, so every output lane is NaN for every op);
-- c 1 is a signed-zero mix (parity-built -0/+0 lanes exercising exact
-- zero-sign rules); c 2 is a subnormal mix (min/max-subnormal and small
-- normals with bounded magnitudes, so every output lane is finite for
-- every op); c 3 is an infinity mix (inf*0 invalid lanes plus inf+(-inf)
-- cancellation lanes with per-op deducible NaN counts).
--
-- Observation policy (mirrors the delivered vecfmaminmax corpus): obs 0 is
-- an index-weighted wrapping Word sum over result-lane raw bits with NaN
-- lanes mapped to the canonical NaN (exact comparison); obs 1 is the NaN
-- lane count (classification-only: payload/sign unconstrained).
--
-- Disjointness: this module, its e-prefixed workers, its eBld input
-- builders, and its flat case space (0-191) are disjoint from every
-- delivered vecfmaminmax path (VecFmaMinMaxSlice/Model, w-/m-/bFma-
-- namespaces, Vfmm JSON fixtures, reg_cases). This file adds edge
-- consumers only; it neither copies nor modifies the retained repaired
-- Slice oracle or the retained 8-file JSON identity.
--
-- Repair lesson applied (retained FMA-HS fix): nested primop-built
-- arguments use direct nested application, never (.) composition inside
-- unboxed tuples.
module VecFmaEdgeSlice (entry, caseCount) where

import GHC.Exts
-- Pinned GHC.Exts hides all 24 vector FMA names (base GHC/Exts.hs);
-- import them explicitly from GHC.Prim (pack/unpack/types stay via
-- GHC.Exts above).
import GHC.Prim
  ( fmaddDoubleX2#, fmaddDoubleX4#, fmaddDoubleX8#
  , fmaddFloatX16#, fmaddFloatX4#, fmaddFloatX8#
  , fmsubDoubleX2#, fmsubDoubleX4#, fmsubDoubleX8#
  , fmsubFloatX16#, fmsubFloatX4#, fmsubFloatX8#
  , fnmaddDoubleX2#, fnmaddDoubleX4#, fnmaddDoubleX8#
  , fnmaddFloatX16#, fnmaddFloatX4#, fnmaddFloatX8#
  , fnmsubDoubleX2#, fnmsubDoubleX4#, fnmsubDoubleX8#
  , fnmsubFloatX16#, fnmsubFloatX4#, fnmsubFloatX8#
  )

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

{-# NOINLINE eFmaddFloatX4 #-}
eFmaddFloatX4 :: Int# -> Int# -> Int#
eFmaddFloatX4 c obs =
  case unpackFloatX4# (fmaddFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE eFmsubFloatX4 #-}
eFmsubFloatX4 :: Int# -> Int# -> Int#
eFmsubFloatX4 c obs =
  case unpackFloatX4# (fmsubFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE eFnmaddFloatX4 #-}
eFnmaddFloatX4 :: Int# -> Int# -> Int#
eFnmaddFloatX4 c obs =
  case unpackFloatX4# (fnmaddFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE eFnmsubFloatX4 #-}
eFnmsubFloatX4 :: Int# -> Int# -> Int#
eFnmsubFloatX4 c obs =
  case unpackFloatX4# (fnmsubFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

{-# NOINLINE eFmaddFloatX8 #-}
eFmaddFloatX8 :: Int# -> Int# -> Int#
eFmaddFloatX8 c obs =
  case unpackFloatX8# (fmaddFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE eFmsubFloatX8 #-}
eFmsubFloatX8 :: Int# -> Int# -> Int#
eFmsubFloatX8 c obs =
  case unpackFloatX8# (fmsubFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE eFnmaddFloatX8 #-}
eFnmaddFloatX8 :: Int# -> Int# -> Int#
eFnmaddFloatX8 c obs =
  case unpackFloatX8# (fnmaddFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE eFnmsubFloatX8 #-}
eFnmsubFloatX8 :: Int# -> Int# -> Int#
eFnmsubFloatX8 c obs =
  case unpackFloatX8# (fnmsubFloatX8# (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX8 c 7#)) #)) (packFloatX8# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) }))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7) }

{-# NOINLINE eFnmaddFloatX16 #-}
eFnmaddFloatX16 :: Int# -> Int# -> Int#
eFnmaddFloatX16 c obs =
  case unpackFloatX16# (fnmaddFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE eFnmsubFloatX16 #-}
eFnmsubFloatX16 :: Int# -> Int# -> Int#
eFnmsubFloatX16 c obs =
  case unpackFloatX16# (fnmsubFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE eFmaddFloatX16 #-}
eFmaddFloatX16 :: Int# -> Int# -> Int#
eFmaddFloatX16 c obs =
  case unpackFloatX16# (fmaddFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE eFmsubFloatX16 #-}
eFmsubFloatX16 :: Int# -> Int# -> Int#
eFmsubFloatX16 c obs =
  case unpackFloatX16# (fmsubFloatX16# (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldXFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldYFloatX16 c 15#)) #)) (packFloatX16# (# castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 0#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 1#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 2#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 3#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 4#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 5#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 6#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 7#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 8#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 9#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 10#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 11#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 12#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 13#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 14#)), castWord32ToFloat# (wordToWord32# (eBldZFloatX16 c 15#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case neFloat# a4 a4 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case neFloat# a5 a5 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case neFloat# a6 a6 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a6) })) (plusWord# (timesWord# (int2Word# 8#) (case neFloat# a7 a7 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a7) })) (plusWord# (timesWord# (int2Word# 9#) (case neFloat# a8 a8 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a8) })) (plusWord# (timesWord# (int2Word# 10#) (case neFloat# a9 a9 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a9) })) (plusWord# (timesWord# (int2Word# 11#) (case neFloat# a10 a10 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a10) })) (plusWord# (timesWord# (int2Word# 12#) (case neFloat# a11 a11 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a11) })) (plusWord# (timesWord# (int2Word# 13#) (case neFloat# a12 a12 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a12) })) (plusWord# (timesWord# (int2Word# 14#) (case neFloat# a13 a13 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a13) })) (plusWord# (timesWord# (int2Word# 15#) (case neFloat# a14 a14 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a14) })) (timesWord# (int2Word# 16#) (case neFloat# a15 a15 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a15) }))))))))))))))))) ; _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3 +# neFloat# a4 a4 +# neFloat# a5 a5 +# neFloat# a6 a6 +# neFloat# a7 a7 +# neFloat# a8 a8 +# neFloat# a9 a9 +# neFloat# a10 a10 +# neFloat# a11 a11 +# neFloat# a12 a12 +# neFloat# a13 a13 +# neFloat# a14 a14 +# neFloat# a15 a15) }

{-# NOINLINE eFmaddDoubleX8 #-}
eFmaddDoubleX8 :: Int# -> Int# -> Int#
eFmaddDoubleX8 c obs =
  case unpackDoubleX8# (fmaddDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE eFmsubDoubleX8 #-}
eFmsubDoubleX8 :: Int# -> Int# -> Int#
eFmsubDoubleX8 c obs =
  case unpackDoubleX8# (fmsubDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE eFnmaddDoubleX8 #-}
eFnmaddDoubleX8 :: Int# -> Int# -> Int#
eFnmaddDoubleX8 c obs =
  case unpackDoubleX8# (fnmaddDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE eFnmsubDoubleX8 #-}
eFnmsubDoubleX8 :: Int# -> Int# -> Int#
eFnmsubDoubleX8 c obs =
  case unpackDoubleX8# (fnmsubDoubleX8# (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX8 c 7#)) #)) (packDoubleX8# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 3#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 4#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 5#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 6#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX8 c 7#)) #))) of
      (# a0, a1, a2, a3, a4, a5, a6, a7 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (plusWord# (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) })) (plusWord# (timesWord# (int2Word# 5#) (case (a4 /=## a4) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a4) })) (plusWord# (timesWord# (int2Word# 6#) (case (a5 /=## a5) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a5) })) (plusWord# (timesWord# (int2Word# 7#) (case (a6 /=## a6) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a6) })) (timesWord# (int2Word# 8#) (case (a7 /=## a7) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a7) }))))))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3) +# (a4 /=## a4) +# (a5 /=## a5) +# (a6 /=## a6) +# (a7 /=## a7)) }

{-# NOINLINE eFmaddDoubleX4 #-}
eFmaddDoubleX4 :: Int# -> Int# -> Int#
eFmaddDoubleX4 c obs =
  case unpackDoubleX4# (fmaddDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE eFmsubDoubleX4 #-}
eFmsubDoubleX4 :: Int# -> Int# -> Int#
eFmsubDoubleX4 c obs =
  case unpackDoubleX4# (fmsubDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE eFnmaddDoubleX4 #-}
eFnmaddDoubleX4 :: Int# -> Int# -> Int#
eFnmaddDoubleX4 c obs =
  case unpackDoubleX4# (fnmaddDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE eFnmsubDoubleX4 #-}
eFnmsubDoubleX4 :: Int# -> Int# -> Int#
eFnmsubDoubleX4 c obs =
  case unpackDoubleX4# (fnmsubDoubleX4# (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX4 c 3#)) #)) (packDoubleX4# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 1#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 2#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case (a2 /=## a2) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a2) })) (timesWord# (int2Word# 4#) (case (a3 /=## a3) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a3) }))))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1) +# (a2 /=## a2) +# (a3 /=## a3)) }

{-# NOINLINE eFmaddDoubleX2 #-}
eFmaddDoubleX2 :: Int# -> Int# -> Int#
eFmaddDoubleX2 c obs =
  case unpackDoubleX2# (fmaddDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE eFmsubDoubleX2 #-}
eFmsubDoubleX2 :: Int# -> Int# -> Int#
eFmsubDoubleX2 c obs =
  case unpackDoubleX2# (fmsubDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE eFnmaddDoubleX2 #-}
eFnmaddDoubleX2 :: Int# -> Int# -> Int#
eFnmaddDoubleX2 c obs =
  case unpackDoubleX2# (fnmaddDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

{-# NOINLINE eFnmsubDoubleX2 #-}
eFnmsubDoubleX2 :: Int# -> Int# -> Int#
eFnmsubDoubleX2 c obs =
  case unpackDoubleX2# (fnmsubDoubleX2# (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldXDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldYDoubleX2 c 1#)) #)) (packDoubleX2# (# castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 0#)), castWord64ToDouble# (wordToWord64# (eBldZDoubleX2 c 1#)) #))) of
      (# a0, a1 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case (a0 /=## a0) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a0) })) (timesWord# (int2Word# 2#) (case (a1 /=## a1) of { 1# -> 0x7FF8000000000000##; _ -> word64ToWord# (castDoubleToWord64# a1) }))) ; _ -> ((a0 /=## a0) +# (a1 /=## a1)) }

entry :: Int# -> Int#
entry n = case n of
  0# -> eFmaddFloatX4 0# 0#
  1# -> eFmaddFloatX4 0# 1#
  2# -> eFmaddFloatX4 1# 0#
  3# -> eFmaddFloatX4 1# 1#
  4# -> eFmaddFloatX4 2# 0#
  5# -> eFmaddFloatX4 2# 1#
  6# -> eFmaddFloatX4 3# 0#
  7# -> eFmaddFloatX4 3# 1#
  8# -> eFmsubFloatX4 0# 0#
  9# -> eFmsubFloatX4 0# 1#
  10# -> eFmsubFloatX4 1# 0#
  11# -> eFmsubFloatX4 1# 1#
  12# -> eFmsubFloatX4 2# 0#
  13# -> eFmsubFloatX4 2# 1#
  14# -> eFmsubFloatX4 3# 0#
  15# -> eFmsubFloatX4 3# 1#
  16# -> eFnmaddFloatX4 0# 0#
  17# -> eFnmaddFloatX4 0# 1#
  18# -> eFnmaddFloatX4 1# 0#
  19# -> eFnmaddFloatX4 1# 1#
  20# -> eFnmaddFloatX4 2# 0#
  21# -> eFnmaddFloatX4 2# 1#
  22# -> eFnmaddFloatX4 3# 0#
  23# -> eFnmaddFloatX4 3# 1#
  24# -> eFnmsubFloatX4 0# 0#
  25# -> eFnmsubFloatX4 0# 1#
  26# -> eFnmsubFloatX4 1# 0#
  27# -> eFnmsubFloatX4 1# 1#
  28# -> eFnmsubFloatX4 2# 0#
  29# -> eFnmsubFloatX4 2# 1#
  30# -> eFnmsubFloatX4 3# 0#
  31# -> eFnmsubFloatX4 3# 1#
  32# -> eFmaddFloatX8 0# 0#
  33# -> eFmaddFloatX8 0# 1#
  34# -> eFmaddFloatX8 1# 0#
  35# -> eFmaddFloatX8 1# 1#
  36# -> eFmaddFloatX8 2# 0#
  37# -> eFmaddFloatX8 2# 1#
  38# -> eFmaddFloatX8 3# 0#
  39# -> eFmaddFloatX8 3# 1#
  40# -> eFmsubFloatX8 0# 0#
  41# -> eFmsubFloatX8 0# 1#
  42# -> eFmsubFloatX8 1# 0#
  43# -> eFmsubFloatX8 1# 1#
  44# -> eFmsubFloatX8 2# 0#
  45# -> eFmsubFloatX8 2# 1#
  46# -> eFmsubFloatX8 3# 0#
  47# -> eFmsubFloatX8 3# 1#
  48# -> eFnmaddFloatX8 0# 0#
  49# -> eFnmaddFloatX8 0# 1#
  50# -> eFnmaddFloatX8 1# 0#
  51# -> eFnmaddFloatX8 1# 1#
  52# -> eFnmaddFloatX8 2# 0#
  53# -> eFnmaddFloatX8 2# 1#
  54# -> eFnmaddFloatX8 3# 0#
  55# -> eFnmaddFloatX8 3# 1#
  56# -> eFnmsubFloatX8 0# 0#
  57# -> eFnmsubFloatX8 0# 1#
  58# -> eFnmsubFloatX8 1# 0#
  59# -> eFnmsubFloatX8 1# 1#
  60# -> eFnmsubFloatX8 2# 0#
  61# -> eFnmsubFloatX8 2# 1#
  62# -> eFnmsubFloatX8 3# 0#
  63# -> eFnmsubFloatX8 3# 1#
  64# -> eFmaddFloatX16 0# 0#
  65# -> eFmaddFloatX16 0# 1#
  66# -> eFmaddFloatX16 1# 0#
  67# -> eFmaddFloatX16 1# 1#
  68# -> eFmaddFloatX16 2# 0#
  69# -> eFmaddFloatX16 2# 1#
  70# -> eFmaddFloatX16 3# 0#
  71# -> eFmaddFloatX16 3# 1#
  72# -> eFmsubFloatX16 0# 0#
  73# -> eFmsubFloatX16 0# 1#
  74# -> eFmsubFloatX16 1# 0#
  75# -> eFmsubFloatX16 1# 1#
  76# -> eFmsubFloatX16 2# 0#
  77# -> eFmsubFloatX16 2# 1#
  78# -> eFmsubFloatX16 3# 0#
  79# -> eFmsubFloatX16 3# 1#
  80# -> eFnmaddFloatX16 0# 0#
  81# -> eFnmaddFloatX16 0# 1#
  82# -> eFnmaddFloatX16 1# 0#
  83# -> eFnmaddFloatX16 1# 1#
  84# -> eFnmaddFloatX16 2# 0#
  85# -> eFnmaddFloatX16 2# 1#
  86# -> eFnmaddFloatX16 3# 0#
  87# -> eFnmaddFloatX16 3# 1#
  88# -> eFnmsubFloatX16 0# 0#
  89# -> eFnmsubFloatX16 0# 1#
  90# -> eFnmsubFloatX16 1# 0#
  91# -> eFnmsubFloatX16 1# 1#
  92# -> eFnmsubFloatX16 2# 0#
  93# -> eFnmsubFloatX16 2# 1#
  94# -> eFnmsubFloatX16 3# 0#
  95# -> eFnmsubFloatX16 3# 1#
  96# -> eFmaddDoubleX2 0# 0#
  97# -> eFmaddDoubleX2 0# 1#
  98# -> eFmaddDoubleX2 1# 0#
  99# -> eFmaddDoubleX2 1# 1#
  100# -> eFmaddDoubleX2 2# 0#
  101# -> eFmaddDoubleX2 2# 1#
  102# -> eFmaddDoubleX2 3# 0#
  103# -> eFmaddDoubleX2 3# 1#
  104# -> eFmsubDoubleX2 0# 0#
  105# -> eFmsubDoubleX2 0# 1#
  106# -> eFmsubDoubleX2 1# 0#
  107# -> eFmsubDoubleX2 1# 1#
  108# -> eFmsubDoubleX2 2# 0#
  109# -> eFmsubDoubleX2 2# 1#
  110# -> eFmsubDoubleX2 3# 0#
  111# -> eFmsubDoubleX2 3# 1#
  112# -> eFnmaddDoubleX2 0# 0#
  113# -> eFnmaddDoubleX2 0# 1#
  114# -> eFnmaddDoubleX2 1# 0#
  115# -> eFnmaddDoubleX2 1# 1#
  116# -> eFnmaddDoubleX2 2# 0#
  117# -> eFnmaddDoubleX2 2# 1#
  118# -> eFnmaddDoubleX2 3# 0#
  119# -> eFnmaddDoubleX2 3# 1#
  120# -> eFnmsubDoubleX2 0# 0#
  121# -> eFnmsubDoubleX2 0# 1#
  122# -> eFnmsubDoubleX2 1# 0#
  123# -> eFnmsubDoubleX2 1# 1#
  124# -> eFnmsubDoubleX2 2# 0#
  125# -> eFnmsubDoubleX2 2# 1#
  126# -> eFnmsubDoubleX2 3# 0#
  127# -> eFnmsubDoubleX2 3# 1#
  128# -> eFmaddDoubleX4 0# 0#
  129# -> eFmaddDoubleX4 0# 1#
  130# -> eFmaddDoubleX4 1# 0#
  131# -> eFmaddDoubleX4 1# 1#
  132# -> eFmaddDoubleX4 2# 0#
  133# -> eFmaddDoubleX4 2# 1#
  134# -> eFmaddDoubleX4 3# 0#
  135# -> eFmaddDoubleX4 3# 1#
  136# -> eFmsubDoubleX4 0# 0#
  137# -> eFmsubDoubleX4 0# 1#
  138# -> eFmsubDoubleX4 1# 0#
  139# -> eFmsubDoubleX4 1# 1#
  140# -> eFmsubDoubleX4 2# 0#
  141# -> eFmsubDoubleX4 2# 1#
  142# -> eFmsubDoubleX4 3# 0#
  143# -> eFmsubDoubleX4 3# 1#
  144# -> eFnmaddDoubleX4 0# 0#
  145# -> eFnmaddDoubleX4 0# 1#
  146# -> eFnmaddDoubleX4 1# 0#
  147# -> eFnmaddDoubleX4 1# 1#
  148# -> eFnmaddDoubleX4 2# 0#
  149# -> eFnmaddDoubleX4 2# 1#
  150# -> eFnmaddDoubleX4 3# 0#
  151# -> eFnmaddDoubleX4 3# 1#
  152# -> eFnmsubDoubleX4 0# 0#
  153# -> eFnmsubDoubleX4 0# 1#
  154# -> eFnmsubDoubleX4 1# 0#
  155# -> eFnmsubDoubleX4 1# 1#
  156# -> eFnmsubDoubleX4 2# 0#
  157# -> eFnmsubDoubleX4 2# 1#
  158# -> eFnmsubDoubleX4 3# 0#
  159# -> eFnmsubDoubleX4 3# 1#
  160# -> eFmaddDoubleX8 0# 0#
  161# -> eFmaddDoubleX8 0# 1#
  162# -> eFmaddDoubleX8 1# 0#
  163# -> eFmaddDoubleX8 1# 1#
  164# -> eFmaddDoubleX8 2# 0#
  165# -> eFmaddDoubleX8 2# 1#
  166# -> eFmaddDoubleX8 3# 0#
  167# -> eFmaddDoubleX8 3# 1#
  168# -> eFmsubDoubleX8 0# 0#
  169# -> eFmsubDoubleX8 0# 1#
  170# -> eFmsubDoubleX8 1# 0#
  171# -> eFmsubDoubleX8 1# 1#
  172# -> eFmsubDoubleX8 2# 0#
  173# -> eFmsubDoubleX8 2# 1#
  174# -> eFmsubDoubleX8 3# 0#
  175# -> eFmsubDoubleX8 3# 1#
  176# -> eFnmaddDoubleX8 0# 0#
  177# -> eFnmaddDoubleX8 0# 1#
  178# -> eFnmaddDoubleX8 1# 0#
  179# -> eFnmaddDoubleX8 1# 1#
  180# -> eFnmaddDoubleX8 2# 0#
  181# -> eFnmaddDoubleX8 2# 1#
  182# -> eFnmaddDoubleX8 3# 0#
  183# -> eFnmaddDoubleX8 3# 1#
  184# -> eFnmsubDoubleX8 0# 0#
  185# -> eFnmsubDoubleX8 0# 1#
  186# -> eFnmsubDoubleX8 1# 0#
  187# -> eFnmsubDoubleX8 1# 1#
  188# -> eFnmsubDoubleX8 2# 0#
  189# -> eFnmsubDoubleX8 2# 1#
  190# -> eFnmsubDoubleX8 3# 0#
  191# -> eFnmsubDoubleX8 3# 1#
  _ -> -1#
