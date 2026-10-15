-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- W2PROBE standalone 128-bit probe slice (sources only, coordinator runs
-- the pinned-GHC legs). Two NOINLINE workers cover exactly two concrete
-- names: fmaddFloatX4# (FloatX4, 128-bit) and minInt32X4# (Int32X4,
-- 128-bit). Each worker takes a runtime case selector and an observation
-- selector; lane inputs are computed from those selectors (never top-level
-- unlifted constants) so every primop application survives to JSTG at -O0
-- and -O1.
--
-- This probe is NARROW by construction: it contains no wide unpack
-- (no FloatX8/X16, DoubleX2/X4/X8, Int32X8/X16, or any other wide shape).
-- The general64 full-width hold stays: this file never imports
-- VecFmaMinMaxSlice and never reimplements its wide workers. The frozen
-- full corpus (VecFmaMinMaxSlice/Model, 84 workers, 600 cases) is untouched.
--
-- Observation policy (frozen, quoted from the full Slice): obs 0 is an
-- index-weighted wrapping Word sum over result-lane raw bits with NaN lanes
-- mapped to the canonical NaN (exact comparison); obs 1 (float only) is the
-- NaN lane count (classification-only: payload/sign unconstrained). Integer
-- lanes observe obs 0 only. Signed zeros are exact. MINMAX-FP-001 is held
-- (this probe has no FP min/max worker; the integer min uses signed order
-- per MINMAX-INT-001).
--
-- Probe case table (16 vector cases + committed default-arm probe):
-- pFmaddFloatX4: probe cases 0-11 (c 0..5 x obs 0..1)
-- pMinInt32X4: probe cases 12-15 (c 0..3, obs 0 only)
-- probe case 16: committed default-arm probe (default -1#, mirrors the full
-- corpus ModelMain row 600). Selectors above 16 hit the same default.
-- Input builders are shared by construction with
-- VecFmaMinMaxProbe128Model (one case table emits both files); the
-- independent leg is the vector primop path here versus the scalar
-- execution path there. This probe qualifies its selected rows ONLY: it is
-- not the 601-row corpus, not all 84 names, and not a native-vector
-- differential (HELD; separately labeled PENDING, never silently dropped).
module VecFmaMinMaxProbe128Slice (probeEntry, probeCaseCount) where

import GHC.Exts
import GHC.Prim

probeCaseCount :: Int
probeCaseCount = 16

-- pFmaddFloatX4: probe cases 0-11
-- pMinInt32X4: probe cases 12-15

pBldXFloatX4 :: Int# -> Int# -> Word#
pBldXFloatX4 c i = case c of
  0# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x1234##)
  1# -> case andI# i 1# of { 0# -> 0##; _ -> 0x80000000## }
  2# -> case andI# i 1# of { 0# -> 0x7F800000##; _ -> 0xFF800000## }
  3# -> plusWord# 0x7FC00000## (int2Word# i)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##

pBldYFloatX4 :: Int# -> Int# -> Word#
pBldYFloatX4 c i = case c of
  0# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0xABCD##)
  1# -> plusWord# 0x3F800000## (int2Word# i)
  2# -> plusWord# 0x40400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0x3F800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0x4B7FFFFF##
  5# -> 0x4B7FFFFF##
  _ -> 0##

pBldZFloatX4 :: Int# -> Int# -> Word#
pBldZFloatX4 c i = case c of
  0# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x1111##)
  1# -> plusWord# 0x1## (int2Word# i)
  2# -> plusWord# 0xC0400000## (timesWord# (int2Word# i) 0x100##)
  3# -> plusWord# 0xBF800000## (timesWord# (int2Word# i) 0x200##)
  4# -> 0xD77FFFFE##
  5# -> 0x577FFFFE##
  _ -> 0##

{-# NOINLINE pFmaddFloatX4 #-}
pFmaddFloatX4 :: Int# -> Int# -> Int#
pFmaddFloatX4 c obs =
  case unpackFloatX4# (fmaddFloatX4# (packFloatX4# (# castWord32ToFloat# (wordToWord32# (pBldXFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (pBldXFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (pBldXFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (pBldXFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (pBldYFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (pBldYFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (pBldYFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (pBldYFloatX4 c 3#)) #)) (packFloatX4# (# castWord32ToFloat# (wordToWord32# (pBldZFloatX4 c 0#)), castWord32ToFloat# (wordToWord32# (pBldZFloatX4 c 1#)), castWord32ToFloat# (wordToWord32# (pBldZFloatX4 c 2#)), castWord32ToFloat# (wordToWord32# (pBldZFloatX4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { 0# -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (case neFloat# a0 a0 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a0) })) (plusWord# (timesWord# (int2Word# 2#) (case neFloat# a1 a1 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a1) })) (plusWord# (timesWord# (int2Word# 3#) (case neFloat# a2 a2 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a2) })) (timesWord# (int2Word# 4#) (case neFloat# a3 a3 of { 1# -> 0x7FC00000##; _ -> word32ToWord# (castFloatToWord32# a3) }))))); _ -> (neFloat# a0 a0 +# neFloat# a1 a1 +# neFloat# a2 a2 +# neFloat# a3 a3) }

pBldAInt32X4 :: Int# -> Int# -> Word#
pBldAInt32X4 c i = case c of
  0# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  1# -> case andI# i 1# of { 0# -> 0x80000000##; _ -> 0x7FFFFFFF## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 1##) 0x9E3779B9##
  _ -> 0##

pBldBInt32X4 :: Int# -> Int# -> Word#
pBldBInt32X4 c i = case c of
  0# -> plusWord# 11## (timesWord# (int2Word# i) (int2Word# (negateInt# 5#)))
  1# -> case andI# i 1# of { 0# -> 0x7FFFFFFF##; _ -> 0x80000000## }
  2# -> plusWord# (int2Word# (negateInt# 7#)) (timesWord# (int2Word# i) 3##)
  3# -> timesWord# (plusWord# (int2Word# i) 3##) 0x85EBCA6B##
  _ -> 0##

{-# NOINLINE pMinInt32X4 #-}
pMinInt32X4 :: Int# -> Int# -> Int#
pMinInt32X4 c obs =
  case unpackInt32X4# (minInt32X4# (packInt32X4# (# intToInt32# (word2Int# (pBldAInt32X4 c 0#)), intToInt32# (word2Int# (pBldAInt32X4 c 1#)), intToInt32# (word2Int# (pBldAInt32X4 c 2#)), intToInt32# (word2Int# (pBldAInt32X4 c 3#)) #)) (packInt32X4# (# intToInt32# (word2Int# (pBldBInt32X4 c 0#)), intToInt32# (word2Int# (pBldBInt32X4 c 1#)), intToInt32# (word2Int# (pBldBInt32X4 c 2#)), intToInt32# (word2Int# (pBldBInt32X4 c 3#)) #))) of
      (# a0, a1, a2, a3 #) -> case obs of { _ -> word2Int# (plusWord# (timesWord# (int2Word# 1#) (int2Word# (int32ToInt# a0))) (plusWord# (timesWord# (int2Word# 2#) (int2Word# (int32ToInt# a1))) (plusWord# (timesWord# (int2Word# 3#) (int2Word# (int32ToInt# a2))) (timesWord# (int2Word# 4#) (int2Word# (int32ToInt# a3)))))) }

{-# NOINLINE probeEntry #-}
probeEntry :: Int# -> Int#
probeEntry n = case n of
  0# -> pFmaddFloatX4 0# 0#
  1# -> pFmaddFloatX4 0# 1#
  2# -> pFmaddFloatX4 1# 0#
  3# -> pFmaddFloatX4 1# 1#
  4# -> pFmaddFloatX4 2# 0#
  5# -> pFmaddFloatX4 2# 1#
  6# -> pFmaddFloatX4 3# 0#
  7# -> pFmaddFloatX4 3# 1#
  8# -> pFmaddFloatX4 4# 0#
  9# -> pFmaddFloatX4 4# 1#
  10# -> pFmaddFloatX4 5# 0#
  11# -> pFmaddFloatX4 5# 1#
  12# -> pMinInt32X4 0# 0#
  13# -> pMinInt32X4 1# 0#
  14# -> pMinInt32X4 2# 0#
  15# -> pMinInt32X4 3# 0#
  _ -> -1#
