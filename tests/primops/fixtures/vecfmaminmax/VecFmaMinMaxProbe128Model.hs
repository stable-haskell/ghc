-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- W2PROBE standalone 128-bit probe scalar model (sources only). Mirrors
-- VecFmaMinMaxProbe128Slice.probeEntry over the same flat case index with
-- lane-at-a-time scalar execution: scalar fmaddFloat# per FMA lane,
-- comparison-selected lanes per min lane (signed order for Int32), and the
-- identical index-weighted observation fold. Input builders are shared by
-- construction (one case table emits both files); the independent leg is
-- the scalar execution path versus the vector primop path. This model
-- needs no vector primop support (scalar execution path only); it imports
-- GHC.Exts alone and never the Slice.
--
-- Observation policy (frozen, quoted from the full Slice): obs 0 is an
-- index-weighted wrapping Word sum over result-lane raw bits with NaN lanes
-- mapped to the canonical NaN (exact comparison); obs 1 (float only) is the
-- NaN lane count (classification-only). Integer lanes observe obs 0 only.
-- Signed zeros are exact. MINMAX-FP-001 is held (no FP min/max worker here).
module VecFmaMinMaxProbe128Model (modelProbeEntry, probeCaseCount) where

import GHC.Exts

probeCaseCount :: Int
probeCaseCount = 16

-- qFmaddFloatX4: probe cases 0-11
-- qMinInt32X4: probe cases 12-15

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
qFmaddFloatX4 :: Int# -> Int# -> Int#
qFmaddFloatX4 c obs = qFmaddFloatX4Go c obs 0# 0## 0#
qFmaddFloatX4Go :: Int# -> Int# -> Int# -> Word# -> Int# -> Int#
qFmaddFloatX4Go c obs i acc nn = case i ==# 4# of
  1# -> case obs of { 0# -> word2Int# acc; _ -> nn }
  _ -> case fmaddFloat# (castWord32ToFloat# (wordToWord32# (pBldXFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (pBldYFloatX4 c i))) (castWord32ToFloat# (wordToWord32# (pBldZFloatX4 c i))) of { r -> case neFloat# r r of { 1# -> qFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) 0x7FC00000##)) (nn +# 1#); _ -> qFmaddFloatX4Go c obs (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (word32ToWord# (castFloatToWord32# r)))) nn } }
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
qMinInt32X4 :: Int# -> Int# -> Int#
qMinInt32X4 c obs = case obs of { _ -> qMinInt32X4Go c 0# 0## }
qMinInt32X4Go :: Int# -> Int# -> Word# -> Int#
qMinInt32X4Go c i acc = case i ==# 4# of
  1# -> word2Int# acc
  _ -> qMinInt32X4Go c (i +# 1#) (plusWord# acc (timesWord# (int2Word# (i +# 1#)) (int2Word# (case int32ToInt# (intToInt32# (word2Int# (pBldAInt32X4 c i))) ># int32ToInt# (intToInt32# (word2Int# (pBldBInt32X4 c i))) of { 1# -> (int32ToInt# (intToInt32# (word2Int# (pBldBInt32X4 c i)))); _ -> (int32ToInt# (intToInt32# (word2Int# (pBldAInt32X4 c i)))) }))))
modelProbeEntry :: Int# -> Int#
modelProbeEntry n = case n of
  0# -> qFmaddFloatX4 0# 0#
  1# -> qFmaddFloatX4 0# 1#
  2# -> qFmaddFloatX4 1# 0#
  3# -> qFmaddFloatX4 1# 1#
  4# -> qFmaddFloatX4 2# 0#
  5# -> qFmaddFloatX4 2# 1#
  6# -> qFmaddFloatX4 3# 0#
  7# -> qFmaddFloatX4 3# 1#
  8# -> qFmaddFloatX4 4# 0#
  9# -> qFmaddFloatX4 4# 1#
  10# -> qFmaddFloatX4 5# 0#
  11# -> qFmaddFloatX4 5# 1#
  12# -> qMinInt32X4 0# 0#
  13# -> qMinInt32X4 1# 0#
  14# -> qMinInt32X4 2# 0#
  15# -> qMinInt32X4 3# 0#
  _ -> -1#
