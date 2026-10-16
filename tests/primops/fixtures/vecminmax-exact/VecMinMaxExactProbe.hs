-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact NARROW probe slice (fpexec partial slice; sources only,
-- coordinator runs the pinned-GHC legs). Two NOINLINE workers cover exactly
-- two concrete names: minInt32X4# (Int32X4, 128-bit) and maxFloatX4#
-- (FloatX4, 128-bit). Each worker takes a runtime case selector and a lane
-- selector and applies the real vector primop to packed vectors built from
-- those selectors (never top-level unlifted constants) so every primop
-- application survives to JSTG at -O0 and -O1.
--
-- This probe is NARROW by construction: it contains no wide unpack
-- (no 8/16/32/64-lane shape). The frozen full corpus
-- (VecMinMaxSelected, 60 workers, 8064 cases) is untouched.
--
-- Selection policy (frozen, quoted verbatim from VecMinMaxSelected):
-- selector s = lane*2 + kind selects one result lane as bits-or-NaN.
-- Kind 0 returns the lane result bits as Int#: integer lanes
-- sign/zero-extended scalars, float lanes raw IEEE bits with NaN lanes
-- mapped to the canonical NaN (exact comparison). Kind 1 returns the NaN
-- flag (float self-inequality; integer lanes 0). Integer shapes use 4
-- cases, float shapes 8 cases incl. mixed-zero (both orders), NaN-in-A,
-- NaN-in-B, NaN-in-both, and infinities rows.
--
-- MINMAX-FP-001 (frozen, preserved exactly): either-operand-NaN -> NaN
-- (payload/sign classification-only, canonical bits on the bits selection);
-- mixed +0/-0 -> -0 bits for min, +0 bits for max; otherwise exact
-- smaller/larger bits; ties select the shared value. No
-- native-vector-parity claim is made here: float vector min/max are
-- backend-undefined for signed-zero/NaN inputs, so edge rows are
-- target-defined legs. Independent predeclared scalar expectations live in
-- VecMinMaxExactCheck.java (shape 6/min + shape 24/max rows); input rows
-- are shared by construction with VecMinMaxSelected (one case table emits
-- both files: the builders/workers below are byte-verbatim copies of the
-- committed Selected arms); the independent leg is the scalar expectation
-- path versus the vector primop path.
--
-- Probe case table (96 vector cases + committed default-arm probe):
-- wMinInt32X4: probe cases 0-31 (c 0..3 x s 0..7)
-- wMaxFloatX4: probe cases 32-95 (c 0..7 x s 0..7)
-- probe case 96: committed default-arm probe (default -1#, mirrors the full
-- corpus entry row 8064). Selectors above 96 hit the same default.
-- This probe qualifies its selected rows ONLY: it is not the 8064-row
-- corpus, not all 60 names, and not a native-vector differential (HELD;
-- separately labeled PENDING, never silently dropped).
module VecMinMaxExactProbe (probeEntry, probeCaseCount) where

import GHC.Exts
import GHC.Prim

probeCaseCount :: Int
probeCaseCount = 96

-- wMinInt32X4: probe cases 0-31
-- wMaxFloatX4: probe cases 32-95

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

probeEntry :: Int# -> Int#
probeEntry n = case n of
  0# -> wMinInt32X4 0# 0#
  1# -> wMinInt32X4 0# 1#
  2# -> wMinInt32X4 0# 2#
  3# -> wMinInt32X4 0# 3#
  4# -> wMinInt32X4 0# 4#
  5# -> wMinInt32X4 0# 5#
  6# -> wMinInt32X4 0# 6#
  7# -> wMinInt32X4 0# 7#
  8# -> wMinInt32X4 1# 0#
  9# -> wMinInt32X4 1# 1#
  10# -> wMinInt32X4 1# 2#
  11# -> wMinInt32X4 1# 3#
  12# -> wMinInt32X4 1# 4#
  13# -> wMinInt32X4 1# 5#
  14# -> wMinInt32X4 1# 6#
  15# -> wMinInt32X4 1# 7#
  16# -> wMinInt32X4 2# 0#
  17# -> wMinInt32X4 2# 1#
  18# -> wMinInt32X4 2# 2#
  19# -> wMinInt32X4 2# 3#
  20# -> wMinInt32X4 2# 4#
  21# -> wMinInt32X4 2# 5#
  22# -> wMinInt32X4 2# 6#
  23# -> wMinInt32X4 2# 7#
  24# -> wMinInt32X4 3# 0#
  25# -> wMinInt32X4 3# 1#
  26# -> wMinInt32X4 3# 2#
  27# -> wMinInt32X4 3# 3#
  28# -> wMinInt32X4 3# 4#
  29# -> wMinInt32X4 3# 5#
  30# -> wMinInt32X4 3# 6#
  31# -> wMinInt32X4 3# 7#
  32# -> wMaxFloatX4 0# 0#
  33# -> wMaxFloatX4 0# 1#
  34# -> wMaxFloatX4 0# 2#
  35# -> wMaxFloatX4 0# 3#
  36# -> wMaxFloatX4 0# 4#
  37# -> wMaxFloatX4 0# 5#
  38# -> wMaxFloatX4 0# 6#
  39# -> wMaxFloatX4 0# 7#
  40# -> wMaxFloatX4 1# 0#
  41# -> wMaxFloatX4 1# 1#
  42# -> wMaxFloatX4 1# 2#
  43# -> wMaxFloatX4 1# 3#
  44# -> wMaxFloatX4 1# 4#
  45# -> wMaxFloatX4 1# 5#
  46# -> wMaxFloatX4 1# 6#
  47# -> wMaxFloatX4 1# 7#
  48# -> wMaxFloatX4 2# 0#
  49# -> wMaxFloatX4 2# 1#
  50# -> wMaxFloatX4 2# 2#
  51# -> wMaxFloatX4 2# 3#
  52# -> wMaxFloatX4 2# 4#
  53# -> wMaxFloatX4 2# 5#
  54# -> wMaxFloatX4 2# 6#
  55# -> wMaxFloatX4 2# 7#
  56# -> wMaxFloatX4 3# 0#
  57# -> wMaxFloatX4 3# 1#
  58# -> wMaxFloatX4 3# 2#
  59# -> wMaxFloatX4 3# 3#
  60# -> wMaxFloatX4 3# 4#
  61# -> wMaxFloatX4 3# 5#
  62# -> wMaxFloatX4 3# 6#
  63# -> wMaxFloatX4 3# 7#
  64# -> wMaxFloatX4 4# 0#
  65# -> wMaxFloatX4 4# 1#
  66# -> wMaxFloatX4 4# 2#
  67# -> wMaxFloatX4 4# 3#
  68# -> wMaxFloatX4 4# 4#
  69# -> wMaxFloatX4 4# 5#
  70# -> wMaxFloatX4 4# 6#
  71# -> wMaxFloatX4 4# 7#
  72# -> wMaxFloatX4 5# 0#
  73# -> wMaxFloatX4 5# 1#
  74# -> wMaxFloatX4 5# 2#
  75# -> wMaxFloatX4 5# 3#
  76# -> wMaxFloatX4 5# 4#
  77# -> wMaxFloatX4 5# 5#
  78# -> wMaxFloatX4 5# 6#
  79# -> wMaxFloatX4 5# 7#
  80# -> wMaxFloatX4 6# 0#
  81# -> wMaxFloatX4 6# 1#
  82# -> wMaxFloatX4 6# 2#
  83# -> wMaxFloatX4 6# 3#
  84# -> wMaxFloatX4 6# 4#
  85# -> wMaxFloatX4 6# 5#
  86# -> wMaxFloatX4 6# 6#
  87# -> wMaxFloatX4 6# 7#
  88# -> wMaxFloatX4 7# 0#
  89# -> wMaxFloatX4 7# 1#
  90# -> wMaxFloatX4 7# 2#
  91# -> wMaxFloatX4 7# 3#
  92# -> wMaxFloatX4 7# 4#
  93# -> wMaxFloatX4 7# 5#
  94# -> wMaxFloatX4 7# 6#
  95# -> wMaxFloatX4 7# 7#
  _ -> -1#
