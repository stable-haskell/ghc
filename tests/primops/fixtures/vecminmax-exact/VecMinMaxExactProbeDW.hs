-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Minmax-exact NARROW probe slice 2, double+word (fpexec partial slice;
-- sources only, coordinator runs the pinned-GHC legs). Two NOINLINE workers
-- cover exactly two concrete names: minDoubleX2# (DoubleX2, 128-bit) and
-- maxWord32X4# (Word32X4, 128-bit). Each worker takes a runtime case
-- selector and a lane selector and applies the real vector primop to packed
-- vectors built from those selectors (never top-level unlifted constants)
-- so every primop application survives to JSTG at -O0 and -O1.
--
-- This probe is NARROW by construction: it contains no wide unpack
-- (no 8/16/32/64-lane shape). The frozen full corpus
-- (VecMinMaxSelected, 60 workers, 8064 cases) is untouched.
--
-- Selection policy (frozen, quoted verbatim from VecMinMaxSelected):
-- selector s = lane*2 + kind selects one result lane as bits-or-NaN.
-- Kind 0 returns the lane result bits as Int#: integer lanes
-- sign/zero-extended scalars, double lanes raw IEEE bits with NaN lanes
-- mapped to the canonical NaN (exact comparison). Kind 1 returns the NaN
-- flag (double self-inequality; integer lanes 0). Integer shapes use 4
-- cases, double shapes 8 cases incl. mixed-zero (both orders), NaN-in-A,
-- NaN-in-B, NaN-in-both, and infinities rows.
--
-- MINMAX-FP-001 (frozen, preserved exactly): either-operand-NaN -> NaN
-- (payload/sign classification-only, canonical bits on the bits selection);
-- mixed +0/-0 -> -0 bits for min, +0 bits for max; otherwise exact
-- smaller/larger bits; ties select the shared value. No
-- native-vector-parity claim is made here: double vector min/max are
-- backend-undefined for signed-zero/NaN inputs, so edge rows are
-- target-defined legs. Independent predeclared scalar expectations live in
-- VecMinMaxExactCheck.java (shape 27/min + shape 18/max rows); input rows
-- are shared by construction with VecMinMaxSelected (one case table emits
-- both files: the builders/workers below are byte-verbatim copies of the
-- committed Selected arms); the independent leg is the scalar expectation
-- path versus the vector primop path.
--
-- Probe case table (64 vector cases + committed default-arm probe):
-- wMinDoubleX2: probe cases 0-31 (c 0..7 x s 0..3)
-- wMaxWord32X4: probe cases 32-63 (c 0..3 x s 0..7)
-- probe case 64: committed default-arm probe (default -1#, mirrors the full
-- corpus entry row 8064). Selectors above 64 hit the same default.
-- This probe qualifies its selected rows ONLY: it is not the 8064-row
-- corpus, not all 60 names, and not a native-vector differential (HELD;
-- separately labeled PENDING, never silently dropped).
module VecMinMaxExactProbeDW (probeEntryDW, probeCaseCountDW) where

import GHC.Exts
import GHC.Prim

probeCaseCountDW :: Int
probeCaseCountDW = 64

-- wMinDoubleX2: probe cases 0-31
-- wMaxWord32X4: probe cases 32-63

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

probeEntryDW :: Int# -> Int#
probeEntryDW n = case n of
  0# -> wMinDoubleX2 0# 0#
  1# -> wMinDoubleX2 0# 1#
  2# -> wMinDoubleX2 0# 2#
  3# -> wMinDoubleX2 0# 3#
  4# -> wMinDoubleX2 1# 0#
  5# -> wMinDoubleX2 1# 1#
  6# -> wMinDoubleX2 1# 2#
  7# -> wMinDoubleX2 1# 3#
  8# -> wMinDoubleX2 2# 0#
  9# -> wMinDoubleX2 2# 1#
  10# -> wMinDoubleX2 2# 2#
  11# -> wMinDoubleX2 2# 3#
  12# -> wMinDoubleX2 3# 0#
  13# -> wMinDoubleX2 3# 1#
  14# -> wMinDoubleX2 3# 2#
  15# -> wMinDoubleX2 3# 3#
  16# -> wMinDoubleX2 4# 0#
  17# -> wMinDoubleX2 4# 1#
  18# -> wMinDoubleX2 4# 2#
  19# -> wMinDoubleX2 4# 3#
  20# -> wMinDoubleX2 5# 0#
  21# -> wMinDoubleX2 5# 1#
  22# -> wMinDoubleX2 5# 2#
  23# -> wMinDoubleX2 5# 3#
  24# -> wMinDoubleX2 6# 0#
  25# -> wMinDoubleX2 6# 1#
  26# -> wMinDoubleX2 6# 2#
  27# -> wMinDoubleX2 6# 3#
  28# -> wMinDoubleX2 7# 0#
  29# -> wMinDoubleX2 7# 1#
  30# -> wMinDoubleX2 7# 2#
  31# -> wMinDoubleX2 7# 3#
  32# -> wMaxWord32X4 0# 0#
  33# -> wMaxWord32X4 0# 1#
  34# -> wMaxWord32X4 0# 2#
  35# -> wMaxWord32X4 0# 3#
  36# -> wMaxWord32X4 0# 4#
  37# -> wMaxWord32X4 0# 5#
  38# -> wMaxWord32X4 0# 6#
  39# -> wMaxWord32X4 0# 7#
  40# -> wMaxWord32X4 1# 0#
  41# -> wMaxWord32X4 1# 1#
  42# -> wMaxWord32X4 1# 2#
  43# -> wMaxWord32X4 1# 3#
  44# -> wMaxWord32X4 1# 4#
  45# -> wMaxWord32X4 1# 5#
  46# -> wMaxWord32X4 1# 6#
  47# -> wMaxWord32X4 1# 7#
  48# -> wMaxWord32X4 2# 0#
  49# -> wMaxWord32X4 2# 1#
  50# -> wMaxWord32X4 2# 2#
  51# -> wMaxWord32X4 2# 3#
  52# -> wMaxWord32X4 2# 4#
  53# -> wMaxWord32X4 2# 5#
  54# -> wMaxWord32X4 2# 6#
  55# -> wMaxWord32X4 2# 7#
  56# -> wMaxWord32X4 3# 0#
  57# -> wMaxWord32X4 3# 1#
  58# -> wMaxWord32X4 3# 2#
  59# -> wMaxWord32X4 3# 3#
  60# -> wMaxWord32X4 3# 4#
  61# -> wMaxWord32X4 3# 5#
  62# -> wMaxWord32X4 3# 6#
  63# -> wMaxWord32X4 3# 7#
  _ -> -1#
