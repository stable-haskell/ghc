-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 SIMD-ARITH focused floating edge program (single-sourced truth).
--
-- One mixed-lane divide per FP kind (six tiers) whose result lanes traverse
-- the FULL raw edge corpus at EVERY shape via a case-selector dimension:
--
--   case 0: +0 / +0         = NaN (classification-only)
--   case 1: 1.0 / +Inf      = +0 (exact bits)
--   case 2: min-normal / 2  = +subnormal (exact bits)
--   case 3: 1.0 / +0        = +Inf (exact bits)
--   case 4: 3.0 / 2.0       = 1.5 (exact bits)
--   case 5: 1.0 / -0        = -Inf (exact bits; -0 operand)
--   case 6: -min-normal / 2 = -subnormal (exact bits)
--   case 7: 1.0 / -Inf      = -0 (exact bits; -Inf operand)
--   case 8: qNaN / 2.0       = NaN (classification-only; quiet-NaN operand)
--   case 9: sNaN / 2.0       = NaN (classification-only; signaling-NaN operand)
--
-- Tiers (pinned FP-kind order): 0 = FloatX4 (4 lanes), 1 = DoubleX2
-- (2 lanes), 2 = FloatX8 (8 lanes), 3 = DoubleX4 (4 lanes),
-- 4 = FloatX16 (16 lanes), 5 = DoubleX8 (8 lanes).
-- Index encoding: n = sel*1000 + tier*100 + lane, sel 0..9. The bounce
-- grid reuses this file: m = 10000 + n, with opaqueStep the identity, so
-- the bounce scalar twin is edgeEntry (m -# 10000#). Valid lines per grid:
-- 42 lanes * 10 selectors = 420.
--
-- Selector: tier t lane i at selector s runs corpus case (i + s) mod 10,
-- so every tier traverses the full 10-case corpus across its 10 selector
-- observations. In particular the narrow F64x2 tier (2 lanes) sees zero,
-- subnormal, infinity and NaN patterns across selectors (lane 0 alone
-- visits every case as s runs 0..9), not just the two cases one fixed
-- observation could hold. Wide tiers (16 lanes) cover the full corpus in
-- every single selector observation.
--
-- Operand functions (edgeA/edgeB) are shared with the JVM-leg vector
-- program (VecArithEdgeVector.hs imports this module), so operand truth
-- cannot skew between legs. The JVM differential driver classifies the
-- ACTUAL vector result bits per width; it never uses isNanEntry here to
-- label vector output.
module VecArithEdges
  ( edgeEntry
  , isNanEdgeEntry
  , validEdge
  , selOf
  , tierOf
  , laneOfE
  , lanesE
  , edgeA
  , edgeB
  ) where

import GHC.Exts
import GHC.Prim

selOf :: Int# -> Int#
selOf n = n `quotInt#` 1000#

tierOf :: Int# -> Int#
tierOf n = (n `remInt#` 1000#) `quotInt#` 100#

laneOfE :: Int# -> Int#
laneOfE n = n `remInt#` 100#

lanesE :: Int# -> Int#
lanesE tier = case tier of
  0# -> 4#
  1# -> 2#
  2# -> 8#
  3# -> 4#
  4# -> 16#
  _ -> 8#

-- Width class of an edge tier (8 = F32, 9 = F64; same codes as
-- VecArithScalar.wclassOf).
wclassE :: Int# -> Int#
wclassE tier = case tier of
  0# -> 8#
  1# -> 9#
  2# -> 8#
  3# -> 9#
  4# -> 8#
  _ -> 9#

-- 1# iff n names a real (sel, tier, lane) edge triple.
validEdge :: Int# -> Int#
validEdge n = go (selOf n) (tierOf n) (laneOfE n)
  where
    go sel tier lane = case () of
      _ | isTrue# (sel <# 0#) || isTrue# (sel ># 9#) -> 0#
        | isTrue# (tier <# 0#) || isTrue# (tier ># 5#) -> 0#
        | isTrue# (lane <# 0#) || isTrue# (lane >=# lanesE tier) -> 0#
        | otherwise -> 1#

-- Corpus case of selector s lane i: (i + s) mod 10. Both operands are
-- non-negative, so remInt# is the mathematical mod. Lane 0 at selector s
-- runs case s, hence every tier visits every case across s = 0..9.
selCase :: Int# -> Int# -> Int#
selCase sel lane = (lane +# sel) `remInt#` 10#

-- Raw operand bits (binary32 zero-extended / binary64) per corpus case.
caseA32 :: Int# -> Word#
caseA32 c = case c of
  0# -> 0x00000000##
  1# -> 0x3F800000##
  2# -> 0x00800000##
  3# -> 0x3F800000##
  4# -> 0x40400000##
  5# -> 0x3F800000##
  6# -> 0x80800000##
  7# -> 0x3F800000##
  8# -> 0x7FC00000##
  _ -> 0x7F800001##

caseB32 :: Int# -> Word#
caseB32 c = case c of
  0# -> 0x00000000##
  1# -> 0x7F800000##
  2# -> 0x40000000##
  3# -> 0x00000000##
  4# -> 0x40000000##
  5# -> 0x80000000##
  6# -> 0x40000000##
  7# -> 0xFF800000##
  8# -> 0x40000000##
  _ -> 0x40000000##

caseA64 :: Int# -> Word#
caseA64 c = case c of
  0# -> 0x0000000000000000##
  1# -> 0x3FF0000000000000##
  2# -> 0x0010000000000000##
  3# -> 0x3FF0000000000000##
  4# -> 0x4008000000000000##
  5# -> 0x3FF0000000000000##
  6# -> 0x8010000000000000##
  7# -> 0x3FF0000000000000##
  8# -> 0x7FF8000000000000##
  _ -> 0x7FF0000000000001##

caseB64 :: Int# -> Word#
caseB64 c = case c of
  0# -> 0x0000000000000000##
  1# -> 0x7FF0000000000000##
  2# -> 0x4000000000000000##
  3# -> 0x0000000000000000##
  4# -> 0x4000000000000000##
  5# -> 0x8000000000000000##
  6# -> 0x4000000000000000##
  7# -> 0xFFF0000000000000##
  8# -> 0x4000000000000000##
  _ -> 0x4000000000000000##

edgeA :: Int# -> Int# -> Int# -> Word#
edgeA sel tier lane = case wclassE tier of
  8# -> caseA32 (selCase sel lane)
  _ -> caseA64 (selCase sel lane)

edgeB :: Int# -> Int# -> Int# -> Word#
edgeB sel tier lane = case wclassE tier of
  8# -> caseB32 (selCase sel lane)
  _ -> caseB64 (selCase sel lane)

f32DivE :: Word# -> Word# -> Word#
f32DivE a b = word32ToWord# (castFloatToWord32#
  (divideFloat# (castWord32ToFloat# (wordToWord32# a))
                (castWord32ToFloat# (wordToWord32# b))))

f64DivE :: Word# -> Word# -> Word#
f64DivE a b = word64ToWord# (castDoubleToWord64#
  ((/##) (castWord64ToDouble# (wordToWord64# a))
                 (castWord64ToDouble# (wordToWord64# b))))

{-# NOINLINE edgeEntry #-}
edgeEntry :: Int# -> Int#
edgeEntry n = case validEdge n of
  0# -> 0#
  _ -> case selOf n of
    s -> case tierOf n of
      t -> case wclassE t of
        8# -> word2Int# (f32DivE (edgeA s t (laneOfE n)) (edgeB s t (laneOfE n)))
        _ -> word2Int# (f64DivE (edgeA s t (laneOfE n)) (edgeB s t (laneOfE n)))

-- 1# iff n is valid and its result lane isNaN (NaN lanes print as NaN on
-- both legs; payload/sign HW-defined, target-defined).
{-# NOINLINE isNanEdgeEntry #-}
isNanEdgeEntry :: Int# -> Int#
isNanEdgeEntry n = case validEdge n of
  0# -> 0#
  _ -> case wclassE (tierOf n) of
    8# -> case castWord32ToFloat# (wordToWord32# (int2Word# (edgeEntry n))) of
      f -> neFloat# f f
    _ -> case castWord64ToDouble# (wordToWord64# (int2Word# (edgeEntry n))) of
      d -> (/=##) d d
