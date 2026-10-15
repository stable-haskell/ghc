-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Goal 0024 SIMD-ARITH JVM-leg vector program (coordinator heavy legs).
--
-- Same index encoding as VecArithScalar (n = op*100000 + kind*100 +
-- lane): packs operand vectors from the SHARED laneA/laneB truth
-- (imported, so operands cannot skew between legs), applies one
-- concrete vector-arithmetic primop, unpacks, and returns the selected
-- lane as canonical bits. Covers all 114 concrete primops (30 + 30 +
-- 30 + 6 + 18).
--
-- The 60 packA/packB constructors are real functions of a dummy Int#
-- (applied to the in-scope runtime lane at all 114 primop sites), NOT
-- top-level zero-argument unlifted values: pinned GHC rejects the
-- latter ("Top-level bindings for unlifted types aren't allowed").
-- Each carries NOINLINE so fixed operand construction cannot be folded
-- away at -O0 or -O1; source call-site presence alone is NOT primop
-- coverage, so the O0/O1 primop-survival check (all 114 concrete names
-- present as primop ops in the emitted O0 and O1 JSTG) must pass
-- alongside the differential.
--
-- STRUCT-slice dependencies (coordinator integrates both before the
-- heavy run): pack#/unpack# for construction/observation, and the D10
-- 64-tuple probe (pack/unpack of the X64 kinds need 64-tuples).
-- The scalar-model differential compares this leg's lanes against
-- the native scalar capture bit-exact on non-NaN lanes; NaN lanes
-- compare isNaN ONLY (payload/sign HW-defined, target-defined).
module VecArithVector (entry) where

import GHC.Exts
import GHC.Prim
import VecArithScalar (kindOf, laneA, laneB, laneOf, opOf, validEntry)

packAInt8X16 :: Int# -> Int8X16#
{-# NOINLINE packAInt8X16 #-}
packAInt8X16 _d = packInt8X16# (# intToInt8# (word2Int# (laneA 0# 0#)), intToInt8# (word2Int# (laneA 0# 1#)), intToInt8# (word2Int# (laneA 0# 2#)), intToInt8# (word2Int# (laneA 0# 3#)), intToInt8# (word2Int# (laneA 0# 4#)), intToInt8# (word2Int# (laneA 0# 5#)), intToInt8# (word2Int# (laneA 0# 6#)), intToInt8# (word2Int# (laneA 0# 7#)), intToInt8# (word2Int# (laneA 0# 8#)), intToInt8# (word2Int# (laneA 0# 9#)), intToInt8# (word2Int# (laneA 0# 10#)), intToInt8# (word2Int# (laneA 0# 11#)), intToInt8# (word2Int# (laneA 0# 12#)), intToInt8# (word2Int# (laneA 0# 13#)), intToInt8# (word2Int# (laneA 0# 14#)), intToInt8# (word2Int# (laneA 0# 15#)) #)

packBInt8X16 :: Int# -> Int8X16#
{-# NOINLINE packBInt8X16 #-}
packBInt8X16 _d = packInt8X16# (# intToInt8# (word2Int# (laneB 0# 0#)), intToInt8# (word2Int# (laneB 0# 1#)), intToInt8# (word2Int# (laneB 0# 2#)), intToInt8# (word2Int# (laneB 0# 3#)), intToInt8# (word2Int# (laneB 0# 4#)), intToInt8# (word2Int# (laneB 0# 5#)), intToInt8# (word2Int# (laneB 0# 6#)), intToInt8# (word2Int# (laneB 0# 7#)), intToInt8# (word2Int# (laneB 0# 8#)), intToInt8# (word2Int# (laneB 0# 9#)), intToInt8# (word2Int# (laneB 0# 10#)), intToInt8# (word2Int# (laneB 0# 11#)), intToInt8# (word2Int# (laneB 0# 12#)), intToInt8# (word2Int# (laneB 0# 13#)), intToInt8# (word2Int# (laneB 0# 14#)), intToInt8# (word2Int# (laneB 0# 15#)) #)

packAInt16X8 :: Int# -> Int16X8#
{-# NOINLINE packAInt16X8 #-}
packAInt16X8 _d = packInt16X8# (# intToInt16# (word2Int# (laneA 1# 0#)), intToInt16# (word2Int# (laneA 1# 1#)), intToInt16# (word2Int# (laneA 1# 2#)), intToInt16# (word2Int# (laneA 1# 3#)), intToInt16# (word2Int# (laneA 1# 4#)), intToInt16# (word2Int# (laneA 1# 5#)), intToInt16# (word2Int# (laneA 1# 6#)), intToInt16# (word2Int# (laneA 1# 7#)) #)

packBInt16X8 :: Int# -> Int16X8#
{-# NOINLINE packBInt16X8 #-}
packBInt16X8 _d = packInt16X8# (# intToInt16# (word2Int# (laneB 1# 0#)), intToInt16# (word2Int# (laneB 1# 1#)), intToInt16# (word2Int# (laneB 1# 2#)), intToInt16# (word2Int# (laneB 1# 3#)), intToInt16# (word2Int# (laneB 1# 4#)), intToInt16# (word2Int# (laneB 1# 5#)), intToInt16# (word2Int# (laneB 1# 6#)), intToInt16# (word2Int# (laneB 1# 7#)) #)

packAInt32X4 :: Int# -> Int32X4#
{-# NOINLINE packAInt32X4 #-}
packAInt32X4 _d = packInt32X4# (# intToInt32# (word2Int# (laneA 2# 0#)), intToInt32# (word2Int# (laneA 2# 1#)), intToInt32# (word2Int# (laneA 2# 2#)), intToInt32# (word2Int# (laneA 2# 3#)) #)

packBInt32X4 :: Int# -> Int32X4#
{-# NOINLINE packBInt32X4 #-}
packBInt32X4 _d = packInt32X4# (# intToInt32# (word2Int# (laneB 2# 0#)), intToInt32# (word2Int# (laneB 2# 1#)), intToInt32# (word2Int# (laneB 2# 2#)), intToInt32# (word2Int# (laneB 2# 3#)) #)

packAInt64X2 :: Int# -> Int64X2#
{-# NOINLINE packAInt64X2 #-}
packAInt64X2 _d = packInt64X2# (# intToInt64# (word2Int# (laneA 3# 0#)), intToInt64# (word2Int# (laneA 3# 1#)) #)

packBInt64X2 :: Int# -> Int64X2#
{-# NOINLINE packBInt64X2 #-}
packBInt64X2 _d = packInt64X2# (# intToInt64# (word2Int# (laneB 3# 0#)), intToInt64# (word2Int# (laneB 3# 1#)) #)

packAInt8X32 :: Int# -> Int8X32#
{-# NOINLINE packAInt8X32 #-}
packAInt8X32 _d = packInt8X32# (# intToInt8# (word2Int# (laneA 4# 0#)), intToInt8# (word2Int# (laneA 4# 1#)), intToInt8# (word2Int# (laneA 4# 2#)), intToInt8# (word2Int# (laneA 4# 3#)), intToInt8# (word2Int# (laneA 4# 4#)), intToInt8# (word2Int# (laneA 4# 5#)), intToInt8# (word2Int# (laneA 4# 6#)), intToInt8# (word2Int# (laneA 4# 7#)), intToInt8# (word2Int# (laneA 4# 8#)), intToInt8# (word2Int# (laneA 4# 9#)), intToInt8# (word2Int# (laneA 4# 10#)), intToInt8# (word2Int# (laneA 4# 11#)), intToInt8# (word2Int# (laneA 4# 12#)), intToInt8# (word2Int# (laneA 4# 13#)), intToInt8# (word2Int# (laneA 4# 14#)), intToInt8# (word2Int# (laneA 4# 15#)), intToInt8# (word2Int# (laneA 4# 16#)), intToInt8# (word2Int# (laneA 4# 17#)), intToInt8# (word2Int# (laneA 4# 18#)), intToInt8# (word2Int# (laneA 4# 19#)), intToInt8# (word2Int# (laneA 4# 20#)), intToInt8# (word2Int# (laneA 4# 21#)), intToInt8# (word2Int# (laneA 4# 22#)), intToInt8# (word2Int# (laneA 4# 23#)), intToInt8# (word2Int# (laneA 4# 24#)), intToInt8# (word2Int# (laneA 4# 25#)), intToInt8# (word2Int# (laneA 4# 26#)), intToInt8# (word2Int# (laneA 4# 27#)), intToInt8# (word2Int# (laneA 4# 28#)), intToInt8# (word2Int# (laneA 4# 29#)), intToInt8# (word2Int# (laneA 4# 30#)), intToInt8# (word2Int# (laneA 4# 31#)) #)

packBInt8X32 :: Int# -> Int8X32#
{-# NOINLINE packBInt8X32 #-}
packBInt8X32 _d = packInt8X32# (# intToInt8# (word2Int# (laneB 4# 0#)), intToInt8# (word2Int# (laneB 4# 1#)), intToInt8# (word2Int# (laneB 4# 2#)), intToInt8# (word2Int# (laneB 4# 3#)), intToInt8# (word2Int# (laneB 4# 4#)), intToInt8# (word2Int# (laneB 4# 5#)), intToInt8# (word2Int# (laneB 4# 6#)), intToInt8# (word2Int# (laneB 4# 7#)), intToInt8# (word2Int# (laneB 4# 8#)), intToInt8# (word2Int# (laneB 4# 9#)), intToInt8# (word2Int# (laneB 4# 10#)), intToInt8# (word2Int# (laneB 4# 11#)), intToInt8# (word2Int# (laneB 4# 12#)), intToInt8# (word2Int# (laneB 4# 13#)), intToInt8# (word2Int# (laneB 4# 14#)), intToInt8# (word2Int# (laneB 4# 15#)), intToInt8# (word2Int# (laneB 4# 16#)), intToInt8# (word2Int# (laneB 4# 17#)), intToInt8# (word2Int# (laneB 4# 18#)), intToInt8# (word2Int# (laneB 4# 19#)), intToInt8# (word2Int# (laneB 4# 20#)), intToInt8# (word2Int# (laneB 4# 21#)), intToInt8# (word2Int# (laneB 4# 22#)), intToInt8# (word2Int# (laneB 4# 23#)), intToInt8# (word2Int# (laneB 4# 24#)), intToInt8# (word2Int# (laneB 4# 25#)), intToInt8# (word2Int# (laneB 4# 26#)), intToInt8# (word2Int# (laneB 4# 27#)), intToInt8# (word2Int# (laneB 4# 28#)), intToInt8# (word2Int# (laneB 4# 29#)), intToInt8# (word2Int# (laneB 4# 30#)), intToInt8# (word2Int# (laneB 4# 31#)) #)

packAInt16X16 :: Int# -> Int16X16#
{-# NOINLINE packAInt16X16 #-}
packAInt16X16 _d = packInt16X16# (# intToInt16# (word2Int# (laneA 5# 0#)), intToInt16# (word2Int# (laneA 5# 1#)), intToInt16# (word2Int# (laneA 5# 2#)), intToInt16# (word2Int# (laneA 5# 3#)), intToInt16# (word2Int# (laneA 5# 4#)), intToInt16# (word2Int# (laneA 5# 5#)), intToInt16# (word2Int# (laneA 5# 6#)), intToInt16# (word2Int# (laneA 5# 7#)), intToInt16# (word2Int# (laneA 5# 8#)), intToInt16# (word2Int# (laneA 5# 9#)), intToInt16# (word2Int# (laneA 5# 10#)), intToInt16# (word2Int# (laneA 5# 11#)), intToInt16# (word2Int# (laneA 5# 12#)), intToInt16# (word2Int# (laneA 5# 13#)), intToInt16# (word2Int# (laneA 5# 14#)), intToInt16# (word2Int# (laneA 5# 15#)) #)

packBInt16X16 :: Int# -> Int16X16#
{-# NOINLINE packBInt16X16 #-}
packBInt16X16 _d = packInt16X16# (# intToInt16# (word2Int# (laneB 5# 0#)), intToInt16# (word2Int# (laneB 5# 1#)), intToInt16# (word2Int# (laneB 5# 2#)), intToInt16# (word2Int# (laneB 5# 3#)), intToInt16# (word2Int# (laneB 5# 4#)), intToInt16# (word2Int# (laneB 5# 5#)), intToInt16# (word2Int# (laneB 5# 6#)), intToInt16# (word2Int# (laneB 5# 7#)), intToInt16# (word2Int# (laneB 5# 8#)), intToInt16# (word2Int# (laneB 5# 9#)), intToInt16# (word2Int# (laneB 5# 10#)), intToInt16# (word2Int# (laneB 5# 11#)), intToInt16# (word2Int# (laneB 5# 12#)), intToInt16# (word2Int# (laneB 5# 13#)), intToInt16# (word2Int# (laneB 5# 14#)), intToInt16# (word2Int# (laneB 5# 15#)) #)

packAInt32X8 :: Int# -> Int32X8#
{-# NOINLINE packAInt32X8 #-}
packAInt32X8 _d = packInt32X8# (# intToInt32# (word2Int# (laneA 6# 0#)), intToInt32# (word2Int# (laneA 6# 1#)), intToInt32# (word2Int# (laneA 6# 2#)), intToInt32# (word2Int# (laneA 6# 3#)), intToInt32# (word2Int# (laneA 6# 4#)), intToInt32# (word2Int# (laneA 6# 5#)), intToInt32# (word2Int# (laneA 6# 6#)), intToInt32# (word2Int# (laneA 6# 7#)) #)

packBInt32X8 :: Int# -> Int32X8#
{-# NOINLINE packBInt32X8 #-}
packBInt32X8 _d = packInt32X8# (# intToInt32# (word2Int# (laneB 6# 0#)), intToInt32# (word2Int# (laneB 6# 1#)), intToInt32# (word2Int# (laneB 6# 2#)), intToInt32# (word2Int# (laneB 6# 3#)), intToInt32# (word2Int# (laneB 6# 4#)), intToInt32# (word2Int# (laneB 6# 5#)), intToInt32# (word2Int# (laneB 6# 6#)), intToInt32# (word2Int# (laneB 6# 7#)) #)

packAInt64X4 :: Int# -> Int64X4#
{-# NOINLINE packAInt64X4 #-}
packAInt64X4 _d = packInt64X4# (# intToInt64# (word2Int# (laneA 7# 0#)), intToInt64# (word2Int# (laneA 7# 1#)), intToInt64# (word2Int# (laneA 7# 2#)), intToInt64# (word2Int# (laneA 7# 3#)) #)

packBInt64X4 :: Int# -> Int64X4#
{-# NOINLINE packBInt64X4 #-}
packBInt64X4 _d = packInt64X4# (# intToInt64# (word2Int# (laneB 7# 0#)), intToInt64# (word2Int# (laneB 7# 1#)), intToInt64# (word2Int# (laneB 7# 2#)), intToInt64# (word2Int# (laneB 7# 3#)) #)

packAInt8X64 :: Int# -> Int8X64#
{-# NOINLINE packAInt8X64 #-}
packAInt8X64 _d = packInt8X64# (# intToInt8# (word2Int# (laneA 8# 0#)), intToInt8# (word2Int# (laneA 8# 1#)), intToInt8# (word2Int# (laneA 8# 2#)), intToInt8# (word2Int# (laneA 8# 3#)), intToInt8# (word2Int# (laneA 8# 4#)), intToInt8# (word2Int# (laneA 8# 5#)), intToInt8# (word2Int# (laneA 8# 6#)), intToInt8# (word2Int# (laneA 8# 7#)), intToInt8# (word2Int# (laneA 8# 8#)), intToInt8# (word2Int# (laneA 8# 9#)), intToInt8# (word2Int# (laneA 8# 10#)), intToInt8# (word2Int# (laneA 8# 11#)), intToInt8# (word2Int# (laneA 8# 12#)), intToInt8# (word2Int# (laneA 8# 13#)), intToInt8# (word2Int# (laneA 8# 14#)), intToInt8# (word2Int# (laneA 8# 15#)), intToInt8# (word2Int# (laneA 8# 16#)), intToInt8# (word2Int# (laneA 8# 17#)), intToInt8# (word2Int# (laneA 8# 18#)), intToInt8# (word2Int# (laneA 8# 19#)), intToInt8# (word2Int# (laneA 8# 20#)), intToInt8# (word2Int# (laneA 8# 21#)), intToInt8# (word2Int# (laneA 8# 22#)), intToInt8# (word2Int# (laneA 8# 23#)), intToInt8# (word2Int# (laneA 8# 24#)), intToInt8# (word2Int# (laneA 8# 25#)), intToInt8# (word2Int# (laneA 8# 26#)), intToInt8# (word2Int# (laneA 8# 27#)), intToInt8# (word2Int# (laneA 8# 28#)), intToInt8# (word2Int# (laneA 8# 29#)), intToInt8# (word2Int# (laneA 8# 30#)), intToInt8# (word2Int# (laneA 8# 31#)), intToInt8# (word2Int# (laneA 8# 32#)), intToInt8# (word2Int# (laneA 8# 33#)), intToInt8# (word2Int# (laneA 8# 34#)), intToInt8# (word2Int# (laneA 8# 35#)), intToInt8# (word2Int# (laneA 8# 36#)), intToInt8# (word2Int# (laneA 8# 37#)), intToInt8# (word2Int# (laneA 8# 38#)), intToInt8# (word2Int# (laneA 8# 39#)), intToInt8# (word2Int# (laneA 8# 40#)), intToInt8# (word2Int# (laneA 8# 41#)), intToInt8# (word2Int# (laneA 8# 42#)), intToInt8# (word2Int# (laneA 8# 43#)), intToInt8# (word2Int# (laneA 8# 44#)), intToInt8# (word2Int# (laneA 8# 45#)), intToInt8# (word2Int# (laneA 8# 46#)), intToInt8# (word2Int# (laneA 8# 47#)), intToInt8# (word2Int# (laneA 8# 48#)), intToInt8# (word2Int# (laneA 8# 49#)), intToInt8# (word2Int# (laneA 8# 50#)), intToInt8# (word2Int# (laneA 8# 51#)), intToInt8# (word2Int# (laneA 8# 52#)), intToInt8# (word2Int# (laneA 8# 53#)), intToInt8# (word2Int# (laneA 8# 54#)), intToInt8# (word2Int# (laneA 8# 55#)), intToInt8# (word2Int# (laneA 8# 56#)), intToInt8# (word2Int# (laneA 8# 57#)), intToInt8# (word2Int# (laneA 8# 58#)), intToInt8# (word2Int# (laneA 8# 59#)), intToInt8# (word2Int# (laneA 8# 60#)), intToInt8# (word2Int# (laneA 8# 61#)), intToInt8# (word2Int# (laneA 8# 62#)), intToInt8# (word2Int# (laneA 8# 63#)) #)

packBInt8X64 :: Int# -> Int8X64#
{-# NOINLINE packBInt8X64 #-}
packBInt8X64 _d = packInt8X64# (# intToInt8# (word2Int# (laneB 8# 0#)), intToInt8# (word2Int# (laneB 8# 1#)), intToInt8# (word2Int# (laneB 8# 2#)), intToInt8# (word2Int# (laneB 8# 3#)), intToInt8# (word2Int# (laneB 8# 4#)), intToInt8# (word2Int# (laneB 8# 5#)), intToInt8# (word2Int# (laneB 8# 6#)), intToInt8# (word2Int# (laneB 8# 7#)), intToInt8# (word2Int# (laneB 8# 8#)), intToInt8# (word2Int# (laneB 8# 9#)), intToInt8# (word2Int# (laneB 8# 10#)), intToInt8# (word2Int# (laneB 8# 11#)), intToInt8# (word2Int# (laneB 8# 12#)), intToInt8# (word2Int# (laneB 8# 13#)), intToInt8# (word2Int# (laneB 8# 14#)), intToInt8# (word2Int# (laneB 8# 15#)), intToInt8# (word2Int# (laneB 8# 16#)), intToInt8# (word2Int# (laneB 8# 17#)), intToInt8# (word2Int# (laneB 8# 18#)), intToInt8# (word2Int# (laneB 8# 19#)), intToInt8# (word2Int# (laneB 8# 20#)), intToInt8# (word2Int# (laneB 8# 21#)), intToInt8# (word2Int# (laneB 8# 22#)), intToInt8# (word2Int# (laneB 8# 23#)), intToInt8# (word2Int# (laneB 8# 24#)), intToInt8# (word2Int# (laneB 8# 25#)), intToInt8# (word2Int# (laneB 8# 26#)), intToInt8# (word2Int# (laneB 8# 27#)), intToInt8# (word2Int# (laneB 8# 28#)), intToInt8# (word2Int# (laneB 8# 29#)), intToInt8# (word2Int# (laneB 8# 30#)), intToInt8# (word2Int# (laneB 8# 31#)), intToInt8# (word2Int# (laneB 8# 32#)), intToInt8# (word2Int# (laneB 8# 33#)), intToInt8# (word2Int# (laneB 8# 34#)), intToInt8# (word2Int# (laneB 8# 35#)), intToInt8# (word2Int# (laneB 8# 36#)), intToInt8# (word2Int# (laneB 8# 37#)), intToInt8# (word2Int# (laneB 8# 38#)), intToInt8# (word2Int# (laneB 8# 39#)), intToInt8# (word2Int# (laneB 8# 40#)), intToInt8# (word2Int# (laneB 8# 41#)), intToInt8# (word2Int# (laneB 8# 42#)), intToInt8# (word2Int# (laneB 8# 43#)), intToInt8# (word2Int# (laneB 8# 44#)), intToInt8# (word2Int# (laneB 8# 45#)), intToInt8# (word2Int# (laneB 8# 46#)), intToInt8# (word2Int# (laneB 8# 47#)), intToInt8# (word2Int# (laneB 8# 48#)), intToInt8# (word2Int# (laneB 8# 49#)), intToInt8# (word2Int# (laneB 8# 50#)), intToInt8# (word2Int# (laneB 8# 51#)), intToInt8# (word2Int# (laneB 8# 52#)), intToInt8# (word2Int# (laneB 8# 53#)), intToInt8# (word2Int# (laneB 8# 54#)), intToInt8# (word2Int# (laneB 8# 55#)), intToInt8# (word2Int# (laneB 8# 56#)), intToInt8# (word2Int# (laneB 8# 57#)), intToInt8# (word2Int# (laneB 8# 58#)), intToInt8# (word2Int# (laneB 8# 59#)), intToInt8# (word2Int# (laneB 8# 60#)), intToInt8# (word2Int# (laneB 8# 61#)), intToInt8# (word2Int# (laneB 8# 62#)), intToInt8# (word2Int# (laneB 8# 63#)) #)

packAInt16X32 :: Int# -> Int16X32#
{-# NOINLINE packAInt16X32 #-}
packAInt16X32 _d = packInt16X32# (# intToInt16# (word2Int# (laneA 9# 0#)), intToInt16# (word2Int# (laneA 9# 1#)), intToInt16# (word2Int# (laneA 9# 2#)), intToInt16# (word2Int# (laneA 9# 3#)), intToInt16# (word2Int# (laneA 9# 4#)), intToInt16# (word2Int# (laneA 9# 5#)), intToInt16# (word2Int# (laneA 9# 6#)), intToInt16# (word2Int# (laneA 9# 7#)), intToInt16# (word2Int# (laneA 9# 8#)), intToInt16# (word2Int# (laneA 9# 9#)), intToInt16# (word2Int# (laneA 9# 10#)), intToInt16# (word2Int# (laneA 9# 11#)), intToInt16# (word2Int# (laneA 9# 12#)), intToInt16# (word2Int# (laneA 9# 13#)), intToInt16# (word2Int# (laneA 9# 14#)), intToInt16# (word2Int# (laneA 9# 15#)), intToInt16# (word2Int# (laneA 9# 16#)), intToInt16# (word2Int# (laneA 9# 17#)), intToInt16# (word2Int# (laneA 9# 18#)), intToInt16# (word2Int# (laneA 9# 19#)), intToInt16# (word2Int# (laneA 9# 20#)), intToInt16# (word2Int# (laneA 9# 21#)), intToInt16# (word2Int# (laneA 9# 22#)), intToInt16# (word2Int# (laneA 9# 23#)), intToInt16# (word2Int# (laneA 9# 24#)), intToInt16# (word2Int# (laneA 9# 25#)), intToInt16# (word2Int# (laneA 9# 26#)), intToInt16# (word2Int# (laneA 9# 27#)), intToInt16# (word2Int# (laneA 9# 28#)), intToInt16# (word2Int# (laneA 9# 29#)), intToInt16# (word2Int# (laneA 9# 30#)), intToInt16# (word2Int# (laneA 9# 31#)) #)

packBInt16X32 :: Int# -> Int16X32#
{-# NOINLINE packBInt16X32 #-}
packBInt16X32 _d = packInt16X32# (# intToInt16# (word2Int# (laneB 9# 0#)), intToInt16# (word2Int# (laneB 9# 1#)), intToInt16# (word2Int# (laneB 9# 2#)), intToInt16# (word2Int# (laneB 9# 3#)), intToInt16# (word2Int# (laneB 9# 4#)), intToInt16# (word2Int# (laneB 9# 5#)), intToInt16# (word2Int# (laneB 9# 6#)), intToInt16# (word2Int# (laneB 9# 7#)), intToInt16# (word2Int# (laneB 9# 8#)), intToInt16# (word2Int# (laneB 9# 9#)), intToInt16# (word2Int# (laneB 9# 10#)), intToInt16# (word2Int# (laneB 9# 11#)), intToInt16# (word2Int# (laneB 9# 12#)), intToInt16# (word2Int# (laneB 9# 13#)), intToInt16# (word2Int# (laneB 9# 14#)), intToInt16# (word2Int# (laneB 9# 15#)), intToInt16# (word2Int# (laneB 9# 16#)), intToInt16# (word2Int# (laneB 9# 17#)), intToInt16# (word2Int# (laneB 9# 18#)), intToInt16# (word2Int# (laneB 9# 19#)), intToInt16# (word2Int# (laneB 9# 20#)), intToInt16# (word2Int# (laneB 9# 21#)), intToInt16# (word2Int# (laneB 9# 22#)), intToInt16# (word2Int# (laneB 9# 23#)), intToInt16# (word2Int# (laneB 9# 24#)), intToInt16# (word2Int# (laneB 9# 25#)), intToInt16# (word2Int# (laneB 9# 26#)), intToInt16# (word2Int# (laneB 9# 27#)), intToInt16# (word2Int# (laneB 9# 28#)), intToInt16# (word2Int# (laneB 9# 29#)), intToInt16# (word2Int# (laneB 9# 30#)), intToInt16# (word2Int# (laneB 9# 31#)) #)

packAInt32X16 :: Int# -> Int32X16#
{-# NOINLINE packAInt32X16 #-}
packAInt32X16 _d = packInt32X16# (# intToInt32# (word2Int# (laneA 10# 0#)), intToInt32# (word2Int# (laneA 10# 1#)), intToInt32# (word2Int# (laneA 10# 2#)), intToInt32# (word2Int# (laneA 10# 3#)), intToInt32# (word2Int# (laneA 10# 4#)), intToInt32# (word2Int# (laneA 10# 5#)), intToInt32# (word2Int# (laneA 10# 6#)), intToInt32# (word2Int# (laneA 10# 7#)), intToInt32# (word2Int# (laneA 10# 8#)), intToInt32# (word2Int# (laneA 10# 9#)), intToInt32# (word2Int# (laneA 10# 10#)), intToInt32# (word2Int# (laneA 10# 11#)), intToInt32# (word2Int# (laneA 10# 12#)), intToInt32# (word2Int# (laneA 10# 13#)), intToInt32# (word2Int# (laneA 10# 14#)), intToInt32# (word2Int# (laneA 10# 15#)) #)

packBInt32X16 :: Int# -> Int32X16#
{-# NOINLINE packBInt32X16 #-}
packBInt32X16 _d = packInt32X16# (# intToInt32# (word2Int# (laneB 10# 0#)), intToInt32# (word2Int# (laneB 10# 1#)), intToInt32# (word2Int# (laneB 10# 2#)), intToInt32# (word2Int# (laneB 10# 3#)), intToInt32# (word2Int# (laneB 10# 4#)), intToInt32# (word2Int# (laneB 10# 5#)), intToInt32# (word2Int# (laneB 10# 6#)), intToInt32# (word2Int# (laneB 10# 7#)), intToInt32# (word2Int# (laneB 10# 8#)), intToInt32# (word2Int# (laneB 10# 9#)), intToInt32# (word2Int# (laneB 10# 10#)), intToInt32# (word2Int# (laneB 10# 11#)), intToInt32# (word2Int# (laneB 10# 12#)), intToInt32# (word2Int# (laneB 10# 13#)), intToInt32# (word2Int# (laneB 10# 14#)), intToInt32# (word2Int# (laneB 10# 15#)) #)

packAInt64X8 :: Int# -> Int64X8#
{-# NOINLINE packAInt64X8 #-}
packAInt64X8 _d = packInt64X8# (# intToInt64# (word2Int# (laneA 11# 0#)), intToInt64# (word2Int# (laneA 11# 1#)), intToInt64# (word2Int# (laneA 11# 2#)), intToInt64# (word2Int# (laneA 11# 3#)), intToInt64# (word2Int# (laneA 11# 4#)), intToInt64# (word2Int# (laneA 11# 5#)), intToInt64# (word2Int# (laneA 11# 6#)), intToInt64# (word2Int# (laneA 11# 7#)) #)

packBInt64X8 :: Int# -> Int64X8#
{-# NOINLINE packBInt64X8 #-}
packBInt64X8 _d = packInt64X8# (# intToInt64# (word2Int# (laneB 11# 0#)), intToInt64# (word2Int# (laneB 11# 1#)), intToInt64# (word2Int# (laneB 11# 2#)), intToInt64# (word2Int# (laneB 11# 3#)), intToInt64# (word2Int# (laneB 11# 4#)), intToInt64# (word2Int# (laneB 11# 5#)), intToInt64# (word2Int# (laneB 11# 6#)), intToInt64# (word2Int# (laneB 11# 7#)) #)

packAWord8X16 :: Int# -> Word8X16#
{-# NOINLINE packAWord8X16 #-}
packAWord8X16 _d = packWord8X16# (# wordToWord8# (laneA 12# 0#), wordToWord8# (laneA 12# 1#), wordToWord8# (laneA 12# 2#), wordToWord8# (laneA 12# 3#), wordToWord8# (laneA 12# 4#), wordToWord8# (laneA 12# 5#), wordToWord8# (laneA 12# 6#), wordToWord8# (laneA 12# 7#), wordToWord8# (laneA 12# 8#), wordToWord8# (laneA 12# 9#), wordToWord8# (laneA 12# 10#), wordToWord8# (laneA 12# 11#), wordToWord8# (laneA 12# 12#), wordToWord8# (laneA 12# 13#), wordToWord8# (laneA 12# 14#), wordToWord8# (laneA 12# 15#) #)

packBWord8X16 :: Int# -> Word8X16#
{-# NOINLINE packBWord8X16 #-}
packBWord8X16 _d = packWord8X16# (# wordToWord8# (laneB 12# 0#), wordToWord8# (laneB 12# 1#), wordToWord8# (laneB 12# 2#), wordToWord8# (laneB 12# 3#), wordToWord8# (laneB 12# 4#), wordToWord8# (laneB 12# 5#), wordToWord8# (laneB 12# 6#), wordToWord8# (laneB 12# 7#), wordToWord8# (laneB 12# 8#), wordToWord8# (laneB 12# 9#), wordToWord8# (laneB 12# 10#), wordToWord8# (laneB 12# 11#), wordToWord8# (laneB 12# 12#), wordToWord8# (laneB 12# 13#), wordToWord8# (laneB 12# 14#), wordToWord8# (laneB 12# 15#) #)

packAWord16X8 :: Int# -> Word16X8#
{-# NOINLINE packAWord16X8 #-}
packAWord16X8 _d = packWord16X8# (# wordToWord16# (laneA 13# 0#), wordToWord16# (laneA 13# 1#), wordToWord16# (laneA 13# 2#), wordToWord16# (laneA 13# 3#), wordToWord16# (laneA 13# 4#), wordToWord16# (laneA 13# 5#), wordToWord16# (laneA 13# 6#), wordToWord16# (laneA 13# 7#) #)

packBWord16X8 :: Int# -> Word16X8#
{-# NOINLINE packBWord16X8 #-}
packBWord16X8 _d = packWord16X8# (# wordToWord16# (laneB 13# 0#), wordToWord16# (laneB 13# 1#), wordToWord16# (laneB 13# 2#), wordToWord16# (laneB 13# 3#), wordToWord16# (laneB 13# 4#), wordToWord16# (laneB 13# 5#), wordToWord16# (laneB 13# 6#), wordToWord16# (laneB 13# 7#) #)

packAWord32X4 :: Int# -> Word32X4#
{-# NOINLINE packAWord32X4 #-}
packAWord32X4 _d = packWord32X4# (# wordToWord32# (laneA 14# 0#), wordToWord32# (laneA 14# 1#), wordToWord32# (laneA 14# 2#), wordToWord32# (laneA 14# 3#) #)

packBWord32X4 :: Int# -> Word32X4#
{-# NOINLINE packBWord32X4 #-}
packBWord32X4 _d = packWord32X4# (# wordToWord32# (laneB 14# 0#), wordToWord32# (laneB 14# 1#), wordToWord32# (laneB 14# 2#), wordToWord32# (laneB 14# 3#) #)

packAWord64X2 :: Int# -> Word64X2#
{-# NOINLINE packAWord64X2 #-}
packAWord64X2 _d = packWord64X2# (# wordToWord64# (laneA 15# 0#), wordToWord64# (laneA 15# 1#) #)

packBWord64X2 :: Int# -> Word64X2#
{-# NOINLINE packBWord64X2 #-}
packBWord64X2 _d = packWord64X2# (# wordToWord64# (laneB 15# 0#), wordToWord64# (laneB 15# 1#) #)

packAWord8X32 :: Int# -> Word8X32#
{-# NOINLINE packAWord8X32 #-}
packAWord8X32 _d = packWord8X32# (# wordToWord8# (laneA 16# 0#), wordToWord8# (laneA 16# 1#), wordToWord8# (laneA 16# 2#), wordToWord8# (laneA 16# 3#), wordToWord8# (laneA 16# 4#), wordToWord8# (laneA 16# 5#), wordToWord8# (laneA 16# 6#), wordToWord8# (laneA 16# 7#), wordToWord8# (laneA 16# 8#), wordToWord8# (laneA 16# 9#), wordToWord8# (laneA 16# 10#), wordToWord8# (laneA 16# 11#), wordToWord8# (laneA 16# 12#), wordToWord8# (laneA 16# 13#), wordToWord8# (laneA 16# 14#), wordToWord8# (laneA 16# 15#), wordToWord8# (laneA 16# 16#), wordToWord8# (laneA 16# 17#), wordToWord8# (laneA 16# 18#), wordToWord8# (laneA 16# 19#), wordToWord8# (laneA 16# 20#), wordToWord8# (laneA 16# 21#), wordToWord8# (laneA 16# 22#), wordToWord8# (laneA 16# 23#), wordToWord8# (laneA 16# 24#), wordToWord8# (laneA 16# 25#), wordToWord8# (laneA 16# 26#), wordToWord8# (laneA 16# 27#), wordToWord8# (laneA 16# 28#), wordToWord8# (laneA 16# 29#), wordToWord8# (laneA 16# 30#), wordToWord8# (laneA 16# 31#) #)

packBWord8X32 :: Int# -> Word8X32#
{-# NOINLINE packBWord8X32 #-}
packBWord8X32 _d = packWord8X32# (# wordToWord8# (laneB 16# 0#), wordToWord8# (laneB 16# 1#), wordToWord8# (laneB 16# 2#), wordToWord8# (laneB 16# 3#), wordToWord8# (laneB 16# 4#), wordToWord8# (laneB 16# 5#), wordToWord8# (laneB 16# 6#), wordToWord8# (laneB 16# 7#), wordToWord8# (laneB 16# 8#), wordToWord8# (laneB 16# 9#), wordToWord8# (laneB 16# 10#), wordToWord8# (laneB 16# 11#), wordToWord8# (laneB 16# 12#), wordToWord8# (laneB 16# 13#), wordToWord8# (laneB 16# 14#), wordToWord8# (laneB 16# 15#), wordToWord8# (laneB 16# 16#), wordToWord8# (laneB 16# 17#), wordToWord8# (laneB 16# 18#), wordToWord8# (laneB 16# 19#), wordToWord8# (laneB 16# 20#), wordToWord8# (laneB 16# 21#), wordToWord8# (laneB 16# 22#), wordToWord8# (laneB 16# 23#), wordToWord8# (laneB 16# 24#), wordToWord8# (laneB 16# 25#), wordToWord8# (laneB 16# 26#), wordToWord8# (laneB 16# 27#), wordToWord8# (laneB 16# 28#), wordToWord8# (laneB 16# 29#), wordToWord8# (laneB 16# 30#), wordToWord8# (laneB 16# 31#) #)

packAWord16X16 :: Int# -> Word16X16#
{-# NOINLINE packAWord16X16 #-}
packAWord16X16 _d = packWord16X16# (# wordToWord16# (laneA 17# 0#), wordToWord16# (laneA 17# 1#), wordToWord16# (laneA 17# 2#), wordToWord16# (laneA 17# 3#), wordToWord16# (laneA 17# 4#), wordToWord16# (laneA 17# 5#), wordToWord16# (laneA 17# 6#), wordToWord16# (laneA 17# 7#), wordToWord16# (laneA 17# 8#), wordToWord16# (laneA 17# 9#), wordToWord16# (laneA 17# 10#), wordToWord16# (laneA 17# 11#), wordToWord16# (laneA 17# 12#), wordToWord16# (laneA 17# 13#), wordToWord16# (laneA 17# 14#), wordToWord16# (laneA 17# 15#) #)

packBWord16X16 :: Int# -> Word16X16#
{-# NOINLINE packBWord16X16 #-}
packBWord16X16 _d = packWord16X16# (# wordToWord16# (laneB 17# 0#), wordToWord16# (laneB 17# 1#), wordToWord16# (laneB 17# 2#), wordToWord16# (laneB 17# 3#), wordToWord16# (laneB 17# 4#), wordToWord16# (laneB 17# 5#), wordToWord16# (laneB 17# 6#), wordToWord16# (laneB 17# 7#), wordToWord16# (laneB 17# 8#), wordToWord16# (laneB 17# 9#), wordToWord16# (laneB 17# 10#), wordToWord16# (laneB 17# 11#), wordToWord16# (laneB 17# 12#), wordToWord16# (laneB 17# 13#), wordToWord16# (laneB 17# 14#), wordToWord16# (laneB 17# 15#) #)

packAWord32X8 :: Int# -> Word32X8#
{-# NOINLINE packAWord32X8 #-}
packAWord32X8 _d = packWord32X8# (# wordToWord32# (laneA 18# 0#), wordToWord32# (laneA 18# 1#), wordToWord32# (laneA 18# 2#), wordToWord32# (laneA 18# 3#), wordToWord32# (laneA 18# 4#), wordToWord32# (laneA 18# 5#), wordToWord32# (laneA 18# 6#), wordToWord32# (laneA 18# 7#) #)

packBWord32X8 :: Int# -> Word32X8#
{-# NOINLINE packBWord32X8 #-}
packBWord32X8 _d = packWord32X8# (# wordToWord32# (laneB 18# 0#), wordToWord32# (laneB 18# 1#), wordToWord32# (laneB 18# 2#), wordToWord32# (laneB 18# 3#), wordToWord32# (laneB 18# 4#), wordToWord32# (laneB 18# 5#), wordToWord32# (laneB 18# 6#), wordToWord32# (laneB 18# 7#) #)

packAWord64X4 :: Int# -> Word64X4#
{-# NOINLINE packAWord64X4 #-}
packAWord64X4 _d = packWord64X4# (# wordToWord64# (laneA 19# 0#), wordToWord64# (laneA 19# 1#), wordToWord64# (laneA 19# 2#), wordToWord64# (laneA 19# 3#) #)

packBWord64X4 :: Int# -> Word64X4#
{-# NOINLINE packBWord64X4 #-}
packBWord64X4 _d = packWord64X4# (# wordToWord64# (laneB 19# 0#), wordToWord64# (laneB 19# 1#), wordToWord64# (laneB 19# 2#), wordToWord64# (laneB 19# 3#) #)

packAWord8X64 :: Int# -> Word8X64#
{-# NOINLINE packAWord8X64 #-}
packAWord8X64 _d = packWord8X64# (# wordToWord8# (laneA 20# 0#), wordToWord8# (laneA 20# 1#), wordToWord8# (laneA 20# 2#), wordToWord8# (laneA 20# 3#), wordToWord8# (laneA 20# 4#), wordToWord8# (laneA 20# 5#), wordToWord8# (laneA 20# 6#), wordToWord8# (laneA 20# 7#), wordToWord8# (laneA 20# 8#), wordToWord8# (laneA 20# 9#), wordToWord8# (laneA 20# 10#), wordToWord8# (laneA 20# 11#), wordToWord8# (laneA 20# 12#), wordToWord8# (laneA 20# 13#), wordToWord8# (laneA 20# 14#), wordToWord8# (laneA 20# 15#), wordToWord8# (laneA 20# 16#), wordToWord8# (laneA 20# 17#), wordToWord8# (laneA 20# 18#), wordToWord8# (laneA 20# 19#), wordToWord8# (laneA 20# 20#), wordToWord8# (laneA 20# 21#), wordToWord8# (laneA 20# 22#), wordToWord8# (laneA 20# 23#), wordToWord8# (laneA 20# 24#), wordToWord8# (laneA 20# 25#), wordToWord8# (laneA 20# 26#), wordToWord8# (laneA 20# 27#), wordToWord8# (laneA 20# 28#), wordToWord8# (laneA 20# 29#), wordToWord8# (laneA 20# 30#), wordToWord8# (laneA 20# 31#), wordToWord8# (laneA 20# 32#), wordToWord8# (laneA 20# 33#), wordToWord8# (laneA 20# 34#), wordToWord8# (laneA 20# 35#), wordToWord8# (laneA 20# 36#), wordToWord8# (laneA 20# 37#), wordToWord8# (laneA 20# 38#), wordToWord8# (laneA 20# 39#), wordToWord8# (laneA 20# 40#), wordToWord8# (laneA 20# 41#), wordToWord8# (laneA 20# 42#), wordToWord8# (laneA 20# 43#), wordToWord8# (laneA 20# 44#), wordToWord8# (laneA 20# 45#), wordToWord8# (laneA 20# 46#), wordToWord8# (laneA 20# 47#), wordToWord8# (laneA 20# 48#), wordToWord8# (laneA 20# 49#), wordToWord8# (laneA 20# 50#), wordToWord8# (laneA 20# 51#), wordToWord8# (laneA 20# 52#), wordToWord8# (laneA 20# 53#), wordToWord8# (laneA 20# 54#), wordToWord8# (laneA 20# 55#), wordToWord8# (laneA 20# 56#), wordToWord8# (laneA 20# 57#), wordToWord8# (laneA 20# 58#), wordToWord8# (laneA 20# 59#), wordToWord8# (laneA 20# 60#), wordToWord8# (laneA 20# 61#), wordToWord8# (laneA 20# 62#), wordToWord8# (laneA 20# 63#) #)

packBWord8X64 :: Int# -> Word8X64#
{-# NOINLINE packBWord8X64 #-}
packBWord8X64 _d = packWord8X64# (# wordToWord8# (laneB 20# 0#), wordToWord8# (laneB 20# 1#), wordToWord8# (laneB 20# 2#), wordToWord8# (laneB 20# 3#), wordToWord8# (laneB 20# 4#), wordToWord8# (laneB 20# 5#), wordToWord8# (laneB 20# 6#), wordToWord8# (laneB 20# 7#), wordToWord8# (laneB 20# 8#), wordToWord8# (laneB 20# 9#), wordToWord8# (laneB 20# 10#), wordToWord8# (laneB 20# 11#), wordToWord8# (laneB 20# 12#), wordToWord8# (laneB 20# 13#), wordToWord8# (laneB 20# 14#), wordToWord8# (laneB 20# 15#), wordToWord8# (laneB 20# 16#), wordToWord8# (laneB 20# 17#), wordToWord8# (laneB 20# 18#), wordToWord8# (laneB 20# 19#), wordToWord8# (laneB 20# 20#), wordToWord8# (laneB 20# 21#), wordToWord8# (laneB 20# 22#), wordToWord8# (laneB 20# 23#), wordToWord8# (laneB 20# 24#), wordToWord8# (laneB 20# 25#), wordToWord8# (laneB 20# 26#), wordToWord8# (laneB 20# 27#), wordToWord8# (laneB 20# 28#), wordToWord8# (laneB 20# 29#), wordToWord8# (laneB 20# 30#), wordToWord8# (laneB 20# 31#), wordToWord8# (laneB 20# 32#), wordToWord8# (laneB 20# 33#), wordToWord8# (laneB 20# 34#), wordToWord8# (laneB 20# 35#), wordToWord8# (laneB 20# 36#), wordToWord8# (laneB 20# 37#), wordToWord8# (laneB 20# 38#), wordToWord8# (laneB 20# 39#), wordToWord8# (laneB 20# 40#), wordToWord8# (laneB 20# 41#), wordToWord8# (laneB 20# 42#), wordToWord8# (laneB 20# 43#), wordToWord8# (laneB 20# 44#), wordToWord8# (laneB 20# 45#), wordToWord8# (laneB 20# 46#), wordToWord8# (laneB 20# 47#), wordToWord8# (laneB 20# 48#), wordToWord8# (laneB 20# 49#), wordToWord8# (laneB 20# 50#), wordToWord8# (laneB 20# 51#), wordToWord8# (laneB 20# 52#), wordToWord8# (laneB 20# 53#), wordToWord8# (laneB 20# 54#), wordToWord8# (laneB 20# 55#), wordToWord8# (laneB 20# 56#), wordToWord8# (laneB 20# 57#), wordToWord8# (laneB 20# 58#), wordToWord8# (laneB 20# 59#), wordToWord8# (laneB 20# 60#), wordToWord8# (laneB 20# 61#), wordToWord8# (laneB 20# 62#), wordToWord8# (laneB 20# 63#) #)

packAWord16X32 :: Int# -> Word16X32#
{-# NOINLINE packAWord16X32 #-}
packAWord16X32 _d = packWord16X32# (# wordToWord16# (laneA 21# 0#), wordToWord16# (laneA 21# 1#), wordToWord16# (laneA 21# 2#), wordToWord16# (laneA 21# 3#), wordToWord16# (laneA 21# 4#), wordToWord16# (laneA 21# 5#), wordToWord16# (laneA 21# 6#), wordToWord16# (laneA 21# 7#), wordToWord16# (laneA 21# 8#), wordToWord16# (laneA 21# 9#), wordToWord16# (laneA 21# 10#), wordToWord16# (laneA 21# 11#), wordToWord16# (laneA 21# 12#), wordToWord16# (laneA 21# 13#), wordToWord16# (laneA 21# 14#), wordToWord16# (laneA 21# 15#), wordToWord16# (laneA 21# 16#), wordToWord16# (laneA 21# 17#), wordToWord16# (laneA 21# 18#), wordToWord16# (laneA 21# 19#), wordToWord16# (laneA 21# 20#), wordToWord16# (laneA 21# 21#), wordToWord16# (laneA 21# 22#), wordToWord16# (laneA 21# 23#), wordToWord16# (laneA 21# 24#), wordToWord16# (laneA 21# 25#), wordToWord16# (laneA 21# 26#), wordToWord16# (laneA 21# 27#), wordToWord16# (laneA 21# 28#), wordToWord16# (laneA 21# 29#), wordToWord16# (laneA 21# 30#), wordToWord16# (laneA 21# 31#) #)

packBWord16X32 :: Int# -> Word16X32#
{-# NOINLINE packBWord16X32 #-}
packBWord16X32 _d = packWord16X32# (# wordToWord16# (laneB 21# 0#), wordToWord16# (laneB 21# 1#), wordToWord16# (laneB 21# 2#), wordToWord16# (laneB 21# 3#), wordToWord16# (laneB 21# 4#), wordToWord16# (laneB 21# 5#), wordToWord16# (laneB 21# 6#), wordToWord16# (laneB 21# 7#), wordToWord16# (laneB 21# 8#), wordToWord16# (laneB 21# 9#), wordToWord16# (laneB 21# 10#), wordToWord16# (laneB 21# 11#), wordToWord16# (laneB 21# 12#), wordToWord16# (laneB 21# 13#), wordToWord16# (laneB 21# 14#), wordToWord16# (laneB 21# 15#), wordToWord16# (laneB 21# 16#), wordToWord16# (laneB 21# 17#), wordToWord16# (laneB 21# 18#), wordToWord16# (laneB 21# 19#), wordToWord16# (laneB 21# 20#), wordToWord16# (laneB 21# 21#), wordToWord16# (laneB 21# 22#), wordToWord16# (laneB 21# 23#), wordToWord16# (laneB 21# 24#), wordToWord16# (laneB 21# 25#), wordToWord16# (laneB 21# 26#), wordToWord16# (laneB 21# 27#), wordToWord16# (laneB 21# 28#), wordToWord16# (laneB 21# 29#), wordToWord16# (laneB 21# 30#), wordToWord16# (laneB 21# 31#) #)

packAWord32X16 :: Int# -> Word32X16#
{-# NOINLINE packAWord32X16 #-}
packAWord32X16 _d = packWord32X16# (# wordToWord32# (laneA 22# 0#), wordToWord32# (laneA 22# 1#), wordToWord32# (laneA 22# 2#), wordToWord32# (laneA 22# 3#), wordToWord32# (laneA 22# 4#), wordToWord32# (laneA 22# 5#), wordToWord32# (laneA 22# 6#), wordToWord32# (laneA 22# 7#), wordToWord32# (laneA 22# 8#), wordToWord32# (laneA 22# 9#), wordToWord32# (laneA 22# 10#), wordToWord32# (laneA 22# 11#), wordToWord32# (laneA 22# 12#), wordToWord32# (laneA 22# 13#), wordToWord32# (laneA 22# 14#), wordToWord32# (laneA 22# 15#) #)

packBWord32X16 :: Int# -> Word32X16#
{-# NOINLINE packBWord32X16 #-}
packBWord32X16 _d = packWord32X16# (# wordToWord32# (laneB 22# 0#), wordToWord32# (laneB 22# 1#), wordToWord32# (laneB 22# 2#), wordToWord32# (laneB 22# 3#), wordToWord32# (laneB 22# 4#), wordToWord32# (laneB 22# 5#), wordToWord32# (laneB 22# 6#), wordToWord32# (laneB 22# 7#), wordToWord32# (laneB 22# 8#), wordToWord32# (laneB 22# 9#), wordToWord32# (laneB 22# 10#), wordToWord32# (laneB 22# 11#), wordToWord32# (laneB 22# 12#), wordToWord32# (laneB 22# 13#), wordToWord32# (laneB 22# 14#), wordToWord32# (laneB 22# 15#) #)

packAWord64X8 :: Int# -> Word64X8#
{-# NOINLINE packAWord64X8 #-}
packAWord64X8 _d = packWord64X8# (# wordToWord64# (laneA 23# 0#), wordToWord64# (laneA 23# 1#), wordToWord64# (laneA 23# 2#), wordToWord64# (laneA 23# 3#), wordToWord64# (laneA 23# 4#), wordToWord64# (laneA 23# 5#), wordToWord64# (laneA 23# 6#), wordToWord64# (laneA 23# 7#) #)

packBWord64X8 :: Int# -> Word64X8#
{-# NOINLINE packBWord64X8 #-}
packBWord64X8 _d = packWord64X8# (# wordToWord64# (laneB 23# 0#), wordToWord64# (laneB 23# 1#), wordToWord64# (laneB 23# 2#), wordToWord64# (laneB 23# 3#), wordToWord64# (laneB 23# 4#), wordToWord64# (laneB 23# 5#), wordToWord64# (laneB 23# 6#), wordToWord64# (laneB 23# 7#) #)

packAFloatX4 :: Int# -> FloatX4#
{-# NOINLINE packAFloatX4 #-}
packAFloatX4 _d = packFloatX4# (# castWord32ToFloat# (wordToWord32# (laneA 24# 0#)), castWord32ToFloat# (wordToWord32# (laneA 24# 1#)), castWord32ToFloat# (wordToWord32# (laneA 24# 2#)), castWord32ToFloat# (wordToWord32# (laneA 24# 3#)) #)

packBFloatX4 :: Int# -> FloatX4#
{-# NOINLINE packBFloatX4 #-}
packBFloatX4 _d = packFloatX4# (# castWord32ToFloat# (wordToWord32# (laneB 24# 0#)), castWord32ToFloat# (wordToWord32# (laneB 24# 1#)), castWord32ToFloat# (wordToWord32# (laneB 24# 2#)), castWord32ToFloat# (wordToWord32# (laneB 24# 3#)) #)

packADoubleX2 :: Int# -> DoubleX2#
{-# NOINLINE packADoubleX2 #-}
packADoubleX2 _d = packDoubleX2# (# castWord64ToDouble# (wordToWord64# (laneA 25# 0#)), castWord64ToDouble# (wordToWord64# (laneA 25# 1#)) #)

packBDoubleX2 :: Int# -> DoubleX2#
{-# NOINLINE packBDoubleX2 #-}
packBDoubleX2 _d = packDoubleX2# (# castWord64ToDouble# (wordToWord64# (laneB 25# 0#)), castWord64ToDouble# (wordToWord64# (laneB 25# 1#)) #)

packAFloatX8 :: Int# -> FloatX8#
{-# NOINLINE packAFloatX8 #-}
packAFloatX8 _d = packFloatX8# (# castWord32ToFloat# (wordToWord32# (laneA 26# 0#)), castWord32ToFloat# (wordToWord32# (laneA 26# 1#)), castWord32ToFloat# (wordToWord32# (laneA 26# 2#)), castWord32ToFloat# (wordToWord32# (laneA 26# 3#)), castWord32ToFloat# (wordToWord32# (laneA 26# 4#)), castWord32ToFloat# (wordToWord32# (laneA 26# 5#)), castWord32ToFloat# (wordToWord32# (laneA 26# 6#)), castWord32ToFloat# (wordToWord32# (laneA 26# 7#)) #)

packBFloatX8 :: Int# -> FloatX8#
{-# NOINLINE packBFloatX8 #-}
packBFloatX8 _d = packFloatX8# (# castWord32ToFloat# (wordToWord32# (laneB 26# 0#)), castWord32ToFloat# (wordToWord32# (laneB 26# 1#)), castWord32ToFloat# (wordToWord32# (laneB 26# 2#)), castWord32ToFloat# (wordToWord32# (laneB 26# 3#)), castWord32ToFloat# (wordToWord32# (laneB 26# 4#)), castWord32ToFloat# (wordToWord32# (laneB 26# 5#)), castWord32ToFloat# (wordToWord32# (laneB 26# 6#)), castWord32ToFloat# (wordToWord32# (laneB 26# 7#)) #)

packADoubleX4 :: Int# -> DoubleX4#
{-# NOINLINE packADoubleX4 #-}
packADoubleX4 _d = packDoubleX4# (# castWord64ToDouble# (wordToWord64# (laneA 27# 0#)), castWord64ToDouble# (wordToWord64# (laneA 27# 1#)), castWord64ToDouble# (wordToWord64# (laneA 27# 2#)), castWord64ToDouble# (wordToWord64# (laneA 27# 3#)) #)

packBDoubleX4 :: Int# -> DoubleX4#
{-# NOINLINE packBDoubleX4 #-}
packBDoubleX4 _d = packDoubleX4# (# castWord64ToDouble# (wordToWord64# (laneB 27# 0#)), castWord64ToDouble# (wordToWord64# (laneB 27# 1#)), castWord64ToDouble# (wordToWord64# (laneB 27# 2#)), castWord64ToDouble# (wordToWord64# (laneB 27# 3#)) #)

packAFloatX16 :: Int# -> FloatX16#
{-# NOINLINE packAFloatX16 #-}
packAFloatX16 _d = packFloatX16# (# castWord32ToFloat# (wordToWord32# (laneA 28# 0#)), castWord32ToFloat# (wordToWord32# (laneA 28# 1#)), castWord32ToFloat# (wordToWord32# (laneA 28# 2#)), castWord32ToFloat# (wordToWord32# (laneA 28# 3#)), castWord32ToFloat# (wordToWord32# (laneA 28# 4#)), castWord32ToFloat# (wordToWord32# (laneA 28# 5#)), castWord32ToFloat# (wordToWord32# (laneA 28# 6#)), castWord32ToFloat# (wordToWord32# (laneA 28# 7#)), castWord32ToFloat# (wordToWord32# (laneA 28# 8#)), castWord32ToFloat# (wordToWord32# (laneA 28# 9#)), castWord32ToFloat# (wordToWord32# (laneA 28# 10#)), castWord32ToFloat# (wordToWord32# (laneA 28# 11#)), castWord32ToFloat# (wordToWord32# (laneA 28# 12#)), castWord32ToFloat# (wordToWord32# (laneA 28# 13#)), castWord32ToFloat# (wordToWord32# (laneA 28# 14#)), castWord32ToFloat# (wordToWord32# (laneA 28# 15#)) #)

packBFloatX16 :: Int# -> FloatX16#
{-# NOINLINE packBFloatX16 #-}
packBFloatX16 _d = packFloatX16# (# castWord32ToFloat# (wordToWord32# (laneB 28# 0#)), castWord32ToFloat# (wordToWord32# (laneB 28# 1#)), castWord32ToFloat# (wordToWord32# (laneB 28# 2#)), castWord32ToFloat# (wordToWord32# (laneB 28# 3#)), castWord32ToFloat# (wordToWord32# (laneB 28# 4#)), castWord32ToFloat# (wordToWord32# (laneB 28# 5#)), castWord32ToFloat# (wordToWord32# (laneB 28# 6#)), castWord32ToFloat# (wordToWord32# (laneB 28# 7#)), castWord32ToFloat# (wordToWord32# (laneB 28# 8#)), castWord32ToFloat# (wordToWord32# (laneB 28# 9#)), castWord32ToFloat# (wordToWord32# (laneB 28# 10#)), castWord32ToFloat# (wordToWord32# (laneB 28# 11#)), castWord32ToFloat# (wordToWord32# (laneB 28# 12#)), castWord32ToFloat# (wordToWord32# (laneB 28# 13#)), castWord32ToFloat# (wordToWord32# (laneB 28# 14#)), castWord32ToFloat# (wordToWord32# (laneB 28# 15#)) #)

packADoubleX8 :: Int# -> DoubleX8#
{-# NOINLINE packADoubleX8 #-}
packADoubleX8 _d = packDoubleX8# (# castWord64ToDouble# (wordToWord64# (laneA 29# 0#)), castWord64ToDouble# (wordToWord64# (laneA 29# 1#)), castWord64ToDouble# (wordToWord64# (laneA 29# 2#)), castWord64ToDouble# (wordToWord64# (laneA 29# 3#)), castWord64ToDouble# (wordToWord64# (laneA 29# 4#)), castWord64ToDouble# (wordToWord64# (laneA 29# 5#)), castWord64ToDouble# (wordToWord64# (laneA 29# 6#)), castWord64ToDouble# (wordToWord64# (laneA 29# 7#)) #)

packBDoubleX8 :: Int# -> DoubleX8#
{-# NOINLINE packBDoubleX8 #-}
packBDoubleX8 _d = packDoubleX8# (# castWord64ToDouble# (wordToWord64# (laneB 29# 0#)), castWord64ToDouble# (wordToWord64# (laneB 29# 1#)), castWord64ToDouble# (wordToWord64# (laneB 29# 2#)), castWord64ToDouble# (wordToWord64# (laneB 29# 3#)), castWord64ToDouble# (wordToWord64# (laneB 29# 4#)), castWord64ToDouble# (wordToWord64# (laneB 29# 5#)), castWord64ToDouble# (wordToWord64# (laneB 29# 6#)), castWord64ToDouble# (wordToWord64# (laneB 29# 7#)) #)

selInt8X16 :: Int8X16# -> Int# -> Int#
selInt8X16 v lane = case unpackInt8X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> int8ToInt# e0
    1# -> int8ToInt# e1
    2# -> int8ToInt# e2
    3# -> int8ToInt# e3
    4# -> int8ToInt# e4
    5# -> int8ToInt# e5
    6# -> int8ToInt# e6
    7# -> int8ToInt# e7
    8# -> int8ToInt# e8
    9# -> int8ToInt# e9
    10# -> int8ToInt# e10
    11# -> int8ToInt# e11
    12# -> int8ToInt# e12
    13# -> int8ToInt# e13
    14# -> int8ToInt# e14
    _ -> int8ToInt# e15

selInt16X8 :: Int16X8# -> Int# -> Int#
selInt16X8 v lane = case unpackInt16X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> int16ToInt# e0
    1# -> int16ToInt# e1
    2# -> int16ToInt# e2
    3# -> int16ToInt# e3
    4# -> int16ToInt# e4
    5# -> int16ToInt# e5
    6# -> int16ToInt# e6
    _ -> int16ToInt# e7

selInt32X4 :: Int32X4# -> Int# -> Int#
selInt32X4 v lane = case unpackInt32X4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> int32ToInt# e0
    1# -> int32ToInt# e1
    2# -> int32ToInt# e2
    _ -> int32ToInt# e3

selInt64X2 :: Int64X2# -> Int# -> Int#
selInt64X2 v lane = case unpackInt64X2# v of
  (# e0, e1 #) -> case lane of
    0# -> int64ToInt# e0
    _ -> int64ToInt# e1

selInt8X32 :: Int8X32# -> Int# -> Int#
selInt8X32 v lane = case unpackInt8X32# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31 #) -> case lane of
    0# -> int8ToInt# e0
    1# -> int8ToInt# e1
    2# -> int8ToInt# e2
    3# -> int8ToInt# e3
    4# -> int8ToInt# e4
    5# -> int8ToInt# e5
    6# -> int8ToInt# e6
    7# -> int8ToInt# e7
    8# -> int8ToInt# e8
    9# -> int8ToInt# e9
    10# -> int8ToInt# e10
    11# -> int8ToInt# e11
    12# -> int8ToInt# e12
    13# -> int8ToInt# e13
    14# -> int8ToInt# e14
    15# -> int8ToInt# e15
    16# -> int8ToInt# e16
    17# -> int8ToInt# e17
    18# -> int8ToInt# e18
    19# -> int8ToInt# e19
    20# -> int8ToInt# e20
    21# -> int8ToInt# e21
    22# -> int8ToInt# e22
    23# -> int8ToInt# e23
    24# -> int8ToInt# e24
    25# -> int8ToInt# e25
    26# -> int8ToInt# e26
    27# -> int8ToInt# e27
    28# -> int8ToInt# e28
    29# -> int8ToInt# e29
    30# -> int8ToInt# e30
    _ -> int8ToInt# e31

selInt16X16 :: Int16X16# -> Int# -> Int#
selInt16X16 v lane = case unpackInt16X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> int16ToInt# e0
    1# -> int16ToInt# e1
    2# -> int16ToInt# e2
    3# -> int16ToInt# e3
    4# -> int16ToInt# e4
    5# -> int16ToInt# e5
    6# -> int16ToInt# e6
    7# -> int16ToInt# e7
    8# -> int16ToInt# e8
    9# -> int16ToInt# e9
    10# -> int16ToInt# e10
    11# -> int16ToInt# e11
    12# -> int16ToInt# e12
    13# -> int16ToInt# e13
    14# -> int16ToInt# e14
    _ -> int16ToInt# e15

selInt32X8 :: Int32X8# -> Int# -> Int#
selInt32X8 v lane = case unpackInt32X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> int32ToInt# e0
    1# -> int32ToInt# e1
    2# -> int32ToInt# e2
    3# -> int32ToInt# e3
    4# -> int32ToInt# e4
    5# -> int32ToInt# e5
    6# -> int32ToInt# e6
    _ -> int32ToInt# e7

selInt64X4 :: Int64X4# -> Int# -> Int#
selInt64X4 v lane = case unpackInt64X4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> int64ToInt# e0
    1# -> int64ToInt# e1
    2# -> int64ToInt# e2
    _ -> int64ToInt# e3

selInt8X64 :: Int8X64# -> Int# -> Int#
selInt8X64 v lane = case unpackInt8X64# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31, e32, e33, e34, e35, e36, e37, e38, e39, e40, e41, e42, e43, e44, e45, e46, e47, e48, e49, e50, e51, e52, e53, e54, e55, e56, e57, e58, e59, e60, e61, e62, e63 #) -> case lane of
    0# -> int8ToInt# e0
    1# -> int8ToInt# e1
    2# -> int8ToInt# e2
    3# -> int8ToInt# e3
    4# -> int8ToInt# e4
    5# -> int8ToInt# e5
    6# -> int8ToInt# e6
    7# -> int8ToInt# e7
    8# -> int8ToInt# e8
    9# -> int8ToInt# e9
    10# -> int8ToInt# e10
    11# -> int8ToInt# e11
    12# -> int8ToInt# e12
    13# -> int8ToInt# e13
    14# -> int8ToInt# e14
    15# -> int8ToInt# e15
    16# -> int8ToInt# e16
    17# -> int8ToInt# e17
    18# -> int8ToInt# e18
    19# -> int8ToInt# e19
    20# -> int8ToInt# e20
    21# -> int8ToInt# e21
    22# -> int8ToInt# e22
    23# -> int8ToInt# e23
    24# -> int8ToInt# e24
    25# -> int8ToInt# e25
    26# -> int8ToInt# e26
    27# -> int8ToInt# e27
    28# -> int8ToInt# e28
    29# -> int8ToInt# e29
    30# -> int8ToInt# e30
    31# -> int8ToInt# e31
    32# -> int8ToInt# e32
    33# -> int8ToInt# e33
    34# -> int8ToInt# e34
    35# -> int8ToInt# e35
    36# -> int8ToInt# e36
    37# -> int8ToInt# e37
    38# -> int8ToInt# e38
    39# -> int8ToInt# e39
    40# -> int8ToInt# e40
    41# -> int8ToInt# e41
    42# -> int8ToInt# e42
    43# -> int8ToInt# e43
    44# -> int8ToInt# e44
    45# -> int8ToInt# e45
    46# -> int8ToInt# e46
    47# -> int8ToInt# e47
    48# -> int8ToInt# e48
    49# -> int8ToInt# e49
    50# -> int8ToInt# e50
    51# -> int8ToInt# e51
    52# -> int8ToInt# e52
    53# -> int8ToInt# e53
    54# -> int8ToInt# e54
    55# -> int8ToInt# e55
    56# -> int8ToInt# e56
    57# -> int8ToInt# e57
    58# -> int8ToInt# e58
    59# -> int8ToInt# e59
    60# -> int8ToInt# e60
    61# -> int8ToInt# e61
    62# -> int8ToInt# e62
    _ -> int8ToInt# e63

selInt16X32 :: Int16X32# -> Int# -> Int#
selInt16X32 v lane = case unpackInt16X32# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31 #) -> case lane of
    0# -> int16ToInt# e0
    1# -> int16ToInt# e1
    2# -> int16ToInt# e2
    3# -> int16ToInt# e3
    4# -> int16ToInt# e4
    5# -> int16ToInt# e5
    6# -> int16ToInt# e6
    7# -> int16ToInt# e7
    8# -> int16ToInt# e8
    9# -> int16ToInt# e9
    10# -> int16ToInt# e10
    11# -> int16ToInt# e11
    12# -> int16ToInt# e12
    13# -> int16ToInt# e13
    14# -> int16ToInt# e14
    15# -> int16ToInt# e15
    16# -> int16ToInt# e16
    17# -> int16ToInt# e17
    18# -> int16ToInt# e18
    19# -> int16ToInt# e19
    20# -> int16ToInt# e20
    21# -> int16ToInt# e21
    22# -> int16ToInt# e22
    23# -> int16ToInt# e23
    24# -> int16ToInt# e24
    25# -> int16ToInt# e25
    26# -> int16ToInt# e26
    27# -> int16ToInt# e27
    28# -> int16ToInt# e28
    29# -> int16ToInt# e29
    30# -> int16ToInt# e30
    _ -> int16ToInt# e31

selInt32X16 :: Int32X16# -> Int# -> Int#
selInt32X16 v lane = case unpackInt32X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> int32ToInt# e0
    1# -> int32ToInt# e1
    2# -> int32ToInt# e2
    3# -> int32ToInt# e3
    4# -> int32ToInt# e4
    5# -> int32ToInt# e5
    6# -> int32ToInt# e6
    7# -> int32ToInt# e7
    8# -> int32ToInt# e8
    9# -> int32ToInt# e9
    10# -> int32ToInt# e10
    11# -> int32ToInt# e11
    12# -> int32ToInt# e12
    13# -> int32ToInt# e13
    14# -> int32ToInt# e14
    _ -> int32ToInt# e15

selInt64X8 :: Int64X8# -> Int# -> Int#
selInt64X8 v lane = case unpackInt64X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> int64ToInt# e0
    1# -> int64ToInt# e1
    2# -> int64ToInt# e2
    3# -> int64ToInt# e3
    4# -> int64ToInt# e4
    5# -> int64ToInt# e5
    6# -> int64ToInt# e6
    _ -> int64ToInt# e7

selWord8X16 :: Word8X16# -> Int# -> Int#
selWord8X16 v lane = case unpackWord8X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> word2Int# (word8ToWord# e0)
    1# -> word2Int# (word8ToWord# e1)
    2# -> word2Int# (word8ToWord# e2)
    3# -> word2Int# (word8ToWord# e3)
    4# -> word2Int# (word8ToWord# e4)
    5# -> word2Int# (word8ToWord# e5)
    6# -> word2Int# (word8ToWord# e6)
    7# -> word2Int# (word8ToWord# e7)
    8# -> word2Int# (word8ToWord# e8)
    9# -> word2Int# (word8ToWord# e9)
    10# -> word2Int# (word8ToWord# e10)
    11# -> word2Int# (word8ToWord# e11)
    12# -> word2Int# (word8ToWord# e12)
    13# -> word2Int# (word8ToWord# e13)
    14# -> word2Int# (word8ToWord# e14)
    _ -> word2Int# (word8ToWord# e15)

selWord16X8 :: Word16X8# -> Int# -> Int#
selWord16X8 v lane = case unpackWord16X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word16ToWord# e0)
    1# -> word2Int# (word16ToWord# e1)
    2# -> word2Int# (word16ToWord# e2)
    3# -> word2Int# (word16ToWord# e3)
    4# -> word2Int# (word16ToWord# e4)
    5# -> word2Int# (word16ToWord# e5)
    6# -> word2Int# (word16ToWord# e6)
    _ -> word2Int# (word16ToWord# e7)

selWord32X4 :: Word32X4# -> Int# -> Int#
selWord32X4 v lane = case unpackWord32X4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word32ToWord# e0)
    1# -> word2Int# (word32ToWord# e1)
    2# -> word2Int# (word32ToWord# e2)
    _ -> word2Int# (word32ToWord# e3)

selWord64X2 :: Word64X2# -> Int# -> Int#
selWord64X2 v lane = case unpackWord64X2# v of
  (# e0, e1 #) -> case lane of
    0# -> word2Int# (word64ToWord# e0)
    _ -> word2Int# (word64ToWord# e1)

selWord8X32 :: Word8X32# -> Int# -> Int#
selWord8X32 v lane = case unpackWord8X32# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31 #) -> case lane of
    0# -> word2Int# (word8ToWord# e0)
    1# -> word2Int# (word8ToWord# e1)
    2# -> word2Int# (word8ToWord# e2)
    3# -> word2Int# (word8ToWord# e3)
    4# -> word2Int# (word8ToWord# e4)
    5# -> word2Int# (word8ToWord# e5)
    6# -> word2Int# (word8ToWord# e6)
    7# -> word2Int# (word8ToWord# e7)
    8# -> word2Int# (word8ToWord# e8)
    9# -> word2Int# (word8ToWord# e9)
    10# -> word2Int# (word8ToWord# e10)
    11# -> word2Int# (word8ToWord# e11)
    12# -> word2Int# (word8ToWord# e12)
    13# -> word2Int# (word8ToWord# e13)
    14# -> word2Int# (word8ToWord# e14)
    15# -> word2Int# (word8ToWord# e15)
    16# -> word2Int# (word8ToWord# e16)
    17# -> word2Int# (word8ToWord# e17)
    18# -> word2Int# (word8ToWord# e18)
    19# -> word2Int# (word8ToWord# e19)
    20# -> word2Int# (word8ToWord# e20)
    21# -> word2Int# (word8ToWord# e21)
    22# -> word2Int# (word8ToWord# e22)
    23# -> word2Int# (word8ToWord# e23)
    24# -> word2Int# (word8ToWord# e24)
    25# -> word2Int# (word8ToWord# e25)
    26# -> word2Int# (word8ToWord# e26)
    27# -> word2Int# (word8ToWord# e27)
    28# -> word2Int# (word8ToWord# e28)
    29# -> word2Int# (word8ToWord# e29)
    30# -> word2Int# (word8ToWord# e30)
    _ -> word2Int# (word8ToWord# e31)

selWord16X16 :: Word16X16# -> Int# -> Int#
selWord16X16 v lane = case unpackWord16X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> word2Int# (word16ToWord# e0)
    1# -> word2Int# (word16ToWord# e1)
    2# -> word2Int# (word16ToWord# e2)
    3# -> word2Int# (word16ToWord# e3)
    4# -> word2Int# (word16ToWord# e4)
    5# -> word2Int# (word16ToWord# e5)
    6# -> word2Int# (word16ToWord# e6)
    7# -> word2Int# (word16ToWord# e7)
    8# -> word2Int# (word16ToWord# e8)
    9# -> word2Int# (word16ToWord# e9)
    10# -> word2Int# (word16ToWord# e10)
    11# -> word2Int# (word16ToWord# e11)
    12# -> word2Int# (word16ToWord# e12)
    13# -> word2Int# (word16ToWord# e13)
    14# -> word2Int# (word16ToWord# e14)
    _ -> word2Int# (word16ToWord# e15)

selWord32X8 :: Word32X8# -> Int# -> Int#
selWord32X8 v lane = case unpackWord32X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word32ToWord# e0)
    1# -> word2Int# (word32ToWord# e1)
    2# -> word2Int# (word32ToWord# e2)
    3# -> word2Int# (word32ToWord# e3)
    4# -> word2Int# (word32ToWord# e4)
    5# -> word2Int# (word32ToWord# e5)
    6# -> word2Int# (word32ToWord# e6)
    _ -> word2Int# (word32ToWord# e7)

selWord64X4 :: Word64X4# -> Int# -> Int#
selWord64X4 v lane = case unpackWord64X4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word64ToWord# e0)
    1# -> word2Int# (word64ToWord# e1)
    2# -> word2Int# (word64ToWord# e2)
    _ -> word2Int# (word64ToWord# e3)

selWord8X64 :: Word8X64# -> Int# -> Int#
selWord8X64 v lane = case unpackWord8X64# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31, e32, e33, e34, e35, e36, e37, e38, e39, e40, e41, e42, e43, e44, e45, e46, e47, e48, e49, e50, e51, e52, e53, e54, e55, e56, e57, e58, e59, e60, e61, e62, e63 #) -> case lane of
    0# -> word2Int# (word8ToWord# e0)
    1# -> word2Int# (word8ToWord# e1)
    2# -> word2Int# (word8ToWord# e2)
    3# -> word2Int# (word8ToWord# e3)
    4# -> word2Int# (word8ToWord# e4)
    5# -> word2Int# (word8ToWord# e5)
    6# -> word2Int# (word8ToWord# e6)
    7# -> word2Int# (word8ToWord# e7)
    8# -> word2Int# (word8ToWord# e8)
    9# -> word2Int# (word8ToWord# e9)
    10# -> word2Int# (word8ToWord# e10)
    11# -> word2Int# (word8ToWord# e11)
    12# -> word2Int# (word8ToWord# e12)
    13# -> word2Int# (word8ToWord# e13)
    14# -> word2Int# (word8ToWord# e14)
    15# -> word2Int# (word8ToWord# e15)
    16# -> word2Int# (word8ToWord# e16)
    17# -> word2Int# (word8ToWord# e17)
    18# -> word2Int# (word8ToWord# e18)
    19# -> word2Int# (word8ToWord# e19)
    20# -> word2Int# (word8ToWord# e20)
    21# -> word2Int# (word8ToWord# e21)
    22# -> word2Int# (word8ToWord# e22)
    23# -> word2Int# (word8ToWord# e23)
    24# -> word2Int# (word8ToWord# e24)
    25# -> word2Int# (word8ToWord# e25)
    26# -> word2Int# (word8ToWord# e26)
    27# -> word2Int# (word8ToWord# e27)
    28# -> word2Int# (word8ToWord# e28)
    29# -> word2Int# (word8ToWord# e29)
    30# -> word2Int# (word8ToWord# e30)
    31# -> word2Int# (word8ToWord# e31)
    32# -> word2Int# (word8ToWord# e32)
    33# -> word2Int# (word8ToWord# e33)
    34# -> word2Int# (word8ToWord# e34)
    35# -> word2Int# (word8ToWord# e35)
    36# -> word2Int# (word8ToWord# e36)
    37# -> word2Int# (word8ToWord# e37)
    38# -> word2Int# (word8ToWord# e38)
    39# -> word2Int# (word8ToWord# e39)
    40# -> word2Int# (word8ToWord# e40)
    41# -> word2Int# (word8ToWord# e41)
    42# -> word2Int# (word8ToWord# e42)
    43# -> word2Int# (word8ToWord# e43)
    44# -> word2Int# (word8ToWord# e44)
    45# -> word2Int# (word8ToWord# e45)
    46# -> word2Int# (word8ToWord# e46)
    47# -> word2Int# (word8ToWord# e47)
    48# -> word2Int# (word8ToWord# e48)
    49# -> word2Int# (word8ToWord# e49)
    50# -> word2Int# (word8ToWord# e50)
    51# -> word2Int# (word8ToWord# e51)
    52# -> word2Int# (word8ToWord# e52)
    53# -> word2Int# (word8ToWord# e53)
    54# -> word2Int# (word8ToWord# e54)
    55# -> word2Int# (word8ToWord# e55)
    56# -> word2Int# (word8ToWord# e56)
    57# -> word2Int# (word8ToWord# e57)
    58# -> word2Int# (word8ToWord# e58)
    59# -> word2Int# (word8ToWord# e59)
    60# -> word2Int# (word8ToWord# e60)
    61# -> word2Int# (word8ToWord# e61)
    62# -> word2Int# (word8ToWord# e62)
    _ -> word2Int# (word8ToWord# e63)

selWord16X32 :: Word16X32# -> Int# -> Int#
selWord16X32 v lane = case unpackWord16X32# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24, e25, e26, e27, e28, e29, e30, e31 #) -> case lane of
    0# -> word2Int# (word16ToWord# e0)
    1# -> word2Int# (word16ToWord# e1)
    2# -> word2Int# (word16ToWord# e2)
    3# -> word2Int# (word16ToWord# e3)
    4# -> word2Int# (word16ToWord# e4)
    5# -> word2Int# (word16ToWord# e5)
    6# -> word2Int# (word16ToWord# e6)
    7# -> word2Int# (word16ToWord# e7)
    8# -> word2Int# (word16ToWord# e8)
    9# -> word2Int# (word16ToWord# e9)
    10# -> word2Int# (word16ToWord# e10)
    11# -> word2Int# (word16ToWord# e11)
    12# -> word2Int# (word16ToWord# e12)
    13# -> word2Int# (word16ToWord# e13)
    14# -> word2Int# (word16ToWord# e14)
    15# -> word2Int# (word16ToWord# e15)
    16# -> word2Int# (word16ToWord# e16)
    17# -> word2Int# (word16ToWord# e17)
    18# -> word2Int# (word16ToWord# e18)
    19# -> word2Int# (word16ToWord# e19)
    20# -> word2Int# (word16ToWord# e20)
    21# -> word2Int# (word16ToWord# e21)
    22# -> word2Int# (word16ToWord# e22)
    23# -> word2Int# (word16ToWord# e23)
    24# -> word2Int# (word16ToWord# e24)
    25# -> word2Int# (word16ToWord# e25)
    26# -> word2Int# (word16ToWord# e26)
    27# -> word2Int# (word16ToWord# e27)
    28# -> word2Int# (word16ToWord# e28)
    29# -> word2Int# (word16ToWord# e29)
    30# -> word2Int# (word16ToWord# e30)
    _ -> word2Int# (word16ToWord# e31)

selWord32X16 :: Word32X16# -> Int# -> Int#
selWord32X16 v lane = case unpackWord32X16# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15 #) -> case lane of
    0# -> word2Int# (word32ToWord# e0)
    1# -> word2Int# (word32ToWord# e1)
    2# -> word2Int# (word32ToWord# e2)
    3# -> word2Int# (word32ToWord# e3)
    4# -> word2Int# (word32ToWord# e4)
    5# -> word2Int# (word32ToWord# e5)
    6# -> word2Int# (word32ToWord# e6)
    7# -> word2Int# (word32ToWord# e7)
    8# -> word2Int# (word32ToWord# e8)
    9# -> word2Int# (word32ToWord# e9)
    10# -> word2Int# (word32ToWord# e10)
    11# -> word2Int# (word32ToWord# e11)
    12# -> word2Int# (word32ToWord# e12)
    13# -> word2Int# (word32ToWord# e13)
    14# -> word2Int# (word32ToWord# e14)
    _ -> word2Int# (word32ToWord# e15)

selWord64X8 :: Word64X8# -> Int# -> Int#
selWord64X8 v lane = case unpackWord64X8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word64ToWord# e0)
    1# -> word2Int# (word64ToWord# e1)
    2# -> word2Int# (word64ToWord# e2)
    3# -> word2Int# (word64ToWord# e3)
    4# -> word2Int# (word64ToWord# e4)
    5# -> word2Int# (word64ToWord# e5)
    6# -> word2Int# (word64ToWord# e6)
    _ -> word2Int# (word64ToWord# e7)

selFloatX4 :: FloatX4# -> Int# -> Int#
selFloatX4 v lane = case unpackFloatX4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word32ToWord# (castFloatToWord32# e0))
    1# -> word2Int# (word32ToWord# (castFloatToWord32# e1))
    2# -> word2Int# (word32ToWord# (castFloatToWord32# e2))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# e3))

selDoubleX2 :: DoubleX2# -> Int# -> Int#
selDoubleX2 v lane = case unpackDoubleX2# v of
  (# e0, e1 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e1))

selFloatX8 :: FloatX8# -> Int# -> Int#
selFloatX8 v lane = case unpackFloatX8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word32ToWord# (castFloatToWord32# e0))
    1# -> word2Int# (word32ToWord# (castFloatToWord32# e1))
    2# -> word2Int# (word32ToWord# (castFloatToWord32# e2))
    3# -> word2Int# (word32ToWord# (castFloatToWord32# e3))
    4# -> word2Int# (word32ToWord# (castFloatToWord32# e4))
    5# -> word2Int# (word32ToWord# (castFloatToWord32# e5))
    6# -> word2Int# (word32ToWord# (castFloatToWord32# e6))
    _ -> word2Int# (word32ToWord# (castFloatToWord32# e7))

selDoubleX4 :: DoubleX4# -> Int# -> Int#
selDoubleX4 v lane = case unpackDoubleX4# v of
  (# e0, e1, e2, e3 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    1# -> word2Int# (word64ToWord# (castDoubleToWord64# e1))
    2# -> word2Int# (word64ToWord# (castDoubleToWord64# e2))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e3))

selFloatX16 :: FloatX16# -> Int# -> Int#
selFloatX16 v lane = case unpackFloatX16# v of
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

selDoubleX8 :: DoubleX8# -> Int# -> Int#
selDoubleX8 v lane = case unpackDoubleX8# v of
  (# e0, e1, e2, e3, e4, e5, e6, e7 #) -> case lane of
    0# -> word2Int# (word64ToWord# (castDoubleToWord64# e0))
    1# -> word2Int# (word64ToWord# (castDoubleToWord64# e1))
    2# -> word2Int# (word64ToWord# (castDoubleToWord64# e2))
    3# -> word2Int# (word64ToWord# (castDoubleToWord64# e3))
    4# -> word2Int# (word64ToWord# (castDoubleToWord64# e4))
    5# -> word2Int# (word64ToWord# (castDoubleToWord64# e5))
    6# -> word2Int# (word64ToWord# (castDoubleToWord64# e6))
    _ -> word2Int# (word64ToWord# (castDoubleToWord64# e7))

addV :: Int# -> Int# -> Int#
addV kind lane = case kind of
  0# -> selInt8X16 (plusInt8X16# (packAInt8X16 lane) (packBInt8X16 lane)) lane
  1# -> selInt16X8 (plusInt16X8# (packAInt16X8 lane) (packBInt16X8 lane)) lane
  2# -> selInt32X4 (plusInt32X4# (packAInt32X4 lane) (packBInt32X4 lane)) lane
  3# -> selInt64X2 (plusInt64X2# (packAInt64X2 lane) (packBInt64X2 lane)) lane
  4# -> selInt8X32 (plusInt8X32# (packAInt8X32 lane) (packBInt8X32 lane)) lane
  5# -> selInt16X16 (plusInt16X16# (packAInt16X16 lane) (packBInt16X16 lane)) lane
  6# -> selInt32X8 (plusInt32X8# (packAInt32X8 lane) (packBInt32X8 lane)) lane
  7# -> selInt64X4 (plusInt64X4# (packAInt64X4 lane) (packBInt64X4 lane)) lane
  8# -> selInt8X64 (plusInt8X64# (packAInt8X64 lane) (packBInt8X64 lane)) lane
  9# -> selInt16X32 (plusInt16X32# (packAInt16X32 lane) (packBInt16X32 lane)) lane
  10# -> selInt32X16 (plusInt32X16# (packAInt32X16 lane) (packBInt32X16 lane)) lane
  11# -> selInt64X8 (plusInt64X8# (packAInt64X8 lane) (packBInt64X8 lane)) lane
  12# -> selWord8X16 (plusWord8X16# (packAWord8X16 lane) (packBWord8X16 lane)) lane
  13# -> selWord16X8 (plusWord16X8# (packAWord16X8 lane) (packBWord16X8 lane)) lane
  14# -> selWord32X4 (plusWord32X4# (packAWord32X4 lane) (packBWord32X4 lane)) lane
  15# -> selWord64X2 (plusWord64X2# (packAWord64X2 lane) (packBWord64X2 lane)) lane
  16# -> selWord8X32 (plusWord8X32# (packAWord8X32 lane) (packBWord8X32 lane)) lane
  17# -> selWord16X16 (plusWord16X16# (packAWord16X16 lane) (packBWord16X16 lane)) lane
  18# -> selWord32X8 (plusWord32X8# (packAWord32X8 lane) (packBWord32X8 lane)) lane
  19# -> selWord64X4 (plusWord64X4# (packAWord64X4 lane) (packBWord64X4 lane)) lane
  20# -> selWord8X64 (plusWord8X64# (packAWord8X64 lane) (packBWord8X64 lane)) lane
  21# -> selWord16X32 (plusWord16X32# (packAWord16X32 lane) (packBWord16X32 lane)) lane
  22# -> selWord32X16 (plusWord32X16# (packAWord32X16 lane) (packBWord32X16 lane)) lane
  23# -> selWord64X8 (plusWord64X8# (packAWord64X8 lane) (packBWord64X8 lane)) lane
  24# -> selFloatX4 (plusFloatX4# (packAFloatX4 lane) (packBFloatX4 lane)) lane
  25# -> selDoubleX2 (plusDoubleX2# (packADoubleX2 lane) (packBDoubleX2 lane)) lane
  26# -> selFloatX8 (plusFloatX8# (packAFloatX8 lane) (packBFloatX8 lane)) lane
  27# -> selDoubleX4 (plusDoubleX4# (packADoubleX4 lane) (packBDoubleX4 lane)) lane
  28# -> selFloatX16 (plusFloatX16# (packAFloatX16 lane) (packBFloatX16 lane)) lane
  _ -> selDoubleX8 (plusDoubleX8# (packADoubleX8 lane) (packBDoubleX8 lane)) lane

subV :: Int# -> Int# -> Int#
subV kind lane = case kind of
  0# -> selInt8X16 (minusInt8X16# (packAInt8X16 lane) (packBInt8X16 lane)) lane
  1# -> selInt16X8 (minusInt16X8# (packAInt16X8 lane) (packBInt16X8 lane)) lane
  2# -> selInt32X4 (minusInt32X4# (packAInt32X4 lane) (packBInt32X4 lane)) lane
  3# -> selInt64X2 (minusInt64X2# (packAInt64X2 lane) (packBInt64X2 lane)) lane
  4# -> selInt8X32 (minusInt8X32# (packAInt8X32 lane) (packBInt8X32 lane)) lane
  5# -> selInt16X16 (minusInt16X16# (packAInt16X16 lane) (packBInt16X16 lane)) lane
  6# -> selInt32X8 (minusInt32X8# (packAInt32X8 lane) (packBInt32X8 lane)) lane
  7# -> selInt64X4 (minusInt64X4# (packAInt64X4 lane) (packBInt64X4 lane)) lane
  8# -> selInt8X64 (minusInt8X64# (packAInt8X64 lane) (packBInt8X64 lane)) lane
  9# -> selInt16X32 (minusInt16X32# (packAInt16X32 lane) (packBInt16X32 lane)) lane
  10# -> selInt32X16 (minusInt32X16# (packAInt32X16 lane) (packBInt32X16 lane)) lane
  11# -> selInt64X8 (minusInt64X8# (packAInt64X8 lane) (packBInt64X8 lane)) lane
  12# -> selWord8X16 (minusWord8X16# (packAWord8X16 lane) (packBWord8X16 lane)) lane
  13# -> selWord16X8 (minusWord16X8# (packAWord16X8 lane) (packBWord16X8 lane)) lane
  14# -> selWord32X4 (minusWord32X4# (packAWord32X4 lane) (packBWord32X4 lane)) lane
  15# -> selWord64X2 (minusWord64X2# (packAWord64X2 lane) (packBWord64X2 lane)) lane
  16# -> selWord8X32 (minusWord8X32# (packAWord8X32 lane) (packBWord8X32 lane)) lane
  17# -> selWord16X16 (minusWord16X16# (packAWord16X16 lane) (packBWord16X16 lane)) lane
  18# -> selWord32X8 (minusWord32X8# (packAWord32X8 lane) (packBWord32X8 lane)) lane
  19# -> selWord64X4 (minusWord64X4# (packAWord64X4 lane) (packBWord64X4 lane)) lane
  20# -> selWord8X64 (minusWord8X64# (packAWord8X64 lane) (packBWord8X64 lane)) lane
  21# -> selWord16X32 (minusWord16X32# (packAWord16X32 lane) (packBWord16X32 lane)) lane
  22# -> selWord32X16 (minusWord32X16# (packAWord32X16 lane) (packBWord32X16 lane)) lane
  23# -> selWord64X8 (minusWord64X8# (packAWord64X8 lane) (packBWord64X8 lane)) lane
  24# -> selFloatX4 (minusFloatX4# (packAFloatX4 lane) (packBFloatX4 lane)) lane
  25# -> selDoubleX2 (minusDoubleX2# (packADoubleX2 lane) (packBDoubleX2 lane)) lane
  26# -> selFloatX8 (minusFloatX8# (packAFloatX8 lane) (packBFloatX8 lane)) lane
  27# -> selDoubleX4 (minusDoubleX4# (packADoubleX4 lane) (packBDoubleX4 lane)) lane
  28# -> selFloatX16 (minusFloatX16# (packAFloatX16 lane) (packBFloatX16 lane)) lane
  _ -> selDoubleX8 (minusDoubleX8# (packADoubleX8 lane) (packBDoubleX8 lane)) lane

mulV :: Int# -> Int# -> Int#
mulV kind lane = case kind of
  0# -> selInt8X16 (timesInt8X16# (packAInt8X16 lane) (packBInt8X16 lane)) lane
  1# -> selInt16X8 (timesInt16X8# (packAInt16X8 lane) (packBInt16X8 lane)) lane
  2# -> selInt32X4 (timesInt32X4# (packAInt32X4 lane) (packBInt32X4 lane)) lane
  3# -> selInt64X2 (timesInt64X2# (packAInt64X2 lane) (packBInt64X2 lane)) lane
  4# -> selInt8X32 (timesInt8X32# (packAInt8X32 lane) (packBInt8X32 lane)) lane
  5# -> selInt16X16 (timesInt16X16# (packAInt16X16 lane) (packBInt16X16 lane)) lane
  6# -> selInt32X8 (timesInt32X8# (packAInt32X8 lane) (packBInt32X8 lane)) lane
  7# -> selInt64X4 (timesInt64X4# (packAInt64X4 lane) (packBInt64X4 lane)) lane
  8# -> selInt8X64 (timesInt8X64# (packAInt8X64 lane) (packBInt8X64 lane)) lane
  9# -> selInt16X32 (timesInt16X32# (packAInt16X32 lane) (packBInt16X32 lane)) lane
  10# -> selInt32X16 (timesInt32X16# (packAInt32X16 lane) (packBInt32X16 lane)) lane
  11# -> selInt64X8 (timesInt64X8# (packAInt64X8 lane) (packBInt64X8 lane)) lane
  12# -> selWord8X16 (timesWord8X16# (packAWord8X16 lane) (packBWord8X16 lane)) lane
  13# -> selWord16X8 (timesWord16X8# (packAWord16X8 lane) (packBWord16X8 lane)) lane
  14# -> selWord32X4 (timesWord32X4# (packAWord32X4 lane) (packBWord32X4 lane)) lane
  15# -> selWord64X2 (timesWord64X2# (packAWord64X2 lane) (packBWord64X2 lane)) lane
  16# -> selWord8X32 (timesWord8X32# (packAWord8X32 lane) (packBWord8X32 lane)) lane
  17# -> selWord16X16 (timesWord16X16# (packAWord16X16 lane) (packBWord16X16 lane)) lane
  18# -> selWord32X8 (timesWord32X8# (packAWord32X8 lane) (packBWord32X8 lane)) lane
  19# -> selWord64X4 (timesWord64X4# (packAWord64X4 lane) (packBWord64X4 lane)) lane
  20# -> selWord8X64 (timesWord8X64# (packAWord8X64 lane) (packBWord8X64 lane)) lane
  21# -> selWord16X32 (timesWord16X32# (packAWord16X32 lane) (packBWord16X32 lane)) lane
  22# -> selWord32X16 (timesWord32X16# (packAWord32X16 lane) (packBWord32X16 lane)) lane
  23# -> selWord64X8 (timesWord64X8# (packAWord64X8 lane) (packBWord64X8 lane)) lane
  24# -> selFloatX4 (timesFloatX4# (packAFloatX4 lane) (packBFloatX4 lane)) lane
  25# -> selDoubleX2 (timesDoubleX2# (packADoubleX2 lane) (packBDoubleX2 lane)) lane
  26# -> selFloatX8 (timesFloatX8# (packAFloatX8 lane) (packBFloatX8 lane)) lane
  27# -> selDoubleX4 (timesDoubleX4# (packADoubleX4 lane) (packBDoubleX4 lane)) lane
  28# -> selFloatX16 (timesFloatX16# (packAFloatX16 lane) (packBFloatX16 lane)) lane
  _ -> selDoubleX8 (timesDoubleX8# (packADoubleX8 lane) (packBDoubleX8 lane)) lane

divV :: Int# -> Int# -> Int#
divV kind lane = case kind of
  24# -> selFloatX4 (divideFloatX4# (packAFloatX4 lane) (packBFloatX4 lane)) lane
  25# -> selDoubleX2 (divideDoubleX2# (packADoubleX2 lane) (packBDoubleX2 lane)) lane
  26# -> selFloatX8 (divideFloatX8# (packAFloatX8 lane) (packBFloatX8 lane)) lane
  27# -> selDoubleX4 (divideDoubleX4# (packADoubleX4 lane) (packBDoubleX4 lane)) lane
  28# -> selFloatX16 (divideFloatX16# (packAFloatX16 lane) (packBFloatX16 lane)) lane
  _ -> selDoubleX8 (divideDoubleX8# (packADoubleX8 lane) (packBDoubleX8 lane)) lane

negV :: Int# -> Int# -> Int#
negV kind lane = case kind of
  0# -> selInt8X16 (negateInt8X16# (packAInt8X16 lane)) lane
  1# -> selInt16X8 (negateInt16X8# (packAInt16X8 lane)) lane
  2# -> selInt32X4 (negateInt32X4# (packAInt32X4 lane)) lane
  3# -> selInt64X2 (negateInt64X2# (packAInt64X2 lane)) lane
  4# -> selInt8X32 (negateInt8X32# (packAInt8X32 lane)) lane
  5# -> selInt16X16 (negateInt16X16# (packAInt16X16 lane)) lane
  6# -> selInt32X8 (negateInt32X8# (packAInt32X8 lane)) lane
  7# -> selInt64X4 (negateInt64X4# (packAInt64X4 lane)) lane
  8# -> selInt8X64 (negateInt8X64# (packAInt8X64 lane)) lane
  9# -> selInt16X32 (negateInt16X32# (packAInt16X32 lane)) lane
  10# -> selInt32X16 (negateInt32X16# (packAInt32X16 lane)) lane
  11# -> selInt64X8 (negateInt64X8# (packAInt64X8 lane)) lane
  24# -> selFloatX4 (negateFloatX4# (packAFloatX4 lane)) lane
  25# -> selDoubleX2 (negateDoubleX2# (packADoubleX2 lane)) lane
  26# -> selFloatX8 (negateFloatX8# (packAFloatX8 lane)) lane
  27# -> selDoubleX4 (negateDoubleX4# (packADoubleX4 lane)) lane
  28# -> selFloatX16 (negateFloatX16# (packAFloatX16 lane)) lane
  _ -> selDoubleX8 (negateDoubleX8# (packADoubleX8 lane)) lane

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case validEntry n of
  0# -> 0#
  _ -> case opOf n of
    0# -> addV (kindOf n) (laneOf n)
    1# -> subV (kindOf n) (laneOf n)
    2# -> mulV (kindOf n) (laneOf n)
    3# -> divV (kindOf n) (laneOf n)
    _ -> negV (kindOf n) (laneOf n)
