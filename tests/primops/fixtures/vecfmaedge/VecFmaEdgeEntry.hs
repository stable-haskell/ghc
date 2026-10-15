-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Selected-case entry for the SIMD FMA edge-case corpus.
--
-- Status: STAGED blocked-on-producer. The vector lowering route this
-- entry exercises is under test in a parallel window; this module is
-- authored for review and for capture once that producer lands. It is
-- NOT compiled or executed in the authoring lane. Do NOT claim it
-- runnable.
--
-- Entry shape (@Int# -> Int#@, following the @VecIntDivSelect@
-- pattern): the argument is masked to 31 bits, then the worker index
-- @w = n div 8@ (@quotInt#@, operands non-negative) selects one of
-- the 24 committed slice workers. The in-worker probe rides the flat
-- index unchanged: @sub = n mod 8@ with @c = sub div 2@ the edge
-- class and @obs = sub mod 2@ the observation selector.
--
-- Edge classes (frozen by @VecFmaEdgeSlice@): @c 0@ NaN mix,
-- @c 1@ signed-zero mix, @c 2@ subnormal mix, @c 3@ infinity mix.
-- Observations: @obs 0@ index-weighted wrapping bit-sum with NaN
-- lanes mapped to the canonical NaN (exact comparison), @obs 1@ NaN
-- lane count (classification-only).
--
-- The 24-arm case below documents the committed @VecFmaEdgeSlice@
-- worker map (worker names, concrete primops, lane shapes, and case
-- ranges quoted verbatim from the committed Slice dispatch); every
-- arm forwards the flat index to @VecFmaEdgeSlice.entry@, which
-- performs the actual dispatch. The @eF*@ workers are
-- module-private, so this entry binds each worker by its frozen
-- case window, never by reimplementation or by fictitious import.
-- No primop application is reimplemented here; the flat case index
-- passes through to @entry@ unchanged.
--
-- Result contract: the slice @Int#@ observation is returned unchanged
-- (identity transport). Unlike the intdiv lane entry no width read or
-- widening applies: the observation fold already produces @Int#@, so
-- the observation is exact and width-correct by construction.
--
-- Contract limits: @n@ in @0..191@ is in contract (@w@ in @0..23@);
-- @n == 192@ is the committed default-arm probe (delegated to @entry
-- 192#@, whose committed Slice default is @-1#@); @n > 192@ is out of
-- contract and deterministically mirrors the Slice default (@-1#@).
--
-- Consumer: @VecFmaEdgeHaskellCheck@ sweeps selectors @0..192@ over
-- the compiled entry and exact-matches each observed scalar against
-- the native oracle bytes on capture.
module VecFmaEdgeEntry (selectedEntry) where

import GHC.Exts
import VecFmaEdgeSlice (entry)

-- | Masked selector split into @(worker, sub-probe)@, dispatched over
-- the 24 committed slice workers (8 frozen cases per worker).
{-# NOINLINE selectedEntry #-}
selectedEntry :: Int# -> Int#
selectedEntry n0 =
  let n = andI# n0 0x7FFFFFFF#
      w = quotInt# n 8#
  in case w of
    0# -> entry n -- eFmaddFloatX4 / fmaddFloatX4# / FloatX4 / cases 0-7
    1# -> entry n -- eFmsubFloatX4 / fmsubFloatX4# / FloatX4 / cases 8-15
    2# -> entry n -- eFnmaddFloatX4 / fnmaddFloatX4# / FloatX4 / cases 16-23
    3# -> entry n -- eFnmsubFloatX4 / fnmsubFloatX4# / FloatX4 / cases 24-31
    4# -> entry n -- eFmaddFloatX8 / fmaddFloatX8# / FloatX8 / cases 32-39
    5# -> entry n -- eFmsubFloatX8 / fmsubFloatX8# / FloatX8 / cases 40-47
    6# -> entry n -- eFnmaddFloatX8 / fnmaddFloatX8# / FloatX8 / cases 48-55
    7# -> entry n -- eFnmsubFloatX8 / fnmsubFloatX8# / FloatX8 / cases 56-63
    8# -> entry n -- eFmaddFloatX16 / fmaddFloatX16# / FloatX16 / cases 64-71
    9# -> entry n -- eFmsubFloatX16 / fmsubFloatX16# / FloatX16 / cases 72-79
    10# -> entry n -- eFnmaddFloatX16 / fnmaddFloatX16# / FloatX16 / cases 80-87
    11# -> entry n -- eFnmsubFloatX16 / fnmsubFloatX16# / FloatX16 / cases 88-95
    12# -> entry n -- eFmaddDoubleX2 / fmaddDoubleX2# / DoubleX2 / cases 96-103
    13# -> entry n -- eFmsubDoubleX2 / fmsubDoubleX2# / DoubleX2 / cases 104-111
    14# -> entry n -- eFnmaddDoubleX2 / fnmaddDoubleX2# / DoubleX2 / cases 112-119
    15# -> entry n -- eFnmsubDoubleX2 / fnmsubDoubleX2# / DoubleX2 / cases 120-127
    16# -> entry n -- eFmaddDoubleX4 / fmaddDoubleX4# / DoubleX4 / cases 128-135
    17# -> entry n -- eFmsubDoubleX4 / fmsubDoubleX4# / DoubleX4 / cases 136-143
    18# -> entry n -- eFnmaddDoubleX4 / fnmaddDoubleX4# / DoubleX4 / cases 144-151
    19# -> entry n -- eFnmsubDoubleX4 / fnmsubDoubleX4# / DoubleX4 / cases 152-159
    20# -> entry n -- eFmaddDoubleX8 / fmaddDoubleX8# / DoubleX8 / cases 160-167
    21# -> entry n -- eFmsubDoubleX8 / fmsubDoubleX8# / DoubleX8 / cases 168-175
    22# -> entry n -- eFnmaddDoubleX8 / fnmaddDoubleX8# / DoubleX8 / cases 176-183
    23# -> entry n -- eFnmsubDoubleX8 / fnmsubDoubleX8# / DoubleX8 / cases 184-191
    _ -> case ==# n 192# of
      1# -> entry 192# -- committed default-arm probe (Slice default: -1#)
      _ -> -1# -- out of contract: deterministic Slice-default mirror
