-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | febuild entry for the SIMD integral quot/rem edge corpus.
--
-- Status: blocked-on-producer-adoption. This module dispatches to the
-- vector edge probes in 'VecIntDivEdgeVector', which the pinned
-- aarch64 native backend rejects; it is authored for review and for
-- capture once the optional vector producer is adopted. It MUST NOT
-- be compiled or executed by GHC in this lane.
--
-- Entry shape (@Int# -> Int#@, following the @SizedQuotRemSlice.entry@
-- pattern): the argument is masked to 31 bits, then split per
-- 'VecIntDivEdgeModel.entrySplit' (@kindIdx = n mod 24@ over 'kinds'
-- order, @set = (n div 24) mod 4@, @salt = n div 96@). The result is
-- the position-sensitive rolling tag of the kind's 2*N @(q, r)@
-- output lanes (dense order, @tagStep#@ per lane), recomputable by
-- the differ via 'entryChecksum' from the edge TSV (oracle side) or
-- via 'tagObserved' from raw JVM-observed lanes (normalized first).
-- Lane order and q/r slots feed the accumulation order, so the entry
-- scalar now discriminates lane permutations and q/r swaps (up to a
-- 2^-64 accidental collision); 'VecIntDivEdgeModel.diffEdge'
-- localizes any tag disagreement to exact lanes and ops.
--
-- Dense-op transport for 'VecIntDivVector' remains coordinator-owned
-- per the @vec-intdiv@ reg-case; this entry covers the edge probes.
module VecIntDivEntry (entry) where

import GHC.Exts
import VecIntDivEdgeVector

-- | febuild entry: masked argument split into @(kind, set, salt)@,
-- dispatched to the per-kind edge checksum wrapper.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n0 =
  let n = andI# n0 0x7FFFFFFF#
      ki = n `remInt#` 24#
      set = (n `quotInt#` 24#) `remInt#` 4#
      salt = n `quotInt#` 96#
  in case ki of
    0# -> edgeEntryInt8X16 set salt
    1# -> edgeEntryInt8X32 set salt
    2# -> edgeEntryInt8X64 set salt
    3# -> edgeEntryInt16X8 set salt
    4# -> edgeEntryInt16X16 set salt
    5# -> edgeEntryInt16X32 set salt
    6# -> edgeEntryInt32X4 set salt
    7# -> edgeEntryInt32X8 set salt
    8# -> edgeEntryInt32X16 set salt
    9# -> edgeEntryInt64X2 set salt
    10# -> edgeEntryInt64X4 set salt
    11# -> edgeEntryInt64X8 set salt
    12# -> edgeEntryWord8X16 set salt
    13# -> edgeEntryWord8X32 set salt
    14# -> edgeEntryWord8X64 set salt
    15# -> edgeEntryWord16X8 set salt
    16# -> edgeEntryWord16X16 set salt
    17# -> edgeEntryWord16X32 set salt
    18# -> edgeEntryWord32X4 set salt
    19# -> edgeEntryWord32X8 set salt
    20# -> edgeEntryWord32X16 set salt
    21# -> edgeEntryWord64X2 set salt
    22# -> edgeEntryWord64X4 set salt
    _ -> edgeEntryWord64X8 set salt
