-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | fetchNand generated-continuation entry dispatch (Goal 0024 NAND2 lane,
-- Lane D proof prep for Lane B U2).
--
-- STATUS: blocked-on-nand-adoption. Parked unexecuted with 'Nand2Slice':
-- no GHC compilation or execution in the authoring lane. Runs only after
-- the coordinator-owned D5 NAND integration (see the Slice header for the
-- exact gate).
--
-- Arms 0-24 map one 'Int#' selector to one worker applied to its pinned
-- NAND operand; each arm returns its 'Int#' fold for the launcher to
-- print. Values must match the scalar model ('Nand2ScalarModel.py',
-- staged) and, post-adoption, the native oracle corpus exactly. The entry
-- itself is NOINLINE and every worker is NOINLINE of its runtime operand,
-- so STG cannot fold arms to literals at either opt level. Selectors
-- outside 0-24 fall through to the @987654321#@ default probe (retained
-- oracle convention shared with the OFFADDRATOMIC and MEM180 corpora).
module Nand2Entry (entry) where

import GHC.Exts
import Nand2Slice

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- Heap-array singles (index 0).
  0# -> nhZero 0#
  1# -> nhOnes (-1#)
  2# -> nhMax (-1#)
  3# -> nhMin (-1#)
  4# -> nhAlt0 (-1085102592571150096#)
  5# -> nhAlt1 1085102592571150095#
  -- Pinned-array singles (index 0).
  6# -> npZero 0#
  7# -> npOnes (-1#)
  8# -> npMax (-1#)
  9# -> npMin (-1#)
  10# -> npAlt0 (-1085102592571150096#)
  11# -> npAlt1 1085102592571150095#
  -- Nonzero-index singles.
  12# -> nxHeap2 (-1085102592571150096#)
  13# -> nxPin3 0#
  -- Live pinned Addr singles (lane 0).
  14# -> naZero 0#
  15# -> naOnes (-1#)
  16# -> naMax (-1#)
  17# -> naMin (-1#)
  18# -> naAlt0 (-1085102592571150096#)
  19# -> naAlt1 1085102592571150095#
  -- Sequential double-NAND workers (second operand).
  20# -> nsHeap (-1085102592571150096#)
  21# -> nsPin (-1085102592571150096#)
  22# -> nsAddr (-1085102592571150096#)
  -- Adjacent-cell sentinel workers.
  23# -> ngHeap 1085102592571150095#
  24# -> ngAddr 1085102592571150095#
  _# -> 987654321#
