-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Default-off per-phase allocation-delta instrumentation for the private
-- metadata-prune helper's timed path. Pure boundary arithmetic plus exact
-- diagnostic row shapes; this module performs no RTS sampling itself.
-- Sampling stays behind 'sampleCumulative' in 'MetadataPruneMemDiag': the
-- integrator takes one 'Maybe CumulativeGcCounters' sample per boundary
-- (reusing the sample already taken for the cumulative line, so no extra
-- RTS call) and threads it through 'stepPhaseAlloc' as a pure value.
-- 'delta_allocated_bytes' is the increase in cumulative RTS allocated bytes
-- between two consecutive boundaries: it measures allocation that happened
-- in between, never ownership, residency, peaks, or which phase owns the
-- bytes. 'cumulative_allocated_bytes' is total allocation since process
-- start; 'last_gc_live_bytes'/'last_gc_gen' repeat the most-recent-GC
-- snapshot already carried by the cumulative line. Nothing here explains
-- any observed prune failure; those causes remain unproven.
module MetadataPruneMemDiagPhaseAlloc
  ( PhaseAllocRow (..)
  , PhaseAllocTracker (..)
  , newPhaseAllocTracker
  , seedPhaseAllocTracker
  , phaseAllocDelta
  , phaseAllocRow
  , firstPhaseAllocRow
  , renderPhaseAllocRow
  , renderPhaseAllocUnavailable
  , stepPhaseAlloc
  ) where

import MetadataPruneMemDiag (CumulativeGcCounters (..))

-- | One per-boundary allocation observation. 'parPhase' repeats the exact
-- existing timer name verbatim (for example @outer_parse@ or
-- @inner_doc_link3_decode_size@); this module never renames phases.
-- 'parLinkIndex' is the link ordinal at link boundaries and @-1@ at
-- boundaries with no link context (outer parse, entry stages, reachability,
-- render). 'parDeltaAllocatedBytes' is allocation between the previous and
-- this boundary, never residency or ownership.
data PhaseAllocRow = PhaseAllocRow
  { parPhase :: !String
  , parLinkIndex :: !Integer
  , parDeltaAllocatedBytes :: !Integer
  , parCumulativeAllocatedBytes :: !Integer
  , parLastGcLiveBytes :: !Integer
  , parLastGcGen :: !Integer
  } deriving (Eq, Show)

-- | Guard-once run state. The integrator builds one tracker per run from
-- the once-per-run @GHC_JVM_METADATA_PRUNE_MEMDIAG@ gate ('newPhaseAllocTracker')
-- and seeds the baseline from its single pre-parse sample
-- ('seedPhaseAllocTracker') before the forced outer parse; per-boundary
-- sites then only pattern-match ('stepPhaseAlloc'), so the default-off
-- path costs one constructor match and never samples the RTS.
-- The carried sample is the previous boundary's counters, used solely for
-- the next delta; a missing sample ('Nothing', RTS stats disabled) is
-- reported unavailable-explicit and never clobbers the previous counters.
data PhaseAllocTracker
  = PhaseAllocOff
  | PhaseAllocOn (Maybe CumulativeGcCounters)
  deriving (Eq, Show)

-- | Build the run-once gate from the existing env-gate verdict.
newPhaseAllocTracker :: Bool -> PhaseAllocTracker
newPhaseAllocTracker True = PhaseAllocOn Nothing
newPhaseAllocTracker False = PhaseAllocOff

-- | Seed the run-once baseline from the integrator's single pre-parse
-- sample, captured before the forced outer parse. Disabled trackers stay
-- silent however seeded. Seeding an enabled tracker carries the sample as
-- the previous boundary's counters, so the first stepped boundary reports
-- the allocation in the interval since the baseline. A missing baseline
-- sample ('Nothing', RTS stats disabled) leaves an unseeded tracker
-- unseeded, so the first step still reports an honest zero delta instead
-- of a fabricated one.
seedPhaseAllocTracker :: PhaseAllocTracker -> Maybe CumulativeGcCounters -> PhaseAllocTracker
seedPhaseAllocTracker PhaseAllocOff _ = PhaseAllocOff
seedPhaseAllocTracker (PhaseAllocOn _) sample = PhaseAllocOn sample

-- | Pure delta of two cumulative samples, saturated at zero: cumulative
-- allocated bytes is monotonic, so a non-positive difference can only come
-- from a wrapped or reordered sample and must never surface as negative
-- allocation.
phaseAllocDelta :: CumulativeGcCounters -> CumulativeGcCounters -> Integer
phaseAllocDelta prior current =
  max 0 (cumulativeAllocatedBytes current - cumulativeAllocatedBytes prior)

-- | Pure row from two consecutive samples: delta between them, cumulative
-- and last-GC snapshot from the current one.
phaseAllocRow :: String -> Integer -> CumulativeGcCounters -> CumulativeGcCounters -> PhaseAllocRow
phaseAllocRow timerName linkIndex prior current =
  PhaseAllocRow
    { parPhase = timerName
    , parLinkIndex = linkIndex
    , parDeltaAllocatedBytes = phaseAllocDelta prior current
    , parCumulativeAllocatedBytes = cumulativeAllocatedBytes current
    , parLastGcLiveBytes = cumulativeLastGcLiveBytes current
    , parLastGcGen = cumulativeLastGcGen current
    }

-- | Pure row for the first boundary of a run: no previous boundary exists,
-- so the delta is honestly zero and cumulative/snapshot come from the
-- single sample.
firstPhaseAllocRow :: String -> Integer -> CumulativeGcCounters -> PhaseAllocRow
firstPhaseAllocRow timerName linkIndex current =
  PhaseAllocRow
    { parPhase = timerName
    , parLinkIndex = linkIndex
    , parDeltaAllocatedBytes = 0
    , parCumulativeAllocatedBytes = cumulativeAllocatedBytes current
    , parLastGcLiveBytes = cumulativeLastGcLiveBytes current
    , parLastGcGen = cumulativeLastGcGen current
    }

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both renderers used to chain six @(++)@ segments: one intermediate
-- allocation per field plus a copy of the growing prefix each time
-- (quadratic in the field count, paid on every stepped boundary).
-- The B3 shape below is a single 'ShowS' difference-list composition:
-- each field is applied once, left to right, and the final string is
-- materialized by one application to @""@. Byte-identical output.
--
-- | Available-row shape. The @phasealloc@ marker plus @delta_@ versus
-- @cumulative_@ prefixes keep the delta from ever reading as a cumulative
-- or residency count.
-- See Note [B3 Prune Diag Perf].
renderPhaseAllocRow :: PhaseAllocRow -> String
renderPhaseAllocRow row =
  renderRowS row ""
  where
    renderRowS r =
      showString "metadata-prune-memdiag: phasealloc phase="
      . showString (parPhase r)
      . showString " link_index="
      . shows (parLinkIndex r)
      . showString " delta_allocated_bytes="
      . shows (parDeltaAllocatedBytes r)
      . showString " cumulative_allocated_bytes="
      . shows (parCumulativeAllocatedBytes r)
      . showString " last_gc_live_bytes="
      . shows (parLastGcLiveBytes r)
      . showString " last_gc_gen="
      . shows (parLastGcGen r)

-- | Unavailable-explicit shape for boundaries observed without @+RTS -T@:
-- carries phase and link index only, never zero-filled counters.
-- See Note [B3 Prune Diag Perf].
renderPhaseAllocUnavailable :: String -> Integer -> String
renderPhaseAllocUnavailable timerName linkIndex =
  showString "metadata-prune-memdiag: phasealloc unavailable phase="
  . showString timerName
  . showString " link_index="
  . shows linkIndex
  $ ""

-- | Pure per-boundary step: advance the tracker with the already-taken
-- sample for this boundary and render the row. Disabled trackers stay
-- silent however sampled; missing samples render unavailable-explicit
-- without disturbing the previous counters, so the next available delta
-- still spans the gap.
stepPhaseAlloc
  :: PhaseAllocTracker -> String -> Integer -> Maybe CumulativeGcCounters
  -> (PhaseAllocTracker, Maybe String)
stepPhaseAlloc PhaseAllocOff _ _ _ = (PhaseAllocOff, Nothing)
stepPhaseAlloc (PhaseAllocOn prior) timerName linkIndex current =
  case current of
    Nothing -> (PhaseAllocOn prior, Just (renderPhaseAllocUnavailable timerName linkIndex))
    Just sample -> case prior of
      Nothing ->
        ( PhaseAllocOn (Just sample)
        , Just (renderPhaseAllocRow (firstPhaseAllocRow timerName linkIndex sample))
        )
      Just previous ->
        ( PhaseAllocOn (Just sample)
        , Just (renderPhaseAllocRow (phaseAllocRow timerName linkIndex previous sample))
        )
