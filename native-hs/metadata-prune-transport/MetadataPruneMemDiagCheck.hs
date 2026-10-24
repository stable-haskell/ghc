-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks pinning the honest memory-diagnostic accounting
-- identities over small constructed inputs. No fixture, JVM, or
-- full-corpus execution. Nothing here identifies the cause of any
-- observed prune failure; those causes remain unproven.
module Main (main) where

import Control.Exception (catch)
import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import MetadataPruneMemDiag
  ( BoundaryObservation (BoundaryObservation)
  , CumulativeGcCounters (CumulativeGcCounters)
  , accountLinkDoc
  , decodedTotalCap
  , docDecodedBytes
  , docFullBytes
  , docOwnedBytes
  , docSkeletonBytes
  , docTransientBytes
  , ignoreMemDiagFailure
  , memDiagEnvVar
  , parseMemDiagFlag
  , renderBoundaryLine
  , renderCumulativeGcLine
  , renderMemDiagLine
  , sumDocAccounts
  , writeMemDiagLine
  )
import MetadataPruneMemDiagPhaseAlloc
  ( PhaseAllocRow (parCumulativeAllocatedBytes, parDeltaAllocatedBytes, parLastGcGen, parLastGcLiveBytes, parLinkIndex, parPhase)
  , PhaseAllocTracker (PhaseAllocOff)
  , firstPhaseAllocRow
  , newPhaseAllocTracker
  , phaseAllocDelta
  , phaseAllocRow
  , renderPhaseAllocRow
  , renderPhaseAllocUnavailable
  , seedPhaseAllocTracker
  , stepPhaseAlloc
  )
import System.IO (IOMode (WriteMode), hClose, hFlush, hPutStrLn, openFile)

main :: IO ()
main = do
  ownedCopyIdentity
  skeletonBound
  transientIdentity
  retainedTotals
  equalSizeDifferentSkeletonDiscriminated
  flagParsing
  lineFormat
  boundaryFormat
  cumulativeFormat
  phaseAllocDeltaArithmetic
  phaseAllocRowLabels
  phaseAllocUnavailableExplicit
  phaseAllocTrackerDiscipline
  phaseAllocSeedDiscipline
  phaseAllocPhaseIdentityDiscriminates
  healthyStderrWriteSurvives
  closedHandleWriteCannotThrow
  putStrLn "MetadataPruneMemDiagCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

-- | 'Text.copy' severs sharing but preserves length.
ownedCopyIdentity :: IO ()
ownedCopyIdentity = do
  let account = accountLinkDoc 1030840 1030840 120000 1030840
  assert "owned copy equals decoded length" (docOwnedBytes account == docDecodedBytes account)

-- | Slimming only drops fields, never grows the skeleton.
skeletonBound :: IO ()
skeletonBound = do
  let account = accountLinkDoc 1000 900 120 900
  assert "skeleton within full value" (docSkeletonBytes account <= docFullBytes account)
  assert "empty opaque link slims to envelope only"
    (docSkeletonBytes (accountLinkDoc 500 480 40 480) < docFullBytes (accountLinkDoc 500 480 40 480))

-- | One decode transient is at least the fresh text plus the owned copy.
transientIdentity :: IO ()
transientIdentity = do
  let account = accountLinkDoc 1000 900 120 900
  assert "transient is decoded plus owned" (docTransientBytes account == 1800)

-- | Retained copies and skeletons sum per-link accounts exactly.
retainedTotals :: IO ()
retainedTotals = do
  let accounts =
        [ accountLinkDoc 1000 900 120 900
        , accountLinkDoc 2000 1900 300 1900
        , accountLinkDoc 500 480 40 480
        ]
      (copies, skeletons) = sumDocAccounts accounts
  assert "copies sum decoded lengths" (copies == 900 + 1900 + 480)
  assert "skeletons sum skeleton lengths" (skeletons == 120 + 300 + 40)
  assert "retained total within decoded cap" (copies + skeletons <= decodedTotalCap)

-- | Two links with identical serialized and decoded sizes but different
-- recorded skeleton sizes roll up differently. This exercises
-- logical-size discrimination in the accounts only: no 'CompactValue'
-- nodes are constructed or counted here, so it measures no AST or node
-- overhead and identifies no failure cause.
equalSizeDifferentSkeletonDiscriminated :: IO ()
equalSizeDifferentSkeletonDiscriminated = do
  let fewLargeNodes = accountLinkDoc 1000 1000 900 1000
      manySmallNodes = accountLinkDoc 1000 1000 200 1000
  assert "same serialized size" (docFullBytes fewLargeNodes == docFullBytes manySmallNodes)
  assert "same decoded size" (docDecodedBytes fewLargeNodes == docDecodedBytes manySmallNodes)
  assert "recorded skeleton sizes differ"
    (docSkeletonBytes fewLargeNodes /= docSkeletonBytes manySmallNodes)
  let (copiesFew, skelFew) = sumDocAccounts [fewLargeNodes, fewLargeNodes]
      (copiesMany, skelMany) = sumDocAccounts [manySmallNodes, manySmallNodes]
  assert "owned copies match at equal serialized size" (copiesFew == copiesMany)
  assert "retained recorded skeletons differ at equal serialized size" (skelFew /= skelMany)

flagParsing :: IO ()
flagParsing = do
  assert "flag 1 enables" (parseMemDiagFlag (Just "1"))
  assert "flag absent disables" (not (parseMemDiagFlag Nothing))
  assert "flag 0 disables" (not (parseMemDiagFlag (Just "0")))
  assert "env var name is exact" (memDiagEnvVar == "GHC_JVM_METADATA_PRUNE_MEMDIAG")

lineFormat :: IO ()
lineFormat = do
  let line = renderMemDiagLine "outer_retained" 67108864 201326592
  assert "line carries memdiag prefix" ("metadata-prune-memdiag:" `isPrefixOf` line)
  assert "line carries phase" ("phase=outer_retained" `isPrefixOf` drop (length ("metadata-prune-memdiag: ")) line)

boundaryFormat :: IO ()
boundaryFormat =
  assert "boundary line is exact"
    (renderBoundaryLine (BoundaryObservation "pre_decode" 100 0 0 0)
      == "metadata-prune-memdiag: phase=pre_decode input_bytes=100 decoded_bytes=0 owned_bytes=0 skeleton_bytes=0")

cumulativeFormat :: IO ()
cumulativeFormat = do
  let line = renderCumulativeGcLine (CumulativeGcCounters 123 4 56 1)
  assert "cumulative line is exact"
    (line == "metadata-prune-memdiag: cumulative allocated_bytes=123 gc_count=4 last_gc_live_bytes=56 last_gc_gen=1")
  assert "cumulative line is labeled cumulative" ("cumulative" `isInfixOf` line)

-- | Pure delta arithmetic over constructed samples only: no RTS sampling is
-- invoked here. Deltas are differences of cumulative allocated bytes,
-- saturated at zero; cumulative and last-GC fields always come from the
-- current sample.
phaseAllocDeltaArithmetic :: IO ()
phaseAllocDeltaArithmetic = do
  let prior = CumulativeGcCounters 1000 2 50 0
      current = CumulativeGcCounters 3500 3 60 0
  assert "delta is current minus prior" (phaseAllocDelta prior current == 2500)
  assert "equal samples give zero delta" (phaseAllocDelta prior prior == 0)
  assert "reordered samples saturate at zero, never negative"
    (phaseAllocDelta current prior == 0)
  let row = phaseAllocRow "inner_doc_link0_decode_size" 0 prior current
  assert "row delta matches pure delta"
    (parDeltaAllocatedBytes row == 2500)
  assert "row cumulative comes from the current sample"
    (parCumulativeAllocatedBytes row == 3500)
  assert "row last-GC snapshot comes from the current sample"
    (parLastGcLiveBytes row == 60 && parLastGcGen row == 0)
  let first = firstPhaseAllocRow "outer_parse" (-1) current
  assert "first boundary delta is honestly zero"
    (parDeltaAllocatedBytes first == 0)
  assert "first boundary keeps the sampled cumulative"
    (parCumulativeAllocatedBytes first == 3500)

-- | Per-boundary row shape and label discipline: the exact existing timer
-- name passes through verbatim, delta versus cumulative counters stay
-- prefixed apart, and the line never claims residency, ownership, peaks,
-- or causes.
phaseAllocRowLabels :: IO ()
phaseAllocRowLabels = do
  let row = phaseAllocRow "inner_doc_link3_decode_size" 3
        (CumulativeGcCounters 1000 2 50 0) (CumulativeGcCounters 3500 3 60 1)
      line = renderPhaseAllocRow row
  assert "phasealloc row is exact"
    (line == "metadata-prune-memdiag: phasealloc phase=inner_doc_link3_decode_size link_index=3 delta_allocated_bytes=2500 cumulative_allocated_bytes=3500 last_gc_live_bytes=60 last_gc_gen=1")
  assert "timer name passes through verbatim"
    ("phase=inner_doc_link3_decode_size" `isInfixOf` line)
  assert "delta counter is labeled delta"
    ("delta_allocated_bytes=2500" `isInfixOf` line)
  assert "cumulative counter is labeled cumulative"
    ("cumulative_allocated_bytes=3500" `isInfixOf` line)
  assert "last-GC counter is labeled last-GC, never residency"
    ("last_gc_live_bytes=60" `isInfixOf` line)
  assert "phasealloc row claims no residency" (not ("residen" `isInfixOf` line))
  assert "phasealloc row claims no ownership" (not ("owned" `isInfixOf` line))
  assert "phasealloc row claims no peak" (not ("peak" `isInfixOf` line))
  assert "phasealloc row draws no causal verdict"
    (not ("cause" `isInfixOf` line) && not ("verdict" `isInfixOf` line))
  let nonLink = renderPhaseAllocRow (firstPhaseAllocRow "outer_parse" (-1)
        (CumulativeGcCounters 700 1 40 0))
  assert "non-link boundary keeps the -1 sentinel verbatim"
    ("phase=outer_parse link_index=-1" `isInfixOf` nonLink)

-- | Unavailable-explicit discipline: without RTS stats the row carries
-- phase and link index only, never zero-filled counters.
phaseAllocUnavailableExplicit :: IO ()
phaseAllocUnavailableExplicit = do
  let line = renderPhaseAllocUnavailable "inner_doc_link3_decode_size" 3
  assert "unavailable row is exact"
    (line == "metadata-prune-memdiag: phasealloc unavailable phase=inner_doc_link3_decode_size link_index=3")
  assert "unavailable row says unavailable" ("unavailable" `isInfixOf` line)
  assert "unavailable row never zero-fills counters"
    (not ("allocated_bytes=0" `isInfixOf` line))

-- | Guard-once tracker discipline, stepped with pure constructed samples:
-- a disabled tracker stays silent however sampled, the first enabled step
-- reports a zero delta, later steps report inter-boundary deltas, and a
-- gap sample leaves the previous counters intact so the next delta spans it.
phaseAllocTrackerDiscipline :: IO ()
phaseAllocTrackerDiscipline = do
  let sample0 = CumulativeGcCounters 1000 2 50 0
      sample1 = CumulativeGcCounters 3500 3 60 1
  let (offKept, offLine) =
        stepPhaseAlloc (newPhaseAllocTracker False) "outer_parse" (-1) (Just sample1)
  assert "disabled tracker stays silent on a sample"
    (offKept == PhaseAllocOff && offLine == Nothing)
  let (offKept2, offGap) =
        stepPhaseAlloc (newPhaseAllocTracker False) "outer_parse" (-1) Nothing
  assert "disabled tracker stays silent without a sample"
    (offKept2 == PhaseAllocOff && offGap == Nothing)
  let (active1, firstLine) =
        stepPhaseAlloc (newPhaseAllocTracker True) "outer_parse" (-1) (Just sample0)
  assert "first enabled step reports a zero delta"
    (firstLine == Just "metadata-prune-memdiag: phasealloc phase=outer_parse link_index=-1 delta_allocated_bytes=0 cumulative_allocated_bytes=1000 last_gc_live_bytes=50 last_gc_gen=0")
  let (active2, gapLine) =
        stepPhaseAlloc active1 "inner_doc_link0_decode_size" 0 Nothing
  assert "gap sample renders unavailable-explicit"
    (gapLine == Just "metadata-prune-memdiag: phasealloc unavailable phase=inner_doc_link0_decode_size link_index=0")
  let (_, deltaLine) =
        stepPhaseAlloc active2 "inner_doc_link0_unpack_parse" 0 (Just sample1)
  assert "delta after a gap still spans from the previous sample"
    (deltaLine == Just "metadata-prune-memdiag: phasealloc phase=inner_doc_link0_unpack_parse link_index=0 delta_allocated_bytes=2500 cumulative_allocated_bytes=3500 last_gc_live_bytes=60 last_gc_gen=1")

-- | Baseline-seed discipline, stepped with pure constructed samples: a
-- disabled tracker stays silent however seeded, seeding an enabled
-- tracker with the pre-parse sample makes the first stepped boundary
-- report the interval since that baseline, and a missing baseline keeps
-- the tracker unseeded so the first step still reports an honest zero
-- delta. No RTS sampling is invoked here.
phaseAllocSeedDiscipline :: IO ()
phaseAllocSeedDiscipline = do
  let baseline = CumulativeGcCounters 1000 2 50 0
      current = CumulativeGcCounters 3500 3 60 1
  assert "seeding a disabled tracker stays silent"
    (seedPhaseAllocTracker (newPhaseAllocTracker False) (Just baseline) == PhaseAllocOff)
  let seeded = seedPhaseAllocTracker (newPhaseAllocTracker True) (Just baseline)
      (_, seededLine) =
        stepPhaseAlloc seeded "outer_parse" (-1) (Just current)
  assert "seeded first step reports the interval since the baseline"
    (seededLine == Just "metadata-prune-memdiag: phasealloc phase=outer_parse link_index=-1 delta_allocated_bytes=2500 cumulative_allocated_bytes=3500 last_gc_live_bytes=60 last_gc_gen=1")
  let unseeded = seedPhaseAllocTracker (newPhaseAllocTracker True) Nothing
      (_, unseededLine) =
        stepPhaseAlloc unseeded "outer_parse" (-1) (Just current)
  assert "missing baseline keeps the honest zero first delta"
    (unseededLine == Just "metadata-prune-memdiag: phasealloc phase=outer_parse link_index=-1 delta_allocated_bytes=0 cumulative_allocated_bytes=3500 last_gc_live_bytes=60 last_gc_gen=1")

-- | Phase/link identity discrimination at identical allocation: two
-- boundaries observing the same cumulative sample (honest zero deltas) at
-- different timer names and link indices still render distinct rows and
-- lines. This exercises phase identity only: it measures no allocation
-- difference and identifies no failure cause.
phaseAllocPhaseIdentityDiscriminates :: IO ()
phaseAllocPhaseIdentityDiscriminates = do
  let sample = CumulativeGcCounters 3500 3 60 1
      rowA = phaseAllocRow "inner_doc_link0_decode_size" 0 sample sample
      rowB = phaseAllocRow "inner_doc_link1_decode_size" 1 sample sample
  assert "identical samples give honest zero deltas"
    (parDeltaAllocatedBytes rowA == 0 && parDeltaAllocatedBytes rowB == 0)
  assert "equal-allocation rows still separate by phase"
    (parPhase rowA /= parPhase rowB)
  assert "equal-allocation rows still separate by link index"
    (parLinkIndex rowA /= parLinkIndex rowB)
  assert "equal-allocation lines render distinctly"
    (renderPhaseAllocRow rowA /= renderPhaseAllocRow rowB)

-- | Healthy-stderr path: the writer emits and returns on a live stream.
healthyStderrWriteSurvives :: IO ()
healthyStderrWriteSurvives = do
  writeMemDiagLine "metadata-prune-memdiag: phase=selftest input_bytes=0 output_bytes=0"
  assert "diagnostic write returns" True

-- | Genuine 'IOException' path: a write to a closed handle throws a real
-- 'IOException', and the production 'ignoreMemDiagFailure' handler
-- swallows it, so the exception path is actually covered: a closed
-- diagnostic stream can never fail the check run.
closedHandleWriteCannotThrow :: IO ()
closedHandleWriteCannotThrow = do
  closed <- openFile "/dev/null" WriteMode
  hClose closed
  (hPutStrLn closed "metadata-prune-memdiag: phase=selftest" >> hFlush closed)
    `catch` ignoreMemDiagFailure
  assert "closed-handle write is swallowed" True
