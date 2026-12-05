{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Default-off memory-diagnostic accounting for the metadata prune
-- transport. Logical size counters plus one best-effort stderr writer.
-- Counters are observed BEFORE decoding and at per-link boundaries; they
-- describe byte sizes only, never live residency. The optional
-- 'CumulativeGcCounters' rendering reports cumulative RTS counters plus
-- the most-recent-GC snapshot only.
-- The integrator wires these behind
-- @GHC_JVM_METADATA_PRUNE_MEMDIAG=1@ in the helper CLI; this module never
-- activates itself. These counters do not explain any observed prune
-- failure; those causes remain unproven.
module MetadataPruneMemDiag
  ( memDiagEnvVar
  , parseMemDiagFlag
  , decodedTotalCap
  , DocAccount (..)
  , accountLinkDoc
  , docTransientBytes
  , sumDocAccounts
  , renderMemDiagLine
  , BoundaryObservation (..)
  , renderBoundaryLine
  , CumulativeGcCounters (..)
  , renderCumulativeGcLine
  , sampleCumulative
  , writeMemDiagLine
  , ignoreMemDiagFailure
  ) where

import Control.Exception (IOException, catch)
import qualified GHC.Stats as GHC
import System.IO (hFlush, hPutStrLn, stderr)

-- | Opt-in environment variable. Only the exact value @"1" enables the
-- integrator-wired diagnostic lines; every other value keeps the CLI
-- byte-identical to the default path.
memDiagEnvVar :: String
memDiagEnvVar = "GHC_JVM_METADATA_PRUNE_MEMDIAG"

-- | Flag parser mirroring 'parseTimingFlag': opt-in and default-off.
parseMemDiagFlag :: Maybe String -> Bool
parseMemDiagFlag (Just "1") = True
parseMemDiagFlag _ = False

-- | Mirror of 'decodedDocumentTotalCap': the validated entry-plus-links
-- decoded total never exceeds 64 MiB. This is a validated-envelope size
-- bound only: it caps the sum of decoded document sizes admitted by
-- validation. It is never a joint heap bound on retained owned copies
-- plus skeletons, which may share, slice, or duplicate that data across
-- the Haskell heap and the RTS.
decodedTotalCap :: Integer
decodedTotalCap = 64 * 1024 * 1024

-- | Per-link owned-byte account. 'docOwnedBytes' always equals
-- 'docDecodedBytes': 'Text.copy' preserves length, it only severs the
-- slice-sharing link to the outer buffer. 'docSkeletonBytes' carries the
-- logical projected-index bytes and never exceeds 'docFullBytes': the
-- projection only narrows fields.
data DocAccount = DocAccount
  { docLexemeBytes :: !Integer
  , docDecodedBytes :: !Integer
  , docOwnedBytes :: !Integer
  , docSkeletonBytes :: !Integer
  , docFullBytes :: !Integer
  } deriving (Eq, Show)

-- | Build one link account. The owned-copy identity (@owned == decoded@)
-- is enforced here so call sites cannot misreport it.
accountLinkDoc :: Integer -> Integer -> Integer -> Integer -> DocAccount
accountLinkDoc lexemeBytes decodedBytes skeletonBytes fullBytes =
  DocAccount lexemeBytes decodedBytes decodedBytes skeletonBytes fullBytes

-- | Per-link logical byte sum for the @decode_size@ stage: decoded size
-- plus the owned copy (@owned == decoded@ by 'accountLinkDoc', so this is
-- always twice the decoded size). This is a logical per-link account,
-- never a residency or peak measurement: parsing, validation, skeletons,
-- and rendering allocate beyond it, and only the RTS decides what is live.
docTransientBytes :: DocAccount -> Integer
docTransientBytes account = docDecodedBytes account + docOwnedBytes account

-- | Retained totals across the first pass: owned copies plus the compact
-- per-link projections that feed the reachability index.
--
-- B3: one strict left pass instead of two lazy 'sum (map ...)'
-- traversals; both totals are forced per account.
sumDocAccounts :: [DocAccount] -> (Integer, Integer)
sumDocAccounts = go 0 0
  where
    go !owned !skel [] = (owned, skel)
    go !owned !skel (account : rest) =
      go (owned + docOwnedBytes account) (skel + docSkeletonBytes account) rest

-- | Diagnostic line format for the integrator-wired stderr emission.
renderMemDiagLine :: String -> Integer -> Integer -> String
renderMemDiagLine phase inputBytes outputBytes =
  "metadata-prune-memdiag: phase=" ++ phase
    ++ " input_bytes=" ++ show inputBytes
    ++ " output_bytes=" ++ show outputBytes

-- | One logical size observation at a decode or link boundary. All four
-- counters are plain byte sizes taken BEFORE the corresponding decode or
-- at the per-link boundary; none of them measures residency.
data BoundaryObservation = BoundaryObservation
  { boundaryPhase :: !String
  , boundaryInputBytes :: !Integer
  , boundaryDecodedBytes :: !Integer
  , boundaryOwnedBytes :: !Integer
  , boundarySkeletonBytes :: !Integer
  } deriving (Eq, Show)

-- | Boundary line format for the integrator-wired stderr emission.
renderBoundaryLine :: BoundaryObservation -> String
renderBoundaryLine observation =
  "metadata-prune-memdiag: phase=" ++ boundaryPhase observation
    ++ " input_bytes=" ++ show (boundaryInputBytes observation)
    ++ " decoded_bytes=" ++ show (boundaryDecodedBytes observation)
    ++ " owned_bytes=" ++ show (boundaryOwnedBytes observation)
    ++ " skeleton_bytes=" ++ show (boundarySkeletonBytes observation)

-- | Cumulative RTS counters for the optional integrator-wired line, plus
-- one snapshot. Obtain the values from @GHC.Stats.getRTSStats@ (built with
-- @+RTS -T@); without @-T@ the 'sampleCumulative' sampler reports
-- 'Nothing' rather than zero-filled counters.
-- 'cumulativeAllocatedBytes' is total bytes allocated since process start;
-- 'cumulativeGcCount' is the total GC count across all generations since
-- process start. The remaining two fields are a SNAPSHOT from the most
-- recent GC of ANY generation ('GHC.Stats.gc'): live bytes at that GC
-- ('gcdetails_live_bytes'; data in uncollected generations counts as live
-- after a minor GC) and that GC's generation number ('gcdetails_gen').
-- An unchanged GC count does NOT imply fresh residency, and the snapshot
-- is the live count at that GC, not current residency. Sampling forces no
-- GC and supports no causal verdict about any prune outcome.
data CumulativeGcCounters = CumulativeGcCounters
  { cumulativeAllocatedBytes :: !Integer
  , cumulativeGcCount :: !Integer
  , cumulativeLastGcLiveBytes :: !Integer
  , cumulativeLastGcGen :: !Integer
  } deriving (Eq, Show)

-- | Cumulative-counter line format. The @cumulative@ marker is part of the
-- line so the emission can never be mistaken for a residency reading.
renderCumulativeGcLine :: CumulativeGcCounters -> String
renderCumulativeGcLine counters =
  "metadata-prune-memdiag: cumulative"
    ++ " allocated_bytes=" ++ show (cumulativeAllocatedBytes counters)
    ++ " gc_count=" ++ show (cumulativeGcCount counters)
    ++ " last_gc_live_bytes=" ++ show (cumulativeLastGcLiveBytes counters)
    ++ " last_gc_gen=" ++ show (cumulativeLastGcGen counters)

-- | Opt-in RTS sampler behind the integrator-wired @MEMDIAG=1@ lines.
-- Maps 'GHC.Stats.allocated_bytes' and 'GHC.Stats.gcs' to the cumulative
-- fields, and the most recent GC of any generation ('GHC.Stats.gc') to
-- the snapshot fields. Returns 'Nothing' (unavailable-explicit, never
-- zero-filled) when RTS stats are disabled (no @+RTS -T@) or when
-- 'GHC.Stats.getRTSStats' fails with an 'IOException'. Forces no GC and
-- draws no causal verdict; the integrator wires the rendered line next to
-- the existing boundary lines.
sampleCumulative :: IO (Maybe CumulativeGcCounters)
sampleCumulative = sample `catch` onStatsFailure
  where
    sample = do
      enabled <- GHC.getRTSStatsEnabled
      if not enabled
        then pure Nothing
        else do
          stats <- GHC.getRTSStats
          let recent = GHC.gc stats
          pure
            ( Just
                CumulativeGcCounters
                  { cumulativeAllocatedBytes = toInteger (GHC.allocated_bytes stats)
                  , cumulativeGcCount = toInteger (GHC.gcs stats)
                  , cumulativeLastGcLiveBytes = toInteger (GHC.gcdetails_live_bytes recent)
                  , cumulativeLastGcGen = toInteger (GHC.gcdetails_gen recent)
                  }
            )
    onStatsFailure :: IOException -> IO (Maybe CumulativeGcCounters)
    onStatsFailure _ = pure Nothing

-- | Best-effort diagnostic writer mirroring 'writeTimingLine': flushes
-- stderr and swallows 'IOException' so a closed diagnostic stream can
-- never fail planning or change the helper's exit status. The integrator
-- may also ignore this hook and route the rendered lines through its own
-- 'IOException'-isolated writer instead.
writeMemDiagLine :: String -> IO ()
writeMemDiagLine line = (hPutStrLn stderr line >> hFlush stderr) `catch` ignoreMemDiagFailure

-- | Swallow a diagnostic-stream 'IOException'. Reached in production only
-- via 'writeMemDiagLine'; exported so the focused check can probe the
-- exception path directly with a real closed-handle 'IOException'.
ignoreMemDiagFailure :: IOException -> IO ()
ignoreMemDiagFailure _ = pure ()
