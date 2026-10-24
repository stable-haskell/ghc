{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Default-off memory-diagnostic accounting for the metadata prune
-- transport. Logical size counters plus one best-effort stderr writer.
-- Counters are observed BEFORE decoding and at per-link boundaries; they
-- describe byte sizes only, never live residency. The optional
-- 'CumulativeGcCounters' rendering reports cumulative RTS counters only.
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
  , writeMemDiagLine
  ) where

import Control.Exception (IOException, catch)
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
-- decoded total never exceeds 64 MiB, so retained owned copies plus
-- skeletons are bounded by this even before slimming.
decodedTotalCap :: Integer
decodedTotalCap = 64 * 1024 * 1024

-- | Per-link owned-byte account. 'docOwnedBytes' always equals
-- 'docDecodedBytes': 'Text.copy' preserves length, it only severs the
-- slice-sharing link to the outer buffer. 'docSkeletonBytes' never
-- exceeds 'docFullBytes': slimming only drops fields.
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

-- | Per-link transient lower bound for the @decode_size@ stage: the
-- envelope decode materializes one fresh 'Text' and the caller keeps one
-- owned copy, before parsing or rendering allocate.
docTransientBytes :: DocAccount -> Integer
docTransientBytes account = docDecodedBytes account + docOwnedBytes account

-- | Retained totals across the first pass: owned copies plus skeletons.
sumDocAccounts :: [DocAccount] -> (Integer, Integer)
sumDocAccounts accounts =
  (sum (map docOwnedBytes accounts), sum (map docSkeletonBytes accounts))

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

-- | Cumulative RTS counters for the optional integrator-wired line.
-- Obtain the three values from @GHC.Stats.getRTSStats@ (built with
-- @+RTS -T@): total bytes allocated, GC count, and live bytes at the most
-- recent major GC. Every field is cumulative since process start. An
-- unchanged GC count does NOT imply fresh residency, and the last-GC live
-- figure is the live count at that GC, not current residency.
data CumulativeGcCounters = CumulativeGcCounters
  { cumulativeAllocatedBytes :: !Integer
  , cumulativeGcCount :: !Integer
  , cumulativeLastGcLiveBytes :: !Integer
  } deriving (Eq, Show)

-- | Cumulative-counter line format. The @cumulative@ marker is part of the
-- line so the emission can never be mistaken for a residency reading.
renderCumulativeGcLine :: CumulativeGcCounters -> String
renderCumulativeGcLine counters =
  "metadata-prune-memdiag: cumulative"
    ++ " allocated_bytes=" ++ show (cumulativeAllocatedBytes counters)
    ++ " gc_count=" ++ show (cumulativeGcCount counters)
    ++ " last_gc_live_bytes=" ++ show (cumulativeLastGcLiveBytes counters)

-- | Best-effort diagnostic writer mirroring 'writeTimingLine': flushes
-- stderr and swallows 'IOException' so a closed diagnostic stream can
-- never fail planning or change the helper's exit status. The integrator
-- may also ignore this hook and route the rendered lines through its own
-- 'IOException'-isolated writer instead.
writeMemDiagLine :: String -> IO ()
writeMemDiagLine line = (hPutStrLn stderr line >> hFlush stderr) `catch` ignoreMemDiagFailure

ignoreMemDiagFailure :: IOException -> IO ()
ignoreMemDiagFailure _ = pure ()
