-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks pinning the honest memory-diagnostic accounting
-- identities over small constructed inputs. No fixture, JVM, or
-- full-corpus execution. Nothing here identifies the cause of any
-- observed prune failure; those causes remain unproven.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import MetadataPruneMemDiag

main :: IO ()
main = do
  ownedCopyIdentity
  skeletonBound
  transientIdentity
  retainedTotals
  equalSizeDifferentNodesShowsOverhead
  flagParsing
  lineFormat
  boundaryFormat
  cumulativeFormat
  safeWriterSurvives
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

-- | Two links with identical serialized sizes but different node counts
-- retain different skeleton bytes: per-link overhead is observable in the
-- accounts without identifying any failure cause.
equalSizeDifferentNodesShowsOverhead :: IO ()
equalSizeDifferentNodesShowsOverhead = do
  let fewLargeNodes = accountLinkDoc 1000 1000 900 1000
      manySmallNodes = accountLinkDoc 1000 1000 200 1000
  assert "same serialized size" (docFullBytes fewLargeNodes == docFullBytes manySmallNodes)
  assert "same decoded size" (docDecodedBytes fewLargeNodes == docDecodedBytes manySmallNodes)
  assert "skeleton overhead differs by node count"
    (docSkeletonBytes fewLargeNodes /= docSkeletonBytes manySmallNodes)
  let (copiesFew, skelFew) = sumDocAccounts [fewLargeNodes, fewLargeNodes]
      (copiesMany, skelMany) = sumDocAccounts [manySmallNodes, manySmallNodes]
  assert "owned copies match at equal serialized size" (copiesFew == copiesMany)
  assert "retained skeletons differ at equal serialized size" (skelFew /= skelMany)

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
  let line = renderCumulativeGcLine (CumulativeGcCounters 123 4 56)
  assert "cumulative line is exact"
    (line == "metadata-prune-memdiag: cumulative allocated_bytes=123 gc_count=4 last_gc_live_bytes=56")
  assert "cumulative line is labeled cumulative" ("cumulative" `isInfixOf` line)

-- | The safe writer swallows 'IOException', so reaching the next line is
-- the check: diagnostic IO never fails the check run.
safeWriterSurvives :: IO ()
safeWriterSurvives = do
  writeMemDiagLine "metadata-prune-memdiag: phase=selftest input_bytes=0 output_bytes=0"
  assert "diagnostic write returns" True
