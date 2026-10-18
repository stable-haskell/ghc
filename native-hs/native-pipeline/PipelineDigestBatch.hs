-- SPDX-License-Identifier: Apache-2.0
-- | Batched digest verification consumer: after stage-owned discovery, hash
-- the requested resource paths with the bounded Luna batch digester inside
-- the timed ResourceDigests phase and require exact count/order agreement
-- with the per-file provider verification. Returns the provider snapshots
-- on agreement; every batch refusal, count mismatch, or digest mismatch is
-- a value refusal, never an exception. Nothing is memoized across calls:
-- each invocation launches fresh batches through 'digestPaths'. Old
-- records and signatures elsewhere are unchanged.
module PipelineDigestBatch
  ( verifyBatchedDigests
  ) where

import InstalledResources
  ( DigestProvider, DigestSnapshot (..), DiscoveredResources (..)
  , ResourceRefusal (..), RefusalCode (..), digestRequests, digestPath
  , snapshotSha256, verifyResourceDigests
  )
import PipelineTiming (Phase (..), Timing, withPhase)
import ResourceDigestBatch (digestPaths)

-- | Run provider verification and one fresh batch digest over the same
-- discovered request paths, requiring pairwise agreement. The batch runs
-- inside the timed ResourceDigests phase; the timed wrapper is observation
-- only and never changes the verdict.
verifyBatchedDigests :: Timing -> FilePath -> FilePath -> Double -> Double
  -> Maybe DigestProvider -> DiscoveredResources
  -> IO (Either ResourceRefusal [DigestSnapshot])
verifyBatchedDigests timing supervisor shaExe timeoutSecs cpuSecs provider resources =
  withPhase timing ResourceDigests $ do
    snapshots <- verifyResourceDigests provider resources
    case snapshots of
      Left refusal -> pure (Left refusal)
      Right snaps -> do
        batched <- digestPaths supervisor shaExe timeoutSecs cpuSecs
          (map digestPath (digestRequests resources))
        case batched of
          Left why -> pure (Left (ResourceRefusal DigestUnavailable "sha256sum batch" why))
          Right digests ->
            if map snapshotSha256 snaps == digests
              then pure (Right snaps)
              else pure (Left (ResourceRefusal DigestMismatch
                     (mismatchPath snaps digests)
                     "batch digests disagree with provider snapshots; refusing substitution"))
  where
    mismatchPath snaps digests =
      case [digestPath (snapshotRequest snap)
             | (snap, digest) <- zip snaps digests, snapshotSha256 snap /= digest] of
        path : _ -> path
        [] -> ""
