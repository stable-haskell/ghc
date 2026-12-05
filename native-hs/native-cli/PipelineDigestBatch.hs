-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | Batch-backed resource digest verification after stage-owned discovery.
-- The production entry point binds fresh batch results directly to the
-- discovered requests. A separate legacy comparison entry point retains the
-- per-file provider as an independent oracle. Nothing is memoized across
-- calls: each invocation launches fresh batches through 'digestPaths'.
module PipelineDigestBatch
  ( verifyResourceDigestsBatched
  , validateBatchDigests
  , verifyBatchedDigests
  ) where

import InstalledResources
  ( DigestProvider, DigestSnapshot (..), DiscoveredResources (..)
  , DigestRequest (..), ResourceRefusal (..), RefusalCode (..), digestRequests, digestPath
  , snapshotSha256, verifyResourceDigests
  )
import PipelineTiming (Phase (..), Timing, withPhase)
import ResourceDigestBatch (digestPaths)
import StagePolicyIO (PolicyBind)

-- | Verify all discovered resources with fresh bounded sha256sum batches.
-- The batch digester is the production provider; this path does not also run
-- the legacy per-file provider. Discovery and its ordered request list remain
-- owned by the caller, and every invocation hashes those paths anew.
verifyResourceDigestsBatched :: Timing -> FilePath -> FilePath -> Double -> Double
  -> PolicyBind -> DiscoveredResources -> IO (Either ResourceRefusal [DigestSnapshot])
verifyResourceDigestsBatched timing supervisor shaExe timeoutSecs cpuSecs bind resources =
  withPhase timing ResourceDigests $ do
    let requests = digestRequests resources
    batched <- digestPaths bind supervisor shaExe timeoutSecs cpuSecs (map digestPath requests)
    pure $ case batched of
      Left why -> Left (ResourceRefusal DigestUnavailable "sha256sum batch" why)
      Right digests -> validateBatchDigests requests digests

-- | Bind ordered batch results to the exact discovered requests. This pure
-- boundary check makes the cardinality and expected-digest rules explicit
-- even though 'digestPaths' already checks its own record count and order.
validateBatchDigests :: [DigestRequest] -> [String]
  -> Either ResourceRefusal [DigestSnapshot]
validateBatchDigests requests digests
  | length requests /= length digests =
      Left (ResourceRefusal DigestUnavailable "sha256sum batch"
        "batch digest count mismatch; refusing substitution")
  | otherwise = sequence (zipWith snapshot requests digests)
  where
    snapshot request got
      | not (isSha got) = Left (ResourceRefusal MalformedResource (digestPath request)
          "provider returned malformed SHA-256")
      | otherwise = case expectedSha256 request of
          Just want | want /= got -> Left (ResourceRefusal DigestMismatch (digestPath request)
            (digestLabel request ++ " changed; refusing substitution"))
          _ -> Right (DigestSnapshot request got)

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- SHA-256 shape validation is one fused strict left-to-right pass
-- ('isSha'): the old @length digest == 64 && all (`elem` hex) digest@
-- spelling traversed the digest twice and scanned the 16-character
-- alphabet per character. Verdicts are unchanged.
isSha :: String -> Bool
isSha = go 0
  where
    go :: Int -> String -> Bool
    go !n [] = n == 64
    go !n (c : rest)
      | n >= 64 = False
      | isHexLower c = go (n + 1) rest
      | otherwise = False
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Run provider verification and one fresh batch digest over the same
-- discovered request paths, requiring pairwise agreement. The batch runs
-- inside the timed ResourceDigests phase; the timed wrapper is observation
-- only and never changes the verdict.
verifyBatchedDigests :: Timing -> FilePath -> FilePath -> Double -> Double
  -> Maybe DigestProvider -> PolicyBind -> DiscoveredResources
  -> IO (Either ResourceRefusal [DigestSnapshot])
verifyBatchedDigests timing supervisor shaExe timeoutSecs cpuSecs provider bind resources =
  withPhase timing ResourceDigests $ do
    snapshots <- verifyResourceDigests provider resources
    case snapshots of
      Left refusal -> pure (Left refusal)
      Right snaps -> do
        batched <- digestPaths bind supervisor shaExe timeoutSecs cpuSecs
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
