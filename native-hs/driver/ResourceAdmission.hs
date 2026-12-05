-- SPDX-License-Identifier: Apache-2.0
-- | Pure resource admission over installed discovery and digest
-- snapshots.
--
-- 'InstalledResources' discovers structurally and snapshots
-- integrity, but explicitly admits nothing: its 'pendingChecks'
-- name production obligations (Java major-25 probe, jar ABI, native
-- assets, license contents, boot-library semantic validation) that
-- no hash comparison can clear. This module is the narrow admission
-- gate between that discovery and any caller that would USE the
-- layout:
--
-- * Every 'digestRequest' must have EXACTLY one matching snapshot
--   (same path AND label); a dropped or duplicated snapshot is a
--   'DigestMismatch' refusal, never silent acceptance. The caller
--   cannot launder a weakened snapshot set through admission.
-- * Every request carrying an expected digest is re-checked against
--   its snapshot here (defense at use time, pure): the checker's
--   verdict is not trusted on its own.
-- * Snapshot-only requests (no expected digest) are recorded as
--   observed, never authenticated: the receipt says so explicitly.
-- * 'pendingChecks' are CARRIED as obligations on the admitted
--   value, never cleared and never a pass. A caller that needs them
--   gone must do that production validation elsewhere; admission
--   only proves structure + integrity at snapshot time.
-- * Filesystem races are the caller's problem: admission binds the
--   snapshot instant, and 'InstalledResources' already documents
--   that bindings must be rechecked at use time under possible
--   concurrent modification. No locks are claimed here.
--
-- This is not a Java probe, not a jar ABI check, not a compiler
-- compatibility proof, and not a full-schema claim.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base only plus
-- the committed sibling module (imported read-only, never edited).
module ResourceAdmission
  ( AdmittedResources (..)
  , AdmittedDigest (..)
  , admitResources
  ) where

import InstalledResources
  ( DigestRequest (..)
  , DigestSnapshot (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , ResourceRefusal (..)
  , RefusalCode (..)
  )

-- | One snapshot as admitted: expected digests re-verified,
-- snapshot-only digests explicitly marked observed-but-NOT
-- authenticated.
data AdmittedDigest
  = VerifiedDigest DigestSnapshot
  | ObservedDigest DigestSnapshot
  deriving (Eq, Show)

-- | An admitted layout: structure plus integrity at snapshot time,
-- with the discovery's production obligations carried, never
-- cleared.
data AdmittedResources = AdmittedResources
  { admittedLayout :: !InstalledLayout
  , admittedJava :: !JavaBinding
  , admittedDigests :: ![AdmittedDigest]
  , carriedObligations :: ![String]
  }
  deriving (Eq, Show)

-- | Admit a discovery against its snapshots. 'Left' names the exact
-- coverage gap; 'Right' binds the layout to the verified snapshot
-- set plus the still-open obligations.
admitResources
  :: DiscoveredResources -> [DigestSnapshot] -> Either ResourceRefusal AdmittedResources
admitResources discovered snapshots = do
  admitted <- mapM (admitOne snapshots) (digestRequests discovered)
  return
    ( AdmittedResources
        (discoveredLayout discovered)
        (discoveredJava discovered)
        admitted
        (pendingChecks discovered)
    )

-- | Admit one request: exactly one snapshot must match (path AND
-- label), and an expected digest is re-verified rather than trusted.
--
-- B3: one strict left pass that fails fast on the second match,
-- instead of 'filter' (which retains every matching snapshot before
-- the cardinality case split). See Note [B3 Native Driver Remaining Perf].
admitOne :: [DigestSnapshot] -> DigestRequest -> Either ResourceRefusal AdmittedDigest
admitOne snapshots request = case scan snapshots Nothing of
  Nothing ->
    Left
      ( ResourceRefusal
          DigestMismatch
          (digestPath request)
          ("resource admission refused: no digest snapshot for " ++ digestLabel request)
      )
  Just (_, True) ->
    Left
      ( ResourceRefusal
          DigestMismatch
          (digestPath request)
          ("resource admission refused: duplicated digest snapshot for " ++ digestLabel request)
      )
  Just (snapshot, False) -> case expectedSha256 request of
    Just want
      | want == snapshotSha256 snapshot -> Right (VerifiedDigest snapshot)
      | otherwise ->
          Left
            ( ResourceRefusal
                DigestMismatch
                (digestPath request)
                (digestLabel request ++ " changed; refusing substitution")
            )
    Nothing -> Right (ObservedDigest snapshot)
  where
    -- Accumulator: the first match plus whether a second match was seen.
    scan [] acc = acc
    scan (snapshot : rest) acc
      | matches request snapshot = case acc of
          Nothing -> scan rest (Just (snapshot, False))
          Just (first, _) -> Just (first, True)
      | otherwise = scan rest acc

-- | Snapshot identity is path AND label: a snapshot for the right
-- file under the wrong role (or vice versa) never satisfies a
-- request.
matches :: DigestRequest -> DigestSnapshot -> Bool
matches request snapshot =
  digestPath (snapshotRequest snapshot) == digestPath request
    && digestLabel (snapshotRequest snapshot) == digestLabel request
