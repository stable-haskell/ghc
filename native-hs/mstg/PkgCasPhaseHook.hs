-- SPDX-License-Identifier: Apache-2.0
-- | @.pkg-cas@ artifact verification/projection hook (WO 8-2A).
--
-- This module is the @.pkg-cas@ plug-in point for the frontend and
-- driver phase-hook seams: it snapshots the verified pack projection
-- into an immutable in-memory index and answers deterministic,
-- content-addressed lookups with a fail-closed refusal channel.
--
-- The decision layer is total and pure: version gate, deterministic
-- archive lookup, then @H_sem@ \/ @H_mstg@ equality against the
-- presented digests. I\/O lives only in 'snapshotPkgCasIndex' (which
-- resolves keys through the verified 'PkgCasReader' lookup) and in
-- the caller-owned 'openPkgCas' \/ 'verifyPackFull' steps that must
-- precede it. Hooks never throw and never perform I\/O.
--
-- The driver adapter is one mechanical line owned by the frontend
-- driver (cf. @fphPackageLookup@ in @GhcJvm.Frontend.PhaseHooks@):
-- @PkgCasMiss@ falls back to the legacy @.hi@ read,
-- @PkgCasHit@ carries the verified @(recIdx, H_sem, H_mstg)@ triple,
-- and @Left 'PkgCasRefusal'@ fails the build closed.
--
-- Note [PkgCas PhaseHook Bridge]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The bridge fires in a fixed canonical order, and the first
-- refusal short-circuits the whole lookup fail-closed:
--
-- 1. @pkgCasVersion@ gate: an index stamped with any other archive
--    version is refused before any entry is observed. This is the
--    version-mismatch arm.
-- 2. Deterministic archive lookup: the @(package, module, occ,
--    namespace)@ key resolves through an immutable 'Map', so the
--    same key always yields the same verdict. An absent key is
--    @PkgCasMiss@ (clean fallback), never a refusal.
-- 3. Content-addressed verification: a hit carries the stored
--    @(H_sem, H_mstg)@ digests, and 'verifyPkgCasEntry' \/
--    'verifyPkgCasProjection' require byte-exact equality with the
--    presented digests. Any flip, truncation, or length skew is a
--    @PkgCasRefusal@. This is the tamper\/corrupt arm.
-- 4. Whole-pack agreement: 'verifyPkgCasProjection' replays the
--    @CoreSemCache@\/@DeclSccAbiCasStore@ projection check over the
--    live pack triples, so a substituted archive fails even when
--    single entries look plausible.
-- 5. Epoch binding: 'snapshotPkgCasIndex' pins the pack code-epoch root
--    ('packEpochRoot') and 'verifyPkgCasEpoch' requires the live root to
--    agree, so a substituted archive rebuilt by a different toolchain
--    epoch fails even when every triple still matches. Unbound indexes
--    (empty or row-built, which never observed a pack) refuse.
module PkgCasPhaseHook
  ( PkgCasRefusal (..)
  , PkgCasVerdict (..)
  , PkgCasEntry (..)
  , PkgCasIndex (..)
  , pkgCasHookVersion
  , emptyPkgCasIndex
  , indexPkgCasEntries
  , indexToTriples
  , lookupPkgCasEntry
  , verifyPkgCasEntry
  , verifyPkgCasProjection
  , pkgCasPackageHook
  , snapshotPkgCasIndex
  , epochUnbound
  , verifyPkgCasEpoch
  ) where

import qualified Data.ByteString as B
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word16, Word32, Word8)
import PkgCasFormat
  ( NsTag
  , PkgCasError
  , nsTagCode
  , pkgCasCorrupt
  , pkgCasVersion
  )
import PkgCasHash (isSha256Digest, sameCasEpoch, sameSha256Digest)
import PkgCasReader
  ( LookupResult (lrRecIdx, lrRecord)
  , Pack
  , SccRecord (srHMstg, srHSem)
  , lookupSymbol
  , packEpochRoot
  )

-- | A deterministic, fail-closed hook refusal. The stage names the
-- bridge step that refused (@pkgCasVersion@, @pkgCasLookup@,
-- @pkgCasVerify@, @pkgCasProjection@, @pkgCasSnapshot@); the reason
-- is a human-readable attribution carried into diagnostics.
data PkgCasRefusal = PkgCasRefusal
  { prStage :: String
  , prReason :: String
  }
  deriving (Eq, Show)

-- | @.pkg-cas@ interface lookup verdict: @PkgCasMiss@ falls back to
-- the legacy @.hi@ read; @PkgCasHit@ carries the verified content
-- addresses. Mirrors @PackageHit@ in @GhcJvm.Frontend.PhaseHooks@.
data PkgCasVerdict
  = PkgCasMiss
  | PkgCasHit
      { hitRecIdx :: Word32
      , hitHSem :: B.ByteString
      , hitHMstg :: B.ByteString
      }
  deriving (Eq, Show)

-- | One pinned pack entry: the record index plus the stored content
-- addresses.
data PkgCasEntry = PkgCasEntry
  { peRecIdx :: Word32
  , peHSem :: B.ByteString
  , peHMstg :: B.ByteString
  }
  deriving (Eq, Show)

-- | Immutable snapshot of the verified pack projection: the archive
-- version stamp, the pinned code-epoch root, plus the
-- @(package, module, occ, ns-code)@ map.
-- See Note [PkgCas PhaseHook Bridge].
data PkgCasIndex = PkgCasIndex
  { pixVersion :: Word16
  , pixEntries :: Map (String, String, String, Word8) PkgCasEntry
  , pixEpoch :: B.ByteString
  }
  deriving (Eq, Show)

-- | The archive version this hook serves: exactly 'pkgCasVersion'.
pkgCasHookVersion :: Word16
pkgCasHookVersion = pkgCasVersion

-- | The empty index: version-stamped, epoch-unbound, every key a clean
-- miss. An unbound index never satisfies 'verifyPkgCasEpoch': only a
-- snapshot taken from a live pack pins an epoch.
emptyPkgCasIndex :: PkgCasIndex
emptyPkgCasIndex = PkgCasIndex pkgCasVersion Map.empty epochUnbound

-- | The unbound epoch marker: indexes built without observing a live pack
-- carry no epoch root. 'verifyPkgCasEpoch' refuses unbound indexes
-- fail-closed so an epoch check can never pass vacuously.
epochUnbound :: B.ByteString
epochUnbound = B.empty

-- | Build an index from pinned rows. The version stamp is always
-- 'pkgCasVersion'; duplicate keys resolve to the lexicographically
-- smallest @(recIdx, H_sem, H_mstg)@ entry, so the build is a pure
-- function of the row set for any input order (a last-wins build
-- would silently shadow an earlier row by list accident, the exact
-- shadowing the loader refuses). Row-built indexes carry no epoch:
-- pin one with a live-pack snapshot before relying on epoch agreement.
indexPkgCasEntries
  :: [(String, String, String, Word8, PkgCasEntry)] -> PkgCasIndex
indexPkgCasEntries rows =
  PkgCasIndex pkgCasVersion (Map.fromListWith winsMin (map toPair rows)) epochUnbound
  where
    -- 'Map.fromListWith' folds each row into the accumulated entry;
    -- keeping the smaller entry on collision makes the result
    -- independent of row order (min is commutative and idempotent).
    winsMin newEntry oldEntry =
      if entryKey newEntry <= entryKey oldEntry then newEntry else oldEntry
    entryKey e = (peRecIdx e, peHSem e, peHMstg e)
    toPair (pkg, modName, occ, ns, entry) =
      ((pkg, modName, occ, ns), entry)

-- | The index projection as sorted @(recordIdx, H_sem, H_mstg)@
-- triples: the expected side of 'verifyPkgCasProjection'.
indexToTriples :: PkgCasIndex -> [(Word32, B.ByteString, B.ByteString)]
indexToTriples idx =
  sortBy (comparing tripleIdx) (map toTriple (Map.elems (pixEntries idx)))
  where
    toTriple entry = (peRecIdx entry, peHSem entry, peHMstg entry)
    tripleIdx (i, _, _) = i

-- | Outlined cold path: the archive-version mismatch refusal. The
-- message assembly lives outside the lookup fast path so the hot
-- branch stays small.
versionSkewRefusal :: Word16 -> PkgCasRefusal
versionSkewRefusal got =
  PkgCasRefusal "pkgCasVersion" ("archive version mismatch: index stamps "
    ++ show got ++ ", want " ++ show pkgCasVersion)

-- | Outlined cold path: the snapshot missing-key corruption diagnostic.
missingKeyRefusal :: String -> PkgCasError
missingKeyRefusal occ = pkgCasCorrupt "snapshot" 0 0 ("missing key: " ++ occ)

-- | A pinned entry whose digests are not both full SHA-256 outputs
-- is corrupt index state, never a hit: two equally truncated fields
-- would otherwise verify each other in 'verifyPkgCasEntry'.
-- See Note [PkgCas SHA-256 Digest Shape] in PkgCasHash.
corruptEntryRefusal :: PkgCasRefusal
corruptEntryRefusal =
  PkgCasRefusal "pkgCasLookup" "corrupt entry: pinned digest is not a 32-byte SHA-256 digest"

-- | Deterministic archive lookup. A version-skewed index is refused
-- before any entry is observed; an absent key is a clean miss.
-- See Note [PkgCas PhaseHook Bridge].
lookupPkgCasEntry
  :: PkgCasIndex -> String -> String -> String -> Word8
  -> Either PkgCasRefusal PkgCasVerdict
lookupPkgCasEntry idx pkg modName occ ns
  | pixVersion idx /= pkgCasVersion = Left (versionSkewRefusal (pixVersion idx))
  | otherwise =
      case Map.lookup (pkg, modName, occ, ns) (pixEntries idx) of
        Nothing -> Right PkgCasMiss
        Just entry
          | not (isSha256Digest (peHSem entry) && isSha256Digest (peHMstg entry)) ->
              Left corruptEntryRefusal
          | otherwise ->
              Right (PkgCasHit (peRecIdx entry) (peHSem entry) (peHMstg entry))

-- | Content-addressed verification: the presented digests must equal
-- the pinned entry byte for byte. Any @H_sem@ \/ @H_mstg@ mismatch
-- (flip, truncation, or substitution) fails closed.
-- See Note [PkgCas PhaseHook Bridge].
verifyPkgCasEntry
  :: PkgCasEntry -> B.ByteString -> B.ByteString
  -> Either PkgCasRefusal ()
verifyPkgCasEntry expected actualSem actualMstg
  | not (all isSha256Digest [peHSem expected, peHMstg expected, actualSem, actualMstg]) =
      Left (PkgCasRefusal "pkgCasVerify" "digest length mismatch: expected 32-byte SHA-256 digests")
  | not (sameSha256Digest (peHSem expected) actualSem) =
      Left (PkgCasRefusal "pkgCasVerify" "H_sem mismatch: presented digest differs from the pinned entry")
  | not (sameSha256Digest (peHMstg expected) actualMstg) =
      Left (PkgCasRefusal "pkgCasVerify" "H_mstg mismatch: presented digest differs from the pinned entry")
  | otherwise = Right ()

-- | Whole-pack agreement: the live pack triples must match the index
-- projection exactly (length, record index, @H_sem@, @H_mstg@). A
-- substituted or truncated archive fails closed even when single
-- entries look plausible.
-- See Note [PkgCas PhaseHook Bridge].
verifyPkgCasProjection
  :: PkgCasIndex -> [(Word32, B.ByteString, B.ByteString)]
  -> Either PkgCasRefusal ()
verifyPkgCasProjection idx actual =
  case checkShapes (indexToTriples idx) of
    Just shp -> Left (PkgCasRefusal "pkgCasProjection" shp)
    Nothing -> case checkShapes actual of
      Just shp -> Left (PkgCasRefusal "pkgCasProjection" shp)
      Nothing -> case checkTriples (indexToTriples idx) actual of
        Nothing -> Right ()
        Just reason -> Left (PkgCasRefusal "pkgCasProjection" reason)
  where
    -- Truncated digests on either side are corruption, not agreement:
    -- shape-check before any byte comparison. See Note above.
    checkShapes [] = Nothing
    checkShapes ((_, s, m) : rest)
      | isSha256Digest s && isSha256Digest m = checkShapes rest
      | otherwise = Just "projection digest length mismatch: expected 32-byte SHA-256 digests"
    checkTriples [] [] = Nothing
    checkTriples [] (_ : _) = Just "projection length mismatch: live pack has entries the index never pinned"
    checkTriples (_ : _) [] = Just "projection length mismatch: live pack lost pinned entries"
    checkTriples ((ei, ehSem, ehMstg) : restE) ((ai, ahSem, ahMstg) : restA)
      | ei /= ai = Just "projection record index mismatch"
      | ehSem /= ahSem = Just "projection H_sem mismatch"
      | ehMstg /= ahMstg = Just "projection H_mstg mismatch"
      | otherwise = checkTriples restE restA

-- | Epoch agreement: the live pack's code-epoch root must equal the root
-- pinned at snapshot. An unbound index (one that never observed a live
-- pack) or any drift — a substituted archive rebuilt by a different
-- toolchain epoch whose @(H_sem, H_mstg)@ triples still match — fails
-- closed. See Note [PkgCas PhaseHook Bridge].
verifyPkgCasEpoch
  :: PkgCasIndex -> B.ByteString -> Either PkgCasRefusal ()
verifyPkgCasEpoch idx live
  | B.null (pixEpoch idx) =
      Left (PkgCasRefusal "pkgCasEpoch" "epoch unbound: index never observed a live pack")
  | not (sameCasEpoch (pixEpoch idx) live) =
      Left (PkgCasRefusal "pkgCasEpoch" "epoch mismatch: live pack epoch differs from the pinned snapshot")
  | otherwise = Right ()

-- | The combined package-lookup hook: version gate, deterministic
-- lookup, then content-addressed verification of the presented
-- digests. Misses fall through; hits verify or refuse.
-- See Note [PkgCas PhaseHook Bridge].
pkgCasPackageHook
  :: PkgCasIndex -> String -> String -> String -> Word8
  -> B.ByteString -> B.ByteString
  -> Either PkgCasRefusal PkgCasVerdict
pkgCasPackageHook idx pkg modName occ ns sem mstg = do
  verdict <- lookupPkgCasEntry idx pkg modName occ ns
  case verdict of
    PkgCasMiss -> Right PkgCasMiss
    PkgCasHit i s m ->
      case verifyPkgCasEntry (PkgCasEntry i s m) sem mstg of
        Left refusal -> Left refusal
        Right () -> Right verdict

-- | Snapshot an index from a verified open pack: every key resolves
-- through 'lookupSymbol' and pins its @(recIdx, H_sem, H_mstg)@, and the
-- pack's code-epoch root ('packEpochRoot') is pinned so a later epoch
-- substitution fails 'verifyPkgCasEpoch' even when every triple still
-- matches. A lookup error, an absent key, or an unreadable code section
-- fails closed: the snapshot never covers a key the archive cannot
-- serve. Callers must run 'verifyPackFull' first; the snapshot is only
-- as trustworthy as the verification that precedes it.
snapshotPkgCasIndex
  :: Pack -> [(String, String, String, NsTag)]
  -> IO (Either PkgCasError PkgCasIndex)
snapshotPkgCasIndex pack keys = go keys Map.empty
  where
    -- Tail-recursive strict accumulation: constant stack over long key
    -- lists (the old version nested a case per key after the
    -- recursion) with one 'Map.insert' per key, no re-traversal. The
    -- epoch root pins once at the end: it covers the whole code section,
    -- not the queried keys, so key order can never move it.
    go [] acc = do
      rootE <- packEpochRoot pack
      case rootE of
        Left err -> return (Left err)
        Right root -> return (Right (PkgCasIndex pkgCasVersion acc root))
    go ((pkg, modName, occ, ns) : rest) acc = do
      found <- lookupSymbol pack pkg modName occ ns
      case found of
        Left err -> return (Left err)
        Right Nothing -> return (Left (missingKeyRefusal occ))
        Right (Just lr) ->
          let entry = PkgCasEntry
                (lrRecIdx lr) (srHSem (lrRecord lr)) (srHMstg (lrRecord lr))
              key = (pkg, modName, occ, nsTagCode ns)
              acc2 = Map.insert key entry acc
           in acc2 `seq` go rest acc2
