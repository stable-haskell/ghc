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
import PkgCasReader
  ( LookupResult (lrRecIdx, lrRecord)
  , Pack
  , SccRecord (srHMstg, srHSem)
  , lookupSymbol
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
-- version stamp plus the @(package, module, occ, ns-code)@ map.
-- See Note [PkgCas PhaseHook Bridge].
data PkgCasIndex = PkgCasIndex
  { pixVersion :: Word16
  , pixEntries :: Map (String, String, String, Word8) PkgCasEntry
  }
  deriving (Eq, Show)

-- | The archive version this hook serves: exactly 'pkgCasVersion'.
pkgCasHookVersion :: Word16
pkgCasHookVersion = pkgCasVersion

-- | The empty index: version-stamped, every key a clean miss.
emptyPkgCasIndex :: PkgCasIndex
emptyPkgCasIndex = PkgCasIndex pkgCasVersion Map.empty

-- | Build an index from pinned rows. The version stamp is always
-- 'pkgCasVersion'; duplicate keys resolve last-wins so the build is
-- deterministic for any input order.
indexPkgCasEntries
  :: [(String, String, String, Word8, PkgCasEntry)] -> PkgCasIndex
indexPkgCasEntries rows =
  PkgCasIndex pkgCasVersion (Map.fromList (map toPair rows))
  where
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
        Just entry ->
          Right (PkgCasHit (peRecIdx entry) (peHSem entry) (peHMstg entry))

-- | Content-addressed verification: the presented digests must equal
-- the pinned entry byte for byte. Any @H_sem@ \/ @H_mstg@ mismatch
-- (flip, truncation, or substitution) fails closed.
-- See Note [PkgCas PhaseHook Bridge].
verifyPkgCasEntry
  :: PkgCasEntry -> B.ByteString -> B.ByteString
  -> Either PkgCasRefusal ()
verifyPkgCasEntry expected actualSem actualMstg
  | peHSem expected /= actualSem =
      Left (PkgCasRefusal "pkgCasVerify" "H_sem mismatch: presented digest differs from the pinned entry")
  | peHMstg expected /= actualMstg =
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
  case checkTriples (indexToTriples idx) actual of
    Nothing -> Right ()
    Just reason -> Left (PkgCasRefusal "pkgCasProjection" reason)
  where
    checkTriples [] [] = Nothing
    checkTriples [] (_ : _) = Just "projection length mismatch: live pack has entries the index never pinned"
    checkTriples (_ : _) [] = Just "projection length mismatch: live pack lost pinned entries"
    checkTriples ((ei, ehSem, ehMstg) : restE) ((ai, ahSem, ahMstg) : restA)
      | ei /= ai = Just "projection record index mismatch"
      | ehSem /= ahSem = Just "projection H_sem mismatch"
      | ehMstg /= ahMstg = Just "projection H_mstg mismatch"
      | otherwise = checkTriples restE restA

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
-- through 'lookupSymbol' and pins its @(recIdx, H_sem, H_mstg)@.
-- A lookup error or an absent key fails closed: the snapshot never
-- covers a key the archive cannot serve. Callers must run
-- 'verifyPackFull' first; the snapshot is only as trustworthy as
-- the verification that precedes it.
snapshotPkgCasIndex
  :: Pack -> [(String, String, String, NsTag)]
  -> IO (Either PkgCasError PkgCasIndex)
snapshotPkgCasIndex pack keys = go keys Map.empty
  where
    -- Tail-recursive strict accumulation: constant stack over long key
    -- lists (the old version nested a case per key after the
    -- recursion) with one 'Map.insert' per key, no re-traversal.
    go [] acc = return (Right (PkgCasIndex pkgCasVersion acc))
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
