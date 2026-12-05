-- SPDX-License-Identifier: Apache-2.0
-- | Slice 16: self-healing mirror fallback with streaming object repair
-- and canonical SLSA/in-toto provenance attestations for @.pkg-cas@
-- chunk stores.
--
-- A local store detects corrupt or missing object blobs by SHA-256
-- content mismatch and heals itself from an ordered list of mirror
-- endpoints ('healCasStoreFromMirrors'): mirrors are tried in order,
-- every candidate object is streaming-verified ('verifyObjectStream'),
-- its exact Merkle closure inclusion is checked against the pinned
-- epoch root (the Slice-14 root shape over ascending chunk ids), and
-- only then is the replacement committed atomically through the
-- Slice-13-style @stage -> seal -> publish@ path. A mirror that serves
-- a hash-mismatched blob, an escaping member path, or an
-- out-of-closure reference is quarantined automatically and never
-- consulted again.
--
-- A canonical reproducible provenance attestation
-- ('buildProvenanceAttestation' \/ 'verifyProvenanceAttestation')
-- binds @unit_id@, the compiler\/frontend SHA-256, the MSTG ABI
-- version, the GHC source profile, the ordered input @.hi@\/dependency
-- closure digests, and the epoch Merkle root into deterministic
-- canonical bytes (ASCII ascending key order, no whitespace), so
-- identical inputs attest byte-identically ('INV-COMP-003').
--
-- Positive (+): corrupt and missing objects heal from the first healthy
-- mirror with poisoned sources quarantined; streaming verification
-- accepts chunked objects byte-identically; attestations build and
-- verify round-trip with stable digests. Negative (-): hash-mismatched
-- blobs, escaping member paths, out-of-closure references, wrong epoch
-- roots, empty mirror lists, duplicate mirror names, corrupt widths,
-- oversized batches, stream overflows, ABI mismatches, and
-- non-canonical JSON (key reordering, whitespace, trailing garbage,
-- truncated or bad-hex bytes) are all refused with zero acceptances.
-- Regression: identical heals and attestations digest byte-identically.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: the mirror
-- failover threads one strict quarantined-name 'Set.Set' alongside
-- the store instead of a linear 'elem' scan per mirror attempt; the
-- heal accumulator prepends (one final 'reverse', never per-step
-- '(++)'); healed bytes sum the needed flags directly instead of
-- re-testing membership against the healed-id list; and the
-- attestation inputs parser prepends with one final 'reverse'.
-- Quarantine order, heal reports, attestations, and refusals are
-- byte-identical.
--
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
module PkgCasSlice16
  ( Slice16Error (..)
  , s16Fail
  , s16AbiTag
  , s16MstgAbiVersion
  , maxMemberBytes16
  , maxBatchEntries16
  , maxObjectBytes16
  , maxStreamChunk16
  , maxStreamChunks16
  , maxMirrors16
  , maxProvenanceInputs16
  , maxAttestationBytes16
  , checkMemberPath16
  , checkWorker16
  , Chunk16 (..)
  , chunkId16
  , mkChunk16
  , leafHash16
  , nodeHash16
  , merkleRootIds16
  , CasStore16 (..)
  , emptyStore16
  , storeCommittedIds16
  , storeEpoch16
  , storeRoot16
  , storeQuarantined16
  , insertChunk16
  , verifyObjectStream
  , Mirror16 (..)
  , mkMirror16
  , HealReport16 (..)
  , healCasStoreFromMirrors
  , healReportDigest16
  , ProvenanceAttestation16 (..)
  , buildProvenanceAttestation
  , verifyProvenanceAttestation
  , attestationDigest16
  , storeDigest16
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import PkgCasFormat (putU32le, putU64le, renderBuilder, utf8Encode)
import PkgCasHash (sha256, toHexLower)

-- Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A chunk is a named canonical MSTG payload plus the chunk ids it
-- references; its identity is @SHA-256@ over the payload bytes alone,
-- so two stores agree on an id exactly when they agree on the bytes
-- (content-defined deduplication, as in Slices 11-15). A member path is
-- a relative @/@-separated regular-file path: absolute paths,
-- backslashes, NUL bytes, empty\/dot\/dot-dot segments, and overlong
-- names fail closed; a worker or mirror tag is a single clean segment,
-- so per-worker staging namespaces and mirror registries cannot
-- escape. The staging name for one repaired object,
-- @"staging\/heal\/<hex>.tmp"@, is derived from the hex id alone and
-- is therefore always inside the namespace; attacker-controlled chunk
-- names are validated before staging, so a symlink-style member path
-- served by a poisoned mirror quarantines that mirror instead of
-- touching the store.
--
-- Healing ('healCasStoreFromMirrors') repairs the exact @want@ closure
-- in ascending id order for determinism. A local entry is healthy when
-- its stored bytes hash to its key; otherwise the ordered mirrors are
-- tried in turn, skipping already-quarantined sources. A candidate is
-- accepted only after three checks: the streaming verifier
-- ('verifyObjectStream') re-assembles bounded stream pieces and
-- compares the SHA-256 content hash against the wanted id (a mismatch
-- quarantines the mirror); the member path is validated (an escape
-- quarantines the mirror); and every reference of the candidate lies
-- inside the @want@ closure (an out-of-closure edge quarantines the
-- mirror, since a healthy mirror never serves objects dangling outside
-- the pinned closure). The accepted bytes travel the atomic
-- @stage -> seal -> publish@ path (hash-sealed before promotion,
-- overwriting only the verified id). After every wanted id is
-- present and valid, the Merkle root recomputed over the ascending
-- @want@ ids must equal the pinned epoch root (a torn or substituted
-- closure fails closed here even when every single object verified).
-- The report records exactly the healed ids (ascending), the
-- quarantined mirror names (ascending), the repaired byte count, and
-- the recomputed root; identical heals digest byte-identically.
--
-- The streaming verifier bounds every intake before hashing: no empty
-- streams, no oversized pieces, no over-long piece counts, and no total
-- above 'maxObjectBytes16'. Verification is @sha256@
-- over the concatenation, so chunking is observationally neutral:
-- splitting the same bytes differently verifies identically.
--
-- A provenance attestation binds the build inputs that 'INV-COMP-003'
-- names: the unit id, the frontend (compiler) SHA-256, the MSTG ABI
-- version, the GHC source profile, the ordered input closure digests,
-- and the epoch Merkle root. The canonical bytes are strict JSON with
-- ASCII-ascending keys (@epoch_root@, @frontend_sha256@,
-- @ghc_profile@, @inputs@, @mstg_abi_version@, @unit_id@), no
-- whitespace, and no trailing bytes; string fields admit only
-- @[A-Za-z0-9._+ -]@ so canonical escaping is the identity. The
-- builder refuses ABI skew, empty ids, bad widths, unordered or
-- duplicated inputs, and oversized closures; the verifier re-parses
-- the exact grammar (key reordering, injected whitespace, truncated
-- or bad-hex bytes, and trailing garbage all fail closed) and then
-- re-checks every semantic constraint, so a forged or mutated
-- attestation never verifies. 'attestationDigest16' is @SHA-256@ over
-- the canonical bytes: identical builds attest byte-identically.

-- | Attributed Slice 16 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data Slice16Error = Slice16Error
  { s16Section :: !String
  , s16Off :: !Word64
  , s16Len :: !Word64
  , s16Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
s16Fail :: String -> Word64 -> Word64 -> String -> Either Slice16Error a
s16Fail section off len reason =
  Left (Slice16Error section off len reason)

-- | ABI tag bound into every Slice 16 derivation.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
s16AbiTag :: String
s16AbiTag = "mstg-3.0/pkgcas-slice16/v1"

-- | The MSTG ABI version every attestation must bind (no skew admitted).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
s16MstgAbiVersion :: String
s16MstgAbiVersion = "mstg-3.0"

-- | Maximum member-name \/ worker-tag \/ mirror-name length in UTF-8 bytes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxMemberBytes16 :: Int
maxMemberBytes16 = 256

-- | Maximum entry count of any want-set, mirror registry, or healed set.
-- Bounds work before folding.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxBatchEntries16 :: Int
maxBatchEntries16 = 4096

-- | Maximum assembled object size in bytes (1 MiB). Bounds heal intake.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxObjectBytes16 :: Int
maxObjectBytes16 = 1048576

-- | Maximum size of one stream piece in bytes (64 KiB).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxStreamChunk16 :: Int
maxStreamChunk16 = 65536

-- | Maximum piece count of one streamed object. Bounds verifier work.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxStreamChunks16 :: Int
maxStreamChunks16 = 64

-- | Maximum mirror endpoints consulted by one heal.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxMirrors16 :: Int
maxMirrors16 = 16

-- | Maximum input digests bound into one attestation.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxProvenanceInputs16 :: Int
maxProvenanceInputs16 = 4096

-- | Maximum canonical attestation size in bytes (1 MiB). Bounds parsing.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxAttestationBytes16 :: Int
maxAttestationBytes16 = 1048576

-- ------------------------------------------------------------ member paths

-- | Split a member path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
splitMemberSlash :: String -> [String]
splitMemberSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate path segments (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkMemberSegments :: [String] -> Either Slice16Error ()
checkMemberSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s16Fail "s16-path" 0 1 "empty path segment"
    | seg == "." -> s16Fail "s16-path" 0 1 "dot path segment"
    | seg == ".." -> s16Fail "s16-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkMemberSegments rest

-- | Validate a member path: a relative @/@-separated regular-file path
-- with no @\\@, no NUL, and no empty\/dot\/dot-dot segments.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkMemberPath16 :: String -> Either Slice16Error ()
checkMemberPath16 name = case name of
  [] -> s16Fail "s16-path" 0 0 "empty member path"
  (c : _rest)
    | c == '/' -> s16Fail "s16-path" 0 1 "absolute member path"
    | '\\' `elem` name -> s16Fail "s16-path" 0 1 "backslash in member path"
    | '\0' `elem` name -> s16Fail "s16-path" 0 1 "NUL byte in member path"
    | B.length (utf8Encode name) > maxMemberBytes16 ->
        s16Fail "s16-path" 0 (fromIntegral (length name)) "member name too long"
    | otherwise -> checkMemberSegments (splitMemberSlash name)

-- | Validate a worker or mirror tag: a single clean path segment (no
-- @/@), never dot or dot-dot, so staging namespaces and mirror
-- registries cannot escape.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkWorker16 :: String -> Either Slice16Error ()
checkWorker16 worker = case worker of
  [] -> s16Fail "s16-path" 0 0 "empty worker tag"
  _otherwise -> do
    if B.length (utf8Encode worker) > maxMemberBytes16
      then s16Fail "s16-path" 0 (fromIntegral (length worker)) "worker tag too long"
      else Right ()
    if '/' `elem` worker
      then s16Fail "s16-path" 0 1 "slash in worker tag"
      else
        if '\\' `elem` worker
          then s16Fail "s16-path" 0 1 "backslash in worker tag"
          else
            if '\0' `elem` worker
              then s16Fail "s16-path" 0 1 "NUL byte in worker tag"
              else
                if worker == "." || worker == ".."
                  then s16Fail "s16-path" 0 2 "dot worker tag"
                  else Right ()

-- ------------------------------------------------------------ chunks

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the canonical payload bytes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data Chunk16 = Chunk16
  { c16Name :: !String
  , c16Refs :: ![B.ByteString]
  , c16Bytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
chunkId16 :: Chunk16 -> B.ByteString
chunkId16 = sha256 . c16Bytes

-- | Check one 32-byte chunk-hash width (total).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkIdWidth :: String -> B.ByteString -> Either Slice16Error ()
checkIdWidth section cid
  | B.length cid == 32 = Right ()
  | otherwise =
      s16Fail section 0 (fromIntegral (B.length cid)) "reference is not a 32-byte chunk hash"

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
mkChunk16 :: String -> [B.ByteString] -> B.ByteString -> Either Slice16Error Chunk16
mkChunk16 name refs payload = do
  checkMemberPath16 name
  mapM_ (checkIdWidth "s16-ref") refs
  if B.length payload > maxObjectBytes16
    then s16Fail "s16-object" 0 (fromIntegral (B.length payload)) "chunk payload exceeds the object size bound"
    else Right ()
  return (Chunk16 name (sort refs) payload)

-- ------------------------------------------------------------ Merkle root (Slice-14 shape)

-- | Domain tag separating leaf hashes from interior node hashes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
leafTag16 :: B.ByteString
leafTag16 = utf8Encode "mstg-pkgcas16-leaf:"

-- | Domain tag separating interior node hashes from leaf hashes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
nodeTag16 :: B.ByteString
nodeTag16 = utf8Encode "mstg-pkgcas16-node:"

-- | Domain tag for the (prover-unreachable) empty tree root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
emptyTag16 :: B.ByteString
emptyTag16 = utf8Encode "mstg-pkgcas16-empty:"

-- | The leaf hash of one closure chunk id.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
leafHash16 :: B.ByteString -> B.ByteString
leafHash16 cid = sha256 (leafTag16 `B.append` cid)

-- | The interior node hash of two child hashes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
nodeHash16 :: B.ByteString -> B.ByteString -> B.ByteString
nodeHash16 left right = sha256 (nodeTag16 `B.append` left `B.append` right)

-- | Pair one tree level bottom-up; an odd trailing node promotes
-- unchanged (no path step is emitted for the promotion).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
pairUp16 :: [B.ByteString] -> [B.ByteString]
pairUp16 level = case level of
  [] -> []
  [_one] -> level
  (a : b : rest) -> nodeHash16 a b : pairUp16 rest

-- | The canonical Merkle root over ascending chunk ids (the Slice-14
-- root shape with Slice-16 domain separation).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
merkleRootIds16 :: [B.ByteString] -> B.ByteString
merkleRootIds16 ids = case ids of
  [] -> sha256 emptyTag16
  [h] -> leafHash16 h
  _otherwise -> merkleRootHashes16 [leafHash16 cid | cid <- ids]

-- | The canonical Merkle root over already-hashed leaf hashes
-- (ascending chunk-id order at the leaves).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
merkleRootHashes16 :: [B.ByteString] -> B.ByteString
merkleRootHashes16 hashes = case hashes of
  [] -> sha256 emptyTag16
  [h] -> h
  _otherwise -> merkleRootHashes16 (pairUp16 hashes)

-- ------------------------------------------------------------ local store

-- | A local CAS store: committed chunks keyed by content id, in-flight
-- staging blobs keyed by @.tmp@ name (never trusted), a monotone
-- epoch with its pinned Merkle root, and the quarantined mirror names
-- (ascending) that must never be consulted again.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data CasStore16 = CasStore16
  { csCommitted :: !(Map B.ByteString Chunk16)
  , csStaging :: !(Map String B.ByteString)
  , csEpoch :: !Word64
  , csRoot :: !B.ByteString
  , csQuarantined :: ![String]
  } deriving (Eq, Show)

-- | The empty store at epoch zero with the empty-tree root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
emptyStore16 :: CasStore16
emptyStore16 = CasStore16 Map.empty Map.empty 0 (sha256 emptyTag16) []

-- | Committed chunk ids in ascending order (canonical).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
storeCommittedIds16 :: CasStore16 -> [B.ByteString]
storeCommittedIds16 = Map.keys . csCommitted

-- | The store epoch.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
storeEpoch16 :: CasStore16 -> Word64
storeEpoch16 = csEpoch

-- | The pinned epoch Merkle root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
storeRoot16 :: CasStore16 -> B.ByteString
storeRoot16 = csRoot

-- | Quarantined mirror names in ascending order (canonical).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
storeQuarantined16 :: CasStore16 -> [String]
storeQuarantined16 = csQuarantined

-- | Insert one chunk, refusing duplicate-hash content mismatches
-- (first-writer-wins: an identical re-insert is accepted silently).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
insertChunk16 :: CasStore16 -> Chunk16 -> Either Slice16Error CasStore16
insertChunk16 store chunk = do
  checkMemberPath16 (c16Name chunk)
  mapM_ (checkIdWidth "s16-ref") (c16Refs chunk)
  let cid = chunkId16 chunk
  case Map.lookup cid (csCommitted store) of
    Just present
      | c16Bytes present == c16Bytes chunk ->
          Right store
      | otherwise ->
          s16Fail "s16-mismatch" 0 32 "duplicate chunk hash with different payload bytes"
    Nothing ->
      Right (store { csCommitted = Map.insert cid chunk (csCommitted store) })

-- ------------------------------------------------------------ streaming verifier

-- | Streaming object verifier: re-assemble bounded stream pieces and
-- compare the SHA-256 content hash against the wanted id. Every intake
-- bound is enforced before hashing: no empty streams, no oversized
-- pieces, no over-long piece counts, and no assembled total above
-- 'maxObjectBytes16'. Chunking is observationally neutral: splitting
-- the same bytes differently verifies identically.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
verifyObjectStream :: B.ByteString -> [B.ByteString] -> Either Slice16Error B.ByteString
verifyObjectStream wantId pieces = do
  checkIdWidth "s16-stream" wantId
  case pieces of
    [] -> s16Fail "s16-stream" 0 0 "empty object stream"
    _otherwise -> Right ()
  if length pieces > maxStreamChunks16
    then s16Fail "s16-stream" 0 (fromIntegral (length pieces)) "object stream exceeds the piece count bound"
    else Right ()
  mapM_ checkPiece pieces
  let total = sum [B.length piece | piece <- pieces]
  if total > maxObjectBytes16
    then s16Fail "s16-stream" 0 (fromIntegral total) "assembled object exceeds the object size bound"
    else Right ()
  let assembled = B.concat pieces
  if sha256 assembled == wantId
    then Right assembled
    else s16Fail "s16-digest" 0 (fromIntegral total) "streamed object bytes do not hash to the wanted id"
  where
    checkPiece piece
      | B.length piece == 0 =
          s16Fail "s16-stream" 0 0 "empty stream piece"
      | B.length piece > maxStreamChunk16 =
          s16Fail "s16-stream" 0 (fromIntegral (B.length piece)) "stream piece exceeds the piece size bound"
      | otherwise = Right ()

-- | Split bytes into stream pieces of at most @n@ bytes (total: @n@ is
-- clamped to at least one byte; empty input yields no pieces).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
splitStreamPieces :: Int -> B.ByteString -> [B.ByteString]
splitStreamPieces n bytes
  | B.length bytes == 0 = []
  | otherwise = first : splitStreamPieces width rest
  where
    width = max 1 n
    first = B.take width bytes
    rest = B.drop width bytes

-- ------------------------------------------------------------ mirrors and healing

-- | One mirror endpoint: a validated name plus the objects it serves,
-- keyed by content id.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data Mirror16 = Mirror16
  { mName :: !String
  , mObjects :: !(Map B.ByteString Chunk16)
  } deriving (Eq, Show)

-- | Build a mirror endpoint, validating the name and every served
-- object (paths, widths, and id\/payload agreement). A served object
-- whose bytes do not hash to its key is refused at construction: a
-- poisoned mirror never enters the registry.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
mkMirror16 :: String -> [(B.ByteString, Chunk16)] -> Either Slice16Error Mirror16
mkMirror16 name objects = do
  checkWorker16 name
  if length objects > maxBatchEntries16
    then s16Fail "s16-mirror" 0 (fromIntegral (length objects)) "mirror object count exceeds the batch bound"
    else Right ()
  mapM_ checkEntry objects
  return (Mirror16 name (Map.fromList objects))
  where
    checkEntry (cid, chunk) = do
      checkIdWidth "s16-mirror" cid
      checkMemberPath16 (c16Name chunk)
      if sha256 (c16Bytes chunk) == cid
        then Right ()
        else s16Fail "s16-mirror" 0 32 "mirror object bytes do not hash to their served id"

-- | The deterministic @.tmp@ staging name for one repaired object.
-- Derived from the hex id alone, so it can never escape the heal
-- namespace.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
healTmpName :: B.ByteString -> String
healTmpName cid = "staging/heal/" ++ toHexLower cid ++ ".tmp"

-- | The heal outcome: healed ids (ascending), quarantined mirror names
-- (ascending), repaired byte count, and the recomputed epoch root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data HealReport16 = HealReport16
  { hrHealed :: ![B.ByteString]
  , hrQuarantined :: ![String]
  , hrBytes :: !Word64
  , hrRoot :: !B.ByteString
  } deriving (Eq, Show)

-- | Deterministic digest of a heal report: the ABI tag, every healed
-- id in order, every quarantined mirror name in order, the byte
-- count, and the recomputed root. Identical heals digest
-- byte-identically.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
healReportDigest16 :: HealReport16 -> B.ByteString
healReportDigest16 report =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s16AbiTag)
            <> putU32le (fromIntegral (length (hrHealed report)))
            <> mconcat [BB.byteString cid | cid <- hrHealed report]
            <> putU32le (fromIntegral (length (hrQuarantined report)))
            <> mconcat [BB.byteString (utf8Encode name) | name <- hrQuarantined report]
            <> putU64le (hrBytes report)
            <> BB.byteString (hrRoot report)
        )
    )

-- | A healthy local entry: present with bytes hashing to its key.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
localHealthy :: CasStore16 -> B.ByteString -> Bool
localHealthy store cid = case Map.lookup cid (csCommitted store) of
  Just chunk -> sha256 (c16Bytes chunk) == cid
  Nothing -> False

-- | Quarantine one mirror name in the store (idempotent, canonical).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
quarantineMirror :: CasStore16 -> String -> CasStore16
quarantineMirror store name =
  store { csQuarantined = Set.toAscList (Set.insert name nameSet) }
  where
    nameSet = Set.fromList (csQuarantined store)

-- | Repair one wanted id: keep the healthy local entry, otherwise
-- fail over across the ordered mirrors (skipping quarantined
-- sources), streaming-verify the candidate, validate its member path
-- and closure inclusion, and commit it through @stage -> seal ->
-- publish@. A mirror serving hash-mismatched bytes, an escaping path,
-- or an out-of-closure edge is quarantined and the next mirror is
-- tried. Returns the advanced store, the healed bytes, and whether
-- the id needed repair.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
repairOne16
  :: CasStore16
  -> [B.ByteString]
  -> [Mirror16]
  -> B.ByteString
  -> Either Slice16Error (CasStore16, B.ByteString, Bool)
repairOne16 store want mirrors cid
  | localHealthy store cid = case Map.lookup cid (csCommitted store) of
      Just chunk -> Right (store, c16Bytes chunk, False)
      Nothing ->
        s16Fail "s16-heal" 0 32 "healthy local entry vanished mid-heal"
  | otherwise = tryMirrorsSet store (Set.fromList (csQuarantined store)) mirrors
  where
    wantSet = Set.fromList want
    -- One strict quarantined-name set threaded alongside the store:
    -- O(1) membership per mirror attempt and O(log N) incremental
    -- maintenance on quarantine (see Note [B3 PkgCas Slices Perf]).
    tryMirrorsSet current quarSet remaining = case remaining of
      [] ->
        s16Fail "s16-mirror" 0 32 "no healthy mirror serves the wanted object"
      (mirror : rest)
        | mName mirror `Set.member` quarSet ->
            tryMirrorsSet current quarSet rest
        | otherwise -> case Map.lookup cid (mObjects mirror) of
            Nothing -> tryMirrorsSet current quarSet rest
            Just candidate ->
              case verifyObjectStream cid (splitStreamPieces 64 (c16Bytes candidate)) of
                Left _digestMismatch ->
                  tryMirrorsSet
                    (quarantineMirror current (mName mirror))
                    (Set.insert (mName mirror) quarSet)
                    rest
                Right _verified -> case checkMemberPath16 (c16Name candidate) of
                  Left _escape ->
                    tryMirrorsSet
                      (quarantineMirror current (mName mirror))
                      (Set.insert (mName mirror) quarSet)
                      rest
                  Right () -> case checkClosureRefs (c16Refs candidate) of
                    Left _outside ->
                      tryMirrorsSet
                        (quarantineMirror current (mName mirror))
                        (Set.insert (mName mirror) quarSet)
                        rest
                    Right () -> case stageSealPublish current cid candidate of
                      Left err -> Left err
                      Right advanced -> Right (advanced, c16Bytes candidate, True)
    checkClosureRefs refs = case refs of
      [] -> Right ()
      (ref : more)
        | ref `Set.member` wantSet -> checkClosureRefs more
        | otherwise ->
            s16Fail "s16-closure" 0 32 "mirror object references an id outside the pinned closure"
    stageSealPublish current wanted candidate = do
      let tmp = healTmpName wanted
      checkMemberPath16 tmp
      let staged = current { csStaging = Map.insert tmp (c16Bytes candidate) (csStaging current) }
      case Map.lookup tmp (csStaging staged) of
        Nothing -> s16Fail "s16-staging" 0 0 "staged repair blob vanished before sealing"
        Just sealed
          | sha256 sealed == wanted ->
              Right
                ( staged
                    { csCommitted = Map.insert wanted candidate (csCommitted staged)
                    , csStaging = Map.delete tmp (csStaging staged)
                    }
                )
          | otherwise ->
              s16Fail "s16-staging" 0 (fromIntegral (B.length sealed)) "staged repair blob does not hash to the wanted id"

-- | Self-healing CAS object fetcher: detect corrupt\/missing local
-- blobs by SHA-256 content mismatch, fail over across the ordered
-- mirror endpoints, verify exact Merkle closure inclusion before
-- committing each replacement atomically, and quarantine poisoned
-- mirror sources automatically. After every wanted id is present and
-- valid, the Merkle root recomputed over the ascending @want@ ids must
-- equal the pinned epoch root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
healCasStoreFromMirrors
  :: CasStore16
  -> [B.ByteString]
  -> [Mirror16]
  -> B.ByteString
  -> Either Slice16Error (CasStore16, HealReport16)
healCasStoreFromMirrors store want mirrors expectedRoot = do
  checkIdWidth "s16-root" expectedRoot
  mapM_ (checkIdWidth "s16-ref") want
  if length want > maxBatchEntries16
    then s16Fail "s16-batch" 0 (fromIntegral (length want)) "heal want-set exceeds the batch entry bound"
    else Right ()
  if null mirrors
    then s16Fail "s16-mirror" 0 0 "no mirror endpoints configured"
    else Right ()
  if length mirrors > maxMirrors16
    then s16Fail "s16-mirror" 0 (fromIntegral (length mirrors)) "mirror registry exceeds the mirror bound"
    else Right ()
  mapM_ (checkWorker16 . mName) mirrors
  let names = [mName mirror | mirror <- mirrors]
  if length names /= length (Set.toList (Set.fromList names))
    then s16Fail "s16-mirror" 0 (fromIntegral (length names)) "duplicate mirror names in ordered registry"
    else Right ()
  let ordered = sort (Set.toList (Set.fromList want))
  if null ordered
    then s16Fail "s16-heal" 0 0 "empty heal want-set"
    else Right ()
  (repaired, healedFlags) <- healAll ordered store ordered mirrors []
  checkClosureComplete repaired ordered
  let recomputed = merkleRootIds16 ordered
  if recomputed == expectedRoot
    then Right ()
    else s16Fail "s16-root" 0 32 "recomputed closure root does not match the pinned epoch root"
  let healedIds = sort [cid | (cid, _bytes, needed) <- healedFlags, needed]
      -- Sum the needed flags directly: 'healedIds' is exactly the
      -- needed-flag ids, so re-testing membership per flag is a
      -- redundant quadratic scan (see Note [B3 PkgCas Slices Perf]).
      healedBytes =
        sum [fromIntegral (B.length bytes) | (_cid, bytes, needed) <- healedFlags, needed]
      report = HealReport16 healedIds (storeQuarantined16 repaired) healedBytes recomputed
  return (repaired, report)
  where
    healAll full current remaining registry accFlagsRev = case remaining of
      [] -> Right (current, reverse accFlagsRev)
      (cid : rest) -> case repairOne16 current full registry cid of
        Left err -> Left err
        Right (advanced, bytes, needed) ->
          healAll full advanced rest registry ((cid, bytes, needed) : accFlagsRev)

-- | Exact Merkle closure inclusion: every wanted id is present with
-- bytes hashing to its key, every member path is valid, and every
-- reference lies inside the @want@ set (no dangling or outside edges).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkClosureComplete :: CasStore16 -> [B.ByteString] -> Either Slice16Error ()
checkClosureComplete store want = do
  let wantSet = Set.fromList want
  mapM_ (checkOne wantSet) want
  where
    checkOne wantSet cid = case Map.lookup cid (csCommitted store) of
      Nothing ->
        s16Fail "s16-closure" 0 32 "pinned closure member absent from repaired store"
      Just chunk -> do
        if sha256 (c16Bytes chunk) == cid
          then Right ()
          else s16Fail "s16-digest" 0 (fromIntegral (B.length (c16Bytes chunk))) "repaired closure member does not hash to its id"
        checkMemberPath16 (c16Name chunk)
        mapM_ (checkEdge wantSet) (c16Refs chunk)
    checkEdge wantSet ref
      | ref `Set.member` wantSet = Right ()
      | otherwise =
          s16Fail "s16-closure" 0 32 "repaired closure member references an id outside the pinned closure"

-- ------------------------------------------------------------ provenance attestations

-- | A canonical reproducible provenance attestation binding the unit
-- id, the frontend (compiler) SHA-256, the MSTG ABI version, the GHC
-- source profile, the ordered input closure digests, and the epoch
-- Merkle root.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
data ProvenanceAttestation16 = ProvenanceAttestation16
  { paUnitId :: !String
  , paFrontendSha256 :: !B.ByteString
  , paMstgAbi :: !String
  , paGhcProfile :: !String
  , paInputs :: ![B.ByteString]
  , paEpochRoot :: !B.ByteString
  } deriving (Eq, Show)

-- | Maximum unit-id \/ GHC-profile length in characters.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
maxLabelChars16 :: Int
maxLabelChars16 = 128

-- | Admissible attestation label characters: letters, digits, dot,
-- underscore, plus, space, and hyphen. Canonical escaping is the
-- identity over this set, so builders and verifiers agree byte for
-- byte with no escape table.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
isLabelChar :: Char -> Bool
isLabelChar c =
  ('a' <= c && c <= 'z')
    || ('A' <= c && c <= 'Z')
    || ('0' <= c && c <= '9')
    || c == '.'
    || c == '_'
    || c == '+'
    || c == ' '
    || c == '-'

-- | Validate one attestation label (non-empty, bounded, clean charset).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkLabel :: String -> String -> Either Slice16Error ()
checkLabel field value
  | null value = s16Fail "s16-provenance" 0 0 (field ++ " is empty")
  | length value > maxLabelChars16 =
      s16Fail "s16-provenance" 0 (fromIntegral (length value)) (field ++ " exceeds the label length bound")
  | all isLabelChar value = Right ()
  | otherwise = s16Fail "s16-provenance" 0 1 (field ++ " carries a non-canonical character")

-- | Check strictly ascending input order (canonical attestations only).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
checkStrictAscending16 :: [B.ByteString] -> Either Slice16Error ()
checkStrictAscending16 ids = case ids of
  [] -> Right ()
  [_one] -> Right ()
  (a : b : rest)
    | a < b -> checkStrictAscending16 (b : rest)
    | otherwise -> s16Fail "s16-provenance" 0 32 "attestation inputs are not in strictly ascending order"

-- | Emit one quoted hex digest.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
putQuotedHex :: B.ByteString -> BB.Builder
putQuotedHex digest =
  BB.char7 '"' <> BB.string7 (toHexLower digest) <> BB.char7 '"'

-- | Canonical attestation bytes: strict JSON with ASCII-ascending keys
-- (@epoch_root@, @frontend_sha256@, @ghc_profile@, @inputs@,
-- @mstg_abi_version@, @unit_id@), no whitespace, no trailing bytes.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
renderAttestation16 :: ProvenanceAttestation16 -> B.ByteString
renderAttestation16 attestation =
  renderBuilder
    ( BB.string7 "{\"epoch_root\":"
        <> putQuotedHex (paEpochRoot attestation)
        <> BB.string7 ",\"frontend_sha256\":"
        <> putQuotedHex (paFrontendSha256 attestation)
        <> BB.string7 ",\"ghc_profile\":\""
        <> BB.string7 (paGhcProfile attestation)
        <> BB.string7 "\",\"inputs\":["
        <> mconcat (punctuate (BB.char7 ',') [putQuotedHex digest | digest <- paInputs attestation])
        <> BB.string7 "],\"mstg_abi_version\":\""
        <> BB.string7 (paMstgAbi attestation)
        <> BB.string7 "\",\"unit_id\":\""
        <> BB.string7 (paUnitId attestation)
        <> BB.string7 "\"}"
    )
  where
    punctuate _parts [] = []
    punctuate _parts [one] = [one]
    punctuate sep (one : more) = one : sep : punctuate sep more

-- | Canonical attestation builder: validate every field (ABI skew,
-- empty labels, bad widths, unordered or duplicated inputs, and
-- oversized closures all fail closed) and emit the deterministic
-- canonical bytes alongside the attestation.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
buildProvenanceAttestation
  :: String
  -> B.ByteString
  -> String
  -> String
  -> [B.ByteString]
  -> B.ByteString
  -> Either Slice16Error (ProvenanceAttestation16, B.ByteString)
buildProvenanceAttestation unitId frontendSha abiVersion ghcProfile inputs epochRoot = do
  checkLabel "unit_id" unitId
  checkLabel "ghc_profile" ghcProfile
  if abiVersion == s16MstgAbiVersion
    then Right ()
    else s16Fail "s16-abi" 0 (fromIntegral (length abiVersion)) "attestation MSTG ABI version mismatch"
  checkIdWidth "s16-provenance" frontendSha
  checkIdWidth "s16-provenance" epochRoot
  if length inputs > maxProvenanceInputs16
    then s16Fail "s16-provenance" 0 (fromIntegral (length inputs)) "attestation input closure exceeds the input bound"
    else Right ()
  mapM_ (checkIdWidth "s16-provenance") inputs
  checkStrictAscending16 inputs
  let attestation =
        ProvenanceAttestation16 unitId frontendSha abiVersion ghcProfile inputs epochRoot
  return (attestation, renderAttestation16 attestation)

-- | The attestation digest: @SHA-256@ over the canonical bytes.
-- Identical builds attest byte-identically.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
attestationDigest16 :: B.ByteString -> B.ByteString
attestationDigest16 = sha256

-- ------------------------------------------------------------ attestation parser

-- | Consume one exact literal (total: truncated or divergent input is
-- refused with its offset, so key reordering and injected whitespace
-- fail closed).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
expectLit :: String -> String -> Word64 -> Either Slice16Error (String, Word64)
expectLit lit input off = go lit input off
  where
    go [] rest pos = Right (rest, pos)
    go (_wanted : _more) [] pos =
      s16Fail "s16-provenance" pos 0 "truncated attestation bytes"
    go (wanted : more) (got : rest) pos
      | wanted == got = go more rest (pos + 1)
      | otherwise =
          s16Fail "s16-provenance" pos 1 "non-canonical attestation bytes"

-- | Numeric value of one lowercase or uppercase hex digit (total).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
hexVal :: Char -> Maybe Int
hexVal c
  | '0' <= c && c <= '9' = Just (fromEnum c - fromEnum '0')
  | 'a' <= c && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
  | 'A' <= c && c <= 'F' = Just (fromEnum c - fromEnum 'A' + 10)
  | otherwise = Nothing

-- | Consume exactly @n@ hex digits into bytes (total).
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
takeHexBytes :: Int -> String -> Word64 -> Either Slice16Error (B.ByteString, String, Word64)
takeHexBytes n input off = go n input off []
  where
    go 0 rest pos acc = Right (B.pack (reverse acc), rest, pos)
    go _need [] pos _acc =
      s16Fail "s16-provenance" pos 0 "truncated hex digest in attestation"
    go need (hi : lo : rest) pos acc = case (hexVal hi, hexVal lo) of
      (Just hiv, Just lov) ->
        go (need - 1) rest (pos + 2) (fromIntegral (hiv * 16 + lov) : acc)
      _otherwise ->
        s16Fail "s16-provenance" pos 2 "non-hex digit in attestation digest"
    go _need [_dangling] pos _acc =
      s16Fail "s16-provenance" pos 1 "odd-length hex digest in attestation"

-- | Consume one quoted label (the opening quote is consumed by the
-- caller through 'expectLit'); only canonical label characters are
-- accepted, so no escape table exists.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
takeLabelBody :: String -> Word64 -> Either Slice16Error (String, String, Word64)
takeLabelBody input off = go input off []
  where
    go [] pos _acc =
      s16Fail "s16-provenance" pos 0 "truncated attestation label"
    go (c : rest) pos acc
      | c == '"' = Right (reverse acc, rest, pos + 1)
      | isLabelChar c = go rest (pos + 1) (c : acc)
      | otherwise =
          s16Fail "s16-provenance" pos 1 "non-canonical character in attestation label"

-- | Consume the @inputs@ array body (the opening bracket is consumed by
-- the caller): either empty or a comma-separated list of quoted
-- 32-byte hex digests.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
takeInputsBody :: String -> Word64 -> Either Slice16Error ([B.ByteString], String, Word64)
takeInputsBody input off = case input of
  (']' : rest) -> Right ([], rest, off + 1)
  _otherwise -> go input off []
  where
    go text pos accRev = do
      (afterQuote, pos1) <- expectLit "\"" text pos
      (digest, afterHex, pos2) <- takeHexBytes 32 afterQuote pos1
      (afterClose, pos3) <- expectLit "\"" afterHex pos2
      case afterClose of
        -- Prepend with one final 'reverse': no per-element '(++)'
        -- (see Note [B3 PkgCas Slices Perf]).
        (',' : more) -> go more (pos3 + 1) (digest : accRev)
        (']' : more) -> Right (reverse (digest : accRev), more, pos3 + 1)
        _otherwise ->
          s16Fail "s16-provenance" pos3 1 "malformed inputs separator in attestation"

-- | Strict canonical attestation parser: the exact key order, no
-- whitespace, no trailing bytes. Key reordering, injected whitespace,
-- truncated or bad-hex bytes, and trailing garbage all fail closed.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
parseAttestationText :: String -> Either Slice16Error ProvenanceAttestation16
parseAttestationText text = do
  (r1, p1) <- expectLit "{\"epoch_root\":\"" text 0
  (epochRoot, r2, p2) <- takeHexBytes 32 r1 p1
  (r3, p3) <- expectLit "\",\"frontend_sha256\":\"" r2 p2
  (frontendSha, r4, p4) <- takeHexBytes 32 r3 p3
  (r5, p5) <- expectLit "\",\"ghc_profile\":\"" r4 p4
  (ghcProfile, r6, p6) <- takeLabelBody r5 p5
  (r7, p7) <- expectLit ",\"inputs\":[" r6 p6
  (inputs, r8, p8) <- takeInputsBody r7 p7
  (r9, p9) <- expectLit ",\"mstg_abi_version\":\"" r8 p8
  (abiVersion, r10, p10) <- takeLabelBody r9 p9
  (r11, p11) <- expectLit ",\"unit_id\":\"" r10 p10
  (unitId, r12, p12) <- takeLabelBody r11 p11
  (r13, _p13) <- expectLit "}" r12 p12
  case r13 of
    [] -> Right ()
    _trailing ->
      s16Fail "s16-provenance" p12 (fromIntegral (length r13)) "trailing garbage after attestation"
  checkLabel "unit_id" unitId
  checkLabel "ghc_profile" ghcProfile
  if abiVersion == s16MstgAbiVersion
    then Right ()
    else s16Fail "s16-abi" p8 (fromIntegral (length abiVersion)) "attestation MSTG ABI version mismatch"
  mapM_ (checkIdWidth "s16-provenance") (frontendSha : epochRoot : inputs)
  checkStrictAscending16 inputs
  return (ProvenanceAttestation16 unitId frontendSha abiVersion ghcProfile inputs epochRoot)

-- | Canonical attestation verifier: refuse overlong, empty, or
-- non-ASCII bytes, then parse the exact canonical grammar and
-- re-check every semantic constraint. A forged, reordered, or mutated
-- attestation never verifies.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
verifyProvenanceAttestation :: B.ByteString -> Either Slice16Error ProvenanceAttestation16
verifyProvenanceAttestation bytes = do
  if B.length bytes == 0
    then s16Fail "s16-provenance" 0 0 "empty attestation bytes"
    else Right ()
  if B.length bytes > maxAttestationBytes16
    then s16Fail "s16-provenance" 0 (fromIntegral (B.length bytes)) "attestation exceeds the size bound"
    else Right ()
  if all (< 128) (B.unpack bytes)
    then Right ()
    else s16Fail "s16-provenance" 0 1 "non-ASCII byte in attestation"
  parseAttestationText [toEnum (fromIntegral w) | w <- B.unpack bytes]

-- | Deterministic digest of a store: the ABI tag, the epoch, the
-- pinned root, every committed id in order, and every quarantined
-- mirror name in order (staging is never trusted, never digested).
-- Identical heal sequences digest byte-identically.
-- See Note [PkgCas Slice 16 Self-Healing Mirrors and Provenance Attestations].
storeDigest16 :: CasStore16 -> B.ByteString
storeDigest16 store =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s16AbiTag)
            <> putU64le (csEpoch store)
            <> BB.byteString (csRoot store)
            <> putU32le (fromIntegral (length (storeCommittedIds16 store)))
            <> mconcat [BB.byteString cid | cid <- storeCommittedIds16 store]
            <> putU32le (fromIntegral (length (csQuarantined store)))
            <> mconcat [BB.byteString (utf8Encode name) | name <- csQuarantined store]
        )
    )
