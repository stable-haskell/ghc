-- SPDX-License-Identifier: Apache-2.0
-- | Slice 13: concurrent multi-worker CAS commit staging, crash-safe
-- atomic publish, snapshot reader isolation, and crash recovery for
-- @.pkg-cas@ chunk stores.
--
-- Writers stage chunk payloads under per-worker @.tmp@ names
-- ('stageChunkTmp'), hash-verify the staged bytes ('sealChunkTmp'),
-- then atomically publish them into the committed map ('publishChunk',
-- the pure model of a POSIX @rename@: the chunk becomes visible in one
-- step, never half-written). Committed epochs advance through a WAL
-- generation sequence ('commitEpoch') that refuses rollbacks and gaps.
-- Readers pin a generation ('pinSnapshot') and observe its immutable
-- chunk set ('readSnapshot') even while writers stage or 'planCasGc13'
-- \/ 'executeCasGc13' sweep unreferenced epochs. Crash recovery
-- ('recoverCasStaging') sweeps abandoned @.tmp@ files without touching
-- committed bytes, and 'verifyCasIntegrity' re-checks every chunk
-- digest afterwards.
--
-- Positive (+): concurrent workers stage\/seal\/publish the same and
-- distinct payloads with zero clobbers and content-defined dedup; WAL
-- epochs commit in exact @+1@ sequence; a snapshot pinned at one
-- generation reads byte-identical chunks after later commits, GC, and
-- recovery; recovery sweeps exactly the abandoned @.tmp@ set while the
-- committed digest is unchanged. Negative (-): truncated @.tmp@
-- promotion, stale-reader generation races, epoch rollback downgrades
-- and gaps, @..\/@ staging filename escapes, duplicate-hash content
-- mismatches, dangling epoch roots, corrupt widths, and unknown staging
-- files are all refused with zero acceptances. Regression: identical
-- operation sequences give byte-identical store digests.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'executeCasGc13'
-- sweeps against one strict 'Set.Set' of live ids instead of a
-- linear 'elem' scan per committed chunk; the mark loop already
-- walks with 'Set' worklists and both planners already partition
-- with a live 'Set.Set'. The WAL keeps append order (store digests
-- pin it); generation lookups stay total either way. Digests,
-- snapshots, plans, and refusals are byte-identical.
--
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
module PkgCasSlice13
  ( Slice13Error (..)
  , s13Fail
  , s13AbiTag
  , Chunk13 (..)
  , chunkId13
  , mkChunk13
  , checkStageName
  , checkWorker
  , tmpNameFor
  , CasStore13 (..)
  , emptyCasStore
  , storeCommittedIds
  , storeStagedNames
  , storeGeneration
  , storeWalGens
  , stageChunkTmp
  , sealChunkTmp
  , publishChunk
  , commitEpoch
  , Snapshot13 (..)
  , pinSnapshot
  , readSnapshot
  , GcPlan13 (..)
  , planCasGc13
  , executeCasGc13
  , gcPlanDigest13
  , recoverCasStaging
  , verifyCasIntegrity
  , casDigest
  , walDigest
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

-- Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A chunk is a named canonical MSTG payload plus the chunk ids it
-- references; its identity is @SHA-256@ over the payload bytes alone,
-- so concurrent workers agree on an id exactly when they agree on the
-- bytes (content-defined deduplication, as in Slice 12). Staging is a
-- separate namespace: 'stageChunkTmp' writes the payload bytes under
-- @"staging/<worker>/<hexId>.tmp"@, so two workers can never clobber
-- each other's bytes (the worker tag is part of the name) and a retry
-- by the same worker is idempotent. 'sealChunkTmp' re-hashes the
-- staged bytes against the claimed id, so a half-written (truncated)
-- @.tmp@ can never be promoted. 'publishChunk' is the atomic-rename
-- step: it moves the verified bytes into the committed map in one
-- indivisible map operation and drops the @.tmp@ entry; when the id is
-- already committed the stored chunk must be byte-identical, otherwise
-- the second publisher is refused (first-writer-wins, duplicate-hash
-- content mismatches never overwrite live bytes).
--
-- Committed epochs advance through a write-ahead generation sequence:
-- 'commitEpoch' accepts exactly @current + 1@ (rollbacks and gaps fail
-- closed) and records the sorted epoch chunk set in the WAL. Readers
-- pin a committed generation ('pinSnapshot'); 'readSnapshot'
-- re-validates the token against its WAL entry and then resolves the
-- pinned ids against the committed map, so a reader observes the
-- immutable epoch contents even while concurrent writers stage new
-- chunks or GC compacts unreferenced epochs, while forged tokens fail
-- closed. 'planCasGc13' marks the
-- closure of the pinned snapshot sets plus any extra roots (visited
-- set: reference cycles terminate; dangling interior references fail
-- closed) and 'executeCasGc13' restricts the committed map to the live
-- set without touching staging, the WAL, or the generation counter.
-- 'recoverCasStaging' drops every @.tmp@ entry after a crash (sweeping
-- exactly the abandoned staging set) and 'verifyCasIntegrity'
-- re-hashes every committed chunk, so post-recovery reads are proven
-- intact. 'casDigest' covers the generation, the committed ids, and
-- the WAL (never staging), so recovery and concurrent staging leave it
-- unchanged: identical operation sequences digest byte-identically.

-- | Attributed Slice 13 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
data Slice13Error = Slice13Error
  { s13Section :: !String
  , s13Off :: !Word64
  , s13Len :: !Word64
  , s13Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
s13Fail :: String -> Word64 -> Word64 -> String -> Either Slice13Error a
s13Fail section off len reason =
  Left (Slice13Error section off len reason)

-- | ABI tag bound into every Slice 13 derivation.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
s13AbiTag :: String
s13AbiTag = "mstg-3.0/pkgcas-slice13/v1"

-- | Maximum member-name \/ worker-tag length in UTF-8 bytes.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
maxStageNameBytes :: Int
maxStageNameBytes = 256

-- | Lift a UTF-8 length check failure without losing attribution.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
checkUtf8Bound :: String -> String -> Either Slice13Error ()
checkUtf8Bound section name =
  if B.length (utf8Encode name) > maxStageNameBytes
    then s13Fail section 0 (fromIntegral (length name)) "staging name too long"
    else Right ()

-- ------------------------------------------------------------ chunk paths

-- | Split a staging path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
splitStageSlash :: String -> [String]
splitStageSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate path segments (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
checkStageSegments :: [String] -> Either Slice13Error ()
checkStageSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s13Fail "s13-path" 0 1 "empty path segment"
    | seg == "." -> s13Fail "s13-path" 0 1 "dot path segment"
    | seg == ".." -> s13Fail "s13-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkStageSegments rest

-- | Validate a chunk member path: relative, @/@-separated, no @\\@,
-- no NUL, no empty\/dot\/dot-dot segments, at most 256 UTF-8 bytes.
-- @..\/..\/..@ and absolute paths fail closed here, at stage time,
-- and again at publish time.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
checkStageName :: String -> Either Slice13Error ()
checkStageName name = case name of
  [] -> s13Fail "s13-path" 0 0 "empty staging path"
  (c : _)
    | c == '/' -> s13Fail "s13-path" 0 1 "absolute staging path"
    | '\\' `elem` name -> s13Fail "s13-path" 0 1 "backslash in staging path"
    | '\0' `elem` name -> s13Fail "s13-path" 0 1 "NUL byte in staging path"
    | otherwise -> do
        checkUtf8Bound "s13-path" name
        checkStageSegments (splitStageSlash name)

-- | Validate a worker tag: a single clean path segment (no @/@, never
-- dot or dot-dot), so per-worker staging namespaces cannot escape.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
checkWorker :: String -> Either Slice13Error ()
checkWorker worker = case worker of
  [] -> s13Fail "s13-path" 0 0 "empty worker tag"
  _otherwise -> do
    checkUtf8Bound "s13-path" worker
    if '/' `elem` worker
      then s13Fail "s13-path" 0 1 "slash in worker tag"
      else
        if '\\' `elem` worker
          then s13Fail "s13-path" 0 1 "backslash in worker tag"
          else
            if '\0' `elem` worker
              then s13Fail "s13-path" 0 1 "NUL byte in worker tag"
              else
                if worker == "." || worker == ".."
                  then s13Fail "s13-path" 0 2 "dot worker tag"
                  else Right ()

-- ------------------------------------------------------------ chunks

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the canonical payload bytes.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
data Chunk13 = Chunk13
  { c13Name :: !String
  , c13Refs :: ![B.ByteString]
  , c13Bytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
chunkId13 :: Chunk13 -> B.ByteString
chunkId13 = sha256 . c13Bytes

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
mkChunk13 :: String -> [B.ByteString] -> B.ByteString -> Either Slice13Error Chunk13
mkChunk13 name refs payload = do
  checkStageName name
  mapM_ checkRef refs
  return (Chunk13 name (sort refs) payload)
  where
    checkRef ref
      | B.length ref == 32 = Right ()
      | otherwise = s13Fail "s13-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | The deterministic @.tmp@ staging name for one worker and chunk:
-- @"staging/<worker>/<hexId>.tmp"@. The worker tag namespaces
-- concurrent writers apart; the content hash makes retries idempotent.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
tmpNameFor :: String -> Chunk13 -> String
tmpNameFor worker chunk =
  "staging/" ++ worker ++ "/" ++ toHexLower (chunkId13 chunk) ++ ".tmp"

-- ------------------------------------------------------------ store

-- | The CAS store: committed chunks keyed by content id, uncommitted
-- @.tmp@ staging bytes keyed by staging name, the WAL generation
-- sequence, and the current generation counter.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
data CasStore13 = CasStore13
  { csCommitted :: !(Map B.ByteString Chunk13)
  , csStaging :: !(Map String B.ByteString)
  , csWal :: ![(Word64, [B.ByteString])]
  , csGen :: !Word64
  } deriving (Eq, Show)

-- | The empty store at generation zero (genesis, no epochs).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
emptyCasStore :: CasStore13
emptyCasStore = CasStore13 Map.empty Map.empty [] 0

-- | Every committed chunk id in ascending order (deterministic).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
storeCommittedIds :: CasStore13 -> [B.ByteString]
storeCommittedIds = Map.keys . csCommitted

-- | Every staged @.tmp@ name in ascending order (deterministic).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
storeStagedNames :: CasStore13 -> [String]
storeStagedNames = Map.keys . csStaging

-- | The current committed generation.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
storeGeneration :: CasStore13 -> Word64
storeGeneration = csGen

-- | Every committed WAL generation in order (deterministic).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
storeWalGens :: CasStore13 -> [Word64]
storeWalGens store = [g | (g, _ids) <- csWal store]

-- ------------------------------------------------------------ staging protocol

-- | Stage one chunk's payload bytes under the worker's deterministic
-- @.tmp@ name. Concurrent workers never clobber each other (the worker
-- tag namespaces the name); a same-worker retry with identical bytes
-- is idempotent. Fail-closed on worker\/path escapes.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
stageChunkTmp :: CasStore13 -> String -> Chunk13 -> Either Slice13Error (CasStore13, String)
stageChunkTmp store worker chunk = do
  checkWorker worker
  checkStageName (c13Name chunk)
  let tmp = tmpNameFor worker chunk
  case Map.lookup tmp (csStaging store) of
    Nothing ->
      Right (CasStore13 (csCommitted store) (Map.insert tmp (c13Bytes chunk) (csStaging store)) (csWal store) (csGen store), tmp)
    Just staged
      | staged == c13Bytes chunk -> Right (store, tmp)
      | otherwise ->
          s13Fail "s13-stage" 0 (fromIntegral (B.length staged)) "concurrent staging clobber: .tmp holds different bytes"

-- | Hash-verify (seal) a staged @.tmp@ file against the claimed chunk
-- id. A half-written truncated @.tmp@ hashes differently and is
-- refused here, before it can ever reach the committed map.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
sealChunkTmp :: CasStore13 -> String -> B.ByteString -> Either Slice13Error ()
sealChunkTmp store tmp claimed = do
  checkStageName tmp
  if B.length claimed /= 32
    then s13Fail "s13-seal" 0 (fromIntegral (B.length claimed)) "seal id is not a 32-byte chunk hash"
    else case Map.lookup tmp (csStaging store) of
      Nothing -> s13Fail "s13-stage" 0 (fromIntegral (length tmp)) "unknown staging file"
      Just staged
        | sha256 staged == claimed -> Right ()
        | otherwise ->
            s13Fail "s13-digest" 0 (fromIntegral (B.length staged)) "staged bytes do not hash to the claimed chunk id"

-- | Atomically publish a sealed chunk: the staged bytes must equal the
-- chunk payload (the pure model of a POSIX @rename@: one indivisible
-- step, never a half-visible chunk), the @.tmp@ entry is dropped, and
-- an already-committed id must carry byte-identical bytes
-- (first-writer-wins; duplicate-hash content mismatches fail closed).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
publishChunk :: CasStore13 -> String -> Chunk13 -> Either Slice13Error CasStore13
publishChunk store tmp chunk = do
  checkStageName tmp
  checkStageName (c13Name chunk)
  mapM_ checkWidth (c13Refs chunk)
  staged <- case Map.lookup tmp (csStaging store) of
    Nothing -> s13Fail "s13-stage" 0 (fromIntegral (length tmp)) "unknown staging file"
    Just found -> Right found
  if staged == c13Bytes chunk
    then Right ()
    else s13Fail "s13-digest" 0 (fromIntegral (B.length staged)) "staged bytes differ from the sealed chunk payload"
  let cid = chunkId13 chunk
      committed = csCommitted store
      staging = Map.delete tmp (csStaging store)
  case Map.lookup cid committed of
    Nothing ->
      Right (CasStore13 (Map.insert cid chunk committed) staging (csWal store) (csGen store))
    Just known
      | known == chunk ->
          Right (CasStore13 committed staging (csWal store) (csGen store))
      | otherwise ->
          s13Fail "s13-mismatch" 0 32 "duplicate chunk hash with different content: concurrent publisher refused"
  where
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise = s13Fail "s13-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- ------------------------------------------------------------ WAL epochs

-- | Commit one epoch: the generation must advance by exactly one
-- (rollbacks and gaps fail closed), every id must be a 32-byte
-- committed chunk (dangling epoch roots fail closed), and the sorted
-- epoch set is appended to the WAL.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
commitEpoch :: CasStore13 -> Word64 -> [B.ByteString] -> Either Slice13Error CasStore13
commitEpoch store gen ids = do
  let next = csGen store + 1
  if next == 0
    then s13Fail "s13-epoch" gen 1 "epoch generation counter exhausted"
    else
      if gen == next
        then Right ()
        else s13Fail "s13-epoch" gen 1 "epoch generation must advance by exactly one"
  mapM_ checkRoot ids
  let ordered = sort ids
  Right (CasStore13 (csCommitted store) (csStaging store) (csWal store ++ [(gen, ordered)]) gen)
  where
    checkRoot root
      | B.length root /= 32 =
          s13Fail "s13-root" 0 (fromIntegral (B.length root)) "corrupt epoch root set: reference is not a 32-byte chunk hash"
      | otherwise = case Map.lookup root (csCommitted store) of
          Just _known -> Right ()
          Nothing -> s13Fail "s13-root" 0 32 "dangling epoch root: chunk not yet published"

-- | Look up one WAL generation (total: explicit recursion, no partials).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
lookupWal :: Word64 -> [(Word64, [B.ByteString])] -> Maybe [B.ByteString]
lookupWal _target [] = Nothing
lookupWal target ((g, ids) : rest) =
  if g == target then Just ids else lookupWal target rest

-- ------------------------------------------------------------ snapshots

-- | A pinned generation snapshot: the generation plus its immutable
-- epoch chunk set, in ascending order.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
data Snapshot13 = Snapshot13
  { snapGen :: !Word64
  , snapIds :: ![B.ByteString]
  } deriving (Eq, Show)

-- | Pin a generation for isolated reading. Generation zero is the
-- empty genesis snapshot; any other generation must be a committed WAL
-- entry, otherwise the reader holds a stale or future generation and
-- is refused (the stale-reader commit race fails closed here).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
pinSnapshot :: CasStore13 -> Word64 -> Either Slice13Error Snapshot13
pinSnapshot store gen
  | gen == 0 = Right (Snapshot13 0 [])
  | otherwise = case lookupWal gen (csWal store) of
      Just ids -> Right (Snapshot13 gen ids)
      Nothing ->
        s13Fail "s13-stale" gen 32 "unknown or future generation: reader generation not yet committed"

-- | Resolve a pinned snapshot against the committed map. The token
-- itself is validated first: generation zero must carry the empty
-- genesis set and any other generation must match its committed WAL
-- entry exactly (a forged or torn token carrying a future generation
-- or a non-WAL id set fails closed as a stale reader, even when every
-- named id happens to be committed). Every pinned id must then still
-- be committed (GC retains pinned sets, so a missing id means the
-- snapshot raced a compaction it was not protected from and fails
-- closed). Returned chunks are byte-identical to the committed bytes
-- at any later generation.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
readSnapshot :: CasStore13 -> Snapshot13 -> Either Slice13Error [Chunk13]
readSnapshot store snap = do
  pinnedIds <- case snapGen snap of
    0 ->
      if null (snapIds snap)
        then Right []
        else s13Fail "s13-stale" 0 32 "nonempty genesis snapshot"
    gen -> case lookupWal gen (csWal store) of
      Nothing ->
        s13Fail "s13-stale" gen 32 "snapshot generation absent from the committed WAL"
      Just walIds
        | walIds == snapIds snap -> Right walIds
        | otherwise ->
            s13Fail "s13-stale" gen 32 "snapshot epoch set differs from the committed WAL entry"
  mapM lookupOne pinnedIds
  where
    lookupOne cid = case Map.lookup cid (csCommitted store) of
      Just chunk -> Right chunk
      Nothing ->
        s13Fail "s13-stale" (snapGen snap) 32 "pinned snapshot chunk absent from the committed map"

-- ------------------------------------------------------------ GC over pins

-- | A GC decision: the live ids reachable from the pinned snapshots
-- plus extra roots, and the garbage ids eligible for reclamation, both
-- ascending.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
data GcPlan13 = GcPlan13
  { g13Live :: ![B.ByteString]
  , g13Garbage :: ![B.ByteString]
  } deriving (Eq, Show)

-- | Validate one GC root: 32-byte widths only; unknown ids are
-- dangling manifest hashes and fail closed.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
checkGcRoot :: CasStore13 -> B.ByteString -> Either Slice13Error ()
checkGcRoot store root
  | B.length root /= 32 =
      s13Fail "s13-root" 0 (fromIntegral (B.length root)) "corrupt GC root set: reference is not a 32-byte chunk hash"
  | otherwise = case Map.lookup root (csCommitted store) of
      Just _known -> Right ()
      Nothing -> s13Fail "s13-root" 0 32 "dangling root manifest hash"

-- | Mark the transitive closure of the seed set over the chunk
-- reference graph. The visited set terminates reference cycles;
-- dangling or corrupt interior references fail closed instead of
-- being silently dropped.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
markLive13 :: CasStore13 -> [B.ByteString] -> Either Slice13Error [B.ByteString]
markLive13 store seeds = go Set.empty seeds
  where
    go seen work = case work of
      [] -> Right (Set.toAscList seen)
      (cid : rest)
        | cid `Set.member` seen -> go seen rest
        | otherwise -> case Map.lookup cid (csCommitted store) of
            Nothing ->
              s13Fail "s13-gc" 0 32 "dangling interior reference during GC mark"
            Just chunk -> do
              mapM_ checkWidth (c13Refs chunk)
              go (Set.insert cid seen) (c13Refs chunk ++ rest)
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise =
          s13Fail "s13-gc" 0 (fromIntegral (B.length ref)) "corrupt interior reference width during GC mark"

-- | Plan a mark-and-sweep collection over the union of every pinned
-- snapshot set plus the extra roots. Pinned epochs stay live even
-- while concurrent writers advance the generation; everything else
-- unreferenced is garbage. Staging is never marked: @.tmp@ files are
-- invisible to the collector.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
planCasGc13 :: CasStore13 -> [Snapshot13] -> [B.ByteString] -> Either Slice13Error GcPlan13
planCasGc13 store snaps roots = do
  let pinned = sort (concatMap snapIds snaps)
  mapM_ (checkGcRoot store) pinned
  mapM_ (checkGcRoot store) roots
  live <- markLive13 store (Set.toAscList (Set.fromList (pinned ++ roots)))
  let liveSet = Set.fromList live
      garbage = [cid | cid <- storeCommittedIds store, not (cid `Set.member` liveSet)]
  return (GcPlan13 live garbage)

-- | Execute a GC plan: sweep every garbage chunk. Live chunks keep
-- their exact bytes; staging, the WAL, and the generation counter are
-- untouched (a snapshot pinned across the sweep still resolves).
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
executeCasGc13 :: CasStore13 -> GcPlan13 -> CasStore13
executeCasGc13 store plan =
  CasStore13
    (Map.filterWithKey (\cid _chunk -> cid `Set.member` liveSet) (csCommitted store))
    (csStaging store)
    (csWal store)
    (csGen store)
  where
    -- One strict 'Set.Set' build replaces the per-chunk linear 'elem'
    -- scan over the live set (see Note [B3 PkgCas Slices Perf]).
    liveSet = Set.fromList (g13Live plan)

-- | Deterministic digest of a GC plan: live count, live ids, garbage
-- count, garbage ids, all in ascending order.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
gcPlanDigest13 :: GcPlan13 -> B.ByteString
gcPlanDigest13 plan =
  sha256
    ( renderBuilder
        ( putU32le (fromIntegral (length (g13Live plan)))
            <> mconcat [BB.byteString cid | cid <- g13Live plan]
            <> putU32le (fromIntegral (length (g13Garbage plan)))
            <> mconcat [BB.byteString cid | cid <- g13Garbage plan]
        )
    )

-- ------------------------------------------------------------ recovery

-- | Sweep every abandoned @.tmp@ staging file after a crash. The
-- committed map, the WAL, and the generation counter pass through
-- untouched; the swept names are reported in ascending order.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
recoverCasStaging :: CasStore13 -> (CasStore13, [String])
recoverCasStaging store =
  ( CasStore13 (csCommitted store) Map.empty (csWal store) (csGen store)
  , storeStagedNames store
  )

-- | Re-hash every committed chunk against its content id. Returns the
-- number of verified chunks; any mismatch (a torn publish, which the
-- atomic protocol prevents, or post-crash corruption) fails closed.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
verifyCasIntegrity :: CasStore13 -> Either Slice13Error Int
verifyCasIntegrity store = go (Map.toAscList (csCommitted store)) 0
  where
    go [] verified = Right verified
    go ((cid, chunk) : rest) verified =
      if sha256 (c13Bytes chunk) == cid
        then go rest (verified + 1)
        else s13Fail "s13-digest" 0 32 "committed chunk digest mismatch"

-- ------------------------------------------------------------ digests

-- | Deterministic digest of the committed state: the ABI tag, the
-- generation, every committed id, and every WAL entry, all in order.
-- Staging is deliberately excluded: concurrent @.tmp@ activity and
-- crash recovery never perturb it.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
casDigest :: CasStore13 -> B.ByteString
casDigest store =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s13AbiTag)
            <> putU64le (csGen store)
            <> putU32le (fromIntegral (length committed))
            <> mconcat [BB.byteString cid | cid <- committed]
            <> mconcat
              [ putU64le g
                  <> putU32le (fromIntegral (length ids))
                  <> mconcat [BB.byteString cid | cid <- ids]
              | (g, ids) <- csWal store
              ]
        )
    )
  where
    committed = storeCommittedIds store

-- | Deterministic digest of the WAL generation sequence alone.
-- See Note [PkgCas Slice 13 Concurrent Staging and Snapshot Isolation].
walDigest :: CasStore13 -> B.ByteString
walDigest store =
  sha256
    ( renderBuilder
        ( putU32le (fromIntegral (length (csWal store)))
            <> mconcat
              [ putU64le g <> BB.byteString (utf8Encode s13AbiTag)
                  <> mconcat [BB.byteString cid | cid <- ids]
              | (g, ids) <- csWal store
              ]
        )
    )
