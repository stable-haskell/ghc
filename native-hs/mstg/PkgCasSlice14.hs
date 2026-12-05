-- SPDX-License-Identifier: Apache-2.0
-- | Slice 14: Merkle closure proof verification and offline replica sync
-- for @.pkg-cas@ chunk stores.
--
-- A package root is authenticated by a 'ClosureProof14': the full
-- transitive dependency frontier (every chunk id, name, reference set,
-- and payload bytes) plus a compact SHA-256 Merkle audit path binding
-- the root package id to the pinned epoch Merkle root. Verification
-- recomputes everything from the proven bytes and compares against a
-- locally pinned root, so no remote transport metadata is trusted.
--
-- 'syncCasReplica' drives an offline local-store replica forward: it
-- negotiates the Slice-11-style closure delta (@closure \\ have@),
-- stages the missing chunks through the Slice-13-style atomic
-- @stage -> seal -> publish@ protocol, and only then advances the
-- monotonically pinned manifest epoch (rollback and replay fail
-- closed).
--
-- Positive (+): proofs build and verify over diamond and multi-level
-- closures; audit paths authenticate the root package; delta transfer
-- is exactly the missing set; epoch syncs advance 1 -> 2 with pinned
-- roots while staging leaves no @.tmp@ residue. Negative (-): epoch
-- rollback and replay attacks, sibling-hash splice forgeries inside a
-- Merkle path, transported-root tampering, incomplete transitive
-- frontiers with missing leaf chunks, symlink\/path-traversal member
-- paths, corrupt widths, and oversized proof depths beyond
-- 'maxProofDepth14' are all refused with zero acceptances.
-- Regression: identical inputs build byte-identical proofs, digests,
-- and replica stores.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'posIn14' answers
-- proof positions from one strict 'Map.Map' rank index instead of a
-- linear scan per lookup; the closure walker already threads 'Set'
-- worklists and every store read already keys a strict 'Map.Map'.
-- Proofs, digests, transfer sets, and refusals are byte-identical.
--
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
module PkgCasSlice14
  ( Slice14Error (..)
  , s14Fail
  , s14AbiTag
  , maxProofDepth14
  , maxProofEntries14
  , Chunk14 (..)
  , chunkId14
  , mkChunk14
  , checkReplicaPath
  , checkWorker14
  , leafHash14
  , nodeHash14
  , merkleRootHashes14
  , posIn14
  , Sibling14 (..)
  , ClosureProof14 (..)
  , proofDigest14
  , buildClosureProof
  , verifyClosureProof
  , deltaTransfer14
  , CasStore14 (..)
  , stageOne14
  , sealTmp14
  , publishOne14
  , emptyStore14
  , storeCommittedIds14
  , storeStagedNames14
  , storeEpoch14
  , storeRoot14
  , SyncReport14 (..)
  , syncCasReplica
  , reportDigest14
  , storeDigest14
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import PkgCasFormat (listAt, putU32le, putU64le, renderBuilder, utf8Encode)
import PkgCasHash (sha256, toHexLower)

-- Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A chunk is a named canonical MSTG payload plus the chunk ids it
-- references; its identity is @SHA-256@ over the payload bytes alone,
-- so two stores agree on an id exactly when they agree on the bytes
-- (content-defined deduplication, as in Slices 11-13). A member path
-- is a relative @/@-separated regular-file path: absolute paths,
-- backslashes, NUL bytes, empty\/dot\/dot-dot segments, and overlong
-- names fail closed. There is no symlink entry encoding at all, so any
-- symlink-style target (absolute or parent-traversal) is refused at
-- construction, at staging, and again at proof verification before any
-- digest is trusted.
--
-- The Merkle tree ranges over the sorted transitive closure chunk ids:
-- @leafHash@ domain-separates leaves (@"mstg-pkgcas14-leaf:" <> id@)
-- from interior nodes (@nodeHash l r = SHA-256("mstg-pkgcas14-node:"
-- <> l <> r)@), odd nodes promote without a path step, and the empty
-- tree hashes a fixed empty tag (total: the prover never builds one,
-- the verifier rejects empty frontiers first). A 'ClosureProof14'
-- carries every frontier entry @(id, chunk)@ in strictly ascending id
-- order plus the audit path of the root package leaf. Verification
-- checks the depth bound first (bounding work before folding), then
-- member paths, then per-entry widths and payload digests, then strict
-- canonical order, then frontier completeness (every reference is a
-- member: an incomplete frontier with a missing leaf fails closed),
-- then root membership, then the transported root against the locally
-- pinned epoch root (tampering fails closed), then the recomputed full
-- root against the pinned root, and finally the audit-path fold from
-- the root leaf against the pinned root (a spliced sibling hash fails
-- closed here even when every entry payload is intact).
--
-- 'syncCasReplica' advances one offline replica: the worker tag is
-- validated (namespace escapes fail closed), epoch zero is refused
-- (genesis only), and the incoming epoch must strictly exceed the
-- pinned epoch (rollback and replay attacks fail closed; catch-up gaps
-- are admitted because an offline replica may skip epochs). The proof
-- is verified against the incoming pinned root, the Slice-11-style
-- delta (@closure \\ have@) selects exactly the missing chunks, each
-- missing chunk travels the Slice-13-style atomic @stage -> seal ->
-- publish@ path (hash-sealed before promotion, first-writer-wins on
-- duplicate ids), and only then do the pinned epoch and root advance
-- in one step. 'storeDigest14' covers the ABI tag, the pinned epoch
-- and root, and every committed id (never staging), so identical sync
-- sequences digest byte-identically.

-- | Attributed Slice 14 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data Slice14Error = Slice14Error
  { s14Section :: !String
  , s14Off :: !Word64
  , s14Len :: !Word64
  , s14Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
s14Fail :: String -> Word64 -> Word64 -> String -> Either Slice14Error a
s14Fail section off len reason =
  Left (Slice14Error section off len reason)

-- | ABI tag bound into every Slice 14 derivation.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
s14AbiTag :: String
s14AbiTag = "mstg-3.0/pkgcas-slice14/v1"

-- | Maximum Merkle audit-path length a verifier folds. Legitimate
-- proofs carry @ceil(log2 n)@ steps; anything longer is an oversized
-- proof and fails closed before folding.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
maxProofDepth14 :: Int
maxProofDepth14 = 32

-- | Maximum frontier entry count a verifier materializes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
maxProofEntries14 :: Int
maxProofEntries14 = 4096

-- ------------------------------------------------------------ chunk paths

-- | Split a member path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
splitReplicaSlash :: String -> [String]
splitReplicaSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate path segments (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkReplicaSegments :: [String] -> Either Slice14Error ()
checkReplicaSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s14Fail "s14-path" 0 1 "empty path segment"
    | seg == "." -> s14Fail "s14-path" 0 1 "dot path segment"
    | seg == ".." -> s14Fail "s14-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkReplicaSegments rest

-- | Maximum member-name length in UTF-8 bytes (fail closed above it).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
maxReplicaNameBytes :: Int
maxReplicaNameBytes = 256

-- | Validate a replica member path: a relative @/@-separated
-- regular-file path with no @\\@, no NUL, and no
-- empty\/dot\/dot-dot segments. There is no symlink entry encoding:
-- any symlink-style target (absolute or parent-traversal) fails closed
-- here, at staging time, and again at proof verification time.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkReplicaPath :: String -> Either Slice14Error ()
checkReplicaPath name = case name of
  [] -> s14Fail "s14-path" 0 0 "empty member path"
  (c : _)
    | c == '/' -> s14Fail "s14-path" 0 1 "absolute member path"
    | '\\' `elem` name -> s14Fail "s14-path" 0 1 "backslash in member path"
    | '\0' `elem` name -> s14Fail "s14-path" 0 1 "NUL byte in member path"
    | B.length (utf8Encode name) > maxReplicaNameBytes ->
        s14Fail "s14-path" 0 (fromIntegral (length name)) "member name too long"
    | otherwise -> checkReplicaSegments (splitReplicaSlash name)

-- | Validate a sync worker tag: a single clean path segment (no @/@),
-- never dot or dot-dot, so per-worker staging namespaces cannot escape.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkWorker14 :: String -> Either Slice14Error ()
checkWorker14 worker = case worker of
  [] -> s14Fail "s14-path" 0 0 "empty worker tag"
  _otherwise -> do
    if B.length (utf8Encode worker) > maxReplicaNameBytes
      then s14Fail "s14-path" 0 (fromIntegral (length worker)) "worker tag too long"
      else Right ()
    if '/' `elem` worker
      then s14Fail "s14-path" 0 1 "slash in worker tag"
      else
        if '\\' `elem` worker
          then s14Fail "s14-path" 0 1 "backslash in worker tag"
          else
            if '\0' `elem` worker
              then s14Fail "s14-path" 0 1 "NUL byte in worker tag"
              else
                if worker == "." || worker == ".."
                  then s14Fail "s14-path" 0 2 "dot worker tag"
                  else Right ()

-- ------------------------------------------------------------ chunks

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the canonical payload bytes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data Chunk14 = Chunk14
  { c14Name :: !String
  , c14Refs :: ![B.ByteString]
  , c14Bytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
chunkId14 :: Chunk14 -> B.ByteString
chunkId14 = sha256 . c14Bytes

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
mkChunk14 :: String -> [B.ByteString] -> B.ByteString -> Either Slice14Error Chunk14
mkChunk14 name refs payload = do
  checkReplicaPath name
  mapM_ checkRef refs
  return (Chunk14 name (sort refs) payload)
  where
    checkRef ref
      | B.length ref == 32 = Right ()
      | otherwise = s14Fail "s14-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | The deterministic @.tmp@ staging name for one worker and chunk.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
tmpName14 :: String -> Chunk14 -> String
tmpName14 worker chunk =
  "staging/" ++ worker ++ "/" ++ toHexLower (chunkId14 chunk) ++ ".tmp"

-- ------------------------------------------------------------ Merkle tree

-- | Domain tag separating leaf hashes from interior node hashes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
leafTag14 :: B.ByteString
leafTag14 = utf8Encode "mstg-pkgcas14-leaf:"

-- | Domain tag separating interior node hashes from leaf hashes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
nodeTag14 :: B.ByteString
nodeTag14 = utf8Encode "mstg-pkgcas14-node:"

-- | Domain tag for the (prover-unreachable) empty tree root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
emptyTag14 :: B.ByteString
emptyTag14 = utf8Encode "mstg-pkgcas14-empty:"

-- | The leaf hash of one closure chunk id.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
leafHash14 :: B.ByteString -> B.ByteString
leafHash14 cid = sha256 (leafTag14 `B.append` cid)

-- | The interior node hash of two child hashes.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
nodeHash14 :: B.ByteString -> B.ByteString -> B.ByteString
nodeHash14 left right = sha256 (nodeTag14 `B.append` left `B.append` right)

-- | Pair one tree level bottom-up; an odd trailing node promotes
-- unchanged (no path step is emitted for the promotion).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
pairUp14 :: [B.ByteString] -> [B.ByteString]
pairUp14 level = case level of
  [] -> []
  [_one] -> level
  (a : b : rest) -> nodeHash14 a b : pairUp14 rest

-- | The canonical Merkle root over already-hashed leaf hashes
-- (ascending chunk-id order at the leaves).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
merkleRootHashes14 :: [B.ByteString] -> B.ByteString
merkleRootHashes14 hashes = case hashes of
  [] -> sha256 emptyTag14
  [h] -> h
  _otherwise -> merkleRootHashes14 (pairUp14 hashes)

-- | One audit-path step: the sibling hash sits left or right of the
-- running accumulator.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data Sibling14
  = SiblingLeft !B.ByteString
  | SiblingRight !B.ByteString
  deriving (Eq, Show)

-- | Fold an audit path from a leaf hash to the tree root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
foldPath14 :: B.ByteString -> [Sibling14] -> B.ByteString
foldPath14 acc steps = case steps of
  [] -> acc
  (SiblingLeft sib : rest) -> foldPath14 (nodeHash14 sib acc) rest
  (SiblingRight sib : rest) -> foldPath14 (nodeHash14 acc sib) rest

-- | Look up one level hash by position (total: out-of-range is refused).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
levelAt14 :: [B.ByteString] -> Int -> Either Slice14Error B.ByteString
levelAt14 level i = case listAt level i of
  Just h -> Right h
  Nothing -> s14Fail "s14-proof" (fromIntegral (max 0 i)) 32 "audit-path level index out of range"

-- | Build the audit path of the leaf at @idx@ within @level@
-- (ascending leaf order). Odd trailing nodes promote with no step.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
auditPath14 :: [B.ByteString] -> Int -> Either Slice14Error [Sibling14]
auditPath14 level idx
  | idx < 0 = s14Fail "s14-proof" 0 1 "proof leaf index is negative"
  | idx >= n = s14Fail "s14-proof" (fromIntegral n) 1 "proof leaf index is past the frontier"
  | n <= 1 = Right []
  | even idx, idx + 1 < n = do
      sib <- levelAt14 level (idx + 1)
      rest <- auditPath14 (pairUp14 level) (idx `div` 2)
      Right (SiblingRight sib : rest)
  | even idx = auditPath14 (pairUp14 level) (idx `div` 2)
  | otherwise = do
      sib <- levelAt14 level (idx - 1)
      rest <- auditPath14 (pairUp14 level) (idx `div` 2)
      Right (SiblingLeft sib : rest)
  where
    n = length level

-- ------------------------------------------------------------ closure proofs

-- | A Merkle closure proof: the root package id, the epoch Merkle
-- root it claims, every transitive frontier entry @(id, chunk)@ in
-- strictly ascending id order, and the audit path of the root leaf.
-- The transported 'cpMerkleRoot' is untrusted metadata: the verifier
-- recomputes the root from the proven bytes and compares it against a
-- locally pinned epoch root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data ClosureProof14 = ClosureProof14
  { cpRootId :: !B.ByteString
  , cpMerkleRoot :: !B.ByteString
  , cpEntries :: ![(B.ByteString, Chunk14)]
  , cpPath :: ![Sibling14]
  } deriving (Eq, Show)

-- | Encode one audit-path step for the proof digest.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
putSibling14 :: Sibling14 -> BB.Builder
putSibling14 step = case step of
  SiblingLeft sib -> BB.word8 0x4C <> BB.byteString sib
  SiblingRight sib -> BB.word8 0x52 <> BB.byteString sib

-- | Deterministic digest of a proof: the ABI tag, the root package
-- id, the claimed Merkle root, every frontier id in order, and every
-- audit-path step. Identical proven closures digest byte-identically.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
proofDigest14 :: ClosureProof14 -> B.ByteString
proofDigest14 proof =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s14AbiTag)
            <> BB.byteString (cpRootId proof)
            <> BB.byteString (cpMerkleRoot proof)
            <> putU32le (fromIntegral (length (cpEntries proof)))
            <> mconcat [BB.byteString cid | (cid, _chunk) <- cpEntries proof]
            <> putU32le (fromIntegral (length (cpPath proof)))
            <> mconcat [putSibling14 step | step <- cpPath proof]
        )
    )

-- | The transitive closure of @want@ over one committed map, in
-- ascending id order. Fails closed on any id absent from the map
-- (a dangling chunk hash, whether in @want@ itself or reached through
-- a reference) and on corrupt interior reference widths.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
closeIds14 :: Map B.ByteString Chunk14 -> [B.ByteString] -> Either Slice14Error [B.ByteString]
closeIds14 committed want = go Set.empty want
  where
    go seen work = case work of
      [] -> Right (Set.toAscList seen)
      (cid : rest)
        | cid `Set.member` seen -> go seen rest
        | otherwise -> case Map.lookup cid committed of
            Nothing ->
              s14Fail "s14-dangle" 0 32 "dangling chunk hash: closure reference absent from store"
            Just chunk -> do
              mapM_ checkWidth (c14Refs chunk)
              go (Set.insert cid seen) (c14Refs chunk ++ rest)
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise =
          s14Fail "s14-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | Position of one id in an ascending list (total: 'Nothing' when absent).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
-- See Note [B3 PkgCas Slices Perf].
posIn14 :: [B.ByteString] -> B.ByteString -> Maybe Int
posIn14 ids target = Map.lookup target rankIx
  where
    -- One strict rank index replaces the linear positional scan;
    -- first-wins on duplicates, exactly like the linear walk.
    rankIx = Map.fromListWith (flip const) (zip ids [0 :: Int ..])

-- | Look up one committed chunk (total: absence is refused, so the
-- prover can never emit a dangling frontier entry).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
lookupCommitted14 :: Map B.ByteString Chunk14 -> B.ByteString -> Either Slice14Error Chunk14
lookupCommitted14 committed cid = case Map.lookup cid committed of
  Just chunk -> Right chunk
  Nothing ->
    s14Fail "s14-dangle" 0 32 "dangling chunk hash: closure member absent from store"

-- | Build the closure proof of one root package over a committed
-- store: the full transitive frontier plus the root audit path and
-- the canonical Merkle root. The frontier is canonical (ascending),
-- so identical closures prove byte-identically.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
buildClosureProof :: Map B.ByteString Chunk14 -> B.ByteString -> Either Slice14Error ClosureProof14
buildClosureProof committed root
  | B.length root /= 32 =
      s14Fail "s14-root" 0 (fromIntegral (B.length root)) "root package id is not a 32-byte chunk hash"
  | otherwise = do
      closure <- closeIds14 committed [root]
      if length closure > maxProofEntries14
        then s14Fail "s14-proof" 0 (fromIntegral (length closure)) "proof frontier exceeds entry bound"
        else Right ()
      chunks <- mapM (lookupCommitted14 committed) closure
      let leafHs = [leafHash14 cid | cid <- closure]
      pos <- case posIn14 closure root of
        Just i -> Right i
        Nothing ->
          s14Fail "s14-root" 0 32 "root package id absent from its own closure"
      path <- auditPath14 leafHs pos
      return
        ( ClosureProof14
            root
            (merkleRootHashes14 leafHs)
            (zip closure chunks)
            path
        )

-- | Check one frontier entry: 32-byte id, valid member path (before
-- any digest is trusted), payload digest match, 32-byte references.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkProofEntry14 :: (B.ByteString, Chunk14) -> Either Slice14Error ()
checkProofEntry14 (cid, chunk) = do
  if B.length cid /= 32
    then s14Fail "s14-proof" 0 (fromIntegral (B.length cid)) "frontier entry id is not a 32-byte chunk hash"
    else Right ()
  checkReplicaPath (c14Name chunk)
  if sha256 (c14Bytes chunk) == cid
    then Right ()
    else s14Fail "s14-digest" 0 (fromIntegral (B.length (c14Bytes chunk))) "frontier payload does not hash to its entry id"
  mapM_ checkWidth (c14Refs chunk)
  where
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise =
          s14Fail "s14-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | Check strictly ascending frontier order (canonical proofs only).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkStrictAscending14 :: [B.ByteString] -> Either Slice14Error ()
checkStrictAscending14 ids = case ids of
  [] -> Right ()
  [_one] -> Right ()
  (a : b : rest)
    | a < b -> checkStrictAscending14 (b : rest)
    | otherwise -> s14Fail "s14-order" 0 32 "frontier not in strictly ascending chunk-id order"

-- | Check every audit-path sibling hash width.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
checkSiblingWidths14 :: [Sibling14] -> Either Slice14Error ()
checkSiblingWidths14 steps = case steps of
  [] -> Right ()
  (step : rest) -> do
    let sib = case step of
          SiblingLeft h -> h
          SiblingRight h -> h
    if B.length sib == 32
      then checkSiblingWidths14 rest
      else s14Fail "s14-proof" 0 (fromIntegral (B.length sib)) "audit-path sibling is not a 32-byte hash"

-- | Verify a closure proof against a locally pinned epoch Merkle root
-- (never against transported metadata alone): depth bound, member
-- paths, payload digests, canonical order, frontier completeness,
-- root membership, transported-root match, recomputed-root match, and
-- the root audit-path fold must all hold. Returns the verified chunks
-- in ascending id order.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
verifyClosureProof :: B.ByteString -> ClosureProof14 -> Either Slice14Error [Chunk14]
verifyClosureProof expected proof = do
  if B.length expected /= 32
    then s14Fail "s14-root" 0 (fromIntegral (B.length expected)) "pinned epoch root is not a 32-byte hash"
    else Right ()
  let entries = cpEntries proof
      ids = [cid | (cid, _chunk) <- entries]
  if null entries
    then s14Fail "s14-proof" 0 0 "empty proof frontier"
    else Right ()
  if length entries > maxProofEntries14
    then s14Fail "s14-proof" 0 (fromIntegral (length entries)) "proof frontier exceeds entry bound"
    else Right ()
  if length (cpPath proof) > maxProofDepth14
    then s14Fail "s14-depth" 0 (fromIntegral (length (cpPath proof))) "proof audit path exceeds depth bound"
    else Right ()
  mapM_ checkProofEntry14 entries
  checkStrictAscending14 ids
  let idSet = Set.fromList ids
  mapM_ (checkComplete idSet) entries
  if cpRootId proof `Set.member` idSet
    then Right ()
    else s14Fail "s14-root" 0 32 "proof root package absent from the frontier"
  if B.length (cpMerkleRoot proof) /= 32
    then s14Fail "s14-root" 0 (fromIntegral (B.length (cpMerkleRoot proof))) "transported Merkle root is not a 32-byte hash"
    else Right ()
  if cpMerkleRoot proof == expected
    then Right ()
    else s14Fail "s14-merkle" 0 32 "transported Merkle root differs from the pinned epoch root"
  checkSiblingWidths14 (cpPath proof)
  let leafHs = [leafHash14 cid | cid <- ids]
  if merkleRootHashes14 leafHs == expected
    then Right ()
    else s14Fail "s14-merkle" 0 32 "recomputed Merkle root differs from the pinned epoch root"
  pos <- case posIn14 ids (cpRootId proof) of
    Just i -> Right i
    Nothing -> s14Fail "s14-root" 0 32 "proof root package absent from the frontier"
  if foldPath14 (leafHash14 (cpRootId proof)) (cpPath proof) == expected
    then Right [chunk | (_cid, chunk) <- entries]
    else s14Fail "s14-merkle" (fromIntegral pos) 32 "audit path does not authenticate the root package"
  where
    checkComplete idSet (_cid, chunk) = mapM_ (checkMember idSet) (c14Refs chunk)
    checkMember idSet ref =
      if ref `Set.member` idSet
        then Right ()
        else s14Fail "s14-frontier" 0 32 "incomplete frontier: reference has no proven leaf chunk"

-- | The Slice-11-style delta: the transitive closure of @want@ minus
-- @have@, in ascending id order. Unknown @have@ ids are ignored;
-- dangling @want@ references fail closed.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
deltaTransfer14 :: Map B.ByteString Chunk14 -> [B.ByteString] -> [B.ByteString] -> Either Slice14Error [B.ByteString]
deltaTransfer14 committed want have = do
  closure <- closeIds14 committed want
  let haveSet = Set.fromList have
  return [cid | cid <- closure, not (cid `Set.member` haveSet)]

-- ------------------------------------------------------------ replica store

-- | An offline replica: committed chunks keyed by content id,
-- uncommitted @.tmp@ staging bytes, the WAL-free generation counter,
-- and the monotonically pinned manifest epoch plus its Merkle root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data CasStore14 = CasStore14
  { cs14Committed :: !(Map B.ByteString Chunk14)
  , cs14Staging :: !(Map String B.ByteString)
  , cs14Gen :: !Word64
  , cs14Epoch :: !Word64
  , cs14Root :: !B.ByteString
  } deriving (Eq, Show)

-- | The empty genesis replica at epoch zero with the zero root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
emptyStore14 :: CasStore14
emptyStore14 = CasStore14 Map.empty Map.empty 0 0 (B.replicate 32 0)

-- | Every committed chunk id in ascending order (deterministic).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
storeCommittedIds14 :: CasStore14 -> [B.ByteString]
storeCommittedIds14 = Map.keys . cs14Committed

-- | Every staged @.tmp@ name in ascending order (deterministic).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
storeStagedNames14 :: CasStore14 -> [String]
storeStagedNames14 = Map.keys . cs14Staging

-- | The pinned manifest epoch (monotone across syncs).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
storeEpoch14 :: CasStore14 -> Word64
storeEpoch14 = cs14Epoch

-- | The pinned epoch Merkle root.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
storeRoot14 :: CasStore14 -> B.ByteString
storeRoot14 = cs14Root

-- | Stage one chunk payload under the worker's deterministic @.tmp@
-- name (concurrent workers never clobber: the worker tag namespaces
-- the name; a same-worker retry with identical bytes is idempotent).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
stageOne14 :: CasStore14 -> String -> Chunk14 -> Either Slice14Error (CasStore14, String)
stageOne14 store worker chunk = do
  checkWorker14 worker
  checkReplicaPath (c14Name chunk)
  let tmp = tmpName14 worker chunk
  case Map.lookup tmp (cs14Staging store) of
    Nothing ->
      Right (CasStore14 (cs14Committed store) (Map.insert tmp (c14Bytes chunk) (cs14Staging store)) (cs14Gen store) (cs14Epoch store) (cs14Root store), tmp)
    Just staged
      | staged == c14Bytes chunk -> Right (store, tmp)
      | otherwise ->
          s14Fail "s14-stage" 0 (fromIntegral (B.length staged)) "concurrent staging clobber: .tmp holds different bytes"

-- | Hash-verify (seal) a staged @.tmp@ file against the claimed chunk
-- id: a half-written truncated @.tmp@ hashes differently and is
-- refused here, before it can ever reach the committed map.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
sealTmp14 :: CasStore14 -> String -> B.ByteString -> Either Slice14Error ()
sealTmp14 store tmp claimed = do
  checkReplicaPath tmp
  if B.length claimed /= 32
    then s14Fail "s14-seal" 0 (fromIntegral (B.length claimed)) "seal id is not a 32-byte chunk hash"
    else case Map.lookup tmp (cs14Staging store) of
      Nothing -> s14Fail "s14-stage" 0 (fromIntegral (length tmp)) "unknown staging file"
      Just staged
        | sha256 staged == claimed -> Right ()
        | otherwise ->
            s14Fail "s14-digest" 0 (fromIntegral (B.length staged)) "staged bytes do not hash to the claimed chunk id"

-- | Atomically publish a sealed chunk: one indivisible map operation
-- drops the @.tmp@ entry and commits the bytes; an already-committed
-- id must carry byte-identical bytes (first-writer-wins).
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
publishOne14 :: CasStore14 -> String -> Chunk14 -> Either Slice14Error CasStore14
publishOne14 store tmp chunk = do
  checkReplicaPath tmp
  checkReplicaPath (c14Name chunk)
  mapM_ checkWidth (c14Refs chunk)
  staged <- case Map.lookup tmp (cs14Staging store) of
    Nothing -> s14Fail "s14-stage" 0 (fromIntegral (length tmp)) "unknown staging file"
    Just found -> Right found
  if staged == c14Bytes chunk
    then Right ()
    else s14Fail "s14-digest" 0 (fromIntegral (B.length staged)) "staged bytes differ from the sealed chunk payload"
  let cid = chunkId14 chunk
      committed = cs14Committed store
      staging = Map.delete tmp (cs14Staging store)
  case Map.lookup cid committed of
    Nothing ->
      Right (CasStore14 (Map.insert cid chunk committed) staging (cs14Gen store) (cs14Epoch store) (cs14Root store))
    Just known
      | known == chunk ->
          Right (CasStore14 committed staging (cs14Gen store) (cs14Epoch store) (cs14Root store))
      | otherwise ->
          s14Fail "s14-mismatch" 0 32 "duplicate chunk hash with different content: publisher refused"
  where
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise = s14Fail "s14-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | Stage, hash-seal, and atomically publish one chunk for one worker.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
stageSealPublish14 :: CasStore14 -> String -> Chunk14 -> Either Slice14Error CasStore14
stageSealPublish14 store worker chunk = do
  (staged, tmp) <- stageOne14 store worker chunk
  sealTmp14 staged tmp (chunkId14 chunk)
  publishOne14 staged tmp chunk

-- ------------------------------------------------------------ replica sync

-- | The sync decision record: the new pinned epoch and root, the
-- transferred chunk ids in ascending order, and the count of proven
-- chunks the replica already held.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
data SyncReport14 = SyncReport14
  { srEpoch :: !Word64
  , srRoot :: !B.ByteString
  , srTransferred :: ![B.ByteString]
  , srSkipped :: !Int
  } deriving (Eq, Show)

-- | Advance one offline replica to a new pinned manifest epoch:
-- validate the worker, refuse epoch zero (genesis only) and any
-- incoming epoch at or below the pinned epoch (rollback and replay
-- attacks fail closed; catch-up gaps are admitted), verify the Merkle
-- closure proof against the incoming root, transfer exactly the
-- Slice-11-style delta (@closure \\ have@) through the Slice-13-style
-- atomic staging path, and pin the new epoch and root in one step.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
syncCasReplica :: CasStore14 -> String -> Word64 -> B.ByteString -> ClosureProof14 -> Either Slice14Error (CasStore14, SyncReport14)
syncCasReplica store worker epoch root proof = do
  checkWorker14 worker
  if epoch == 0
    then s14Fail "s14-epoch" 0 1 "epoch zero is the genesis epoch and cannot be synced"
    else Right ()
  if epoch <= cs14Epoch store
    then s14Fail "s14-epoch" epoch 1 "epoch rollback or replay: incoming epoch must exceed the pinned epoch"
    else Right ()
  chunks <- verifyClosureProof root proof
  let haveSet = Set.fromList (Map.keys (cs14Committed store))
      fresh = [chunk | chunk <- chunks, not (chunkId14 chunk `Set.member` haveSet)]
  synced <- goFresh store fresh
  let transferred = sort [chunkId14 chunk | chunk <- fresh]
      report = SyncReport14 epoch root transferred (length chunks - length fresh)
      pinned =
        CasStore14
          (cs14Committed synced)
          (cs14Staging synced)
          (cs14Gen synced + 1)
          epoch
          root
  return (pinned, report)
  where
    goFresh current work = case work of
      [] -> Right current
      (chunk : rest) -> do
        next <- stageSealPublish14 current worker chunk
        goFresh next rest

-- | Deterministic digest of a sync report: the ABI tag, the epoch,
-- the pinned root, every transferred id, and the skip count.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
reportDigest14 :: SyncReport14 -> B.ByteString
reportDigest14 report =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s14AbiTag)
            <> putU64le (srEpoch report)
            <> BB.byteString (srRoot report)
            <> putU32le (fromIntegral (length (srTransferred report)))
            <> mconcat [BB.byteString cid | cid <- srTransferred report]
            <> putU64le (fromIntegral (srSkipped report))
        )
    )

-- | Deterministic digest of a replica: the ABI tag, the generation,
-- the pinned epoch and root, and every committed id in order.
-- Staging is excluded, so in-flight @.tmp@ activity never perturbs it.
-- See Note [PkgCas Slice 14 Merkle Closure Proofs and Offline Replica Sync].
storeDigest14 :: CasStore14 -> B.ByteString
storeDigest14 store =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s14AbiTag)
            <> putU64le (cs14Gen store)
            <> putU64le (cs14Epoch store)
            <> BB.byteString (cs14Root store)
            <> putU32le (fromIntegral (length committed))
            <> mconcat [BB.byteString cid | cid <- committed]
        )
    )
  where
    committed = storeCommittedIds14 store
