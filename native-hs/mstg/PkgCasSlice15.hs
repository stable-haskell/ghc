-- SPDX-License-Identifier: Apache-2.0
-- | Slice 15: remote CAS batch delta index (compact Bloom missing-object
-- filter with exact confirmation), signed epoch-stamped GC mark-sweep and
-- tombstone compaction, and an invariant audit check for @.pkg-cas@
-- chunk stores.
--
-- A local cache carries the Bloom pre-screen of the chunk ids it holds
-- ('buildLocalFilter'); the remote index answers with the batch delta in
-- one round trip ('splitMissingBatch15' for the filter-only answer,
-- 'negotiateMissingBatch' for the exact confirmed answer). The Bloom
-- layer may yield false positives (an id reported as present that the
-- cache does not hold) but never false negatives: every id the filter
-- reports absent is definitely missing, and the exact confirmation step
-- resolves every uncertain id against the canonical have-set, so a live
-- closure dependency is NEVER omitted from the negotiated missing set.
--
-- Garbage collection traces the reachable package closures from the
-- pinned root generations plus the active worker staging-lease locks
-- (the Slice-13 lease shape: one worker tag pins the ids it is
-- staging), retains every active root, reclaims unreferenced dead
-- objects deterministically, and advances the epoch Merkle root
-- ('merkleRootIds15', the Slice-14 root shape over ascending ids with
-- Slice-15 domain separation) atomically with the sweep. Every
-- reclaimed id carries a signed epoch-stamped tombstone
-- ('Tombstone15'): @SHA-256("mstg-pkgcas15-tomb:" <> epoch <> preRoot
-- <> id)@, so a tombstone is bound to the exact epoch root it was
-- planned against and cannot be replayed or forged over a live root.
--
-- Positive (+): filter negotiation returns exactly the missing ids with
-- zero false negatives while false positives stay bounded; GC retains
-- pinned and leased roots byte-identically, reclaims exactly the dead
-- set, advances the epoch by one with a recomputed root, and the audit
-- ('auditStore15') re-verifies hashes, roots, leases, and tombstones.
-- Negative (-): corrupt id widths, oversized batch counts, truncated or
-- overlong filter serializations, forged tombstone signatures,
-- tombstones over live roots, epoch regressions and replays, stale
-- worker-lease digests (lease bypass), torn pre-roots, dangling roots
-- and interior references, cyclic graphs (which terminate via the
-- visited set rather than hanging), and member-path escapes are all
-- refused with zero acceptances. Regression: identical filter builds,
-- negotiations, and GC sequences digest byte-identically.
--
-- This slice reuses the Slice-11 closure-delta shape, the Slice-13
-- atomic staging-lease semantics, and the Slice-14 Merkle root shape by
-- contract reference; it does not re-implement the staging protocol or
-- the Merkle proof verifier. Chunk identity (@SHA-256@ over canonical
-- payload bytes), ascending canonical id order, and monotone epochs are
-- shared invariants.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: bit-byte packing
-- folds with a strict accumulator instead of a lazy left fold
-- (constant stack over large filters); the batch negotiator already
-- confirms against one strict have-'Set.Set' in a single pass, the
-- mark loop already walks with 'Set' worklists, and compaction
-- sweeps against the re-derived live 'Set.Set'. Negotiation sets,
-- digests, plans, and refusals are byte-identical.
--
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
module PkgCasSlice15
  ( Slice15Error (..)
  , s15Fail
  , s15AbiTag
  , maxMemberBytes15
  , maxBatchEntries15
  , maxFilterBits15
  , bloomFuncs15
  , bloomBitsPerEntry15
  , checkMemberPath15
  , checkWorker15
  , Chunk15 (..)
  , chunkId15
  , mkChunk15
  , BloomFilter15 (..)
  , LocalFilter15 (..)
  , buildLocalFilter
  , probeFilter15
  , encodeFilter15
  , decodeFilter15
  , splitMissingBatch15
  , MissingReport15 (..)
  , negotiateMissingBatch
  , filterDigest15
  , leafHash15
  , nodeHash15
  , merkleRootIds15
  , Lease15 (..)
  , Tombstone15 (..)
  , CasStore15 (..)
  , emptyStore15
  , storeCommittedIds15
  , storeLeaseWorkers15
  , storeEpoch15
  , storeRoot15
  , insertChunk15
  , grantLease15
  , dropLease15
  , leaseDigest15
  , commitEpoch15
  , tombSig15
  , GcPlan15 (..)
  , planGcCompaction
  , applyCompaction
  , gcPlanDigest15
  , storeDigest15
  , auditStore15
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits (setBit, testBit)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import PkgCasFormat (putU32le, putU64le, renderBuilder, utf8Encode)
import PkgCasHash (sha256)

-- Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A chunk is a named canonical MSTG payload plus the chunk ids it
-- references; its identity is @SHA-256@ over the payload bytes alone,
-- so two stores agree on an id exactly when they agree on the bytes
-- (content-defined deduplication, as in Slices 11-14). A member path is
-- a relative @/@-separated regular-file path: absolute paths,
-- backslashes, NUL bytes, empty\/dot\/dot-dot segments, and overlong
-- names fail closed; a worker tag is a single clean segment, so
-- per-worker lease namespaces cannot escape.
--
-- Remote batch negotiation centers on 'LocalFilter15': the canonical
-- ascending have-set plus its Bloom pre-screen. The bit-vector size is
-- a pure function of the have-set size (@max 64 (16 * n)@ bits rounded
-- up to a byte, capped by 'maxFilterBits15'), with a fixed @k = 7@
-- hash family @SHA-256("mstg-pkgcas15-bloom:" <> i <> id)@, so
-- identical have-sets build byte-identical filters. The remote index
-- answers with 'splitMissingBatch15': ids the filter reports absent
-- are definitely missing (a Bloom filter has no false negatives by
-- construction), while ids the filter reports present are uncertain
-- (possible false positives). 'negotiateMissingBatch' confirms every
-- uncertain id against the exact canonical have-set, so the final
-- missing set is exactly @batch \\ have@: zero false negatives, with
-- the false-positive count reported for observability. One filter
-- upload plus one delta download is the whole negotiation (a single
-- round trip); oversized batches, corrupt widths, and malformed filter
-- serializations fail closed before any probing happens.
--
-- Garbage collection is mark-sweep with signed tombstones. The seeds
-- are the caller-supplied pinned root generations plus every active
-- worker staging lease in the store (the Slice-13 lease shape: a
-- worker tag pins the ids it is staging, so in-flight staged chunks
-- are live by definition). The mark is a visited-set traversal, so
-- reference cycles terminate; dangling or corrupt interior references
-- fail closed instead of being silently dropped. 'planGcCompaction'
-- records the store epoch, the lease digest, the seed roots, the
-- pre-compaction epoch root, the live and garbage sets, and one
-- tombstone per garbage id binding @(epoch, preRoot, id)@ under the
-- tomb domain tag. 'applyCompaction' re-checks all five in order --
-- plan epoch equals store epoch (regression and replay fail closed),
-- lease digest equals the current lease digest (worker-lease bypass
-- and stale plans fail closed), pre-root equals the current root (torn
-- plans fail closed), the re-derived mark equals the planned live set,
-- and the garbage set is exactly @committed \\ live@ -- then verifies
-- every tombstone signature, refuses any tombstone over a live id,
-- sweeps the garbage, appends the tomb log, advances the epoch by
-- exactly one, and recomputes the epoch Merkle root over the
-- surviving ascending ids in the same step (atomic: the root always
-- describes exactly the committed set). 'auditStore15' re-verifies the
-- whole invariant afterwards: every payload hash, the root
-- recomputation, lease containment, tombstone disjointness from the
-- live set, and tomb epoch bounds.

-- | Attributed Slice 15 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data Slice15Error = Slice15Error
  { s15Section :: !String
  , s15Off :: !Word64
  , s15Len :: !Word64
  , s15Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
s15Fail :: String -> Word64 -> Word64 -> String -> Either Slice15Error a
s15Fail section off len reason =
  Left (Slice15Error section off len reason)

-- | ABI tag bound into every Slice 15 derivation.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
s15AbiTag :: String
s15AbiTag = "mstg-3.0/pkgcas-slice15/v1"

-- | Maximum member-name \/ worker-tag length in UTF-8 bytes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
maxMemberBytes15 :: Int
maxMemberBytes15 = 256

-- | Maximum entry count of any negotiated batch, have-set, lease set,
-- tombstone plan, or decoded filter count. Bounds work before folding.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
maxBatchEntries15 :: Int
maxBatchEntries15 = 4096

-- | Maximum Bloom bit-vector size in bits (128 KiB). Caps decode work.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
maxFilterBits15 :: Int
maxFilterBits15 = 1048576

-- | Fixed Bloom hash-family size. Deterministic across builds.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bloomFuncs15 :: Int
bloomFuncs15 = 7

-- | Bloom bits allocated per have-set entry (minimum 64 bits total).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bloomBitsPerEntry15 :: Int
bloomBitsPerEntry15 = 16

-- ------------------------------------------------------------ member paths

-- | Split a member path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
splitMemberSlash :: String -> [String]
splitMemberSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate path segments (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkMemberSegments :: [String] -> Either Slice15Error ()
checkMemberSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s15Fail "s15-path" 0 1 "empty path segment"
    | seg == "." -> s15Fail "s15-path" 0 1 "dot path segment"
    | seg == ".." -> s15Fail "s15-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkMemberSegments rest

-- | Validate a member path: a relative @/@-separated regular-file path
-- with no @\\@, no NUL, and no empty\/dot\/dot-dot segments.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkMemberPath15 :: String -> Either Slice15Error ()
checkMemberPath15 name = case name of
  [] -> s15Fail "s15-path" 0 0 "empty member path"
  (c : _)
    | c == '/' -> s15Fail "s15-path" 0 1 "absolute member path"
    | '\\' `elem` name -> s15Fail "s15-path" 0 1 "backslash in member path"
    | '\0' `elem` name -> s15Fail "s15-path" 0 1 "NUL byte in member path"
    | B.length (utf8Encode name) > maxMemberBytes15 ->
        s15Fail "s15-path" 0 (fromIntegral (length name)) "member name too long"
    | otherwise -> checkMemberSegments (splitMemberSlash name)

-- | Validate a worker tag: a single clean path segment (no @/@), never
-- dot or dot-dot, so per-worker lease namespaces cannot escape.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkWorker15 :: String -> Either Slice15Error ()
checkWorker15 worker = case worker of
  [] -> s15Fail "s15-path" 0 0 "empty worker tag"
  _otherwise -> do
    if B.length (utf8Encode worker) > maxMemberBytes15
      then s15Fail "s15-path" 0 (fromIntegral (length worker)) "worker tag too long"
      else Right ()
    if '/' `elem` worker
      then s15Fail "s15-path" 0 1 "slash in worker tag"
      else
        if '\\' `elem` worker
          then s15Fail "s15-path" 0 1 "backslash in worker tag"
          else
            if '\0' `elem` worker
              then s15Fail "s15-path" 0 1 "NUL byte in worker tag"
              else
                if worker == "." || worker == ".."
                  then s15Fail "s15-path" 0 2 "dot worker tag"
                  else Right ()

-- ------------------------------------------------------------ chunks

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the canonical payload bytes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data Chunk15 = Chunk15
  { c15Name :: !String
  , c15Refs :: ![B.ByteString]
  , c15Bytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
chunkId15 :: Chunk15 -> B.ByteString
chunkId15 = sha256 . c15Bytes

-- | Check one 32-byte chunk-hash width (total).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkIdWidth :: String -> B.ByteString -> Either Slice15Error ()
checkIdWidth section cid
  | B.length cid == 32 = Right ()
  | otherwise =
      s15Fail section 0 (fromIntegral (B.length cid)) "reference is not a 32-byte chunk hash"

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
mkChunk15 :: String -> [B.ByteString] -> B.ByteString -> Either Slice15Error Chunk15
mkChunk15 name refs payload = do
  checkMemberPath15 name
  mapM_ (checkIdWidth "s15-ref") refs
  return (Chunk15 name (sort refs) payload)

-- ------------------------------------------------------------ Bloom batch index

-- | A Bloom pre-screen: a bit vector plus its hash-family size. The
-- bit count is always @8 * B.length bfBits@ (never zero for a built
-- or decoded filter).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data BloomFilter15 = BloomFilter15
  { bfBits :: !B.ByteString
  , bfFuncs :: !Int
  } deriving (Eq, Show)

-- | A local negotiator: the canonical ascending have-set plus its
-- Bloom pre-screen. The have-set is the exact confirmation oracle;
-- the filter is the compact over-the-wire index.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data LocalFilter15 = LocalFilter15
  { lfHave :: ![B.ByteString]
  , lfBloom :: !BloomFilter15
  } deriving (Eq, Show)

-- | Domain tag separating Bloom position hashes from every other hash.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bloomTag15 :: B.ByteString
bloomTag15 = utf8Encode "mstg-pkgcas15-bloom:"

-- | Fold big-endian bytes into a 'Word64' (total: short inputs pad
-- with leading zeros, long inputs keep the first eight bytes).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
word64OfBytes :: B.ByteString -> Word64
word64OfBytes bs = foldOctets (B.unpack (B.take 8 (bs `B.append` B.replicate 8 0))) 0
  where
    foldOctets octets acc = case octets of
      [] -> acc
      (o : rest) -> foldOctets rest (acc * 256 + fromIntegral o)

-- | The @k@ Bloom positions of one chunk id inside an @m@-bit vector.
-- Positions are deterministic across builds; @m@ is always positive at
-- every call site (built and decoded filters enforce a nonzero size).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bloomPositions :: Int -> Int -> B.ByteString -> [Int]
bloomPositions m k cid = [position i | i <- take k ([0 .. 63] :: [Int])]
  where
    position i =
      fromIntegral
        (word64OfBytes (sha256 (bloomTag15 `B.append` B.singleton (fromIntegral i) `B.append` cid))
          `mod` fromIntegral m)

-- | Round a bit count up to a whole byte.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
roundUpByteBits :: Int -> Int
roundUpByteBits bits = ((bits + 7) `div` 8) * 8

-- | Deterministic bit-vector size for a have-set of @n@ ids.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bloomSizeFor :: Int -> Int
bloomSizeFor n = roundUpByteBits (max 64 (bloomBitsPerEntry15 * n))

-- | Set the given bit positions in a fresh zeroed bit vector.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bitsToBytes :: Int -> [Int] -> B.ByteString
bitsToBytes mBits positions = B.pack (emitByte 0)
  where
    nBytes = mBits `div` 8
    posSet = Set.fromList positions
    emitByte i
      | i >= nBytes = []
      | otherwise = setByte i : emitByte (i + 1)
    setByte bi = goBit 0 ([0 .. 7] :: [Int])
      where
        -- Total strict tail recursion over the eight bit positions:
        -- the accumulator is forced at every step, byte-identical
        -- output.
        goBit acc [] = acc
        goBit acc (bit : rest) =
          let acc' = setIf acc bit in acc' `seq` goBit acc' rest
        setIf acc bit
          | (bi * 8 + bit) `Set.member` posSet = setBit acc bit
          | otherwise = acc

-- | Read one bit (total: out-of-range reads report 'False', so a
-- torn vector can never crash a probe; decoders refuse them first).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
bitAt15 :: B.ByteString -> Int -> Bool
bitAt15 bits p = case byteAt (B.unpack bits) (p `div` 8) of
  Nothing -> False
  Just byte -> testBit byte (p `mod` 8)
  where
    byteAt bytes i = case bytes of
      [] -> Nothing
      (byte : rest) -> if i == 0 then Just byte else byteAt rest (i - 1)

-- | Build the local negotiator over a have-set: every id must be a
-- 32-byte chunk hash and the set must fit the batch bound. The
-- have-set is canonicalized (deduplicated, ascending), so identical
-- id sets build byte-identical filters.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
buildLocalFilter :: [B.ByteString] -> Either Slice15Error LocalFilter15
buildLocalFilter have = do
  mapM_ (checkIdWidth "s15-ref") have
  if length have > maxBatchEntries15
    then s15Fail "s15-batch" 0 (fromIntegral (length have)) "have-set exceeds the batch entry bound"
    else Right ()
  let ids = Set.toAscList (Set.fromList have)
      mBits = bloomSizeFor (length ids)
  if mBits > maxFilterBits15
    then s15Fail "s15-filter" 0 (fromIntegral mBits) "filter bit-vector exceeds the size bound"
    else Right ()
  let positions = concatMap (bloomPositions mBits bloomFuncs15) ids
  return (LocalFilter15 ids (BloomFilter15 (bitsToBytes mBits positions) bloomFuncs15))

-- | Probe the Bloom pre-screen for one chunk id (total on well-formed
-- filters; corrupt id widths fail closed). A 'False' answer is
-- definitive (the id is definitely absent); a 'True' answer is
-- uncertain (possible false positive).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
probeFilter15 :: BloomFilter15 -> B.ByteString -> Either Slice15Error Bool
probeFilter15 bloom cid = do
  checkIdWidth "s15-ref" cid
  let bits = bfBits bloom
      m = 8 * B.length bits
  if m == 0
    then s15Fail "s15-filter" 0 0 "degenerate empty filter bit-vector"
    else Right ()
  if bfFuncs bloom < 1 || bfFuncs bloom > 64
    then s15Fail "s15-filter" 0 (fromIntegral (bfFuncs bloom)) "filter hash-family size out of range"
    else Right ()
  return (all (bitAt15 bits) (bloomPositions m (bfFuncs bloom) cid))

-- | Encode a negotiator for the wire: @u32 k <> u32 mBits <> u32 n
-- <> raw bits@. The have-set itself never crosses the wire.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
encodeFilter15 :: LocalFilter15 -> B.ByteString
encodeFilter15 local =
  renderBuilder
    ( putU32le (fromIntegral (bfFuncs (lfBloom local)))
        <> putU32le (fromIntegral (8 * B.length (bfBits (lfBloom local))))
        <> putU32le (fromIntegral (length (lfHave local)))
        <> BB.byteString (bfBits (lfBloom local))
    )

-- | Fold little-endian bytes into an 'Int' (total).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
word32leOf :: [Word8] -> Int
word32leOf octets = case octets of
  [] -> 0
  (o : rest) -> fromIntegral o + 256 * word32leOf rest

-- | Split a byte list (total: 'Nothing' when short).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
takeOctets :: Int -> [Word8] -> Maybe ([Word8], [Word8])
takeOctets n octets
  | n < 0 = Nothing
  | otherwise = go n octets []
  where
    go needed rest acc = case rest of
      [] -> if needed == 0 then Just (reverse acc, []) else Nothing
      (o : more)
        | needed == 0 -> Just (reverse acc, rest)
        | otherwise -> go (needed - 1) more (o : acc)

-- | Decode a wire filter, refusing truncated headers, corrupt sizes,
-- oversized vectors, and trailing garbage before any probing happens.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
decodeFilter15 :: B.ByteString -> Either Slice15Error BloomFilter15
decodeFilter15 bytes = do
  (header, body) <- case takeOctets 12 (B.unpack bytes) of
    Nothing -> s15Fail "s15-filter" 0 (fromIntegral (B.length bytes)) "truncated filter header"
    Just split -> Right split
  let fields = case header of
        [a, b, c, d, e, f, g, h, i, j, l, m] ->
          Just (word32leOf [a, b, c, d], word32leOf [e, f, g, h], word32leOf [i, j, l, m])
        _otherwise -> Nothing
  (k, mBits, count) <- case fields of
    Nothing -> s15Fail "s15-filter" 0 12 "malformed filter header"
    Just triple -> Right triple
  if k < 1 || k > 64
    then s15Fail "s15-filter" 0 (fromIntegral k) "filter hash-family size out of range"
    else Right ()
  if mBits < 8 || mBits > maxFilterBits15 || mBits `mod` 8 /= 0
    then s15Fail "s15-filter" 0 (fromIntegral (max 0 mBits)) "filter bit size out of range"
    else Right ()
  if count < 0 || count > maxBatchEntries15
    then s15Fail "s15-filter" 0 (fromIntegral (max 0 count)) "filter entry count out of range"
    else Right ()
  let want = mBits `div` 8
  (vec, trailing) <- case takeOctets want body of
    Nothing -> s15Fail "s15-filter" 12 (fromIntegral (length body)) "truncated filter bit-vector"
    Just split -> Right split
  if null trailing
    then Right ()
    else s15Fail "s15-filter" (fromIntegral (12 + want)) (fromIntegral (length trailing)) "trailing garbage after filter bit-vector"
  return (BloomFilter15 (B.pack vec) k)

-- | Answer one remote batch against the local filter without touching
-- the exact have-set: the first component holds ids that are
-- definitely missing (the filter reports absent: no false negatives),
-- the second holds uncertain ids (the filter reports present). Both
-- are ascending. Remote batches themselves are width-checked and
-- size-bounded before any probing.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
splitMissingBatch15
  :: LocalFilter15 -> [B.ByteString] -> Either Slice15Error ([B.ByteString], [B.ByteString])
splitMissingBatch15 local batch = do
  if length batch > maxBatchEntries15
    then s15Fail "s15-batch" 0 (fromIntegral (length batch)) "remote batch exceeds the batch entry bound"
    else Right ()
  mapM_ (checkIdWidth "s15-ref") batch
  tested <- mapM (probeFilter15 (lfBloom local)) batch
  let pairs = zip batch tested
      definite = sort [cid | (cid, present) <- pairs, not present]
      uncertain = sort [cid | (cid, present) <- pairs, present]
  return (definite, uncertain)

-- | The confirmed negotiation report: the exact ascending missing set
-- (@batch \\ have@, so zero false negatives by construction), the
-- probed batch size, and the Bloom false-positive count (uncertain
-- ids that the exact have-set already holds).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data MissingReport15 = MissingReport15
  { mrMissing :: ![B.ByteString]
  , mrProbed :: !Int
  , mrFalsePositives :: !Int
  } deriving (Eq, Show)

-- | Negotiate one remote batch to the exact missing set: split against
-- the Bloom pre-screen, then confirm every uncertain id against the
-- canonical have-set. Everything truly missing is either definitely
-- missing or confirmed here, so live closure dependencies are NEVER
-- omitted from the reported set.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
negotiateMissingBatch :: LocalFilter15 -> [B.ByteString] -> Either Slice15Error MissingReport15
negotiateMissingBatch local batch = do
  (definite, uncertain) <- splitMissingBatch15 local batch
  let haveSet = Set.fromList (lfHave local)
      confirmed = [cid | cid <- uncertain, not (cid `Set.member` haveSet)]
  return
    ( MissingReport15
        (sort (definite ++ confirmed))
        (length batch)
        (length uncertain - length confirmed)
    )

-- | Deterministic digest of a negotiator: the ABI tag, the hash-family
-- size, the bit-vector size, the raw bits, and the canonical have-set.
-- Identical have-sets digest byte-identically.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
filterDigest15 :: LocalFilter15 -> B.ByteString
filterDigest15 local =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s15AbiTag)
            <> putU32le (fromIntegral (bfFuncs (lfBloom local)))
            <> putU32le (fromIntegral (8 * B.length (bfBits (lfBloom local))))
            <> BB.byteString (bfBits (lfBloom local))
            <> putU32le (fromIntegral (length (lfHave local)))
            <> mconcat [BB.byteString cid | cid <- lfHave local]
        )
    )

-- ------------------------------------------------------------ epoch Merkle roots

-- | Domain tag separating leaf hashes from interior node hashes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
leafTag15 :: B.ByteString
leafTag15 = utf8Encode "mstg-pkgcas15-leaf:"

-- | Domain tag separating interior node hashes from leaf hashes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
nodeTag15 :: B.ByteString
nodeTag15 = utf8Encode "mstg-pkgcas15-node:"

-- | Domain tag for the (compactor-reachable) empty-tree root.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
emptyTag15 :: B.ByteString
emptyTag15 = utf8Encode "mstg-pkgcas15-empty:"

-- | The leaf hash of one committed chunk id.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
leafHash15 :: B.ByteString -> B.ByteString
leafHash15 cid = sha256 (leafTag15 `B.append` cid)

-- | The interior node hash of two child hashes.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
nodeHash15 :: B.ByteString -> B.ByteString -> B.ByteString
nodeHash15 left right = sha256 (nodeTag15 `B.append` left `B.append` right)

-- | Pair one tree level bottom-up; an odd trailing node promotes
-- unchanged. The Slice-14 root shape with Slice-15 domain separation.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
pairUp15 :: [B.ByteString] -> [B.ByteString]
pairUp15 level = case level of
  [] -> []
  [_one] -> level
  (a : b : rest) -> nodeHash15 a b : pairUp15 rest

-- | The canonical epoch Merkle root over committed chunk ids: leaves
-- are the leaf hashes in ascending id order (sorted inside, so the
-- root is canonical regardless of input order).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
merkleRootIds15 :: [B.ByteString] -> B.ByteString
merkleRootIds15 ids = rootOf (sort ids)
  where
    rootOf ordered = case map leafHash15 ordered of
      [] -> sha256 emptyTag15
      [h] -> h
      level -> rootLevel level
    rootLevel level = case pairUp15 level of
      [h] -> h
      paired -> rootLevel paired

-- ------------------------------------------------------------ store, leases, epochs

-- | An active worker staging lease: the worker tag pins the named
-- chunk ids (the Slice-13 lease shape). Leased ids are live roots for
-- every GC plan while the lease is held.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data Lease15 = Lease15
  { l15Worker :: !String
  , l15Ids :: ![B.ByteString]
  } deriving (Eq, Show)

-- | A signed epoch-stamped tombstone: the reclaimed chunk id, the
-- epoch it was reclaimed in, and the signature binding @(epoch,
-- preRoot, id)@ under the tomb domain tag. The signature is verified
-- by recomputation at apply time, never trusted from the plan alone.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data Tombstone15 = Tombstone15
  { t15Id :: !B.ByteString
  , t15Epoch :: !Word64
  , t15Sig :: !B.ByteString
  } deriving (Eq, Show)

-- | The CAS store: committed chunks keyed by content id, active worker
-- leases keyed by worker tag, the monotone epoch counter with its
-- Merkle root, and the append-only tombstone log.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data CasStore15 = CasStore15
  { stCommitted :: !(Map B.ByteString Chunk15)
  , stLeases :: !(Map String Lease15)
  , stEpoch :: !Word64
  , stRoot :: !B.ByteString
  , stTombs :: !(Map B.ByteString Tombstone15)
  } deriving (Eq, Show)

-- | The empty genesis store at epoch zero with the empty-tree root.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
emptyStore15 :: CasStore15
emptyStore15 = CasStore15 Map.empty Map.empty 0 (merkleRootIds15 []) Map.empty

-- | Every committed chunk id in ascending order (deterministic).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
storeCommittedIds15 :: CasStore15 -> [B.ByteString]
storeCommittedIds15 = Map.keys . stCommitted

-- | Every lease-holding worker tag in ascending order (deterministic).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
storeLeaseWorkers15 :: CasStore15 -> [String]
storeLeaseWorkers15 = Map.keys . stLeases

-- | The current epoch counter (monotone across commits and compactions).
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
storeEpoch15 :: CasStore15 -> Word64
storeEpoch15 = stEpoch

-- | The pinned epoch Merkle root over the committed set.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
storeRoot15 :: CasStore15 -> B.ByteString
storeRoot15 = stRoot

-- | Insert one chunk into the committed set. Re-inserting a
-- byte-identical chunk is idempotent; a duplicate id with different
-- bytes (content mismatch) is refused, never overwritten.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
insertChunk15 :: CasStore15 -> Chunk15 -> Either Slice15Error CasStore15
insertChunk15 store chunk = do
  checkMemberPath15 (c15Name chunk)
  mapM_ (checkIdWidth "s15-ref") (c15Refs chunk)
  let cid = chunkId15 chunk
      committed = stCommitted store
  case Map.lookup cid committed of
    Nothing ->
      Right
        (CasStore15
          (Map.insert cid chunk committed)
          (stLeases store)
          (stEpoch store)
          (stRoot store)
          (stTombs store))
    Just known
      | known == chunk -> Right store
      | otherwise ->
          s15Fail "s15-mismatch" 0 32 "duplicate chunk hash with different content: insert refused"

-- | Grant (or replace) a worker staging lease over committed ids.
-- Dangling lease targets fail closed; the lease set is bounded.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
grantLease15 :: CasStore15 -> String -> [B.ByteString] -> Either Slice15Error CasStore15
grantLease15 store worker ids = do
  checkWorker15 worker
  if length ids > maxBatchEntries15
    then s15Fail "s15-batch" 0 (fromIntegral (length ids)) "lease set exceeds the batch entry bound"
    else Right ()
  mapM_ (checkLeaseTarget store) ids
  Right
    (CasStore15
      (stCommitted store)
      (Map.insert worker (Lease15 worker (sort ids)) (stLeases store))
      (stEpoch store)
      (stRoot store)
      (stTombs store))
  where
    checkLeaseTarget current cid = do
      checkIdWidth "s15-ref" cid
      case Map.lookup cid (stCommitted current) of
        Just _known -> Right ()
        Nothing -> s15Fail "s15-lease" 0 32 "dangling lease target: chunk not committed"

-- | Drop a worker staging lease. Unknown worker tags fail closed.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
dropLease15 :: CasStore15 -> String -> Either Slice15Error CasStore15
dropLease15 store worker = do
  checkWorker15 worker
  case Map.lookup worker (stLeases store) of
    Nothing -> s15Fail "s15-lease" 0 (fromIntegral (length worker)) "unknown worker lease"
    Just _lease ->
      Right
        (CasStore15
          (stCommitted store)
          (Map.delete worker (stLeases store))
          (stEpoch store)
          (stRoot store)
          (stTombs store))

-- | Deterministic digest of the active lease set: the ABI tag plus
-- every @(worker, pinned ids)@ pair in ascending worker order. A GC
-- plan records this digest; any lease change invalidates the plan.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
leaseDigest15 :: CasStore15 -> B.ByteString
leaseDigest15 store =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s15AbiTag)
            <> putU32le (fromIntegral (length leases))
            <> mconcat
              [ BB.byteString (utf8Encode worker)
                  <> putU32le (fromIntegral (length (l15Ids lease)))
                  <> mconcat [BB.byteString cid | cid <- l15Ids lease]
              | (worker, lease) <- leases
              ]
        )
    )
  where
    leases = Map.toAscList (stLeases store)

-- | Commit one epoch: the generation must advance by exactly one
-- (rollbacks and gaps fail closed) and the epoch root is recomputed
-- over the committed set in the same step.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
commitEpoch15 :: CasStore15 -> Word64 -> Either Slice15Error CasStore15
commitEpoch15 store gen = do
  let next = stEpoch store + 1
  if next == 0
    then s15Fail "s15-epoch" gen 1 "epoch generation counter exhausted"
    else Right ()
  if gen == next
    then Right ()
    else s15Fail "s15-epoch" gen 1 "epoch generation must advance by exactly one"
  Right
    (CasStore15
      (stCommitted store)
      (stLeases store)
      gen
      (merkleRootIds15 (storeCommittedIds15 store))
      (stTombs store))

-- ------------------------------------------------------------ tombstones and GC

-- | Domain tag binding a tombstone signature to its epoch and root.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
tombTag15 :: B.ByteString
tombTag15 = utf8Encode "mstg-pkgcas15-tomb:"

-- | Compute the signature binding @(epoch, preRoot, id)@: the signer
-- of a tombstone commits to the exact epoch root it was planned
-- against, so the signature cannot be replayed onto another epoch or
-- forged over a different root.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
tombSig15 :: Word64 -> B.ByteString -> B.ByteString -> B.ByteString
tombSig15 epoch preRoot cid =
  sha256
    ( renderBuilder
        ( BB.byteString tombTag15
            <> putU64le epoch
            <> BB.byteString preRoot
            <> BB.byteString cid
        )
    )

-- | A GC decision: the epoch and lease digest it was planned against,
-- the seed roots, the pre-compaction root, the live and garbage sets
-- (both ascending), and one signed tombstone per garbage id.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
data GcPlan15 = GcPlan15
  { gpEpoch :: !Word64
  , gpLeaseDigest :: !B.ByteString
  , gpRoots :: ![B.ByteString]
  , gpPreRoot :: !B.ByteString
  , gpLive :: ![B.ByteString]
  , gpGarbage :: ![B.ByteString]
  , gpTombs :: ![Tombstone15]
  } deriving (Eq, Show)

-- | Validate one GC seed root: a 32-byte committed chunk id.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkGcRoot15 :: CasStore15 -> B.ByteString -> Either Slice15Error ()
checkGcRoot15 store root = do
  checkIdWidth "s15-root" root
  case Map.lookup root (stCommitted store) of
    Just _known -> Right ()
    Nothing -> s15Fail "s15-root" 0 32 "dangling root manifest hash"

-- | Mark the transitive closure of the seed set over the chunk
-- reference graph. The visited set terminates reference cycles;
-- dangling or corrupt interior references fail closed instead of
-- being silently dropped.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
markLive15 :: CasStore15 -> [B.ByteString] -> Either Slice15Error [B.ByteString]
markLive15 store seeds = go Set.empty seeds
  where
    go seen work = case work of
      [] -> Right (Set.toAscList seen)
      (cid : rest)
        | cid `Set.member` seen -> go seen rest
        | otherwise -> case Map.lookup cid (stCommitted store) of
            Nothing ->
              s15Fail "s15-gc" 0 32 "dangling interior reference during GC mark"
            Just chunk -> do
              mapM_ (checkIdWidth "s15-gc") (c15Refs chunk)
              go (Set.insert cid seen) (c15Refs chunk ++ rest)

-- | Plan a mark-and-sweep collection over the pinned seed roots plus
-- every active worker lease. Pinned and leased chunks stay live even
-- while later epochs commit; everything else unreferenced is garbage
-- with one signed tombstone per id. Tombstones are bound to the
-- current epoch and pre-compaction root.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
planGcCompaction :: CasStore15 -> [B.ByteString] -> Either Slice15Error GcPlan15
planGcCompaction store roots = do
  mapM_ (checkGcRoot15 store) roots
  let leased = concatMap l15Ids (Map.elems (stLeases store))
      seeds = Set.toAscList (Set.fromList (roots ++ leased))
  live <- markLive15 store seeds
  let liveSet = Set.fromList live
      garbage = [cid | cid <- storeCommittedIds15 store, not (cid `Set.member` liveSet)]
      epoch = stEpoch store
      preRoot = stRoot store
      tombs = [Tombstone15 gid epoch (tombSig15 epoch preRoot gid) | gid <- garbage]
  return (GcPlan15 epoch (leaseDigest15 store) (sort roots) preRoot live garbage tombs)

-- | Check one planned tombstone against the re-derived live set: the
-- id and signature widths, absence from the live set (a tombstone
-- over a live root is a forgery and fails closed), epoch agreement,
-- signature recomputation, and membership in the garbage set.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
checkTomb15
  :: Set.Set B.ByteString
  -> Set.Set B.ByteString
  -> Word64
  -> B.ByteString
  -> Tombstone15
  -> Either Slice15Error ()
checkTomb15 liveSet garbageSet epoch preRoot tomb = do
  checkIdWidth "s15-tomb" (t15Id tomb)
  if B.length (t15Sig tomb) == 32
    then Right ()
    else s15Fail "s15-tomb" 0 (fromIntegral (B.length (t15Sig tomb))) "tombstone signature is not a 32-byte hash"
  if t15Id tomb `Set.member` liveSet
    then s15Fail "s15-tomb" 0 32 "forged tombstone over a live root"
    else Right ()
  if t15Epoch tomb == epoch
    then Right ()
    else s15Fail "s15-epoch" (t15Epoch tomb) 8 "tombstone epoch differs from the planned epoch"
  if t15Sig tomb == tombSig15 epoch preRoot (t15Id tomb)
    then Right ()
    else s15Fail "s15-tomb" 0 32 "tombstone signature mismatch"
  if t15Id tomb `Set.member` garbageSet
    then Right ()
    else s15Fail "s15-tomb" 0 32 "tombstone targets an id outside the garbage set"

-- | Apply a GC plan atomically: the plan epoch must equal the store
-- epoch (regression and replay fail closed), the lease digest must
-- match the current leases (worker-lease bypass fails closed), the
-- pre-root must match the current root (torn plans fail closed), the
-- mark re-derived from the current state must equal the planned live
-- set, every tombstone must verify, and only then are the garbage
-- chunks swept, the tomb log appended, the epoch advanced by one, and
-- the epoch root recomputed over the survivors in a single step.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
applyCompaction :: CasStore15 -> GcPlan15 -> Either Slice15Error CasStore15
applyCompaction store plan = do
  if gpEpoch plan == stEpoch store
    then Right ()
    else s15Fail "s15-epoch" (gpEpoch plan) 8 "stale or future GC plan: epoch regression or replay"
  if gpLeaseDigest plan == leaseDigest15 store
    then Right ()
    else s15Fail "s15-lease" (gpEpoch plan) 32 "stale GC plan: worker leases changed since planning"
  if gpPreRoot plan == stRoot store
    then Right ()
    else s15Fail "s15-epoch" (gpEpoch plan) 32 "torn GC plan: pre-compaction root differs"
  let leased = concatMap l15Ids (Map.elems (stLeases store))
      seeds = Set.toAscList (Set.fromList (gpRoots plan ++ leased))
  live <- markLive15 store seeds
  if live == gpLive plan
    then Right ()
    else s15Fail "s15-gc" (gpEpoch plan) 32 "stale GC plan: re-derived live set differs"
  let liveSet = Set.fromList live
      garbage = [cid | cid <- storeCommittedIds15 store, not (cid `Set.member` liveSet)]
  if garbage == gpGarbage plan
    then Right ()
    else s15Fail "s15-gc" (gpEpoch plan) 32 "stale GC plan: re-derived garbage set differs"
  let garbageSet = Set.fromList garbage
  mapM_ (checkTomb15 liveSet garbageSet (gpEpoch plan) (gpPreRoot plan)) (gpTombs plan)
  let tombIds = sort [t15Id tomb | tomb <- gpTombs plan]
  if tombIds == garbage
    then Right ()
    else s15Fail "s15-tomb" (gpEpoch plan) 32 "tombstone set does not cover the garbage set exactly"
  let next = stEpoch store + 1
  if next == 0
    then s15Fail "s15-epoch" next 1 "epoch generation counter exhausted"
    else Right ()
  let survivors = Map.filterWithKey (\cid _chunk -> cid `Set.member` liveSet) (stCommitted store)
      tombLog = foldr insertTomb (stTombs store) (gpTombs plan)
  Right
    (CasStore15
      survivors
      (stLeases store)
      next
      (merkleRootIds15 live)
      tombLog)
  where
    insertTomb tomb acc = Map.insert (t15Id tomb) tomb acc

-- ------------------------------------------------------------ digests and audit

-- | Deterministic digest of a GC plan: the ABI tag, the epoch, the
-- lease digest, the seed roots, the pre-root, the live and garbage
-- sets, and every tombstone signature, all in order.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
gcPlanDigest15 :: GcPlan15 -> B.ByteString
gcPlanDigest15 plan =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s15AbiTag)
            <> putU64le (gpEpoch plan)
            <> BB.byteString (gpLeaseDigest plan)
            <> putU32le (fromIntegral (length (gpRoots plan)))
            <> mconcat [BB.byteString cid | cid <- gpRoots plan]
            <> BB.byteString (gpPreRoot plan)
            <> putU32le (fromIntegral (length (gpLive plan)))
            <> mconcat [BB.byteString cid | cid <- gpLive plan]
            <> putU32le (fromIntegral (length (gpGarbage plan)))
            <> mconcat [BB.byteString cid | cid <- gpGarbage plan]
            <> mconcat
              [ BB.byteString (t15Id tomb)
                  <> putU64le (t15Epoch tomb)
                  <> BB.byteString (t15Sig tomb)
              | tomb <- gpTombs plan
              ]
        )
    )

-- | Deterministic digest of a store: the ABI tag, the epoch and root,
-- every committed id, every lease pair, and every tombstone id, all
-- in order. Identical operation sequences digest byte-identically.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
storeDigest15 :: CasStore15 -> B.ByteString
storeDigest15 store =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s15AbiTag)
            <> putU64le (stEpoch store)
            <> BB.byteString (stRoot store)
            <> putU32le (fromIntegral (length committed))
            <> mconcat [BB.byteString cid | cid <- committed]
            <> putU32le (fromIntegral (length leases))
            <> mconcat
              [ BB.byteString (utf8Encode worker)
                  <> mconcat [BB.byteString cid | cid <- l15Ids lease]
              | (worker, lease) <- leases
              ]
            <> putU32le (fromIntegral (length tombs))
            <> mconcat [BB.byteString tid | tid <- tombs]
        )
    )
  where
    committed = storeCommittedIds15 store
    leases = Map.toAscList (stLeases store)
    tombs = Map.keys (stTombs store)

-- | Audit the store invariant end to end: every payload re-hashes to
-- its id, every reference is a 32-byte committed member (no dangling
-- interior edges), the pinned root recomputes exactly, every lease
-- target is committed, every tombstone is disjoint from the committed
-- set with a bounded epoch, and all widths hold. Returns the verified
-- chunk count.
-- See Note [PkgCas Slice 15 Remote Batch Index and Signed Tombstone GC].
auditStore15 :: CasStore15 -> Either Slice15Error Int
auditStore15 store = do
  let committed = stCommitted store
      ids = Map.keys committed
  mapM_ (checkChunk committed) ids
  if stRoot store == merkleRootIds15 ids
    then Right ()
    else s15Fail "s15-epoch" (stEpoch store) 32 "epoch root drift: pinned root differs from the recomputed root"
  mapM_ checkLease (Map.elems (stLeases store))
  mapM_ checkTombEntry (Map.toAscList (stTombs store))
  return (length ids)
  where
    checkChunk committed cid = case Map.lookup cid committed of
      Nothing -> s15Fail "s15-gc" 0 32 "audit reached an uncommitted chunk id"
      Just chunk -> do
        if sha256 (c15Bytes chunk) == cid
          then Right ()
          else s15Fail "s15-digest" 0 (fromIntegral (B.length (c15Bytes chunk))) "committed chunk digest mismatch"
        mapM_ checkMember (c15Refs chunk)
      where
        checkMember ref = do
          checkIdWidth "s15-ref" ref
          case Map.lookup ref committed of
            Just _known -> Right ()
            Nothing -> s15Fail "s15-gc" 0 32 "dangling interior reference during audit"
    checkLease lease = do
      checkWorker15 (l15Worker lease)
      mapM_ checkLeased (l15Ids lease)
      where
        checkLeased cid = do
          checkIdWidth "s15-lease" cid
          case Map.lookup cid (stCommitted store) of
            Just _known -> Right ()
            Nothing -> s15Fail "s15-lease" 0 32 "lease pins an uncommitted chunk id"
    checkTombEntry (tid, tomb) = do
      checkIdWidth "s15-tomb" tid
      if tid == t15Id tomb
        then Right ()
        else s15Fail "s15-tomb" 0 32 "tombstone log key differs from the tombstone id"
      if B.length (t15Sig tomb) == 32
        then Right ()
        else s15Fail "s15-tomb" 0 (fromIntegral (B.length (t15Sig tomb))) "tombstone signature is not a 32-byte hash"
      case Map.lookup tid (stCommitted store) of
        Nothing -> Right ()
        Just _live -> s15Fail "s15-tomb" 0 32 "tombstone targets a live committed object"
      if t15Epoch tomb <= stEpoch store
        then Right ()
        else s15Fail "s15-epoch" (t15Epoch tomb) 8 "tombstone epoch exceeds the store epoch"
