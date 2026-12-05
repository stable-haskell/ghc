-- SPDX-License-Identifier: Apache-2.0
-- | Slice 11: want\/have closure delta planning plus a self-contained
-- signed bundle transport frame for @.pkg-cas@ chunk stores.
--
-- Two @.pkg-cas@ mirrors hold 'ChunkStore's: content-addressed chunk
-- maps keyed by @SHA-256@ payload digests. 'planDelta' serves the exact
-- transitive closure of the receiver's @want@ set over the sender's
-- reference graph minus the receiver's @have@ set, and 'buildBundle'
-- renders that transfer set as one signed, self-contained frame that
-- 'verifyBundle' \/ 'extractChunks' \/ 'mergeBundle' receive with
-- zero-copy slices. Every corrupt input fails closed with an
-- attributed 'Slice11Error'.
--
-- Note [PkgCas Slice 11 Signed Bundle Transport]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'Chunk' is a named payload plus the chunk ids it references
-- (@chunkRefs@); its identity is @SHA-256@ over the payload bytes
-- alone, so two stores agree on an id exactly when they agree on the
-- bytes. A 'ChunkStore' maps ids to chunks. The delta planner walks
-- the sender's reference graph breadth-first from @want@
-- ('closeWant'), failing closed on any id absent from the sender
-- store (a dangling chunk hash, whether in @want@ itself or reached
-- through a reference); @have@ ids unknown to the sender are ignored,
-- since a receiver may legitimately hold foreign chunks. The transfer
-- set is @closure want \\ have@, sorted by chunk id: minimal (every
-- transferred chunk is needed and missing) and byte-deterministic
-- across runs and input permutations.
--
-- The bundle frame is one contiguous byte string: a 64 B header
-- (8 B magic @"PCSBND11"@, u16 version @1@, u16 flags @0@, u32 chunk
-- count, u64 manifest length, u64 payload length, 32 B manifest
-- digest), a canonical manifest (one entry per chunk in strictly
-- ascending chunk-id order, each carrying the member name, the
-- reference list, and the payload offset\/length relative to the
-- payload section base), the concatenated payloads, and an explicit
-- signature envelope (u32 length, exactly 32 B, then the signature
-- @SHA-256(key <> header <> manifest <> payloads)@ over a caller-held
-- 32-byte 'BundleKey'). Parsing validates member names before the
-- manifest digest is trusted, so a tampered @"..\/..\/.."@ name fails
-- closed as path traversal even though the digest no longer matches;
-- payload offsets must tile the payload section contiguously from
-- zero; every payload slice must hash to its manifest chunk id
-- (dangling hashes fail closed); the envelope must be exactly 32 B
-- with no trailing bytes. 'extractChunks' returns 'B.take'\/'B.drop'
-- slices over the bundle bytes (zero-copy: no payload is reallocated)
-- and 'mergeBundle' folds verified chunks into the receiver store.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'planDelta'
-- builds the @want@ and @have@ 'Set.Set's once and filters the
-- closure in a single pass instead of rebuilding the @want@ set on
-- every leg; 'closeWant' already walks the sender store breadth-first
-- with 'Set' worklists. Bundle emission keeps one 'BB.Builder'
-- render per section (no per-chunk append chains). Transfer sets,
-- bundle bytes, signatures, and refusals are byte-identical.
module PkgCasSlice11
  ( Slice11Error (..)
  , s11Fail
  , s11AbiTag
  , s11BundleMagic
  , s11BundleVersion
  , Chunk (..)
  , chunkIdOf
  , mkChunk
  , checkMemberPath
  , ChunkStore (..)
  , emptyStore
  , storeFromChunks
  , storeLookup
  , storeIds
  , storeSize
  , closeWant
  , DeltaPlan (..)
  , planDelta
  , BundleKey
  , mkBundleKey
  , BundleEntry (..)
  , PkgCasBundle (..)
  , buildBundle
  , parseBundle
  , verifyBundle
  , extractChunks
  , mergeBundle
  , s11FixtureIds
  , s11FixtureStores
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.List (sort, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word16, Word64)
import PkgCasFormat
import PkgCasHash (sha256)

-- | Attributed Slice 11 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
data Slice11Error = Slice11Error
  { s11Section :: !String
  , s11Off :: !Word64
  , s11Len :: !Word64
  , s11Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11Fail :: String -> Word64 -> Word64 -> String -> Either Slice11Error a
s11Fail section off len reason =
  Left (Slice11Error section off len reason)

-- | ABI tag bound into every Slice 11 derivation.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11AbiTag :: String
s11AbiTag = "mstg-3.0/pkgcas-slice11/v1"

-- | 8-byte bundle magic @"PCSBND11"@ at offset @0x00@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11BundleMagic :: B.ByteString
s11BundleMagic = B.pack [0x50, 0x43, 0x53, 0x42, 0x4E, 0x44, 0x31, 0x31]

-- | Bundle frame version at offset @0x08@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11BundleVersion :: Word16
s11BundleVersion = 1

-- | Fixed bundle header size (magic through manifest digest).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11HeaderSize :: Word64
s11HeaderSize = 64

-- | Signature envelope payload: exactly 32 bytes of @SHA-256@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11SigSize :: Word64
s11SigSize = 32

-- | Maximum member-name length in UTF-8 bytes (fail closed above it).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
maxMemberNameBytes :: Int
maxMemberNameBytes = 256

-- | Lift a 'PkgCasError' codec check without losing its attribution.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
liftFmt :: Either PkgCasError a -> Either Slice11Error a
liftFmt result = case result of
  Right a -> Right a
  Left err ->
    Left (Slice11Error (pceSection err) (pceOff err) (pceLen err) (pceReason err))

-- | Range-checked slice of a bundle image.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11Slice :: B.ByteString -> String -> Word64 -> Word64 -> Either Slice11Error B.ByteString
s11Slice bytes section off len = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftFmt (checkRange section total off len)
  return (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes))

-- ------------------------------------------------------------ member paths

-- | Split a member path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
splitSlash :: String -> [String]
splitSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate one path segment (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
checkSegments :: [String] -> Either Slice11Error ()
checkSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s11Fail "s11-path" 0 1 "empty path segment"
    | seg == "." -> s11Fail "s11-path" 0 1 "dot path segment"
    | seg == ".." -> s11Fail "s11-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkSegments rest

-- | Validate a bundle member path: relative, @/@-separated, no @\\@,
-- no NUL, no empty\/dot\/dot-dot segments, at most 256 UTF-8 bytes.
-- @..\/..\/..@ and absolute paths fail closed here, at build time,
-- and again at parse time before any digest is trusted.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
checkMemberPath :: String -> Either Slice11Error ()
checkMemberPath name = case name of
  [] -> s11Fail "s11-path" 0 0 "empty member path"
  (c : _)
    | c == '/' -> s11Fail "s11-path" 0 1 "absolute member path"
    | '\\' `elem` name -> s11Fail "s11-path" 0 1 "backslash in member path"
    | '\0' `elem` name -> s11Fail "s11-path" 0 1 "NUL byte in member path"
    | B.length (utf8Encode name) > maxMemberNameBytes ->
        s11Fail "s11-path" 0 (fromIntegral (length name)) "member name too long"
    | otherwise -> checkSegments (splitSlash name)

-- ------------------------------------------------------------ chunks/stores

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the payload bytes. Identity is the payload digest.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
data Chunk = Chunk
  { chunkName :: !String
  , chunkRefs :: ![B.ByteString]
  , chunkBytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
chunkIdOf :: Chunk -> B.ByteString
chunkIdOf = sha256 . chunkBytes

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
mkChunk :: String -> [B.ByteString] -> B.ByteString -> Either Slice11Error Chunk
mkChunk name refs bytes = do
  checkMemberPath name
  mapM_ checkRef refs
  return (Chunk name (sort refs) bytes)
  where
    checkRef ref
      | B.length ref == 32 = Right ()
      | otherwise = s11Fail "s11-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- | A content-addressed chunk store keyed by chunk id.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
newtype ChunkStore = ChunkStore { unStore :: Map B.ByteString Chunk }
  deriving (Eq, Show)

-- | The empty store.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
emptyStore :: ChunkStore
emptyStore = ChunkStore Map.empty

-- | Index chunks by id (duplicate ids collapse deterministically).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
storeFromChunks :: [Chunk] -> ChunkStore
storeFromChunks cs = ChunkStore (Map.fromList [(chunkIdOf c, c) | c <- cs])

-- | Look up one chunk by id.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
storeLookup :: ChunkStore -> B.ByteString -> Maybe Chunk
storeLookup (ChunkStore m) i = Map.lookup i m

-- | Every stored id in ascending order (deterministic).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
storeIds :: ChunkStore -> [B.ByteString]
storeIds (ChunkStore m) = Map.keys m

-- | The number of stored chunks.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
storeSize :: ChunkStore -> Int
storeSize (ChunkStore m) = Map.size m

-- ------------------------------------------------------------ delta planner

-- | The transitive closure of @want@ over the sender store.
-- Fails closed on any id absent from the sender store.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
closeWant :: ChunkStore -> [B.ByteString] -> Either Slice11Error [B.ByteString]
closeWant (ChunkStore m) want = go Set.empty (Set.fromList want)
  where
    go seen work = case Set.minView work of
      Nothing -> Right (Set.toAscList seen)
      Just (x, rest)
        | x `Set.member` seen -> go seen rest
        | otherwise -> case Map.lookup x m of
            Nothing ->
              s11Fail "s11-dangle" 0 32 "dangling chunk hash: closure reference absent from sender store"
            Just ch ->
              go (Set.insert x seen) (Set.union rest (Set.fromList (chunkRefs ch)))

-- | A minimal deterministic transfer plan: @transfer@ is exactly the
-- closure of @want@ minus @have@, all three rendered in ascending id
-- order. Unknown @have@ ids are ignored.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
data DeltaPlan = DeltaPlan
  { dpWant :: ![B.ByteString]
  , dpClosure :: ![B.ByteString]
  , dpTransfer :: ![B.ByteString]
  } deriving (Eq, Show)

-- | Plan the minimal closure transfer set between two stores.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
planDelta :: ChunkStore -> [B.ByteString] -> [B.ByteString] -> Either Slice11Error DeltaPlan
planDelta sender want have = do
  closure <- closeWant sender want
  let wantSet = Set.fromList want
      haveSet = Set.fromList have
      transfer = filter (`Set.notMember` haveSet) closure
  return (DeltaPlan (Set.toAscList wantSet) closure transfer)

-- ------------------------------------------------------------ bundle frame

-- | A 32-byte bundle signing key, held by the sender and receiver
-- out of band (never serialized into the frame).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
newtype BundleKey = BundleKey B.ByteString
  deriving (Eq, Show)

-- | Build a bundle key: exactly 32 bytes, anything else fails closed.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
mkBundleKey :: B.ByteString -> Either Slice11Error BundleKey
mkBundleKey bs
  | B.length bs == 32 = Right (BundleKey bs)
  | otherwise =
      s11Fail "s11-key" 0 (fromIntegral (B.length bs)) "bundle key must be exactly 32 bytes"

-- | One parsed manifest entry: chunk id, member name, references, and
-- the absolute payload offset\/length within the bundle bytes.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
data BundleEntry = BundleEntry
  { beId :: !B.ByteString
  , beName :: !String
  , beRefs :: ![B.ByteString]
  , beOff :: !Word64
  , beLen :: !Word64
  } deriving (Eq, Show)

-- | A parsed bundle: the whole frame plus its entries and the
-- header\/manifest\/payload\/signature slices backing zero-copy
-- extraction.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
data PkgCasBundle = PkgCasBundle
  { bBytes :: !B.ByteString
  , bEntries :: ![BundleEntry]
  , bHeader :: !B.ByteString
  , bManifest :: !B.ByteString
  , bPayloads :: !B.ByteString
  , bSig :: !B.ByteString
  } deriving (Eq, Show)

-- | Render one manifest entry: chunk id, name length, name bytes,
-- reference count, references, payload offset, payload length.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
putEntry :: Chunk -> Word64 -> BB.Builder
putEntry chunk off =
  BB.byteString (chunkIdOf chunk)
    <> putU32le (fromIntegral (B.length nameBs))
    <> BB.byteString nameBs
    <> putU32le (fromIntegral (length (chunkRefs chunk)))
    <> mconcat (map BB.byteString (chunkRefs chunk))
    <> putU64le off
    <> putU64le (fromIntegral (B.length (chunkBytes chunk)))
  where
    nameBs = utf8Encode (chunkName chunk)

-- | Check strictly ascending chunk-id order (canonical manifest).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
checkDistinct :: [Chunk] -> Either Slice11Error ()
checkDistinct cs = case cs of
  [] -> Right ()
  [_one] -> Right ()
  (a : b : rest)
    | chunkIdOf a == chunkIdOf b ->
        s11Fail "s11-order" 0 32 "duplicate chunk id in bundle"
    | otherwise -> checkDistinct (b : rest)

-- | Assign contiguous payload offsets, failing closed on wrap.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
assignOffsets :: [Chunk] -> Either Slice11Error [(Chunk, Word64)]
assignOffsets cs = go 0 cs
  where
    go off chunks = case chunks of
      [] -> Right []
      (c : rest) -> do
        let len = fromIntegral (B.length (chunkBytes c)) :: Word64
            next = off + len
        if next < off
          then s11Fail "s11-layout" off len "payload offset wraps"
          else fmap ((c, off) :) (go next rest)

-- | Build a signed bundle frame over chunks in any order: names are
-- validated, chunks are canonicalized by ascending chunk id, and the
-- signature covers @key <> header <> manifest <> payloads@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
buildBundle :: BundleKey -> [Chunk] -> Either Slice11Error B.ByteString
buildBundle (BundleKey key) chunks = do
  mapM_ (\c -> checkMemberPath (chunkName c)) chunks
  let ordered = sortBy (comparing chunkIdOf) chunks
  checkDistinct ordered
  withOffs <- assignOffsets ordered
  let manifestB = mconcat [putEntry c off | (c, off) <- withOffs]
      manifest = renderBuilder manifestB
      payloads = B.concat [chunkBytes c | (c, _off) <- withOffs]
      digest = sha256 manifest
      headerB =
        BB.byteString s11BundleMagic
          <> putU16le s11BundleVersion
          <> putU16le 0
          <> putU32le (fromIntegral (length ordered))
          <> putU64le (fromIntegral (B.length manifest))
          <> putU64le (fromIntegral (B.length payloads))
          <> BB.byteString digest
      header = renderBuilder headerB
      sig = sha256 (key `B.append` header `B.append` manifest `B.append` payloads)
  return
    ( renderBuilder
        ( BB.byteString header
            <> BB.byteString manifest
            <> BB.byteString payloads
            <> putU32le (fromIntegral s11SigSize)
            <> BB.byteString sig
        )
    )

-- | Slice reference hashes out of the manifest (bounds pre-checked
-- by the caller, so this pure walk cannot fail).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
sliceRefs :: B.ByteString -> Word64 -> Word64 -> [B.ByteString]
sliceRefs manifest off count
  | count == 0 = []
  | otherwise =
      B.take 32 (B.drop (fromIntegral off) manifest)
        : sliceRefs manifest (off + 32) (count - 1)

-- | Parse one manifest entry at a relative offset, validating the
-- member name before any digest is trusted.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
parseOneEntry
  :: B.ByteString -> Word64 -> Maybe B.ByteString -> Word64 -> Word64 -> Word64
  -> Either Slice11Error (BundleEntry, Word64, Word64)
parseOneEntry manifest pos prevId expectRel plen pbase = do
  let mlen = fromIntegral (B.length manifest) :: Word64
  liftFmt (checkRange "s11-manifest" mlen pos 36)
  let cid = B.take 32 (B.drop (fromIntegral pos) manifest)
  wNameLen <- liftFmt (getU32le manifest (pos + 32))
  let nameLen = fromIntegral wNameLen :: Word64
  if nameLen > fromIntegral maxMemberNameBytes
    then s11Fail "s11-path" (pos + 32) 4 "member name too long"
    else Right ()
  let nameOff = pos + 36
  liftFmt (checkRange "s11-manifest" mlen nameOff nameLen)
  let nameBs = B.take (fromIntegral nameLen) (B.drop (fromIntegral nameOff) manifest)
  name <- liftFmt (utf8Decode nameBs)
  checkMemberPath name
  let refsOff = nameOff + nameLen + 4
  liftFmt (checkRange "s11-manifest" mlen refsOff 0)
  wRefs <- liftFmt (getU32le manifest (nameOff + nameLen))
  let refCount = fromIntegral wRefs :: Word64
      refsLen = refCount * 32
  liftFmt (checkRange "s11-manifest" mlen refsOff refsLen)
  let refs = sliceRefs manifest refsOff refCount
      fixedOff = refsOff + refsLen
  liftFmt (checkRange "s11-manifest" mlen fixedOff 16)
  payOff <- liftFmt (getU64le manifest fixedOff)
  payLen <- liftFmt (getU64le manifest (fixedOff + 8))
  if payOff /= expectRel
    then s11Fail "s11-layout" fixedOff 8 "non-contiguous payload offset"
    else Right ()
  if payLen > plen - expectRel
    then s11Fail "s11-layout" (fixedOff + 8) 8 "payload extends past payload section"
    else Right ()
  case prevId of
    Nothing -> Right ()
    Just prev ->
      if prev < cid
        then Right ()
        else s11Fail "s11-order" pos 32 "manifest not in canonical chunk-id order"
  return (BundleEntry cid name refs (pbase + expectRel) payLen, fixedOff + 16, expectRel + payLen)

-- | Parse every manifest entry: bounds, names, canonical order, and
-- contiguous layout are all established before the manifest digest
-- is compared.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
parseEntries :: B.ByteString -> Int -> Word64 -> Word64 -> Either Slice11Error [BundleEntry]
parseEntries manifest count pbase plen = go count 0 Nothing 0 []
  where
    mlen = fromIntegral (B.length manifest) :: Word64
    go remaining pos prevId expectRel acc
      | remaining == 0 =
          if pos == mlen
            then
              if expectRel == plen
                then Right (reverse acc)
                else s11Fail "s11-layout" pos 0 "payload section length mismatch"
            else s11Fail "s11-manifest" pos (mlen - pos) "trailing bytes in manifest"
      | otherwise = do
          (entry, nextPos, nextRel) <- parseOneEntry manifest pos prevId expectRel plen pbase
          go (remaining - 1) nextPos (Just (beId entry)) nextRel (entry : acc)

-- | Check one payload slice against its manifest chunk id.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
checkPayload :: B.ByteString -> BundleEntry -> Either Slice11Error ()
checkPayload bytes entry = do
  slice <- s11Slice bytes "s11-dangle" (beOff entry) (beLen entry)
  if sha256 slice == beId entry
    then Right ()
    else s11Fail "s11-dangle" (beOff entry) (beLen entry) "dangling chunk hash: payload does not match manifest id"

-- | Parse a bundle frame structurally: header, envelope shape,
-- manifest entries, manifest digest, then per-chunk payload digests.
-- The signature envelope is checked for exact shape here but its
-- value is only verified by 'verifyBundle', which holds the key.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
parseBundle :: B.ByteString -> Either Slice11Error PkgCasBundle
parseBundle bytes = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftFmt (checkRange "s11-header" total 0 s11HeaderSize)
  magic <- s11Slice bytes "s11-header" 0 8
  if magic == s11BundleMagic
    then Right ()
    else s11Fail "s11-header" 0 8 "bad bundle magic"
  ver <- liftFmt (getU16le bytes 8)
  if ver == s11BundleVersion
    then Right ()
    else s11Fail "s11-version" 8 2 "unsupported bundle version"
  flags <- liftFmt (getU16le bytes 10)
  if flags == 0
    then Right ()
    else s11Fail "s11-header" 10 2 "nonzero bundle flags"
  n32 <- liftFmt (getU32le bytes 12)
  mlen <- liftFmt (getU64le bytes 16)
  plen <- liftFmt (getU64le bytes 24)
  wantDigest <- s11Slice bytes "s11-header" 32 32
  let mbase = s11HeaderSize
      pbase = mbase + mlen
  if pbase < mbase
    then s11Fail "s11-layout" 16 8 "manifest offset wraps"
    else Right ()
  let eoff = pbase + plen
  if eoff < pbase
    then s11Fail "s11-layout" 24 8 "payload offset wraps"
    else Right ()
  liftFmt (checkRange "s11-envelope" total eoff 4)
  sigLen32 <- liftFmt (getU32le bytes eoff)
  if fromIntegral sigLen32 == s11SigSize
    then Right ()
    else s11Fail "s11-envelope" eoff 4 "signature envelope must be exactly 32 bytes"
  let sigOff = eoff + 4
  liftFmt (checkRange "s11-envelope" total sigOff s11SigSize)
  sig <- s11Slice bytes "s11-envelope" sigOff s11SigSize
  if sigOff + s11SigSize == total
    then Right ()
    else s11Fail "s11-envelope" sigOff s11SigSize "trailing bytes after signature envelope"
  manifest <- s11Slice bytes "s11-manifest" mbase mlen
  entries <- parseEntries manifest (fromIntegral n32) pbase plen
  if sha256 manifest == wantDigest
    then Right ()
    else s11Fail "s11-manifest" mbase mlen "manifest digest mismatch"
  mapM_ (checkPayload bytes) entries
  header <- s11Slice bytes "s11-header" 0 s11HeaderSize
  payloads <- s11Slice bytes "s11-payload" pbase plen
  return (PkgCasBundle bytes entries header manifest payloads sig)

-- | Verify a bundle frame against the shared key: structural parse
-- plus the signature over @key <> header <> manifest <> payloads@.
-- Spoofed or tampered signatures fail closed here.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
verifyBundle :: BundleKey -> B.ByteString -> Either Slice11Error PkgCasBundle
verifyBundle (BundleKey key) bytes = do
  bundle <- parseBundle bytes
  let body =
        key `B.append` bHeader bundle `B.append` bManifest bundle `B.append` bPayloads bundle
  if sha256 body == bSig bundle
    then Right bundle
    else
      s11Fail
        "s11-signature"
        (fromIntegral (B.length bytes) - s11SigSize)
        s11SigSize
        "bundle signature mismatch"

-- | Extract verified chunks as zero-copy slices over the bundle
-- bytes (no payload is reallocated).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
extractChunks :: PkgCasBundle -> [Chunk]
extractChunks bundle =
  [ Chunk (beName e) (beRefs e) (B.take (fromIntegral (beLen e)) (B.drop (fromIntegral (beOff e)) (bBytes bundle)))
  | e <- bEntries bundle
  ]

-- | Merge verified bundle chunks into a receiver store (bundle
-- chunks win on id collisions; equal ids imply equal bytes).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
mergeBundle :: ChunkStore -> PkgCasBundle -> ChunkStore
mergeBundle (ChunkStore m) bundle =
  ChunkStore (Map.union incoming m)
  where
    incoming = Map.fromList [(chunkIdOf c, c) | c <- extractChunks bundle]

-- ------------------------------------------------------------ fixtures

-- | Fixed fixture payloads (the single source of fixture bytes).
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11PayloadBase, s11PayloadF1, s11PayloadF2, s11PayloadApp, s11PayloadOld :: B.ByteString
s11PayloadBase = utf8Encode "s11-payload:base:v1:canonical-mstg-chunk"
s11PayloadF1 = utf8Encode "s11-payload:feat1:v1:depends-on-base"
s11PayloadF2 = utf8Encode "s11-payload:feat2:v1:depends-on-base"
s11PayloadApp = utf8Encode "s11-payload:app:v1:depends-on-feat1-feat2"
s11PayloadOld = utf8Encode "s11-payload:old:v1:orphaned-chunk"

-- | Fixture chunk ids @(base, feat1, feat2, app, old)@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11FixtureIds :: (B.ByteString, B.ByteString, B.ByteString, B.ByteString, B.ByteString)
s11FixtureIds =
  ( sha256 s11PayloadBase
  , sha256 s11PayloadF1
  , sha256 s11PayloadF2
  , sha256 s11PayloadApp
  , sha256 s11PayloadOld
  )

-- | Fixture mirror pair: the sender holds all five chunks (@base@,
-- @feat1@, @feat2@, @app@, plus the orphaned @old@ chunk); the
-- receiver holds only @base@ and @feat1@. Wanting @app@ closes over
-- @{app, feat1, feat2, base}@ and transfers exactly @{app, feat2}@.
-- See Note [PkgCas Slice 11 Signed Bundle Transport].
s11FixtureStores :: Either Slice11Error (ChunkStore, ChunkStore)
s11FixtureStores = do
  let (baseId, f1Id, f2Id, _appId, _oldId) = s11FixtureIds
  base <- mkChunk "s11/base.mstg" [] s11PayloadBase
  f1 <- mkChunk "s11/feat1.mstg" [baseId] s11PayloadF1
  f2 <- mkChunk "s11/feat2.mstg" [baseId] s11PayloadF2
  app <- mkChunk "s11/app.mstg" [f1Id, f2Id] s11PayloadApp
  old <- mkChunk "s11/old.mstg" [] s11PayloadOld
  return (storeFromChunks [base, f1, f2, app, old], storeFromChunks [base, f1])
