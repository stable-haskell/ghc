-- SPDX-License-Identifier: Apache-2.0
-- | Slice 10: multi-target ABI isolation, deterministic compaction with
-- dead-blob sweep, and a seeded bit-flip\/truncation fuzzer over
-- @.pkg-cas@ packs.
--
-- Target isolation keys every cached artifact by @(contentKey,
-- compilerEpoch, targetTriple, rtsAbi)@: the same source\/MSTG content
-- hash stored under @jvm-unknown-java25@ never serves an
-- @x86_64-linux@, @aarch64-darwin@, or @wasm32-wasi@ lookup, so no
-- cross-target cache poisoning is possible. Compaction sweeps orphaned
-- blobs (present in the archive but unreachable from the live roots)
-- and renders the survivors in 'BlobId' order, so identical inputs
-- compact to byte-identical archives across runs. The fuzzer derives
-- @128+@ corrupt blobs from a fixed seed (bit flips, byte flips,
-- multi-byte patches, truncations, plus fixed magic and version-skew
-- cases) and every variant must be refused by both the index verifier
-- and the in-memory unit loader with zero hangs or crashes.
--
-- Note [PkgCas Slice 10 Multi-Target Isolation and Compaction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'TargetKey' is @(compilerEpoch, targetTriple, rtsAbi)@. The cache
-- key is @(ContentKey, TargetKey)@: lookups compare the full pair, so
-- two targets sharing one content hash hold disjoint artifact entries
-- and a lookup under one triple can never observe another triple's
-- bytes. The artifact bytes themselves are derived deterministically
-- from the full key ('cacheInsert' hashes content with the epoch,
-- triple text, and RTS ABI), so even a key-equality bug would surface
-- as visibly distinct bytes rather than a silent alias.
--
-- Compaction is a mark-and-sweep over content-addressed blobs: the
-- live set is the archive restricted to the root set, rendered as
-- @count <> (blobId <> len <> bytes)*@ with blobs sorted by 'BlobId'
-- bytes. Sorting (not input order) fixes the render order, so the
-- compacted image and its 'compactDigest' are byte-identical across
-- runs and across input permutations. Orphaned blobs (in the archive,
-- absent from the roots) are dropped; roots naming blobs absent from
-- the archive are ignored rather than failing, because a compaction
-- root set may legitimately over-approximate across GC epochs.
--
-- Fuzzing is pure and seeded: 'fuzzCorrupt' maps a fixed seed and an
-- index to a corruption operator, so the @144@-blob corpus is identical
-- on every run. Bit and byte flips land anywhere in the image
-- (header, auth prefix, TOC, or section bodies); every byte of a pack
-- is SHA-covered by the auth prefix or a TOC section digest, so any
-- flip breaks a checked digest. Truncations break the claimed
-- @totalByteSize@ (or the 64-multiple size invariant). Both the index
-- verifier ('PkgCasSlice9.s9VerifyIndex') and the in-memory loader
-- ('PkgCasUnitLoader.openUnitPack') must refuse every variant; a
-- single acceptance is a loud gate failure, never a silent pass.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'sweepArchive'
-- tests blob liveness against one strict 'Set.Set' of root ids
-- instead of a linear 'elem' scan per archived blob. Target-key
-- cache lookups already key a strict 'Map.Map' on the full
-- @(content, target)@ pair. Rendered archives, digests, and
-- refusal behavior are byte-identical.
module PkgCasSlice10
  ( Slice10Error (..)
  , s10Fail
  , s10AbiTag
  , TargetTriple (..)
  , allTargetTriples
  , targetTripleText
  , targetTripleCode
  , targetTripleFromCode
  , TargetKey (..)
  , targetKeyText
  , ContentKey (..)
  , contentKeyOf
  , contentKeyHex
  , ArtifactCache
  , emptyCache
  , cacheInsert
  , cacheLookup
  , cacheTargetsOf
  , Blob (..)
  , blobIdOf
  , sweepArchive
  , renderCompact
  , compactDigest
  , fuzzCount
  , fuzzCorrupt
  , s10VerifyBlob
  , s10VerifyGood
  , s10Unit
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits (shiftL, xor)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word8, Word64)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import qualified PkgCasSlice9 as S9
import PkgCasUnitLoader (openUnitPack)

-- | Attributed Slice 10 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
data Slice10Error = Slice10Error
  { s10Section :: !String
  , s10Off :: !Word64
  , s10Len :: !Word64
  , s10Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
s10Fail :: String -> Word64 -> Word64 -> String -> Either Slice10Error a
s10Fail section off len reason =
  Left (Slice10Error section off len reason)

-- | ABI tag bound into every Slice 10 artifact derivation.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
s10AbiTag :: String
s10AbiTag = "mstg-3.0/pkgcas-slice10/v1"

-- ------------------------------------------------------------ targets

-- | The four supported target triples for Slice 10 isolation.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
data TargetTriple
  = TJvm25
  | TLinuxX64
  | TDarwinAarch64
  | TWasiP1
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every supported triple, in canonical order.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
allTargetTriples :: [TargetTriple]
allTargetTriples = [TJvm25, TLinuxX64, TDarwinAarch64, TWasiP1]

-- | Canonical triple text (the stable 'target_triple' key component).
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
targetTripleText :: TargetTriple -> String
targetTripleText TJvm25 = "jvm-unknown-java25"
targetTripleText TLinuxX64 = "x86_64-linux"
targetTripleText TDarwinAarch64 = "aarch64-darwin"
targetTripleText TWasiP1 = "wasm32-wasi"

-- | Wire code for a triple (@1..4@).
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
targetTripleCode :: TargetTriple -> Word8
targetTripleCode TJvm25 = 1
targetTripleCode TLinuxX64 = 2
targetTripleCode TDarwinAarch64 = 3
targetTripleCode TWasiP1 = 4

-- | Decode a triple wire code, failing closed on unknown codes.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
targetTripleFromCode :: Word8 -> Maybe TargetTriple
targetTripleFromCode c
  | c == 1 = Just TJvm25
  | c == 2 = Just TLinuxX64
  | c == 3 = Just TDarwinAarch64
  | c == 4 = Just TWasiP1
  | otherwise = Nothing

-- | Full isolation key: compiler epoch, target triple, and RTS ABI.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
data TargetKey = TargetKey
  { tkEpoch :: !String
  , tkTriple :: !TargetTriple
  , tkRtsAbi :: !String
  } deriving (Eq, Ord, Show)

-- | Human-readable rendering of a target key.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
targetKeyText :: TargetKey -> String
targetKeyText tk = tkEpoch tk ++ "/" ++ targetTripleText (tkTriple tk) ++ "/" ++ tkRtsAbi tk

-- ------------------------------------------------------------ content keys

-- | A 32-byte content hash over canonical source\/MSTG bytes.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
newtype ContentKey = ContentKey { unContentKey :: B.ByteString }
  deriving (Eq, Ord, Show)

-- | Hash canonical bytes into a content key.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
contentKeyOf :: B.ByteString -> ContentKey
contentKeyOf = ContentKey . sha256

-- | Lowercase hex rendering of a content key.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
contentKeyHex :: ContentKey -> String
contentKeyHex (ContentKey h) = toHexLower h

-- ------------------------------------------------------------ cache

-- | The isolated artifact cache: @(contentKey, targetKey) -> bytes@.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
newtype ArtifactCache = ArtifactCache
  { unArtifactCache :: Map (B.ByteString, TargetKey) B.ByteString
  } deriving (Eq, Show)

-- | The empty cache.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
emptyCache :: ArtifactCache
emptyCache = ArtifactCache Map.empty

-- | Insert the artifact for one @(content, target)@ pair. The stored
-- bytes are derived deterministically from the full key, so distinct
-- targets never alias even if a caller confuses the keys.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
cacheInsert :: ContentKey -> TargetKey -> ArtifactCache -> ArtifactCache
cacheInsert (ContentKey ck) tk (ArtifactCache m) =
  ArtifactCache (Map.insert (ck, tk) (deriveArtifact ck tk) m)

-- | Look up the artifact for one @(content, target)@ pair. A lookup
-- under one triple never observes another triple's bytes: the key
-- comparison covers the full 'TargetKey'.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
cacheLookup :: ContentKey -> TargetKey -> ArtifactCache -> Maybe B.ByteString
cacheLookup (ContentKey ck) tk (ArtifactCache m) = Map.lookup (ck, tk) m

-- | Every target key stored for one content key, in key order.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
cacheTargetsOf :: ContentKey -> ArtifactCache -> [TargetKey]
cacheTargetsOf (ContentKey ck) (ArtifactCache m) =
  [tk | ((ckHere, tk), _bytes) <- Map.toAscList m, ckHere == ck]

-- | Deterministic artifact derivation: @SHA-256(contentKey <> abiTag
-- <> epoch <> tripleText <> rtsAbi)@.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
deriveArtifact :: B.ByteString -> TargetKey -> B.ByteString
deriveArtifact ck tk =
  sha256
    ( ck `B.append` utf8Encode s10AbiTag
        `B.append` utf8Encode (tkEpoch tk)
        `B.append` utf8Encode (targetTripleText (tkTriple tk))
        `B.append` utf8Encode (tkRtsAbi tk)
    )

-- ------------------------------------------------------------ compaction

-- | One content-addressed archive blob.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
data Blob = Blob
  { blobId :: !B.ByteString
  , blobBytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The blob id is the SHA-256 of the blob bytes.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
blobIdOf :: B.ByteString -> B.ByteString
blobIdOf = sha256

-- | Mark-and-sweep: keep exactly the archived blobs whose ids are in
-- the live root set, sorted by blob-id bytes (deterministic order).
-- Roots naming blobs absent from the archive are ignored.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
sweepArchive :: [Blob] -> [B.ByteString] -> [Blob]
sweepArchive archive roots =
  sortBy (comparing blobId) (filter (\b -> blobId b `Set.member` rootSet) archive)
  where
    -- One strict 'Set.Set' build replaces the per-blob linear 'elem'
    -- scan over the roots (see Note [B3 PkgCas Slices Perf]).
    rootSet = Set.fromList roots

-- | Render the live blobs deterministically: @count32 <> (id32 <>
-- len32 <> bytes)*@ over the swept, id-sorted blobs.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
renderCompact :: [Blob] -> B.ByteString
renderCompact blobs =
  renderBuilder
    ( putU32le (fromIntegral (length ordered))
        <> mconcat [renderOne b | b <- ordered]
    )
  where
    ordered = sortBy (comparing blobId) blobs
    renderOne b =
      BB.byteString (blobId b)
        <> putU32le (fromIntegral (B.length (blobBytes b)))
        <> BB.byteString (blobBytes b)

-- | Digest of the compacted rendering.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
compactDigest :: [Blob] -> B.ByteString
compactDigest = sha256 . renderCompact

-- ------------------------------------------------------------ fuzzer

-- | The seeded corpus size: at least @128@ corrupt blobs.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
fuzzCount :: Int
fuzzCount = 144

-- | One step of the seeded generator (Knuth LCG).
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
lcgNext :: Word64 -> Word64
lcgNext s = s * 6364136223846793005 + 1442695040888963407

-- | Overwrite @n@ bytes at an absolute offset.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

-- | Flip one byte (xor @0xFF@) at an absolute offset.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
flipByte :: B.ByteString -> Word64 -> B.ByteString
flipByte bytes off =
  let o = fromIntegral off :: Int
      old = B.take 1 (B.drop o bytes)
   in patchBytes bytes off (B.map (`xor` 0xFF) old)

-- | Derive one corrupt variant from the seed and index. Index @0@
-- corrupts the magic, index @1@ skews the version; the rest alternate
-- single-bit flips, whole-byte flips, 8-byte patches, and seeded
-- truncations. Every variant differs from the input.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
fuzzCorrupt :: Word64 -> B.ByteString -> Int -> B.ByteString
fuzzCorrupt seed bytes idx
  | B.null bytes = B.singleton 0xFF
  | idx == 0 = flipByte bytes 0
  | idx == 1 = patchBytes bytes 0x08 (renderBuilder (putU16le 2))
  | otherwise =
      let total = fromIntegral (B.length bytes) :: Word64
          s1 = lcgNext (seed + fromIntegral idx * 0x9E3779B97F4A7C15)
          s2 = lcgNext s1
          pos = if total == 0 then 0 else s1 `mod` total
       in case idx `mod` 4 of
            0 ->
              let bit = fromIntegral (s2 `mod` 8) :: Int
                  o = fromIntegral pos :: Int
                  old = B.index bytes o
                  newByte = B.singleton (old `xor` (1 `shiftL` bit))
               in patchBytes bytes pos newByte
            1 -> flipByte bytes pos
            2 ->
              let len8 = 8 :: Int
                  start = fromIntegral pos :: Int
                  end = min (B.length bytes) (start + len8)
                  filler = B.pack (take8 (s2 + fromIntegral idx) len8)
               in patchBytes bytes pos (B.take (end - start) filler)
            _otherwise ->
              let keepMin = 1 :: Word64
                  newLen = keepMin + (s2 `mod` (if total <= 1 then 1 else total - 1))
               in B.take (fromIntegral newLen) bytes
  where
    take8 :: Word64 -> Int -> [Word8]
    take8 s n = go s n
      where
        go _ 0 = []
        go sNow k = fromIntegral (sNow `mod` 256) : go (lcgNext sNow) (k - 1)

-- | Refuse one blob through both the index verifier and the in-memory
-- unit loader. 'Right' means the blob was (incorrectly) accepted.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
s10VerifyBlob :: B.ByteString -> Either Slice10Error ()
s10VerifyBlob bytes = do
  case S9.s9VerifyIndex bytes of
    Left err ->
      s10Fail ("s10-index:" ++ S9.s9Section err) (S9.s9Off err) (S9.s9Len err) (S9.s9Reason err)
    Right () -> case openUnitPack bytes of
      Left err ->
        s10Fail ("s10-loader:" ++ pceSection err) (pceOff err) (pceLen err) (pceReason err)
      Right _pack ->
        s10Fail "s10-accept" 0 (fromIntegral (B.length bytes)) "corrupt blob unexpectedly accepted"

-- | Accept one known-good blob through both the index verifier and
-- the in-memory unit loader. 'Left' means the good blob was
-- (incorrectly) refused.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
s10VerifyGood :: B.ByteString -> Either Slice10Error ()
s10VerifyGood bytes = do
  case S9.s9VerifyIndex bytes of
    Left err ->
      s10Fail ("s10-index:" ++ S9.s9Section err) (S9.s9Off err) (S9.s9Len err) (S9.s9Reason err)
    Right () -> case openUnitPack bytes of
      Left err ->
        s10Fail ("s10-loader:" ++ pceSection err) (pceOff err) (pceLen err) (pceReason err)
      Right _pack -> Right ()

-- ------------------------------------------------------------ fixture unit

-- | Deterministic 32-byte content hash from a label.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

-- | Small genuine pack backing the isolation drill: one module, two
-- symbols, one code atom keyed by a caller-supplied interface label.
-- See Note [PkgCas Slice 10 Multi-Target Isolation and Compaction].
s10Unit :: String -> PkgCasUnit
s10Unit iface =
  PkgCasUnit
    { puUnitId = "s10-user-1.0.0"
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash iface
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "s10-user" "S10" 1 0 0]
    , puSccs =
        [ SccSpec
            { sccModPkg = "s10-user"
            , sccModName = "S10"
            , sccOcc = occ
            , sccNs = NsValue
            , sccKind = KindValue
            , sccVis = 1
            , sccHole = False
            , sccArity = 0
            , sccInline = 0
            , sccFixity = 0
            , sccSafe = 0
            , sccDemand = 0
            , sccCprTag = 0
            , sccRoles = []
            , sccBangs = []
            , sccPragFlags = 0
            , sccPragRefs = []
            , sccTypePayload = utf8Encode ("type:" ++ occ)
            , sccUnfolding = utf8Encode ("bcore:" ++ occ)
            , sccSem = mkHash ("sem:s10-user:S10:" ++ occ)
            , sccMstg = mkHash ("mstg:s10-user:S10:" ++ occ)
            , sccDoc = Nothing
            }
        | occ <- ["f", "g"]
        ]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }
