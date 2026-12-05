-- SPDX-License-Identifier: Apache-2.0
-- | Slice 12: deterministic chunk compression framing, content-defined
-- chunk deduplication across Boot-207 upgrades, and reachability-safe
-- mark-and-sweep GC for @.pkg-cas@ chunk stores.
--
-- The compression codec frames one canonical chunk payload as either a
-- 'RawFrame' or a bounded deterministic 'RleFrame': the 52-byte header
-- carries @SHA-256@ over the uncompressed canonical bytes plus the
-- claimed (uncompressed) and stored lengths, so every corrupt frame
-- fails closed. Decoding is size-capped twice: the claimed length must
-- stay under 'maxChunkBytes' and inside 'maxExpansionRatio' times the
-- stored length, which bounds every decompression bomb before a single
-- output byte is materialized. The encoder is canonical (greedy longest
-- match), so identical inputs frame to byte-identical outputs.
--
-- The deduplication index keys chunks by content hash across whole Boot-207
-- module epochs: a single-function body edit changes exactly one chunk,
-- the other 206 epoch chunks reuse their existing index entries.
--
-- GC is a mark-and-sweep over the chunk reference graph: 'planCasGc'
-- marks the transitive closure of the pinned root manifest\/epoch ids
-- (failing closed on dangling roots, corrupt widths, and dangling
-- interior references, while terminating on reference cycles) and
-- 'executeCasGc' sweeps every unreferenced orphan without touching the
-- bytes of a live chunk.
--
-- Positive (+): codec round-trips on a valid boundary corpus, RLE
-- shrink on repetitive payloads, canonical re-encoding, Boot-207
-- single-edit reuse of 206\/207 chunks, and a sweep that retains exactly
-- the reachable set with byte-identical live chunks. Negative (-):
-- decompression bombs, oversized claimed lengths, dangling root manifest
-- hashes, corrupt GC root widths, truncated frame headers, and
-- post-decompress hash mismatches are all refused. Regression: identical
-- inputs render byte-identical frames, index digests, and GC plans.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'executeCasGc'
-- sweeps against one strict 'Set.Set' of live ids instead of a
-- linear 'elem' scan per indexed chunk; the mark loop already walks
-- with 'Set' worklists and the planner already partitions with a
-- live 'Set.Set'. Frames, digests, plans, and refusals are
-- byte-identical.
--
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
module PkgCasSlice12
  ( Slice12Error (..)
  , s12Fail
  , s12AbiTag
  , s12FrameMagic
  , s12FrameVersion
  , s12HeaderSize
  , maxChunkBytes
  , maxExpansionRatio
  , FrameKind (..)
  , frameKindCode
  , frameKindFromCode
  , frameKindOf
  , encodeFrame
  , decodeFrame
  , Chunk12 (..)
  , chunkId12
  , mkChunk12
  , checkChunkPath
  , DedupIndex (..)
  , emptyIndex
  , indexInsert
  , indexLookup
  , indexIds
  , indexSize
  , indexDigest
  , UpgradeReport (..)
  , upgradeEpoch
  , boot207ModuleCount
  , boot207EditedModule
  , boot207EpochV1
  , boot207EpochV2
  , GcPlan (..)
  , planCasGc
  , executeCasGc
  , gcPlanDigest
  , s12GcFixture
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits ((.|.))
import Data.List (sort, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word64)
import PkgCasFormat
import PkgCasHash (sha256)

-- Note [PkgCas Slice 12 Compression Deduplication and GC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A chunk is a named canonical MSTG payload plus the chunk ids it
-- references; its identity is @SHA-256@ over the payload bytes alone,
-- so two epochs agree on a chunk exactly when they agree on the bytes
-- (content-defined deduplication). The compression frame is one
-- contiguous image: a 52 B header (8 B magic @"PCSCMP12"@, u16 version
-- @1@, u8 kind @0@ raw \/ @1@ RLE, u8 reserved @0@, u32 claimed
-- uncompressed length, u32 stored length, 32 B digest over the
-- uncompressed bytes) followed by the stored payload. The RLE token
-- stream is canonical: a control byte below @0x80@ opens a literal run
-- of @(ctrl + 1)@ bytes (1..128), a control byte at or above @0x80@
-- repeats the next byte @((ctrl - 0x80) + 3)@ times (3..130); the
-- encoder greedily emits a repeat token whenever a run of three or
-- more equal bytes starts, otherwise it accumulates literals (at most
-- 128) up to the next such run. Every repeat token expands at most
-- @65x@ (2 stored bytes to 130 decoded bytes) while literal tokens
-- contract, so any decodable stream expands at most @65x@ overall and
-- the 'maxExpansionRatio' cap (@128x@) admits every encoder output
-- while bounding bombs; the absolute 'maxChunkBytes' cap (@8 MiB@)
-- bounds materialization even for tiny stored payloads. Decoding
-- checks the header shape first, then the claimed length against both
-- caps, then decodes with exact-length fuel (overrun and trailing
-- bytes fail closed), and finally compares the digest, so a flipped
-- payload byte surfaces as @"s12-digest"@ even when framing parses.
-- GC roots are pinned manifest\/epoch chunk ids: 'planCasGc' rejects
-- non-32-byte roots (corrupt set) and unknown roots (dangling manifest
-- hash) before marking, walks references with a visited set (cycles
-- terminate and stay live when reachable), rejects dangling interior
-- references instead of silently dropping them, and renders live and
-- garbage sets in ascending id order. 'executeCasGc' restricts the
-- index map to the live set; Haskell values are immutable, so live
-- chunk bytes cannot change under the sweep.

-- | Attributed Slice 12 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
data Slice12Error = Slice12Error
  { s12Section :: !String
  , s12Off :: !Word64
  , s12Len :: !Word64
  , s12Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12Fail :: String -> Word64 -> Word64 -> String -> Either Slice12Error a
s12Fail section off len reason =
  Left (Slice12Error section off len reason)

-- | ABI tag bound into every Slice 12 derivation.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12AbiTag :: String
s12AbiTag = "mstg-3.0/pkgcas-slice12/v1"

-- | 8-byte frame magic @"PCSCMP12"@ at offset @0x00@.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12FrameMagic :: B.ByteString
s12FrameMagic = B.pack [0x50, 0x43, 0x53, 0x43, 0x4D, 0x50, 0x31, 0x32]

-- | Frame version at offset @0x08@.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12FrameVersion :: Word16
s12FrameVersion = 1

-- | Fixed frame header size (magic through digest).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12HeaderSize :: Word64
s12HeaderSize = 52

-- | Absolute cap on the claimed uncompressed length (8 MiB). Larger
-- claims fail closed as decompression bombs before decoding starts.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
maxChunkBytes :: Word64
maxChunkBytes = 8 * 1024 * 1024

-- | Relative cap: the claimed length may not exceed 128 times the
-- stored length. Every canonical encoder output expands at most 65x,
-- so valid frames always pass while bombs fail closed early.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
maxExpansionRatio :: Word64
maxExpansionRatio = 128

-- | Maximum member-name length in UTF-8 bytes (fail closed above it).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
maxChunkNameBytes :: Int
maxChunkNameBytes = 256

-- | Lift a 'PkgCasError' codec check without losing its attribution.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
liftFmt :: Either PkgCasError a -> Either Slice12Error a
liftFmt result = case result of
  Right a -> Right a
  Left err ->
    Left (Slice12Error (pceSection err) (pceOff err) (pceLen err) (pceReason err))

-- ------------------------------------------------------------ frame kinds

-- | The two deterministic frame kinds.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
data FrameKind = RawFrame | RleFrame
  deriving (Eq, Show)

-- | Wire code for a frame kind (@0@ raw, @1@ RLE).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
frameKindCode :: FrameKind -> Word8
frameKindCode RawFrame = 0
frameKindCode RleFrame = 1

-- | Decode a frame-kind wire code, rejecting anything else.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
frameKindFromCode :: Word8 -> Maybe FrameKind
frameKindFromCode code
  | code == 0 = Just RawFrame
  | code == 1 = Just RleFrame
  | otherwise = Nothing

-- ------------------------------------------------------------ RLE codec

-- | Length of the equal-byte run starting at an offset, capped at the
-- given bound (at least 1: the anchor byte always matches itself).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
runLenAt :: B.ByteString -> Int -> Int -> Int
runLenAt input off cap = loop 1
  where
    total = B.length input
    anchor = B.index input off
    loop n
      | n >= cap = cap
      | off + n >= total = n
      | B.index input (off + n) == anchor = loop (n + 1)
      | otherwise = n

-- | Literal span starting at an offset: at least one byte, at most the
-- cap, stopping exactly where a repeat run of three or more begins.
-- Only called where no such run starts, so the span is never empty.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
litLenAt :: B.ByteString -> Int -> Int -> Int
litLenAt input off cap = loop 1
  where
    total = B.length input
    loop n
      | n >= cap = cap
      | runLenAt input (off + n) (min 130 (total - (off + n))) >= 3 = n
      | otherwise = loop (n + 1)

-- | Canonical greedy RLE encoding of arbitrary bytes (total: the
-- recursion advances by at least one byte per step).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
rleEncode :: B.ByteString -> B.ByteString
rleEncode input = renderBuilder (go 0)
  where
    total = B.length input
    go off
      | off >= total = mempty
      | otherwise =
          let run = runLenAt input off (min 130 (total - off))
           in if run >= 3
                then
                  BB.word8 (0x80 .|. fromIntegral (run - 3))
                    <> BB.word8 (B.index input off)
                    <> go (off + run)
                else
                  let lit = litLenAt input off (min 128 (total - off))
                   in BB.word8 (fromIntegral (lit - 1))
                        <> BB.byteString (B.take lit (B.drop off input))
                        <> go (off + lit)

-- | Decode one RLE token stream with exact-length fuel: the decoded
-- output must reach exactly the claimed length with no overrun and no
-- trailing stored bytes.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
decodeTokens :: B.ByteString -> Word64 -> Either Slice12Error B.ByteString
decodeTokens stored claimed = go 0 0 mempty
  where
    total = fromIntegral (B.length stored) :: Word64
    go off made acc
      | off == total =
          if made == claimed
            then Right (renderBuilder acc)
            else s12Fail "s12-frame" off claimed "stored payload exhausted before claimed length"
      | made >= claimed =
          s12Fail "s12-frame" off (total - off) "stored payload has trailing bytes past claimed length"
      | otherwise =
          let ctrl = B.index stored (fromIntegral off)
           in if ctrl < 0x80
                then
                  let n = fromIntegral ctrl + 1 :: Word64
                   in if made + n > claimed
                        then s12Fail "s12-bomb" off n "literal run overruns claimed length"
                        else
                          if off + 1 + n > total
                            then s12Fail "s12-frame" off n "literal run truncated"
                            else
                              go
                                (off + 1 + n)
                                (made + n)
                                (acc <> BB.byteString (B.take (fromIntegral n) (B.drop (fromIntegral (off + 1)) stored)))
                else
                  let n = fromIntegral (ctrl - 0x80) + 3 :: Word64
                   in if made + n > claimed
                        then s12Fail "s12-bomb" off n "repeat run overruns claimed length"
                        else
                          if off + 1 >= total
                            then s12Fail "s12-frame" off 1 "repeat value byte truncated"
                            else
                              go
                                (off + 2)
                                (made + n)
                                ( acc
                                    <> BB.byteString
                                      (B.replicate (fromIntegral n) (B.index stored (fromIntegral (off + 1))))
                                )

-- ------------------------------------------------------------ frame codec

-- | Encode one canonical chunk payload: RLE when it strictly shrinks
-- the payload, raw otherwise. Empty payloads always frame raw.
-- Oversized inputs fail closed before framing.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
encodeFrame :: B.ByteString -> Either Slice12Error B.ByteString
encodeFrame raw = do
  let claimed = fromIntegral (B.length raw) :: Word64
  if claimed > maxChunkBytes
    then s12Fail "s12-bomb" 0 claimed "chunk exceeds maximum compressible size"
    else Right (renderBuilder (header <> BB.byteString stored))
  where
    rle = rleEncode raw
    useRle = not (B.null raw) && B.length rle < B.length raw
    kind = if useRle then RleFrame else RawFrame
    stored = if useRle then rle else raw
    storedLen = fromIntegral (B.length stored) :: Word64
    claimedLen = fromIntegral (B.length raw) :: Word64
    header =
      BB.byteString s12FrameMagic
        <> BB.word8 (fromIntegral s12FrameVersion)
        <> BB.word8 0
        <> BB.word8 (frameKindCode kind)
        <> BB.word8 0
        <> BB.byteString (renderBuilder (putU32le (fromIntegral claimedLen)))
        <> BB.byteString (renderBuilder (putU32le (fromIntegral storedLen)))
        <> BB.byteString (sha256 raw)

-- | Slice one bounded span out of a frame image.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12Slice :: B.ByteString -> String -> Word64 -> Word64 -> Either Slice12Error B.ByteString
s12Slice bytes section off len = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftFmt (checkRange section total off len)
  return (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes))

-- | Decode one frame back to its canonical uncompressed bytes,
-- verifying shape, size caps, exact-length decoding, and the digest.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
decodeFrame :: B.ByteString -> Either Slice12Error B.ByteString
decodeFrame bytes = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftFmt (checkRange "s12-frame" total 0 s12HeaderSize)
  magic <- s12Slice bytes "s12-frame" 0 8
  if magic == s12FrameMagic
    then Right ()
    else s12Fail "s12-frame" 0 8 "bad frame magic"
  ver <- liftFmt (getU16le bytes 8)
  if ver == s12FrameVersion
    then Right ()
    else s12Fail "s12-version" 8 2 "unsupported frame version"
  kind <- case frameKindFromCode (B.index bytes 10) of
    Just found -> Right found
    Nothing -> s12Fail "s12-frame" 10 1 "unknown frame kind"
  if B.index bytes 11 == 0
    then Right ()
    else s12Fail "s12-frame" 11 1 "nonzero reserved byte"
  claimed32 <- liftFmt (getU32le bytes 12)
  stored32 <- liftFmt (getU32le bytes 16)
  let claimed = fromIntegral claimed32 :: Word64
      stored = fromIntegral stored32 :: Word64
  wantDigest <- s12Slice bytes "s12-frame" 20 32
  let pbase = s12HeaderSize
  if pbase + stored < pbase
    then s12Fail "s12-frame" 16 4 "stored length wraps"
    else Right ()
  liftFmt (checkRange "s12-frame" total pbase stored)
  if claimed > maxChunkBytes
    then s12Fail "s12-bomb" 12 4 "claimed length exceeds maximum chunk size"
    else Right ()
  if stored == 0
    then
      if claimed == 0
        then Right ()
        else s12Fail "s12-bomb" 12 4 "nonzero claimed length with empty stored payload"
    else
      if claimed > stored * maxExpansionRatio
        then s12Fail "s12-bomb" 12 4 "claimed length exceeds expansion-ratio cap"
        else Right ()
  payload <- s12Slice bytes "s12-payload" pbase stored
  raw <- case kind of
    RawFrame ->
      if claimed == stored
        then Right payload
        else s12Fail "s12-frame" 12 4 "raw frame claimed length differs from stored length"
    RleFrame -> decodeTokens payload claimed
  if sha256 raw == wantDigest
    then Right raw
    else s12Fail "s12-digest" pbase stored "post-decompress digest mismatch"

-- | Inspect the frame kind stamped in a frame header (shape-checked).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
frameKindOf :: B.ByteString -> Either Slice12Error FrameKind
frameKindOf bytes = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftFmt (checkRange "s12-frame" total 0 s12HeaderSize)
  magic <- s12Slice bytes "s12-frame" 0 8
  if magic == s12FrameMagic
    then Right ()
    else s12Fail "s12-frame" 0 8 "bad frame magic"
  case frameKindFromCode (B.index bytes 10) of
    Just found -> Right found
    Nothing -> s12Fail "s12-frame" 10 1 "unknown frame kind"

-- ------------------------------------------------------------ chunk paths

-- | Split a member path on @/@ (total: no partial indexing).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
splitChunkSlash :: String -> [String]
splitChunkSlash s = go s []
  where
    go rest acc = case break (== '/') rest of
      (seg, []) -> reverse (seg : acc)
      (seg, _ : rest2) -> go rest2 (seg : acc)

-- | Validate path segments (non-empty, never dot or dot-dot).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
checkChunkSegments :: [String] -> Either Slice12Error ()
checkChunkSegments segs = case segs of
  [] -> Right ()
  (seg : rest)
    | null seg -> s12Fail "s12-path" 0 1 "empty path segment"
    | seg == "." -> s12Fail "s12-path" 0 1 "dot path segment"
    | seg == ".." -> s12Fail "s12-path" 0 2 "parent-traversal path segment"
    | otherwise -> checkChunkSegments rest

-- | Validate a chunk member path: relative, @/@-separated, no @\\@,
-- no NUL, no empty\/dot\/dot-dot segments, at most 256 UTF-8 bytes.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
checkChunkPath :: String -> Either Slice12Error ()
checkChunkPath name = case name of
  [] -> s12Fail "s12-path" 0 0 "empty member path"
  (c : _)
    | c == '/' -> s12Fail "s12-path" 0 1 "absolute member path"
    | '\\' `elem` name -> s12Fail "s12-path" 0 1 "backslash in member path"
    | '\0' `elem` name -> s12Fail "s12-path" 0 1 "NUL byte in member path"
    | B.length (utf8Encode name) > maxChunkNameBytes ->
        s12Fail "s12-path" 0 (fromIntegral (length name)) "member name too long"
    | otherwise -> checkChunkSegments (splitChunkSlash name)

-- ------------------------------------------------------------ chunks

-- | One content-addressed chunk: a member name, the chunk ids it
-- references, and the canonical payload bytes.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
data Chunk12 = Chunk12
  { c12Name :: !String
  , c12Refs :: ![B.ByteString]
  , c12Bytes :: !B.ByteString
  } deriving (Eq, Show)

-- | The chunk id is @SHA-256@ over the payload bytes.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
chunkId12 :: Chunk12 -> B.ByteString
chunkId12 = sha256 . c12Bytes

-- | Build a chunk, validating the member path and reference widths.
-- References are stored in ascending order (canonical).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
mkChunk12 :: String -> [B.ByteString] -> B.ByteString -> Either Slice12Error Chunk12
mkChunk12 name refs payload = do
  checkChunkPath name
  mapM_ checkRef refs
  return (Chunk12 name (sort refs) payload)
  where
    checkRef ref
      | B.length ref == 32 = Right ()
      | otherwise = s12Fail "s12-ref" 0 (fromIntegral (B.length ref)) "reference is not a 32-byte chunk hash"

-- ------------------------------------------------------------ dedup index

-- | The content-defined deduplication index: chunk id to chunk.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
newtype DedupIndex = DedupIndex { unIndex :: Map B.ByteString Chunk12 }
  deriving (Eq, Show)

-- | The empty index.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
emptyIndex :: DedupIndex
emptyIndex = DedupIndex Map.empty

-- | Insert one chunk, reporting whether its id was already indexed
-- (a reuse) or is genuinely new.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
indexInsert :: Chunk12 -> DedupIndex -> (DedupIndex, Bool)
indexInsert chunk (DedupIndex m) =
  let cid = chunkId12 chunk
   in case Map.lookup cid m of
        Just _known -> (DedupIndex m, True)
        Nothing -> (DedupIndex (Map.insert cid chunk m), False)

-- | Look up one chunk by id.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
indexLookup :: DedupIndex -> B.ByteString -> Maybe Chunk12
indexLookup (DedupIndex m) cid = Map.lookup cid m

-- | Every indexed id in ascending order (deterministic).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
indexIds :: DedupIndex -> [B.ByteString]
indexIds (DedupIndex m) = Map.keys m

-- | The number of indexed chunks.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
indexSize :: DedupIndex -> Int
indexSize (DedupIndex m) = Map.size m

-- | Deterministic digest of the whole index: the chunk count plus
-- every id in ascending order.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
indexDigest :: DedupIndex -> B.ByteString
indexDigest idx =
  sha256
    ( renderBuilder
        ( putU32le (fromIntegral (indexSize idx))
            <> mconcat [BB.byteString cid | cid <- indexIds idx]
        )
    )

-- | The outcome of indexing one epoch: total chunks offered, chunks
-- already present (reused), and genuinely new chunks (added).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
data UpgradeReport = UpgradeReport
  { upTotal :: !Int
  , upReused :: !Int
  , upAdded :: !Int
  } deriving (Eq, Show)

-- | Index one epoch of chunks, counting reuse versus additions.
-- Deterministic: the report depends only on chunk bytes, never on
-- input order (ids are content hashes; the map is order-insensitive).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
upgradeEpoch :: DedupIndex -> [Chunk12] -> (DedupIndex, UpgradeReport)
upgradeEpoch start chunks = foldr step (start, UpgradeReport 0 0 0) (sortBy (comparing chunkId12) chunks)
  where
    step chunk (idx, rep) =
      let (idx2, reused) = indexInsert chunk idx
          rep2 =
            UpgradeReport
              (upTotal rep + 1)
              (upReused rep + if reused then 1 else 0)
              (upAdded rep + if reused then 0 else 1)
       in (idx2, rep2)

-- ------------------------------------------------------------ Boot-207 epochs

-- | The Boot-207 module count covered by the dedup drill.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207ModuleCount :: Int
boot207ModuleCount = 207

-- | The single module whose function body changes between epochs.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207EditedModule :: Int
boot207EditedModule = 100

-- | Three-digit zero-padded module index text.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
pad3 :: Int -> String
pad3 n = [digit (n `div` 100), digit ((n `div` 10) `mod` 10), digit (n `mod` 10)]
  where
    digit d = toEnum (fromEnum '0' + d)

-- | Canonical MSTG payload for one Boot-207 module at one body version.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207Payload :: Int -> Int -> B.ByteString
boot207Payload modIx ver =
  utf8Encode ("boot207:module:" ++ pad3 modIx ++ ":body:v" ++ show ver ++ ":canonical-mstg")

-- | Build one Boot-207 epoch: the version selector maps each module
-- index to its function-body version.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207Epoch :: (Int -> Int) -> Either Slice12Error [Chunk12]
boot207Epoch verOf =
  traverse buildOne [0 .. boot207ModuleCount - 1]
  where
    buildOne modIx =
      mkChunk12
        ("boot207/M" ++ pad3 modIx ++ ".mstg")
        []
        (boot207Payload modIx (verOf modIx))

-- | The base epoch: every module at body version 1.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207EpochV1 :: Either Slice12Error [Chunk12]
boot207EpochV1 = boot207Epoch (\_ix -> 1)

-- | The upgraded epoch: one function body moves to version 2, every
-- other module is byte-identical to version 1.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
boot207EpochV2 :: Either Slice12Error [Chunk12]
boot207EpochV2 = boot207Epoch (\ix -> if ix == boot207EditedModule then 2 else 1)

-- ------------------------------------------------------------ mark-and-sweep GC

-- | A GC decision: the live ids reachable from the pinned roots and
-- the garbage ids eligible for reclamation, both ascending.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
data GcPlan = GcPlan
  { gcLive :: ![B.ByteString]
  , gcGarbage :: ![B.ByteString]
  } deriving (Eq, Show)

-- | Validate one GC root: 32-byte widths only; unknown ids are
-- dangling root manifest hashes and fail closed.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
checkRoot :: DedupIndex -> B.ByteString -> Either Slice12Error ()
checkRoot idx root
  | B.length root /= 32 =
      s12Fail "s12-root" 0 (fromIntegral (B.length root)) "corrupt GC root set: reference is not a 32-byte chunk hash"
  | otherwise = case indexLookup idx root of
      Just _known -> Right ()
      Nothing -> s12Fail "s12-root" 0 32 "dangling root manifest hash"

-- | Mark the transitive closure of the roots over the chunk reference
-- graph. Visited ids terminate reference cycles; dangling interior
-- references fail closed instead of being silently dropped.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
markLive :: DedupIndex -> [B.ByteString] -> Either Slice12Error [B.ByteString]
markLive idx roots = go Set.empty roots
  where
    go seen work = case work of
      [] -> Right (Set.toAscList seen)
      (cid : rest)
        | cid `Set.member` seen -> go seen rest
        | otherwise -> case indexLookup idx cid of
            Nothing ->
              s12Fail "s12-gc" 0 32 "dangling interior reference during GC mark"
            Just chunk -> do
              mapM_ checkWidth (c12Refs chunk)
              go (Set.insert cid seen) (c12Refs chunk ++ rest)
    checkWidth ref
      | B.length ref == 32 = Right ()
      | otherwise =
          s12Fail "s12-gc" 0 (fromIntegral (B.length ref)) "corrupt interior reference width during GC mark"

-- | Plan a mark-and-sweep collection: every chunk reachable from the
-- pinned root manifest\/epoch ids stays live, everything else is
-- garbage. Fails closed on corrupt or dangling roots.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
planCasGc :: DedupIndex -> [B.ByteString] -> Either Slice12Error GcPlan
planCasGc idx roots = do
  mapM_ (checkRoot idx) roots
  live <- markLive idx (Set.toAscList (Set.fromList roots))
  let liveSet = Set.fromList live
      garbage = [cid | cid <- indexIds idx, not (cid `Set.member` liveSet)]
  return (GcPlan live garbage)

-- | Execute a GC plan: sweep every garbage chunk. Live chunks keep
-- their exact bytes (Haskell values are immutable; the sweep only
-- restricts the index map).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
executeCasGc :: DedupIndex -> GcPlan -> DedupIndex
executeCasGc (DedupIndex m) plan =
  DedupIndex (Map.filterWithKey (\cid _chunk -> cid `Set.member` liveSet) m)
  where
    -- One strict 'Set.Set' build replaces the per-chunk linear 'elem'
    -- scan over the live set (see Note [B3 PkgCas Slices Perf]).
    liveSet = Set.fromList (gcLive plan)

-- | Deterministic digest of a GC plan: live count, live ids, garbage
-- count, garbage ids, all in ascending order.
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
gcPlanDigest :: GcPlan -> B.ByteString
gcPlanDigest plan =
  sha256
    ( renderBuilder
        ( putU32le (fromIntegral (length (gcLive plan)))
            <> mconcat [BB.byteString cid | cid <- gcLive plan]
            <> putU32le (fromIntegral (length (gcGarbage plan)))
            <> mconcat [BB.byteString cid | cid <- gcGarbage plan]
        )
    )

-- ------------------------------------------------------------ GC fixture

-- | Fixture payloads (the single source of fixture bytes).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12PayloadBase, s12PayloadFeat, s12PayloadApp, s12PayloadManifest :: B.ByteString
s12PayloadBase = utf8Encode "s12-payload:base:v1:canonical-mstg-chunk"
s12PayloadFeat = utf8Encode "s12-payload:feat:v1:depends-on-base"
s12PayloadApp = utf8Encode "s12-payload:app:v1:depends-on-feat-base"
s12PayloadManifest = utf8Encode "s12-payload:manifest:v1:pins-app-epoch"

-- | Fixture orphan and unreachable-cycle payloads (reclaimable).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12PayloadOld1, s12PayloadOld2, s12PayloadU1, s12PayloadU2 :: B.ByteString
s12PayloadOld1 = utf8Encode "s12-payload:old1:v1:orphaned-chunk"
s12PayloadOld2 = utf8Encode "s12-payload:old2:v1:orphaned-chunk"
s12PayloadU1 = utf8Encode "s12-payload:u1:v1:unreachable-cycle-a"
s12PayloadU2 = utf8Encode "s12-payload:u2:v1:unreachable-cycle-b"

-- | The GC fixture: an index holding a live manifest\/app\/feat\/base
-- chain (the pinned epoch), two plain orphans, and one unreachable
-- two-cycle, plus the pinned roots, the expected live set, and the
-- expected garbage set (all ascending).
-- See Note [PkgCas Slice 12 Compression Deduplication and GC].
s12GcFixture
  :: Either Slice12Error (DedupIndex, [B.ByteString], [B.ByteString], [B.ByteString])
s12GcFixture = do
  let baseId = sha256 s12PayloadBase
      featId = sha256 s12PayloadFeat
      appId = sha256 s12PayloadApp
      u1Id = sha256 s12PayloadU1
      u2Id = sha256 s12PayloadU2
  base <- mkChunk12 "s12/base.mstg" [] s12PayloadBase
  feat <- mkChunk12 "s12/feat.mstg" [baseId] s12PayloadFeat
  app <- mkChunk12 "s12/app.mstg" [featId, baseId] s12PayloadApp
  manifest <- mkChunk12 "s12/manifest.mstg" [appId] s12PayloadManifest
  old1 <- mkChunk12 "s12/old1.mstg" [] s12PayloadOld1
  old2 <- mkChunk12 "s12/old2.mstg" [] s12PayloadOld2
  u1 <- mkChunk12 "s12/u1.mstg" [u2Id] s12PayloadU1
  u2 <- mkChunk12 "s12/u2.mstg" [u1Id] s12PayloadU2
  let chunks = [base, feat, app, manifest, old1, old2, u1, u2]
      idx = DedupIndex (Map.fromList [(chunkId12 c, c) | c <- chunks])
      manifestId = chunkId12 manifest
      live = sort [manifestId, appId, featId, baseId]
      garbage = sort [sha256 s12PayloadOld1, sha256 s12PayloadOld2, u1Id, u2Id]
  return (idx, [manifestId], live, garbage)
