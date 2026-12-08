-- SPDX-License-Identifier: Apache-2.0
-- | Slice 17: canonical trained-dictionary framed delta compression for
-- @.pkg-cas@ objects (ZSTD-style LZ77+Huffman canonical frame framing
-- with pre-compression MSTG SHA-256 content addressing) with
-- anti-zip-bomb and corrupt-stream fuzz hardening.
--
-- A canonical shared token dictionary is trained deterministically
-- over Boot-207 binary snapshots ('trainCanonicalDict', pinned by
-- @dict_sha256@). 'encodeCompressedCas' compresses one canonical MSTG
-- payload with LZ77 dictionary matches, sliding-window back-references,
-- and dictionary-derived canonical Huffman-coded literals, then frames
-- the result. 'decodeCompressedCas' reverses the frame.
--
-- The CAS object key ALWAYS hashes the uncompressed canonical payload
-- ('casObjectKey17' is @SHA-256@ over the uncompressed bytes, never
-- over the compressed frame); the frame header additionally binds
-- @dict_sha256@ and @uncompressed_len@, so a frame decoded under the
-- wrong dictionary or with a forged length fails closed. A strict
-- decompressed-size ceiling ('maxDecompressBytes17') is enforced before
-- any allocation, and XXH3-64 plus SHA-256 checksums over the
-- uncompressed payload are verified after assembly. Every corrupt,
-- truncated, or bomb input is refused with an attributed section and
-- zero acceptances, zero crashes, zero hangs.
--
-- Positive (+): training is deterministic (identical corpora pin
-- identical @dict_sha256@ digests); every Boot-207 blob round-trips
-- bit-identically; repeated encodes are byte-identical; the CAS key
-- equals @SHA-256@ of the uncompressed payload. Negative (-): empty
-- or oversized corpora and payloads, corrupt magic\/version\/flags,
-- dictionary mismatch, decompressed-size ceiling breach, checksum
-- mismatch, length mismatch, corrupt op tags, illegal match
-- parameters, truncated op streams, trailing garbage, and non-zero
-- Huffman padding are all refused. Regression: retraining and
-- re-encoding digest byte-identically.
--
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
module PkgCasSlice17
  ( Slice17Error (..)
  , s17Fail
  , s17AbiTag
  , s17MstgAbiVersion
  , s17FrameMagic
  , s17FrameVersion
  , s17HeaderLen
  , maxDecompressBytes17
  , maxDictBytes17
  , maxDictEntries17
  , dictTokenLen17
  , maxTrainBlobs17
  , maxTrainBytes17
  , maxCompressedBytes17
  , maxFrameOps17
  , maxLiteralRun17
  , dictWindow17
  , minMatchLen17
  , maxMatchLen17
  , CanonicalDict (..)
  , trainCanonicalDict
  , dictDigest17
  , dictEntryCount17
  , casObjectKey17
  , encodeCompressedCas
  , decodeCompressedCas
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sort, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word8, Word32, Word64)
import PkgCasFormat (putU32le, putU64le, renderBuilder, utf8Encode)
import PkgCasHash (sha256, xxh3_64)

-- Note [PkgCas Slice 17 Canonical Dictionary Compression]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A trained dictionary ('CanonicalDict') is the deterministic bridge
-- between Boot-207 binary snapshots (@.mstg@\/@.hi@ bytes) and the
-- framed compressed CAS object. Training ('trainCanonicalDict')
-- counts every 8-byte gram across the corpus, keeps the
-- 'maxDictEntries17' most frequent grams (frequency descending, byte
-- ascending for ties), and stores them in ascending order: the entry
-- list, the concatenated entry bytes, and the byte-frequency-derived
-- canonical Huffman code lengths are all pure functions of the
-- corpus, so identical corpora train byte-identical dictionaries.
-- The dictionary digest ('dictDigest17') is @SHA-256@ over the ABI
-- tag, the entry count, and every entry in order; it pins the frame
-- header (@dict_sha256@), so a frame decoded under any other
-- dictionary fails closed with @s17-dict@ before any payload byte is
-- trusted.
--
-- Content addressing is pre-compression: the CAS object key
-- ('casObjectKey17') is @SHA-256@ over the uncompressed canonical
-- payload, never over the compressed frame. Two compressors (or two
-- dictionary generations) agree on the key exactly when they agree on
-- the payload bytes; the frame header additionally binds
-- @dict_sha256@ and @uncompressed_len@, so a key lookup that lands
-- on a foreign or forged frame refuses instead of mis-decoding.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'buildOffsetIndex'
-- and the 'matchPass' output index prepend offsets (cons-lists, one
-- strict 'Map.Map' insert per gram) instead of per-key
-- 'Map.insertWith (++)' concatenations, which copy the whole posting
-- list on every insert. Newest-first storage is also what the probe
-- spec demands ('recentPositions' takes the newest candidates; ties
-- keep the most recent offset / smallest distance), so the encoded
-- bytes stay deterministic and round-trip. Grams, bytes, digests,
-- frames, and refusals keep their exact meaning.
--
-- The frame layout is fixed and canonical (all integers little
-- endian): magic @PC17@ (4 bytes), version @u32@ (1), flags @u32@
-- (reserved, must be zero), @dict_sha256@ (32 bytes),
-- @uncompressed_len@ @u64@, @xxh3_64@ of the uncompressed payload
-- @u64@, @sha256@ of the uncompressed payload (32 bytes),
-- @compressed_len@ @u32@ (the exact op-section length), then the op
-- section: an op count @u32@ followed by that many ops. A literal op
-- (@0x00@) carries a @u32@ length, a @u32@ Huffman bit length, and the
-- canonical-Huffman-packed literal bytes (MSB-first, zero padding in
-- the final byte); a dictionary-match op (@0x01@) carries a @u32@
-- dictionary offset and a @u32@ length; a back-reference op (@0x02@)
-- carries a @u32@ backward distance and a @u32@ length with
-- memmove-style overlapping semantics. There is exactly one encoding
-- for every payload under a fixed dictionary (greedy longest match,
-- dictionary preferred on ties, literals flushed in @<= 4096@-byte
-- runs), so repeated encodes are byte-identical.
--
-- Huffman coding is dictionary-derived, not per-frame: the canonical
-- code lengths come from the training-corpus byte frequencies (@+1@
-- smoothing keeps every symbol live), so the decoder rebuilds the
-- identical code from the pinned dictionary and no table travels in
-- the frame. Codes are canonical (ascending by length then symbol),
-- packed MSB-first; non-zero final-byte padding, truncated
-- bitstreams, and unknown op tags all fail closed.
--
-- Bomb hardening is structural. 'maxDecompressBytes17' (8 MiB) is
-- checked against the declared @uncompressed_len@ before any output
-- allocation, and re-checked as every op appends (no single op may
-- push the assembly past the declared length, and the assembly must
-- equal it exactly). Oversized frames, over-long op streams, and
-- over-wide Huffman bit lengths are refused up front; every parse
-- step is bounds-checked with no partial indexing, so bit-flips,
-- truncations, appended garbage, and forged bomb headers are refused
-- with an attributed @s17-*@ section, zero acceptances, zero crashes,
-- and zero hangs.

-- | Attributed Slice 17 failure. Every leg fails closed with one of these.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
data Slice17Error = Slice17Error
  { s17Section :: !String
  , s17Off :: !Word64
  , s17Len :: !Word64
  , s17Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17Fail :: String -> Word64 -> Word64 -> String -> Either Slice17Error a
s17Fail section off len reason =
  Left (Slice17Error section off len reason)

-- | ABI tag bound into every Slice 17 derivation.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17AbiTag :: String
s17AbiTag = "mstg-3.0/pkgcas-slice17/v1"

-- | The MSTG ABI version every frame binds (no skew admitted).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17MstgAbiVersion :: String
s17MstgAbiVersion = "mstg-3.0"

-- | Frame magic: ASCII @PC17@.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17FrameMagic :: B.ByteString
s17FrameMagic = B.pack [0x50, 0x43, 0x31, 0x37]

-- | Frame version carried as a @u32@ (exactly one is admitted).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17FrameVersion :: Word32
s17FrameVersion = 1

-- | Fixed frame header length in bytes
-- (4 magic + 4 version + 4 flags + 32 dict + 8 uncompressed_len +
-- 8 xxh + 32 sha + 4 compressed_len).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
s17HeaderLen :: Int
s17HeaderLen = 96

-- | Strict decompressed-size ceiling in bytes (8 MiB, the
-- MAX_DECOMPRESS_BYTES bomb bound). The declared length is checked
-- against it before any allocation, and every op append is checked
-- against the declared length.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxDecompressBytes17 :: Int
maxDecompressBytes17 = 8388608

-- | Maximum concatenated dictionary bytes (64 KiB). Bounds train intake.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxDictBytes17 :: Int
maxDictBytes17 = 65536

-- | Maximum dictionary entry count. Bounds the entry index.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxDictEntries17 :: Int
maxDictEntries17 = 512

-- | Fixed dictionary token length in bytes (8-byte grams).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
dictTokenLen17 :: Int
dictTokenLen17 = 8

-- | Maximum training blob count. Bounds work before folding.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxTrainBlobs17 :: Int
maxTrainBlobs17 = 4096

-- | Maximum total training bytes (16 MiB). Bounds gram counting.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxTrainBytes17 :: Int
maxTrainBytes17 = 16777216

-- | Maximum compressed frame size in bytes (10 MiB). Bounds decode intake.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxCompressedBytes17 :: Int
maxCompressedBytes17 = 10485760

-- | Maximum op count of one frame. Bounds op parsing.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxFrameOps17 :: Int
maxFrameOps17 = 1048576

-- | Maximum bytes per literal op (4096). Keeps Huffman bit-batches
-- small and every op re-checkable.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxLiteralRun17 :: Int
maxLiteralRun17 = 4096

-- | Sliding-window back-reference distance bound in bytes (4096).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
dictWindow17 :: Int
dictWindow17 = 4096

-- | Minimum match length in bytes (literals cover shorter runs).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
minMatchLen17 :: Int
minMatchLen17 = 4

-- | Maximum match length in bytes (bounds one-op expansion).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
maxMatchLen17 :: Int
maxMatchLen17 = 4096

-- ------------------------------------------------------------ byte access

-- | Bounds-check one read: the half-open range must lie inside the frame.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
checkBounds :: String -> B.ByteString -> Int -> Int -> Either Slice17Error ()
checkBounds section bytes off len
  | off < 0 = s17Fail section (fromIntegral off) (fromIntegral len) "negative frame offset"
  | len < 0 = s17Fail section (fromIntegral off) (fromIntegral len) "negative frame length"
  | off + len <= B.length bytes = Right ()
  | otherwise = s17Fail section (fromIntegral off) (fromIntegral len) "frame read past the end of input"

-- | Read one byte (total: bounds are checked first, never partial).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
byteAt :: String -> B.ByteString -> Int -> Either Slice17Error Word8
byteAt section bytes off = do
  checkBounds section bytes off 1
  return (B.index bytes off)

-- | Read a little-endian @u32@ (total: bounds are checked first).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
u32At :: String -> B.ByteString -> Int -> Either Slice17Error Word32
u32At section bytes off = do
  checkBounds section bytes off 4
  let word idx = fromIntegral (B.index bytes (off + idx)) :: Word32
  return
    ( word 0
        .|. (word 1 `shiftL` 8)
        .|. (word 2 `shiftL` 16)
        .|. (word 3 `shiftL` 24)
    )

-- | Read a little-endian @u64@ (total: bounds are checked first).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
u64At :: String -> B.ByteString -> Int -> Either Slice17Error Word64
u64At section bytes off = do
  checkBounds section bytes off 8
  let word idx = fromIntegral (B.index bytes (off + idx)) :: Word64
  return
    ( word 0
        .|. (word 1 `shiftL` 8)
        .|. (word 2 `shiftL` 16)
        .|. (word 3 `shiftL` 24)
        .|. (word 4 `shiftL` 32)
        .|. (word 5 `shiftL` 40)
        .|. (word 6 `shiftL` 48)
        .|. (word 7 `shiftL` 56)
    )

-- | Slice a byte range (total: bounds are checked first, never partial).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
takeAt :: String -> B.ByteString -> Int -> Int -> Either Slice17Error B.ByteString
takeAt section bytes off len = do
  checkBounds section bytes off len
  return (B.take len (B.drop off bytes))

-- ------------------------------------------------------------ dictionary

-- | A canonical trained shared-token dictionary: ascending 8-byte
-- entries, their concatenation, the corpus-derived canonical Huffman
-- code lengths per symbol, and the pinning digest.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
data CanonicalDict = CanonicalDict
  { cdEntries :: ![B.ByteString]
  , cdBytes :: !B.ByteString
  , cdLens :: ![(Word8, Int)]
  , cdDigest :: !B.ByteString
  } deriving (Eq, Show)

-- | The dictionary digest: @SHA-256@ over the ABI tag, the entry
-- count, and every entry in ascending order. Identical corpora pin
-- identical digests.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
dictDigest17 :: CanonicalDict -> B.ByteString
dictDigest17 dict =
  sha256
    ( renderBuilder
        ( BB.byteString (utf8Encode s17AbiTag)
            <> putU32le (fromIntegral (length (cdEntries dict)))
            <> mconcat [BB.byteString entry | entry <- cdEntries dict]
        )
    )

-- | The dictionary entry count.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
dictEntryCount17 :: CanonicalDict -> Int
dictEntryCount17 = length . cdEntries

-- | Count every 8-byte gram across the corpus (total: short tails
-- contribute nothing; each key is copied so winners never retain
-- whole training blobs).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
countGrams :: [B.ByteString] -> Map B.ByteString Int
countGrams blobs = goBlobs Map.empty blobs
  where
    -- Total strict tail recursion over the corpus spine (was a strict
    -- left fold): the accumulator is forced at every step,
    -- byte-identical output.
    goBlobs acc [] = acc
    goBlobs acc (blob : rest) =
      let acc' = countBlob acc blob in acc' `seq` goBlobs acc' rest
    countBlob acc blob = go acc 0
      where
        top = B.length blob - dictTokenLen17
        go grams off
          | off > top = grams
          | otherwise =
              let gram = B.copy (B.take dictTokenLen17 (B.drop off blob))
              in go (Map.insertWith (+) gram 1 grams) (off + 1)

-- | Count every byte value across the corpus (drives the canonical
-- Huffman code lengths).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
countBytes :: [B.ByteString] -> Map Word8 Int
countBytes blobs = goBlobs Map.empty blobs
  where
    -- Total strict tail recursion over the corpus spine and over each
    -- blob's unpacked bytes (were strict left folds): every
    -- accumulator is forced at every step, byte-identical output.
    goBlobs acc [] = acc
    goBlobs acc (blob : rest) =
      let acc' = countBlob acc blob in acc' `seq` goBlobs acc' rest
    countBlob acc blob = goBytes acc (B.unpack blob)
    goBytes grams [] = grams
    goBytes grams (w : rest) =
      let grams' = Map.insertWith (+) w 1 grams
      in grams' `seq` goBytes grams' rest

-- | One Huffman tree node (symbol leaves, ordered interior nodes).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
data HuffTree17 = HuffLeaf17 !Word8 | HuffNode17 !HuffTree17 !HuffTree17

-- | Sort key of one construction node (frequency, then least symbol:
-- fully deterministic combination order).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
nodeKey :: (Int, Word8, HuffTree17) -> (Int, Word8)
nodeKey (freq, sym, _tree) = (freq, sym)

-- | Insert one construction node keeping ascending key order.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
insertNode :: (Int, Word8, HuffTree17) -> [(Int, Word8, HuffTree17)] -> [(Int, Word8, HuffTree17)]
insertNode node nodes = case nodes of
  [] -> [node]
  (headNode : rest)
    | nodeKey node <= nodeKey headNode -> node : nodes
    | otherwise -> headNode : insertNode node rest

-- | Combine construction nodes deterministically until one tree
-- remains (@+1@ smoothing keeps every symbol live, so the input is
-- never empty and the code is complete).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
combineNodes :: [(Int, Word8, HuffTree17)] -> HuffTree17
combineNodes nodes = case nodes of
  [] -> HuffLeaf17 0
  [(_freq, _sym, tree)] -> tree
  ((freq1, sym1, tree1) : (freq2, sym2, tree2) : rest) ->
    combineNodes (insertNode (freq1 + freq2, min sym1 sym2, HuffNode17 tree1 tree2) rest)

-- | Depth of every symbol leaf (the raw Huffman code lengths).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
depthsOf :: HuffTree17 -> [(Word8, Int)]
depthsOf tree = go 0 tree []
  where
    go depth node acc = case node of
      HuffLeaf17 sym -> (sym, depth) : acc
      HuffNode17 left right -> go (depth + 1) left (go (depth + 1) right acc)

-- | Canonical Huffman code lengths from corpus byte frequencies
-- (ascending symbol scan, @+1@ smoothing, deterministic tree).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
huffmanLens :: Map Word8 Int -> [(Word8, Int)]
huffmanLens freqMap =
  depthsOf
    ( combineNodes
        ( sortBy
            (comparing nodeKey)
            [(Map.findWithDefault 0 sym freqMap + 1, sym, HuffLeaf17 sym) | sym <- [0 .. 255]]
        )
    )

-- | Canonical code assignment: sort by (length, symbol), then assign
-- ascending codes with left shifts on length steps. The decoder
-- rebuilds this exact table from the pinned dictionary.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
canonicalCodes :: [(Word8, Int)] -> Map Word8 (Integer, Int)
canonicalCodes lensPairs =
  Map.fromList (assign ordered 0)
  where
    ordered = sortBy (comparing (\(sym, len) -> (len, sym))) lensPairs
    assign pairs code = case pairs of
      [] -> []
      [(sym, len)] -> [(sym, (code, len))]
      ((sym, len) : rest@((_, nextLen) : _)) ->
        (sym, (code, len)) : assign rest ((code + 1) `shiftL` (nextLen - len))

-- | Train the canonical dictionary over Boot-207 binary snapshots:
-- rank 8-byte grams by (frequency descending, bytes ascending),
-- keep the top entries, store them ascending, derive the canonical
-- Huffman lengths, and pin the digest. Empty corpora, token-free
-- corpora, oversized blobs, and over-long corpora fail closed.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
trainCanonicalDict :: [B.ByteString] -> Either Slice17Error CanonicalDict
trainCanonicalDict blobs = do
  if null blobs
    then s17Fail "s17-corpus" 0 0 "empty training corpus"
    else Right ()
  if length blobs > maxTrainBlobs17
    then s17Fail "s17-corpus" 0 (fromIntegral (length blobs)) "training corpus exceeds the blob count bound"
    else Right ()
  let total = sum [B.length blob | blob <- blobs]
  if total > maxTrainBytes17
    then s17Fail "s17-corpus" 0 (fromIntegral total) "training corpus exceeds the training byte bound"
    else Right ()
  mapM_ checkBlob blobs
  let ranked =
        take
          maxDictEntries17
          ( sortBy
              (comparing (\(gram, freq) -> (negate freq, gram)))
              (Map.toList (countGrams blobs))
          )
      entries = sort [gram | (gram, _freq) <- ranked]
  if null entries
    then s17Fail "s17-corpus" 0 (fromIntegral total) "training corpus carries no 8-byte token"
    else Right ()
  let partial = CanonicalDict entries (B.concat entries) (huffmanLens (countBytes blobs)) B.empty
  return (partial { cdDigest = dictDigest17 partial })
  where
    checkBlob blob
      | B.length blob == 0 =
          s17Fail "s17-corpus" 0 0 "training blob is empty"
      | B.length blob > maxDecompressBytes17 =
          s17Fail "s17-corpus" 0 (fromIntegral (B.length blob)) "training blob exceeds the decompressed-size ceiling"
      | otherwise = Right ()

-- ------------------------------------------------------------ Huffman bit codec

-- | Bits of one canonical code, MSB-first.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
codeBits :: (Integer, Int) -> [Bool]
codeBits (code, len) = [codeBit idx | idx <- [len - 1, len - 2 .. 0]]
  where
    codeBit idx = ((code `shiftR` idx) .&. 1) == 1

-- | Pack MSB-first bits into bytes (the final byte is zero-padded;
-- the decoder requires that padding to be zero).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
packBits :: [Bool] -> B.ByteString
packBits bits = B.pack (go bits)
  where
    go pending = case pending of
      [] -> []
      _otherwise -> packByte (take 8 pending) : go (drop 8 pending)
    packByte group = goPack 0 (group ++ replicate (8 - length group) False)
      where
        -- Total strict tail recursion over the padded bit group (was
        -- a strict left fold): the accumulator is forced at every
        -- step, byte-identical output.
        goPack acc [] = acc
        goPack acc (bit : rest) =
          let acc' = acc * 2 + (if bit then 1 else 0)
          in acc' `seq` goPack acc' rest

-- | Unpack bytes into MSB-first bits, truncated to the exact bit length.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
unpackBits :: B.ByteString -> Int -> [Bool]
unpackBits packed bitLen = take bitLen (concatMap byteBits (B.unpack packed))
  where
    byteBits w = [((w `shiftR` idx) .&. 1) == 1 | idx <- [7, 6 .. 0]]

-- | Huffman-encode one literal run: the bit length plus the packed
-- bytes. Runs are capped at 'maxLiteralRun17' by the caller so every
-- bit-batch stays small.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
encodeLitBits :: Map Word8 (Integer, Int) -> B.ByteString -> Either Slice17Error (Word32, B.ByteString)
encodeLitBits codeMap bytes = do
  bitLists <- mapM encodeByte (B.unpack bytes)
  let bits = concat bitLists
  if length bits > fromIntegral (maxBound :: Word32)
    then s17Fail "s17-huffman" 0 (fromIntegral (length bits)) "literal bit length exceeds the u32 width"
    else Right (fromIntegral (length bits), packBits bits)
  where
    encodeByte w = case Map.lookup w codeMap of
      Just code -> Right (codeBits code)
      Nothing ->
        s17Fail "s17-huffman" 0 (fromIntegral w) "literal byte has no canonical Huffman code"

-- | Huffman-decode exactly @want@ symbols from the bit list using the
-- canonical decode table: every bit path resolves (the smoothed code
-- is complete), a dangling partial code fails closed, and the caller
-- checks the unconsumed padding is zero.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
decodeLitBits :: Map (Integer, Int) Word8 -> Int -> [Bool] -> Either Slice17Error B.ByteString
decodeLitBits decodeMap want bits = go bits (0 :: Integer) 0 [] 0
  where
    go pending code len acc emitted
      | emitted == want =
          if null pending
            then Right (B.pack (reverse acc))
            else s17Fail "s17-huffman" 0 (fromIntegral (length pending)) "trailing Huffman bits after the literal run"
      | otherwise = case pending of
          [] ->
            s17Fail "s17-huffman" 0 (fromIntegral emitted) "truncated Huffman bitstream in literal run"
          (bit : rest) ->
            let codeNext = code * 2 + (if bit then 1 else 0)
                lenNext = len + 1
            in case Map.lookup (codeNext, lenNext) decodeMap of
              Just sym -> go rest 0 0 (sym : acc) (emitted + 1)
              Nothing -> go rest codeNext lenNext acc emitted

-- ------------------------------------------------------------ match ops

-- | One compression op before Huffman packing: a literal run, a
-- dictionary match (offset into the concatenated dictionary bytes),
-- or a back-reference (backward distance into already-emitted
-- output, memmove semantics for overlaps).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
data Op17 = LitOp !B.ByteString | DictOp !Int !Int | BackOp !Int !Int

-- | Length of the common prefix of two slices, capped (total:
-- indices stay inside both inputs).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
commonPrefixLen :: B.ByteString -> Int -> B.ByteString -> Int -> Int -> Int
commonPrefixLen left li right ri cap = go 0
  where
    llen = B.length left
    rlen = B.length right
    go k
      | k >= cap = k
      | li + k >= llen = k
      | ri + k >= rlen = k
      | B.index left (li + k) == B.index right (ri + k) = go (k + 1)
      | otherwise = k

-- | Index every 4-byte gram to its newest-first offset list (used
-- for both the dictionary bytes and the already-emitted output
-- prefix, which always equals the payload prefix). Newest-first
-- storage keeps the probe list a constant-time 'take'.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
buildOffsetIndex :: B.ByteString -> Map B.ByteString [Int]
buildOffsetIndex bytes = go 0 Map.empty
  where
    top = B.length bytes - minMatchLen17
    go off acc
      | off > top = acc
      | otherwise =
          let key = B.take minMatchLen17 (B.drop off bytes)
              -- Cons, never '(++)': newest-first posting lists in
              -- O(1) amortized per gram (see Note [B3 PkgCas Slices Perf]).
              accNext = Map.insert key (off : Map.findWithDefault [] key acc) acc
          in go (off + 1) accNext

-- | Keep the most recent candidate positions (bounded probe list:
-- recent positions compress better and the probe work stays flat).
-- Newest-first storage makes this a constant-time 'take'.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
recentPositions :: [Int] -> [Int]
recentPositions = take 16

-- | Longest dictionary match at one payload position (total:
-- dictionary-exhaustion returns @(0, 0)@; ties keep the most recent
-- offset; probing stops once no longer match is possible).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
bestDictMatch :: B.ByteString -> Map B.ByteString [Int] -> B.ByteString -> Int -> (Int, Int)
bestDictMatch dictBytes dictIdx payload pos
  | B.length payload - pos < minMatchLen17 = (0, 0)
  | otherwise =
      let key = B.take minMatchLen17 (B.drop pos payload)
          cands = Map.findWithDefault [] key dictIdx
      in goImprove (0, 0) (recentPositions cands)
  where
    cap = min maxMatchLen17 (B.length payload - pos)
    -- Total strict tail recursion over the candidate offsets (was a
    -- strict left fold): the best-pair accumulator is forced at every
    -- step, byte-identical output.
    goImprove best [] = best
    goImprove best (off : rest) =
      let best' = improve best off in best' `seq` goImprove best' rest
    improve best@(_bestOff, bestLen) off
      | bestLen >= cap = best
      | otherwise =
          let len = commonPrefixLen dictBytes off payload pos cap
          in if len > bestLen then (off, len) else best

-- | Longest back-reference at one payload position (total: only
-- positions inside the window and strictly behind @pos@ are
-- probed; ties keep the smallest distance).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
bestBackMatch :: Map B.ByteString [Int] -> B.ByteString -> Int -> (Int, Int)
bestBackMatch outIdx payload pos
  | B.length payload - pos < minMatchLen17 = (0, 0)
  | otherwise =
      let key = B.take minMatchLen17 (B.drop pos payload)
          cands =
            [ p
            | p <- recentPositions (Map.findWithDefault [] key outIdx)
            , p < pos
            , pos - p <= dictWindow17
            ]
      in goImprove (0, 0) cands
  where
    cap = min maxMatchLen17 (B.length payload - pos)
    -- Total strict tail recursion over the windowed candidate offsets
    -- (was a strict left fold): the best-pair accumulator is forced
    -- at every step, byte-identical output.
    goImprove best [] = best
    goImprove best (p : rest) =
      let best' = improve best p in best' `seq` goImprove best' rest
    improve best@(_bestDist, bestLen) p
      | bestLen >= cap = best
      | otherwise =
          let len = commonPrefixLen payload p payload pos cap
              dist = pos - p
          in if len > bestLen then (dist, len) else best

-- | Split a literal accumulator (forward bytes) into ascending
-- 'maxLiteralRun17'-capped literal ops.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
splitLiteral :: [Word8] -> [Op17]
splitLiteral bytes
  | null bytes = []
  | otherwise = LitOp (B.pack (take maxLiteralRun17 bytes)) : splitLiteral (drop maxLiteralRun17 bytes)

-- | Greedy longest-match pass: dictionary matches win ties (stable
-- across runs), matches need 'minMatchLen17' bytes, everything else
-- accumulates into capped literal runs. The output prefix always
-- equals the payload prefix, so back-references index the payload
-- directly and the pass is a pure function of @(dict, payload)@:
-- repeated encodes are byte-identical.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
matchPass :: CanonicalDict -> Map B.ByteString [Int] -> B.ByteString -> [Op17]
matchPass dict dictIdx payload = finish (go 0 Map.empty [] [])
  where
    dictBytes = cdBytes dict
    total = B.length payload
    finish (opsRev, litRev) =
      let litOps = splitLiteral (reverse litRev)
      in reverse opsRev ++ litOps
    go pos outIdx litRev opsRev
      | pos >= total = (opsRev, litRev)
      | otherwise =
          let (dictOff, dictLen) = bestDictMatch dictBytes dictIdx payload pos
              (backDist, backLen) = bestBackMatch outIdx payload pos
              outIdxNext =
                if total - pos >= minMatchLen17
                  then
                    let key = B.take minMatchLen17 (B.drop pos payload)
                    in Map.insert key (pos : Map.findWithDefault [] key outIdx) outIdx
                  else outIdx
          in if dictLen >= minMatchLen17 && dictLen >= backLen
             then go (pos + dictLen) outIdxNext [] (DictOp dictOff dictLen : pushLit litRev opsRev)
             else
               if backLen >= minMatchLen17
                 then go (pos + backLen) outIdxNext [] (BackOp backDist backLen : pushLit litRev opsRev)
                 else go (pos + 1) outIdxNext (B.index payload pos : litRev) opsRev
    pushLit litRev opsRev
      | null litRev = opsRev
      | otherwise = reverse (splitLiteral (reverse litRev)) ++ opsRev

-- ------------------------------------------------------------ frame encode

-- | Serialize one op: tags @0x00@ (literal), @0x01@ (dictionary
-- match), @0x02@ (back-reference); every length is bounds-checked
-- before any builder runs.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
encodeOp :: Map Word8 (Integer, Int) -> Op17 -> Either Slice17Error BB.Builder
encodeOp codeMap op = case op of
  LitOp bytes -> do
    if B.length bytes == 0
      then s17Fail "s17-op" 0 0 "empty literal run"
      else Right ()
    if B.length bytes > maxLiteralRun17
      then s17Fail "s17-op" 0 (fromIntegral (B.length bytes)) "literal run exceeds the run bound"
      else Right ()
    (bitLen, packed) <- encodeLitBits codeMap bytes
    return
      ( BB.word8 0x00
          <> putU32le (fromIntegral (B.length bytes))
          <> putU32le bitLen
          <> BB.byteString packed
      )
  DictOp off len -> do
    if len < minMatchLen17 || len > maxMatchLen17
      then s17Fail "s17-op" 0 (fromIntegral len) "dictionary match length out of range"
      else Right ()
    if off < 0
      then s17Fail "s17-op" 0 (fromIntegral len) "negative dictionary offset"
      else Right ()
    return (BB.word8 0x01 <> putU32le (fromIntegral off) <> putU32le (fromIntegral len))
  BackOp dist len -> do
    if dist < 1 || dist > dictWindow17
      then s17Fail "s17-op" 0 (fromIntegral len) "back-reference distance out of range"
      else Right ()
    if len < minMatchLen17 || len > maxMatchLen17
      then s17Fail "s17-op" 0 (fromIntegral len) "back-reference length out of range"
      else Right ()
    return (BB.word8 0x02 <> putU32le (fromIntegral dist) <> putU32le (fromIntegral len))

-- | Render the fixed frame header binding @dict_sha256@,
-- @uncompressed_len@, both checksums, and the exact op-section
-- length.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
renderHeader :: B.ByteString -> Word64 -> Word64 -> B.ByteString -> Word32 -> B.ByteString
renderHeader dictSha ulen xxh sha clen =
  renderBuilder
    ( BB.byteString s17FrameMagic
        <> putU32le s17FrameVersion
        <> putU32le 0
        <> BB.byteString dictSha
        <> putU64le ulen
        <> putU64le xxh
        <> BB.byteString sha
        <> putU32le clen
    )

-- | The CAS object key ALWAYS hashes the uncompressed canonical
-- payload (@SHA-256@ over the payload bytes, never over the
-- compressed frame): two producers agree on the key exactly when
-- they agree on the payload.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
casObjectKey17 :: B.ByteString -> B.ByteString
casObjectKey17 = sha256

-- | Compress one canonical payload into a framed CAS object: run the
-- greedy match pass, Huffman-pack the literal runs, and frame the op
-- section under a header binding @dict_sha256@, @uncompressed_len@,
-- and both payload checksums. The encoding is a pure function of
-- @(dict, payload)@: repeated encodes are byte-identical. Empty or
-- over-ceiling payloads and over-wide frames fail closed.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
encodeCompressedCas :: CanonicalDict -> B.ByteString -> Either Slice17Error B.ByteString
encodeCompressedCas dict payload = do
  if B.length payload == 0
    then s17Fail "s17-payload" 0 0 "empty uncompressed payload"
    else Right ()
  if B.length payload > maxDecompressBytes17
    then s17Fail "s17-payload" 0 (fromIntegral (B.length payload)) "uncompressed payload exceeds the decompressed-size ceiling"
    else Right ()
  let codeMap = canonicalCodes (cdLens dict)
      ops = matchPass dict (buildOffsetIndex (cdBytes dict)) payload
  opBuilders <- mapM (encodeOp codeMap) ops
  let opSection =
        renderBuilder
          (putU32le (fromIntegral (length ops)) <> mconcat opBuilders)
  if B.length opSection > maxCompressedBytes17
    then s17Fail "s17-frame" 0 (fromIntegral (B.length opSection)) "op section exceeds the compressed-size bound"
    else Right ()
  let ulen = fromIntegral (B.length payload) :: Word64
      frame =
        renderHeader (cdDigest dict) ulen (xxh3_64 payload) (sha256 payload) (fromIntegral (B.length opSection))
          `B.append` opSection
  if B.length frame > maxCompressedBytes17
    then s17Fail "s17-frame" 0 (fromIntegral (B.length frame)) "frame exceeds the compressed-size bound"
    else Right frame

-- ------------------------------------------------------------ frame decode

-- | Collect the last @dist@ emitted bytes from the newest-first
-- emitted chunk list (total: walks at most @dist@ bytes plus the
-- touched chunk heads, never the whole assembly).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
suffixSeed :: [B.ByteString] -> Int -> B.ByteString
suffixSeed chunks dist = go chunks dist []
  where
    -- The chunk list is newest-first, so prepending each older slice
    -- leaves the accumulator oldest-first: no final reversal.
    go remaining need acc = case remaining of
      [] -> B.concat acc
      (chunk : rest) ->
        let have = B.length chunk
        in if have >= need
           then B.concat (B.drop (have - need) chunk : acc)
           else go rest (need - have) (chunk : acc)

-- | Expand one back-reference with memmove semantics (the seed block
-- repeats, so overlapping copies resolve byte-exactly).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
expandBackref :: B.ByteString -> Int -> Int -> B.ByteString
expandBackref seed dist len =
  let copies = (len + dist - 1) `div` dist + 1
  in B.take len (B.concat (replicate copies seed))

-- | Decode the op section, assembling exactly @remaining@ more bytes
-- with the ceiling re-checked at every op. Every offset is
-- bounds-checked before use; unknown tags, illegal lengths, and
-- future-referencing back-references fail closed.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
decodeOps
  :: CanonicalDict
  -> Map (Integer, Int) Word8
  -> B.ByteString
  -> Int
  -> Int
  -> Int
  -> Int
  -> [B.ByteString]
  -> Int
  -> Either Slice17Error (B.ByteString, Int)
decodeOps dict decodeMap frame end off remaining produced acc opsLeft
  | opsLeft == 0 =
      if off == end
        then Right (B.concat (reverse acc), remaining)
        else s17Fail "s17-trailing" (fromIntegral off) (fromIntegral (end - off)) "trailing bytes after the op stream"
  | otherwise = do
      tag <- byteAt "s17-op" frame off
      case tag of
        0 -> do
          litLen32 <- u32At "s17-op" frame (off + 1)
          bitLen32 <- u32At "s17-op" frame (off + 5)
          let litLen = fromIntegral litLen32 :: Int
              bitLen = fromIntegral bitLen32 :: Int
          if litLen < 1
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral litLen) "empty literal run"
            else Right ()
          if litLen > remaining
            then s17Fail "s17-bomb" (fromIntegral off) (fromIntegral litLen) "literal run exceeds the declared uncompressed length"
            else Right ()
          if bitLen32 > fromIntegral maxCompressedBytes17 * 8
            then s17Fail "s17-huffman" (fromIntegral off) (fromIntegral bitLen) "literal bit length exceeds the frame bound"
            else Right ()
          let packedLen = (bitLen + 7) `div` 8
          packed <- takeAt "s17-op" frame (off + 9) packedLen
          checkPadding packed bitLen
          litBytes <- decodeLitBits decodeMap litLen (unpackBits packed bitLen)
          if B.length litBytes /= litLen
            then s17Fail "s17-huffman" (fromIntegral off) (fromIntegral litLen) "literal run decoded to the wrong length"
            else Right ()
          decodeOps dict decodeMap frame end (off + 9 + packedLen) (remaining - litLen) (produced + litLen) (litBytes : acc) (opsLeft - 1)
        1 -> do
          dictOff32 <- u32At "s17-op" frame (off + 1)
          matchLen32 <- u32At "s17-op" frame (off + 5)
          let dictOff = fromIntegral dictOff32 :: Int
              matchLen = fromIntegral matchLen32 :: Int
              dictLen = B.length (cdBytes dict)
          if matchLen < minMatchLen17 || matchLen > maxMatchLen17
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral matchLen) "dictionary match length out of range"
            else Right ()
          if dictOff < 0 || dictOff + matchLen > dictLen
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral matchLen) "dictionary match escapes the dictionary bytes"
            else Right ()
          if matchLen > remaining
            then s17Fail "s17-bomb" (fromIntegral off) (fromIntegral matchLen) "dictionary match exceeds the declared uncompressed length"
            else Right ()
          let bytes = B.take matchLen (B.drop dictOff (cdBytes dict))
          decodeOps dict decodeMap frame end (off + 9) (remaining - matchLen) (produced + matchLen) (bytes : acc) (opsLeft - 1)
        2 -> do
          dist32 <- u32At "s17-op" frame (off + 1)
          matchLen32 <- u32At "s17-op" frame (off + 5)
          let dist = fromIntegral dist32 :: Int
              matchLen = fromIntegral matchLen32 :: Int
          if dist < 1 || dist > dictWindow17
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral dist) "back-reference distance out of range"
            else Right ()
          if dist > produced
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral dist) "back-reference reaches before the emitted prefix"
            else Right ()
          if matchLen < minMatchLen17 || matchLen > maxMatchLen17
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral matchLen) "back-reference length out of range"
            else Right ()
          if matchLen > remaining
            then s17Fail "s17-bomb" (fromIntegral off) (fromIntegral matchLen) "back-reference exceeds the declared uncompressed length"
            else Right ()
          let seed = suffixSeed acc dist
          if B.length seed /= dist
            then s17Fail "s17-op" (fromIntegral off) (fromIntegral dist) "back-reference seed shorter than the distance"
            else Right ()
          let bytes = expandBackref seed dist matchLen
          decodeOps dict decodeMap frame end (off + 9) (remaining - matchLen) (produced + matchLen) (bytes : acc) (opsLeft - 1)
        _otherwise ->
          s17Fail "s17-op" (fromIntegral off) 1 "unknown op tag"
  where
    checkPadding packed bitLen =
      let total = B.length packed * 8
          padding = total - bitLen
      in if padding < 0 || padding > 7
         then s17Fail "s17-huffman" (fromIntegral off) (fromIntegral bitLen) "literal bit length disagrees with the packed bytes"
         else
           let padBits = drop bitLen (concatMap byteBits (B.unpack packed))
           in if all (== False) padBits
              then Right ()
              else s17Fail "s17-huffman" (fromIntegral off) (fromIntegral padding) "non-zero Huffman padding bits"
    byteBits w = [((w `shiftR` idx) .&. 1) == 1 | idx <- [7, 6 .. 0]]

-- | Decode one framed CAS object under the pinned dictionary: verify
-- the magic, version, flags, dictionary binding, and compressed
-- length; enforce the decompressed-size ceiling before allocating;
-- assemble exactly the declared bytes; then verify the XXH3-64 and
-- SHA-256 checksums over the uncompressed payload. Every corrupt,
-- truncated, or bomb input fails closed with its attributed section.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression].
decodeCompressedCas :: CanonicalDict -> B.ByteString -> Either Slice17Error B.ByteString
decodeCompressedCas dict frame = do
  let n = B.length frame
  if n > maxCompressedBytes17
    then s17Fail "s17-frame" 0 (fromIntegral n) "frame exceeds the compressed-size bound"
    else Right ()
  checkBounds "s17-frame" frame 0 s17HeaderLen
  magic <- takeAt "s17-frame" frame 0 4
  if magic == s17FrameMagic
    then Right ()
    else s17Fail "s17-magic" 0 4 "frame magic mismatch"
  ver <- u32At "s17-frame" frame 4
  if ver == s17FrameVersion
    then Right ()
    else s17Fail "s17-version" 4 4 "frame version mismatch"
  flags <- u32At "s17-frame" frame 8
  if flags == 0
    then Right ()
    else s17Fail "s17-flags" 8 4 "frame carries reserved flag bits"
  dictSha <- takeAt "s17-frame" frame 12 32
  if dictSha == cdDigest dict
    then Right ()
    else s17Fail "s17-dict" 12 32 "frame dictionary digest does not match the pinned dictionary"
  ulen64 <- u64At "s17-frame" frame 44
  if ulen64 > fromIntegral maxDecompressBytes17
    then s17Fail "s17-bomb" 44 8 "declared uncompressed length exceeds the decompressed-size ceiling"
    else Right ()
  if ulen64 == 0
    then s17Fail "s17-length" 44 8 "frame declares zero uncompressed length"
    else Right ()
  xxh <- u64At "s17-frame" frame 52
  sha <- takeAt "s17-frame" frame 60 32
  clen32 <- u32At "s17-frame" frame 92
  let clen = fromIntegral clen32 :: Int
  if clen /= n - s17HeaderLen
    then s17Fail "s17-length" 92 4 "compressed length disagrees with the frame size"
    else Right ()
  opCount32 <- u32At "s17-op" frame s17HeaderLen
  let opCount = fromIntegral opCount32 :: Int
  if opCount < 1 || opCount > maxFrameOps17
    then s17Fail "s17-op" (fromIntegral s17HeaderLen) (fromIntegral opCount) "op count out of range"
    else Right ()
  let ulen = fromIntegral ulen64 :: Int
      decodeMap =
        Map.fromList [(code, sym) | (sym, code) <- Map.toList (canonicalCodes (cdLens dict))]
  (out, remaining) <-
    decodeOps dict decodeMap frame n (s17HeaderLen + 4) ulen 0 [] opCount
  if remaining /= 0
    then s17Fail "s17-length" (fromIntegral n) (fromIntegral remaining) "op stream did not assemble the declared uncompressed length"
    else Right ()
  if xxh3_64 out == xxh
    then Right ()
    else s17Fail "s17-checksum" 52 8 "XXH3-64 checksum mismatch over the uncompressed payload"
  if sha256 out == sha
    then Right ()
    else s17Fail "s17-checksum" 60 32 "SHA-256 checksum mismatch over the uncompressed payload"
  return out
