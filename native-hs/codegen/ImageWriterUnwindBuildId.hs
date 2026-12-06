-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic Mach-O @LC_FUNCTION_STARTS@ and @__unwind_info@
-- emitters and auditors, plus the ELF64 @.note.gnu.build-id@ emitter
-- and auditor.
--
-- This module is the Slot 8B companion to 'ImageWriterCodesign' and
-- 'ImageWriterElfAudit': it covers the two image-writer metadata tables
-- those lanes do not own. Emission is a pure function of its inputs, so
-- two runs over identical inputs stay byte-identical; every auditor
-- returns the first failure as 'Left' and negative probes expect
-- failure.
--
-- Mach-O side: 'emitFunctionStarts' compresses a sorted function-address
-- list into the @LC_FUNCTION_STARTS@ ULEB128 delta stream
-- (See Note [Function-starts delta encoding]), and 'emitUnwindInfo' builds
-- the single-regular-page @__TEXT,__unwind_info@ section body that the
-- ad-hoc @LC_CODE_SIGNATURE@ page directory in 'ImageWriterCodesign'
-- signs alongside (See Note [Synthetic unwind profile]).
--
-- ELF side: 'emitBuildIdNote' builds the @SHT_NOTE@ @.note.gnu.build-id@
-- payload carrying the SHA-256 @NT_GNU_BUILD_ID@ digest over the
-- deterministic code+rodata canonical sections
-- (See Note [Build-ID canonical digest]); 'auditNotePlacement' pins the
-- @PT_NOTE@ 4-byte file-offset alignment, while executable-permission
-- proof stays with 'ImageWriterElfAudit.auditElfImage' (@W^X@).
module ImageWriterUnwindBuildId
  ( FunctionStartsReport (..)
  , UnwindReport (..)
  , BuildIdReport (..)
  , emitFunctionStarts
  , decodeFunctionStarts
  , auditFunctionStarts
  , emitUnwindInfo
  , auditUnwindInfo
  , buildIdDigest
  , emitBuildIdNote
  , auditBuildIdNote
  , auditNotePlacement
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word32, Word64, Word8)
import MstgCasHasher (sha256)

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module 'emitFunctionStarts' and
-- 'emitUnwindInfo' frame bytes with one 'BB.Builder' pass each instead
-- of building intermediate @[ByteString]\/@[Word8]@ lists for
-- 'B.concat'\/'B.pack'. See Note [B3 Arch Elf Perf].

-- Note [Function-starts delta encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @LC_FUNCTION_STARTS@ carries a compressed table of function start
-- addresses: each entry is an unsigned LEB128 delta added to a running
-- accumulator that starts at zero, and a single zero ULEB terminates
-- the stream. Emission ('emitFunctionStarts') therefore requires a
-- strictly increasing address list: equal neighbours would encode a
-- zero (non-positive) delta that collides with the terminator, and a
-- decreasing neighbour would need a negative delta that ULEB128 cannot
-- represent. Both are refused fail-closed at emission time. Decoding
-- ('decodeFunctionStarts') additionally refuses a delta that wraps the
-- 'Word64' accumulator: wrapping is the only way an unsigned-delta
-- stream can step backwards, so a wrap is reported as a negative
-- (overflowing) delta rather than silently accepted.
-- See Note [Function-starts delta encoding].

-- Note [Synthetic unwind profile]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real @__unwind_info@ sections carry common encodings, personalities,
-- a top-level index, and a mix of regular and compressed second-level
-- pages. The image-writer lane emits one deterministic profile only:
-- zero common encodings, zero personalities, exactly one top-level
-- index entry, and exactly one @UNWIND_SECOND_LEVEL_REGULAR@ page whose
-- entries carry absolute @__TEXT@-relative offsets in strictly
-- increasing order with nonzero compact encodings and
-- @entryPageOffset@ pinned to zero. 'emitUnwindInfo' builds exactly
-- this profile and 'auditUnwindInfo' pins it byte for byte; anything
-- else (other page kinds, extra index entries, trailing bytes) is
-- refused fail-closed as outside the lane contract.
-- See Note [Synthetic unwind profile].

-- Note [Build-ID canonical digest]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @NT_GNU_BUILD_ID@ descriptor is the SHA-256 digest of the
-- canonical section order @code <> rodata@: code bytes first, rodata
-- bytes second, no names, addresses, or timestamps mixed in, so the
-- same logical sections always hash identically. 'buildIdDigest'
-- fixes that order; 'emitBuildIdNote' wraps it in the 12-byte note
-- header (@n_namesz@ 4, @n_descsz@ 32, @n_type@ 3) plus the @"GNU"@
-- name; 'auditBuildIdNote' recomputes the digest independently and
-- rejects any header, name, length, or digest mismatch fail-closed.
-- See Note [Build-ID canonical digest].

-- ------------------------------------------------------------ reports

-- | Facts established by a successful function-starts audit.
data FunctionStartsReport = FunctionStartsReport
  { fsrAddresses :: [Word64]
  , fsrByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful compact-unwind audit.
data UnwindReport = UnwindReport
  { uwrEntries :: [(Word32, Word32)]
  -- ^ @(functionOffset, encoding)@ pairs in increasing offset order.
  }
  deriving (Eq, Show)

-- | Facts established by a successful build-ID audit.
data BuildIdReport = BuildIdReport
  { bidrDigest :: B.ByteString
  -- ^ The 32-byte SHA-256 descriptor that was verified.
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ readers

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "unwind: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "unwind: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

putU32LE :: Word32 -> [Word8]
putU32LE w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 24) .&. 0xFF)
  ]

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("unwind: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ ULEB128

-- | Decode one ULEB128 at @off@; returns the value and the next offset.
decodeUleb :: B.ByteString -> Int -> Either String (Word64, Int)
decodeUleb bs off = go off 0 0
  where
    go :: Int -> Int -> Word64 -> Either String (Word64, Int)
    go i shift acc = do
      if i >= B.length bs
        then Left "unwind: truncated ULEB128 delta"
        else Right ()
      if shift >= 64
        then Left "unwind: ULEB128 delta overflows Word64"
        else Right ()
      let byte = B.index bs i
          acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
      if byte .&. 0x80 == 0x80
        then go (i + 1) (shift + 7) acc'
        else Right (acc', i + 1)

-- ------------------------------------------------------------ LC_FUNCTION_STARTS

-- | Minimal unsigned LEB128 encoding into a 'BB.Builder' single
-- pass (no intermediate byte list; See Note [B3 Arch Elf Perf]).
encodeUlebB :: Word64 -> BB.Builder
encodeUlebB w = go w
  where
    go :: Word64 -> BB.Builder
    go v =
      let low = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
       in if rest == 0
            then BB.word8 low
            else BB.word8 (low .|. 0x80) <> go rest

-- | Compress sorted function-start addresses into the
-- @LC_FUNCTION_STARTS@ delta stream plus the zero terminator.
-- See Note [Function-starts delta encoding].
-- Frames deltas with one 'BB.Builder' pass (See Note [B3 Arch Elf Perf]).
emitFunctionStarts :: [Word64] -> Either String B.ByteString
emitFunctionStarts addrs = do
  checkSorted 0 addrs
  Right (BL.toStrict (BB.toLazyByteString (buildDeltas 0 addrs)))
  where
    checkSorted :: Word64 -> [Word64] -> Either String ()
    checkSorted _ [] = Right ()
    checkSorted prev (a : rest)
      | a <= prev =
          Left "unwind: unsorted or overlapping LC_FUNCTION_STARTS addresses"
      | otherwise = checkSorted a rest
    buildDeltas :: Word64 -> [Word64] -> BB.Builder
    buildDeltas _ [] = BB.word8 0
    buildDeltas prev (a : rest) = encodeUlebB (a - prev) <> buildDeltas a rest

-- | Decode an @LC_FUNCTION_STARTS@ stream back to addresses.
-- See Note [Function-starts delta encoding].
decodeFunctionStarts :: B.ByteString -> Either String [Word64]
decodeFunctionStarts bs
  | B.null bs = Left "unwind: empty LC_FUNCTION_STARTS stream"
  | otherwise = go 0 0 0 []
  where
    go :: Word64 -> Int -> Int -> [Word64] -> Either String [Word64]
    go prev off count acc = do
      if count > 1000000
        then Left "unwind: implausible LC_FUNCTION_STARTS entry count"
        else Right ()
      (delta, next) <- decodeUleb bs off
      if delta == 0
        then
          if next == B.length bs
            then Right (reverse acc)
            else Left "unwind: trailing bytes after LC_FUNCTION_STARTS terminator"
        else do
          if delta > maxBound - prev
            then Left "unwind: LC_FUNCTION_STARTS delta overflows address (negative wrap)"
            else Right ()
          let addr = prev + delta
          go addr next (count + 1) (addr : acc)

-- | Decode @bs@ and pin it against the expected address list: the
-- regression leg of the Slot 8B triad.
auditFunctionStarts :: B.ByteString -> [Word64] -> Either String FunctionStartsReport
auditFunctionStarts bs expected = do
  decoded <- decodeFunctionStarts bs
  expectEq "LC_FUNCTION_STARTS addresses" expected decoded
  Right (FunctionStartsReport decoded (B.length bs))

-- ------------------------------------------------------------ __unwind_info

unwindVersion :: Word32
unwindVersion = 1

-- | @UNWIND_SECOND_LEVEL_REGULAR@ page kind.
unwindKindRegular :: Word32
unwindKindRegular = 2

-- | Build the single-regular-page @__unwind_info@ section body.
-- See Note [Synthetic unwind profile].
emitUnwindInfo :: [(Word32, Word32)] -> Either String B.ByteString
emitUnwindInfo entries = do
  checkEntries False 0 entries
  case entries of
    [] -> Right (BL.toStrict (BB.toLazyByteString (mconcat (map BB.word32LE headerEmpty))))
    ((firstOff, _) : _) ->
      let n = length entries
          header =
            [ unwindVersion
            , 28, 0
            , 28, 0
            , 28, 1
            ]
          index = [firstOff, 40, 0]
          page = [unwindKindRegular, 0, fromIntegral n]
          body = mconcat [BB.word32LE off <> BB.word32LE enc | (off, enc) <- entries]
       in Right
            (BL.toStrict
              (BB.toLazyByteString (mconcat (map BB.word32LE (header ++ index ++ page)) <> body)))
  where
    headerEmpty :: [Word32]
    headerEmpty =
      [ unwindVersion
      , 28, 0
      , 28, 0
      , 28, 0
      ]
    checkEntries :: Bool -> Word32 -> [(Word32, Word32)] -> Either String ()
    checkEntries _ _ [] = Right ()
    checkEntries seen prev ((off, enc) : rest)
      | seen && off <= prev =
          Left "unwind: unsorted or overlapping __unwind_info offsets"
      | enc == 0 = Left "unwind: zero compact-unwind encoding"
      | otherwise = checkEntries True off rest

-- | Audit a synthetic @__unwind_info@ section body
-- (See Note [Synthetic unwind profile]).
auditUnwindInfo :: B.ByteString -> Either String UnwindReport
auditUnwindInfo bs = do
  if B.length bs < 28
    then Left "unwind: truncated compact-unwind header"
    else Right ()
  version <- getU32LE bs 0
  expectEq "unwind header version" unwindVersion version
  _commonSect <- getU32LE bs 4
  commonCount <- getU32LE bs 8
  expectEq "unwind common-encodings count" 0 commonCount
  _persSect <- getU32LE bs 12
  persCount <- getU32LE bs 16
  expectEq "unwind personality count" 0 persCount
  indexSect <- getU32LE bs 20
  expectEq "unwind index section offset" 28 indexSect
  indexCount <- getU32LE bs 24
  if indexCount == 0
    then do
      expectEq "unwind empty-profile size" 28 (B.length bs)
      Right (UnwindReport [])
    else do
      expectEq "unwind index count" 1 indexCount
      if indexSect + 12 > fromIntegral (B.length bs)
        then Left "unwind: truncated compact-unwind index"
        else Right ()
      firstOff <- getU32LE bs (fromIntegral indexSect)
      pageOff <- getU32LE bs (fromIntegral indexSect + 4)
      expectEq "unwind page offset" 40 pageOff
      if fromIntegral pageOff + 12 > B.length bs
        then Left "unwind: truncated compact-unwind page header"
        else Right ()
      kind <- getU32LE bs (fromIntegral pageOff)
      expectEq "unwind page kind" unwindKindRegular kind
      entryPageOff <- getU32LE bs (fromIntegral pageOff + 4)
      expectEq "unwind entry page offset" 0 entryPageOff
      n <- getU32LE bs (fromIntegral pageOff + 8)
      if n == 0 || n > 65536
        then Left "unwind: implausible compact-unwind entry count"
        else Right ()
      let base = fromIntegral pageOff + 12
          wantLen = base + fromIntegral n * 8
      if wantLen > B.length bs
        then Left "unwind: truncated compact-unwind entries"
        else Right ()
      if wantLen /= B.length bs
        then Left "unwind: trailing bytes after compact-unwind entries"
        else Right ()
      entries <- mapM (readEntry base) [0 .. fromIntegral n - 1]
      checkEntryOrder entries
      firstActual <- case entries of
        [] -> Left "unwind: empty compact-unwind page"
        (e : _) -> Right (fst e)
      expectEq "unwind index first offset" firstOff firstActual
      Right (UnwindReport entries)
  where
    readEntry :: Int -> Int -> Either String (Word32, Word32)
    readEntry base i = do
      off <- getU32LE bs (base + i * 8)
      enc <- getU32LE bs (base + i * 8 + 4)
      if enc == 0
        then Left "unwind: zero compact-unwind encoding"
        else Right (off, enc)
    checkEntryOrder :: [(Word32, Word32)] -> Either String ()
    checkEntryOrder pairs = case pairs of
      [] -> Right ()
      [_] -> Right ()
      ((o1, _) : rest@((o2, _) : _)) ->
        if o1 < o2
          then checkEntryOrder rest
          else Left "unwind: unsorted or overlapping __unwind_info offsets"

-- ------------------------------------------------------------ .note.gnu.build-id

-- | @NT_GNU_BUILD_ID@ note type.
ntGnuBuildId :: Word32
ntGnuBuildId = 3

-- | Canonical digest: SHA-256 over @code <> rodata@ in that fixed
-- order. See Note [Build-ID canonical digest].
buildIdDigest :: B.ByteString -> B.ByteString -> B.ByteString
buildIdDigest code rodata = sha256 (code `B.append` rodata)

-- | Build the 48-byte @SHT_NOTE@ @.note.gnu.build-id@ payload.
-- See Note [Build-ID canonical digest].
emitBuildIdNote :: B.ByteString -> B.ByteString -> B.ByteString
emitBuildIdNote code rodata =
  B.concat
    [ B.pack (putU32LE 4 ++ putU32LE 32 ++ putU32LE ntGnuBuildId)
    , B.pack [0x47, 0x4E, 0x55, 0x00]
    , buildIdDigest code rodata
    ]

-- | Audit a @.note.gnu.build-id@ payload against its canonical
-- sections; See Note [Build-ID canonical digest].
auditBuildIdNote :: B.ByteString -> B.ByteString -> B.ByteString -> Either String BuildIdReport
auditBuildIdNote note code rodata = do
  if B.length note < 48
    then Left "buildid: truncated .note.gnu.build-id"
    else Right ()
  if B.length note /= 48
    then Left "buildid: trailing bytes after .note.gnu.build-id"
    else Right ()
  namesz <- getU32LE note 0
  expectEq ".note.gnu.build-id n_namesz" 4 namesz
  descsz <- getU32LE note 4
  expectEq ".note.gnu.build-id n_descsz" 32 descsz
  ntype <- getU32LE note 8
  expectEq ".note.gnu.build-id n_type" ntGnuBuildId ntype
  name <- getBytes note 12 4
  expectEq ".note.gnu.build-id name" (B.pack [0x47, 0x4E, 0x55, 0x00]) name
  got <- getBytes note 16 32
  expectEq ".note.gnu.build-id digest" (buildIdDigest code rodata) got
  Right (BuildIdReport got)

-- | Pin the @PT_NOTE@ file-offset alignment: note payloads are
-- 4-byte aligned (@sh_addralign@ 4), so a misaligned offset is
-- refused fail-closed.
auditNotePlacement :: Int -> Either String ()
auditNotePlacement off
  | off < 0 = Left "buildid: negative PT_NOTE offset"
  | off `mod` 4 /= 0 = Left "buildid: misaligned PT_NOTE offset (want 4-byte alignment)"
  | otherwise = Right ()
