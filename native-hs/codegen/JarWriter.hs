-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained pure-Haskell ZIP/JAR writer for the Goal 0030
-- Step 5 native packaging route: deterministic @STORED@ (method 0)
-- archives with the IEEE 802.3 CRC-32, so the native compiler can
-- package @.class@ files and @META-INF/MANIFEST.MF@ into an
-- executable @.jar@ without invoking @jar@, @java@ or Python.
--
-- Only pinned boot packages (@base@, @bytestring@, @containers@) are
-- used. Every archive is fully determined by its inputs: entries
-- travel in input order, the version fields are fixed (@20@ = 2.0,
-- made-by 20), the general purpose flag carries only the UTF-8 bit
-- (@0x0800@), and the DOS time/date are the fixed @1980-01-01
-- 00:00:00@ stamp. Binary assembly runs through
-- @Data.ByteString.Builder@ (flushed once with @toLazyByteString@
-- into @BS.toStrict@), so entry payloads are spliced as
-- @ByteString@s and never unpacked into @[Word8]@. Anything malformed
-- refuses with @Left@: an empty or CR/LF/NUL-carrying main class, a
-- surrogate code point in an entry name or the main class, entry
-- names that are empty, overlong, NUL- or backslash-carrying,
-- leading- or trailing-slash, or carrying @.@, @..@ or empty
-- segments, control characters (below @' '@ or @DEL@), duplicate
-- entry names (including a caller-passed @META-INF/MANIFEST.MF@
-- colliding with the generated manifest, checked with
-- @Data.Set@), sizes or offsets above the @u4@ bound, and
-- @STORED@ entries whose stored CRC-32 disagrees with the
-- payload (checked on both the raw-write and the raw-read paths,
-- See Note [STORED CRC Verification]). Entry counts above 65535 ride ZIP64 end records (exact @u8@
-- counts), which @java.util.jar.JarFile@ reads. Manifest header lines wrap at 72
-- UTF-8 bytes with @\r\n @ continuation, never splitting a
-- multi-byte character (matching the JAR specification and
-- @java.util.jar.Manifest@).
module JarWriter
  ( writeJar
  , crc32
  , encodeUtf8
  , decodeNameBytes
  , ZipEntryRaw (..)
  , writeJarRaw
  , writeJarWithManifestRaw
  , readZipEntriesRaw
  ) where

import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Builder as B
import Data.Char (chr, ord, toLower)
import Data.List (sortOn)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this writer was
-- audited and needs no complexity change. Duplicate entry names
-- already refuse through one 'Set.fromList' size test (O(N log N));
-- ordering rides 'sortOn' (O(N log N)); archive assembly runs through
-- one 'Data.ByteString.Builder' flush; hashing is the strict
-- single-pass CRC-32 ('crc32'). No 'nub', no membership scan, and no
-- append-in-a-loop remain on any path.
-- See Note [B3 Codegen Atoms Perf].

-- | The IEEE 802.3 CRC-32 (@polynomial 0xEDB88320@).
--
-- Note [HsCodegenCompileSpeed CRC-32]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The nibble table below is the standard reflected 16-entry CRC-32
-- table: entry @i@ is the CRC-32 remainder of the 4-bit value @i@,
-- so two table lookups replace eight data-dependent single-bit
-- steps per input byte (roughly quadrupling STORED-entry hashing
-- throughput on multi-module archives). The table is a pinned
-- 64-byte 'BS.ByteString' (16 little-endian 'Word32' entries
-- computed once from the polynomial, never hand-transcribed)
-- indexed by the masked low nibble, so every lookup is
-- bounds-correct by construction with no partial functions and no
-- catch-all case: the digest is bit-identical to the bitwise
-- reference. The standard check still holds:
-- @crc32 "123456789" == 0xCBF43926@ and @crc32 "" == 0x00000000@.
--
-- Totality (INV-QUAL-004, w247): the byte traversal in 'crc32' is
-- explicit strict tail recursion (See Note [HsCodegenCompileSpeed
-- CRC-32] at 'crc32'), so no thunk chain can build across a long
-- entry; the digest is bit-identical on every input.
-- See Note [HsCodegenCompileSpeed CRC-32] at 'crc32' and at the
-- 'storedRaws' call sites in @ExecutableJarAssembler@.
crc32 :: BS.ByteString -> Word32
crc32 bs = complement (goCrcB3 0xFFFFFFFF 0)
  where
    -- Total strict tail recursion over input bytes (INV-QUAL-004;
    -- See Note [HsCodegenCompileSpeed CRC-32]): the running digest
    -- is forced at every step, so long entries stay constant-space,
    -- with a digest bit-identical to the retired strict library fold
    -- on every input.
    len = BS.length bs
    goCrcB3 acc i
      | i >= len = acc
      | otherwise =
          let acc' = crcStep acc (BS.index bs i)
          in acc' `seq` goCrcB3 acc' (i + 1)

-- | One CRC-32 step over a byte (See Note [HsCodegenCompileSpeed CRC-32]).
{-# INLINE crcStep #-}
crcStep :: Word32 -> Word8 -> Word32
crcStep acc byte =
  let c0 = acc `xor` fromIntegral byte
      c1 = crcNibble (c0 .&. 0xF) `xor` (c0 `shiftR` 4)
  in crcNibble (c1 .&. 0xF) `xor` (c1 `shiftR` 4)

-- | Look up one nibble entry (See Note [HsCodegenCompileSpeed CRC-32]).
{-# INLINE crcNibble #-}
crcNibble :: Word32 -> Word32
crcNibble w =
  let o = fromIntegral (w .&. 0xF) * 4 :: Int
      b0 = fromIntegral (BS.index crcNibbleTable o) :: Word32
      b1 = fromIntegral (BS.index crcNibbleTable (o + 1)) :: Word32
      b2 = fromIntegral (BS.index crcNibbleTable (o + 2)) :: Word32
      b3 = fromIntegral (BS.index crcNibbleTable (o + 3)) :: Word32
  in b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24)

-- | The reflected 16-entry CRC-32 nibble table as 64 little-endian
-- bytes (See Note [HsCodegenCompileSpeed CRC-32] at 'crc32').
-- Computed once from the polynomial instead of hard-coding 64
-- literal bytes, so no transcription slip can skew an entry.
crcNibbleTable :: BS.ByteString
crcNibbleTable = BS.pack (concatMap entryBytes [0 .. 15])
  where
    entryBytes :: Word32 -> [Word8]
    entryBytes i =
      let v = nibbleRemainder i
      in [ fromIntegral v
         , fromIntegral (v `shiftR` 8)
         , fromIntegral (v `shiftR` 16)
         , fromIntegral (v `shiftR` 24)
         ]
    nibbleRemainder :: Word32 -> Word32
    nibbleRemainder = go (4 :: Int)
      where
        go :: Int -> Word32 -> Word32
        go 0 c = c
        go k c = go (k - 1)
          (if c .&. 1 == 1 then (c `shiftR` 1) `xor` 0xEDB88320 else c `shiftR` 1)

refuseUnless :: Bool -> String -> Either String ()
refuseUnless True _ = Right ()
refuseUnless False msg = Left ("jar writer: " ++ msg)

-- | Total per-entry prefix offsets: @take n (scanl (+) 0 sizes)@ keeps
-- one offset per entry and maps the empty archive to @[]@, where the
-- old partial init/scanl table was undefined on @[]@
-- (INV-QUAL-004). Identical to the old shape on every non-empty
-- input, since @scanl@ emits exactly one leading @0@.
prefixOffsets :: [Int] -> [Int]
prefixOffsets sizes = take (length sizes) (scanl (+) 0 sizes)

-- | Little-endian 16-bit header field as a single 2-byte chunk
-- (one allocation instead of two singleton 'B.word8' chunks).
u2le :: Int -> B.Builder
u2le n = B.word16LE (fromIntegral n)

-- | Little-endian 32-bit header field as a single 4-byte chunk
-- (one allocation instead of four singleton 'B.word8' chunks).
u4le :: Word32 -> B.Builder
u4le = B.word32LE

-- | Little-endian 64-bit header field (ZIP64 end records).
u8le :: Word64 -> B.Builder
u8le = B.word64LE

-- | ZIP signatures as single 4-byte chunks instead of four
-- singleton 'B.word8' chunks each.
sigLocal :: B.Builder
sigLocal = B.byteString (BS.pack [0x50, 0x4b, 0x03, 0x04])

sigCentral :: B.Builder
sigCentral = B.byteString (BS.pack [0x50, 0x4b, 0x01, 0x02])

sigEnd :: B.Builder
sigEnd = B.byteString (BS.pack [0x50, 0x4b, 0x05, 0x06])

sigZip64End :: B.Builder
sigZip64End = B.byteString (BS.pack [0x50, 0x4b, 0x06, 0x06])

sigZip64Locator :: B.Builder
sigZip64Locator = B.byteString (BS.pack [0x50, 0x4b, 0x06, 0x07])

-- | Standard UTF-8 encoding of one character. UTF-16 surrogate code
-- points (@0xD800@-@0xDFFF@) are refused: standard UTF-8 has no
-- encoding for them (only CESU-8 does), and @java.util.zip@ reads
-- entry names as standard UTF-8 under the @0x0800@ flag.
encodeCharUtf8 :: Char -> Either String [Word8]
encodeCharUtf8 c
  | v <= 0x7f = Right [fromIntegral v]
  | v <= 0x7ff =
      Right
        [ fromIntegral (0xc0 .|. (v `shiftR` 6))
        , fromIntegral (0x80 .|. (v .&. 0x3f))
        ]
  | v <= 0xd7ff =
      Right
        [ fromIntegral (0xe0 .|. (v `shiftR` 12))
        , fromIntegral (0x80 .|. ((v `shiftR` 6) .&. 0x3f))
        , fromIntegral (0x80 .|. (v .&. 0x3f))
        ]
  | v <= 0xdfff =
      Left "jar writer: name carries a UTF-16 surrogate"
  | v <= 0xffff =
      Right
        [ fromIntegral (0xe0 .|. (v `shiftR` 12))
        , fromIntegral (0x80 .|. ((v `shiftR` 6) .&. 0x3f))
        , fromIntegral (0x80 .|. (v .&. 0x3f))
        ]
  | otherwise =
      Right
        [ fromIntegral (0xf0 .|. (v `shiftR` 18))
        , fromIntegral (0x80 .|. ((v `shiftR` 12) .&. 0x3f))
        , fromIntegral (0x80 .|. ((v `shiftR` 6) .&. 0x3f))
        , fromIntegral (0x80 .|. (v .&. 0x3f))
        ]
  where
    v :: Int
    v = ord c

-- | Standard UTF-8 encoding of one name, refusing surrogate code
-- points in both entry names and the manifest @Main-Class@.
encodeUtf8 :: String -> Either String BS.ByteString
encodeUtf8 name = fmap (BS.pack . concat) (mapM encodeCharUtf8 name)

splitSlash :: String -> [String]
splitSlash [] = [""]
splitSlash ('/' : rest) = "" : splitSlash rest
splitSlash (c : rest) = case splitSlash rest of
  piece : pieces -> (c : piece) : pieces
  [] -> [[c]]

manifestName :: String
manifestName = "META-INF/MANIFEST.MF"

-- | Wrap one logical manifest line into physical lines of at most 72
-- UTF-8 bytes, joined with @\r\n @ continuation (JAR specification,
-- matching @java.util.jar.Manifest@). The leading continuation space
-- counts toward the 72-byte budget, so continuation chunks carry at
-- most 71 content bytes, and no multi-byte UTF-8 character is split.
wrapLine :: String -> Either String BS.ByteString
wrapLine line = do
  units <- mapM encodeCharUtf8 line
  let chunks = packChunks 72 units
  Right (BS.intercalate crlfSpace (map (BS.pack . concat) chunks))
  where
    crlfSpace :: BS.ByteString
    crlfSpace = BS.pack [0x0d, 0x0a, 0x20]
    packChunks :: Int -> [[Word8]] -> [[[Word8]]]
    packChunks _ [] = []
    packChunks cap rest =
      let (chunk, more) = takeChunk cap rest
      in chunk : packChunks 71 more
    takeChunk :: Int -> [[Word8]] -> ([[Word8]], [[Word8]])
    takeChunk _ [] = ([], [])
    takeChunk cap (u : us)
      | length u <= cap =
          let (got, left) = takeChunk (cap - length u) us
          in (u : got, left)
      | otherwise = ([], u : us)

manifestBytes :: String -> Either String BS.ByteString
manifestBytes mainClass = do
  versionLine <- wrapLine "Manifest-Version: 1.0"
  mainLine <- wrapLine ("Main-Class: " ++ mainClass)
  Right (BS.concat [versionLine, crlf, mainLine, crlf, crlf])
  where
    crlf :: BS.ByteString
    crlf = BS.pack [0x0d, 0x0a]

-- | Validate one entry name and encode it as UTF-8 bytes.
encodeEntryName :: String -> Either String BS.ByteString
encodeEntryName name = do
  (first, lastChar) <- case (name, reverse name) of
    (f : _, l : _) -> Right (f, l)
    _ -> Left "jar writer: entry name is empty"
  refuseUnless (not ('\0' `elem` name)) "entry name carries NUL"
  refuseUnless (not ('\\' `elem` name)) "entry name carries a backslash"
  -- Control characters (including CR/LF) would make the entry
  -- stream ambiguous to line-oriented ZIP tooling and manifest
  -- style readers even though libzip tolerates them; the raw
  -- splicing paths refuse them fail-closed, matching the CR/LF/NUL
  -- refusal on main-class and manifest-header values.
  refuseUnless (all (\c -> c >= ' ' && c /= '\DEL') name)
    "entry name carries a control character"
  refuseUnless (first /= '/') "entry name has a leading slash"
  refuseUnless (lastChar /= '/') "entry name has a trailing slash"
  refuseUnless (not (any (`elem` [".", ".."]) (splitSlash name)))
    "entry name carries . or .. segments"
  refuseUnless (not (any null (splitSlash name)))
    "JAR entry name has empty segment"
  bytes <- encodeUtf8 name
  refuseUnless (BS.length bytes <= 65535)
    "entry name exceeds 65535 UTF-8 bytes"
  Right bytes

-- | One validated entry: name bytes, payload, CRC-32 and size.
data JarEntry = JarEntry
  { entryName :: BS.ByteString
  , entryPayload :: BS.ByteString
  , entryCrc :: Word32
  , entrySize :: Word32
  } deriving (Show)

toEntry :: (String, BS.ByteString) -> Either String JarEntry
toEntry (name, payload) = do
  nameBytes <- encodeEntryName name
  let size64 = toInteger (BS.length payload)
  refuseUnless (size64 <= 0xFFFFFFFF) "entry size exceeds the u4 bound"
  Right JarEntry
    { entryName = nameBytes
    , entryPayload = payload
    , entryCrc = crc32 payload
    , entrySize = fromInteger size64
    }

-- | Fixed DOS stamp: @1980-01-01 00:00:00@.
dosTime :: B.Builder
dosTime = u2le 0x0000

dosDate :: B.Builder
dosDate = u2le 0x0021

localHeader :: JarEntry -> B.Builder
localHeader entry =
  sigLocal
    <> u2le 20
    <> u2le 0x0800
    <> u2le 0
    <> dosTime
    <> dosDate
    <> u4le (entryCrc entry)
    <> u4le (entrySize entry)
    <> u4le (entrySize entry)
    <> u2le (BS.length (entryName entry))
    <> u2le 0
    <> B.byteString (entryName entry)

centralHeader :: Int -> JarEntry -> B.Builder
centralHeader offset entry =
  sigCentral
    <> u2le 20
    <> u2le 20
    <> u2le 0x0800
    <> u2le 0
    <> dosTime
    <> dosDate
    <> u4le (entryCrc entry)
    <> u4le (entrySize entry)
    <> u4le (entrySize entry)
    <> u2le (BS.length (entryName entry))
    <> u2le 0
    <> u2le 0
    <> u2le 0
    <> u2le 0
    <> u4le 0
    <> u4le (fromIntegral offset)
    <> B.byteString (entryName entry)

endRecord :: Int -> Int -> Int -> B.Builder
endRecord count cdSize cdOffset
  | toInteger count <= 0xFFFF = endRecordClassic count cdSize cdOffset
  | otherwise =
      let zip64Offset = toInteger cdOffset + toInteger cdSize
      in zip64End (toInteger count) (toInteger cdSize) (toInteger cdOffset)
        <> zip64Locator zip64Offset
        <> endRecordClassic 0xFFFF 0xFFFFFFFF 0xFFFFFFFF

endRecordClassic :: Int -> Int -> Int -> B.Builder
endRecordClassic count cdSize cdOffset =
  sigEnd
    <> u2le 0
    <> u2le 0
    <> u2le count
    <> u2le count
    <> u4le (fromIntegral cdSize)
    <> u4le (fromIntegral cdOffset)
    <> u2le 0

-- | ZIP64 end of central directory: exact @u8@ counts and sizes for
-- archives whose entry count exceeds the classic @u2@ bound (the
-- 207-module boot jar carries one class per closure, far past
-- 65535 entries). @java.util.jar.JarFile@ -- used by the boot
-- verifier -- reads ZIP64. Per-entry headers stay @u4@ (still
-- refused above it), so only the end grows these two records.
zip64End :: Integer -> Integer -> Integer -> B.Builder
zip64End count cdSize cdOffset =
  sigZip64End
    <> u8le 44
    <> u2le 45
    <> u2le 45
    <> u4le 0
    <> u4le 0
    <> u8le (fromIntegral count)
    <> u8le (fromIntegral count)
    <> u8le (fromIntegral cdSize)
    <> u8le (fromIntegral cdOffset)

-- | ZIP64 end locator: points at the ZIP64 end record.
zip64Locator :: Integer -> B.Builder
zip64Locator zip64Offset =
  sigZip64Locator
    <> u4le 0
    <> u8le (fromIntegral zip64Offset)
    <> u4le 1

-- | Encode a deterministic @STORED@ ZIP/JAR. With @Just mainClass@
-- the archive opens with the generated @META-INF/MANIFEST.MF@
-- (@Main-Class@ manifest); a caller-passed entry under that name
-- then refuses as a duplicate, which closes D-034 by construction
-- on the native archive writer path.
writeJar :: Maybe String -> [(String, BS.ByteString)] -> Either String BS.ByteString
writeJar mainClass entries = do
  manifest <- case mainClass of
    Nothing -> Right []
    Just cls -> do
      refuseUnless (not (null cls)) "main class is empty"
      refuseUnless (all (\c -> c /= '\r' && c /= '\n' && c /= '\0') cls)
        "main class carries CR, LF or NUL"
      bytes <- manifestBytes cls
      Right [(manifestName, bytes)]
  let named = manifest ++ entries
      names = map fst named
  refuseUnless (Set.size (Set.fromList names) == length names)
    "duplicate entry name"
  jarEntries <- mapM toEntry named
  let sizes :: [Int]
      sizes =
        [ 30 + BS.length (entryName e) + fromIntegral (entrySize e)
        | e <- jarEntries
        ]
      offsets :: [Int]
      offsets = prefixOffsets sizes
  mapM_ (\off -> refuseUnless (toInteger off <= 0xFFFFFFFF)
    "entry offset exceeds the u4 bound") offsets
  let locals = foldMap (\e -> localHeader e <> B.byteString (entryPayload e)) jarEntries
      central = foldMap (uncurry centralHeader) (zip offsets jarEntries)
      cdOffset = sum sizes
      cdSize = sum [46 + BS.length (entryName e) | e <- jarEntries]
  refuseUnless (toInteger cdOffset <= 0xFFFFFFFF)
    "central directory offset exceeds the u4 bound"
  refuseUnless (toInteger cdSize <= 0xFFFFFFFF)
    "central directory size exceeds the u4 bound"
  Right (BS.toStrict (B.toLazyByteString
    (locals <> central <> endRecord (length jarEntries) cdSize cdOffset)))

-- ------------------------------------------------------------ raw splicing
--
-- 'ZipEntryRaw' carries an entry exactly as stored: the raw payload
-- bytes (uncompressed for method 0 @STORED@, raw deflated bytes for
-- method 8 @DEFLATED@) plus the stored CRC-32 and uncompressed size.
-- 'readZipEntriesRaw' parses the central directory and slices each
-- entry's stored bytes out of its local header without decompressing,
-- so a Java-built archive (for example the @DEFLATED@ boot archive)
-- can be re-packaged in pure Haskell with byte-identical payloads.
-- 'writeJarWithManifestRaw' re-emits raw entries deterministically
-- (manifest first, then ascending path order, fixed DOS stamp),
-- refusing duplicates, invalid names and inconsistent sizes.

-- | One entry exactly as stored: raw payload plus stored metadata.
-- The payload length is the stored (compressed) size; 'zerUncompSize'
-- is the stored uncompressed size (equal to the payload length for
-- method 0).
data ZipEntryRaw = ZipEntryRaw
  { zerPath :: !String
  , zerMethod :: !Word16 -- ^ 0 (@STORED@) or 8 (@DEFLATED@)
  , zerCrc32 :: !Word32
  , zerUncompSize :: !Word32
  , zerPayload :: !BS.ByteString -- ^ raw payload bytes
  } deriving (Show, Eq)

-- | Little-endian @u2@ at an absolute offset, bounds-checked.
getU16 :: BS.ByteString -> Int -> Either String Int
getU16 bs off = do
  refuseUnless (off >= 0 && off + 2 <= BS.length bs) "zip reader: out of bounds"
  let lo = fromIntegral (BS.index bs off) :: Int
      hi = fromIntegral (BS.index bs (off + 1)) :: Int
  Right (lo .|. (hi `shiftL` 8))

-- | Little-endian @u4@ at an absolute offset, bounds-checked.
getU32 :: BS.ByteString -> Int -> Either String Word32
getU32 bs off = do
  refuseUnless (off >= 0 && off + 4 <= BS.length bs) "zip reader: out of bounds"
  let b0 = fromIntegral (BS.index bs off) :: Word32
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
      b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
      b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
  Right (b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24))

-- | Locate the end-of-central-directory record by backward scan for
-- @0x06054b50@. A candidate offset only counts when its @u2@ comment
-- length (at @i + 20@) exactly reaches the end of input, so a
-- @PK\5\6@ sequence buried inside a comment (or entry data) is
-- skipped rather than mistaken for the record.
findEocd :: BS.ByteString -> Either String Int
findEocd bs = go (BS.length bs - 22)
  where
    lo = max 0 (BS.length bs - 22 - 65535)
    go i
      | i < lo = Left "jar writer: zip reader: end of central directory not found"
      | BS.index bs i == 0x50
          && BS.index bs (i + 1) == 0x4b
          && BS.index bs (i + 2) == 0x05
          && BS.index bs (i + 3) == 0x06
          && commentLen i == BS.length bs - (i + 22) =
        Right i
      | otherwise = go (i - 1)
    commentLen i =
      fromIntegral (BS.index bs (i + 20))
        .|. (fromIntegral (BS.index bs (i + 21)) `shiftL` 8) :: Int

-- | Strict UTF-8 decoding of an entry name; overlongs, surrogates
-- and out-of-range code points refuse.
-- See Note [Stack use when validating archive text].
decodeNameBytes :: BS.ByteString -> Either String String
decodeNameBytes bs
  | BS.all (< 0x80) bs = Right (Char8.unpack bs)
  | otherwise = go 0 []
  where
    len = BS.length bs
    go i acc
      | i >= len = Right (reverse acc)
      | otherwise = do
          (c, width) <- decodeAt i (BS.index bs i)
          c `seq` go (i + width) (c : acc)
    decodeAt i b0
      | b0 < 0x80 = Right (chr (fromIntegral b0), 1)
      | b0 >= 0xc2 && b0 <= 0xdf = two i b0 0x1f
      | b0 >= 0xe0 && b0 <= 0xef = three i b0
      | b0 >= 0xf0 && b0 <= 0xf4 = four i b0
      | otherwise = Left "jar writer: zip reader: malformed entry name"
    cont i j = do
      refuseUnless (i + j < len) "zip reader: truncated entry name"
      let b = BS.index bs (i + j)
      refuseUnless (b >= 0x80 && b <= 0xbf) "zip reader: malformed entry name"
      Right (fromIntegral (b .&. 0x3f) :: Int)
    two i b0 mask = do
      c1 <- cont i 1
      Right (chr (((fromIntegral (b0 .&. mask)) `shiftL` 6) .|. c1), 2)
    three i b0 = do
      c1 <- cont i 1
      c2 <- cont i 2
      let v = ((fromIntegral (b0 .&. 0x0f)) `shiftL` 12) .|. (c1 `shiftL` 6) .|. c2
      refuseUnless (v < 0xd800 || v > 0xdfff) "zip reader: surrogate entry name"
      refuseUnless (v >= 0x800 || b0 /= 0xe0) "zip reader: overlong entry name"
      Right (chr v, 3)
    four i b0 = do
      c1 <- cont i 1
      c2 <- cont i 2
      c3 <- cont i 3
      let v = ((fromIntegral (b0 .&. 0x07)) `shiftL` 18)
            .|. (c1 `shiftL` 12) .|. (c2 `shiftL` 6) .|. c3
      refuseUnless (v >= 0x10000 && v <= 0x10ffff) "zip reader: out-of-range entry name"
      Right (chr v, 4)

-- Note [Stack use when validating archive text]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The boot reader uses the same strict UTF-8 decoder for entry names
-- and entire link manifests. GHC.Internal.Types alone has a 17 MB
-- manifest. Consing after the recursive Either bind kept a stack frame
-- per scalar and exhausted the compiler's -K64m stack. Validate ASCII
-- before unpacking so the common case can stream the resulting list.
-- For other input accumulate already decoded scalars in reverse. The
-- tail call still checks every byte before returning Right, including
-- malformed suffixes that a consumer may never demand.

-- | Parse one central-directory entry at @off@: @(nextOff, Maybe
-- ZipEntryRaw)@, where directory entries parse to 'Nothing' and are
-- skipped by the caller.
readCentralOne :: BS.ByteString -> Int -> Either String (Int, Maybe ZipEntryRaw)
readCentralOne bs off = do
  sig <- getU32 bs off
  refuseUnless (sig == 0x02014b50) "zip reader: bad central directory signature"
  flags <- getU16 bs (off + 8)
  refuseUnless (flags .&. 0x0041 == 0) "zip reader: encrypted entry refused"
  method <- getU16 bs (off + 10)
  refuseUnless (method == 0 || method == 8) "zip reader: unsupported compression method"
  crc <- getU32 bs (off + 16)
  compSize <- getU32 bs (off + 20)
  uncompSize <- getU32 bs (off + 24)
  nameLen <- getU16 bs (off + 28)
  extraLen <- getU16 bs (off + 30)
  commentLen <- getU16 bs (off + 32)
  localOff <- getU32 bs (off + 42)
  let nameStart = off + 46
      nextOff = nameStart + nameLen + extraLen + commentLen
  refuseUnless (nextOff <= BS.length bs) "zip reader: central directory overruns input"
  nameBytes <- Right (BS.take nameLen (BS.drop nameStart bs))
  name <- decodeNameBytes nameBytes
  let isDir = case reverse name of
        ('/' : _) -> True
        _ -> False
  entry <- if isDir
    then Right Nothing
    else do
      let local = fromIntegral localOff
      refuseUnless (local + 30 <= BS.length bs) "zip reader: local header out of bounds"
      localSig <- getU32 bs local
      refuseUnless (localSig == 0x04034b50) "zip reader: bad local header signature"
      localFlags <- getU16 bs (local + 6)
      refuseUnless (localFlags .&. 0x0041 == 0) "zip reader: encrypted entry refused"
      localMethod <- getU16 bs (local + 8)
      refuseUnless (localMethod == method) "zip reader: local/central method mismatch"
      localNameLen <- getU16 bs (local + 26)
      localExtraLen <- getU16 bs (local + 28)
      refuseUnless (localNameLen == nameLen) "zip reader: local/central name length mismatch"
      localName <- Right (BS.take nameLen (BS.drop (local + 30) bs))
      refuseUnless (localName == nameBytes) "zip reader: local/central name mismatch"
      -- The central compressed size is authoritative, so entries
      -- written with a data descriptor (bit 3, sizes deferred) slice
      -- exactly their stored bytes; the descriptor, if any, is left
      -- unread past the payload.
      let dataStart = local + 30 + localNameLen + localExtraLen
          compLen = fromIntegral compSize
          payload = BS.take compLen (BS.drop dataStart bs)
      refuseUnless (dataStart + compLen <= BS.length bs) "zip reader: entry payload out of bounds"
      -- See Note [STORED CRC Verification] at 'checkStoredCrcRaw':
      -- a STORED payload whose recomputed digest disagrees with
      -- the central directory refuses here, so a bit-flipped boot
      -- or dependency archive fails closed at read time instead
      -- of being re-spliced into the assembled executable jar.
      -- DEFLATED payloads keep the historical unchecked splice.
      checkStoredCrcRaw method crc payload
      Right (Just ZipEntryRaw
        { zerPath = name
        , zerMethod = fromIntegral method
        , zerCrc32 = crc
        , zerUncompSize = uncompSize
        , zerPayload = payload
        })
  Right (nextOff, entry)

-- | Parse every central-directory entry, skipping directories.
-- Methods other than 0 (@STORED@) and 8 (@DEFLATED@) refuse, as do
-- multi-disk archives, ZIP64 sentinel sizes/counts/offsets, a
-- central directory whose entries do not exactly fill its extent,
-- and @STORED@ entries whose CRC-32 disagrees with the payload
-- (See Note [STORED CRC Verification]).
readZipEntriesRaw :: BS.ByteString -> Either String [ZipEntryRaw]
readZipEntriesRaw bs = do
  refuseUnless (BS.length bs >= 22) "zip reader: input too short"
  eocd <- findEocd bs
  diskNum <- getU16 bs (eocd + 4)
  cdDisk <- getU16 bs (eocd + 6)
  diskCount <- getU16 bs (eocd + 8)
  count <- getU16 bs (eocd + 10)
  cdSize <- getU32 bs (eocd + 12)
  cdOff <- getU32 bs (eocd + 16)
  refuseUnless (diskNum == 0) "zip reader: multi-disk archive refused"
  refuseUnless (cdDisk == 0) "zip reader: multi-disk archive refused"
  refuseUnless (diskCount == count) "zip reader: split central directory refused"
  refuseUnless (count /= 0xFFFF) "zip reader: ZIP64 entry count refused"
  refuseUnless (cdSize /= 0xFFFFFFFF) "zip reader: ZIP64 central directory refused"
  refuseUnless (cdOff /= 0xFFFFFFFF) "zip reader: ZIP64 central directory refused"
  let cdStart = fromIntegral cdOff
  refuseUnless (cdStart + fromIntegral cdSize <= BS.length bs)
    "zip reader: central directory out of bounds"
  (finalOff, entries) <- go cdStart count []
  refuseUnless (finalOff == cdStart + fromIntegral cdSize)
    "zip reader: central directory size mismatch"
  Right entries
  where
    go off 0 acc = Right (off, reverse acc)
    go off n acc = do
      (nextOff, entry) <- readCentralOne bs off
      go nextOff (n - 1) (maybe acc (: acc) entry)

-- | JAR manifest header-name characters (JAR specification,
-- @attribute-name@): ASCII alphanumerics, @-@ and @_@ only. A space
-- or any other punctuation in a name would make the physical line
-- ambiguous to @java.util.jar.Manifest@ readers even though the
-- colon split alone would still parse.
validHeaderChar :: Char -> Bool
validHeaderChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '-' || c == '_'

-- | Case-folded header name for duplicate detection: manifest
-- attribute names compare case-insensitively
-- (@java.util.jar.Attributes@ folds names), so @X-A@ and @x-a@
-- (or a caller-supplied @main-class@ extra shadowing the
-- generated @Main-Class@) are the same header.
lowerHeaderName :: String -> String
lowerHeaderName = map toLower

-- | The manifest payload for the raw writer: @Manifest-Version@, an
-- optional @Main-Class@, caller-supplied extra headers, and the
-- closing blank line. Header names must be valid JAR attribute
-- names (@validHeaderChar@, nonempty); values refuse CR, LF and
-- NUL. Header names refuse duplicates case-insensitively across
-- the generated headers and the extras, so a caller extra can
-- never shadow @Manifest-Version@ or @Main-Class@ with a second,
-- reader-dependent value: the assembly is one deterministic
-- header list in input order, or it refuses.
manifestBytesRaw :: Maybe String -> [(String, String)] -> Either String BS.ByteString
manifestBytesRaw mainClass extras = do
  versionLine <- wrapLine "Manifest-Version: 1.0"
  mainLines <- case mainClass of
    Nothing -> Right []
    Just cls -> do
      refuseUnless (not (null cls)) "main class is empty"
      refuseUnless (all (\c -> c /= '\r' && c /= '\n' && c /= '\0') cls)
        "main class carries CR, LF or NUL"
      extra <- wrapLine ("Main-Class: " ++ cls)
      Right [extra]
  extraLines <- mapM headerLine extras
  let generatedNames = "manifest-version"
        : [lowerHeaderName "Main-Class" | Just _ <- [mainClass]]
      allNames = generatedNames ++ map (lowerHeaderName . fst) extras
  refuseUnless (Set.size (Set.fromList allNames) == length allNames)
    "duplicate manifest header name"
  let crlf = BS.pack [0x0d, 0x0a]
  Right (BS.concat ([versionLine, crlf] ++ concatMap (\l -> [l, crlf]) (mainLines ++ extraLines) ++ [crlf]))
  where
    headerLine (key, value) = do
      refuseUnless (not (null key)) "manifest header name is empty"
      refuseUnless (all validHeaderChar key)
        "manifest header name is not a valid JAR attribute name"
      refuseUnless (all (\c -> c /= '\r' && c /= '\n' && c /= '\0') value)
        "manifest header value carries CR, LF or NUL"
      wrapLine (key ++ ": " ++ value)

-- | One validated raw entry: name bytes plus stored sizes.
data RawEntry = RawEntry
  { rawName :: BS.ByteString
  , rawMethod :: Int
  , rawCrc :: Word32
  , rawComp :: Word32
  , rawUncomp :: Word32
  , rawPayload :: BS.ByteString
  } deriving (Show)

-- Note [STORED CRC Verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A raw @STORED@ (method 0) entry carries its payload verbatim, so
-- the stored CRC-32 is a pure function of the payload bytes: this
-- writer recomputes it with 'crc32' and refuses any mismatch
-- instead of splicing a caller-supplied digest into the local and
-- central headers. Without the check a stale or corrupt digest
-- produced an archive that @java.util.zip.ZipFile@ accepts at
-- open time and rejects only when the entry is read -- a corrupt
-- jar that looked deterministic until first use. The check runs
-- on both raw paths: 'toRawEntry' gates emission through
-- 'writeJarWithManifestRaw', and 'readCentralOne' gates the
-- reader (and therefore every re-splice through
-- @ExecutableJarAssembler@) on the same predicate. @DEFLATED@
-- (method 8) entries are exempt: their digest covers the inflated
-- bytes, which this pure splicing layer never materializes.
-- See Note [STORED CRC Verification] at 'checkStoredCrcRaw',
-- 'toRawEntry' and 'readCentralOne'.
checkStoredCrcRaw :: Int -> Word32 -> BS.ByteString -> Either String ()
checkStoredCrcRaw method storedCrc payload
  | method /= 0 = Right ()
  | crc32 payload == storedCrc = Right ()
  | otherwise = Left "jar writer: STORED CRC mismatch"

toRawEntry :: ZipEntryRaw -> Either String RawEntry
toRawEntry entry = do
  nameBytes <- encodeEntryName (zerPath entry)
  let method = fromIntegral (zerMethod entry) :: Int
  refuseUnless (method == 0 || method == 8) "jar writer: unsupported raw method"
  let compLen = toInteger (BS.length (zerPayload entry))
  refuseUnless (compLen <= 0xFFFFFFFF) "jar writer: raw payload exceeds the u4 bound"
  refuseUnless (toInteger (zerUncompSize entry) <= 0xFFFFFFFF) "jar writer: raw size exceeds the u4 bound"
  refuseUnless (method /= 0 || compLen == toInteger (zerUncompSize entry))
    "jar writer: STORED raw sizes disagree"
  -- See Note [STORED CRC Verification] at 'checkStoredCrcRaw':
  -- a STORED digest that disagrees with its payload refuses here
  -- rather than being copied into both headers verbatim.
  checkStoredCrcRaw method (zerCrc32 entry) (zerPayload entry)
  Right RawEntry
    { rawName = nameBytes
    , rawMethod = method
    , rawCrc = zerCrc32 entry
    , rawComp = fromInteger compLen
    , rawUncomp = zerUncompSize entry
    , rawPayload = zerPayload entry
    }

rawLocalHeader :: RawEntry -> B.Builder
rawLocalHeader entry =
  sigLocal
    <> u2le 20
    <> u2le 0x0800
    <> u2le (rawMethod entry)
    <> dosTime
    <> dosDate
    <> u4le (rawCrc entry)
    <> u4le (rawComp entry)
    <> u4le (rawUncomp entry)
    <> u2le (BS.length (rawName entry))
    <> u2le 0
    <> B.byteString (rawName entry)

rawCentralHeader :: Int -> RawEntry -> B.Builder
rawCentralHeader offset entry =
  sigCentral
    <> u2le 20
    <> u2le 20
    <> u2le 0x0800
    <> u2le (rawMethod entry)
    <> dosTime
    <> dosDate
    <> u4le (rawCrc entry)
    <> u4le (rawComp entry)
    <> u4le (rawUncomp entry)
    <> u2le (BS.length (rawName entry))
    <> u2le 0
    <> u2le 0
    <> u2le 0
    <> u2le 0
    <> u4le 0
    <> u4le (fromIntegral offset)
    <> B.byteString (rawName entry)

-- | Encode raw entries deterministically with a generated manifest.
-- With @Just mainClass@ the archive opens with the generated
-- @META-INF/MANIFEST.MF@ (@STORED@); a caller-passed entry under that
-- name then refuses as a duplicate. Entries travel sorted by path
-- after the manifest. Sizes, offsets and counts above the @u4@/@u2@
-- bounds refuse, as do duplicate entry names and inconsistent
-- @STORED@ sizes.
writeJarWithManifestRaw :: Maybe String -> [(String, String)] -> [ZipEntryRaw] -> Either String BS.ByteString
writeJarWithManifestRaw mainClass extras entries = do
  case mainClass of
    Nothing -> refuseUnless (null extras) "manifest extras require a main class"
    Just _ -> Right ()
  manifestRaw <- case mainClass of
    Nothing -> Right []
    Just _ -> do
      bytes <- manifestBytesRaw mainClass extras
      toRawEntry (ZipEntryRaw manifestName 0 (crc32 bytes)
        (fromIntegral (BS.length bytes)) bytes) >>= \m -> Right [m]
  raws <- mapM toRawEntry entries
  let allNames = map rawName (manifestRaw ++ raws)
  refuseUnless (Set.size (Set.fromList allNames) == length allNames)
    "duplicate entry name"
  let allOrdered = manifestRaw ++ sortOnRaw raws
      allSizes = [30 + BS.length (rawName e) + fromIntegral (rawComp e) | e <- allOrdered]
      allOffsets = prefixOffsets allSizes
  mapM_ (\off -> refuseUnless (toInteger off <= 0xFFFFFFFF)
    "entry offset exceeds the u4 bound") allOffsets
  let allLocals = foldMap (\e -> rawLocalHeader e <> B.byteString (rawPayload e)) allOrdered
      allCentral = foldMap (uncurry rawCentralHeader) (zip allOffsets allOrdered)
      allCdOffset = sum allSizes
      allCdSize = sum [46 + BS.length (rawName e) | e <- allOrdered]
  refuseUnless (toInteger allCdOffset <= 0xFFFFFFFF)
    "central directory offset exceeds the u4 bound"
  refuseUnless (toInteger allCdSize <= 0xFFFFFFFF)
    "central directory size exceeds the u4 bound"
  Right (BS.toStrict (B.toLazyByteString
    (allLocals <> allCentral <> endRecord (length allOrdered) allCdSize allCdOffset)))

-- | Caller entries sort ascending by path; the manifest (when
-- present) is prepended by the caller and stays first.
sortOnRaw :: [RawEntry] -> [RawEntry]
sortOnRaw = sortOn rawName

-- | Encode raw entries with no manifest.
writeJarRaw :: [ZipEntryRaw] -> Either String BS.ByteString
writeJarRaw = writeJarWithManifestRaw Nothing []
