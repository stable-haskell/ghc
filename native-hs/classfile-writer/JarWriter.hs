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
-- segments, duplicate entry names (including a caller-passed
-- @META-INF/MANIFEST.MF@ colliding with the generated manifest,
-- checked with @Data.Set@), entry counts above 65535, and sizes or
-- offsets above the @u4@ bound. Manifest header lines wrap at 72
-- UTF-8 bytes with @\r\n @ continuation, never splitting a
-- multi-byte character (matching the JAR specification and
-- @java.util.jar.Manifest@).
module JarWriter
  ( writeJar
  , crc32
  , encodeUtf8
  ) where

import Data.Bits (complement, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import Data.Char (ord)
import qualified Data.Set as Set
import Data.Word (Word8, Word32)

-- | The IEEE 802.3 CRC-32 (@polynomial 0xEDB88320@), computed
-- bitwise so no table package is needed. The standard check holds:
-- @crc32 "123456789" == 0xCBF43926@ and @crc32 "" == 0x00000000@.
crc32 :: BS.ByteString -> Word32
crc32 = complement . BS.foldl' step 0xFFFFFFFF
  where
    step :: Word32 -> Word8 -> Word32
    step acc byte = go (8 :: Int) (acc `xor` fromIntegral byte)
    go :: Int -> Word32 -> Word32
    go 0 acc = acc
    go k acc = go (k - 1)
      (if acc .&. 1 == 1 then (acc `shiftR` 1) `xor` 0xEDB88320 else acc `shiftR` 1)

refuseUnless :: Bool -> String -> Either String ()
refuseUnless True _ = Right ()
refuseUnless False msg = Left ("jar writer: " ++ msg)

u2le :: Int -> B.Builder
u2le n =
  B.word8 (fromIntegral (n .&. 0xff))
    <> B.word8 (fromIntegral ((n `shiftR` 8) .&. 0xff))

u4le :: Word32 -> B.Builder
u4le n =
  B.word8 (fromIntegral (n .&. 0xff))
    <> B.word8 (fromIntegral ((n `shiftR` 8) .&. 0xff))
    <> B.word8 (fromIntegral ((n `shiftR` 16) .&. 0xff))
    <> B.word8 (fromIntegral ((n `shiftR` 24) .&. 0xff))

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
  B.word8 0x50 <> B.word8 0x4b <> B.word8 0x03 <> B.word8 0x04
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
  B.word8 0x50 <> B.word8 0x4b <> B.word8 0x01 <> B.word8 0x02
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
endRecord count cdSize cdOffset =
  B.word8 0x50 <> B.word8 0x4b <> B.word8 0x05 <> B.word8 0x06
    <> u2le 0
    <> u2le 0
    <> u2le count
    <> u2le count
    <> u4le (fromIntegral cdSize)
    <> u4le (fromIntegral cdOffset)
    <> u2le 0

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
  refuseUnless (length named <= 65535) "entry count exceeds 65535"
  let names = map fst named
  refuseUnless (Set.size (Set.fromList names) == length names)
    "duplicate entry name"
  jarEntries <- mapM toEntry named
  let sizes :: [Int]
      sizes =
        [ 30 + BS.length (entryName e) + fromIntegral (entrySize e)
        | e <- jarEntries
        ]
      offsets :: [Int]
      offsets = init (scanl (+) 0 sizes)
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
