-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained pure-Haskell ZIP/JAR writer for the Goal 0030
-- Step 5 native packaging route: deterministic @STORED@ (method 0)
-- archives with the IEEE 802.3 CRC-32, so the native compiler can
-- package @.class@ files and @META-INF/MANIFEST.MF@ into an
-- executable @.jar@ without invoking @jar@, @java@ or Python.
--
-- Only pinned boot packages (@base@, @bytestring@) are used. Every
-- archive is fully determined by its inputs: entries travel in input
-- order, the version fields are fixed (@20@ = 2.0, made-by 20), the
-- general purpose flag carries only the UTF-8 bit (@0x0800@), and the
-- DOS time/date are the fixed @1980-01-01 00:00:00@ stamp. Anything
-- malformed refuses with @Left@: an empty or CR/LF/NUL-carrying main
-- class, entry names that are empty, overlong, NUL- or
-- backslash-carrying, leading- or trailing-slash, or carrying @.@
-- or @..@ segments, duplicate entry names (including a caller-passed
-- @META-INF/MANIFEST.MF@ colliding with the generated manifest),
-- entry counts above 65535, and sizes or offsets above the @u4@
-- bound.
module JarWriter
  ( writeJar
  , crc32
  ) where

import Data.Bits (complement, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.List (nub)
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

u2le :: Int -> [Word8]
u2le n =
  [ fromIntegral (n .&. 0xff)
  , fromIntegral ((n `shiftR` 8) .&. 0xff)
  ]

u4le :: Word32 -> [Word8]
u4le n =
  [ fromIntegral (n .&. 0xff)
  , fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral ((n `shiftR` 16) .&. 0xff)
  , fromIntegral ((n `shiftR` 24) .&. 0xff)
  ]

-- | Standard UTF-8 encoding of one name.
encodeUtf8 :: String -> [Word8]
encodeUtf8 = concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar c
      | v <= 0x7f = [fromIntegral v]
      | v <= 0x7ff =
          [ fromIntegral (0xc0 .|. (v `shiftR` 6))
          , fromIntegral (0x80 .|. (v .&. 0x3f))
          ]
      | v <= 0xffff =
          [ fromIntegral (0xe0 .|. (v `shiftR` 12))
          , fromIntegral (0x80 .|. ((v `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 .|. (v .&. 0x3f))
          ]
      | otherwise =
          [ fromIntegral (0xf0 .|. (v `shiftR` 18))
          , fromIntegral (0x80 .|. ((v `shiftR` 12) .&. 0x3f))
          , fromIntegral (0x80 .|. ((v `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 .|. (v .&. 0x3f))
          ]
      where
        v :: Int
        v = ord c

splitSlash :: String -> [String]
splitSlash [] = [""]
splitSlash ('/' : rest) = "" : splitSlash rest
splitSlash (c : rest) = case splitSlash rest of
  piece : pieces -> (c : piece) : pieces
  [] -> [[c]]

manifestName :: String
manifestName = "META-INF/MANIFEST.MF"

manifestBytes :: String -> [Word8]
manifestBytes mainClass =
  map (fromIntegral . ord)
    ("Manifest-Version: 1.0\r\nMain-Class: " ++ mainClass ++ "\r\n\r\n")

-- | Validate one entry name and encode it as UTF-8 bytes.
encodeEntryName :: String -> Either String [Word8]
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
  let bytes = encodeUtf8 name
  refuseUnless (length bytes <= 65535)
    "entry name exceeds 65535 UTF-8 bytes"
  Right bytes

-- | One validated entry: name bytes, payload, CRC-32 and size.
data JarEntry = JarEntry
  { entryName :: [Word8]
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
dosTime :: [Word8]
dosTime = u2le 0x0000

dosDate :: [Word8]
dosDate = u2le 0x0021

localHeader :: JarEntry -> [Word8]
localHeader entry =
  [0x50, 0x4b, 0x03, 0x04]
    ++ u2le 20
    ++ u2le 0x0800
    ++ u2le 0
    ++ dosTime
    ++ dosDate
    ++ u4le (entryCrc entry)
    ++ u4le (entrySize entry)
    ++ u4le (entrySize entry)
    ++ u2le (length (entryName entry))
    ++ u2le 0
    ++ entryName entry

centralHeader :: Int -> JarEntry -> [Word8]
centralHeader offset entry =
  [0x50, 0x4b, 0x01, 0x02]
    ++ u2le 20
    ++ u2le 20
    ++ u2le 0x0800
    ++ u2le 0
    ++ dosTime
    ++ dosDate
    ++ u4le (entryCrc entry)
    ++ u4le (entrySize entry)
    ++ u4le (entrySize entry)
    ++ u2le (length (entryName entry))
    ++ u2le 0
    ++ u2le 0
    ++ u2le 0
    ++ u2le 0
    ++ u4le 0
    ++ u4le (fromIntegral offset)
    ++ entryName entry

endRecord :: Int -> Int -> Int -> [Word8]
endRecord count cdSize cdOffset =
  [0x50, 0x4b, 0x05, 0x06]
    ++ u2le 0
    ++ u2le 0
    ++ u2le count
    ++ u2le count
    ++ u4le (fromIntegral cdSize)
    ++ u4le (fromIntegral cdOffset)
    ++ u2le 0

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
      Right [(manifestName, BS.pack (manifestBytes cls))]
  let named = manifest ++ entries
  refuseUnless (length named <= 65535) "entry count exceeds 65535"
  let names = map fst named
  refuseUnless (length (nub names) == length names)
    "duplicate entry name"
  jarEntries <- mapM toEntry named
  let sizes :: [Int]
      sizes =
        [ 30 + length (entryName e) + fromIntegral (entrySize e)
        | e <- jarEntries
        ]
      offsets :: [Int]
      offsets = init (scanl (+) 0 sizes)
  mapM_ (\off -> refuseUnless (toInteger off <= 0xFFFFFFFF)
    "entry offset exceeds the u4 bound") offsets
  let locals = concat
        [ localHeader e ++ BS.unpack (entryPayload e)
        | e <- jarEntries
        ]
      central = concat (zipWith centralHeader offsets jarEntries)
      cdOffset = length locals
      cdSize = length central
  refuseUnless (toInteger cdOffset <= 0xFFFFFFFF)
    "central directory offset exceeds the u4 bound"
  refuseUnless (toInteger cdSize <= 0xFFFFFFFF)
    "central directory size exceeds the u4 bound"
  Right (BS.pack (locals ++ central ++ endRecord (length jarEntries) cdSize cdOffset))
