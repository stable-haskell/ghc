-- SPDX-License-Identifier: Apache-2.0
-- | Pixel-matrix facet: @(package x test_suite x target)@ verdict grid as
-- JSON plus a minimal valid PNG rendering (pure Haskell; integrity via
-- CRC-32 checksums, which are not cryptography).
module StackagePixelFacet
  ( PixelCell (..)
  , emitPixelJson
  , emitPixelPng
  ) where

import Data.Bits (shiftR, xor, (.&.))
import Data.Char (ord)
import Data.List (intercalate, nub, sort)
import Data.Word (Word32, Word8)
import StackageReportEmitter (CampaignReport (..), PackageRecord (..), SuiteRecord (..))
import StackageSnapshotModel (jsonEscape)

data PixelCell = PixelCell
  { pxPackage :: String
  , pxSuite :: String
  , pxTarget :: String
  , pxVerdict :: String
  } deriving (Eq, Show)

q :: String -> String
q s = "\"" ++ jsonEscape s ++ "\""

cellsOf :: CampaignReport -> [PixelCell]
cellsOf r =
  concatMap
    (\p ->
       concatMap
         (\s ->
            [ PixelCell (prName p) (srSuite s) "native-ghc914" (nativeVerdict s)
            , PixelCell (prName p) (srSuite s) "jvm-temurin25" (temurinVerdict s)
            , PixelCell (prName p) (srSuite s) "jvm-graalvm25" (graalVerdictOf s)
            ])
         (prSuites p))
    (crPackages r)
  where
    nativeVerdict s = case srNativeExit s of
      Just 0 -> "native-pass"
      Just n -> "native-fail:" ++ show n
      Nothing -> "native-not-built"
    temurinVerdict s
      | null (srVerdict s) = "temurin-not-run"
      | otherwise = srVerdict s
    graalVerdictOf s
      | null (srGraalVerdict s) = "graal-not-run"
      | otherwise = srGraalVerdict s

emitPixelJson :: CampaignReport -> String
emitPixelJson r =
  "{\"cells\":["
    ++ intercalate "," (map emitCell cells)
    ++ "],\"summary\":" ++ emitSummary cells
    ++ "}"
  where
    cells = cellsOf r
    emitCell c =
      "{\"package\":" ++ q (pxPackage c)
        ++ ",\"suite\":" ++ q (pxSuite c)
        ++ ",\"target\":" ++ q (pxTarget c)
        ++ ",\"verdict\":" ++ q (pxVerdict c)
        ++ "}"
    -- Pixel verdict buckets mirror the campaign taxonomy: the slug before
    -- the first colon (@pass-exact@, @compile-failure@, @native-pass@,
    -- ...). Cell, per-target and per-bucket counts stay mutually
    -- consistent by construction (all three derive from the same cells).
    emitSummary cs =
      "{\"cells\":" ++ show (length cs)
        ++ ",\"targets\":" ++ emitPairs [(t, countTarget t cs) | t <- targets]
        ++ ",\"verdicts\":" ++ emitPairs [(b, countBucket b cs) | b <- buckets cs]
        ++ "}"
    targets = ["native-ghc914", "jvm-temurin25", "jvm-graalvm25"]
    countTarget t cs = length [c | c <- cs, pxTarget c == t]
    buckets cs = nub (sort (map bucketOf cs))
    bucketOf c = takeWhile (/= ':') (pxVerdict c)
    countBucket b cs = length [c | c <- cs, bucketOf c == b]
    emitPairs ps =
      "{"
        ++ intercalate
             ","
             ["\"" ++ jsonEscape b ++ "\":" ++ show n | (b, n) <- ps]
        ++ "}"

-- ------------------------------------------------------- minimal PNG writer

verdictColor :: String -> (Word8, Word8, Word8)
verdictColor v
  | v == "pass-exact" = (46, 160, 67)
  | v == "pass-normalized" = (63, 185, 80)
  | v == "test-failure-parity" = (210, 153, 34)
  | "compile-failure" `isPfx` v = (248, 81, 73)
  | "semantic-mismatch" `isPfx` v = (248, 81, 73)
  | v == "timeout" = (248, 81, 73)
  | "native-pass" == v = (46, 160, 67)
  | "native-fail" `isPfx` v = (248, 81, 73)
  | otherwise = (139, 148, 158)
  where
    isPfx p s = take (length p) s == p

-- | Render the grid as a PNG (one row per cell, 16px squares). Layout is
-- row-major over @(package, suite, target)@ sorted triples.
emitPixelPng :: CampaignReport -> [Word8]
emitPixelPng r =
  let cells = cellsOf r
      n = max 1 (length cells)
      sq = 8
      width = 2 * sq
      height = n * sq
      rows =
        concatMap
          (\c ->
             let (rr, gg, bb) = verdictColor (pxVerdict c)
              in replicate sq (0 : concat (replicate width [rr, gg, bb])))
          cells
      raw = concat rows
      ihdr = chunk "IHDR" (be32 (fromIntegral width) ++ be32 (fromIntegral height) ++ [8, 2, 0, 0, 0])
      idat = chunk "IDAT" (zlibStored raw)
      iend = chunk "IEND" []
   in pngSig ++ ihdr ++ idat ++ iend

pngSig :: [Word8]
pngSig = [137, 80, 78, 71, 13, 10, 26, 10]

be32 :: Word32 -> [Word8]
be32 w =
  [ fromIntegral ((w `shiftR` 24) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral (w .&. 0xFF)
  ]

chunk :: String -> [Word8] -> [Word8]
chunk typ payload =
  be32 (fromIntegral (length payload))
    ++ map (fromIntegral . ord) typ ++ payload ++ be32 (crc32 (map (fromIntegral . ord) typ ++ payload))

-- | zlib stream with stored (uncompressed) deflate blocks.
zlibStored :: [Word8] -> [Word8]
zlibStored bytes = [0x78, 0x01] ++ blocks bytes ++ adlerBytes bytes
  where
    blocks [] = finalBlock []
    blocks bs =
      let (h, t) = splitAt 65535 bs
       in if null t then finalBlock h else nonFinalBlock h ++ blocks t
    finalBlock h = [0x01] ++ lenPair h ++ h
    nonFinalBlock h = [0x00] ++ lenPair h ++ h
    lenPair h =
      let n = length h
       in [ fromIntegral (n .&. 0xFF)
          , fromIntegral ((n `shiftR` 8) .&. 0xFF)
          , fromIntegral ((xor n 0xFFFF) .&. 0xFF)
          , fromIntegral (((xor n 0xFFFF) `shiftR` 8) .&. 0xFF)
          ]

adlerBytes :: [Word8] -> [Word8]
adlerBytes bs =
  let (a, b) = foldl step (1 :: Word32, 0 :: Word32) bs
      step (x, y) w =
        let x1 = (x + fromIntegral w) `mod` 65521
         in (x1, (y + x1) `mod` 65521)
      -- Adler-32 layout is (b .<<. 16) .|. a: the sums word rides high.
      s = b * 65536 + a
   in [ fromIntegral ((s `shiftR` 24) .&. 0xFF)
      , fromIntegral ((s `shiftR` 16) .&. 0xFF)
      , fromIntegral ((s `shiftR` 8) .&. 0xFF)
      , fromIntegral (s .&. 0xFF)
      ]

-- | CRC-32 (ISO 3309, reflected) for PNG chunk integrity.
crc32 :: [Word8] -> Word32
crc32 = xor 0xFFFFFFFF . foldl step 0xFFFFFFFF
  where
    step c w = foldl bit (c `xor` fromIntegral w) [1 .. (8 :: Int)]
    bit c _ =
      if c .&. 1 == 1
        then (c `shiftR` 1) `xor` 0xEDB88320
        else c `shiftR` 1
