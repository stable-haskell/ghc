-- SPDX-License-Identifier: Apache-2.0
-- | GOAL 0037 triad: versioned header magic, bounded table lengths,
-- INV-COMP-008 epoch hashing (PkgCasFormat/PkgCasHash/LegacyHiProjector).
--
-- Build: ghc-9.14 --make -O1 -Wall -Werror -Wcompat
--   -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
--   -Wredundant-constraints -Wmissing-export-lists -hide-all-packages
--   -package base -package bytestring -package containers -package directory
--   -package filepath -package unix -i native-hs/mstg
--   -main-is Main native-hs/mstg/PkgCasHeaderEpochCheck.hs
--   -outputdir /tmp/pkgcas-hdr-obj -o /tmp/pkgcas-hdr-check
module Main (main) where

import Control.Monad (when)
import Data.ByteString.Builder (byteString, toLazyByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (isInfixOf)
import Data.Word (Word16, Word32, Word64, Word8)
import qualified LegacyHiProjector as Hi
import PkgCasFormat
import PkgCasHash (casEpochHash, sameCasEpoch, sha256)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let goodHdr = mkHdr pkgCasMagic pkgCasVersion 0x0001 4 (4 * 64) (192 + 4 * 64)
  when (validatePkgCasHeader (192 + 4 * 64) goodHdr /= Right (1, 4, 256)) $ do
    putStrLn "FAIL plus-header"; exitFailure
  -- (+) valid boundaries: max v1 sections, table exactly filling total.
  when (validatePkgCasHeader (192 + 11 * 64) (mkHdr pkgCasMagic pkgCasVersion 0x7F 11 (11 * 64) (192 + 11 * 64)) /= Right (0x7F, 11, 704)) $ do
    putStrLn "FAIL plus-header-max"; exitFailure
  when (checkTableLength "t" 1024 64 16 /= Right 1024) $ do
    putStrLn "FAIL plus-table"; exitFailure
  -- (-) refusals: bad magic, version-digit skew, unknown flags, reserved
  -- byte, section counts, toc mismatch, claimed-total skew, short header.
  let badMagic = mkHdr (B.pack [0x47, 0x48, 0x43, 0x50, 0x4B, 0x47, 0x43, 0x32]) pkgCasVersion 1 4 256 448
      skewVer = mkHdr pkgCasMagic 2 1 4 256 448
      badFlags = mkHdr pkgCasMagic pkgCasVersion 0x8000 4 256 448
      fewSec = mkHdr pkgCasMagic pkgCasVersion 1 3 192 448
      manSec = mkHdr pkgCasMagic pkgCasVersion 1 12 768 448
      badToc = mkHdr pkgCasMagic pkgCasVersion 1 4 255 448
      badTot = mkHdr pkgCasMagic pkgCasVersion 1 4 256 999
      refusals =
        [ validatePkgCasHeader 448 badMagic
        , validatePkgCasHeader 448 skewVer
        , validatePkgCasHeader 448 badFlags
        , validatePkgCasHeader 448 fewSec
        , validatePkgCasHeader 448 manSec
        , validatePkgCasHeader 448 badToc
        , validatePkgCasHeader 448 badTot
        , validatePkgCasHeader 448 (B.take 64 goodHdr)
        , validatePkgCasHeader 448 (poke 111 9 goodHdr)
        ]
  when (not (all isLeft refusals)) $ do
    putStrLn ("FAIL minus-header " ++ show refusals); exitFailure
  when (not (all isLeft
        [ checkTableLength "t" 1024 65 16
        , checkTableLength "t" 1024 0 0
        , checkTableLength "t" 1024 maxBound 16
        , checkTableLength "t" 1024 (maxTableElems + 1) 16
        ])) $ do
    putStrLn "FAIL minus-table"; exitFailure
  -- (+) epoch: deterministic 32B, level- and component-sensitive.
  let comps = [B.replicate 32 0xAA, B.replicate 32 0xBB, B.replicate 32 0xCC]
      epoch = casEpochHash 2 comps
  when (epoch /= casEpochHash 2 comps || maybe False ((/= 32) . B.length) epoch) $ do
    putStrLn "FAIL plus-epoch"; exitFailure
  when (maybe True (sameCasEpoch (sha256 B.empty)) epoch) $ do
    putStrLn "FAIL minus-epoch-eq"; exitFailure
  -- (-) epoch: empty component/list refuse; any drift changes the key.
  when (casEpochHash 2 [] /= Nothing || casEpochHash 2 [B.empty] /= Nothing
        || casEpochHash 3 comps == epoch
        || casEpochHash 2 (comps ++ [B.singleton 1]) == epoch
        || casEpochHash 2 [B.replicate 32 0xAA] == epoch) $ do
    putStrLn "FAIL minus-epoch"; exitFailure
  -- (+) legacy round-trip; (-) bounded count diagnostic (regression:
  -- pre-fix this blob died as generic truncation inside takeRecord).
  let blob = Hi.projectLegacyHi []
  case Hi.decodeLegacyHi blob of
    Right b | Hi.blobRecords b == [] -> pure ()
    _ -> do putStrLn "FAIL plus-legacy"; exitFailure
  let skewed = pokeWord32 11 0xFFFFFFFF blob
  case Hi.decodeLegacyHi skewed of
    Left msg | "bounded" `isInfixOf` msg -> pure ()
    other -> do putStrLn ("FAIL regression-legacy-bound " ++ show (either id (const "accepted") other)); exitFailure
  case Hi.decodeLegacyHi (pokeN 0 0x58 blob) of
    Left _ -> pure ()
    Right _ -> do putStrLn "FAIL minus-legacy-magic"; exitFailure
  putStrLn "PkgCasHeaderEpochCheck: header=bound epoch-bound legacy=bounded PASS"

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

mkHdr :: B.ByteString -> Word16 -> Word16 -> Word32 -> Word32 -> Word64 -> B.ByteString
mkHdr magic ver flags sc tocLen tot =
  BL.toStrict (toLazyByteString
    (byteString magic <> putU16le ver <> putU16le flags
       <> byteString (B.replicate 96 0xAA)
       <> byteString (B.pack [1, 64, 0, 0])
       <> putU64le tot <> putU32le sc <> putU32le tocLen))

poke :: Int -> Word8 -> B.ByteString -> B.ByteString
poke i w bs = B.copy (B.take i bs <> B.singleton w <> B.drop (i + 1) bs)

pokeN :: Int -> Word8 -> B.ByteString -> B.ByteString
pokeN = poke

pokeWord32 :: Int -> Word32 -> B.ByteString -> B.ByteString
pokeWord32 i w bs =
  let enc = renderBuilder (putU32le w)
   in B.copy (B.take i bs <> enc <> B.drop (i + 4) bs)
