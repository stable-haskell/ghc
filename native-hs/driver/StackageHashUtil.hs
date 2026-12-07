-- SPDX-License-Identifier: Apache-2.0
-- | Integrity encoding helpers: nix base32 and SRI base64 decoding plus
-- standard base64 encoding. These are data encodings, not cryptography;
-- all SHA-256 digesting goes through 'MstgCasHasher' (OS crypto).
--
-- Note [B3 Stackage Driver Perf]
--   Per-character alphabet scans were linear ('elemIdx' walked up to
--   64 entries per input character, O(64N)); both alphabets are now
--   strict 'Map' probes (O(log N) per character). Bit accumulation
--   via '(^)' is replaced by 'shiftL'/'shiftR' masking, and hex/base64
--   rendering uses difference-list ('ShowS') builders instead of
--   left-nested '(++)'. Decoded bytes and rendered strings are
--   byte-identical. Zero new flags.
module StackageHashUtil
  ( nixBase32Decode
  , base64Decode
  , base64Encode
  , hexBytes
  , bytesToHex
  , bytesToHexShowS
  , toSri
  , nix32ToSri
  , expectedHex
  , fileShaHex
  , nixAlphabetVal
  , b64AlphabetVal
  , nubOrd
  , hexDigit
  , b64Char
  ) where

import Data.Char (isDigit)
import Data.List (isPrefixOf, stripPrefix)
import Data.Bits ((.&.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgCasHasher (hashRaw, hashToHex)
import StackageSnapshotModel (HashKind (..), PackageEntry (..))

nixAlphabet :: String
nixAlphabet = "0123456789abcdfghijklmnpqrsvwxyz"

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Strict alphabet probes (see Note [B3 Stackage Driver Perf]).
nixAlphabetMap :: Map.Map Char Int
nixAlphabetMap = Map.fromList (zip nixAlphabet [0 ..])

b64Alphabet :: String
b64Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

b64AlphabetMap :: Map.Map Char Int
b64AlphabetMap = Map.fromList (zip b64Alphabet [0 ..])

-- | Nix base32 alphabet value, 'Nothing' for out-of-alphabet input.
nixAlphabetVal :: Char -> Maybe Int
nixAlphabetVal c = Map.lookup c nixAlphabetMap

-- | Standard base64 alphabet value, 'Nothing' for out-of-alphabet input.
b64AlphabetVal :: Char -> Maybe Int
b64AlphabetVal c = Map.lookup c b64AlphabetMap

-- | Decode nix base32 to bytes.
nixBase32Decode :: String -> Maybe [Int]
nixBase32Decode s = do
  vals <- mapM nixAlphabetVal s
  return (collect 0 0 vals)
  where
    collect :: Int -> Int -> [Int] -> [Int]
    collect _ _ [] = []
    collect acc bits (v : vs) =
      let acc1 = (acc `shiftL` 5) + v
          bits1 = bits + 5
       in if bits1 >= 8
            then
              let out = acc1 `shiftR` (bits1 - 8)
                  rest = acc1 .&. ((1 `shiftL` (bits1 - 8)) - 1)
               in out : collect rest (bits1 - 8) vs
            else collect acc1 bits1 vs

-- | Decode standard base64 (SRI @sha256-...@ payloads) to bytes.
base64Decode :: String -> Maybe [Int]
base64Decode s = do
  let noPad = filter (/= '=') s
  vals <- mapM b64AlphabetVal noPad
  return (collect6 0 0 vals)
  where
    collect6 :: Int -> Int -> [Int] -> [Int]
    collect6 _ _ [] = []
    collect6 acc bits (v : vs) =
      let acc1 = (acc `shiftL` 6) + v
          bits1 = bits + 6
       in if bits1 >= 8
            then
              let out = acc1 `shiftR` (bits1 - 8)
                  rest = acc1 .&. ((1 `shiftL` (bits1 - 8)) - 1)
               in out : collect6 rest (bits1 - 8) vs
            else collect6 acc1 bits1 vs

-- | Hex string to raw bytes.
hexBytes :: String -> [Int]
hexBytes [] = []
hexBytes (a : b : rest) = (hexVal a * 16 + hexVal b) : hexBytes rest
hexBytes [_] = []

hexVal :: Char -> Int
hexVal c
  | isDigit c = fromEnum c - fromEnum '0'
  | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
  | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
  | otherwise = 0

hexChars :: String
hexChars = "0123456789abcdef"

-- | Total hex-alphabet indexing via 'drop' plus a single 'uncons' step
-- (INV-QUAL-004): the @(i `mod` 16)@ residue is always a valid position
-- in the 16-character alphabet, so the @[]@ fallback (fail-closed
-- @'0'@) is unreachable; output is byte-identical.
hexDigit :: Int -> Char
hexDigit i = case drop (i `mod` 16) hexChars of
  (c : _) -> c
  [] -> '0'

-- | Hex rendering as a difference list (see Note [B3 Stackage Driver
-- Perf]): O(1) append per byte, byte-identical output.
bytesToHexShowS :: [Int] -> ShowS
bytesToHexShowS = foldr (.) id . map byteShowS
  where
    byteShowS b = let x = b .&. 0xFF in (hexDigit (x `div` 16) :) . (hexDigit (x `mod` 16) :)

bytesToHex :: [Int] -> String
bytesToHex bs = bytesToHexShowS bs ""

-- | Total base64-alphabet indexing via 'drop' plus a single 'uncons'
-- step (INV-QUAL-004): the @(i `mod` 64)@ residue is always a valid
-- position in the 64-character alphabet, so the @[]@ fallback
-- (fail-closed @'A'@) is unreachable; output is byte-identical.
b64Char :: Int -> Char
b64Char i = case drop (i `mod` 64) b64Alphabet of
  (c : _) -> c
  [] -> 'A'

-- | Standard base64 encoding (3 bytes -> 4 chars). Every table index
-- goes through 'b64Char', so the function is total over all 'Int'
-- inputs: byte-range inputs (the only ones the 'hexBytes' and
-- 'nixBase32Decode' producers emit) take an identical code path to
-- before, since every in-contract index is already below 64.
-- Single-pass 'ShowS' fold (see Note [B3 Stackage Driver Perf]);
-- output is byte-identical.
base64Encode :: [Int] -> String
base64Encode bs = build bs ""
  where
    build [] = id
    build [b1] =
      (b64Char ((b1 `div` 4) `mod` 64) :)
        . (b64Char (((b1 `mod` 4) * 16) `mod` 64) :)
        . ("==" ++)
    build [b1, b2] =
      (b64Char ((b1 `div` 4) `mod` 64) :)
        . (b64Char (((b1 `mod` 4) * 16 + b2 `div` 16) `mod` 64) :)
        . (b64Char (((b2 `mod` 16) * 4) `mod` 64) :)
        . ("=" ++)
    build (b1 : b2 : b3 : rest) =
      (b64Char ((b1 `div` 4) `mod` 64) :)
        . (b64Char (((b1 `mod` 4) * 16 + b2 `div` 16) `mod` 64) :)
        . (b64Char (((b2 `mod` 16) * 4 + b3 `div` 64) `mod` 64) :)
        . (b64Char ((b3 `mod` 64) `mod` 64) :)
        . build rest

-- | Hex digest to SRI.
toSri :: String -> String
toSri h
  | "sha256-" `isPrefixOf` h = h
  | otherwise = "sha256-" ++ base64Encode (hexBytes h)

-- | Nix base32 digest to SRI.
nix32ToSri :: String -> String
nix32ToSri h = case nixBase32Decode h of
  Just bytes -> "sha256-" ++ base64Encode bytes
  Nothing -> h

-- | Expected content hex for an entry's recorded hash (either SRI or nix
-- base32 kind; pantry-tree hashes are not sdist hashes and yield Nothing).
expectedHex :: PackageEntry -> Maybe String
expectedHex e = case peHashKind e of
  HashPantryTree -> Nothing
  HashNone -> Nothing
  HashSdistSri -> case stripPrefix "sha256-" (peHash e) of
    Just b64 -> fmap bytesToHex (base64Decode b64)
    Nothing -> Nothing
  HashNixBase32 -> fmap bytesToHex (nixBase32Decode (peHash e))

-- | SHA-256 hex of a file via the shared CAS hasher.
fileShaHex :: FilePath -> IO String
fileShaHex p = do
  bs <- B.readFile p
  return (hashToHex (hashRaw bs))
