-- SPDX-License-Identifier: Apache-2.0
-- | Integrity encoding helpers: nix base32 and SRI base64 decoding plus
-- standard base64 encoding. These are data encodings, not cryptography;
-- all SHA-256 digesting goes through 'MstgCasHasher' (OS crypto).
module StackageHashUtil
  ( nixBase32Decode
  , base64Decode
  , base64Encode
  , hexBytes
  , bytesToHex
  , toSri
  , nix32ToSri
  , expectedHex
  , fileShaHex
  ) where

import Data.Char (isDigit)
import Data.List (isPrefixOf, stripPrefix)
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import MstgCasHasher (hashRaw, hashToHex)
import StackageSnapshotModel (HashKind (..), PackageEntry (..))

nixAlphabet :: String
nixAlphabet = "0123456789abcdfghijklmnpqrsvwxyz"

-- | Decode nix base32 to bytes.
nixBase32Decode :: String -> Maybe [Int]
nixBase32Decode s = do
  vals <- mapM (`elemIdx` nixAlphabet) s
  return (collect 0 0 vals)
  where
    elemIdx :: Char -> String -> Maybe Int
    elemIdx c alpha = go 0 alpha
      where
        go :: Int -> String -> Maybe Int
        go _ [] = Nothing
        go i (x:xs)
          | x == c = Just i
          | otherwise = go (i + 1) xs
    collect :: Int -> Int -> [Int] -> [Int]
    collect _ _ [] = []
    collect acc bits (v:vs) =
      let acc1 = acc * 32 + v
          bits1 = bits + 5
       in if bits1 >= 8
            then
              let out = acc1 `div` (2 ^ (bits1 - 8))
                  rest = acc1 `mod` (2 ^ (bits1 - 8))
               in out : collect rest (bits1 - 8) vs
            else collect acc1 bits1 vs

b64Alphabet :: String
b64Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

-- | Decode standard base64 (SRI @sha256-...@ payloads) to bytes.
base64Decode :: String -> Maybe [Int]
base64Decode s = do
  let noPad = filter (/= '=') s
  vals <- mapM (`elemIdx` b64Alphabet) noPad
  return (collect6 0 0 vals)
  where
    elemIdx :: Char -> String -> Maybe Int
    elemIdx c alpha = go 0 alpha
      where
        go :: Int -> String -> Maybe Int
        go _ [] = Nothing
        go i (x:xs)
          | x == c = Just i
          | otherwise = go (i + 1) xs
    collect6 :: Int -> Int -> [Int] -> [Int]
    collect6 _ _ [] = []
    collect6 acc bits (v:vs) =
      let acc1 = acc * 64 + v
          bits1 = bits + 6
       in if bits1 >= 8
            then
              let out = acc1 `div` (2 ^ (bits1 - 8))
                  rest = acc1 `mod` (2 ^ (bits1 - 8))
               in out : collect6 rest (bits1 - 8) vs
            else collect6 acc1 bits1 vs

-- | Hex string to raw bytes.
hexBytes :: String -> [Int]
hexBytes [] = []
hexBytes (a:b:rest) = (hexVal a * 16 + hexVal b) : hexBytes rest
hexBytes [_] = []

hexVal :: Char -> Int
hexVal c
  | isDigit c = fromEnum c - fromEnum '0'
  | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
  | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
  | otherwise = 0

bytesToHex :: [Int] -> String
bytesToHex = concatMap h
  where
    h b =
      let x = b .&. 0xFF
       in [hex !! (x `div` 16), hex !! (x `mod` 16)]
    hex = "0123456789abcdef" :: String

-- | Standard base64 encoding (3 bytes -\> 4 chars). Every table index
-- is reduced modulo the 64-character alphabet, so the function is
-- total over all 'Int' inputs: byte-range inputs (the only ones the
-- 'hexBytes' and 'nixBase32Decode' producers emit) take an identical
-- code path to before, since every in-contract index is already
-- below 64.
base64Encode :: [Int] -> String
base64Encode [] = ""
base64Encode [b1] =
  [b64Alphabet !! ((b1 `div` 4) `mod` 64), b64Alphabet !! (((b1 `mod` 4) * 16) `mod` 64)] ++ "=="
base64Encode [b1, b2] =
  [ b64Alphabet !! ((b1 `div` 4) `mod` 64)
  , b64Alphabet !! (((b1 `mod` 4) * 16 + b2 `div` 16) `mod` 64)
  , b64Alphabet !! (((b2 `mod` 16) * 4) `mod` 64)
  ]
    ++ "="
base64Encode (b1:b2:b3:rest) =
  [ b64Alphabet !! ((b1 `div` 4) `mod` 64)
  , b64Alphabet !! (((b1 `mod` 4) * 16 + b2 `div` 16) `mod` 64)
  , b64Alphabet !! (((b2 `mod` 16) * 4 + b3 `div` 64) `mod` 64)
  , b64Alphabet !! ((b3 `mod` 64) `mod` 64)
  ]
    ++ base64Encode rest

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
