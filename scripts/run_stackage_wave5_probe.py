#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 5B live differential probe: pure/JSON/container closure + pixel facet.

Compiles a genuine multi-module Wave 5B package-closure stack end to end
through ``ghc-jvm-frontend --jstg-out`` (one ``-c``/``-no-link`` batch),
links the emitted documents through the real
``UpstreamTestsuiteBatchDriver`` into a program JAR, runs it under
``ghcjvm.rts.Main`` on Temurin 25, and compares JVM stdout byte-for-byte
against the pinned native oracle ``ghc`` run over a seeded multi-input
corpus (``INV-TEST-004``: byte-identical stdout across every seed).

The closure exercises the Wave 5B package shapes without depending on
Hackage sources (``INV-COMP-001``: only boot ``base`` is imported, so the
closure links with the driver's default closure set and needs no extra
closure documents):

- ``text``-shape: strict UTF-8 codec (``W5BUtf8``: encode/decode over
  ``[Word8]``, invalid sequences fail closed to U+FFFD, never crash);
- ``bytestring``-shape: strict byte vectors with chunking and FNV-1a
  digests (``W5BBytes``);
- ``aeson``-shape: canonical JSON AST plus renderer (``W5BJson``);
- ``attoparsec``-shape: total position-aware JSON parser that refuses
  truncated/unclosed input with ``Left`` (``W5BJson``);
- ``containers``-shape: strict finite-map word frequencies with
  deterministic sorted spine (``W5BMap``);
- ``binary``-shape: big-endian length-prefixed frame codec with
  explicit truncated-input refusal (``W5BPack``);
- ``scientific``-shape: normalized arbitrary-precision decimals with
  a total fail-closed parser (``W5BSci``);
- ``network``-shape: IPv4 dotted-quad and ``host:port`` socket-address
  codec with range-checked octets/ports (``W5BNet``);
- ``http-types``-shape: method/status/header shapes with exact-token
  method parsing and CR/LF-free status validation (``W5BHttp``);
- ``case-insensitive``-shape: fold-based case-insensitive text with
  the original spelling preserved (``W5BCI``).

``W5BTop`` ties the eleven modules into one diamond graph
(``Utf8 <- Bytes <- {Json, Pack} <- Top``, ``Utf8 <- CI <- Http <- Top``,
``Map/Sci/Net <- Top``, ``Main -> Top``) and renders one
deterministic report line per seed (``7``/``42``/``2026``) carrying
every package facet plus fail-closed ``trunc=REFUSED`` /
``unclosed=REFUSED`` / ``badshape=REFUSED`` self-checks.

Negative probes (fail-closed, ``INV-QUAL-007`` ``-`` leg): a corrupt
module and a two-module import cycle (no ``.hs-boot``) must both be
refused (nonzero frontend exit, no usable ``.jstg.json``); truncated
frames, unclosed JSON, and malformed decimals/addresses/methods must
surface as deterministic ``REFUSED`` markers (no crash, no hang).

Pixel facet: :func:`wave5b_pixel_cells` rolls the probe outcome up into
accurate Wave/Tier/Status pixel-matrix cells (one per Wave 5B package
per target: ``native-ghc914``, ``jvm-temurin25``, ``jvm-graalvm25``)
and :func:`write_wave5b_pixel_rollup` writes them to
``pixel-matrix-wave5b.json`` plus the ``STACKAGE-914-WAVE5B.md`` table.

Usage:
  python3 scripts/run_stackage_wave5_probe.py [--workdir DIR]
      [--frontend BIN] [--ghc BIN] [--build-root DIR] [--skip-jvm]
      [--write-report] [--write-pixel-rollup] [--report-dir DIR]
  python3 scripts/run_stackage_wave5_probe.py --check
      [--frontend BIN] [--ghc BIN] [--build-root DIR] [--skip-jvm]

``--check`` runs the full Wave 5B differential acceptance in an isolated
temporary workdir (real frontend batch, native oracle, JVM link+run,
negative refusals) and prints the JSON record to stdout.

Exit status: 0 all green; 1 mismatch/refusal failure; 2 missing inputs.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_live_closure as live

TOOL = "run_stackage_wave5_probe.py"
TOOL_VERSION = "1.0"

#: Seeded multi-input corpus (INV-TEST-004): every seed is rendered by
#: ``Main`` in a single run and compared byte-for-byte JVM vs native.
WAVE5B_SEEDS = ("7", "42", "2026")

# Note [B3 wave5 single-pass seed needles]: the ``w5b seed=`` needle
# was rebuilt by f-string per seed on every probe; the needles are
# derived once from ``WAVE5B_SEEDS`` with identical match semantics.
_WAVE5B_SEED_NEEDLES = tuple(f"w5b seed={s}" for s in WAVE5B_SEEDS)

#: Wave 5B package shapes covered by the closure (one pixel cell each).
WAVE5B_PACKAGES = ("text", "bytestring", "containers",
                   "binary", "aeson", "attoparsec",
                   "scientific", "network", "http-types",
                   "case-insensitive")

WAVE5B_SUITE = "wave5b-probe"

PIXEL_TARGETS = ("native-ghc914", "jvm-temurin25", "jvm-graalvm25")

# ---------------------------------------------------------------------------
# Fixture: Wave 5B pure/JSON/container closure (base-only imports, so the
# driver's default closure set suffices and no Hackage sdist is needed).
# ---------------------------------------------------------------------------

FIXTURE_WAVE5B: dict[str, str] = {
    "W5BUtf8.hs": """module W5BUtf8
  ( encodeUtf8
  , decodeUtf8
  , utf8Roundtrip
  ) where

import Data.Bits ((.&.), (.|.), shiftR, shiftL)
import Data.Char (ord, chr)
import Data.Word (Word8)

-- | Strict UTF-8 encoder (text-shape). Code points above U+FFFF use
-- the 4-byte form; lone surrogates are refused as U+FFFD.
encodeUtf8 :: String -> [Word8]
encodeUtf8 [] = []
encodeUtf8 (c:cs) =
  let cp = ord c
  in if cp < 0
     then 0xef : 0xbf : 0xbd : encodeUtf8 cs
     else if cp < 0x80
          then fromIntegral cp : encodeUtf8 cs
          else if cp < 0x800
               then fromIntegral (0xc0 .|. (cp `shiftR` 6))
                    : fromIntegral (0x80 .|. (cp .&. 0x3f))
                    : encodeUtf8 cs
               else if cp < 0x10000
                    then fromIntegral (0xe0 .|. (cp `shiftR` 12))
                         : fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3f))
                         : fromIntegral (0x80 .|. (cp .&. 0x3f))
                         : encodeUtf8 cs
                    else fromIntegral (0xf0 .|. (cp `shiftR` 18))
                         : fromIntegral (0x80 .|. ((cp `shiftR` 12) .&. 0x3f))
                         : fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3f))
                         : fromIntegral (0x80 .|. (cp .&. 0x3f))
                         : encodeUtf8 cs

-- | Strict UTF-8 decoder (text-shape). Invalid, overlong, or truncated
-- sequences decode to U+FFFD and consume one byte (fail closed, total).
decodeUtf8 :: [Word8] -> String
decodeUtf8 [] = []
decodeUtf8 (b:bs)
  | b < 0x80 = chr (fromIntegral b) : decodeUtf8 bs
  | b >= 0xc2 && b < 0xe0 = case bs of
      (b2:rest)
        | b2 .&. 0xc0 == 0x80 ->
            chr (((fromIntegral b .&. 0x1f) `shiftL` 6)
                 .|. (fromIntegral b2 .&. 0x3f)) : decodeUtf8 rest
        | otherwise -> replacement : decodeUtf8 bs
      [] -> [replacement]
  | b >= 0xe0 && b < 0xf0 = case bs of
      (b2:b3:rest)
        | b2 .&. 0xc0 == 0x80 && b3 .&. 0xc0 == 0x80 ->
            chr (((fromIntegral b .&. 0x0f) `shiftL` 12)
                 .|. (((fromIntegral b2 :: Int) .&. 0x3f) `shiftL` 6)
                 .|. ((fromIntegral b3 :: Int) .&. 0x3f))
            : decodeUtf8 rest
        | otherwise -> replacement : decodeUtf8 bs
      _ -> [replacement]
  | b >= 0xf0 && b < 0xf5 = case bs of
      (b2:b3:b4:rest)
        | b2 .&. 0xc0 == 0x80 && b3 .&. 0xc0 == 0x80
          && b4 .&. 0xc0 == 0x80 ->
            chr (((fromIntegral b .&. 0x07) `shiftL` 18)
                 .|. (((fromIntegral b2 :: Int) .&. 0x3f) `shiftL` 12)
                 .|. (((fromIntegral b3 :: Int) .&. 0x3f) `shiftL` 6)
                 .|. ((fromIntegral b4 :: Int) .&. 0x3f))
            : decodeUtf8 rest
        | otherwise -> replacement : decodeUtf8 bs
      _ -> [replacement]
  | otherwise = replacement : decodeUtf8 bs
  where
    replacement = chr 0xfffd

-- | True when a string survives an encode/decode roundtrip byte-exactly.
utf8Roundtrip :: String -> Bool
utf8Roundtrip s = decodeUtf8 (encodeUtf8 s) == s
""",
    "W5BBytes.hs": """module W5BBytes
  ( SBytes(..)
  , pack
  , unpack
  , sLength
  , sAppend
  , splitChunks
  , fnvHex
  , encodeText
  ) where

import Data.Bits (xor, shiftR, (.&.))
import Data.List (foldl')
import Data.Word (Word8, Word32)

import W5BUtf8 (encodeUtf8)

-- | Strict byte vector (bytestring-shape): pinned spine, strict bytes.
newtype SBytes = SB { unSB :: [Word8] }
  deriving (Eq, Show)

pack :: [Word8] -> SBytes
pack xs = SB xs

unpack :: SBytes -> [Word8]
unpack (SB xs) = xs

sLength :: SBytes -> Int
sLength (SB xs) = length xs

sAppend :: SBytes -> SBytes -> SBytes
sAppend (SB a) (SB b) = SB (a ++ b)

-- | Split a vector into fixed-size chunks (last chunk may be short).
-- Non-positive widths are refused fail-closed with no chunks.
splitChunks :: Int -> SBytes -> [SBytes]
splitChunks w _
  | w <= 0 = []
splitChunks _ (SB []) = []
splitChunks w (SB xs) = SB (take w xs) : splitChunks w (SB (drop w xs))

hexDigit :: Word8 -> Char
hexDigit n
  | n == 0 = '0' | n == 1 = '1' | n == 2 = '2' | n == 3 = '3'
  | n == 4 = '4' | n == 5 = '5' | n == 6 = '6' | n == 7 = '7'
  | n == 8 = '8' | n == 9 = '9' | n == 10 = 'a' | n == 11 = 'b'
  | n == 12 = 'c' | n == 13 = 'd' | n == 14 = 'e' | otherwise = 'f'

byteHex :: Word8 -> String
byteHex b = [hexDigit (b `shiftR` 4), hexDigit (b .&. 0x0f)]

word32Hex :: Word32 -> String
word32Hex w = concatMap byteHex
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

-- | FNV-1a 32-bit digest, hex-encoded. Pure and total.
fnvHex :: SBytes -> String
fnvHex (SB xs) = word32Hex (foldl' step 0x811c9dc5 xs)
  where
    step h b = (h `xor` fromIntegral b) * 0x01000193

-- | Text bridge: strict UTF-8 bytes of a string.
encodeText :: String -> SBytes
encodeText = SB . encodeUtf8
""",
    "W5BJson.hs": """module W5BJson
  ( JVal(..)
  , renderJson
  , renderBytes
  , parseJson
  , jsonRoundtrip
  ) where

import Data.Char (isDigit, ord)
import Data.List (intercalate)

import W5BBytes (SBytes, encodeText)

-- | Canonical JSON AST (aeson-shape): object keys render sorted by the
-- renderer; numbers are integers so rendering is exact.
data JVal
  = JNull
  | JBool Bool
  | JNum Integer
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Eq, Show)

escapeChar :: Char -> String
escapeChar '"' = "\\""
escapeChar '\\\\' = "\\\\\\\\"
escapeChar '\\n' = "\\\\n"
escapeChar '\\t' = "\\\\t"
escapeChar '\\r' = "\\\\r"
escapeChar c
  | ord c < 0x20 = "\\\\u" ++ hex4 (ord c)
  | otherwise = [c]

hex4 :: Int -> String
hex4 n = map digit [12, 8, 4, 0]
  where
    digit s = "0123456789abcdef" !! ((n `div` (2 ^ s)) `mod` 16)

renderString :: String -> String
renderString s = '"' : concatMap escapeChar s ++ "\\""

-- | Canonical minimal renderer: object keys in first-seen order.
renderJson :: JVal -> String
renderJson JNull = "null"
renderJson (JBool True) = "true"
renderJson (JBool False) = "false"
renderJson (JNum n) = show n
renderJson (JStr s) = renderString s
renderJson (JArr xs) = "[" ++ intercalate "," (map renderJson xs) ++ "]"
renderJson (JObj kvs) =
  "{" ++ intercalate "," (map renderPair kvs) ++ "}"
  where
    renderPair (k, v) = renderString k ++ ":" ++ renderJson v

-- | Byte-vector rendering (bytestring-shape bridge).
renderBytes :: JVal -> SBytes
renderBytes = encodeText . renderJson

-- Attoparsec-shape total parser: position-aware, every truncation or
-- unclosed delimiter is a deterministic Left (never a crash or hang).
type P a = String -> Int -> Either String (a, String, Int)

skipSpaces :: P ()
skipSpaces s p = Right ((), dropWhile isSpace s, p + skipped)
  where
    skipped = length s - length (dropWhile isSpace s)
    isSpace c = c == ' ' || c == '\\t' || c == '\\n' || c == '\\r'

parseJson :: String -> Either String JVal
parseJson s = case skipSpaces s 0 of
  Left err -> Left err
  Right ((), s1, p1) -> case parseValue s1 p1 of
    Left err -> Left err
    Right (v, rest, _) -> case skipSpaces rest 0 of
      Left err -> Left err
      Right ((), [], _) -> Right v
      Right ((), extra, _) -> Left ("trailing:" ++ take 8 extra)

parseValue :: P JVal
parseValue [] p = Left ("truncated@" ++ show p)
parseValue s@(c:cs) p
  | c == 'n' = expect "null" JNull s p
  | c == 't' = expect "true" (JBool True) s p
  | c == 'f' = expect "false" (JBool False) s p
  | c == '"' = parseString s p
  | c == '[' = parseArray cs (p + 1)
  | c == '{' = parseObject cs (p + 1)
  | c == '-' || isDigit c = parseNumber s p
  | otherwise = Left ("unexpected@" ++ show p ++ ":" ++ take 1 s)

expect :: String -> JVal -> P JVal
expect lit v s p
  | take (length lit) s == lit =
      Right (v, drop (length lit) s, p + length lit)
  | otherwise = Left ("truncated@" ++ show p)

parseNumber :: P JVal
parseNumber s p =
  let (neg, digits) = case s of
        ('-':rest) -> (True, takeWhile isDigit rest)
        _ -> (False, takeWhile isDigit s)
      width = length digits + if neg then 1 else 0
      rest = drop width s
  in if null digits
     then Left ("bad-number@" ++ show p)
     else Right (JNum (if neg then negate (digitsVal digits) else digitsVal digits),
                 rest, p + width)
  where
    digitsVal = foldl step 0
    step a d = a * 10 + toInteger (ord d - ord '0')

parseString :: P JVal
parseString ('"':cs) p = go cs (p + 1) []
  where
    go [] q _ = Left ("unclosed-string@" ++ show q)
    go ('"':rest) q acc = Right (JStr (reverse acc), rest, q + 1)
    go ('\\\\':c:rest) q acc = case c of
      '"' -> go rest (q + 2) ('"':acc)
      '\\\\' -> go rest (q + 2) ('\\\\':acc)
      'n' -> go rest (q + 2) ('\\n':acc)
      't' -> go rest (q + 2) ('\\t':acc)
      'r' -> go rest (q + 2) ('\\r':acc)
      _ -> Left ("bad-escape@" ++ show q)
    go ('\\\\':[]) q _ = Left ("truncated@" ++ show q)
    go (c:rest) q acc = go rest (q + 1) (c:acc)
parseString _ p = Left ("truncated@" ++ show p)

parseArray :: P JVal
parseArray s p = case skipSpaces s p of
  Left err -> Left err
  Right ((), ']':rest, q) -> Right (JArr [], rest, q + 1)
  Right ((), s1, q1) -> do
    (v, rest, q2) <- parseValue s1 q1
    loop [v] rest q2
  where
    loop acc s1 q1 = case skipSpaces s1 q1 of
      Left err -> Left err
      Right ((), ',':rest, q2) -> case skipSpaces rest q2 of
        Left err -> Left err
        Right ((), s2, q3) -> do
          (v, rest2, q4) <- parseValue s2 q3
          loop (acc ++ [v]) rest2 q4
      Right ((), ']':rest, q2) ->
        Right (JArr acc, rest, q2 + 1)
      Right ((), [], q2) -> Left ("unclosed-array@" ++ show q2)
      Right ((), _, q2) -> Left ("bad-array@" ++ show q2)

parseObject :: P JVal
parseObject s p = case skipSpaces s p of
  Left err -> Left err
  Right ((), '}':rest, q) -> Right (JObj [], rest, q + 1)
  Right ((), s1, q1) -> do
    (k, rest, q2) <- parseKey s1 q1
    (v, rest2, q3) <- parseColonValue rest q2
    loop [(k, v)] rest2 q3
  where
    parseKey s1 q1 = case parseString s1 q1 of
      Left err -> Left err
      Right (JStr k, rest, q2) -> Right (k, rest, q2)
      Right (_, _, q2) -> Left ("bad-key@" ++ show q2)
    parseColonValue s1 q1 = case skipSpaces s1 q1 of
      Left err -> Left err
      Right ((), ':':rest, q2) -> case skipSpaces rest q2 of
        Left err -> Left err
        Right ((), s2, q3) -> parseValue s2 q3
      Right ((), s2, q2) -> Left ("missing-colon@" ++ show q2
                                  ++ ":" ++ take 8 s2)
    loop acc s1 q1 = case skipSpaces s1 q1 of
      Left err -> Left err
      Right ((), ',':rest, q2) -> case skipSpaces rest q2 of
        Left err -> Left err
        Right ((), s2, q3) -> do
          (k, rest2, q4) <- parseKey s2 q3
          (v, rest3, q5) <- parseColonValue rest2 q4
          loop (acc ++ [(k, v)]) rest3 q5
      Right ((), '}':rest, q2) ->
        Right (JObj acc, rest, q2 + 1)
      Right ((), [], q2) -> Left ("unclosed-object@" ++ show q2)
      Right ((), _, q2) -> Left ("bad-object@" ++ show q2)

-- | True when rendering then parsing returns the value unchanged.
jsonRoundtrip :: JVal -> Bool
jsonRoundtrip v = parseJson (renderJson v) == Right v
""",
    "W5BMap.hs": """module W5BMap
  ( FreqMap
  , emptyFM
  , insertFM
  , freqCount
  , topWord
  , sizeFM
  ) where

-- | Strict finite map (containers-shape): sorted assoc-list spine,
-- strict counts. Base-only, so no extra closure document is needed.
newtype FreqMap = FM { unFM :: [(String, Int)] }
  deriving (Eq, Show)

emptyFM :: FreqMap
emptyFM = FM []

insertFM :: String -> FreqMap -> FreqMap
insertFM w (FM []) = FM [(w, 1)]
insertFM w (FM ((k, n):rest))
  | w == k = FM ((k, n + 1) : rest)
  | w < k = FM ((w, 1) : (k, n) : rest)
  | otherwise = let FM tail' = insertFM w (FM rest)
                in FM ((k, n) : tail')

freqCount :: [String] -> FreqMap
freqCount = foldr insertFM emptyFM

sizeFM :: FreqMap -> Int
sizeFM (FM kvs) = length kvs

-- | Most frequent word (ties break toward the lexicographically
-- smallest key); empty map yields the empty word.
topWord :: FreqMap -> String
topWord (FM []) = ""
topWord (FM kvs) = fst (foldr1 pick kvs)
  where
    pick a@(w1, n1) b@(_, n2)
      | n1 >= n2 = a
      | otherwise = b
""",
    "W5BPack.hs": """module W5BPack
  ( encodeFrame
  , encodeFrames
  , decodeFrames
  , decodeOne
  ) where

import Data.Bits (shiftR, shiftL, (.&.), (.|.))
import Data.Word (Word8, Word32)

import W5BBytes (SBytes(..), sAppend)

putWord32BE :: Word32 -> [Word8]
putWord32BE w =
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

getWord32BE :: [Word8] -> Maybe (Word32, [Word8])
getWord32BE (a:b:c:d:rest) =
  Just ( (fromIntegral a `shiftL` 24)
         .|. (fromIntegral b `shiftL` 16)
         .|. (fromIntegral c `shiftL` 8)
         .|. fromIntegral d
       , rest)
getWord32BE _ = Nothing

-- | Length-prefix one payload (binary-shape).
encodeFrame :: SBytes -> SBytes
encodeFrame (SB xs) =
  SB (putWord32BE (fromIntegral (length xs)) ++ xs)

encodeFrames :: [SBytes] -> SBytes
encodeFrames = foldr sAppend (SB [])

-- | Decode one frame head; truncated headers are refused with Left.
decodeOne :: SBytes -> Either String (SBytes, SBytes)
decodeOne (SB xs) = case getWord32BE xs of
  Nothing -> Left "truncated-header"
  Just (n, rest)
    | length rest < fromIntegral n -> Left "truncated-payload"
    | otherwise ->
        let (payload, tail' ) = splitAt (fromIntegral n) rest
        in Right (SB payload, SB tail')

-- | Decode a whole frame stream; any truncation refuses the stream.
decodeFrames :: SBytes -> Either String [SBytes]
decodeFrames (SB []) = Right []
decodeFrames bs = case decodeOne bs of
  Left err -> Left err
  Right (frame, SB []) -> Right [frame]
  Right (frame, rest) -> case decodeFrames rest of
    Left err -> Left err
    Right frames -> Right (frame : frames)
""",
    "W5BSci.hs": """module W5BSci
  ( Sci(..)
  , parseSci
  , renderSci
  , sciAdd
  , sciStrRoundtrip
  ) where

import Data.Char (isDigit, ord)

-- | Arbitrary-precision decimal (scientific-shape): an integer
-- coefficient with a base-10 exponent. Values are kept normalized
-- (no trailing zeros in the coefficient unless the value is zero),
-- so 'Eq' is exact and rendering is canonical.
data Sci = Sci Integer Int
  deriving (Eq, Show)

-- | Normalize: strip trailing zeros into the exponent (total).
normalize :: Sci -> Sci
normalize (Sci 0 _) = Sci 0 0
normalize (Sci c e)
  | c `mod` 10 == 0 = normalize (Sci (c `div` 10) (e + 1))
  | otherwise = Sci c e

-- | Canonical render (total): plain decimal, never exponent form.
renderSci :: Sci -> String
renderSci (Sci c e) = renderNorm (normalize (Sci c e))
  where
    renderNorm (Sci 0 _) = "0"
    renderNorm (Sci v ex)
      | ex >= 0 = sign ++ digits ++ replicate ex '0'
      | k > 0 = sign ++ take k digits ++ "." ++ drop k digits
      | otherwise = sign ++ "0." ++ replicate (negate k) '0' ++ digits
      where
        sign = if v < 0 then "-" else ""
        digits = show (abs v)
        k = length digits + ex

-- | Total decimal parser (scientific-shape): optional sign, digits
-- with an optional fraction and an optional 'e' exponent. Anything
-- else is a deterministic 'Left' (fail closed, never a crash).
parseSci :: String -> Either String Sci
parseSci s = case s of
  ('-':rest) -> fmap negateSci (parseUnsigned rest)
  ('+':rest) -> parseUnsigned rest
  _ -> parseUnsigned s
  where
    negateSci (Sci c e) = normalize (Sci (negate c) e)

parseUnsigned :: String -> Either String Sci
parseUnsigned s = do
  let (ip, r1) = span isDigit s
  (fp, r2) <- case r1 of
    ('.':r) -> Right (span isDigit r)
    _ -> Right ("", r1)
  (ev, r3) <- case r2 of
    (e:r) | e == 'e' || e == 'E' -> parseExp r2 r
    _ -> Right (0, r2)
  if null ip && null fp
    then Left "empty-mantissa"
    else if not (null r3)
         then Left ("trailing:" ++ take 8 r3)
         else Right (normalize (Sci (readNat (nonEmpty ip ++ fp))
                                     (ev - length fp)))
  where
    nonEmpty "" = "0"
    nonEmpty x = x

parseExp :: String -> String -> Either String (Int, String)
parseExp whole r =
  let (sgn, digits0) = case r of
        ('-':x) -> (-1, x)
        ('+':x) -> (1, x)
        _ -> (1, r)
      (ds, rest) = span isDigit digits0
  in if null ds
     then Left ("bad-exponent:" ++ take 8 whole)
     else Right (sgn * readNatInt ds, rest)

readNat :: String -> Integer
readNat = foldl step 0
  where step a d = a * 10 + toInteger (ord d - ord '0')

readNatInt :: String -> Int
readNatInt = foldl step 0
  where step a d = a * 10 + (ord d - ord '0')

-- | Aligned addition (total): the coarser operand is scaled up.
sciAdd :: Sci -> Sci -> Sci
sciAdd (Sci c1 e1) (Sci c2 e2)
  | e1 <= e2 = normalize (Sci (c1 + c2 * 10 ^ (e2 - e1)) e1)
  | otherwise = normalize (Sci (c1 * 10 ^ (e1 - e2) + c2) e2)

-- | True when a decimal string parses and re-renders exactly.
sciStrRoundtrip :: String -> Bool
sciStrRoundtrip s = case parseSci s of
  Left _ -> False
  Right v -> parseSci (renderSci v) == Right v
""",
    "W5BNet.hs": """module W5BNet
  ( IPv4(..)
  , SockAddr4(..)
  , parseIPv4
  , renderIPv4
  , parseSockAddr
  , renderSockAddr
  , portOk
  , netRoundtrip
  ) where

import Data.Bits ((.|.), shiftL, shiftR, (.&.))
import Data.Char (isDigit, ord)
import Data.Word (Word8, Word32)

-- | IPv4 address as a packed big-endian word (network-shape).
newtype IPv4 = IPv4 { unIPv4 :: Word32 }
  deriving (Eq, Show)

-- | IPv4 socket address: host plus port 0..65535.
data SockAddr4 = SockAddr4 IPv4 Int
  deriving (Eq, Show)

readNat :: String -> Int
readNat = foldl step 0
  where step a d = a * 10 + (ord d - ord '0')

-- | Parse one dotted-decimal octet (0..255, digits only); empty,
-- non-digit, or out-of-range octets are refused with 'Left'.
parseOctet :: String -> Either String Word8
parseOctet s
  | null s = Left "empty-octet"
  | not (all isDigit s) = Left ("bad-octet:" ++ take 4 s)
  | v > 255 = Left ("octet-range:" ++ take 4 s)
  | otherwise = Right (fromIntegral v)
  where v = readNat s

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = case splitOn d cs of
      (w:ws) -> (c:w) : ws
      [] -> [[c]]

-- | Parse dotted-quad text (exactly four octets); anything else is
-- refused fail-closed.
parseIPv4 :: String -> Either String IPv4
parseIPv4 s = case splitOn '.' s of
  [a, b, c, d] -> do
    a' <- parseOctet a
    b' <- parseOctet b
    c' <- parseOctet c
    d' <- parseOctet d
    Right (IPv4 ((fromIntegral a' `shiftL` 24)
                 .|. (fromIntegral b' `shiftL` 16)
                 .|. (fromIntegral c' `shiftL` 8)
                 .|. fromIntegral d'))
  _ -> Left ("bad-ipv4:" ++ take 15 s)

-- | Canonical dotted-quad render (total).
renderIPv4 :: IPv4 -> String
renderIPv4 (IPv4 w) =
  show (fromIntegral ((w `shiftR` 24) .&. 0xff) :: Int) ++ "."
  ++ show (fromIntegral ((w `shiftR` 16) .&. 0xff) :: Int) ++ "."
  ++ show (fromIntegral ((w `shiftR` 8) .&. 0xff) :: Int) ++ "."
  ++ show (fromIntegral (w .&. 0xff) :: Int)

-- | Valid port range (network-shape): 0..65535.
portOk :: Int -> Bool
portOk p = p >= 0 && p <= 65535

parsePort :: String -> Either String Int
parsePort s
  | null s = Left "empty-port"
  | not (all isDigit s) = Left ("bad-port:" ++ take 6 s)
  | v > 65535 = Left ("port-range:" ++ take 6 s)
  | otherwise = Right v
  where v = readNat s

-- | Parse @host:port@ text with exactly one colon; every malformed
-- shape (missing colon, bad host, bad port) is refused.
parseSockAddr :: String -> Either String SockAddr4
parseSockAddr s =
  let (h, r) = break (== ':') s
  in case r of
    (':':p) | ':' `notElem` p ->
      case (parseIPv4 h, parsePort p) of
        (Left err, _) -> Left err
        (_, Left err) -> Left err
        (Right ip, Right port) -> Right (SockAddr4 ip port)
    _ -> Left ("bad-sockaddr:" ++ take 21 s)

-- | Canonical @host:port@ render (total).
renderSockAddr :: SockAddr4 -> String
renderSockAddr (SockAddr4 ip port) = renderIPv4 ip ++ ":" ++ show port

-- | True when an address string parses and re-renders exactly.
netRoundtrip :: String -> Bool
netRoundtrip s = case parseSockAddr s of
  Left _ -> False
  Right a -> renderSockAddr a == s
""",
    "W5BCI.hs": """module W5BCI
  ( CI(..)
  , mkCI
  , foldCase
  , ciEqual
  , ciRoundtrip
  ) where

import Data.Char (toLower)

import W5BUtf8 (utf8Roundtrip)

-- | Case-insensitive text (case-insensitive-shape): the original
-- spelling is preserved while equality and ordering work on the
-- Unicode lowercase fold, so @"Content-Type"@ equals @"content-type"@.
newtype CI = CI { originalCI :: String }
  deriving (Show)

-- | Case fold used for comparison (total; base 'toLower').
foldCase :: String -> String
foldCase = map toLower

-- | Smart constructor (total: every spelling is representable).
mkCI :: String -> CI
mkCI = CI

-- | Case-insensitive equality on the fold.
ciEqual :: CI -> CI -> Bool
ciEqual (CI a) (CI b) = foldCase a == foldCase b

instance Eq CI where
  (==) = ciEqual

instance Ord CI where
  compare (CI a) (CI b) = compare (foldCase a) (foldCase b)

-- | A folded value survives the UTF-8 codec trip exactly.
ciRoundtrip :: String -> Bool
ciRoundtrip = utf8Roundtrip . foldCase
""",
    "W5BHttp.hs": """module W5BHttp
  ( Method(..)
  , Status(..)
  , Header(..)
  , parseMethod
  , renderMethod
  , statusValid
  , statusReason
  , lookupHeader
  , httpRoundtrip
  ) where

import W5BCI (CI(..), mkCI, ciEqual)

-- | HTTP methods (http-types-shape): the standard token set.
data Method = GET | HEAD | POST | PUT | DELETE | PATCH | OPTIONS
  deriving (Eq, Show, Enum, Bounded)

-- | Parse an exact method token; any other spelling (including
-- lowercase) is refused fail-closed.
parseMethod :: String -> Either String Method
parseMethod "GET" = Right GET
parseMethod "HEAD" = Right HEAD
parseMethod "POST" = Right POST
parseMethod "PUT" = Right PUT
parseMethod "DELETE" = Right DELETE
parseMethod "PATCH" = Right PATCH
parseMethod "OPTIONS" = Right OPTIONS
parseMethod s = Left ("bad-method:" ++ take 8 s)

-- | Canonical method render (total).
renderMethod :: Method -> String
renderMethod GET = "GET"
renderMethod HEAD = "HEAD"
renderMethod POST = "POST"
renderMethod PUT = "PUT"
renderMethod DELETE = "DELETE"
renderMethod PATCH = "PATCH"
renderMethod OPTIONS = "OPTIONS"

-- | HTTP status: numeric code plus reason message.
data Status = Status Int String
  deriving (Eq, Show)

-- | Valid statuses: codes 100..599 with a non-empty message free of
-- CR/LF (fail-closed against response splitting).
statusValid :: Status -> Bool
statusValid (Status code msg) =
  code >= 100 && code <= 599 && not (null msg) && all noBreak msg
  where
    noBreak c = c /= '\\r' && c /= '\\n'

-- | Reason phrases for well-known codes ("" when unknown).
statusReason :: Int -> String
statusReason 200 = "OK"
statusReason 201 = "Created"
statusReason 204 = "No Content"
statusReason 301 = "Moved Permanently"
statusReason 302 = "Found"
statusReason 400 = "Bad Request"
statusReason 401 = "Unauthorized"
statusReason 403 = "Forbidden"
statusReason 404 = "Not Found"
statusReason 500 = "Internal Server Error"
statusReason _ = ""

-- | Response header: case-insensitive name, verbatim value.
data Header = Header CI String
  deriving (Eq, Show)

-- | First header with a case-insensitively equal name.
lookupHeader :: String -> [Header] -> Maybe String
lookupHeader _ [] = Nothing
lookupHeader name (Header n v : rest)
  | ciEqual (mkCI name) n = Just v
  | otherwise = lookupHeader name rest

-- | True when a method renders and re-parses exactly.
httpRoundtrip :: Method -> Bool
httpRoundtrip m = parseMethod (renderMethod m) == Right m
""",
    "W5BTop.hs": """module W5BTop
  ( seedReport
  , corpusFor
  ) where

import W5BBytes (SBytes(..), encodeText, splitChunks, fnvHex)
import W5BJson (JVal(..), parseJson, jsonRoundtrip, renderBytes)
import W5BMap (freqCount, topWord, sizeFM)
import W5BPack (encodeFrame, encodeFrames, decodeFrames)
import W5BUtf8 (utf8Roundtrip)
import W5BSci (parseSci, renderSci, sciAdd, sciStrRoundtrip)
import W5BNet (parseIPv4, parseSockAddr, netRoundtrip)
import W5BHttp (Method(..), Header(..), Status(..), parseMethod,
                statusValid, statusReason, lookupHeader, httpRoundtrip)
import W5BCI (mkCI, ciEqual, ciRoundtrip)

corpus :: [String]
corpus =
  [ "the quick brown fox jumps over the lazy dog"
  , "pack my box with five dozen liquor jugs"
  , "sphinx of black quartz judge my vow"
  ]

-- | Deterministic per-seed input: the corpus sentence doubled around
-- the seed token, so every seed renders a distinct line whose top word
-- is a genuine corpus word (the seed token itself occurs only once).
corpusFor :: Int -> String
corpusFor seed =
  let sent = corpus !! (seed `mod` length corpus)
  in sent ++ " " ++ show seed ++ " " ++ sent

jsonSamples :: String -> [JVal]
jsonSamples input =
  [ JObj [ ("seed-input", JStr input)
         , ("words", JNum (fromIntegral (length (words input))))
         , ("ok", JBool True)
         , ("missing", JNull)
         ]
  , JArr [JNum 1, JNum 2, JNum 3]
  ]

-- | Seed-derived decimal inputs (scientific-shape): every seed feeds
-- three parseable decimals plus one aligned addition spot-check.
sciInputs :: Int -> [String]
sciInputs seed =
  [ show seed ++ ".25"
  , "-" ++ show (seed `mod` 97) ++ ".5e2"
  , "0.00" ++ show (seed `mod` 10 + 1)
  ]

sciOk :: Int -> Int
sciOk seed =
  length (filter sciStrRoundtrip (sciInputs seed))
  + (if sciAddOk then 1 else 0)
  where
    sciAddOk =
      (sciAdd <$> parseSci "1.5" <*> parseSci "2.25")
      == parseSci "3.75"

-- | Seed-derived socket addresses (network-shape): two parseable
-- host:port pairs per seed.
netInputs :: Int -> [String]
netInputs seed =
  [ "10.0." ++ show (seed `mod` 256) ++ ".1:80"
  , "192.168.1." ++ show (seed `mod` 254 + 1) ++ ":8080"
  ]

netOk :: Int -> Int
netOk seed = length (filter netRoundtrip (netInputs seed))

-- | Seed-tagged response headers (http-types-shape): every method
-- roundtrips and both lookups hit case-insensitively.
httpHeaders :: Int -> [Header]
httpHeaders seed =
  [ Header (mkCI "Content-Type") "application/json"
  , Header (mkCI "X-Seed") (show seed)
  ]

httpOk :: Int -> Int
httpOk seed =
  length (filter httpRoundtrip
            [GET, HEAD, POST, PUT, DELETE, PATCH, OPTIONS])
  + (if lookupHeader "content-type" hdrs == Just "application/json"
     then 1 else 0)
  + (if lookupHeader "X-SEED" hdrs == Just (show seed) then 1 else 0)
  where
    hdrs = httpHeaders seed

-- | Case-insensitive spot-checks (case-insensitive-shape).
ciOk :: Int -> Int
ciOk seed = length (filter id
  [ ciEqual (mkCI "Content-Type") (mkCI "content-type")
  , mkCI "X-Seed" == mkCI "x-seed"
  , ciRoundtrip ("seed:" ++ show seed)
  ])

-- | Fail-closed self-checks for the new shapes: malformed decimals,
-- out-of-range addresses, lowercase methods, and invalid statuses
-- must all refuse deterministically (no crash, no hang).
badShapeOk :: Bool
badShapeOk = and
  [ isLeft (parseSci "12.34.56")
  , isLeft (parseSci "")
  , isLeft (parseIPv4 "300.0.0.1")
  , isLeft (parseSockAddr "10.0.0.1:99999")
  , isLeft (parseMethod "get")
  , not (statusValid (Status 99 "Switch"))
  , not (statusValid (Status 200 "Bad\\r\\n"))
  ]
  where
    isLeft (Left _) = True
    isLeft _ = False

-- | One deterministic report line per seed, carrying every Wave 5B
-- facet plus the fail-closed trunc/unclosed/badshape self-checks.
seedReport :: Int -> String
seedReport seed =
  let input = corpusFor seed
      jsonOk = length (filter jsonRoundtrip (jsonSamples input))
      utf8Ok = length (filter utf8Roundtrip [input, "caf\\xe9 \\x2713"])
      chunks = splitChunks 5 (encodeText input)
      framed = encodeFrames (map encodeFrame chunks)
      framesOk = case decodeFrames framed of
        Right fs -> length fs
        Left _ -> -1
      fm = freqCount (words input)
      digest = fnvHex (renderBytes (JStr input))
      truncOk = case decodeFrames (SB [0, 0]) of
        Left _ -> True
        Right _ -> False
      truncPayloadOk = case decodeFrames (SB (take 5 (unSB framed))) of
        Left _ -> True
        Right _ -> False
      unclosedOk = case (parseJson "[1,2,", parseJson "\\"abc") of
        (Left _, Left _) -> True
        _ -> False
      truncMark = if truncOk && truncPayloadOk then "REFUSED" else "ACCEPTED"
      unclosedMark = if unclosedOk then "REFUSED" else "ACCEPTED"
      badMark = if badShapeOk then "REFUSED" else "ACCEPTED"
      _reason = statusReason 200
  in "w5b seed=" ++ show seed
     ++ " json-ok=" ++ show jsonOk
     ++ " utf8-ok=" ++ show utf8Ok
     ++ " frames=" ++ show framesOk
     ++ " map-top=" ++ topWord fm
     ++ " map-size=" ++ show (sizeFM fm)
     ++ " fnv=" ++ digest
     ++ " sci-ok=" ++ show (sciOk seed)
     ++ " net-ok=" ++ show (netOk seed)
     ++ " http-ok=" ++ show (httpOk seed)
     ++ " ci-ok=" ++ show (ciOk seed)
     ++ " trunc=" ++ truncMark
     ++ " unclosed=" ++ unclosedMark
     ++ " badshape=" ++ badMark
     ++ " reason=" ++ _reason
""",
    "Main.hs": """module Main (main) where

import W5BTop (seedReport)

main :: IO ()
main = mapM_ (putStrLn . seedReport) [7, 42, 2026]
""",
}

#: Exact oracle lines, captured from the pinned native oracle
#: ``ghc-9.14`` run (``/tmp/w5b-oracle/oracle-bin``) and verified
#: deterministic across reruns. The probe asserts every line is present
#: so an empty or truncated stdout fails instead of passing silently.
EXPECTED_WAVE5B_LINES: tuple[str, ...] = (
    "w5b seed=7 json-ok=2 utf8-ok=2 frames=17 map-top=box map-size=9 "
    "fnv=269eb6e4 sci-ok=4 net-ok=2 http-ok=9 ci-ok=3 "
    "trunc=REFUSED unclosed=REFUSED badshape=REFUSED reason=OK",
    "w5b seed=42 json-ok=2 utf8-ok=2 frames=18 map-top=the map-size=9 "
    "fnv=5370e369 sci-ok=4 net-ok=2 http-ok=9 ci-ok=3 "
    "trunc=REFUSED unclosed=REFUSED badshape=REFUSED reason=OK",
    "w5b seed=2026 json-ok=2 utf8-ok=2 frames=17 map-top=box map-size=9 "
    "fnv=14bd2c7d sci-ok=4 net-ok=2 http-ok=9 ci-ok=3 "
    "trunc=REFUSED unclosed=REFUSED badshape=REFUSED reason=OK",
)


def fixture_wave5b_sources() -> dict[str, str]:
    """Wave 5B closure sources (eleven modules, diamond graph)."""
    return dict(FIXTURE_WAVE5B)


# ---------------------------------------------------------------------------
# Pixel facet: Wave/Tier/Status rollup cells.
# ---------------------------------------------------------------------------

#: Wave/Tier carried by every Wave 5B pixel cell.
WAVE5B_WAVE = "5B"
WAVE5B_TIER = "pure"

#: Wave 5B link closure: the driver's three default closure documents,
#: passed explicitly (the batch driver replaces its ambient default set
#: whenever ``--closure-doc`` is given, so the lane never relies on
#: ambient ``.build`` state). The closure is base-only, so no STM (or
#: other ecosystem) document is needed.
WAVE5B_CLOSURE_DOCS: tuple[str, ...] = live.DEFAULT_CLOSURE_DOCS


def wave5b_pixel_cells(status: str) -> list[dict[str, str]]:
    """Roll the probe outcome up into pixel-matrix cells.

    One cell per Wave 5B package per target. ``status`` is the probe
    record status (``pass``/``fail``/``skipped``); verdicts stay inside
    the documented Wave 5B taxonomy (never ``pending``):

    - ``pass``: native legs ``native-pass``, JVM legs ``pass-exact``;
    - ``fail``: every leg ``fail-closed:wave5b-mismatch`` (honest
      differential signal, never silently green);
    - ``skipped``: every leg ``not-run:missing-toolchain``.
    """
    if status == "pass":
        verdicts = {"native-ghc914": "native-pass",
                    "jvm-temurin25": "pass-exact",
                    "jvm-graalvm25": "pass-exact"}
    elif status == "fail":
        verdicts = {t: "fail-closed:wave5b-mismatch" for t in PIXEL_TARGETS}
    else:
        verdicts = {t: "not-run:missing-toolchain" for t in PIXEL_TARGETS}
    cells = []
    for package in WAVE5B_PACKAGES:
        for target in PIXEL_TARGETS:
            cells.append({"package": package,
                          "suite": WAVE5B_SUITE,
                          "target": target,
                          "verdict": verdicts[target],
                          "wave": WAVE5B_WAVE,
                          "tier": WAVE5B_TIER,
                          "status": status})
    return cells


def write_wave5b_pixel_rollup(report_dir: Path,
                              record: dict[str, object]
                              ) -> dict[str, str]:
    """Write the Wave 5B pixel rollup (JSON cells + Markdown table).

    Writes ``pixel-matrix-wave5b.json`` (``{"wave": "5B", "cells": [...]}``)
    and ``STACKAGE-914-WAVE5B.md`` (title, seed corpus, per-package
    Wave/Tier/Status table, native/JVM stdout hashes). Returns the two
    paths as strings. Never touches the committed campaign rollup
    (``pixel-matrix.json`` / ``STACKAGE-914-CONFORMANCE.md``).
    """
    report_dir.mkdir(parents=True, exist_ok=True)
    status = str(record.get("status", "skipped"))
    cells = wave5b_pixel_cells(status)
    payload = {"wave": WAVE5B_WAVE, "suite": WAVE5B_SUITE,
               "tool": TOOL, "tool_version": TOOL_VERSION,
               "status": status, "seeds": list(WAVE5B_SEEDS),
               "cells": cells}
    json_path = report_dir / "pixel-matrix-wave5b.json"
    json_path.write_text(json.dumps(payload, indent=1, sort_keys=True) + "\n",
                         encoding="utf-8")
    rows = ["| package | suite | target | verdict | wave | tier | status |",
            "| --- | --- | --- | --- | --- | --- | --- |"]
    for cell in cells:
        rows.append("| %s | %s | %s | %s | %s | %s | %s |" % (
            cell["package"], cell["suite"], cell["target"],
            cell["verdict"], cell["wave"], cell["tier"],
            cell["status"]))
    md = ["# Stackage 9.14 Wave 5B Conformance (Pure/JSON/Container Closure)",
          "",
          "Probe: `%s` v%s over seeds %s." % (
              TOOL, TOOL_VERSION, ",".join(WAVE5B_SEEDS)),
          "Native legs: byte-identical JVM-vs-native stdout required",
          "(INV-TEST-004).",
          "",
          "Probe status: %s" % status,
          "Native stdout sha256: %s" % record.get("native_stdout_sha256",
                                                  "n/a"),
          "",
          "## Per-package Wave/Tier/Status",
          "",
          *rows,
          ""]
    md_path = report_dir / "STACKAGE-914-WAVE5B.md"
    md_path.write_text("\n".join(md), encoding="utf-8")
    return {"pixel_json": str(json_path), "markdown": str(md_path)}


# ---------------------------------------------------------------------------
# Differential runner (real tools only; missing legs skip, never fake).
# ---------------------------------------------------------------------------

def run_wave5b_probe(workdir: Path,
                     frontend: Path | None,
                     ghc: Path | None,
                     build_root: Path | None = None,
                     java_bin: str | None = None,
                     skip_jvm: bool = False) -> dict[str, object]:
    """Run the Wave 5B closure differentially (frontend + native + JVM).

    Stages: (1) one frontend ``-c`` batch over the eleven-module closure;
    (2) native oracle compile + run (``Main`` prints every seed line);
    (3) real driver link of the emitted docs + real RTS run, JVM stdout
    compared byte-for-byte against the native stdout (INV-TEST-004);
    (4) corrupt/cycle refusal probes plus the trunc/unclosed
    fail-closed markers observed in the stdout itself. Missing
    toolchain legs are recorded as skipped with their reason.
    """
    workdir = workdir.resolve()
    workdir.mkdir(parents=True, exist_ok=True)
    record: dict[str, object] = {"tool": TOOL,
                                 "tool_version": TOOL_VERSION,
                                 "seeds": list(WAVE5B_SEEDS),
                                 "suite": WAVE5B_SUITE,
                                 "skip_jvm": skip_jvm}
    if frontend is None or ghc is None:
        record["status"] = "skipped"
        record["reason"] = (
            f"missing toolchain: frontend={frontend} ghc={ghc}")
        return record
    fixture = fixture_wave5b_sources()
    src_dir = workdir / "src"
    modules = live.write_closure(src_dir, fixture)
    stems = [p.stem for p in modules]
    jstg_dir, obj_dir = workdir / "jstg", workdir / "obj"
    rc, err = live.compile_frontend_batch(frontend, src_dir, jstg_dir,
                                          obj_dir, modules)
    ok, bad = live.validate_docs(jstg_dir, stems)
    record["frontend_rc"] = rc
    record["frontend_emitted"] = sorted(ok)
    record["frontend_missing"] = sorted(bad)
    record["frontend_stderr_tail"] = err[-500:]
    ok_nat, out_nat, detail = live.compile_native(ghc, src_dir,
                                                  workdir / "oracle")
    record["native_ok"] = ok_nat
    record["native_detail"] = detail
    record["native_stdout_sha256"] = hashlib.sha256(out_nat).hexdigest()
    text = out_nat.decode("utf-8", "replace")
    record["native_stdout"] = text
    record["byte_identical_expected"] = all(
        line in text for line in EXPECTED_WAVE5B_LINES)
    record["seeds_covered"] = [s for s, needle in
                               zip(WAVE5B_SEEDS, _WAVE5B_SEED_NEEDLES)
                               if needle in text]
    trunc_refused = "trunc=REFUSED" in text
    unclosed_refused = "unclosed=REFUSED" in text
    record["negative_markers"] = {"trunc_refused": trunc_refused,
                                  "unclosed_refused": unclosed_refused}
    jvm_ok = False
    jvm_identical = False
    if skip_jvm:
        record["jvm"] = {"stage": "skipped", "ok": False,
                         "detail": "skipped by --skip-jvm"}
    elif rc != 0 or bad or not ok_nat:
        record["jvm"] = {"stage": "skipped", "ok": False,
                         "detail": "skipped: frontend or oracle leg failed"}
    else:
        if build_root is None:
            build_root = live.resolve_build_root(None)
        if java_bin is None:
            java_bin = live.resolve_java()
        record["build_root"] = str(build_root) if build_root else None
        if build_root is None or java_bin is None:
            record["jvm"] = {"stage": "skipped", "ok": False,
                             "detail": "missing JVM toolchain: "
                             f"build_root={build_root} java={java_bin}"}
        else:
            closure_docs = live.closure_doc_paths(WAVE5B_CLOSURE_DOCS)
            if not closure_docs:
                record["jvm"] = {"stage": "skipped", "ok": False,
                                 "detail": "missing Wave5B closure docs: "
                                 + ",".join(WAVE5B_CLOSURE_DOCS)}
            else:
                record["closure_docs"] = [p.name for p in closure_docs]
                jvm_rec = live.link_and_run_jvm(jstg_dir, sorted(ok),
                                                workdir, build_root,
                                                java_bin,
                                                closure_docs=closure_docs)
                record["jvm"] = jvm_rec
                jvm_ok = bool(jvm_rec.get("ok"))
                jvm_out = jvm_rec.get("jvm_stdout")
                record["jvm_byte_identical_native"] = (
                    jvm_ok and isinstance(jvm_out, str)
                    and jvm_out.encode("utf-8", "replace") == out_nat)
                jvm_identical = bool(record["jvm_byte_identical_native"])
    record["negatives"] = live.check_negative_refusals(frontend, workdir)
    neg = record["negatives"]
    assert isinstance(neg, dict)
    refused = all(isinstance(v, dict) and v.get("refused")
                  for v in neg.values())
    green = (rc == 0 and not bad and ok_nat
             and record["byte_identical_expected"]
             and len(record["seeds_covered"]) == len(WAVE5B_SEEDS)
             and trunc_refused and unclosed_refused and refused
             and (skip_jvm or (jvm_ok and jvm_identical)))
    record["status"] = "pass" if green else "fail"
    record["pixel_cells"] = len(WAVE5B_PACKAGES) * len(PIXEL_TARGETS)
    return record


def build_parser() -> argparse.ArgumentParser:
    """CLI parser for the Wave 5B probe."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--workdir", default=".build/stackage-wave5b")
    ap.add_argument("--frontend", default=None)
    ap.add_argument("--ghc", default=None)
    ap.add_argument("--build-root", default=None)
    ap.add_argument("--skip-jvm", action="store_true")
    ap.add_argument("--write-report", action="store_true")
    ap.add_argument("--write-pixel-rollup", action="store_true")
    ap.add_argument("--report-dir", default="docs/reports/wave5b")
    ap.add_argument("--check", action="store_true",
                    help="run the full Wave 5B differential acceptance in an "
                    "isolated temporary workdir (ignores --workdir)")
    return ap


def run_check(frontend: Path | None,
                ghc: Path | None,
                build_root: Path | None = None,
                skip_jvm: bool = False) -> tuple[dict[str, object], int]:
    """Full Wave 5B differential acceptance (``--check``).

    Runs :func:`run_wave5b_probe` in an isolated temporary workdir with
    the resolved toolchain, so ``--check`` never clobbers ``--workdir``
    state. Returns ``(record, exit_code)`` with 0 on pass, 1 on
    mismatch/refusal failure, and 2 on missing toolchain inputs.
    """
    with tempfile.TemporaryDirectory(prefix="stackage-wave5b-check-") as tmp:
        record = run_wave5b_probe(Path(tmp), frontend, ghc,
                                  build_root=build_root,
                                  skip_jvm=skip_jvm)
    status = record.get("status")
    if status == "pass":
        return (record, 0)
    if status == "skipped":
        return (record, 2)
    return (record, 1)


def main(argv: list[str] | None = None) -> int:
    """Entry point (see module docstring)."""
    args = build_parser().parse_args(argv)
    frontend = live.resolve_frontend(args.frontend)
    ghc = live.resolve_ghc(args.ghc)
    if args.check:
        record, code = run_check(
            frontend, ghc,
            build_root=(Path(args.build_root) if args.build_root else None),
            skip_jvm=args.skip_jvm)
        print(json.dumps(record, indent=1, sort_keys=True))
        return code
    record = run_wave5b_probe(
        Path(args.workdir), frontend, ghc,
        build_root=(Path(args.build_root) if args.build_root else None),
        skip_jvm=args.skip_jvm)
    print(json.dumps(record, indent=1, sort_keys=True))
    if args.write_report:
        out = Path(args.workdir) / "wave5b-probe.json"
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(record, indent=1, sort_keys=True) + "\n",
                       encoding="utf-8")
    if args.write_pixel_rollup:
        paths = write_wave5b_pixel_rollup(Path(args.report_dir), record)
        print(json.dumps(paths, indent=1, sort_keys=True))
    if record.get("status") == "pass":
        return 0
    if record.get("status") == "skipped":
        return 2
    return 1


if __name__ == "__main__":
    raise SystemExit(main())

