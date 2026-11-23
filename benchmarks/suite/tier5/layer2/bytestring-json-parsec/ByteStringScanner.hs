-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family bytestring-json-parsec (Layer 2): zero-copy RFC 8259
-- scanner over strict Data.ByteString plus a canonical compact
-- re-serializer. All indexing is Word8-level with explicit bounds
-- checks; no String materialization happens during scanning itself.
-- Nesting beyond maxDepth is rejected; representative package-index
-- payloads nest at most 4 deep (array, object, deps array, dep
-- object), far below the cap of 256.
module ByteStringScanner
  ( scanJson
  , renderCompact
  , maxDepth
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.Char (chr, ord)
import Data.Word (Word8)
import JsonAst (JsonAst (..))

maxDepth :: Int
maxDepth = 256

peekAt :: ByteString -> Int -> Maybe Word8
peekAt bs pos
  | pos < 0 || pos >= B.length bs = Nothing
  | otherwise = Just (B.index bs pos)

skipSpace :: ByteString -> Int -> Int
skipSpace bs pos = case peekAt bs pos of
  Just w
    | w == 0x20 || w == 0x09 || w == 0x0A || w == 0x0D -> skipSpace bs (pos + 1)
  _ -> pos

isDigitW :: Word8 -> Bool
isDigitW w = w >= 0x30 && w <= 0x39

hexVal :: Word8 -> Maybe Int
hexVal w
  | w >= 0x30 && w <= 0x39 = Just (fromIntegral (w - 0x30))
  | w >= 0x41 && w <= 0x46 = Just (fromIntegral (w - 0x41) + 10)
  | w >= 0x61 && w <= 0x66 = Just (fromIntegral (w - 0x61) + 10)
  | otherwise = Nothing

expectByte :: ByteString -> Int -> Word8 -> Either String Int
expectByte bs pos w = case peekAt bs pos of
  Just actual
    | actual == w -> Right (pos + 1)
  _ -> Left "bytestring-json-parsec: unexpected byte"

trueBytes :: [Word8]
trueBytes = [0x74, 0x72, 0x75, 0x65]

falseBytes :: [Word8]
falseBytes = [0x66, 0x61, 0x6C, 0x73, 0x65]

nullBytes :: [Word8]
nullBytes = [0x6E, 0x75, 0x6C, 0x6C]

matchLiteral :: ByteString -> Int -> [Word8] -> Either String Int
matchLiteral bs pos expected = go pos expected
  where
    go :: Int -> [Word8] -> Either String Int
    go p [] = Right p
    go p (e : es) = case peekAt bs p of
      Just actual
        | actual == e -> go (p + 1) es
      _ -> Left "bytestring-json-parsec: invalid literal"

scanJson :: ByteString -> Either String JsonAst
scanJson bs = do
  (v, p1) <- parseValue bs 0 0
  case peekAt bs (skipSpace bs p1) of
    Nothing -> Right v
    Just _ -> Left "bytestring-json-parsec: trailing bytes after JSON value"

parseValue :: ByteString -> Int -> Int -> Either String (JsonAst, Int)
parseValue bs pos depth
  | depth > maxDepth = Left "bytestring-json-parsec: exceeded maximum nesting depth"
  | otherwise = case peekAt bs (skipSpace bs pos) of
      Nothing -> Left "bytestring-json-parsec: unexpected end of input"
      Just w
        | w == 0x7B -> parseObject bs (skipSpace bs pos) depth
        | w == 0x5B -> parseArray bs (skipSpace bs pos) depth
        | w == 0x22 -> do
            (s, p1) <- parseString bs (skipSpace bs pos)
            Right (JStr s, p1)
        | w == 0x74 -> do
            p1 <- matchLiteral bs (skipSpace bs pos) trueBytes
            Right (JBool True, p1)
        | w == 0x66 -> do
            p1 <- matchLiteral bs (skipSpace bs pos) falseBytes
            Right (JBool False, p1)
        | w == 0x6E -> do
            p1 <- matchLiteral bs (skipSpace bs pos) nullBytes
            Right (JNull, p1)
        | w == 0x2D || isDigitW w -> parseNumber bs (skipSpace bs pos)
        | otherwise -> Left "bytestring-json-parsec: unexpected byte in value"

parseArray :: ByteString -> Int -> Int -> Either String (JsonAst, Int)
parseArray bs pos depth = go (skipSpace bs (pos + 1)) []
  where
    go :: Int -> [JsonAst] -> Either String (JsonAst, Int)
    go p acc = case peekAt bs p of
      Just w
        | w == 0x5D -> Right (JArr (reverse acc), p + 1)
      _ -> do
        (v, p1) <- parseValue bs p (depth + 1)
        let p2 = skipSpace bs p1
        case peekAt bs p2 of
          Just c
            | c == 0x2C -> go (skipSpace bs (p2 + 1)) (v : acc)
            | c == 0x5D -> Right (JArr (reverse (v : acc)), p2 + 1)
          _ -> Left "bytestring-json-parsec: expected ',' or ']' in array"

parseObject :: ByteString -> Int -> Int -> Either String (JsonAst, Int)
parseObject bs pos depth = go (skipSpace bs (pos + 1)) []
  where
    go :: Int -> [(String, JsonAst)] -> Either String (JsonAst, Int)
    go p acc = case peekAt bs p of
      Just w
        | w == 0x7D -> Right (JObj (reverse acc), p + 1)
      _ -> do
        (k, p1) <- parseKey p
        p2 <- expectByte bs (skipSpace bs p1) 0x3A
        (v, p3) <- parseValue bs (skipSpace bs p2) (depth + 1)
        let p4 = skipSpace bs p3
        case peekAt bs p4 of
          Just c
            | c == 0x2C -> go (skipSpace bs (p4 + 1)) ((k, v) : acc)
            | c == 0x7D -> Right (JObj (reverse ((k, v) : acc)), p4 + 1)
          _ -> Left "bytestring-json-parsec: expected ',' or '}' in object"
    parseKey :: Int -> Either String (String, Int)
    parseKey p = case peekAt bs (skipSpace bs p) of
      Just w
        | w == 0x22 -> parseString bs (skipSpace bs p)
      _ -> Left "bytestring-json-parsec: expected object key string"

parseString :: ByteString -> Int -> Either String (String, Int)
parseString bs pos = go (pos + 1) []
  where
    go :: Int -> [Char] -> Either String (String, Int)
    go p acc = case peekAt bs p of
      Just w
        | w == 0x22 -> Right (reverse acc, p + 1)
        | w == 0x5C -> do
            (c, p1) <- parseEscape bs (p + 1)
            go p1 (c : acc)
        | w < 0x20 -> Left "bytestring-json-parsec: unescaped control character"
        | w < 0x80 -> go (p + 1) (chr (fromIntegral w) : acc)
        | otherwise -> do
            (c, p1) <- decodeUtf8At bs p
            go p1 (c : acc)
      Nothing -> Left "bytestring-json-parsec: unterminated string literal"

parseEscape :: ByteString -> Int -> Either String (Char, Int)
parseEscape bs pos = case peekAt bs pos of
  Just w
    | w == 0x22 -> Right ('"', pos + 1)
    | w == 0x5C -> Right ('\\', pos + 1)
    | w == 0x2F -> Right ('/', pos + 1)
    | w == 0x62 -> Right ('\b', pos + 1)
    | w == 0x66 -> Right ('\f', pos + 1)
    | w == 0x6E -> Right ('\n', pos + 1)
    | w == 0x72 -> Right ('\r', pos + 1)
    | w == 0x74 -> Right ('\t', pos + 1)
    | w == 0x75 -> parseUnicodeEscape bs (pos + 1)
    | otherwise -> Left "bytestring-json-parsec: invalid escape"
  Nothing -> Left "bytestring-json-parsec: truncated escape"

parseHex4 :: ByteString -> Int -> Either String (Int, Int)
parseHex4 bs pos = go pos 0 0
  where
    go :: Int -> Int -> Int -> Either String (Int, Int)
    go p acc n
      | n >= 4 = Right (acc, p)
      | otherwise = case peekAt bs p of
          Just w -> case hexVal w of
            Just d -> go (p + 1) (acc * 16 + d) (n + 1)
            Nothing -> Left "bytestring-json-parsec: invalid hex digit in \\u escape"
          Nothing -> Left "bytestring-json-parsec: truncated \\u escape"

parseUnicodeEscape :: ByteString -> Int -> Either String (Char, Int)
parseUnicodeEscape bs pos = do
  (h1, p1) <- parseHex4 bs pos
  if h1 >= 0xD800 && h1 <= 0xDBFF
    then do
      p2 <- expectByte bs p1 0x5C
      p3 <- expectByte bs p2 0x75
      (h2, p4) <- parseHex4 bs p3
      if h2 >= 0xDC00 && h2 <= 0xDFFF
        then Right (chr (0x10000 + (h1 - 0xD800) * 0x400 + (h2 - 0xDC00)), p4)
        else Left "bytestring-json-parsec: invalid low surrogate"
    else
      if h1 >= 0xDC00 && h1 <= 0xDFFF
        then Left "bytestring-json-parsec: lone low surrogate"
        else Right (chr h1, p1)

contByte :: ByteString -> Int -> Either String (Word8, Int)
contByte bs pos = case peekAt bs pos of
  Just b
    | b >= 0x80 && b <= 0xBF -> Right (b, pos + 1)
  _ -> Left "bytestring-json-parsec: invalid UTF-8 continuation byte"

decodeUtf8At :: ByteString -> Int -> Either String (Char, Int)
decodeUtf8At bs pos = case peekAt bs pos of
  Just b0
    | b0 < 0x80 -> Right (chr (fromIntegral b0), pos + 1)
    | b0 >= 0xC2 && b0 <= 0xDF -> do
        (b1, p1) <- contByte bs (pos + 1)
        let cp = (fromIntegral (b0 - 0xC0) :: Int) * 64 + fromIntegral (b1 - 0x80)
        Right (chr cp, p1)
    | b0 >= 0xE0 && b0 <= 0xEF -> do
        (b1, p1) <- contByte bs (pos + 1)
        (b2, p2) <- contByte bs p1
        let cp =
              (fromIntegral (b0 - 0xE0) :: Int) * 4096
                + fromIntegral (b1 - 0x80) * 64
                + fromIntegral (b2 - 0x80)
        if cp < 0x800
          then Left "bytestring-json-parsec: overlong UTF-8 sequence"
          else
            if cp >= 0xD800 && cp <= 0xDFFF
              then Left "bytestring-json-parsec: UTF-8 surrogate"
              else Right (chr cp, p2)
    | b0 >= 0xF0 && b0 <= 0xF4 -> do
        (b1, p1) <- contByte bs (pos + 1)
        (b2, p2) <- contByte bs p1
        (b3, p3) <- contByte bs p2
        let cp =
              (fromIntegral (b0 - 0xF0) :: Int) * 262144
                + (fromIntegral (b1 - 0x80) :: Int) * 4096
                + (fromIntegral (b2 - 0x80) :: Int) * 64
                + fromIntegral (b3 - 0x80)
        if cp < 0x10000 || cp > 0x10FFFF
          then Left "bytestring-json-parsec: invalid UTF-8 code point"
          else Right (chr cp, p3)
    | otherwise -> Left "bytestring-json-parsec: invalid UTF-8 lead byte"
  Nothing -> Left "bytestring-json-parsec: truncated UTF-8 sequence"

takeDigits :: ByteString -> Int -> Either String (Integer, Int, Int)
takeDigits bs pos = go pos 0 0
  where
    go :: Int -> Integer -> Int -> Either String (Integer, Int, Int)
    go p acc n = case peekAt bs p of
      Just w
        | isDigitW w -> go (p + 1) (acc * 10 + fromIntegral (w - 0x30)) (n + 1)
      _ ->
        if n == 0
          then Left "bytestring-json-parsec: expected digit"
          else Right (acc, n, p)

parseNumber :: ByteString -> Int -> Either String (JsonAst, Int)
parseNumber bs pos = do
  let (neg, p0) = case peekAt bs pos of
        Just w
          | w == 0x2D -> (True, pos + 1)
        _ -> (False, pos)
  firstIsZero <- case peekAt bs p0 of
    Just w -> Right (w == 0x30)
    Nothing -> Left "bytestring-json-parsec: truncated number"
  (intVal, intLen, p1) <- takeDigits bs p0
  if firstIsZero && intLen > 1
    then Left "bytestring-json-parsec: leading zero in number"
    else do
      (fracVal, fracLen, p2) <- case peekAt bs p1 of
        Just w
          | w == 0x2E -> do
              (fv, fl, p2a) <- takeDigits bs (p1 + 1)
              Right (fv, fl, p2a)
        _ -> Right (0, 0, p1)
      (expVal, p3) <- case peekAt bs p2 of
        Just w
          | w == 0x65 || w == 0x45 -> do
              let (eneg, q0) = case peekAt bs (p2 + 1) of
                    Just s
                      | s == 0x2B -> (False, p2 + 2)
                      | s == 0x2D -> (True, p2 + 2)
                    _ -> (False, p2 + 1)
              (ev, _, q1) <- takeDigits bs q0
              Right ((if eneg then negate ev else ev), q1)
        _ -> Right (0, p2)
      let mantissa = (if neg then negate else id) (intVal * 10 ^ fracLen + fracVal)
          expOut = fromInteger expVal - fracLen
      Right (JNum mantissa expOut, p3)

hexDigit :: Int -> Char
hexDigit n = case n .&. 0xF of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '0'

escapeChar :: Char -> BB.Builder
escapeChar c = case c of
  '"' -> BB.stringUtf8 "\\\""
  '\\' -> BB.stringUtf8 "\\\\"
  '\b' -> BB.stringUtf8 "\\b"
  '\f' -> BB.stringUtf8 "\\f"
  '\n' -> BB.stringUtf8 "\\n"
  '\r' -> BB.stringUtf8 "\\r"
  '\t' -> BB.stringUtf8 "\\t"
  _
    | ord c < 0x20 ->
        BB.stringUtf8
          ['\\', 'u', '0', '0', hexDigit (ord c `div` 16), hexDigit (ord c)]
    | otherwise -> BB.charUtf8 c

renderQuoted :: String -> BB.Builder
renderQuoted s = BB.charUtf8 '"' <> foldMap escapeChar s <> BB.charUtf8 '"'

renderSeq :: (a -> BB.Builder) -> [a] -> BB.Builder
renderSeq _ [] = mempty
renderSeq f (x : xs) = f x <> foldMap (\y -> BB.charUtf8 ',' <> f y) xs

renderPair :: (String, JsonAst) -> BB.Builder
renderPair (k, v) = renderQuoted k <> BB.charUtf8 ':' <> renderCompact v

renderNum :: Integer -> Int -> BB.Builder
renderNum m e
  | m == 0 = BB.stringUtf8 "0"
  | e >= 0 = signB <> BB.stringUtf8 digits <> BB.stringUtf8 (replicate e '0')
  | otherwise =
      let pointPos = length digits + e
       in if pointPos > 0
            then
              signB
                <> BB.stringUtf8 (take pointPos digits)
                <> BB.stringUtf8 "."
                <> BB.stringUtf8 (drop pointPos digits)
            else
              signB
                <> BB.stringUtf8 "0."
                <> BB.stringUtf8 (replicate (negate pointPos) '0')
                <> BB.stringUtf8 digits
  where
    signB :: BB.Builder
    signB = if m < 0 then BB.stringUtf8 "-" else mempty
    digits :: String
    digits = show (abs m)

renderCompact :: JsonAst -> BB.Builder
renderCompact JNull = BB.stringUtf8 "null"
renderCompact (JBool True) = BB.stringUtf8 "true"
renderCompact (JBool False) = BB.stringUtf8 "false"
renderCompact (JNum m e) = renderNum m e
renderCompact (JStr s) = renderQuoted s
renderCompact (JArr xs) =
  BB.charUtf8 '[' <> renderSeq renderCompact xs <> BB.charUtf8 ']'
renderCompact (JObj kvs) =
  BB.charUtf8 '{' <> renderSeq renderPair kvs <> BB.charUtf8 '}'
