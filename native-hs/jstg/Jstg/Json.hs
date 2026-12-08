-- SPDX-License-Identifier: Apache-2.0
-- | Minimal JSON parser using only @base@.
--
-- Supports the JSON subset emitted for JSTG v2 documents: objects,
-- arrays, strings (with escapes), numbers (kept as raw text),
-- booleans and null. Object key order and duplicates are preserved
-- as parsed; callers decide what to enforce.
--
-- Note [W179 JSON decoder bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Audit (observed): the decoder accepted (a) arbitrarily deep nesting,
-- so a short @[[[[...@ input (64 MiB of @[@ passes BoundedInput) grew
-- the Haskell stack without limit, (b) @--5@ as a number because the
-- integer part recursed on every @-@, (c) arbitrarily long digit runs,
-- (d) lone or reversed UTF-16 surrogate @\\u@ escapes, which yield
-- 'Char's that are not Unicode scalar values, and (e) raw control
-- characters (< U+0020) inside strings, which RFC 8259 forbids.
-- Truncation (unterminated string/array/object, short @\\u@ escape)
-- was already refused.  JSON has no back-references, so a cycle cannot
-- be expressed; a bounded depth is the cycle/blow-up guard.
-- Limits: 'maxDepth' = 4096 (the deepest committed fixture is 2001),
-- 'maxNumberLength' = 4096 characters.  Valid surrogate pairs combine
-- into one scalar; every other surrogate is refused.
module Jstg.Json
  ( JVal (..)
  , parseJson
  , maxDepth
  , maxNumberLength
  ) where

import Data.Char (chr, isDigit, ord)

data JVal
  = JNull
  | JBool Bool
  | JNum String
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Eq, Show)

type PResult a = Either String (a, String)

-- | Maximum container nesting accepted by 'parseJson'.
maxDepth :: Int
maxDepth = 4096

-- | Maximum characters in one number token.
maxNumberLength :: Int
maxNumberLength = 4096

parseJson :: String -> Either String JVal
parseJson input =
  case parseValue 0 (skipWs input) of
    Left err -> Left err
    Right (val, rest) ->
      case skipWs rest of
        [] -> Right val
        _ -> Left "trailing characters after JSON document"

skipWs :: String -> String
skipWs = dropWhile (`elem` " \t\n\r")

parseValue :: Int -> String -> PResult JVal
parseValue _ [] = Left "unexpected end of input"
parseValue d s@(c0 : rest0)
  | (c0 == '{' || c0 == '[') && d >= maxDepth = Left "JSON nesting too deep"
  | c0 == '{' = fmap (\(kvs, r) -> (JObj kvs, r)) (parseObject (d + 1) rest0)
  | c0 == '[' = fmap (\(vs, r) -> (JArr vs, r)) (parseArray (d + 1) rest0)
  | c0 == '"' = fmap (\(t, r) -> (JStr t, r)) (parseString s)
  | c0 == 't' = literal s "true" (JBool True)
  | c0 == 'f' = literal s "false" (JBool False)
  | c0 == 'n' = literal s "null" JNull
  | c0 == '-' || isDigit c0 = fmap (\(t, r) -> (JNum t, r)) (parseNumber s)
  | otherwise = Left ("unexpected character: " ++ [c0])

literal :: String -> String -> JVal -> PResult JVal
literal s word val =
  if take (length word) s == word
    then Right (val, drop (length word) s)
    else Left ("expected literal " ++ word)

parseObject :: Int -> String -> PResult [(String, JVal)]
parseObject d s =
  case skipWs s of
    [] -> Left "unterminated object"
    ('}' : rest) -> Right ([], rest)
    s' -> do
      (key, r1) <- parseString s'
      r2 <- expect ':' (skipWs r1)
      (val, r3) <- parseValue d (skipWs r2)
      (more, r4) <- restOfObject d (skipWs r3)
      Right ((key, val) : more, r4)

restOfObject :: Int -> String -> PResult [(String, JVal)]
restOfObject _ [] = Left "unterminated object"
restOfObject _ ('}' : rest) = Right ([], rest)
restOfObject d (',' : rest) = do
  let s' = skipWs rest
  (key, r1) <- parseString s'
  r2 <- expect ':' (skipWs r1)
  (val, r3) <- parseValue d (skipWs r2)
  (more, r4) <- restOfObject d (skipWs r3)
  Right ((key, val) : more, r4)
restOfObject _ _ = Left "expected ',' or '}' in object"

parseArray :: Int -> String -> PResult [JVal]
parseArray d s =
  case skipWs s of
    [] -> Left "unterminated array"
    (']' : rest) -> Right ([], rest)
    s' -> do
      (val, r1) <- parseValue d s'
      (more, r2) <- restOfArray d (skipWs r1)
      Right (val : more, r2)

restOfArray :: Int -> String -> PResult [JVal]
restOfArray _ [] = Left "unterminated array"
restOfArray _ (']' : rest) = Right ([], rest)
restOfArray d (',' : rest) = do
  (val, r1) <- parseValue d (skipWs rest)
  (more, r2) <- restOfArray d (skipWs r1)
  Right (val : more, r2)
restOfArray _ _ = Left "expected ',' or ']' in array"

expect :: Char -> String -> Either String String
expect _ [] = Left "unexpected end of input"
expect want (c : rest)
  | c == want = Right rest
  | otherwise = Left ("expected '" ++ [want] ++ "' but found '" ++ [c] ++ "'")

parseString :: String -> PResult String
parseString ('"' : rest) = go rest []
  where
    go [] _ = Left "unterminated string"
    go ('"' : r) acc = Right (reverse acc, r)
    go ('\\' : c : r) acc = do
      (ch, r') <- parseEscape c r
      (ch', r'') <- joinSurrogate ch r'
      go r'' (ch' : acc)
    go (c : r) acc
      | ord c < 0x20 = Left "raw control character in string"
      | otherwise = go r (c : acc)
parseString _ = Left "expected string"

-- | Combine a high surrogate with a following @\\uDC00..DFFF@ escape;
-- refuse any other surrogate (see Note [W179 JSON decoder bounds]).
joinSurrogate :: Char -> String -> Either String (Char, String)
joinSurrogate ch r
  | isHigh n = case r of
      ('\\' : 'u' : more) -> do
        (lo, r') <- parseEscape 'u' more
        if isLow (ord lo)
          then Right (chr (0x10000 + (n - 0xD800) * 0x400 + (ord lo - 0xDC00)), r')
          else Left "invalid surrogate pair"
      _ -> Left "unpaired high surrogate"
  | isLow n = Left "unpaired low surrogate"
  | otherwise = Right (ch, r)
  where
    n = ord ch
    isHigh x = x >= 0xD800 && x <= 0xDBFF
    isLow x = x >= 0xDC00 && x <= 0xDFFF

parseEscape :: Char -> String -> Either String (Char, String)
parseEscape 'n' r = Right ('\n', r)
parseEscape 't' r = Right ('\t', r)
parseEscape 'r' r = Right ('\r', r)
parseEscape 'b' r = Right ('\b', r)
parseEscape 'f' r = Right ('\f', r)
parseEscape '"' r = Right ('"', r)
parseEscape '\\' r = Right ('\\', r)
parseEscape '/' r = Right ('/', r)
parseEscape 'u' r =
  case splitAt 4 r of
    (hex, r')
      | length hex == 4 && all isHex hex ->
          Right (chr (hexVal hex), r')
      | otherwise -> Left "invalid \\u escape"
parseEscape c _ = Left ("invalid escape \\" ++ [c])

isHex :: Char -> Bool
isHex c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

hexVal :: String -> Int
hexVal = goHex 0
  where
    -- Total strict tail recursion over the hex digits (INV-QUAL-004):
    -- both list outcomes are named, the accumulator is 'seq'-forced,
    -- and no partial fold remains.
    goHex :: Int -> String -> Int
    goHex acc [] = acc
    goHex acc (c : cs) =
      let acc' = acc * 16 + ord (hexDigit c) - ord '0'
      in acc' `seq` goHex acc' cs
    hexDigit c
      | isDigit c = c
      | c >= 'a' && c <= 'f' = chr (ord c - ord 'a' + ord '0' + 10)
      | otherwise = chr (ord c - ord 'A' + ord '0' + 10)

parseNumber :: String -> PResult String
parseNumber s
  | length (take (maxNumberLength + 1) (takeWhile numChar s)) > maxNumberLength =
      Left "number too long"
  | otherwise = do
      (intPart, r1) <- parseIntPart s
      (fracPart, r2) <- parseFracPart r1
      (expPart, r3) <- parseExpPart r2
      Right (intPart ++ fracPart ++ expPart, r3)

parseIntPart :: String -> PResult String
parseIntPart ('-' : r) = fmap (\(d, x) -> ('-' : d, x)) (parseUnsignedInt r)
parseIntPart s = parseUnsignedInt s

parseUnsignedInt :: String -> PResult String
parseUnsignedInt ('0' : r) = Right ("0", r)
parseUnsignedInt s@(c : _)
  | isDigit c =
      let (ds, r) = span isDigit s
       in Right (ds, r)
parseUnsignedInt _ = Left "invalid number"

numChar :: Char -> Bool
numChar c = isDigit c || c `elem` "+-.eE"

parseFracPart :: String -> PResult String
parseFracPart ('.' : r) =
  let (ds, r') = span isDigit r
   in if null ds
        then Left "invalid number fraction"
        else Right ('.' : ds, r')
parseFracPart s = Right ("", s)

parseExpPart :: String -> PResult String
parseExpPart (e : r)
  | e == 'e' || e == 'E' =
      let (sign, r1) = case r of
            ('+' : x) -> ("+", x)
            ('-' : x) -> ("-", x)
            x -> ("", x)
          (ds, r2) = span isDigit r1
       in if null ds
            then Left "invalid number exponent"
            else Right (e : sign ++ ds, r2)
parseExpPart s = Right ("", s)
