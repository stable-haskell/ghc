-- SPDX-License-Identifier: Apache-2.0
-- | Minimal JSON parser using only @base@.
--
-- Supports the JSON subset emitted for JSTG v2 documents: objects,
-- arrays, strings (with escapes), numbers (kept as raw text),
-- booleans and null. Object key order and duplicates are preserved
-- as parsed; callers decide what to enforce.
module Jstg.Json
  ( JVal (..)
  , parseJson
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

parseJson :: String -> Either String JVal
parseJson input =
  case parseValue (skipWs input) of
    Left err -> Left err
    Right (val, rest) ->
      case skipWs rest of
        [] -> Right val
        _ -> Left "trailing characters after JSON document"

skipWs :: String -> String
skipWs = dropWhile (`elem` " \t\n\r")

parseValue :: String -> PResult JVal
parseValue [] = Left "unexpected end of input"
parseValue ('{' : rest) = fmap (\(kvs, r) -> (JObj kvs, r)) (parseObject rest)
parseValue ('[' : rest) = fmap (\(vs, r) -> (JArr vs, r)) (parseArray rest)
parseValue s@('"' : _) = fmap (\(t, r) -> (JStr t, r)) (parseString s)
parseValue s@('t' : _) = literal s "true" (JBool True)
parseValue s@('f' : _) = literal s "false" (JBool False)
parseValue s@('n' : _) = literal s "null" JNull
parseValue s@(c : _)
  | c == '-' || isDigit c = fmap (\(t, r) -> (JNum t, r)) (parseNumber s)
  | otherwise = Left ("unexpected character: " ++ [c])

literal :: String -> String -> JVal -> PResult JVal
literal s word val =
  if take (length word) s == word
    then Right (val, drop (length word) s)
    else Left ("expected literal " ++ word)

parseObject :: String -> PResult [(String, JVal)]
parseObject s =
  case skipWs s of
    [] -> Left "unterminated object"
    ('}' : rest) -> Right ([], rest)
    s' -> do
      (key, r1) <- parseString s'
      r2 <- expect ':' (skipWs r1)
      (val, r3) <- parseValue (skipWs r2)
      (more, r4) <- restOfObject (skipWs r3)
      Right ((key, val) : more, r4)

restOfObject :: String -> PResult [(String, JVal)]
restOfObject [] = Left "unterminated object"
restOfObject ('}' : rest) = Right ([], rest)
restOfObject (',' : rest) = do
  let s' = skipWs rest
  (key, r1) <- parseString s'
  r2 <- expect ':' (skipWs r1)
  (val, r3) <- parseValue (skipWs r2)
  (more, r4) <- restOfObject (skipWs r3)
  Right ((key, val) : more, r4)
restOfObject _ = Left "expected ',' or '}' in object"

parseArray :: String -> PResult [JVal]
parseArray s =
  case skipWs s of
    [] -> Left "unterminated array"
    (']' : rest) -> Right ([], rest)
    s' -> do
      (val, r1) <- parseValue s'
      (more, r2) <- restOfArray (skipWs r1)
      Right (val : more, r2)

restOfArray :: String -> PResult [JVal]
restOfArray [] = Left "unterminated array"
restOfArray (']' : rest) = Right ([], rest)
restOfArray (',' : rest) = do
  (val, r1) <- parseValue (skipWs rest)
  (more, r2) <- restOfArray (skipWs r1)
  Right (val : more, r2)
restOfArray _ = Left "expected ',' or ']' in array"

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
      go r' (ch : acc)
    go (c : r) acc = go r (c : acc)
parseString _ = Left "expected string"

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
hexVal = foldl (\a c -> a * 16 + ord (hexDigit c) - ord '0') 0
  where
    hexDigit c
      | isDigit c = c
      | c >= 'a' && c <= 'f' = chr (ord c - ord 'a' + ord '0' + 10)
      | otherwise = chr (ord c - ord 'A' + ord '0' + 10)

parseNumber :: String -> PResult String
parseNumber s = do
  (intPart, r1) <- parseIntPart s
  (fracPart, r2) <- parseFracPart r1
  (expPart, r3) <- parseExpPart r2
  Right (intPart ++ fracPart ++ expPart, r3)

parseIntPart :: String -> PResult String
parseIntPart ('-' : r) = fmap (\(d, x) -> ('-' : d, x)) (parseIntPart r)
parseIntPart ('0' : r) = Right ("0", r)
parseIntPart s@(c : _)
  | isDigit c =
      let (ds, r) = span isDigit s
       in Right (ds, r)
parseIntPart _ = Left "invalid number"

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
