-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Minimal JSON model, parser, and canonical printer for @ghcd --mcp@.
--
-- Dependency footprint is @base@ + @containers@ only (no JSON library in
-- the pinned oracle set). 'JVal' preserves object insertion order so the
-- canonical printer emits keys in a fixed, byte-stable order — the
-- @ghc --diagnostics=json@ JSONL schema (§5.6) relies on this.
module GhcdMcpJson
  ( JVal (..)
  , jObj
  , jArr
  , jStr
  , jNum
  , jBool
  , jNull
  , renderJson
  , parseJson
  , lookupField
  , requireString
  , requireInt
  ) where

import Data.List (intercalate)

-- | JSON value. Objects keep insertion order for byte-stable rendering.
data JVal
  = JObject ![(String, JVal)]
  | JArray ![JVal]
  | JString !String
  | JNumber !Integer
  | JBool !Bool
  | JNull
  deriving (Eq, Show)

jObj :: [(String, JVal)] -> JVal
jObj = JObject

jArr :: [JVal] -> JVal
jArr = JArray

jStr :: String -> JVal
jStr = JString

jNum :: Integer -> JVal
jNum = JNumber

jBool :: Bool -> JVal
jBool = JBool

jNull :: JVal
jNull = JNull

-- | Canonical single-line renderer. No whitespace, no timestamps, keys in
-- insertion order. Output is ASCII-safe (non-ASCII escaped as \uXXXX).
renderJson :: JVal -> String
renderJson v = case v of
  JObject kvs -> "{" ++ intercalate "," (map renderKV kvs) ++ "}"
  JArray xs -> "[" ++ intercalate "," (map renderJson xs) ++ "]"
  JString s -> "\"" ++ concatMap esc s ++ "\""
  JNumber n -> show n
  JBool True -> "true"
  JBool False -> "false"
  JNull -> "null"
  where
    renderKV (k, val) = "\"" ++ concatMap esc k ++ "\":" ++ renderJson val
    esc c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ | c < ' ' || c > '~' -> "\\u" ++ hex4 (fromEnum c)
        | otherwise -> [c]
    hex4 n =
      let digits x = if x == 0 then "" else digits (x `div` 16) ++ [hexDigit (x `mod` 16)]
          raw = if n == 0 then "0" else digits n
      in replicate (4 - length raw) '0' ++ raw
    hexDigit d = toEnum (if d < 10 then fromEnum '0' + d else fromEnum 'a' + d - 10)

-- | Total recursive-descent JSON parser. Returns 'Left' with an offset on
-- malformed input (JSON-RPC -32700 maps here).
parseJson :: String -> Either String JVal
parseJson s = case parseValue (skipWs s) of
  Just (v, rest) | all isWs rest -> Right v
  Just (_, rest) -> Left ("trailing input at offset " ++ show (length s - length rest))
  Nothing -> Left "parse error at offset 0"

isWs :: Char -> Bool
isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

skipWs :: String -> String
skipWs = dropWhile isWs

parseValue :: String -> Maybe (JVal, String)
parseValue s = case skipWs s of
  '{' : rest -> parseObject rest
  '[' : rest -> parseArray rest
  '"' : rest -> parseString rest
  't' : 'r' : 'u' : 'e' : rest -> Just (JBool True, rest)
  'f' : 'a' : 'l' : 's' : 'e' : rest -> Just (JBool False, rest)
  'n' : 'u' : 'l' : 'l' : rest -> Just (JNull, rest)
  c : _digits | c == '-' || (c >= '0' && c <= '9') -> parseNumber s
  _other -> Nothing

parseObject :: String -> Maybe (JVal, String)
parseObject s = case skipWs s of
  '}' : rest -> Just (JObject [], rest)
  _nonEmpty -> go [] s
  where
    go acc r = case skipWs r of
      '"' : rest -> do
        (JString k, rest2) <- parseString rest
        rest3 <- stripColon rest2
        (v, rest4) <- parseValue rest3
        case skipWs rest4 of
          ',' : rest5 -> go (acc ++ [(k, v)]) rest5
          '}' : rest5 -> Just (JObject (acc ++ [(k, v)]), rest5)
          _sep -> Nothing
      _nonString -> Nothing
    stripColon r = case skipWs r of
      ':' : rest -> Just rest
      _nonColon -> Nothing

parseArray :: String -> Maybe (JVal, String)
parseArray s = case skipWs s of
  ']' : rest -> Just (JArray [], rest)
  _nonEmpty -> go [] s
  where
    go acc r = do
      (v, rest) <- parseValue r
      case skipWs rest of
        ',' : rest2 -> go (acc ++ [v]) rest2
        ']' : rest2 -> Just (JArray (acc ++ [v]), rest2)
        _sep -> Nothing

parseString :: String -> Maybe (JVal, String)
parseString = fmap (\(cs, r) -> (JString cs, r)) . go []
  where
    go acc s = case s of
      '"' : rest -> Just (reverse acc, rest)
      '\\' : c : rest -> case c of
        '"' -> go ('"' : acc) rest
        '\\' -> go ('\\' : acc) rest
        '/' -> go ('/' : acc) rest
        'n' -> go ('\n' : acc) rest
        'r' -> go ('\r' : acc) rest
        't' -> go ('\t' : acc) rest
        'u' -> case rest of
          a : b : c2 : d : rest2 ->
            let hv x = if x >= '0' && x <= '9' then Just (fromEnum x - fromEnum '0')
                       else if x >= 'a' && x <= 'f' then Just (fromEnum x - fromEnum 'a' + 10)
                       else if x >= 'A' && x <= 'F' then Just (fromEnum x - fromEnum 'A' + 10)
                       else Nothing
            in case mapM hv [a, b, c2, d] of
              Just [x1, x2, x3, x4] ->
                go (toEnum (x1 * 4096 + x2 * 256 + x3 * 16 + x4) : acc) rest2
              _nibbles -> Nothing
          _short -> Nothing
        _esc -> Nothing
      c : rest -> go (c : acc) rest
      [] -> Nothing

parseNumber :: String -> Maybe (JVal, String)
parseNumber s =
  let (neg, r1) = case skipWs s of
        '-' : rr -> (True, rr)
        rr -> (False, rr)
      (digits, rest) = span (\c -> c >= '0' && c <= '9') r1
  in case digits of
    [] -> Nothing
    _digits ->
      let n = foldl (\a c -> a * 10 + toInteger (fromEnum c - fromEnum '0')) 0 digits
      in Just (JNumber (if neg then negate n else n), rest)

-- | Field lookup on an object.
lookupField :: String -> JVal -> Maybe JVal
lookupField k (JObject kvs) = lookup k kvs
lookupField _ _ = Nothing

requireString :: String -> JVal -> Either String String
requireString _ctx (JString s) = Right s
requireString ctx _ = Left ("expected string: " ++ ctx)

requireInt :: String -> JVal -> Either String Integer
requireInt _ctx (JNumber n) = Right n
requireInt ctx _ = Left ("expected number: " ++ ctx)
