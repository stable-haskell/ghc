-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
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
  , maxJsonChars
  , maxJsonDepth
  , renderJson
  , renderJsonChecked
  , validateJVal
  , parseJson
  , lookupField
  , requireString
  , requireInt
  , requireBool
  , requireObject
  , requireArray
  ) where

-- No 'Data.List' import: rendering threads 'ShowS' difference lists
-- (See Note [B3 GHCD LSP MCP Perf]) and parsing is a single pass.
--
-- Note [Unified strict JSON wire schema]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GhcdMcpJson', 'GhcdDapJson' and 'GhcDiagnosticsJson' share one
-- strict wire contract (Goal 0037 w288): the same acceptance grammar,
-- the same size/depth refusal bounds ('maxJsonChars'/'maxJsonDepth'
-- here mirror @GhcdDapJson.maxJsonBytes@/@maxJsonDepth@ on the
-- 'String' surface), the same duplicate-key refusal, and checked
-- encoders ('renderJsonChecked' here and in 'GhcdDapJson') beside the
-- legacy unchecked renderers. Integers stay integer-only on this
-- surface ('JNumber' is an 'Integer'); a fraction/exponent lexeme is
-- refused explicitly instead of leaking through as trailing input.
-- Strings refuse unescaped controls and lone surrogates, combine
-- surrogate pairs, and accept the full escape set including @\b@ and
-- @\f@ (previously refused here while 'GhcdDapJson' accepted them).
-- Non-BMP characters render as a surrogate-pair escape (previously a
-- five-digit @\uXXXXX@ that no strict parser accepts), and lone
-- surrogate 'Char's render as U+FFFD under the unchecked renderer so
-- it never emits invalid JSON, while 'renderJsonChecked' refuses
-- them (and duplicate keys / excess depth) outright. See Note [Unified
-- strict JSON wire schema] in 'GhcdDapJson' and 'GhcDiagnosticsJson'.

-- | Largest accepted JSON document in characters (1 MiB, mirroring
-- @GhcdDapJson.maxJsonBytes@). See Note [Unified strict JSON wire schema].
maxJsonChars :: Int
maxJsonChars = 1048576

-- | Deepest accepted JSON bracket nesting (64, mirroring
-- @GhcdDapJson.maxJsonDepth@). See Note [Unified strict JSON wire schema].
maxJsonDepth :: Int
maxJsonDepth = 64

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

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderJson' builds output as a difference list ('ShowS', function
-- composition with '(.)') instead of nested @('++')@: every level used
-- to copy the whole rendered suffix, giving @O(depth * size)@ on
-- deeply nested tool payloads. Composition is @O(1)@ per node and a
-- single left-to-right application materialises the string, so
-- rendering is linear in the output size with byte-identical output.
-- Symmetrically, 'parseObject'/'parseArray' accumulate fields with
-- @(:)@ onto a reversed list (one @reverse@ at the closer) instead of
-- @acc ++ [x]@, which copied the accumulator per field (@O(n^2)@ on
-- wide objects). See Note [B3 GHCD LSP MCP Perf] in 'GhcdDapEngine'.
--
-- | Canonical single-line renderer. No whitespace, no timestamps, keys in
-- insertion order. Output is ASCII-safe (non-ASCII escaped as \uXXXX).
-- See Note [B3 GHCD LSP MCP Perf]: linear-time difference-list build.
renderJson :: JVal -> String
renderJson v = renderJsonS v ""
  where
    renderJsonS :: JVal -> ShowS
    renderJsonS (JObject kvs) = ('{' :) . renderFields kvs . ('}' :)
    renderJsonS (JArray xs) = ('[' :) . renderElems xs . (']' :)
    renderJsonS (JString s) = ('"' :) . escS s . ('"' :)
    renderJsonS (JNumber n) = (show n ++)
    renderJsonS (JBool True) = ("true" ++)
    renderJsonS (JBool False) = ("false" ++)
    renderJsonS JNull = ("null" ++)
    renderFields :: [(String, JVal)] -> ShowS
    renderFields [] = id
    renderFields [kv] = renderKV kv
    renderFields (kv : kvs) = renderKV kv . (',' :) . renderFields kvs
    renderElems :: [JVal] -> ShowS
    renderElems [] = id
    renderElems [x] = renderJsonS x
    renderElems (x : xs) = renderJsonS x . (',' :) . renderElems xs
    renderKV (k, val) = ('"' :) . escS k . ('"' :) . (':' :) . renderJsonS val
    escS :: String -> ShowS
    escS [] = id
    escS (c : cs) = escChar c . escS cs
    escChar c = case c of
      '"' -> ("\\\"" ++)
      '\\' -> ("\\\\" ++)
      '\b' -> ("\\b" ++)
      '\f' -> ("\\f" ++)
      '\n' -> ("\\n" ++)
      '\r' -> ("\\r" ++)
      '\t' -> ("\\t" ++)
      _ | isSurrogateChar c -> ("\\ufffd" ++)
        | c > '\xFFFF' -> (surrogatePairEsc (fromEnum c) ++)
        | c < ' ' || c > '~' -> (("\\u" ++ hex4 (fromEnum c)) ++)
        | otherwise -> (c :)
    -- | Surrogate-pair escape for a non-BMP code point, so a strict
    -- parser (ours included) reads back the same character.
    -- See Note [Unified strict JSON wire schema].
    surrogatePairEsc :: Int -> String
    surrogatePairEsc n =
      let shifted = n - 0x10000
          hi = 0xD800 + shifted `div` 0x400
          lo = 0xDC00 + shifted `mod` 0x400
      in "\\u" ++ hex4 hi ++ "\\u" ++ hex4 lo
    hex4 n =
      let digits x = if x == 0 then "" else digits (x `div` 16) ++ [hexDigit (x `mod` 16)]
          raw = if n == 0 then "0" else digits n
      in replicate (4 - length raw) '0' ++ raw
    hexDigit d = toEnum (if d < 10 then fromEnum '0' + d else fromEnum 'a' + d - 10)

-- | A 'Char' in the UTF-16 surrogate range is not a Unicode scalar
-- value and can never appear in strict JSON text.
-- See Note [Unified strict JSON wire schema].
isSurrogateChar :: Char -> Bool
isSurrogateChar c = fromEnum c >= 0xD800 && fromEnum c <= 0xDFFF

-- | Fail-closed schema validation of a constructed 'JVal' before it
-- is rendered as wire JSON: nesting within 'maxJsonDepth', no
-- duplicate object keys at any level, and no lone-surrogate
-- characters in strings or keys. Renderers that must never emit a
-- malformed payload use 'renderJsonChecked'.
-- See Note [Unified strict JSON wire schema].
validateJVal :: JVal -> Either String ()
validateJVal = go 0
  where
    go :: Int -> JVal -> Either String ()
    go depth v = case v of
          JObject kvs
            | depth >= maxJsonDepth -> Left "GhcdMcpJson: exceeded max depth"
            | otherwise -> do
                checkKeys (map fst kvs)
                mapM_ checkString (map fst kvs)
                mapM_ (go (depth + 1) . snd) kvs
          JArray xs
            | depth >= maxJsonDepth -> Left "GhcdMcpJson: exceeded max depth"
            | otherwise -> mapM_ (go (depth + 1)) xs
          JString s -> checkString s
          JNumber _n -> Right ()
          JBool _b -> Right ()
          JNull -> Right ()
    checkKeys [] = Right ()
    checkKeys (k : ks)
      | k `elem` ks = Left ("GhcdMcpJson: duplicate object key " ++ show k)
      | otherwise = checkKeys ks
    checkString s
      | any isSurrogateChar s = Left "GhcdMcpJson: lone surrogate in string"
      | otherwise = Right ()

-- | 'renderJson' gated on 'validateJVal': a malformed constructed
-- value (duplicate keys, excess depth, lone surrogates) refuses
-- instead of reaching the wire. See Note [Unified strict JSON wire schema].
renderJsonChecked :: JVal -> Either String String
renderJsonChecked v = case validateJVal v of
  Left err -> Left err
  Right () -> Right (renderJson v)

-- | Total recursive-descent JSON parser. Returns 'Left' with an offset on
-- malformed input (JSON-RPC -32700 maps here). Oversize documents
-- (over 'maxJsonChars') and over-nested documents (over
-- 'maxJsonDepth') refuse fail-closed, matching 'GhcdDapJson'.
-- See Note [Unified strict JSON wire schema].
parseJson :: String -> Either String JVal
parseJson s
  | length s > maxJsonChars = Left "GhcdMcpJson.parseJson: document too large"
  | otherwise = case parseValueDepth 0 (skipWs s) of
      Just (v, rest) | all isWs rest -> Right v
      Just (_, rest) -> Left ("trailing input at offset " ++ show (length s - length rest))
      Nothing -> Left "parse error at offset 0"

isWs :: Char -> Bool
isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

skipWs :: String -> String
skipWs = dropWhile isWs

-- | Depth-threaded value parser: entering a container increments
-- the depth and anything past 'maxJsonDepth' refuses, bounding
-- parser recursion on hostile input exactly as 'GhcdDapJson' does.
-- See Note [Unified strict JSON wire schema].
parseValueDepth :: Int -> String -> Maybe (JVal, String)
parseValueDepth depth s = case skipWs s of
  '{' : rest | depth < maxJsonDepth -> parseObjectDepth (depth + 1) rest
  '[' : rest | depth < maxJsonDepth -> parseArrayDepth (depth + 1) rest
  '"' : rest -> parseString rest
  't' : 'r' : 'u' : 'e' : rest -> Just (JBool True, rest)
  'f' : 'a' : 'l' : 's' : 'e' : rest -> Just (JBool False, rest)
  'n' : 'u' : 'l' : 'l' : rest -> Just (JNull, rest)
  c : _digits | c == '-' || (c >= '0' && c <= '9') -> parseNumber s
  _other -> Nothing

parseObjectDepth :: Int -> String -> Maybe (JVal, String)
parseObjectDepth depth s = case skipWs s of
  '}' : rest -> Just (JObject [], rest)
  _nonEmpty -> go [] s
  where
    -- Reversed accumulator: @(:)@ per field, one 'reverse' at the
    -- closer (See Note [B3 GHCD LSP MCP Perf]). A key already in the
    -- accumulator is a duplicate-key refusal: strict schema wire
    -- payloads never repeat a field. See Note [Unified strict JSON
    -- wire schema].
    go revAcc r = case skipWs r of
      '"' : rest -> do
        (JString k, rest2) <- parseString rest
        if any ((== k) . fst) revAcc then Nothing else do
          rest3 <- stripColon rest2
          (v, rest4) <- parseValueDepth depth rest3
          case skipWs rest4 of
            ',' : rest5 -> go ((k, v) : revAcc) rest5
            '}' : rest5 -> Just (JObject (reverse ((k, v) : revAcc)), rest5)
            _sep -> Nothing
      _nonString -> Nothing
    stripColon r = case skipWs r of
      ':' : rest -> Just rest
      _nonColon -> Nothing

parseArrayDepth :: Int -> String -> Maybe (JVal, String)
parseArrayDepth depth s = case skipWs s of
  ']' : rest -> Just (JArray [], rest)
  _nonEmpty -> go [] s
  where
    -- Reversed accumulator: @(:)@ per element, one 'reverse' at the
    -- closer (See Note [B3 GHCD LSP MCP Perf]).
    go revAcc r = do
      (v, rest) <- parseValueDepth depth r
      case skipWs rest of
        ',' : rest2 -> go (v : revAcc) rest2
        ']' : rest2 -> Just (JArray (reverse (v : revAcc)), rest2)
        _sep -> Nothing

-- | Strict string body: unescaped controls refuse, the full escape
-- set (including @\b@/@\f@) is accepted, and @\uXXXX@ escapes combine
-- surrogate pairs while lone surrogates refuse -- the same grammar
-- 'GhcdDapJson' enforces on bytes. See Note [Unified strict JSON
-- wire schema].
parseString :: String -> Maybe (JVal, String)
parseString = fmap (\(cs, r) -> (JString cs, r)) . go []
  where
    go acc s = case s of
      '"' : rest -> Just (reverse acc, rest)
      '\\' : c : rest -> case c of
        '"' -> go ('"' : acc) rest
        '\\' -> go ('\\' : acc) rest
        '/' -> go ('/' : acc) rest
        'b' -> go ('\b' : acc) rest
        'f' -> go ('\f' : acc) rest
        'n' -> go ('\n' : acc) rest
        'r' -> go ('\r' : acc) rest
        't' -> go ('\t' : acc) rest
        'u' -> goUnicode acc rest
        _esc -> Nothing
      c : _rest | c < ' ' -> Nothing
      c : rest -> go (c : acc) rest
      [] -> Nothing
    goUnicode acc rest = case parseHex4 rest of
      Nothing -> Nothing
      Just (u, rest1)
        | u >= 0xD800 && u <= 0xDBFF -> case rest1 of
            '\\' : 'u' : rest2 -> case parseHex4 rest2 of
              Just (lo, rest3)
                | lo >= 0xDC00 && lo <= 0xDFFF ->
                    go (toEnum (0x10000 + (u - 0xD800) * 0x400 + (lo - 0xDC00)) : acc) rest3
              _badLo -> Nothing
            _noLow -> Nothing
        | u >= 0xDC00 && u <= 0xDFFF -> Nothing
        | otherwise -> go (toEnum u : acc) rest1
    parseHex4 s = case s of
      a : b : c2 : d : rest2 -> case mapM hv [a, b, c2, d] of
        Just [x1, x2, x3, x4] -> Just (x1 * 4096 + x2 * 256 + x3 * 16 + x4, rest2)
        _nibbles -> Nothing
      _short -> Nothing
    hv x
      | x >= '0' && x <= '9' = Just (fromEnum x - fromEnum '0')
      | x >= 'a' && x <= 'f' = Just (fromEnum x - fromEnum 'a' + 10)
      | x >= 'A' && x <= 'F' = Just (fromEnum x - fromEnum 'A' + 10)
      | otherwise = Nothing

-- | Strict integer lexeme: @-?(0|[1-9][0-9]*)@ with no fraction or
-- exponent suffix ('JNumber' is integer-only; see Note [Unified
-- strict JSON wire schema]). A leading zero before another digit and
-- a @.@/@e@/@E@ suffix refuse instead of truncating the lexeme.
parseNumber :: String -> Maybe (JVal, String)
parseNumber s =
  let (neg, r1) = case skipWs s of
        '-' : rr -> (True, rr)
        rr -> (False, rr)
      (digits, rest) = span (\c -> c >= '0' && c <= '9') r1
  in case digits of
    [] -> Nothing
    '0' : _ : _rest -> Nothing
    _digits | hasFracOrExp rest -> Nothing
    _digits ->
      let n = go 0 digits
          go :: Integer -> String -> Integer
          go !a [] = a
          go !a (c : cs) = go (a * 10 + toInteger (fromEnum c - fromEnum '0')) cs
      in Just (JNumber (if neg then negate n else n), rest)
  where
    hasFracOrExp r = case r of
      c : _cs -> c == '.' || c == 'e' || c == 'E'
      [] -> False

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

requireBool :: String -> JVal -> Either String Bool
requireBool _ctx (JBool b) = Right b
requireBool ctx _ = Left ("expected bool: " ++ ctx)

-- | Unwrap an object for schema decoders; non-objects refuse.
-- See Note [Unified strict JSON wire schema].
requireObject :: String -> JVal -> Either String [(String, JVal)]
requireObject _ctx (JObject kvs) = Right kvs
requireObject ctx _ = Left ("expected object: " ++ ctx)

-- | Unwrap an array for schema decoders; non-arrays refuse.
-- See Note [Unified strict JSON wire schema].
requireArray :: String -> JVal -> Either String [JVal]
requireArray _ctx (JArray xs) = Right xs
requireArray ctx _ = Left ("expected array: " ++ ctx)
