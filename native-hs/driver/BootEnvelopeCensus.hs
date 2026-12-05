-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded diagnostic JSON census, not schema/canonical/JSTG admission.
--
-- One left-to-right scan consumes raw Unicode scalars, without constructing
-- a JSON tree or retaining decoded strings. Container continuations live in
-- explicit frames; their number is bounded by the caller's depth limit and
-- never by container width. Bytes and strict UTF-8 validation belong to the
-- existing BoundedInput caller, separately from this pure String interface.
{-# LANGUAGE BangPatterns #-}
module BootEnvelopeCensus
  ( CensusLimits (..)
  , Census (..)
  , CensusFailure (..)
  , census
  ) where

import Data.Char (ord)

data CensusLimits = CensusLimits
  { clRawCharacters :: !Integer
  , clTokens :: !Integer
  , clValueNodes :: !Integer
  , clContainerDepth :: !Integer
  , clContainerWidth :: !Integer
  , clDecodedStringCharacters :: !Integer
  , clTotalDecodedCharacters :: !Integer
  } deriving (Eq, Show)

data Census = Census
  { cRawCharacters :: !Integer
  , cTokens :: !Integer
  , cValueNodes :: !Integer
  , cObjectKeys :: !Integer
  , cMaxContainerDepth :: !Integer
  , cMaxContainerWidth :: !Integer
  , cMaxKeyCharacters :: !Integer
  , cTotalKeyCharacters :: !Integer
  , cMaxValueStringCharacters :: !Integer
  , cTotalValueStringCharacters :: !Integer
  } deriving (Eq, Show)

data CensusFailure
  = InvalidLimit String
  | SyntaxFailure Integer String
  | LimitFailure String Integer Integer
  deriving (Eq, Show)

-- Width is completed/started members or elements, not pending tasks. A
-- parent moves to its after-value state before a child container is opened.
data Frame
  = RootValue
  | RootDone
  | ArrayFirst !Integer
  | ArrayNext !Integer
  | ArrayAfter !Integer
  | ObjectFirst !Integer
  | ObjectNext !Integer
  | ObjectColon !Integer
  | ObjectValue !Integer
  | ObjectAfter !Integer

zero :: Census
zero = Census 0 0 0 0 0 0 0 0 0 0

-- | Six punctuation atoms ({ } [ ] : ,), each whole string, number or
-- keyword are tokens. Keys count as string tokens but not value nodes.
-- Duplicates and ordinary JSON whitespace are diagnostic input, not a
-- canonicality error. All successful counters describe the entire input.
census :: CensusLimits -> String -> Either CensusFailure Census
census limits input = do
  validLimits limits
  loop limits 0 [RootValue] zero input

validLimits :: CensusLimits -> Either CensusFailure ()
validLimits limits = go
  [ ("clRawCharacters", clRawCharacters limits)
  , ("clTokens", clTokens limits)
  , ("clValueNodes", clValueNodes limits)
  , ("clContainerDepth", clContainerDepth limits)
  , ("clContainerWidth", clContainerWidth limits)
  , ("clDecodedStringCharacters", clDecodedStringCharacters limits)
  , ("clTotalDecodedCharacters", clTotalDecodedCharacters limits)
  ]
  where
    go [] = Right ()
    go ((name, limit) : rest)
      | limit < 0 = Left (InvalidLimit name)
      | otherwise = go rest

bounded :: String -> Integer -> Integer -> Either CensusFailure Integer
bounded name !observed !limit
  | observed > limit = Left (LimitFailure name observed limit)
  | otherwise = Right observed

syntax :: Census -> String -> Either CensusFailure a
syntax out = Left . SyntaxFailure (cRawCharacters out)

isSurrogate :: Char -> Bool
isSurrogate ch = ord ch >= 0xd800 && ord ch <= 0xdfff

-- Consume exactly one raw scalar; offsets are positions BEFORE the next
-- character, so unexpected EOF has offset equal to the consumed length.
raw :: CensusLimits -> Census -> Char -> Either CensusFailure Census
raw limits out ch
  | isSurrogate ch = syntax out "raw surrogate is not a Unicode scalar"
  | otherwise = do
      count <- bounded "clRawCharacters" (cRawCharacters out + 1)
        (clRawCharacters limits)
      pure (out { cRawCharacters = count })

token :: CensusLimits -> Census -> Either CensusFailure Census
token limits out = do
  count <- bounded "clTokens" (cTokens out + 1) (clTokens limits)
  pure (out { cTokens = count })

node :: CensusLimits -> Census -> Either CensusFailure Census
node limits out = do
  count <- bounded "clValueNodes" (cValueNodes out + 1) (clValueNodes limits)
  pure (out { cValueNodes = count })

punctuation :: CensusLimits -> Census -> Char -> Either CensusFailure Census
punctuation limits out ch = raw limits out ch >>= token limits

width :: CensusLimits -> Census -> Integer -> Either CensusFailure Census
width limits out count = do
  observed <- bounded "clContainerWidth" count (clContainerWidth limits)
  pure (out { cMaxContainerWidth = max observed (cMaxContainerWidth out) })

openContainer :: CensusLimits -> Census -> Integer -> Either CensusFailure Census
openContainer limits out depth = do
  observed <- bounded "clContainerDepth" depth (clContainerDepth limits)
  pure (out { cMaxContainerDepth = max observed (cMaxContainerDepth out) })

-- B3: constant-time case dispatch for the one-character JSON
-- escapes instead of an 'elem' scan. See Note [B3 Native Driver Remaining Perf].
isSimpleEscape :: Char -> Bool
isSimpleEscape '"' = True
isSimpleEscape '\\' = True
isSimpleEscape '/' = True
isSimpleEscape 'b' = True
isSimpleEscape 'f' = True
isSimpleEscape 'n' = True
isSimpleEscape 'r' = True
isSimpleEscape 't' = True
isSimpleEscape _ = False

isWhite :: Char -> Bool
isWhite ch = ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r'

isDigit :: Char -> Bool
isDigit ch = ch >= '0' && ch <= '9'

-- B3: constant-time case dispatch instead of an 'elem' scan over
-- the value-start spelling. See Note [B3 Native Driver Remaining Perf].
isValueStart :: Char -> Bool
isValueStart '{' = True
isValueStart '[' = True
isValueStart '"' = True
isValueStart '-' = True
isValueStart 't' = True
isValueStart 'f' = True
isValueStart 'n' = True
isValueStart ch = isDigit ch

loop :: CensusLimits -> Integer -> [Frame] -> Census -> String
  -> Either CensusFailure Census
loop limits !depth frames !out input = case input of
  [] -> case frames of
    [RootDone] -> Right out
    _ -> syntax out "unexpected end of JSON input"
  ch : rest
    | isWhite ch -> do
        next <- raw limits out ch
        loop limits depth frames next rest
    | otherwise -> case frames of
        RootValue : outer -> value limits depth (RootDone : outer) out input
        RootDone : _ -> syntax out "trailing JSON input"
        ArrayFirst count : outer
          | ch == ']' -> close limits depth outer out ch rest
          | otherwise -> element count outer
        ArrayNext count : outer -> element count outer
        ArrayAfter count : outer
          | ch == ',' -> do
              next <- punctuation limits out ch
              loop limits depth (ArrayNext count : outer) next rest
          | ch == ']' -> close limits depth outer out ch rest
          | otherwise -> syntax out "expected array comma or closing bracket"
        ObjectFirst count : outer
          | ch == '}' -> close limits depth outer out ch rest
          | otherwise -> key count outer
        ObjectNext count : outer -> key count outer
        ObjectColon count : outer
          | ch == ':' -> do
              next <- punctuation limits out ch
              loop limits depth (ObjectValue count : outer) next rest
          | otherwise -> syntax out "expected object colon"
        ObjectValue count : outer ->
          value limits depth (ObjectAfter count : outer) out input
        ObjectAfter count : outer
          | ch == ',' -> do
              next <- punctuation limits out ch
              loop limits depth (ObjectNext count : outer) next rest
          | ch == '}' -> close limits depth outer out ch rest
          | otherwise -> syntax out "expected object comma or closing brace"
        [] -> syntax out "trailing JSON input"
    where
      element count outer
        | not (isValueStart ch) = syntax out "expected array value"
        | otherwise = do
            let !count' = count + 1
            next <- width limits out count'
            value limits depth (ArrayAfter count' : outer) next input
      key count outer
        | ch /= '"' = syntax out "expected object string key"
        | otherwise = do
            let !count' = count + 1
            next <- width limits out count'
            let !keys = cObjectKeys next + 1
            (after, remaining) <- string limits True
              (next { cObjectKeys = keys }) rest
            loop limits depth (ObjectColon count' : outer) after remaining

close :: CensusLimits -> Integer -> [Frame] -> Census -> Char -> String
  -> Either CensusFailure Census
close limits depth frames out ch rest = do
  next <- punctuation limits out ch
  loop limits (depth - 1) frames next rest

value :: CensusLimits -> Integer -> [Frame] -> Census -> String
  -> Either CensusFailure Census
value limits !depth frames !out input = case input of
  [] -> syntax out "expected JSON value"
  ch : rest
    | not (isValueStart ch) -> syntax out "expected JSON value"
    | otherwise -> do
        next <- node limits out
        case ch of
          '[' -> container '[' (ArrayFirst 0) next rest
          '{' -> container '{' (ObjectFirst 0) next rest
          '"' -> do
            (after, remaining) <- string limits False next rest
            loop limits depth frames after remaining
          't' -> atom "true" next input
          'f' -> atom "false" next input
          'n' -> atom "null" next input
          _ -> do
            counted <- token limits next
            (after, remaining) <- number limits counted input
            loop limits depth frames after remaining
  where
    container ch frame next rest = do
      counted <- punctuation limits next ch
      let !depth' = depth + 1
      opened <- openContainer limits counted depth'
      loop limits depth' (frame : frames) opened rest
    atom expected next remaining = do
      counted <- token limits next
      (after, suffix) <- keyword limits expected counted remaining
      loop limits depth frames after suffix

keyword :: CensusLimits -> String -> Census -> String
  -> Either CensusFailure (Census, String)
keyword _ [] !out rest = Right (out, rest)
keyword limits (expected : more) !out input = case input of
  ch : rest | ch == expected -> do
    next <- raw limits out ch
    keyword limits more next rest
  _ -> syntax out "invalid JSON keyword"

-- Opening quote has been selected by the caller but not yet counted.
-- No decoded character (or spelling) is appended to a buffer.
string :: CensusLimits -> Bool -> Census -> String
  -> Either CensusFailure (Census, String)
string limits key out rest = do
  opened <- raw limits out '"' >>= token limits
  stringBody limits key 0 opened rest

decoded :: CensusLimits -> Bool -> Integer -> Census
  -> Either CensusFailure (Integer, Census)
decoded limits key count out = do
  current <- bounded "clDecodedStringCharacters" (count + 1)
    (clDecodedStringCharacters limits)
  let !combined = cTotalKeyCharacters out + cTotalValueStringCharacters out + 1
  _ <- bounded "clTotalDecodedCharacters" combined (clTotalDecodedCharacters limits)
  if key
    then do
      let !total = cTotalKeyCharacters out + 1
      pure (current, out { cMaxKeyCharacters = max current (cMaxKeyCharacters out)
                         , cTotalKeyCharacters = total })
    else do
      let !total = cTotalValueStringCharacters out + 1
      pure (current, out { cMaxValueStringCharacters = max current (cMaxValueStringCharacters out)
                         , cTotalValueStringCharacters = total })

stringBody :: CensusLimits -> Bool -> Integer -> Census -> String
  -> Either CensusFailure (Census, String)
stringBody limits key !count !out input = case input of
  [] -> syntax out "unterminated JSON string"
  '"' : rest -> do
    next <- raw limits out '"'
    pure (next, rest)
  '\\' : rest -> do
    let !escapeOffset = cRawCharacters out
    next <- raw limits out '\\'
    (after, remaining) <- escape limits escapeOffset next rest
    (count', counted) <- decoded limits key count after
    stringBody limits key count' counted remaining
  ch : rest
    | ord ch < 0x20 -> syntax out "unescaped control character in JSON string"
    | otherwise -> do
        next <- raw limits out ch
        (count', counted) <- decoded limits key count next
        stringBody limits key count' counted rest

escape :: CensusLimits -> Integer -> Census -> String
  -> Either CensusFailure (Census, String)
escape limits escapeOffset out input = case input of
  [] -> syntax out "unterminated JSON escape"
  ch : rest
    | isSimpleEscape ch -> do
        next <- raw limits out ch
        pure (next, rest)
    | ch == 'u' -> do
        next <- raw limits out ch
        (point, after, remaining) <- hex4 limits 4 0 next rest
        if point >= 0xd800 && point <= 0xdbff
          then lowSurrogate after remaining
          else if point >= 0xdc00 && point <= 0xdfff
            then Left (SyntaxFailure escapeOffset "lone low-surrogate JSON escape")
            else pure (after, remaining)
    | otherwise -> syntax out "invalid JSON escape"
  where
    lowSurrogate after remaining = case remaining of
      '\\' : 'u' : rest -> do
        slash <- raw limits after '\\'
        prefix <- raw limits slash 'u'
        (point, final, suffix) <- hex4 limits 4 0 prefix rest
        if point >= 0xdc00 && point <= 0xdfff
          then pure (final, suffix)
          else Left (SyntaxFailure escapeOffset "high surrogate requires a low-surrogate escape")
      _ -> Left (SyntaxFailure escapeOffset "high surrogate requires a low-surrogate escape")

hex4 :: CensusLimits -> Int -> Int -> Census -> String
  -> Either CensusFailure (Int, Census, String)
hex4 _ 0 !point !out rest = Right (point, out, rest)
hex4 limits remaining !point !out input = case input of
  [] -> syntax out "incomplete JSON Unicode escape"
  ch : rest -> case hexDigit ch of
    Nothing -> syntax out "invalid JSON Unicode escape"
    Just digit -> do
      next <- raw limits out ch
      let !point' = point * 16 + digit
      hex4 limits (remaining - 1) point' next rest

hexDigit :: Char -> Maybe Int
hexDigit ch
  | ch >= '0' && ch <= '9' = Just (ord ch - ord '0')
  | ch >= 'a' && ch <= 'f' = Just (ord ch - ord 'a' + 10)
  | ch >= 'A' && ch <= 'F' = Just (ord ch - ord 'A' + 10)
  | otherwise = Nothing

-- JSON's ASCII number grammar, without parsing a numeric value or retaining
-- its spelling. Each digit/exponent/fraction character is consumed once.
number :: CensusLimits -> Census -> String
  -> Either CensusFailure (Census, String)
number limits out input = do
  (signed, rest) <- case input of
    '-' : suffix -> do
      next <- raw limits out '-'
      pure (next, suffix)
    _ -> pure (out, input)
  (whole, fraction) <- integerPart signed rest
  (afterFraction, exponentInput) <- case fraction of
    '.' : suffix -> do
      next <- raw limits whole '.'
      requiredDigits "expected fractional digit" next suffix
    _ -> pure (whole, fraction)
  case exponentInput of
    ch : suffix | ch == 'e' || ch == 'E' -> do
      next <- raw limits afterFraction ch
      (signedExponent, exponentDigits) <- case suffix of
        sign : remaining | sign == '+' || sign == '-' -> do
          afterSign <- raw limits next sign
          pure (afterSign, remaining)
        _ -> pure (next, suffix)
      requiredDigits "expected exponent digit" signedExponent exponentDigits
    _ -> pure (afterFraction, exponentInput)
  where
    integerPart current remaining = case remaining of
      '0' : suffix -> do
        next <- raw limits current '0'
        case suffix of
          ch : _ | isDigit ch -> syntax next "leading zero in JSON number"
          _ -> pure (next, suffix)
      ch : _ | ch >= '1' && ch <= '9' -> digits current remaining
      _ -> syntax current "expected integer digit"
    requiredDigits reason current remaining = case remaining of
      ch : _ | isDigit ch -> digits current remaining
      _ -> syntax current reason
    digits !current remaining = case remaining of
      ch : suffix | isDigit ch -> do
        next <- raw limits current ch
        digits next suffix
      _ -> pure (current, remaining)
