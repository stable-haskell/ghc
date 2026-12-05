-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Private, fixed-domain canonical JSON decoder for boot documents.
--
-- The caller supplies strict UTF-8 text after a separate 16 MiB byte cap.
-- This decoder establishes only canonical JSON syntax and its own resource
-- domain, not schema/header/semantic admission or a heap-fit guarantee.
-- Existing public small-domain validators remain independent and unchanged.
-- Container continuations are explicit frames; width uses reversed lists,
-- not recursive descent or rendering a second copy of the whole document.
{-# LANGUAGE BangPatterns #-}
module BootCanonicalJson
  ( BootDecodeFailure (..)
  , decodeBootCanonical
  ) where

import Data.Char (chr, ord)
import Jstg.Json (JVal (..))

data BootDecodeFailure
  = BootMalformed Integer String
  | BootLimit Integer String Integer Integer
  deriving (Eq, Show)

-- All diagnostic strings below are fixed literals, never input fragments.
-- Offsets identify the next/offending zero-based Unicode input character;
-- unexpected EOF has offset equal to the consumed input length.
data Counts = Counts
  { tokenCount :: !Integer
  , nodeCount :: !Integer
  , decodedCount :: !Integer
  }

-- Frames retain only the parent's pending value and reversed completed
-- elements/fields. Object field heads supply the last decoded key.
data Frame
  = ArrayPending !Integer ![JVal]
  | ObjectPending !Integer ![(String, JVal)] String

rawBound, tokenBound, nodeBound, depthBound, widthBound :: Integer
rawBound = 16777216
tokenBound = 8388608
nodeBound = 2097152
depthBound = 512
widthBound = 32768

keyBound, stringBound, decodedBound :: Integer
keyBound = 64
stringBound = 65536
decodedBound = 16777216

-- | Raw length is checked FIRST, using at most bound+1 input characters.
-- Thereafter syntax and local limits are checked left to right. Punctuation,
-- whole strings (including keys), numbers and booleans each count as tokens;
-- every JSON value, including a container, counts as one value node.
decodeBootCanonical :: String -> Either BootDecodeFailure JVal
decodeBootCanonical input = do
  rawLength 0 input
  value 0 [] (Counts 0 0 0) 0 input
  where
    rawLength :: Integer -> String -> Either BootDecodeFailure ()
    rawLength _ [] = Right ()
    rawLength !count (_ : rest)
      | count == rawBound = Left
          (BootLimit count "raw_characters" (count + 1) rawBound)
      | otherwise = rawLength (count + 1) rest

malformed :: Integer -> String -> Either BootDecodeFailure a
malformed offset reason = Left (BootMalformed offset reason)

bounded :: Integer -> String -> Integer -> Integer
  -> Either BootDecodeFailure Integer
bounded offset name !observed !bound
  | observed > bound = Left (BootLimit offset name observed bound)
  | otherwise = Right observed

token :: Integer -> Counts -> Either BootDecodeFailure Counts
token offset out = do
  count <- bounded offset "tokens" (tokenCount out + 1) tokenBound
  pure (out {tokenCount = count})

node :: Integer -> Counts -> Either BootDecodeFailure Counts
node offset out = do
  count <- bounded offset "value_nodes" (nodeCount out + 1) nodeBound
  pure (out {nodeCount = count})

scalar :: Char -> Bool
scalar ch = let code = ord ch in
  code < 0xd800 || code > 0xdfff && code <= 0x10ffff

asciiDigit :: Char -> Bool
asciiDigit ch = ch >= '0' && ch <= '9'

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Token-head probes below are direct comparisons, never 'elem'
-- over a literal alphabet: the old @ch `elem` "[{\"tf"@ spelling
-- scanned the alphabet per value. Verdicts and offsets are
-- unchanged.
valueStart :: Char -> Bool
valueStart ch =
  ch == '[' || ch == '{' || ch == '"' || ch == 't' || ch == 'f'
  || asciiDigit ch

value :: Integer -> [Frame] -> Counts -> Integer -> String
  -> Either BootDecodeFailure JVal
value !depth frames !out !offset input = case input of
  [] -> malformed offset "expected a value"
  ch : rest -> case ch of
    '[' -> open True rest
    '{' -> open False rest
    '"' -> do
      counted <- node offset out >>= token offset
      (text, next, after, suffix) <- string False counted (offset + 1) rest
      accept depth frames next after suffix (JStr text)
    't' -> atom "true" (JBool True)
    'f' -> atom "false" (JBool False)
    _ | asciiDigit ch -> do
          counted <- node offset out >>= token offset
          (digits, after, suffix) <- number offset input
          accept depth frames counted after suffix (JNum digits)
      | otherwise -> malformed offset "expected a canonical value"
  where
    open array rest = do
      counted <- node offset out >>= token offset
      nextDepth <- bounded offset "container_depth" (depth + 1) depthBound
      if array
        then arrayStart nextDepth frames counted (offset + 1) rest
        else objectStart nextDepth frames counted (offset + 1) rest
    atom spelling result = do
      counted <- node offset out >>= token offset
      (after, suffix) <- keyword offset spelling input
      accept depth frames counted after suffix result

-- Delivery always tail-calls the parent's next phase. No call stack is kept
-- for a container's members or nested values.
accept :: Integer -> [Frame] -> Counts -> Integer -> String -> JVal
  -> Either BootDecodeFailure JVal
accept !depth frames !out !offset input result = case frames of
  [] -> case input of
    [] -> Right result
    _ -> malformed offset "trailing input after canonical value"
  ArrayPending count values : outer ->
    arrayAfter depth outer count (result : values) out offset input
  ObjectPending count fields key : outer ->
    objectAfter depth outer count ((key, result) : fields) out offset input

arrayStart :: Integer -> [Frame] -> Counts -> Integer -> String
  -> Either BootDecodeFailure JVal
arrayStart depth frames out offset input = case input of
  ']' : rest -> closeArray depth frames [] out offset rest
  _ -> arrayElement depth frames 0 [] out offset input

arrayElement :: Integer -> [Frame] -> Integer -> [JVal] -> Counts
  -> Integer -> String -> Either BootDecodeFailure JVal
arrayElement depth frames count values out offset input = case input of
  ch : _ | valueStart ch -> do
    nextCount <- bounded offset "container_width" (count + 1) widthBound
    value depth (ArrayPending nextCount values : frames) out offset input
  _ -> malformed offset "expected array value"

arrayAfter :: Integer -> [Frame] -> Integer -> [JVal] -> Counts
  -> Integer -> String -> Either BootDecodeFailure JVal
arrayAfter depth frames count values out offset input = case input of
  ']' : rest -> closeArray depth frames values out offset rest
  ',' : rest -> do
    next <- token offset out
    arrayElement depth frames count values next (offset + 1) rest
  _ -> malformed offset "expected array comma or closing bracket"

closeArray :: Integer -> [Frame] -> [JVal] -> Counts -> Integer -> String
  -> Either BootDecodeFailure JVal
closeArray depth frames values out offset rest = do
  next <- token offset out
  let !ordered = reverse values
  accept (depth - 1) frames next (offset + 1) rest (JArr ordered)

objectStart :: Integer -> [Frame] -> Counts -> Integer -> String
  -> Either BootDecodeFailure JVal
objectStart depth frames out offset input = case input of
  '}' : rest -> closeObject depth frames [] out offset rest
  _ -> objectMember depth frames 0 [] out offset input

objectMember :: Integer -> [Frame] -> Integer -> [(String, JVal)] -> Counts
  -> Integer -> String -> Either BootDecodeFailure JVal
objectMember depth frames count fields out offset input = case input of
  '"' : rest -> do
    nextCount <- bounded offset "container_width" (count + 1) widthBound
    counted <- token offset out
    (key, next, after, suffix) <- string True counted (offset + 1) rest
    case fields of
      (previous, _) : _ | previous >= key ->
        malformed offset "object keys must be strictly increasing"
      _ -> case suffix of
        ':' : remaining -> do
          colon <- token after next
          value depth (ObjectPending nextCount fields key : frames)
            colon (after + 1) remaining
        _ -> malformed after "expected object colon"
  _ -> malformed offset "expected object string key"

objectAfter :: Integer -> [Frame] -> Integer -> [(String, JVal)] -> Counts
  -> Integer -> String -> Either BootDecodeFailure JVal
objectAfter depth frames count fields out offset input = case input of
  '}' : rest -> closeObject depth frames fields out offset rest
  ',' : rest -> do
    next <- token offset out
    objectMember depth frames count fields next (offset + 1) rest
  _ -> malformed offset "expected object comma or closing brace"

closeObject :: Integer -> [Frame] -> [(String, JVal)] -> Counts -> Integer
  -> String -> Either BootDecodeFailure JVal
closeObject depth frames fields out offset rest = do
  next <- token offset out
  let !ordered = reverse fields
  accept (depth - 1) frames next (offset + 1) rest (JObj ordered)

-- Only quote/backslash and lowercase u00xx CONTROL escapes are canonical.
-- All other Unicode scalars, including supplementary ones, occur literally.
-- String accumulators and both decoded-character counters are strict/bounded.
string :: Bool -> Counts -> Integer -> String
  -> Either BootDecodeFailure (String, Counts, Integer, String)
string key = go 0 []
  where
    localName = if key then "key_characters" else "value_string_characters"
    localBound = if key then keyBound else stringBound
    go :: Integer -> String -> Counts -> Integer -> String
      -> Either BootDecodeFailure (String, Counts, Integer, String)
    go !count !chars !out !offset input = case input of
      [] -> malformed offset "unterminated string"
      '"' : rest -> let !text = reverse chars
        in Right (text, out, offset + 1, rest)
      '\\' : rest -> case rest of
        '"' : suffix -> append count chars out offset '"' 2 suffix
        '\\' : suffix -> append count chars out offset '\\' 2 suffix
        'u' : '0' : '0' : a : b : suffix
          | a == '0' || a == '1', Just low <- lowerHex b ->
              append count chars out offset
                (chr ((ord a - ord '0') * 16 + low)) 6 suffix
        _ -> malformed offset "non-canonical string escape"
      ch : rest
        | not (scalar ch) -> malformed offset "non-scalar Unicode character"
        | ord ch < 32 -> malformed offset "raw control character in string"
        | otherwise -> append count chars out offset ch 1 rest
    append count chars out offset ch consumed rest = do
      nextCount <- bounded offset localName (count + 1) localBound
      total <- bounded offset "total_decoded_characters"
        (decodedCount out + 1) decodedBound
      go nextCount (ch : chars) (out {decodedCount = total})
        (offset + consumed) rest

lowerHex :: Char -> Maybe Int
lowerHex ch
  | ch >= '0' && ch <= '9' = Just (ord ch - ord '0')
  | ch >= 'a' && ch <= 'f' = Just (ord ch - ord 'a' + 10)
  | otherwise = Nothing

keyword :: Integer -> String -> String
  -> Either BootDecodeFailure (Integer, String)
keyword !offset [] rest = Right (offset, rest)
keyword !offset (expected : more) input = case input of
  ch : rest | ch == expected -> keyword (offset + 1) more rest
  _ -> malformed offset "invalid canonical boolean"

number :: Integer -> String -> Either BootDecodeFailure (String, Integer, String)
number offset ('0' : rest) = case rest of
  ch : _ | asciiDigit ch -> malformed (offset + 1) "leading zero in natural"
  _ -> Right ("0", offset + 1, rest)
number offset input = go 0 [] offset input
  where
    go :: Integer -> String -> Integer -> String
      -> Either BootDecodeFailure (String, Integer, String)
    go !magnitude digits !after remaining = case remaining of
      ch : rest | asciiDigit ch ->
        let !next = magnitude * 10 + toInteger (ord ch - ord '0')
        in if next > 2147483647
          then malformed after "natural must be below 2^31"
          else go next (ch : digits) (after + 1) rest
      _ -> Right (reverse digits, after, remaining)
