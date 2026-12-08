{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Compact canonical-JSON syntax for the outer metadata transport only.
-- String values retain their escaped Text lexemes until a schema field needs
-- decoding; this avoids unpacking the complete transport into String values.
module MetadataPruneEnvelope
  ( EnvelopeValue (..)
  , parseEnvelopeCanonical
  , decodeEnvelopeString
  ) where

import Data.Char (chr, isDigit, ord)
import qualified Data.Text as Text
import Data.Text (Text)
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder

data EnvelopeValue
  = EnvelopeObject [(Text, EnvelopeValue)]
  | EnvelopeArray [EnvelopeValue]
  | EnvelopeString Text -- escaped contents, without the surrounding quotes
  | EnvelopeNumber Int
  | EnvelopeBoolean Bool
  deriving (Eq, Show)

data Cursor = Cursor !Text !Int

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Refusal diagnostics used to chain @(++)@ segments per site (one
-- intermediate per field). The B3 shape below renders each refusal
-- through a single 'ShowS' difference-list composition applied once
-- to @""@: byte-identical messages, one materialization each. The
-- hot decode loop itself was already a single-pass bounded-flush
-- builder and is unchanged.
parseEnvelopeCanonical :: Text -> Either String EnvelopeValue
parseEnvelopeCanonical input = case Text.uncons input of
  Just ('\xFEFF', _) -> Left "V1.1: byte-order mark"
  _ -> do
    (value, Cursor rest offset) <- parseValue (Cursor input 0) 0
    case Text.uncons rest of
      Nothing -> Right value
      Just _ -> Left (showString "V1.1: trailing input at offset " . shows offset $ "")

parseValue :: Cursor -> Int -> Either String (EnvelopeValue, Cursor)
parseValue cursor depth = case nextChar cursor of
  Nothing -> Left "V1.1: unexpected end of input"
  Just ('{', afterOpen) -> parseObject afterOpen depth
  Just ('[', afterOpen) -> parseArray afterOpen depth
  Just ('"', _) -> do
    (value, afterString) <- parseString cursor
    pure (EnvelopeString value, afterString)
  Just ('t', _) -> parseKeyword "true" (EnvelopeBoolean True) cursor
  Just ('f', _) -> parseKeyword "false" (EnvelopeBoolean False) cursor
  Just (character, _)
    | isDigit character -> parseNumber cursor
    | otherwise -> Left (showString "V1.1: unexpected character '" . showChar character . showString "'" $ "")

parseKeyword :: Text -> EnvelopeValue -> Cursor -> Either String (EnvelopeValue, Cursor)
parseKeyword keyword value (Cursor input offset)
  | keyword `Text.isPrefixOf` input =
      Right (value, Cursor (Text.drop (Text.length keyword) input) (offset + Text.length keyword))
  | otherwise = case Text.uncons input of
      Nothing -> Left "V1.1: unexpected end of input"
      Just (character, _) -> Left (showString "V1.1: unexpected character '" . showChar character . showString "'" $ "")

parseNumber :: Cursor -> Either String (EnvelopeValue, Cursor)
parseNumber (Cursor input offset) =
  let digits = Text.takeWhile isDigit input
      digitCount = Text.length digits
      rest = Text.drop digitCount input
  in if Text.null digits
       then Left "V1.1: invalid number"
       else if digitCount > 1 && "0" `Text.isPrefixOf` digits
         then Left "V1.1: leading zero"
         else case Text.uncons rest of
           Just ('.', _) -> Left "V1.1: fraction or exponent"
           Just ('e', _) -> Left "V1.1: fraction or exponent"
           Just ('E', _) -> Left "V1.1: fraction or exponent"
           _ | digitCount > 10 -> Left "V1.1: number out of range"
             | otherwise ->
                 let number = accumulate 0 digits
                 in if number >= 2 ^ (31 :: Integer)
                      then Left "V1.1: number out of range"
                      else Right (EnvelopeNumber (fromInteger number), Cursor rest (offset + digitCount))
  where
    -- Total: explicit strict tail recursion over digits (no bare 'foldl'').
    accumulate !total rest = case Text.uncons rest of
      Nothing -> total
      Just (character, after) ->
        accumulate (total * 10 + toInteger (ord character - ord '0')) after

parseString :: Cursor -> Either String (Text, Cursor)
parseString cursor = case nextChar cursor of
  Just ('"', afterQuote@(Cursor startText startOffset)) -> scan startText startOffset afterQuote
  _ -> Left "V1.1: expected a key"
  where
    scan startText startOffset current@(Cursor _ offset) = case nextChar current of
      Nothing -> Left "V1.1: unterminated string"
      Just ('"', afterQuote) ->
        Right (Text.take (offset - startOffset) startText, afterQuote)
      Just (character, _) | character < '\x20' ->
        Left "V1.1: raw control character in string"
      Just ('\\', afterSlash) -> do
        (_, remaining, consumed) <- parseEscapedText (cursorText afterSlash)
        let Cursor _ slashOffset = afterSlash
        scan startText startOffset (Cursor remaining (slashOffset + consumed))
      Just (_, afterCharacter) -> scan startText startOffset afterCharacter

parseEscapedText :: Text -> Either String (Char, Text, Int)
parseEscapedText input = case Text.uncons input of
  Nothing -> Left "V1.1: unterminated escape"
  Just ('"', rest) -> Right ('"', rest, 1)
  Just ('\\', rest) -> Right ('\\', rest, 1)
  Just ('u', rest) -> do
    (character, remaining) <- parseUnicodeText rest
    Right (character, remaining, 5)
  Just (character, _) ->
    Left (showString "V1.1: non-canonical escape \\" . showChar character $ "")

parseUnicodeText :: Text -> Either String (Char, Text)
parseUnicodeText input = case Text.uncons input of
  Just (h1, r1) -> case Text.uncons r1 of
    Just (h2, r2) -> case Text.uncons r2 of
      Just (h3, r3) -> case Text.uncons r3 of
        Just (h4, rest)
          | h1 == '0' && h2 == '0' && isLowerHex h3 && isLowerHex h4 ->
              let code = hexVal h3 * 16 + hexVal h4
              in if code < 0x20
                   then Right (chr code, rest)
                   else Left "V1.1: escaped a character that is not a control character"
          | otherwise ->
              Left "V1.1: only \\u00xx escapes of control characters are canonical"
        Nothing -> unicodeError
      Nothing -> unicodeError
    Nothing -> unicodeError
  Nothing -> unicodeError
  where
    unicodeError = Left "V1.1: only \\u00xx escapes of control characters are canonical"

parseObject :: Cursor -> Int -> Either String (EnvelopeValue, Cursor)
parseObject cursor depth
  | depth + 1 > 128 =
      Left "V1.1: nesting deeper than 128"
  | otherwise = case nextChar cursor of
      Just ('}', afterClose) -> Right (EnvelopeObject [], afterClose)
      _ -> parseMembers cursor Nothing []
  where
    parseMembers input previous reversed = do
      (rawKey, afterKey) <- parseString input
      key <- decodeEnvelopeString rawKey
      case previous of
        Just prior | prior >= key ->
          if prior == key
            then Left (showString "V1.1: duplicate key \"" . showString (Text.unpack key) . showString "\"" $ "")
            else Left (showString "V1.1: keys not sorted at \"" . showString (Text.unpack key) . showString "\"" $ "")
        _ -> pure ()
      afterColon <- expectColon afterKey
      (value, afterValue) <- parseValue afterColon (depth + 1)
      case nextChar afterValue of
        Just (',', afterComma) -> parseMembers afterComma (Just key) ((key, value) : reversed)
        Just ('}', afterClose) ->
          Right (EnvelopeObject (reverse ((key, value) : reversed)), afterClose)
        _ -> Left "V1.1: expected ',' or '}'"

parseArray :: Cursor -> Int -> Either String (EnvelopeValue, Cursor)
parseArray cursor depth
  | depth + 1 > 128 =
      Left "V1.1: nesting deeper than 128"
  | otherwise = case nextChar cursor of
      Just (']', afterClose) -> Right (EnvelopeArray [], afterClose)
      _ -> parseItems cursor []
  where
    parseItems input reversed = do
      (value, afterValue) <- parseValue input (depth + 1)
      case nextChar afterValue of
        Just (',', afterComma) -> parseItems afterComma (value : reversed)
        Just (']', afterClose) ->
          Right (EnvelopeArray (reverse (value : reversed)), afterClose)
        _ -> Left "V1.1: expected ',' or ']'"

expectColon :: Cursor -> Either String Cursor
expectColon cursor = case nextChar cursor of
  Just (':', afterColon) -> Right afterColon
  Nothing -> Left "V1.1: unexpected end of input (expected ':')"
  _ -> Left "V1.1: expected ':'"

nextChar :: Cursor -> Maybe (Char, Cursor)
nextChar (Cursor input offset) = do
  (character, rest) <- Text.uncons input
  pure (character, Cursor rest (offset + 1))

cursorText :: Cursor -> Text
cursorText (Cursor input _) = input

isLowerHex :: Char -> Bool
isLowerHex character = isDigit character || (character >= 'a' && character <= 'f')

hexVal :: Char -> Int
hexVal character
  | isDigit character = ord character - ord '0'
  | otherwise = ord character - ord 'a' + 10

-- | Decode one already-validated outer JSON string lexeme into compact Text.
-- Runs of ordinary text are appended as Text slices; only escape sequences
-- add builder characters, avoiding a per-character String/Text intermediate.
-- The builder is frozen into a segment every 'decodeFlushEvery' escapes, so a
-- single multi-megabyte lexeme never accumulates a per-escape builder tree
-- for the whole document: each frozen segment is copied exactly once, the
-- live tree stays bounded by the flush interval, and the scan, escape
-- resolution and diagnostics are unchanged (same code path, same errors).
-- Flushes happen only immediately after a complete escape, so no escape is
-- ever split across segments. Explicitly copy the concatenated result:
-- singleton concatenation may otherwise retain the original Text slice.
decodeEnvelopeString :: Text -> Either String Text
decodeEnvelopeString encoded = decode encoded mempty 0 []
  where
    decodeFlushEvery :: Int
    decodeFlushEvery = 1024
    decode input builder count acc =
      let (ordinary, escaped) = Text.breakOn "\\" input
          nextBuilder = builder <> Builder.fromText ordinary
      in case Text.uncons escaped of
           Nothing ->
             let !finalPiece = LazyText.toStrict (Builder.toLazyText nextBuilder)
             in Right (Text.copy (Text.concat (reverse (finalPiece : acc))))
           Just ('\\', afterSlash) -> do
             (character, rest, _) <- parseEscapedText afterSlash
             let nextBuilder' = nextBuilder <> Builder.singleton character
                 nextCount = count + 1
             if nextCount >= decodeFlushEvery
               then let !frozenPiece = LazyText.toStrict (Builder.toLazyText nextBuilder')
                    in decode rest mempty 0 (frozenPiece : acc)
               else decode rest nextBuilder' nextCount acc
           Just _ -> Left "V1.1: invalid escaped string"
