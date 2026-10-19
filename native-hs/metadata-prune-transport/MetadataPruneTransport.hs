{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded canonical-JSON transport for the existing pure metadata pruner.
-- This module contains no ZIP, hashing, filesystem, process, or Java code.
module MetadataPruneTransport
  ( planMetadataTransport
  , TransportOuter
  , TransportDocument
  , TransportParsed
  , TransportPlanned
  , decodeTransportOuter
  , decodeTransportInner
  , transportLinkValues
  , transportEntrySized
  , transportLinkSized
  , transportParseDocument
  , transportCheckRoundTrip
  , forceTransportDocument
  , transportValidateEntry
  , transportFinishInner
  , planTransportReachability
  , renderTransportPlan
  , forceTransportOuter
  , forceTransportParsed
  , forceTransportPlanned
  , forceTransportBytes
  , transportFileCap
  , decodedDocumentCap
  , decodedDocumentTotalCap
  , linkDocumentCap
  , validateTransportFileSize
  , validateDecodedDocumentSizes
  , validateLinkDocumentCount
  , renderU64Count
  ) where

import Control.Monad (foldM, unless, zipWithM)
import qualified Data.ByteString as BS
import Data.Char (ord)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPrunePlan
  ( PruneCounts (..), PrunePlan (..), planMetadataPrune )
import MetadataPruneEnvelope
  ( EnvelopeValue (..), decodeEnvelopeString, parseEnvelopeCanonical )

transportFileCap, decodedDocumentCap, decodedDocumentTotalCap, linkDocumentCap :: Integer
transportFileCap = 64 * 1024 * 1024
decodedDocumentCap = 32 * 1024 * 1024
decodedDocumentTotalCap = 64 * 1024 * 1024
linkDocumentCap = 4096

u64Maximum :: Integer
u64Maximum = 18446744073709551615

-- | Shared byte-count guards, exported so the focused checks exercise the
-- exact guards used by the transport API without allocating cap-sized files.
validateTransportFileSize :: Integer -> Either String ()
validateTransportFileSize size
  | size < 0 = Left "transport file has a negative byte count"
  | size > transportFileCap = Left "transport file exceeds 64 MiB"
  | otherwise = Right ()

validateDecodedDocumentSizes :: [Integer] -> Either String ()
validateDecodedDocumentSizes sizes = do
  _ <- foldM add 0 sizes
  pure ()
  where
    add !total size
      | size < 0 = Left "canonical document has a negative byte count"
      | size > decodedDocumentCap = Left "canonical document exceeds 32 MiB"
      | total > decodedDocumentTotalCap - size =
          Left "decoded entry and link documents exceed 64 MiB"
      | otherwise = Right (total + size)

validateLinkDocumentCount :: Integer -> Either String ()
validateLinkDocumentCount count
  | count < 0 = Left "link document count is negative"
  | count > linkDocumentCap = Left "link document count exceeds 4096"
  | otherwise = Right ()

-- | Convert a canonical V1 export into a canonical V1 plan. The supplied
-- program digest is echoed as an assertion only; it is never computed here.
planMetadataTransport :: BS.ByteString -> Either String BS.ByteString
planMetadataTransport raw = do
  outer <- decodeTransportOuter raw
  parsed <- decodeTransportInner outer
  planned <- planTransportReachability parsed
  renderTransportPlan planned

-- | Private typed boundaries shared by the pure API and opt-in CLI timers.
-- The outer value retains opaque payload lexemes until their original inner
-- decode point; timers split the same pure operations and never rerun planning.
data TransportOuter = TransportOuter
  String (Maybe EnvelopeValue) (Maybe EnvelopeValue)

-- | Keep the one original String conversion alive across parsing and the
-- canonical round-trip check. This mirrors the former single-pass decoder.
data TransportDocument = TransportDocument String JVal

data TransportParsed = TransportParsed
  String [String] JVal [JVal]

data TransportPlanned = TransportPlanned
  String [String] PrunePlan

decodeTransportOuter :: BS.ByteString -> Either String TransportOuter
decodeTransportOuter raw = do
  validateTransportFileSize (toInteger (BS.length raw))
  outerText <- either (Left . ("export is not strict UTF-8: " ++) . show) Right
    (Encoding.decodeUtf8' raw)
  export <- parseEnvelopeCanonical outerText
  exportFields <- exactEnvelopeObject "export" export
    ["entry", "format", "links", "program_sha256", "version"]
  requireEnvelopeText "export format" "ghc-jvm-metadata-prune-export"
    (lookup "format" exportFields)
  requireEnvelopeVersion "export" (lookup "version" exportFields)
  programSha <- envelopeShaField "export program_sha256" (lookup "program_sha256" exportFields)
  -- Keep the entry lexeme opaque until the first inner-document step. The
  -- composed public API still decodes/checks its size immediately after this
  -- complete outer/schema/SHA validation and before entry parsing or links.
  pure (TransportOuter programSha (lookup "entry" exportFields) (lookup "links" exportFields))

decodeTransportInner :: TransportOuter -> Either String TransportParsed
decodeTransportInner outer = do
  -- Keep entry validation before link-array validation, as in the original
  -- sequential implementation.
  (entryText, entrySize) <- transportEntrySized outer
  entryDocument <- transportParseDocument "entry.json" entryText
  entry <- transportCheckRoundTrip "entry.json" entryDocument
  transportValidateEntry entry
  rawLinks <- transportLinkValues outer
  (paths, links, docSizes) <- parseLinks rawLinks
  transportFinishInner outer entrySize paths entry links docSizes

transportLinkValues :: TransportOuter -> Either String [EnvelopeValue]
transportLinkValues (TransportOuter _ _ rawLinksValue) = do
  rawLinks <- envelopeArrayField "export links" rawLinksValue
  validateLinkDocumentCount (toInteger (length rawLinks))
  pure rawLinks

transportEntrySized :: TransportOuter -> Either String (Text.Text, Integer)
transportEntrySized (TransportOuter _ entrySource _) = do
  (text, size) <- transportDocumentText "export entry" entrySource
  validateDecodedDocumentSizes [size]
  pure (text, size)

transportLinkSized :: EnvelopeValue -> Either String (String, Text.Text, Integer)
transportLinkSized value = do
  (path, metadataSource) <- transportLinkSource value
  (text, size) <- transportDocumentText "export link metadata" metadataSource
  unless (size <= decodedDocumentCap)
    (Left "canonical link document exceeds 32 MiB")
  pure (path, text, size)

transportDocumentText :: String -> Maybe EnvelopeValue -> Either String (Text.Text, Integer)
transportDocumentText what source = do
  text <- envelopeTextField what source
  size <- utf8SizeText text
  pure (text, size)

transportParseDocument :: String -> Text.Text -> Either String TransportDocument
transportParseDocument what text = do
  let source = Text.unpack text
  value <- either (Left . ((what ++ ": ") ++)) Right (parseCanonical source)
  pure (TransportDocument source value)

transportCheckRoundTrip :: String -> TransportDocument -> Either String JVal
transportCheckRoundTrip what (TransportDocument source value) = do
  unless (renderCanonical value == source)
    (Left (what ++ ": canonical round trip changed document"))
  pure value

forceTransportDocument :: TransportDocument -> Integer
forceTransportDocument (TransportDocument _ value) = case value of
  JObj _ -> 0
  JArr _ -> 0
  JStr _ -> 0
  JNum _ -> 0
  JBool _ -> 0

transportValidateEntry :: JVal -> Either String ()
transportValidateEntry = validateExecutableEntry

transportLinkSource :: EnvelopeValue -> Either String (String, Maybe EnvelopeValue)
transportLinkSource value = do
  fields <- exactEnvelopeObject "export link" value ["metadata", "path"]
  pathText <- envelopeTextField "export link path" (lookup "path" fields)
  let path = Text.unpack pathText
  unless (safeLinkPath path) (Left "export link path is unsafe or not a .link.json name")
  pure (path, lookup "metadata" fields)

transportFinishInner
  :: TransportOuter -> Integer -> [String] -> JVal -> [JVal] -> [Integer]
  -> Either String TransportParsed
transportFinishInner (TransportOuter programSha _ _) entrySize paths entry links docSizes = do
  validateDecodedDocumentSizes (entrySize : docSizes)
  ensureUniquePaths paths
  pure (TransportParsed programSha paths entry links)

planTransportReachability :: TransportParsed -> Either String TransportPlanned
planTransportReachability (TransportParsed programSha paths entry links) = do
  planned <- either (Left . ("metadata plan refused: " ++)) Right
    (planMetadataPrune entry links)
  unless (length paths == length (prunedLinks planned))
    (Left "metadata planner changed link coverage")
  pure (TransportPlanned programSha paths planned)

renderTransportPlan :: TransportPlanned -> Either String BS.ByteString
renderTransportPlan (TransportPlanned programSha paths planned) = do
  renderedLinks <- zipWithM renderLink paths (prunedLinks planned)
  let outputLinks = map fst renderedLinks
      outputDocSizes = map snd renderedLinks
  validateDecodedDocumentSizes outputDocSizes
  counts <- countsValue (pruneCounts planned)
  let output = JObj
        [ ("counts", counts)
        , ("format", JStr "ghc-jvm-metadata-prune-plan")
        , ("links", JArr outputLinks)
        , ("program_sha256", JStr programSha)
        , ("version", JNum 1)
        ]
  outputSize <- canonicalSize output
  validateTransportFileSize outputSize
  let encoded = Encoding.encodeUtf8 (Text.pack (renderCanonical output))
  unless (toInteger (BS.length encoded) == outputSize)
    (Left "canonical plan byte-count mismatch")
  pure encoded

-- | Force only work needed to establish each stage boundary in the opt-in
-- path. Parsing/validation already traverses its inputs; do not walk their
-- decoded strings a second time. The default pure API calls none of these.
forceTransportOuter :: Either String TransportOuter -> ()
forceTransportOuter result = case result of
  Left why -> forceDiagnostic why `seq` ()
  Right _ -> ()

forceTransportParsed :: Either String TransportParsed -> ()
forceTransportParsed result = case result of
  Left why -> forceDiagnostic why `seq` ()
  Right _ -> ()

forceTransportPlanned :: Either String TransportPlanned -> Integer
forceTransportPlanned result = case result of
  Left why -> forceDiagnostic why
  -- The counts consume each binding/static filter result. The transformed
  -- link fields stay lazy and are materialized by canonical rendering.
  Right (TransportPlanned _programSha _paths planned) -> forceCounts (pruneCounts planned)

forceTransportBytes :: Either String BS.ByteString -> Integer
forceTransportBytes result = case result of
  Left why -> forceDiagnostic why
  Right bytes -> toInteger (BS.length bytes)

forceDiagnostic :: String -> Integer
forceDiagnostic = toInteger . length

forceCounts :: PruneCounts -> Integer
forceCounts counts = moduleCount counts + originalBindings counts
  + keptBindings counts + originalStaticDefs counts + keptStaticDefs counts

parseLinks :: [EnvelopeValue] -> Either String ([String], [JVal], [Integer])
parseLinks values = do
  (paths, docs, sizes) <- foldM add ([], [], []) values
  pure (reverse paths, reverse docs, reverse sizes)
  where
    add (paths, docs, sizes) value = do
      (path, metadataText, size) <- transportLinkSized value
      metadataDocument <- transportParseDocument ("link " ++ path) metadataText
      metadata <- transportCheckRoundTrip ("link " ++ path) metadataDocument
      pure (path : paths, metadata : docs, size : sizes)

renderLink :: String -> JVal -> Either String (JVal, Integer)
renderLink path metadata = do
  size <- canonicalSize metadata
  unless (size <= decodedDocumentCap) (Left "filtered canonical link exceeds 32 MiB")
  pure (JObj [("metadata", JStr (renderCanonical metadata)), ("path", JStr path)], size)

validateExecutableEntry :: JVal -> Either String ()
validateExecutableEntry value = do
  fields <- exactObject "entry.json" value
    ["declaring_module", "entry", "io", "schema"]
  unless (lookup "schema" fields == Just (JNum 1))
    (Left "entry.json: schema must be numeric 1")
  unless (lookup "io" fields == Just (JBool True))
    (Left "entry.json: io must be true")

exactObject :: String -> JVal -> [String] -> Either String [(String, JVal)]
exactObject what (JObj fields) expected
  | length fields == length expected && Set.fromList (map fst fields) == Set.fromList expected =
      Right fields
  | otherwise = Left (what ++ ": object keys do not match the V1 schema")
exactObject what _ _ = Left (what ++ ": expected an object")

exactEnvelopeObject :: String -> EnvelopeValue -> [String] -> Either String [(Text.Text, EnvelopeValue)]
exactEnvelopeObject what (EnvelopeObject fields) expected
  | length fields == length expected
      && Set.fromList (map fst fields) == Set.fromList (map Text.pack expected) =
      Right fields
  | otherwise = Left (what ++ ": object keys do not match the V1 schema")
exactEnvelopeObject what _ _ = Left (what ++ ": expected an object")

requireEnvelopeText :: String -> String -> Maybe EnvelopeValue -> Either String ()
requireEnvelopeText what expected (Just (EnvelopeString raw)) = do
  actual <- decodeEnvelopeString raw
  unless (Text.unpack actual == expected) (Left (what ++ ": unexpected or missing value"))
requireEnvelopeText what _ _ = Left (what ++ ": unexpected or missing value")

requireEnvelopeVersion :: String -> Maybe EnvelopeValue -> Either String ()
requireEnvelopeVersion _ (Just (EnvelopeNumber 1)) = Right ()
requireEnvelopeVersion what _ = Left (what ++ ": version must be numeric 1")

envelopeShaField :: String -> Maybe EnvelopeValue -> Either String String
envelopeShaField what (Just (EnvelopeString raw)) = do
  text <- decodeEnvelopeString raw
  if Text.length text == 64 && Text.all lowerHex text
    then Right (Text.unpack text)
    else invalid
  where
    lowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
    invalid = Left (what ++ ": expected 64 lowercase hexadecimal characters")
envelopeShaField what _ = Left (what ++ ": expected 64 lowercase hexadecimal characters")

envelopeTextField :: String -> Maybe EnvelopeValue -> Either String Text.Text
envelopeTextField _ (Just (EnvelopeString raw)) = decodeEnvelopeString raw
envelopeTextField what _ = Left (what ++ ": expected a string")

envelopeArrayField :: String -> Maybe EnvelopeValue -> Either String [EnvelopeValue]
envelopeArrayField _ (Just (EnvelopeArray values)) = Right values
envelopeArrayField what _ = Left (what ++ ": expected an array")

safeLinkPath :: String -> Bool
safeLinkPath [] = False
safeLinkPath path@(first : _) = first /= '/' && '\\' `notElem` path
  && suffix ".link.json" path
  && all validPart (splitPath path)
  where
    validPart part = not (null part) && part /= "." && part /= ".."
    splitPath [] = [""]
    splitPath value = case break (== '/') value of
      (part, []) -> [part]
      (part, _ : rest) -> part : splitPath rest
    suffix ending value = reverse ending `prefixOf` reverse value
    prefixOf [] _ = True
    prefixOf _ [] = False
    prefixOf (a : as) (b : bs) = a == b && prefixOf as bs

ensureUniquePaths :: [String] -> Either String ()
ensureUniquePaths = go Set.empty
  where
    go _ [] = Right ()
    go seen (path : rest)
      | Set.member path seen = Left "export contains a duplicate link path"
      | otherwise = go (Set.insert path seen) rest

countsValue :: PruneCounts -> Either String JVal
countsValue counts = do
  modules <- countString "modules" (moduleCount counts)
  beforeBindings <- countString "original_bindings" (originalBindings counts)
  afterBindings <- countString "kept_bindings" (keptBindings counts)
  beforeStatics <- countString "original_static_defs" (originalStaticDefs counts)
  afterStatics <- countString "kept_static_defs" (keptStaticDefs counts)
  pure (JObj
    [ ("kept_bindings", JStr afterBindings)
    , ("kept_static_defs", JStr afterStatics)
    , ("modules", JStr modules)
    , ("original_bindings", JStr beforeBindings)
    , ("original_static_defs", JStr beforeStatics)
    ])

countString :: String -> Integer -> Either String String
countString what value = case renderU64Count value of
  Left _ -> Left (what ++ ": count outside unsigned 64-bit range")
  Right text -> Right text

-- | Canonical unsigned-decimal V1 counter formatter, without widening JNum.
renderU64Count :: Integer -> Either String String
renderU64Count value
  | value < 0 || value > u64Maximum = Left "count outside unsigned 64-bit range"
  | otherwise = Right (show value)

utf8Size :: String -> Either String Integer
utf8Size = foldM add 0
  where
    add total character
      | code >= 0xD800 && code <= 0xDFFF = Left "invalid Unicode surrogate in canonical JSON string"
      | code <= 0x7F = Right (total + 1)
      | code <= 0x7FF = Right (total + 2)
      | code <= 0xFFFF = Right (total + 3)
      | code <= 0x10FFFF = Right (total + 4)
      | otherwise = Left "invalid Unicode scalar in canonical JSON string"
      where code = ord character

utf8SizeText :: Text.Text -> Either String Integer
utf8SizeText = Text.foldl' add (Right 0)
  where
    add (Left problem) _ = Left problem
    add (Right !total) character =
      let code = ord character
          width
            | code >= 0xD800 && code <= 0xDFFF =
                Left "invalid Unicode surrogate in canonical JSON string"
            | code <= 0x7F = Right 1
            | code <= 0x7FF = Right 2
            | code <= 0xFFFF = Right 3
            | code <= 0x10FFFF = Right 4
            | otherwise = Left "invalid Unicode scalar in canonical JSON string"
       in case width of
            Left problem -> Left problem
            Right bytes -> let !next = total + bytes in Right next

canonicalSize :: JVal -> Either String Integer
canonicalSize (JBool True) = Right 4
canonicalSize (JBool False) = Right 5
canonicalSize (JNum value) = Right (toInteger (length (show value)))
canonicalSize (JStr value) = (+ 2) <$> foldM addChar 0 value
  where
    addChar total character = case character of
      '"' -> Right (total + 2)
      '\\' -> Right (total + 2)
      _ | ord character < 0x20 -> Right (total + 6)
        | otherwise -> (+ total) <$> utf8Size [character]
canonicalSize (JArr values) = do
  sizes <- mapM canonicalSize values
  pure (2 + sum sizes + max 0 (toInteger (length values) - 1))
canonicalSize (JObj fields) = do
  sizes <- mapM pairSize fields
  pure (2 + sum sizes + max 0 (toInteger (length fields) - 1))
  where
    pairSize (key, value) = do
      keySize <- canonicalSize (JStr key)
      valueSize <- canonicalSize value
      pure (keySize + 1 + valueSize)
