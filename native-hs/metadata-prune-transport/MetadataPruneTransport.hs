{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded canonical-JSON transport for the existing pure metadata pruner.
-- This module contains no ZIP, hashing, filesystem, process, or Java code.
module MetadataPruneTransport
  ( planMetadataTransport
  , TransportOuter
  , TransportParsed
  , TransportPlanned
  , decodeTransportOuter
  , decodeTransportInner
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
import Data.List (foldl')
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataReachability (reachableKeys, rootKeys)
import MetadataPrunePlan
  ( PruneCounts (..), PrunePlan (..), planMetadataPrune )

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
-- Fields intentionally retain the same parsed values passed between the
-- original sequential stages; the timing path does not rerun the planner.
data TransportOuter = TransportOuter
  String String (Maybe JVal) Integer

data TransportParsed = TransportParsed
  String [String] JVal [JVal] Integer

data TransportPlanned = TransportPlanned
  String [String] PrunePlan Integer

decodeTransportOuter :: BS.ByteString -> Either String TransportOuter
decodeTransportOuter raw = do
  validateTransportFileSize (toInteger (BS.length raw))
  outerText <- either (Left . ("export is not strict UTF-8: " ++) . show) Right
    (Encoding.decodeUtf8' raw)
  export <- parseCanonical (Text.unpack outerText)
  exportFields <- exactObject "export" export
    ["entry", "format", "links", "program_sha256", "version"]
  requireText "export format" "ghc-jvm-metadata-prune-export"
    (lookup "format" exportFields)
  requireVersion "export" (lookup "version" exportFields)
  programSha <- shaField "export program_sha256" (lookup "program_sha256" exportFields)
  entryText <- textField "export entry" (lookup "entry" exportFields)
  entrySize <- utf8Size entryText
  validateDecodedDocumentSizes [entrySize]
  pure (TransportOuter programSha entryText (lookup "links" exportFields) entrySize)

decodeTransportInner :: TransportOuter -> Either String TransportParsed
decodeTransportInner (TransportOuter programSha entryText rawLinksValue entrySize) = do
  -- Keep entry validation before link-array validation, as in the original
  -- sequential implementation.
  entry <- parseInner "entry.json" entryText
  validateExecutableEntry entry
  rawLinks <- arrayField "export links" rawLinksValue
  validateLinkDocumentCount (toInteger (length rawLinks))
  (paths, links, docSizes) <- parseLinks rawLinks
  validateDecodedDocumentSizes (entrySize : docSizes)
  ensureUniquePaths paths
  pure (TransportParsed programSha paths entry links (sum (entrySize : docSizes)))

planTransportReachability :: TransportParsed -> Either String TransportPlanned
planTransportReachability (TransportParsed programSha paths entry links documentBytes) = do
  planned <- either (Left . ("metadata plan refused: " ++)) Right
    (planMetadataPrune entry links)
  unless (length paths == length (prunedLinks planned))
    (Left "metadata planner changed link coverage")
  pure (TransportPlanned programSha paths planned documentBytes)

renderTransportPlan :: TransportPlanned -> Either String BS.ByteString
renderTransportPlan (TransportPlanned programSha paths planned _documentBytes) = do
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

-- | Force each stage's already-computed result for opt-in phase timing. The
-- default pure API does not call these traversals. Returning an Integer makes
-- the complete traversal observable to 'evaluate' in the CLI.
forceTransportOuter :: Either String TransportOuter -> Integer
forceTransportOuter result = case result of
  Left why -> forceString why
  Right (TransportOuter programSha entryText rawLinks entrySize) ->
    forceString programSha + forceString entryText + maybe 0 forceJVal rawLinks + entrySize

forceTransportParsed :: Either String TransportParsed -> Integer
forceTransportParsed result = case result of
  Left why -> forceString why
  Right (TransportParsed programSha paths _entry _links documentBytes) ->
    forceString programSha + forceStrings paths + documentBytes

forceTransportPlanned :: Either String TransportPlanned -> Integer
forceTransportPlanned result = case result of
  Left why -> forceString why
  Right (TransportPlanned _programSha paths planned documentBytes) ->
    forceStrings paths + forceLinkSpine (prunedLinks planned)
      + forceCounts (pruneCounts planned)
      + forceStrings (rootKeys (planReachability planned))
      + forceStrings (reachableKeys (planReachability planned))
      + documentBytes

forceTransportBytes :: Either String BS.ByteString -> Integer
forceTransportBytes result = case result of
  Left why -> forceString why
  Right bytes -> toInteger (BS.length bytes)

forceCounts :: PruneCounts -> Integer
forceCounts counts = moduleCount counts + originalBindings counts
  + keptBindings counts + originalStaticDefs counts + keptStaticDefs counts

forceLinkSpine :: [JVal] -> Integer
forceLinkSpine [] = 0
forceLinkSpine (value : rest) = forceConstructor value + forceLinkSpine rest
  where
    forceConstructor (JObj _) = 1
    forceConstructor (JArr _) = 1
    forceConstructor (JStr _) = 1
    forceConstructor (JNum _) = 1
    forceConstructor (JBool _) = 1

forceJVals :: [JVal] -> Integer
forceJVals = foldl' (\total value -> total + forceJVal value) 0

forceJVal :: JVal -> Integer
forceJVal value = case value of
  JObj fields -> foldl' (\total (key, item) -> total + forceString key + forceJVal item) 0 fields
  JArr values -> forceJVals values
  JStr text -> forceString text
  JNum number -> toInteger number
  JBool boolean -> if boolean then 1 else 0

forceStrings :: [String] -> Integer
forceStrings = foldl' (\total value -> total + forceString value) 0

forceString :: String -> Integer
forceString = foldl' (\total character -> total + toInteger (ord character)) 0

parseLinks :: [JVal] -> Either String ([String], [JVal], [Integer])
parseLinks values = do
  (paths, docs, sizes) <- foldM add ([], [], []) values
  pure (reverse paths, reverse docs, reverse sizes)
  where
    add (paths, docs, sizes) value = do
      fields <- exactObject "export link" value ["metadata", "path"]
      path <- textField "export link path" (lookup "path" fields)
      unless (safeLinkPath path) (Left "export link path is unsafe or not a .link.json name")
      metadataText <- textField "export link metadata" (lookup "metadata" fields)
      size <- utf8Size metadataText
      whenSizeExceeded size
      metadata <- parseInner ("link " ++ path) metadataText
      pure (path : paths, metadata : docs, size : sizes)
    whenSizeExceeded size =
      unless (size <= decodedDocumentCap) (Left "canonical link document exceeds 32 MiB")

renderLink :: String -> JVal -> Either String (JVal, Integer)
renderLink path metadata = do
  size <- canonicalSize metadata
  unless (size <= decodedDocumentCap) (Left "filtered canonical link exceeds 32 MiB")
  pure (JObj [("metadata", JStr (renderCanonical metadata)), ("path", JStr path)], size)

parseInner :: String -> String -> Either String JVal
parseInner what text = do
  value <- either (Left . ((what ++ ": ") ++)) Right (parseCanonical text)
  unless (renderCanonical value == text)
    (Left (what ++ ": canonical round trip changed document"))
  pure value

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

requireText :: String -> String -> Maybe JVal -> Either String ()
requireText _what expected (Just (JStr actual))
  | actual == expected = Right ()
requireText what _ _ = Left (what ++ ": unexpected or missing value")

requireVersion :: String -> Maybe JVal -> Either String ()
requireVersion _ (Just (JNum 1)) = Right ()
requireVersion what _ = Left (what ++ ": version must be numeric 1")

shaField :: String -> Maybe JVal -> Either String String
shaField _what (Just (JStr value))
  | length value == 64 && all lowerHex value = Right value
  where
    lowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
shaField what _ = Left (what ++ ": expected 64 lowercase hexadecimal characters")

textField :: String -> Maybe JVal -> Either String String
textField _ (Just (JStr value)) = Right value
textField what _ = Left (what ++ ": expected a string")

arrayField :: String -> Maybe JVal -> Either String [JVal]
arrayField _ (Just (JArr values)) = Right values
arrayField what _ = Left (what ++ ": expected an array")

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
