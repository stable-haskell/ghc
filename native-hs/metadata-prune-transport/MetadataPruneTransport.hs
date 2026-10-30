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
  , checkCompactRoundTrip
  , validateCompactEntry
  , transportFinishInner
  , planTransportReachability
  , renderTransportPlan
  , slimLinkForIndex
  , slimCompactForIndex
  , renderLinkBytes
  , assemblePlan
  , indexPass
  , renderPass
  , renderCompactPhase
  , programShaOf
  , ensureUniquePaths
  , forceStringDeep
  , forceJValDeep
  , forceCompactDeep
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
import qualified Data.Text.Lazy as LazyText
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPruneCompact
  ( CompactValue (..), analyzeCompactLinks, compactReachableKeys
  , filterCompactLinks, parseCompactDocument, renderCompactLazy
  , renderCompactLink )
import MetadataPrunePlan
  ( PruneCounts (..), PrunePlan (..), addCounts, filterPrunedLinks
  , planMetadataPrune )
import MetadataReachability (Reachability (..), forceKeyStrings)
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
  -- Same staged order as decodeTransportInner: entry size, parse,
  -- round-trip and validation precede every link, and per-link
  -- size/parse/round-trip errors precede the total-size and
  -- duplicate-path checks.
  (entryText, entrySize) <- transportEntrySized outer
  -- Own the small entry text before any link parsing: every later stage
  -- references only this copy, never the outer buffer.
  let !entryOwned = Text.copy entryText
  entryParsed <- parseCompactDocument "entry.json" entryOwned
  entry <- checkCompactRoundTrip "entry.json" entryOwned entryParsed
  validateCompactEntry entry
  rawLinks <- transportLinkValues outer
  let programSha = programShaOf outer
  -- Detach the small digest from the outer envelope now. The thunk above
  -- retains the whole outer value (and through it the baseline decoded
  -- text) until forced, which would pin it across both streaming passes.
  forceStringDeep programSha `seq` pure ()
  -- Single streaming pass: per-link size/parse/round-trip in archive
  -- order, retaining only reachability skeletons plus owned per-link
  -- copies. Neither the outer buffer nor its lexemes are referenced
  -- below, so the baseline decoded text is freed before reachability
  -- and rendering allocate.
  (paths, skeletons, copies, docSizes) <- indexPass rawLinks
  validateDecodedDocumentSizes (entrySize : docSizes)
  ensureUniquePaths paths
  reached <- either (Left . ("metadata plan refused: " ++)) Right
    (analyzeCompactLinks entry skeletons)
  let keys = compactReachableKeys reached
  -- Second pass: re-parse each owned copy, filter and render it, then
  -- drop it before the next link.
  renderCompactPhase programSha keys copies

-- | Entry validation on the compact entry value, mirroring
-- 'validateExecutableEntry' diagnostic-for-diagnostic.
validateCompactEntry :: CompactValue -> Either String ()
validateCompactEntry value = do
  fields <- exactCompactObject "entry.json" value
    ["declaring_module", "entry", "io", "schema"]
  unless (lookup "schema" fields == Just (CNum "1"))
    (Left "entry.json: schema must be numeric 1")
  unless (lookup "io" fields == Just (CBool True))
    (Left "entry.json: io must be true")

exactCompactObject :: String -> CompactValue -> [Text.Text] -> Either String [(Text.Text, CompactValue)]
exactCompactObject what (CObj fields) expected
  | length fields == length expected && Set.fromList (map fst fields) == Set.fromList expected =
      Right fields
  | otherwise = Left (what ++ ": object keys do not match the V1 schema")
exactCompactObject what _ _ = Left (what ++ ": expected an object")

-- | Round-trip check on a compact parse: the canonical rendering must
-- reproduce the decoded document exactly. The comparison consumes the
-- lazy rendering chunks incrementally against the expected text, so a
-- multi-megabyte document never materializes a second strict copy
-- (rendered bytes plus re-encoded input) on top of the retained per-link
-- copies; compared chunks are released as comparison proceeds. Comparing
-- texts decides the same equality as comparing their UTF-8 encodings, and
-- the refusal diagnostic is unchanged. The validated value is forced so
-- parse thunks never outlive their source text.
checkCompactRoundTrip :: String -> Text.Text -> CompactValue -> Either String CompactValue
checkCompactRoundTrip what text value = do
  unless (renderCompactLazy value == LazyText.fromStrict text)
    (Left (what ++ ": canonical round trip changed document"))
  pure (forceCompactDeep value `seq` value)

-- | Fully evaluate a compact value, including embedded 'Text' leaves,
-- so stage boundaries never retain parse thunks that close over source
-- text (and through it the decoded text and outer-transport lexemes).
forceCompactDeep :: CompactValue -> ()
forceCompactDeep value = case value of
  CNull -> ()
  CBool flag -> flag `seq` ()
  CNum digits -> forceCompactText digits
  CStr text -> forceCompactText text
  CArr values -> forceCompactValues values
  CObj fields -> forceCompactFields fields
  where
    forceCompactFields [] = ()
    forceCompactFields ((key, field) : rest) =
      forceCompactText key `seq` forceCompactDeep field `seq` forceCompactFields rest
    forceCompactValues [] = ()
    forceCompactValues (headValue : rest) =
      forceCompactDeep headValue `seq` forceCompactValues rest

-- | Touch every character so a retained leaf never pins a larger
-- builder or decoded buffer through an unevaluated thunk.
forceCompactText :: Text.Text -> ()
forceCompactText = Text.foldl' (\() _ -> ()) ()

-- | Second streaming pass over owned per-link copies: re-parse each
-- validated copy, filter it against the resolved reachable set, and
-- render it, dropping it before the next link is processed.
renderCompactPhase :: String -> Set.Set String -> [(String, Text.Text)] -> Either String BS.ByteString
renderCompactPhase programSha keys copies = do
  -- Demand the expected coverage before the fold: the input spine is then
  -- unreferenced afterwards, so processed prefixes stay collectable while
  -- the fold runs instead of being pinned by a post-fold traversal.
  let !expected = length copies
  (payloads, outputSizes, counts) <- foldM add ([], [], PruneCounts 0 0 0 0 0) copies
  unless (length payloads == expected)
    (Left "metadata planner changed link coverage")
  -- The fold prepends, so restore archive order (as parseLinks, indexPass
  -- and the legacy renderPass do) before assembling the plan document.
  assemblePlan programSha counts (reverse payloads) (reverse outputSizes)
  where
    add (!payloads, !sizes, !totals) (path, linkText) = do
      linkParsed <- parseCompactDocument ("link " ++ path) linkText
      full <- checkCompactRoundTrip ("link " ++ path) linkText linkParsed
      (filtered, counts) <- filterCompactLinks keys [full]
      case filtered of
        [kept] -> do
          (payload, outSize) <- renderCompactLink path kept
          let !totals' = addCounts totals counts
          pure (payload : payloads, outSize : sizes, totals')
        _ -> Left "metadata planner changed link coverage"

programShaOf :: TransportOuter -> String
programShaOf (TransportOuter programSha _ _) = programSha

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
  -- Evaluate the validated value completely before its source text is
  -- dropped: parsed values otherwise retain thunks that close over the
  -- source String (and through it the decoded text and outer-transport
  -- lexemes), pinning every already-validated document until a later stage
  -- happens to evaluate them.
  pure (forceJValDeep value `seq` value)

forceTransportDocument :: TransportDocument -> Integer
forceTransportDocument (TransportDocument _ value) = forceJValDeep value `seq` 0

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
  pure (forcePrunePlan planned `seq` TransportPlanned programSha paths planned)

renderTransportPlan :: TransportPlanned -> Either String BS.ByteString
renderTransportPlan (TransportPlanned programSha paths planned) = do
  renderedLinks <- zipWithM renderLinkBytes paths (prunedLinks planned)
  assemblePlan programSha (pruneCounts planned)
    (map fst renderedLinks) (map snd renderedLinks)

-- | Assemble the canonical plan document from already-rendered exact chunks.
-- Byte-identical to rendering the equivalent whole-document JVal: object keys
-- are emitted in canonical (sorted) order with the same separators, and the
-- only embedded dynamics (counts object, link objects, hex digest) are
-- themselves canonical renderings, so no escaping decision is reimplemented
-- here. Unlike whole-document rendering, neither the output JVal tree nor
-- the giant intermediate String is ever materialized.
assemblePlan :: String -> PruneCounts -> [BS.ByteString] -> [Integer] -> Either String BS.ByteString
assemblePlan programSha counts payloads outputSizes = do
  validateDecodedDocumentSizes outputSizes
  countsRendered <- countsValue counts
  let countsPayload = Encoding.encodeUtf8 (Text.pack (renderCanonical countsRendered))
      linksPayload = BS.intercalate "," payloads
      openCounts = encodeAscii "{\"counts\":"
      openLinks = encodeAscii ",\"format\":\"ghc-jvm-metadata-prune-plan\",\"links\":["
      openSha = encodeAscii "],\"program_sha256\":\""
      closePlan = encodeAscii "\",\"version\":1}"
      shaPayload = encodeAscii programSha
      pieces =
        [ openCounts, countsPayload, openLinks, linksPayload
        , openSha, shaPayload, closePlan
        ]
      total = sum (map (toInteger . BS.length) pieces)
      encoded = BS.concat pieces
  validateTransportFileSize total
  unless (toInteger (BS.length encoded) == total)
    (Left "canonical plan byte-count mismatch")
  pure encoded
  where
    encodeAscii = Encoding.encodeUtf8 . Text.pack

-- | Boundary forcing for the opt-in timed path. Outer/parsed boundaries stay
-- lazy by checked contract (they must not traverse already-validated
-- payloads); document/planned boundaries evaluate deeply so each timed phase
-- owns its work and releases its inputs. The default pure API forces each
-- validated document and the resolved plan internally as well.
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
  -- Counts, reachability keys and every filtered link field are materialized
  -- here, so the timed reachability/filter stage owns its work (and releases
  -- the reachability index maps) instead of deferring it into rendering.
  Right (TransportPlanned _programSha _paths planned) ->
    forcePrunePlan planned `seq` forceCounts (pruneCounts planned)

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

-- | Render one filtered link manifest to its exact canonical plan bytes.
-- The payload is encoded eagerly so the intermediate String never escapes
-- this step and each original/filtered value is freed link by link.
renderLinkBytes :: String -> JVal -> Either String (BS.ByteString, Integer)
renderLinkBytes path metadata = do
  (linkObject, size) <- renderLink path metadata
  let !payload = Encoding.encodeUtf8 (Text.pack (renderCanonical linkObject))
  pure (payload, size)

-- | First streaming pass: validate every link exactly as the legacy
-- decoder does (per-link size, parse and round-trip in archive order),
-- but retain only its compact reachability skeleton plus an owned copy
-- of its text. Paths and skeletons are evaluated eagerly so they never
-- pin the decoded text they were decoded from; the owned copies sever
-- the outer buffer, which the caller drops before reachability runs.
--
-- Measured mechanism (fixed 209-link 56,266,110-byte export): the escaped
-- Tuple lexeme at link187 carries 923,982 escapes (3,555,926 in the
-- 17 MB Types lexeme at link194; 9,229,566 escaped quotes in total), and the
-- previous decoder accumulated one builder node per escape for the whole
-- document, so the decode transient alone scaled with quote density on top
-- of the retained outer array plus owned copies. The bounded-flush decoder
-- in 'decodeEnvelopeString' keeps that tree bounded; this pass additionally
-- consumes the envelope spine strictly (processed lexemes are released link
-- by link) and no longer copies already-detached decoded texts. The compact
-- string parser shares the same flush bound, the round-trip check compares
-- lazy rendering chunks instead of a second strict copy, and each link's
-- projection is forced outside the accumulated payload so full validated
-- DOMs never outlive their iteration. Whether the full input now fits
-- 384 MiB is UNPROVEN until the corrected same-input measurement: this is
-- the tested hypothesis, not an established peak reduction. No JSON/plan/
-- root/CAF/BC semantics, caps, or accepted limits change; instrumentation
-- stays default-off.
indexPass :: [EnvelopeValue] -> Either String ([String], [CompactValue], [(String, Text.Text)], [Integer])
indexPass values = do
  stored <- foldM extract [] values
  buildIndex (reverse stored)
  where
    -- Decode-only extraction: never fails fast, so the build phase reports
    -- stored size-step errors in archive order exactly as the legacy
    -- interleaved pass did. The fold is strict in each stored triple and
    -- drops the envelope spine link by link, so processed lexemes are
    -- released as extraction proceeds instead of being pinned across a
    -- retained intermediate list. Every stored text is already a fresh
    -- detached array from 'decodeEnvelopeString', so no copy is needed here.
    extract acc rawLink =
      let triple = transportLinkSized rawLink
      -- Force outside the accumulated payload so each decoded copy is
      -- detached before it is retained, never as a thunk inside it.
      in case forceTriple triple of
           () -> pure (triple : acc)
    forceTriple
      :: Either String (String, Text.Text, Integer)
      -> ()
    forceTriple (Left why) = forceStringDeep why
    forceTriple (Right (path, linkText, size)) =
      forceStringDeep path `seq` forceLinkText linkText `seq` size `seq` ()
    forceLinkText :: Text.Text -> ()
    forceLinkText = Text.foldl' (\() _ -> ()) ()
    buildIndex
      :: [Either String (String, Text.Text, Integer)]
      -> Either String ([String], [CompactValue], [(String, Text.Text)], [Integer])
    buildIndex stored = do
      (paths, skeletons, copies, sizes) <- foldM add ([], [], [], []) stored
      pure (reverse paths, reverse skeletons, reverse copies, reverse sizes)
    add (!paths, !skeletons, !copies, !sizes) item = do
      (path, metadataText, size) <- item
      -- 'metadataText' is already detached and fully evaluated by the
      -- extraction fold; parse it directly without another copy.
      metadataParsed <- parseCompactDocument ("link " ++ path) metadataText
      metadata <- checkCompactRoundTrip ("link " ++ path) metadataText metadataParsed
      let skeleton = slimCompactForIndex metadata
      -- Force the projection before accumulating, outside the returned
      -- payload: forcing inside it would carry the full validated DOM's
      -- thunks into the next iteration's closure. After this case only
      -- the slim skeleton (sharing leaves with the retained copy, never
      -- the outer buffer) is live; 'metadata' is dead before the
      -- accumulator is built. The copy, path and size arrive fully
      -- evaluated from the extraction fold and are retained by design.
      -- Refusal order is unchanged: per-link size/parse/round-trip still
      -- precede total-size and duplicate-path checks.
      case forceCompactDeep skeleton of
        () -> pure (path : paths, skeleton : skeletons, (path, metadataText) : copies, size : sizes)

-- | Reachability skeleton of one validated compact link manifest.
-- Reachability only reads the module/format/version/rts_abi envelope,
-- binding identity, reference and kind fields, constructor identities,
-- and static-definition identity/argument references; every other field
-- is opaque payload that filtering re-reads from the owned copy during
-- the render pass. Non-object rows, non-array fields and absent keys
-- are preserved as-is, so every refusal raised while indexing matches
-- the unslimmed input exactly.
slimCompactForIndex :: CompactValue -> CompactValue
slimCompactForIndex (CObj fields) =
  CObj [(key, slimCompactTopField key value) | (key, value) <- fields, keepCompactTopField key]
slimCompactForIndex other = other

keepCompactTopField :: Text.Text -> Bool
keepCompactTopField key =
  key == "module" || key == "format" || key == "version"
    || key == "rts_abi" || key == "bindings"
    || key == "constructors" || key == "static_defs"

slimCompactTopField :: Text.Text -> CompactValue -> CompactValue
slimCompactTopField "bindings" (CArr rows) = CArr (map slimCompactBindingRow rows)
slimCompactTopField "constructors" (CArr rows) = CArr (map slimCompactConstructorRow rows)
slimCompactTopField "static_defs" (CArr rows) = CArr (map slimCompactStaticRow rows)
slimCompactTopField _ value = value

slimCompactBindingRow :: CompactValue -> CompactValue
slimCompactBindingRow (CObj fields) =
  CObj [(key, value) | (key, value) <- fields, key == "id" || key == "refs" || key == "kind"]
slimCompactBindingRow other = other

slimCompactConstructorRow :: CompactValue -> CompactValue
slimCompactConstructorRow (CObj fields) =
  CObj [(key, value) | (key, value) <- fields, key == "id"]
slimCompactConstructorRow other = other

slimCompactStaticRow :: CompactValue -> CompactValue
slimCompactStaticRow (CObj fields) =
  CObj [(key, slimCompactStaticField key value) | (key, value) <- fields, key == "id" || key == "args"]
slimCompactStaticRow other = other

slimCompactStaticField :: Text.Text -> CompactValue -> CompactValue
slimCompactStaticField "args" (CArr values) = CArr (map slimCompactStaticArg values)
slimCompactStaticField _ value = value

slimCompactStaticArg :: CompactValue -> CompactValue
slimCompactStaticArg (CObj fields) =
  CObj [(key, value) | (key, value) <- fields, key == "static" || key == "kind"]
slimCompactStaticArg other = other

-- | Second streaming pass of the legacy staged reference route: re-derive
-- each validated original from its retained outer lexeme, filter it
-- against the resolved reachable set, and render it, dropping it before
-- the next link is processed. Production (normal and timed CLI) uses
-- 'renderCompactPhase'; this legacy composition stays as the
-- decision-for-decision reference for the maintained parity checks.
renderPass :: Set.Set String -> [EnvelopeValue] -> Either String ([BS.ByteString], [Integer], PruneCounts)
renderPass keys rawLinks = do
  (payloads, sizes, counts) <- foldM add ([], [], PruneCounts 0 0 0 0 0) rawLinks
  pure (reverse payloads, reverse sizes, counts)
  where
    add (!payloads, !sizes, !totals) rawLink = do
      (path, linkText, _) <- transportLinkSized rawLink
      linkDocument <- transportParseDocument ("link " ++ path) linkText
      full <- transportCheckRoundTrip ("link " ++ path) linkDocument
      (filtered, counts) <- filterPrunedLinks keys [full]
      case filtered of
        [kept] -> do
          (payload, outSize) <- renderLinkBytes path kept
          let !totals' = addCounts totals counts
          pure (payload : payloads, outSize : sizes, totals')
        _ -> Left "metadata planner changed link coverage"

-- | Reachability skeleton of one validated link manifest. Reachability only
-- reads the module/format/version/rts_abi envelope, binding identity,
-- reference and kind fields, constructor identities, and static-definition
-- identity/argument references; every other field is opaque payload that
-- filtering re-reads from the retained outer lexeme during the render pass.
-- Non-object rows, non-array fields and absent keys are preserved as-is, so
-- every refusal raised while indexing matches the unslimmed input exactly.
slimLinkForIndex :: JVal -> JVal
slimLinkForIndex (JObj fields) =
  JObj [(key, slimTopField key value) | (key, value) <- fields, keepTopField key]
slimLinkForIndex other = other

keepTopField :: String -> Bool
keepTopField key =
  key == "module" || key == "format" || key == "version"
    || key == "rts_abi" || key == "bindings"
    || key == "constructors" || key == "static_defs"

slimTopField :: String -> JVal -> JVal
slimTopField "bindings" (JArr rows) = JArr (map slimBindingRow rows)
slimTopField "constructors" (JArr rows) = JArr (map slimConstructorRow rows)
slimTopField "static_defs" (JArr rows) = JArr (map slimStaticRow rows)
slimTopField _ value = value

slimBindingRow :: JVal -> JVal
slimBindingRow (JObj fields) =
  JObj [(key, value) | (key, value) <- fields, key == "id" || key == "refs" || key == "kind"]
slimBindingRow other = other

slimConstructorRow :: JVal -> JVal
slimConstructorRow (JObj fields) =
  JObj [(key, value) | (key, value) <- fields, key == "id"]
slimConstructorRow other = other

slimStaticRow :: JVal -> JVal
slimStaticRow (JObj fields) =
  JObj [(key, slimStaticField key value) | (key, value) <- fields, key == "id" || key == "args"]
slimStaticRow other = other

slimStaticField :: String -> JVal -> JVal
slimStaticField "args" (JArr values) = JArr (map slimStaticArg values)
slimStaticField _ value = value

slimStaticArg :: JVal -> JVal
slimStaticArg (JObj fields) =
  JObj [(key, value) | (key, value) <- fields, key == "static" || key == "kind"]
slimStaticArg other = other

-- | Fully evaluate a resolved plan so the reachability index maps and any
-- parse thunks shared with the original links are released before the render
-- stage allocates the plan output.
forcePrunePlan :: PrunePlan -> ()
forcePrunePlan planned =
  forcePrunedLinks (prunedLinks planned) `seq`
    forceKeyStrings (rootKeys (planReachability planned)) `seq`
      forceKeyStrings (reachableKeys (planReachability planned)) `seq`
        forceCounts (pruneCounts planned) `seq` ()
  where
    forcePrunedLinks [] = ()
    forcePrunedLinks (link : rest) = forceJValDeep link `seq` forcePrunedLinks rest

-- | Fully evaluate a canonical value, including embedded Strings, so stage
-- boundaries never retain parse thunks that close over source text (and
-- through it the decoded text and outer-transport lexemes).
forceJValDeep :: JVal -> ()
forceJValDeep value = case value of
  JObj fields -> forceFields fields
  JArr values -> forceValues values
  JStr text -> forceStringDeep text
  JNum number -> number `seq` ()
  JBool flag -> flag `seq` ()
  where
    forceFields [] = ()
    forceFields ((key, field) : rest) =
      forceStringDeep key `seq` forceJValDeep field `seq` forceFields rest
    forceValues [] = ()
    forceValues (headValue : rest) = forceJValDeep headValue `seq` forceValues rest

-- | Fully evaluate a String's spine and characters so retained paths, keys
-- and rendered fragments never pin the larger text they were decoded from.
forceStringDeep :: String -> ()
forceStringDeep [] = ()
forceStringDeep (character : rest) = character `seq` forceStringDeep rest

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
