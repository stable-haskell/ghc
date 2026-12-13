{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused planner, boundary, and owned-file publication controls.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (IOException, catch, finally, try)
import Control.Monad (unless)
import Data.Char (chr, toUpper)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Text.Read (readMaybe)
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPruneCompact
  ( CompactValue (..), analyzeCompactLinks, analyzeProjectedLinks
  , compactReachableKeys, filterCompactLinks, parseCompactDocument
  , projectCompactDocument, renderCompactCanonical, renderCompactLink
  , renderSplicedLink )
import MetadataPruneMain (outputAbsent, publishStagedNoReplace)
import MetadataPruneEnvelope (EnvelopeValue (..), decodeEnvelopeString, parseEnvelopeCanonical)
import MetadataPrunePlan (filterPrunedLinks)
import MetadataPruneTransport
import MetadataReachability (analyzeReachability, reachableKeys)
import MetadataPruneTiming (newTimingLog, timedPhaseWith)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (createSymbolicLink)

main :: IO ()
main = do
  positiveAndOpaqueRows
  canonicalOutcomeRegressions
  orderedCoverage
  malformedRefusals
  missingAndTamperedRefusals
  skeletonReachParity
  compactParityRows
  projectedReachParity
  splicedLinkRenderParity
  projectedScaleParity
  stagedValidationOrder
  documentStageParityAndOrdering
  twoPhaseIndexOrder
  deferredSchemaRefusalOrder
  deferredIndexInterleaveOrder
  largeDocumentDecodeScale
  compactTransientBounds
  utf8SizeBoundaries
  outerParserParity
  exactSizeBoundaries
  canonicalCounts
  noClobberPublication
  atomicPublicationMatchingOutputs
  opaqueExportMilestoneBound
  putStrLn "MetadataPruneTransportCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

positiveAndOpaqueRows :: IO ()
positiveAndOpaqueRows = do
  plan <- accepted (encode (validExport defaultEntry [("hs/main/Main.link.json", renderCanonical mainLink)]))
  let fields = objectFields plan
  assert "plan has exact V1 object keys"
    (keys fields == ["counts", "format", "links", "program_sha256", "version"])
  assert "plan discriminator/version/hash are exact"
    (lookup "format" fields == Just (JStr "ghc-jvm-metadata-prune-plan")
      && lookup "version" fields == Just (JNum 1)
      && lookup "program_sha256" fields == Just (JStr programSha))
  link <- case lookup "links" fields of
    Just (JArr [item]) -> pure (objectFields item)
    _ -> ioError (userError "plan must retain one ordered link")
  assert "link path preserved" (lookup "path" link == Just (JStr "hs/main/Main.link.json"))
  metadataText <- case lookup "metadata" link of
    Just (JStr value) -> pure value
    _ -> ioError (userError "filtered metadata must remain a string")
  filtered <- parsed metadataText
  let filteredFields = objectFields filtered
  assert "unknown opaque link field survives"
    (lookup "future_opaque" filteredFields == lookup "future_opaque" (objectFields mainLink))
  assert "only reachable binding remains"
    (lookup "bindings" filteredFields == Just (JArr [rootBinding]))
  assert "reachable and unkeyable static rows retain original values/order"
    (lookup "static_defs" filteredFields == Just (JArr [rootStatic, unkeyableStatic, nonObjectStatic]))
  counts <- case lookup "counts" fields of
    Just value -> pure (objectFields value)
    _ -> ioError (userError "plan counts object is missing")
  assert "counts have exact V1 keys"
    (keys counts == ["kept_bindings", "kept_static_defs", "modules", "original_bindings", "original_static_defs"])
  assert "mechanical count strings match filtered rows"
    (lookup "modules" counts == Just (JStr "1")
      && lookup "original_bindings" counts == Just (JStr "2")
      && lookup "kept_bindings" counts == Just (JStr "1")
      && lookup "original_static_defs" counts == Just (JStr "4")
      && lookup "kept_static_defs" counts == Just (JStr "3"))
  assert "plan counts use canonical decimal strings"
    (all canonicalDecimal (map snd counts))

orderedCoverage :: IO ()
orderedCoverage = do
  let unusedPath = "hs/z/Unused.link.json"
      mainPath = "hs/a/Main.link.json"
      links = [(unusedPath, renderCanonical unusedLink), (mainPath, renderCanonical mainLink)]
  plan <- accepted (encode (validExport defaultEntry links))
  case lookup "links" (objectFields plan) of
    Just (JArr [first, second]) -> do
      assert "link document order is preserved"
        (lookup "path" (objectFields first) == Just (JStr unusedPath)
          && lookup "path" (objectFields second) == Just (JStr mainPath))
    _ -> ioError (userError "plan changed link coverage/order")

malformedRefusals :: IO ()
malformedRefusals = do
  let good = validExport defaultEntry [("hs/main/Main.link.json", renderCanonical mainLink)]
      raw = encode good
      duplicateKey = replaceOnce "\"version\":1}" "\"version\":1,\"version\":1}" (decodeUtf8 raw)
      unknownKey = JObj ([("unexpected", JNum 0)] ++ objectFields good)
      boolVersion = replaceOnce "\"version\":1}" "\"version\":true}" (decodeUtf8 raw)
      badUtf8 = BS.snoc raw 255
      truncated = BS.take (BS.length raw - 1) raw
      duplicatePath = validExport defaultEntry
        [("hs/main/Main.link.json", renderCanonical mainLink),
         ("hs/main/Main.link.json", renderCanonical unusedLink)]
      unsafePath = validExport defaultEntry
        [("hs/main/../Main.link.json", renderCanonical mainLink)]
      badInner = validExport defaultEntry [("hs/main/Main.link.json", " " ++ renderCanonical mainLink)]
      schemaTrue = validExport (entryValue (JBool True))
        [("hs/main/Main.link.json", renderCanonical mainLink)]
  refused "unknown wrapper key" (planMetadataTransport (encode unknownKey))
  assert "duplicate wrapper key is rejected" (isLeft (planMetadataTransport (encodeRaw duplicateKey)))
  assert "boolean wrapper version is rejected" (isLeft (planMetadataTransport (encodeRaw boolVersion)))
  refused "invalid UTF-8" (planMetadataTransport badUtf8)
  assert "truncated canonical wrapper is rejected" (isLeft (planMetadataTransport truncated))
  refused "duplicate path" (planMetadataTransport (encode duplicatePath))
  refused "unsafe path" (planMetadataTransport (encode unsafePath))
  refused "non-canonical inner link" (planMetadataTransport (encode badInner))
  refused "entry schema true boundary" (planMetadataTransport (encode schemaTrue))
  assert "non-canonical outer whitespace is rejected"
    (isLeft (planMetadataTransport (BS.cons 32 raw)))
  where
    refused label result = assert label (isLeft result)

stagedValidationOrder :: IO ()
stagedValidationOrder = do
  let invalid = replaceField "links" (JNum 0)
        (validExport (entryValue (JBool True)) [])
      bytes = encode invalid
  outer <- case decodeTransportOuter bytes of
    Left why -> ioError (userError ("outer stage rejected deferred inner fields: " ++ why))
    Right value -> pure value
  let innerResult = decodeTransportInner outer
      fullResult = planMetadataTransport bytes
      expected = "entry.json: schema must be numeric 1"
  assert "inner-stage validation keeps entry-before-links error order"
    (refusedAs expected innerResult && refusedAs expected fullResult)
  assert "outer timing boundary does not traverse decoded payloads"
    (forceTransportOuter (Left "probe") == ())
  assert "inner timing boundary does not traverse already-validated payloads"
    (forceTransportParsed (Left "probe") == ())
  assert "typed stage composition produces the public plan bytes"
    (case planMetadataTransport (encode (validExport defaultEntry
      [("hs/main/Main.link.json", renderCanonical mainLink)])) of
        Left _ -> False
        Right bytesOut -> case decodeTransportOuter
          (encode (validExport defaultEntry [("hs/main/Main.link.json", renderCanonical mainLink)])) of
            Left _ -> False
            Right stagedOuter -> case decodeTransportInner stagedOuter of
              Left _ -> False
              Right stagedParsed -> case planTransportReachability stagedParsed of
                Left _ -> False
                Right stagedPlan -> renderTransportPlan stagedPlan == Right bytesOut)
  where
    refusedAs expected result = case result of
      Left why -> why == expected
      Right _ -> False
    replaceField name replacement (JObj fields) =
      JObj [(key, if key == name then replacement else value) | (key, value) <- fields]
    replaceField _ _ (JArr values) = JArr values
    replaceField _ _ (JStr text) = JStr text
    replaceField _ _ (JNum number) = JNum number
    replaceField _ _ (JBool flag) = JBool flag

documentStageParityAndOrdering :: IO ()
documentStageParityAndOrdering = do
  let validBytes = encode (validExport defaultEntry
        [("hs/main/Main.link.json", renderCanonical mainLink)])
  outer <- case decodeTransportOuter validBytes of
    Left why -> ioError (userError ("valid outer export refused: " ++ why))
    Right value -> pure value
  let composed = do
        (entryText, entrySize) <- transportEntrySized outer
        entryDocument <- transportParseDocument "entry.json" entryText
        entry <- transportCheckRoundTrip "entry.json" entryDocument
        transportValidateEntry entry
        rawLinks <- transportLinkValues outer
        case rawLinks of
          [rawLink] -> do
            (path, linkText, linkSize) <- transportLinkSized rawLink
            linkDocument <- transportParseDocument ("link " ++ path) linkText
            link <- transportCheckRoundTrip ("link " ++ path) linkDocument
            transportFinishInner outer entrySize [path] entry [link] [linkSize]
          _ -> Left "test fixture link coverage changed"
  let stagedBytes = composed >>= planTransportReachability >>= renderTransportPlan
      composedBytes = decodeTransportInner outer
        >>= planTransportReachability >>= renderTransportPlan
  assert "per-document pure steps preserve the existing composed plan bytes"
    (stagedBytes == composedBytes && stagedBytes == planMetadataTransport validBytes)
  let badEntry = replaceField "entry" (JBool True) (validExport defaultEntry [])
      badEntryRaw = encode badEntry
      formatFirst = encode (replaceField "format" (JStr "wrong") badEntry)
      shaFirst = encode (replaceField "program_sha256" (JStr "bad") badEntry)
      versionFirst = encode (replaceField "version" (JBool True) badEntry)
      malformedOuterLater = BS.snoc badEntryRaw 32
      badInnerAndLinks = encode (replaceField "links" (JNum 0)
        (replaceField "entry" (JStr " ") (validExport defaultEntry [])))
  assert "format refusal remains before entry field type"
    (refusedAs "export format: unexpected or missing value"
      (planMetadataTransport formatFirst))
  assert "entry type refusal keeps its original diagnostic"
    (refusedAs "export entry: expected a string" (planMetadataTransport badEntryRaw))
  assert "SHA refusal remains before entry field type"
    (refusedAs "export program_sha256: expected 64 lowercase hexadecimal characters"
      (planMetadataTransport shaFirst))
  assert "version refusal remains before entry field type"
    (refusedAs "export: version must be numeric 1" (planMetadataTransport versionFirst))
  assert "complete outer parse remains before entry field type"
    (case planMetadataTransport malformedOuterLater of
      Left why -> "trailing input" `isInfixOf` why && not ("entry.json" `isInfixOf` why)
      Right _ -> False)
  assert "entry parse remains before malformed link schema/count"
    (case planMetadataTransport badInnerAndLinks of
      Left why -> "entry.json:" `isPrefixOf` why && not ("export links:" `isInfixOf` why)
      Right _ -> False)
  let oversizedEntry = BS.concat
        [ encodeText "{\"entry\":\""
        , BS.replicate (fromInteger decodedDocumentCap + 1) 32
        , encodeText ("\",\"format\":\"ghc-jvm-metadata-prune-export\",\"links\":[]"
            ++ ",\"program_sha256\":\"" ++ programSha ++ "\",\"version\":1}")
        ]
      oversizedEntryLaterMalformed = BS.snoc oversizedEntry 120
  assert "entry decode-size stage still refuses above the document cap"
    (case planMetadataTransport oversizedEntry of
      Left why -> "canonical document exceeds 32 MiB" `isInfixOf` why
      Right _ -> False)
  assert "complete outer parse remains before oversized entry size refusal"
    (case planMetadataTransport oversizedEntryLaterMalformed of
      Left why -> "trailing input" `isInfixOf` why
        && not ("32 MiB" `isInfixOf` why)
      Right _ -> False)
  where
    refusedAs expected result = case result of
      Left why -> why == expected
      Right _ -> False
    replaceField name replacement (JObj fields) =
      JObj [(key, if key == name then replacement else value) | (key, value) <- fields]
    replaceField _ _ (JArr values) = JArr values
    replaceField _ _ (JStr text) = JStr text
    replaceField _ _ (JNum number) = JNum number
    replaceField _ _ (JBool flag) = JBool flag

-- | Two-phase indexing regression for the 384 MiB hypothesis (pending
-- same-input remeasurement; last-GC live alone never proves the retention
-- cause): the decode-only extraction plus ordered build must preserve the
-- legacy single-pass plan bytes on valid multi-link input and exact
-- archive-order refusal precedence on multiply-invalid input (earlier-link
-- parse vs later-link path errors, both directions). No caps, roots, oracle
-- or timing-completeness semantics change; timing completion still never
-- proves the lowering backend.
twoPhaseIndexOrder :: IO ()
twoPhaseIndexOrder = do
  let links =
        [ ("hs/z/Unused.link.json", renderCanonical unusedLink)
        , ("hs/a/Main.link.json", renderCanonical mainLink)
        ]
      bytes = encode (validExport defaultEntry links)
  outer <- case decodeTransportOuter bytes of
    Left why -> ioError (userError ("valid two-link outer refused: " ++ why))
    Right value -> pure value
  let legacy = decodeTransportInner outer
        >>= planTransportReachability >>= renderTransportPlan
      twoPhase = planMetadataTransport bytes
  assert "two-phase indexing preserves legacy plan bytes"
    (legacy == twoPhase && isLeft legacy == False)
  let parseBad = ("hs/a/First.link.json", " ")
      pathBad = ("hs/main/../Evil.link.json", renderCanonical unusedLink)
  case planMetadataTransport (encode (validExport defaultEntry [parseBad, pathBad])) of
    Left why -> assert "earlier parse refusal precedes later path refusal"
      ("link hs/a/First.link.json:" `isPrefixOf` why)
    Right _ -> ioError (userError "earlier parse error was not reported first")
  case planMetadataTransport (encode (validExport defaultEntry [pathBad, parseBad])) of
    Left why -> assert "earlier path refusal precedes later parse refusal"
      (why == "export link path is unsafe or not a .link.json name")
    Right _ -> ioError (userError "earlier path error was not reported first")

-- | Schema/index refusals wait for the legacy stage: a canonical but
-- schema-invalid first link must NOT precede a later malformed link or a
-- duplicate path, and every canonical-validation refusal keeps its
-- document-stage prefix. Both orders are pinned against the unchanged
-- legacy staged route (not literals alone), so neither side can drift
-- without the other failing.
deferredSchemaRefusalOrder :: IO ()
deferredSchemaRefusalOrder = do
  checkPair "schema-invalid first link yields to later malformed link"
    [ ("hs/main/First.link.json", renderCanonical schemaBadLink)
    , ("hs/main/Second.link.json", "\"a\"x")
    ]
    "link hs/main/Second.link.json: V1.1: trailing input at offset 3"
  checkPair "schema-invalid first link yields to duplicate path"
    [ ("hs/main/Main.link.json", renderCanonical schemaBadLink)
    , ("hs/main/Main.link.json", renderCanonical mainLink)
    ]
    "export contains a duplicate link path"
  assert "single-link validation keeps the document-stage prefix"
    (projectCompactDocument "test" "\"a\"x" == Left "test: V1.1: trailing input at offset 3")
  where
    checkPair label pairs expected = do
      let bytes = encode (validExport defaultEntry pairs)
      legacy <- legacyStagedPlanBytes bytes
      assert (label ++ ": legacy stays the refusal oracle") (legacy == Left expected)
      assert (label ++ ": new route matches legacy staged refusal")
        (planMetadataTransport bytes == legacy)
    -- Canonical (validates cleanly) but schema-invalid: the manifest has
    -- no declaring module, which the legacy route refuses only at the
    -- schema/index stage.
    schemaBadLink = case mainLink of
      JObj fields -> JObj [(key, value) | (key, value) <- fields, key /= "module"]
      other -> other

-- | Archive-order schema/index interleaving for deferred outcomes: the
-- legacy pipeline indexes each link (schema checks plus duplicate
-- detection) in archive order before reaching later links, so an
-- earlier link's duplicate manifest/binding refusal wins over a later
-- link's schema refusal, and a duplicate manifest wins even over the
-- same link's own schema refusal. Sequencing every per-link schema
-- outcome before the global index (or returning bare schema diagnostics
-- without the legacy prefix) changes the first refusal; both routes must
-- match the unchanged staged legacy oracle decision-for-decision here.
deferredIndexInterleaveOrder :: IO ()
deferredIndexInterleaveOrder = do
  checkPair "earlier duplicate manifest wins over later schema refusal"
    [ ("hs/main/Main.link.json", renderCanonical mainLink)
    , ("hs/main/Copy.link.json", renderCanonical mainLink)
    , ("hs/main/Bad.link.json", renderCanonical badVersionLink)
    ]
    "metadata plan refused: duplicate manifest for module Main"
  checkPair "earlier duplicate binding wins over later schema refusal"
    [ ("hs/main/Main.link.json", renderCanonical mainLink)
    , ("hs/other/Other.link.json", renderCanonical dupBindingLink)
    , ("hs/main/Bad.link.json", renderCanonical badVersionLink)
    ]
    ("metadata plan refused: Other: duplicate binding identity " ++ renderCanonical rootId)
  checkPair "duplicate manifest wins over the same link's schema refusal"
    [ ("hs/main/Main.link.json", renderCanonical mainLink)
    , ("hs/main/Copy.link.json", renderCanonical badVersionDupLink)
    ]
    "metadata plan refused: duplicate manifest for module Main"
  checkPair "single schema refusal keeps the legacy plan prefix"
    [("hs/main/Bad.link.json", renderCanonical badVersionLink)]
    "metadata plan refused: Main: expected ghc-jvm-link version 3"
  where
    checkPair label pairs expected = do
      let bytes = encode (validExport defaultEntry pairs)
      legacy <- legacyStagedPlanBytes bytes
      assert (label ++ ": legacy stays the refusal oracle") (legacy == Left expected)
      assert (label ++ ": new route matches legacy staged refusal")
        (planMetadataTransport bytes == legacy)
    -- Canonical (validates cleanly) but schema-invalid: the manifest
    -- declares stale version 2, which the legacy route refuses only at the
    -- schema/index stage.
    badVersionLink = case mainLink of
      JObj fields -> JObj [(key, if key == "version" then JNum 2 else value) | (key, value) <- fields]
      other -> other
    -- Same declaring module (duplicate manifest) and schema-invalid:
    -- legacy reports the duplicate before this link's own version check.
    badVersionDupLink = badVersionLink
    dupBindingLink = JObj
      [ ("bindings", JArr [JObj [("id", rootId), ("kind", JStr "function"), ("refs", JArr [])]])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Other")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("version", JNum 3)
      ]

-- | Escape-density and scale regression for the bounded-flush envelope
-- decoder (measured fixed-input mechanism: the link187 Tuple lexeme carries
-- 923,982 escapes, link194 Types 3,555,926, 9,229,566 escaped quotes in
-- total; the previous decoder accumulated one builder node per escape for
-- the whole document). Escape-dense lexemes must decode byte-exactly across
-- flush boundaries with unchanged refusal diagnostics, and a multi-megabyte
-- synthetic export must keep normal/legacy byte parity with archive-order
-- refusal precedence. This guards correctness at scale, not a heap bound:
-- the 384 MiB verdict belongs to the admitted fixed-export probe.
largeDocumentDecodeScale :: IO ()
largeDocumentDecodeScale = do
  denseDecodeParity
  denseRefusalParity
  scaledExportParity
  where
    denseDecodeParity = do
      let dense = Text.replicate 200000 "\\\""
          expected = Text.replicate 200000 "\""
      assert "escape-dense decode is byte-exact across flushes"
        (decodeEnvelopeString dense == Right expected)
      let mixed n = Text.concat
            [ Text.replicate n "\\\"", "\\u0000", "tail-", Text.replicate n "\\\\" ]
          expectedMixed n = Text.concat
            [ Text.replicate n "\"", "\x00", "tail-", Text.replicate n "\\" ]
      mapM_ (\n -> assert ("mixed escape decode across flush boundary " ++ show n)
        (decodeEnvelopeString (mixed n) == Right (expectedMixed n)))
        [1023, 1024, 1025, 2049]
      assert "non-ascii and control escapes survive chunked decode"
        (decodeEnvelopeString "λ😀\\u0000\\u001f\\\\" == Right "λ😀\x00\x1f\\")
    denseRefusalParity = do
      assert "unterminated trailing escape is refused"
        (decodeEnvelopeString "abc\\" == Left "V1.1: unterminated escape")
      assert "non-canonical short escape is refused"
        (decodeEnvelopeString "a\\nb" == Left "V1.1: non-canonical escape \\n")
      assert "non-control unicode escape is refused"
        (decodeEnvelopeString "\\u0020"
          == Left "V1.1: escaped a character that is not a control character")
      assert "late refusal after flushes keeps its diagnostic"
        (decodeEnvelopeString (Text.replicate 3000 "\\\"" <> "\\q")
          == Left "V1.1: non-canonical escape \\q")
    scaledExportParity = do
      let bigLinks =
            ("hs/main/Main.link.json", renderCanonical mainLink) : syntheticLinks
          bytes = encode (validExport defaultEntry bigLinks)
      legacy <- legacyStagedPlanBytes bytes
      assert "scaled export keeps normal/legacy byte parity"
        (planMetadataTransport bytes == legacy && not (isLeft legacy))
      case planMetadataTransport (encode (validExport defaultEntry
        [ ("hs/a/First.link.json", " ")
        , ("hs/main/../Evil.link.json", renderCanonical unusedLink) ])) of
        Left why -> assert "scaled refusal keeps earlier-parse precedence"
          ("link hs/a/First.link.json:" `isPrefixOf` why)
        Right _ -> ioError (userError "scaled earlier parse error was not reported first")
    syntheticLinks =
      [ ("hs/synth/M" ++ show i ++ ".link.json", synthLink i) | i <- [1 :: Int .. 3] ]
    synthLink i = renderCanonical (JObj
      [ ("bindings", JArr [JObj
          [ ("id", JObj [ ("entity", JStr "binding")
                        , ("module", JStr ("SynthM" ++ show i))
                        , ("name", JStr "pad"), ("ns", JStr "v"), ("unit", JStr "u") ])
          , ("kind", JStr "function") ]])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr ("SynthM" ++ show i))
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("version", JNum 3)
      , ("zz_padding", JStr (replicate 2097152 'x'))
      ])

-- | Flush-boundary and streaming round-trip regression for the bounded
-- compact string builder: escape counts straddling the 1024-escape flush
-- interval (plus mixed quote/backslash/control escapes) must decode
-- byte-exactly with unchanged diagnostics, tampered documents must still
-- fail the round-trip with the identical diagnostic, and an escape-dense
-- multi-link export must keep normal/legacy byte parity. This guards
-- correctness of the bounded transient, not a heap bound: the 384 MiB
-- verdict belongs to the admitted fixed-export probe.
compactTransientBounds :: IO ()
compactTransientBounds = do
  mapM_ checkDense [0, 1, 1023, 1024, 1025, 2049, 3000]
  checkMixed
  checkRefusals
  checkRoundTripRefusal
  checkDensePlanParity
  where
    checkDense n = do
      let doc = "{\"a\":\"" <> Text.replicate n "\\\"" <> "\"}"
          expected = Text.replicate n "\""
      denseValue <- case parseCompactDocument "dense.json" doc of
        Left why -> ioError (userError ("dense leaf refused at " ++ show n ++ ": " ++ why))
        Right value -> pure value
      case denseValue of
        CObj [("a", CStr found)] ->
          assert ("dense leaf byte-exact at " ++ show n) (found == expected)
        CObj _ -> ioError (userError ("dense leaf shape changed at " ++ show n))
        CNull -> ioError (userError ("dense leaf shape changed at " ++ show n))
        CBool _ -> ioError (userError ("dense leaf shape changed at " ++ show n))
        CNum _ -> ioError (userError ("dense leaf shape changed at " ++ show n))
        CStr _ -> ioError (userError ("dense leaf shape changed at " ++ show n))
        CArr _ -> ioError (userError ("dense leaf shape changed at " ++ show n))
      assert ("dense leaf round-trips at " ++ show n)
        (checkCompactRoundTrip "dense.json" doc denseValue == Right denseValue)
    checkMixed = do
      let raw = Text.replicate 1023 "\\\"" <> "\\u0000" <> "tail-"
             <> Text.replicate 1023 "\\\\"
          doc = "{\"a\":\"" <> raw <> "\"}"
          expected = Text.replicate 1023 "\"" <> "\x00" <> "tail-"
                  <> Text.replicate 1023 "\\"
      case parseCompactDocument "mixed.json" doc of
        Left why -> ioError (userError ("mixed escape leaf refused: " ++ why))
        Right (CObj [("a", CStr found)]) ->
          assert "mixed escapes byte-exact across flushes" (found == expected)
        Right _ -> ioError (userError "mixed escape leaf shape changed")
    checkRefusals = do
      let dense n = Text.replicate n "\\\""
      assert "unterminated dense leaf keeps its diagnostic"
        (parseCompactDocument "dense.json" ("{\"a\":\"" <> dense 2000)
          == Left "dense.json: V1.1: unterminated string")
      assert "raw control after flushes keeps its diagnostic"
        (parseCompactDocument "dense.json" ("{\"a\":\"" <> dense 2000 <> "\x01\"}")
          == Left "dense.json: V1.1: raw control character in string")
      assert "late non-canonical escape keeps its diagnostic"
        (parseCompactDocument "dense.json" ("{\"a\":\"" <> dense 3000 <> "\\q\"}")
          == Left "dense.json: V1.1: non-canonical escape \\q")
    checkRoundTripRefusal =
      case parseCompactDocument "rt.json" "{\"a\":\"b\"}" of
        Left why -> ioError (userError ("round-trip fixture refused: " ++ why))
        Right originalValue ->
          assert "tampered document still fails the round-trip"
            (checkCompactRoundTrip "rt.json" "{\"a\":\"c\"}" originalValue
              == Left "rt.json: canonical round trip changed document")
    checkDensePlanParity = do
      let denseLink = renderCanonical (JObj
            [ ("bindings", JArr [JObj
                [ ("id", JObj [ ("entity", JStr "binding")
                              , ("module", JStr "SynthDense")
                              , ("name", JStr "pad"), ("ns", JStr "v"), ("unit", JStr "u") ])
                , ("kind", JStr "function") ]])
            , ("constructors", JArr [])
            , ("format", JStr "ghc-jvm-link")
            , ("module", JStr "SynthDense")
            , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
            , ("version", JNum 3)
            , ("zz_dense", JStr (replicate 60000 '"' ++ "\x00\x1f" ++ replicate 60000 '\\'))
            ])
          bytes = encode (validExport defaultEntry
            [ ("hs/main/Main.link.json", renderCanonical mainLink)
            , ("hs/synth/Dense.link.json", denseLink) ])
      legacy <- legacyStagedPlanBytes bytes
      assert "escape-dense export keeps normal/legacy byte parity"
        (planMetadataTransport bytes == legacy && not (isLeft legacy))

utf8SizeBoundaries :: IO ()
utf8SizeBoundaries = do
  let boundaries = [(0x7F, 1), (0x80, 2), (0x7FF, 2), (0x800, 3), (0xFFFF, 3), (0x10000, 4)]
  mapM_ checkScalar boundaries
  let combined = Text.pack (map (chr . fst) boundaries)
      combinedInner = renderCanonical (JStr (Text.unpack combined))
  assertEntryAndLinkSize "combined UTF-8 widths" (Text.unpack combined) combinedInner 17
  where
    checkScalar (codepoint, payloadBytes) = do
      let scalar = Text.singleton (chr codepoint)
          inner = renderCanonical (JStr (Text.unpack scalar))
          expectedBytes = payloadBytes + 2 -- canonical JSON quotes
      assertEntryAndLinkSize ("UTF-8 scalar U+" ++ show codepoint) (Text.unpack scalar) inner expectedBytes

    assertEntryAndLinkSize label scalar inner expectedBytes = do
      entryOuter <- decodedOuter (validExport (JStr scalar) [])
      (_, entryBytes) <- case transportEntrySized entryOuter of
        Left why -> ioError (userError (label ++ ": entry size stage refused: " ++ why))
        Right value -> pure value
      assert (label ++ ": entry UTF-8 byte count") (entryBytes == expectedBytes)

      linkOuter <- decodedOuter (validExport defaultEntry [("hs/main/Main.link.json", inner)])
      links <- case transportLinkValues linkOuter of
        Left why -> ioError (userError (label ++ ": link extraction refused: " ++ why))
        Right values -> pure values
      case links of
        [rawLink] -> case transportLinkSized rawLink of
          Left why -> ioError (userError (label ++ ": link size stage refused: " ++ why))
          Right (_, _, linkBytes) ->
            assert (label ++ ": link UTF-8 byte count") (linkBytes == expectedBytes)
        _ -> ioError (userError (label ++ ": link fixture coverage changed"))

    decodedOuter value = case decodeTransportOuter (encode value) of
      Left why -> ioError (userError ("size-only envelope fixture refused: " ++ why))
      Right outer -> pure outer

outerParserParity :: IO ()
outerParserParity = do
  let samples =
        [ "null"
        , "true"
        , "false"
        , "0"
        , "2147483647"
        , "2147483648"
        , "01"
        , "1.0"
        , "1e0"
        , "\"plain text\""
        , "\"quote: \\\" slash: \\\\ nul: \\u0000\""
        , "{\"a\\u0001\":0,\"a0\":1}"
        , "{\"\\u0001\":0,\"a\":1}"
        , renderCanonical (JObj
            [ ("\SOH", JNum 0), ("a", JNum 1), ("a\"", JNum 2)
            , ("a0", JNum 3), ("a\\b", JNum 4), ("a\\u0001", JNum 5)
            , ("a😀", JNum 6)
            ])
        , renderCanonical (JObj [("\xE000", JNum 0), ("\x10000", JNum 1)])
        , "{\"\x10000\":0,\"\xE000\":1}"
        , renderCanonical (JObj [("a\\b", JNum 0), ("a\\b", JNum 1)])
        , "\"😀\"x"
        , "\"\\u0000\"x"
        , "{\"a\":[],\"b\":{\"x\":false}}"
        , "[[],{},\"λ😀\"]"
        , "{\"a\":1,\"a\":2}"
        , "{\"b\":0,\"a\":1}"
        , "[1,]"
        , "{\"a\" 1}"
        , "\"bad \\n escape\""
        , "\"bad \\u0020 escape\""
        , "\"bad \\q escape\""
        , "[\"trailing\"]x"
        , "\xFEFF{}"
        , replicate 128 '[' ++ "0" ++ replicate 128 ']'
        , replicate 129 '[' ++ "0" ++ replicate 129 ']'
        ]
      wrappedMalformed = "{\"entry\":\"{}\",\"format\":\"wrong\",\"links\":[,\"program_sha256\":\"" ++ programSha ++ "\",\"version\":1}"
  mapM_ assertParserParity samples
  let oldMalformed = parseCanonical wrappedMalformed
      newMalformed = planMetadataTransport (encodeText wrappedMalformed)
  assert "wrong format does not precede a malformed later outer value"
    (case (oldMalformed, newMalformed) of
      (Left oldError, Left newError) -> oldError == newError
      _ -> False)
  assertParserParity (renderCanonical (validExport defaultEntry []))
  where
    assertParserParity source = do
      let oldResult = parseCanonical source
          newResult = parseEnvelopeCanonical (Text.pack source) >>= envelopeToJVal
      assert ("compact outer parser matches LinkMetadata on " ++ take 28 source)
        (oldResult == newResult)
    envelopeToJVal value = case value of
      EnvelopeObject fields -> JObj <$> mapM objectField fields
      EnvelopeArray values -> JArr <$> mapM envelopeToJVal values
      EnvelopeString encoded -> JStr . Text.unpack <$> decodeEnvelopeString encoded
      EnvelopeNumber number -> Right (JNum number)
      EnvelopeBoolean boolean -> Right (JBool boolean)
    objectField (key, value) = do
      decodedValue <- envelopeToJVal value
      pure (Text.unpack key, decodedValue)

exactSizeBoundaries :: IO ()
exactSizeBoundaries = do
  assert "transport file exact cap is accepted"
    (validateTransportFileSize transportFileCap == Right ())
  assert "transport file cap plus one is refused"
    (isLeft (validateTransportFileSize (transportFileCap + 1)))
  assert "decoded documents exactly fill aggregate cap"
    (validateDecodedDocumentSizes [decodedDocumentCap, decodedDocumentCap] == Right ())
  assert "decoded document cap plus one is refused"
    (isLeft (validateDecodedDocumentSizes [decodedDocumentCap + 1]))
  assert "aggregate decoded cap plus one is refused without machine overflow"
    (isLeft (validateDecodedDocumentSizes [decodedDocumentCap, decodedDocumentCap, 1]))
  assert "4096 links are admitted"
    (validateLinkDocumentCount linkDocumentCap == Right ())
  assert "4097 links are refused"
    (isLeft (validateLinkDocumentCount (linkDocumentCap + 1)))

canonicalCounts :: IO ()
canonicalCounts = do
  assert "maximum u64 count remains a canonical decimal string"
    (renderU64Count 18446744073709551615 == Right "18446744073709551615")
  assert "u64 overflow is refused" (isLeft (renderU64Count 18446744073709551616))
  assert "negative count is refused" (isLeft (renderU64Count (-1)))

noClobberPublication :: IO ()
noClobberPublication = do
  directory <- getTemporaryDirectory
  staged <- makeStage directory "planned bytes"
  let winner = staged ++ ".winner"
      dangling = staged ++ ".dangling"
      missingParentTarget = (winner ++ ".missing") </> "output"
      freshDestination = staged ++ ".fresh"
      cleanup = mapM_ removeIfPresent [staged, winner, dangling, freshDestination]
  (do
      freshStage <- makeStage directory "complete plan"
      publishStagedNoReplace freshStage freshDestination
      assert "fresh hard-link publication preserves complete bytes"
        =<< ((== encodeText "complete plan") <$> BS.readFile freshDestination)

      -- The final path appears after the staging bytes are ready. Atomic
      -- hard-link publication must refuse and preserve the other writer.
      BS.writeFile winner (encodeText "other writer")
      raced <- try (publishStagedNoReplace staged winner) :: IO (Either IOException ())
      assert "destination created after staging refuses publication" (isLeft raced)
      assert "race winner bytes are unchanged" =<< ((== encodeText "other writer") <$> BS.readFile winner)
      stageRemains <- doesExist staged
      assert "staging file is removed after collision" (not stageRemains)
      existingOutput <- outputAbsent winner
      assert "ordinary existing output is refused" (isLeft existingOutput)

      danglingStage <- makeStage directory "dangling test"
      createSymbolicLink "missing-target" dangling
      danglingResult <- try (publishStagedNoReplace danglingStage dangling)
        :: IO (Either IOException ())
      assert "dangling symlink collision refuses publication" (isLeft danglingResult)
      danglingOutput <- outputAbsent dangling
      assert "dangling symlink itself is refused by precheck" (isLeft danglingOutput)
      danglingStageRemains <- doesExist danglingStage
      assert "staging file is removed after symlink collision" (not danglingStageRemains)
      removeIfPresent danglingStage

      failedStage <- makeStage directory "failure cleanup"
      failed <- try (publishStagedNoReplace failedStage missingParentTarget)
        :: IO (Either IOException ())
      assert "unpublishable destination fails" (isLeft failed)
      failedStageRemains <- doesExist failedStage
      assert "staging file is removed after publication failure" (not failedStageRemains)
      removeIfPresent failedStage)
    `finally` cleanup
  where
    makeStage directory contents = do
      (path, handle) <- openBinaryTempFile directory "metadata-transport-stage-"
      BS.hPut handle (encodeText contents)
      hClose handle
      pure path
    removeIfPresent path = removeFile path `catch` (\(_ :: IOException) -> pure ())
    doesExist = doesFileExist

-- | Canonical accept/refuse outcomes with matching outputs. outerParserParity
-- only checks that the two parsers agree; these rows pin the agreed decision
-- and the exact rendered bytes against the LinkMetadata V1.1 rules (numbers
-- 0..2^31-1, only \" \\ \u00xx escapes, code-point key order, no duplicates,
-- depth 1..128, no null, BOM refused).
canonicalOutcomeRegressions :: IO ()
canonicalOutcomeRegressions = do
  assert "zero parses" (parseCanonical "0" == Right (JNum 0))
  assert "2^31-1 parses" (parseCanonical "2147483647" == Right (JNum 2147483647))
  assert "2^31 is refused" (parseCanonical "2147483648" == Left "V1.1: number out of range")
  assert "negative is refused" (parseCanonical "-1" == Left "V1.1: unexpected character '-'")
  assert "leading zero is refused" (parseCanonical "01" == Left "V1.1: leading zero")
  assert "fraction is refused" (parseCanonical "1.0" == Left "V1.1: fraction or exponent")
  assert "exponent is refused" (parseCanonical "1e0" == Left "V1.1: fraction or exponent")
  assert "null is refused" (parseCanonical "null" == Left "V1.1: unexpected character 'n'")
  assert "control escapes parse" (parseCanonical "\"\\u0000\\u001f\"" == Right (JStr "\x00\x1f"))
  assert "quote and backslash escapes parse" (parseCanonical "\"\\\"\\\\\"" == Right (JStr "\"\\"))
  assert "non-control escape is refused"
    (parseCanonical "\"\\u0020\"" == Left "V1.1: escaped a character that is not a control character")
  assert "uppercase hex escape is refused"
    (parseCanonical "\"\\u001F\"" == Left "V1.1: only \\u00xx escapes of control characters are canonical")
  assert "short named escape is refused"
    (parseCanonical "\"\\n\"" == Left "V1.1: non-canonical escape \\n")
  assert "lone surrogate escape is refused"
    (parseCanonical "\"\\uD800\"" == Left "V1.1: only \\u00xx escapes of control characters are canonical")
  assert "raw control character is refused"
    (parseCanonical "\"\SOH\"" == Left "V1.1: raw control character in string")
  assert "byte-order mark is refused" (parseCanonical "\xFEFF{}" == Left "V1.1: byte-order mark")
  assert "trailing input reports its offset"
    (parseCanonical "\"a\"x" == Left "V1.1: trailing input at offset 3")
  assert "unsorted keys are refused"
    (parseCanonical "{\"b\":0,\"a\":1}" == Left "V1.1: keys not sorted at \"a\"")
  assert "duplicate keys are refused"
    (parseCanonical "{\"a\":1,\"a\":2}" == Left "V1.1: duplicate key \"a\"")
  assert "nesting depth 128 is admitted"
    (parseCanonical (replicate 128 '[' ++ "0" ++ replicate 128 ']') == Right (nested 128 (JNum 0)))
  assert "nesting depth 129 is refused"
    (parseCanonical (replicate 129 '[' ++ "0" ++ replicate 129 ']') == Left "V1.1: nesting deeper than 128")
  assert "rendered control uses lowercase \\u00xx"
    (renderCanonical (JStr "\x00\x1f\"\\") == "\"\\u0000\\u001f\\\"\\\\\"")
  assert "rendered object sorts keys by code point"
    (renderCanonical (JObj [("b", JNum 0), ("a", JNum 1)]) == "{\"a\":1,\"b\":0}")
  assert "rendered astral characters stay raw UTF-8"
    (renderCanonical (JStr "\x10000\xE000") == "\"\x10000\xE000\"")
  assert "raw unicode round-trips byte-exactly"
    (parseCanonical (renderCanonical (JStr "λ😀")) == Right (JStr "λ😀"))
  where
    nested :: Int -> JVal -> JVal
    nested 0 value = value
    nested depth value = JArr [nested (depth - 1) value]

-- | Missing-key and tampered-value refusals with matching diagnostics.
-- Dropping any wrapper key fails the exact V1 key-set gate; every tampered
-- scalar keeps its established staged-order diagnostic.
missingAndTamperedRefusals :: IO ()
missingAndTamperedRefusals = do
  mapM_ missing ["entry", "links", "format", "program_sha256", "version"]
  refusedAs "empty format keeps its diagnostic"
    "export format: unexpected or missing value"
    (tampered "format" (JStr ""))
  refusedAs "uppercase program_sha256 is refused"
    "export program_sha256: expected 64 lowercase hexadecimal characters"
    (tampered "program_sha256" (JStr (map toUpper programSha)))
  refusedAs "short program_sha256 is refused"
    "export program_sha256: expected 64 lowercase hexadecimal characters"
    (tampered "program_sha256" (JStr (take 63 programSha)))
  refusedAs "non-hex program_sha256 is refused"
    "export program_sha256: expected 64 lowercase hexadecimal characters"
    (tampered "program_sha256" (JStr ('q' : drop 1 programSha)))
  refusedAs "numeric version 2 is refused"
    "export: version must be numeric 1"
    (tampered "version" (JNum 2))
  refusedAs "string version is refused"
    "export: version must be numeric 1"
    (tampered "version" (JStr "1"))
  refusedAs "non-string entry is refused"
    "export entry: expected a string"
    (tampered "entry" (JNum 0))
  refusedAs "array entry keeps its entry.json diagnostic"
    "entry.json: expected an object"
    (tampered "entry" (JStr "[]"))
  refusedAs "numeric entry keeps its entry.json diagnostic"
    "entry.json: expected an object"
    (tampered "entry" (JStr "0"))
  refusedAs "keyless entry object keeps its entry.json diagnostic"
    "entry.json: object keys do not match the V1 schema"
    (tampered "entry" (JStr "{}"))
  refusedAs "schema 2 keeps its diagnostic"
    "entry.json: schema must be numeric 1"
    (planMetadataTransport (encode (validExport (entryValue (JNum 2)) [linkPair])))
  refusedAs "io false keeps its diagnostic"
    "entry.json: io must be true"
    (planMetadataTransport (encode (validExport entryIoFalse [linkPair])))
  refusedAs "link without path keeps its diagnostic"
    "export link: object keys do not match the V1 schema"
    (planMetadataTransport (encode (wrapLinks [JObj [("metadata", JStr metadata)]])))
  refusedAs "empty link path is refused"
    "export link path is unsafe or not a .link.json name"
    (planMetadataTransport (encode (linkExport "" (JStr metadata))))
  refusedAs "absolute link path is refused"
    "export link path is unsafe or not a .link.json name"
    (planMetadataTransport (encode (linkExport "/hs/main/Main.link.json" (JStr metadata))))
  refusedAs "wrong link suffix is refused"
    "export link path is unsafe or not a .link.json name"
    (planMetadataTransport (encode (linkExport "hs/main/Main.json" (JStr metadata))))
  refusedAs "non-string link metadata is refused"
    "export link metadata: expected a string"
    (planMetadataTransport (encode (linkExport "hs/main/Main.link.json" (JNum 0))))
  where
    good = validExport defaultEntry [linkPair]
    linkPair = ("hs/main/Main.link.json", renderCanonical mainLink)
    metadata = renderCanonical mainLink
    entryIoFalse = JObj
      [ ("declaring_module", JStr "Main"), ("entry", rootId)
      , ("io", JBool False), ("schema", JNum 1)
      ]
    tampered name value = planMetadataTransport (encode (replaceField name value good))
    linkExport path metadataValue =
      wrapLinks [JObj [("metadata", metadataValue), ("path", JStr path)]]
    wrapLinks links = JObj
      [ ("entry", JStr (renderCanonical defaultEntry))
      , ("format", JStr "ghc-jvm-metadata-prune-export")
      , ("links", JArr links)
      , ("program_sha256", JStr programSha)
      , ("version", JNum 1)
      ]
    missing name = refusedAs ("missing " ++ name)
      "export: object keys do not match the V1 schema"
      (planMetadataTransport (encode (dropField name good)))
    refusedAs label expected result = assert label (result == Left expected)
    replaceField name replacement (JObj fields) =
      JObj [(key, if key == name then replacement else value) | (key, value) <- fields]
    replaceField _ _ (JArr values) = JArr values
    replaceField _ _ (JStr text) = JStr text
    replaceField _ _ (JNum number) = JNum number
    replaceField _ _ (JBool flag) = JBool flag
    dropField name (JObj fields) =
      JObj [(key, value) | (key, value) <- fields, key /= name]
    dropField _ (JArr values) = JArr values
    dropField _ (JStr text) = JStr text
    dropField _ (JNum number) = JNum number
    dropField _ (JBool flag) = JBool flag

-- | Skeleton parity: reachability resolved over compact per-link skeletons
-- agrees exactly with reachability over the full originals, for both the
-- accepted decision and the refusal diagnostic. The render pass always
-- re-reads full originals, so this pins the index projection, not output.
skeletonReachParity :: IO ()
skeletonReachParity = do
  agreeOn "accepted single-module export" [("hs/main/Main.link.json", mainLink)]
  agreeOn "accepted two-module export"
    [ ("hs/main/Main.link.json", mainLink)
    , ("hs/unused/Unused.link.json", unusedLink)
    ]
  refuseSame "duplicate binding identity"
    [ ("hs/main/Main.link.json", mainLink)
    , ("hs/other/Other.link.json", dupModuleLink)
    ]
  where
    agreeOn label pairs = do
      (entry, full) <- parseLinksOf label pairs
      assert (label ++ ": export is accepted") (not (isLeft (analyzeReachability entry full)))
      let slim = map slimLinkForIndex full
      assert (label ++ ": skeleton reachability agrees") (analyzeReachability entry slim == analyzeReachability entry full)
    refuseSame label pairs = do
      (entry, full) <- parseLinksOf label pairs
      let slim = map slimLinkForIndex full
          fullOutcome = analyzeReachability entry full
      assert (label ++ ": full input is refused") (isLeft fullOutcome)
      assert (label ++ ": skeleton refusal matches") (analyzeReachability entry slim == fullOutcome)
    parseLinksOf label pairs = do
      let raw = encode (validExport defaultEntry [(path, renderCanonical link) | (path, link) <- pairs])
      outer <- case decodeTransportOuter raw of
        Left why -> ioError (userError (label ++ ": export refused: " ++ why))
        Right value -> pure value
      entry <- case transportEntrySized outer of
        Left why -> ioError (userError (label ++ ": entry sized refused: " ++ why))
        Right (entryText, _) -> case transportParseDocument "entry.json" entryText of
          Left why -> ioError (userError (label ++ ": entry parse refused: " ++ why))
          Right doc -> case transportCheckRoundTrip "entry.json" doc of
            Left why -> ioError (userError (label ++ ": entry roundtrip refused: " ++ why))
            Right value -> pure value
      rawLinks <- case transportLinkValues outer of
        Left why -> ioError (userError (label ++ ": links refused: " ++ why))
        Right values -> pure values
      full <- mapM (parseFull label) rawLinks
      pure (entry, full)
    parseFull label rawLink = case transportLinkSized rawLink of
      Left why -> ioError (userError (label ++ ": link sized refused: " ++ why))
      Right (path, linkText, _) -> case transportParseDocument ("link " ++ path) linkText of
        Left why -> ioError (userError (label ++ ": link parse refused: " ++ why))
        Right doc -> case transportCheckRoundTrip ("link " ++ path) doc of
          Left why -> ioError (userError (label ++ ": link roundtrip refused: " ++ why))
          Right value -> pure value
    dupModuleLink = case mainLink of
      JObj fields ->
        JObj [(if key == "module" then ("module", JStr "Other") else (key, value)) | (key, value) <- fields]
      other -> other

-- | Compact-vs-legacy parity on the fixture corpus: the compact parser
-- accepts exactly the legacy language with identical diagnostics and
-- byte-exact rendering, reachability/filtering agree decision-for-decision
-- (including counts and refusal strings), per-link renders are
-- byte-identical, and the compact end-to-end route emits exactly the
-- legacy staged route's bytes, including refusals.
compactParityRows :: IO ()
compactParityRows = do
  parserByteParity
  reachFilterParity
  linkRenderParity
  stagedPlanParity
  where
    parserByteParity = do
      mapM_ checkSample parserSamples
      mapM_ checkSample
        [ renderCanonical defaultEntry
        , renderCanonical mainLink
        , renderCanonical unusedLink
        ]
    checkSample source = do
      let text = Text.pack source
          legacy = case parseCanonical source of
            Left why -> Left ("test: " ++ why)
            Right value -> Right value
          compactParsed = parseCompactDocument "test" text
          compact = compactParsed >>= compactToJVal
      assert ("compact parser agrees with legacy on " ++ take 28 source)
        (compact == legacy)
      case (legacy, compactParsed) of
        (Right legacyValue, Right compactValue) ->
          assert ("compact render is byte-exact on " ++ take 28 source)
            (renderCompactCanonical compactValue == encode legacyValue)
        _ -> pure ()
    parserSamples =
      [ "null"
      , "true"
      , "false"
      , "0"
      , "2147483647"
      , "2147483648"
      , "01"
      , "1.0"
      , "\"plain text\""
      , "\"quote: \\\" slash: \\\\ nul: \\u0000\""
      , "{\"a\\u0001\":0,\"a0\":1}"
      , renderCanonical (JObj [("\xE000", JNum 0), ("\x10000", JNum 1)])
      , "{\"\x10000\":0,\"\xE000\":1}"
      , "\"bad \\n escape\""
      , "\"bad \\u0020 escape\""
      , "[\"trailing\"]x"
      , "\"" ++ ['\x1F600'] ++ "\"x"
      , "\xFEFF{}"
      , replicate 128 '[' ++ "0" ++ replicate 128 ']'
      , replicate 129 '[' ++ "0" ++ replicate 129 ']'
      ]

    reachFilterParity = do
      entryC <- mustParseCompact "entry" (renderCanonical defaultEntry)
      mainC <- mustParseCompact "main" (renderCanonical mainLink)
      unusedC <- mustParseCompact "unused" (renderCanonical unusedLink)
      legacyReach <- case analyzeReachability defaultEntry [mainLink, unusedLink] of
        Left why -> ioError (userError ("legacy fixture reachability refused: " ++ why))
        Right value -> pure value
      compactReach <- case analyzeCompactLinks entryC [mainC, unusedC] of
        Left why -> ioError (userError ("compact fixture reachability refused: " ++ why))
        Right value -> pure value
      let legacyKeys = Set.fromList (reachableKeys legacyReach)
          compactKeys = compactReachableKeys compactReach
      assert "compact reachable set matches legacy" (compactKeys == legacyKeys)
      let legacyDup =
            fmap (Set.toAscList . Set.fromList . reachableKeys)
              (analyzeReachability defaultEntry [mainLink, mainLink])
          compactDup =
            fmap (Set.toAscList . compactReachableKeys)
              (analyzeCompactLinks entryC [mainC, mainC])
      assert "compact duplicate-module refusal matches legacy"
        (isLeft compactDup && compactDup == legacyDup)

    linkRenderParity = do
      entryC <- mustParseCompact "entry" (renderCanonical defaultEntry)
      mainC <- mustParseCompact "main" (renderCanonical mainLink)
      unusedC <- mustParseCompact "unused" (renderCanonical unusedLink)
      compactReach <- case analyzeCompactLinks entryC [mainC, unusedC] of
        Left why -> ioError (userError ("compact fixture reachability refused: " ++ why))
        Right value -> pure value
      legacyReach <- case analyzeReachability defaultEntry [mainLink, unusedLink] of
        Left why -> ioError (userError ("legacy fixture reachability refused: " ++ why))
        Right value -> pure value
      let compactKeys = compactReachableKeys compactReach
          legacyKeys = Set.fromList (reachableKeys legacyReach)
      (compactKept, compactCounts) <- case filterCompactLinks compactKeys [mainC, unusedC] of
        Left why -> ioError (userError ("compact filter refused: " ++ why))
        Right value -> pure value
      (legacyKept, legacyCounts) <- case filterPrunedLinks legacyKeys [mainLink, unusedLink] of
        Left why -> ioError (userError ("legacy filter refused: " ++ why))
        Right value -> pure value
      assert "compact filter counts match legacy" (compactCounts == legacyCounts)
      assert "compact filtered documents match legacy byte-exactly"
        (map renderCompactCanonical compactKept == map encode legacyKept)
      let pairs =
            zip3 ["hs/main/Main.link.json", "hs/unused/Unused.link.json"] legacyKept compactKept
      mapM_ checkLink pairs
    checkLink (path, legacyValue, compactValue) =
      assert ("compact link render matches legacy for " ++ path)
        (renderCompactLink path compactValue == renderLinkBytes path legacyValue)

    stagedPlanParity = do
      let single = encode (validExport defaultEntry
            [("hs/main/Main.link.json", renderCanonical mainLink)])
          double = encode (validExport defaultEntry
            [ ("hs/main/Main.link.json", renderCanonical mainLink)
            , ("hs/unused/Unused.link.json", renderCanonical unusedLink)])
          boolSchema = encode (validExport (entryValue (JBool True)) [])
          badInner = encode (validExport defaultEntry
            [("hs/main/Main.link.json", " " ++ renderCanonical mainLink)])
      assertStaged "single-module export" single
      assertStaged "two-module export" double
      assertStaged "boolean-schema entry refusal" boolSchema
      assertStaged "non-canonical inner link refusal" badInner
    assertStaged label bytes = do
      legacy <- legacyStagedPlanBytes bytes
      assert ("compact route matches legacy staged route on " ++ label)
        (planMetadataTransport bytes == legacy)

-- | Projected reachability agrees decision-for-decision with the legacy and
-- DOM-compact analyses: the same reachable keys on accepted fixtures and
-- the same diagnostic on every refused shape (duplicate manifest, wrong
-- declarer, missing constructor, duplicate binding, missing static
-- definition, missing refs array, ambiguous flush roots, plus the static
-- edge, last-valid-definition, addr and flush acceptance shapes). Filtering
-- agreement at scale is pinned by byte parity in 'projectedScaleParity'.
projectedReachParity :: IO ()
projectedReachParity = do
  agreeOn defaultEntry "accepted two-module export"
    [("hs/main/Main.link.json", mainLink), ("hs/unused/Unused.link.json", unusedLink)]
  refuseSame defaultEntry "duplicate binding identity"
    [ ("hs/main/Main.link.json", mainLink)
    , ("hs/other/Other.link.json", dupModuleLink)
    ]
  refuseSame otherEntry "undeclared root" [("hs/main/Main.link.json", mainLink)]
  refuseSame defaultEntry "missing constructor" [("hs/main/Main.link.json", noCtorLink)]
  refuseSame defaultEntry "duplicate manifest"
    [("hs/main/Main.link.json", mainLink), ("hs/main/Main.link.json", mainLink)]
  refuseSame defaultEntry "reachable static without a definition"
    [("hs/main/Main.link.json", staticOrphanLink)]
  refuseSame defaultEntry "reachable function without a refs array"
    [("hs/main/Main.link.json", refsLessLink)]
  refuseSame defaultEntry "ambiguous flush roots"
    [ ("hs/main/Main.link.json", mainLink)
    , ("hs/toph/TopHandler.link.json", ambiguousFlushLink)
    ]
  agreeOnKeys "static arg edge" [staticEdgeLink] 2
  agreeOnKeys "addr root resolves alone" [addrLink] 1
  agreeOnKeys "flush root joins entry root" [mainLink, flushLink] 2
  where
    otherEntry = JObj
      [ ("declaring_module", JStr "Other")
      , ("entry", rootId)
      , ("io", JBool True)
      , ("schema", JNum 1)
      ]
    -- The root binding references a constructor identity while the
    -- constructors table is empty, so both the legacy and the projected
    -- reachability analyses must refuse with the missing-constructor
    -- diagnostic (mirroring the older compact 'noCtorLinkJ' fixture).
    -- Merely emptying an already-empty constructors array is a no-op that
    -- both sides accept.
    noCtorLink = case mainLink of
      JObj fields -> JObj (map replaceField fields)
      other -> other
    replaceField (key, value)
      | key == "constructors" = (key, JArr [])
      | key == "bindings" = (key, JArr [ctorRefBinding, deadBinding])
      | otherwise = (key, value)
    ctorId = JObj
      [ ("entity", JStr "constructor"), ("module", JStr "Main")
      , ("name", JStr "C"), ("ns", JStr "v"), ("unit", JStr "main")
      ]
    ctorRefBinding = JObj
      [ ("id", rootId), ("kind", JStr "static"), ("refs", JArr [ctorId]) ]
    dupModuleLink = case mainLink of
      JObj fields ->
        JObj [(if key == "module" then ("module", JStr "Other") else (key, value)) | (key, value) <- fields]
      other -> other
    staticOrphanLink = JObj
      [ ("bindings", JArr [JObj [("id", rootId), ("kind", JStr "static"), ("refs", JArr [])]])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Main")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr [])
      , ("version", JNum 3)
      ]
    refsLessLink = JObj
      [ ("bindings", JArr [JObj [("id", rootId), ("kind", JStr "function")]])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Main")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr [])
      , ("version", JNum 3)
      ]
    ambiguousFlushLink = JObj
      [ ("bindings", JArr [flushBinding, flushBindingW])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "GHC.Internal.TopHandler")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr [])
      , ("version", JNum 3)
      ]
    -- Same flush shape under a distinct identity (different namespace), so
    -- the index admits both rows and the root set is genuinely ambiguous.
    flushBindingW = JObj
      [ ("id", JObj
        [ ("entity", JStr "binding"), ("module", JStr "GHC.Internal.TopHandler")
        , ("name", JStr "flushStdHandles"), ("ns", JStr "w"), ("unit", JStr "main")
        ])
      , ("kind", JStr "function")
      , ("refs", JArr [])
      ]
    flushBinding = JObj
      [ ("id", JObj
        [ ("entity", JStr "binding"), ("module", JStr "GHC.Internal.TopHandler")
        , ("name", JStr "flushStdHandles"), ("ns", JStr "v"), ("unit", JStr "main")
        ])
      , ("kind", JStr "function")
      , ("refs", JArr [])
      ]
    flushLink = JObj
      [ ("bindings", JArr [flushBinding])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "GHC.Internal.TopHandler")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("version", JNum 3)
      ]
    staticEdgeLink = JObj
      [ ("bindings", JArr
        [ JObj [("id", rootId), ("kind", JStr "static"), ("refs", JArr [])]
        , JObj [("id", helperId), ("kind", JStr "function"), ("refs", JArr [])]
        ])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Main")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr
        [JObj [("args", JArr [JObj [("static", helperId)]]), ("id", rootId)]])
      , ("version", JNum 3)
      ]
    helperId = JObj
      [ ("entity", JStr "binding"), ("module", JStr "Main")
      , ("name", JStr "helper"), ("ns", JStr "v"), ("unit", JStr "main")
      ]
    addrLink = JObj
      [ ("bindings", JArr [JObj [("id", rootId), ("kind", JStr "addr")]])
      , ("constructors", JArr [])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Main")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr [])
      , ("version", JNum 3)
      ]
    agreeOn entry label pairs = do
      (entryC, links) <- projectLinksOf label entry pairs
      legacyReach <- case analyzeReachability entry (map snd links) of
        Left why -> ioError (userError (label ++ ": legacy fixture reachability refused: " ++ why))
        Right value -> pure value
      reach <- case analyzeProjectedLinks entryC (map fst links) of
        Left why -> ioError (userError (label ++ ": projected fixture reachability refused: " ++ why))
        Right value -> pure value
      assert (label ++ ": projected reachable set matches legacy")
        (Set.fromList (reachableKeys legacyReach) == compactReachableKeys reach)
    refuseSame entry label pairs = do
      (entryC, links) <- projectLinksOf label entry pairs
      let legacy = analyzeReachability entry (map snd links)
          projected = analyzeProjectedLinks entryC (map fst links)
      case (legacy, projected) of
        (Left legacyErr, Left projectedErr) ->
          assert (label ++ ": projected refusal matches legacy") (legacyErr == projectedErr)
        (Right _, Right _) ->
          ioError (userError (label ++ ": expected a refusal on both sides"))
        (Left legacyErr, Right _) ->
          ioError (userError (label ++ ": projected accepted legacy refusal: " ++ legacyErr))
        (Right _, Left projectedErr) ->
          ioError (userError (label ++ ": legacy accepted projected refusal: " ++ projectedErr))
    agreeOnKeys label links expected = do
      (entryC, projs) <- projectLinksOf label defaultEntry (map (\link -> ("hs/main/Main.link.json", link)) links)
      reach <- case analyzeProjectedLinks entryC (map fst projs) of
        Left why -> ioError (userError (label ++ ": projected refused: " ++ why))
        Right value -> pure value
      legacyReach <- case analyzeReachability defaultEntry (map snd projs) of
        Left why -> ioError (userError (label ++ ": legacy refused: " ++ why))
        Right value -> pure value
      assert (label ++ ": projected reachable set matches legacy")
        (Set.fromList (reachableKeys legacyReach) == compactReachableKeys reach)
      assert (label ++ ": reachable key count") (Set.size (compactReachableKeys reach) == expected)
    projectLinksOf label entry pairs = do
      entryC <- mustParseCompact "entry" (renderCanonical entry)
      projs <- mapM (projectLinkOf label) pairs
      pure (entryC, projs)
    projectLinkOf label (path, link) = do
      let source = renderCanonical link
      projected <- case projectCompactDocument ("link " ++ path) (Text.pack source) of
        Left why -> ioError (userError (label ++ ": projector refused fixture: " ++ why))
        Right value -> pure value
      pure (projected, link)

-- | The streaming splice renders byte-identically to the DOM renderer on
-- the fixture corpus: same plan bytes and same inner sizes.
splicedLinkRenderParity :: IO ()
splicedLinkRenderParity = do
  entryC <- mustParseCompact "entry" (renderCanonical defaultEntry)
  mainC <- mustParseCompact "main" (renderCanonical mainLink)
  unusedC <- mustParseCompact "unused" (renderCanonical unusedLink)
  mainProjection <- either (ioError . userError) pure
    (projectCompactDocument "main" (Text.pack (renderCanonical mainLink)))
  unusedProjection <- either (ioError . userError) pure
    (projectCompactDocument "unused" (Text.pack (renderCanonical unusedLink)))
  reach <- case analyzeProjectedLinks entryC [mainProjection, unusedProjection] of
    Left why -> ioError (userError ("projected fixture reachability refused: " ++ why))
    Right value -> pure value
  let reachedKeys = compactReachableKeys reach
  -- Compare the splice against the independently filtered DOM, preserving
  -- exact byte equality rather than comparing against unpruned inputs.
  filtered <- either (ioError . userError) (pure . fst)
    (filterCompactLinks reachedKeys [mainC, unusedC])
  case filtered of
    [filteredMain, filteredUnused] -> do
      checkLink reachedKeys "hs/main/Main.link.json" filteredMain mainLink
      checkLink reachedKeys "hs/unused/Unused.link.json" filteredUnused unusedLink
    _ -> ioError (userError "DOM filter changed link coverage")
  where
    checkLink linkKeys path compact legacy = do
      (splicedBytes, splicedSize, _) <-
        case renderSplicedLink linkKeys path (Text.pack (renderCanonical legacy)) of
          Left why -> ioError (userError ("splice refused fixture " ++ path ++ ": " ++ why))
          Right value -> pure value
      case renderCompactLink path compact of
        Left why -> ioError (userError ("DOM render refused fixture " ++ path ++ ": " ++ why))
        Right (domBytes, domSize) -> do
          assert ("spliced plan bytes match DOM render for " ++ path) (splicedBytes == domBytes)
          assert ("spliced inner size matches DOM size for " ++ path) (splicedSize == domSize)

-- | Types-shaped scale regression for the streaming pipeline: thousands of
-- bindings with reference chains, static definitions with dependency
-- edges, mixed addr/static/function kinds, constructor references,
-- escape-dense opaque fields and unreachable tails, with exact
-- kept/dropped counts by construction. Mid scale asserts byte
-- parity between the streaming route and the legacy staged route;
-- big scale asserts acceptance, exact counts and kept/dropped spots on the
-- streaming route alone (the legacy DOM route is not a scale oracle);
-- late-invalid and bad-path variants pin archive-order refusal.
projectedScaleParity :: IO ()
projectedScaleParity = do
  let mid = scaleExport 5 400 50
      midBytes = encode (validExport defaultEntry mid)
  midLegacy <- legacyStagedPlanBytes midBytes
  assert "mid scale keeps normal/legacy byte parity"
    (planMetadataTransport midBytes == midLegacy && not (isLeft midLegacy))
  let big = scaleExport 6 2000 200
      bigBytes = encode (validExport defaultEntry big)
  bigPlan <- accepted bigBytes
  assertScaleCounts bigPlan 6 2000 200
  assertScaleSpots bigPlan
  case planMetadataTransport (encode (validExport defaultEntry (scaleInvalidLink 3))) of
    Left why -> assert "late invalid link keeps archive-order refusal"
      (why == "link hs/scale/ScaleM3.link.json: V1.1: unexpected character ' '")
    Right _ -> ioError (userError "late invalid link was not refused")
  case planMetadataTransport (encode (validExport defaultEntry (scaleBadPathLink 4))) of
    Left why -> assert "scale path refusal keeps its diagnostic"
      (why == "export link path is unsafe or not a .link.json name")
    Right _ -> ioError (userError "scale bad path was not refused")
  where
    assertScaleCounts plan nLinks helpers dead = do
      counts <- case lookup "counts" (objectFields plan) of
        Just (JObj fields) -> pure fields
        _ -> ioError (userError "scale plan counts are missing")
      let perMainOrig = 1 + helpers + 1 + dead
          perOtherOrig = helpers + 1 + dead
          totalOrig = perMainOrig + (nLinks - 1) * perOtherOrig
          kept = totalOrig - nLinks * dead
          staticsPerLink = length [j | j <- [0 .. helpers - 1], j `mod` 3 == 0] + 2
          totalStatics = nLinks * staticsPerLink
          expect name value = assert ("scale " ++ name)
            (lookup name counts == Just (JStr (show value)))
      expect "modules" nLinks
      expect "original_bindings" totalOrig
      expect "kept_bindings" kept
      expect "original_static_defs" totalStatics
      expect "kept_static_defs" totalStatics
    assertScaleSpots plan = do
      links <- case lookup "links" (objectFields plan) of
        Just (JArr rows) -> pure rows
        _ -> ioError (userError "scale plan links are missing")
      documents <- mapM decodedMetadata links
      let bindingIds = [ident | document <- documents
            , Just (JArr rows) <- [lookup "bindings" (objectFields document)]
            , row <- rows, Just ident <- [lookup "id" (objectFields row)]]
      assert "scale plan keeps the entry root" (rootId `elem` bindingIds)
      assert "scale plan drops unreachable bindings"
        (scaleBindingId "ScaleM2" "d3" `notElem` bindingIds)
    decodedMetadata row = case lookup "metadata" (objectFields row) of
      Just (JStr bytes) -> parsed bytes
      _ -> ioError (userError "scale plan metadata is not a string")

-- | Synthetic Types-shaped export: link 0 declares Main with the entry
-- root, helpers form per-module reference chains joined by cross-module
-- root edges, every third helper is static with a static-definition edge
-- to its successor, one addr binding per link has no refs array, and dead
-- bindings are never referenced. Counts are exact by construction.
scaleExport :: Int -> Int -> Int -> [(String, String)]
scaleExport nLinks helpers dead =
  [(scalePath i, renderCanonical (scaleLink i)) | i <- [0 .. nLinks - 1]]
  where
    scalePath 0 = "hs/scale/Main.link.json"
    scalePath i = "hs/scale/ScaleM" ++ show i ++ ".link.json"
    scaleModule :: Int -> String
    scaleModule 0 = "Main"
    scaleModule i = "ScaleM" ++ show i
    scaleLink i = JObj
      [ ("bindings", JArr (scaleBindings i))
      , ("constructors", JArr [scaleCtor i c | c <- ["C0", "C1"]])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr (scaleModule i))
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr (scaleStatics i))
      , ("version", JNum 3)
      , ("zz_note", JStr ("quote-dense \"\\\\\" tail \x00 astral \x10000 end"))
      ]
    scaleBindings 0 =
      rootScaleBinding : scaleAddr 0 : scaleHelpers 0 ++ scaleDead 0
    scaleBindings i = scaleAddr i : scaleHelpers i ++ scaleDead i
    rootScaleBinding = JObj
      [ ("id", rootId)
      , ("kind", JStr "function")
      , ("refs", JArr (concatMap rootEdges [0 .. nLinks - 1]))
      ]
    rootEdges i = [JObj (scaleRefFields (scaleModule i) ("h0", RefBinding)), JObj (scaleRefFields (scaleModule i) ("addr0", RefBinding))]
    scaleAddr i = JObj
      [ ("id", scaleBindingId (scaleModule i) "addr0")
      , ("kind", JStr "addr")
      ]
    scaleHelpers i = [scaleHelper i j | j <- [0 .. helpers - 1]]
    scaleHelper i j = JObj
      [ ("id", scaleBindingId (scaleModule i) ("h" ++ show j))
      , ("kind", JStr (if j `mod` 3 == 0 then "static" else "function"))
      , ("refs", JArr (helperRefs i j))
      ]
    helperRefs i j
      | j < helpers - 1 =
          JObj (scaleRefFields (scaleModule i) ("h" ++ show (j + 1), RefBinding))
            : [JObj (scaleRefFields (scaleModule i) ("C0", RefCtor)) | j `mod` 5 == 0]
      | otherwise = []
    scaleDead i = [scaleDeadBinding i j | j <- [0 .. dead - 1]]
    scaleDeadBinding i j = JObj
      [ ("id", scaleBindingId (scaleModule i) ("d" ++ show j))
      , ("kind", JStr "function")
      , ("refs", JArr [])
      ]
    scaleStatics i =
      [scaleStatic i j | j <- [0 .. helpers - 1], j `mod` 3 == 0]
        ++ [JObj [("opaque_future", JBool True)], JStr "opaque static row"]
    scaleStatic i j = JObj
      [ ("args", JArr (staticArgs i j))
      , ("id", scaleBindingId (scaleModule i) ("h" ++ show j))
      ]
    staticArgs i j
      | j < helpers - 1 = [JObj [("static", scaleBindingId (scaleModule i) ("h" ++ show (j + 1)))]]
      | otherwise = []
    scaleCtor i c = JObj [("id", scaleCtorId (scaleModule i) c)]

-- | Binding identity object for the synthetic scale corpus.
scaleBindingId :: String -> String -> JVal
scaleBindingId modName bindName = JObj
  [ ("entity", JStr "binding"), ("module", JStr modName)
  , ("name", JStr bindName), ("ns", JStr "v"), ("unit", JStr "u")
  ]

-- | Constructor identity object for the synthetic scale corpus.
scaleCtorId :: String -> String -> JVal
scaleCtorId modName ctorName = JObj
  [ ("entity", JStr "constructor"), ("module", JStr modName)
  , ("name", JStr ctorName), ("ns", JStr "v"), ("unit", JStr "u")
  ]

data ScaleRefKind = RefBinding | RefCtor

-- | Reference object fields for the synthetic scale corpus.
scaleRefFields :: String -> (String, ScaleRefKind) -> [(String, JVal)]
scaleRefFields modName (target, kind) = case kind of
  RefBinding ->
    [ ("entity", JStr "binding"), ("module", JStr modName)
    , ("name", JStr target), ("ns", JStr "v"), ("unit", JStr "u")
    ]
  RefCtor ->
    [ ("entity", JStr "constructor"), ("module", JStr modName)
    , ("name", JStr target), ("ns", JStr "v"), ("unit", JStr "u")
    ]

-- | The mid-scale corpus with one late link replaced by blank metadata.
scaleInvalidLink :: Int -> [(String, String)]
scaleInvalidLink badIndex =
  [(path, if i == badIndex then " " else metadata) | (i, (path, metadata)) <- zip [0 :: Int ..] (scaleExport 6 200 20)]

-- | The mid-scale corpus with one link path made unsafe.
scaleBadPathLink :: Int -> [(String, String)]
scaleBadPathLink badIndex =
  [(if i == badIndex then "hs/scale/../Evil.link.json" else path, metadata)
    | (i, (path, metadata)) <- zip [0 :: Int ..] (scaleExport 6 200 20)]

mustParseCompact :: String -> String -> IO CompactValue
mustParseCompact label source = case parseCompactDocument label (Text.pack source) of
  Left why -> ioError (userError (label ++ " fixture refused: " ++ why))
  Right value -> pure value

-- | Map an accepted compact value back onto the legacy model for
-- agreement checks. The parser never produces 'CNull', so it has no
-- legacy image; anything else maps losslessly.
compactToJVal :: CompactValue -> Either String JVal
compactToJVal CNull = Left "compact null has no legacy value"
compactToJVal (CBool flag) = Right (JBool flag)
compactToJVal (CNum digits) = case readMaybe (Text.unpack digits) of
  Just n -> Right (JNum n)
  Nothing -> Left "compact number out of Int range"
compactToJVal (CStr text) = Right (JStr (Text.unpack text))
compactToJVal (CArr values) = JArr <$> mapM compactToJVal values
compactToJVal (CObj fields) = JObj <$> mapM pair fields
  where
    pair (key, value) = do
      decoded <- compactToJVal value
      pure (Text.unpack key, decoded)

-- | Atomic publication carries the real planned bytes. The collision section
-- above uses fixed strings; this row publishes an actual planned export,
-- reads it back byte-exactly, and still refuses a second writer while
-- removing every staging file.
atomicPublicationMatchingOutputs :: IO ()
atomicPublicationMatchingOutputs = do
  let exportBytes = encode (validExport defaultEntry [("hs/main/Main.link.json", renderCanonical mainLink)])
  plan <- accepted exportBytes
  planBytes <- case planMetadataTransport exportBytes of
    Left why -> ioError (userError ("valid export refused: " ++ why))
    Right value -> pure value
  directory <- getTemporaryDirectory
  staged <- makeBytesStage directory planBytes
  let destination = staged ++ ".final"
      cleanup = mapM_ removeIfPresent [staged, destination]
  (do
      publishStagedNoReplace staged destination
      published <- BS.readFile destination
      assert "published bytes match the planned bytes exactly" (published == planBytes)
      reread <- parsed (decodeUtf8 published)
      assert "published plan matches the accepted in-memory plan" (reread == plan)
      raced <- makeBytesStage directory (encodeText "second writer")
      racedOutcome <- try (publishStagedNoReplace raced destination) :: IO (Either IOException ())
      assert "second publication to the final path is refused" (isLeft racedOutcome)
      kept <- BS.readFile destination
      assert "first published bytes survive the refused race" (kept == planBytes)
      stageRemains <- doesFileExist raced
      assert "racing staging file is removed" (not stageRemains)
      existing <- outputAbsent destination
      assert "existing final output is refused" (isLeft existing)
      removeIfPresent staged)
    `finally` cleanup
  where
    makeBytesStage directory contents = do
      (path, handle) <- openBinaryTempFile directory "metadata-transport-plan-"
      BS.hPut handle contents
      hClose handle
      pure path
    removeIfPresent path = removeFile path `catch` (\(_ :: IOException) -> pure ())

-- | Full-input equality against the bound opaque export. P17 reference
-- numbers (timed wall 48.824s vs normal 54.212s, RTS 45.208CPU vs 47.353CPU,
-- alloc 94.6GB, residency 1.355GB vs 1.299GB, byte-identical 4201002B plans
-- SHA16 16fcb38e16edf13ab68cd9c80e89d53ddbee3c947ccc0b26a514a6987199ce14;
-- phases outer-parse 3.859, inner-decode/size 17.524, roundtrip 9.347,
-- reach/filter 5.434, render 4.034; -M384m is pinned by the native planner
-- argv assertion in NativePruneStageCheck) measured different work and are
-- not a speedup or an installed-route qualification. The 56MiB input itself
-- is caller-bound and never copied into the repo: set
-- GHC_JVM_OPAQUE_EXPORT_PATH to run the full-input equality, unset skips it
-- honestly. This check asserts file-cap admission and normal-vs-legacy
-- byte equality only; the 384MiB heap milestone belongs to the admitted
-- paired batch, which runs the actual helper under -M384m. This check
-- binary itself runs unbounded and proves no heap bound.
opaqueExportMilestoneBound :: IO ()
opaqueExportMilestoneBound = do
  assert "transport file cap admits the 56MiB opaque export class as a file"
    (validateTransportFileSize (56 * 1024 * 1024) == Right ())
  maybePath <- lookupEnv "GHC_JVM_OPAQUE_EXPORT_PATH"
  case maybePath of
    Nothing -> putStrLn "opaque export absent (GHC_JVM_OPAQUE_EXPORT_PATH unset): full-input equality skipped"
    Just path -> do
      bounded <- readBoundedInput transportFileCap path
      case bounded of
        Left failure -> ioError (userError ("opaque export selected but unreadable at " ++ path ++ " (" ++ show failure ++ "): full-input equality UNRUN"))
        Right input -> do
          let raw = rawBytes input
              size = toInteger (BS.length raw)
          assert "opaque export fits the 64MiB transport file cap" (size <= transportFileCap)
          assert "opaque export is exactly the bound 56261446-byte input" (size == 56261446)
          -- Exact digest identity of the bound input is still pending: the
          -- capped read plus the size gate blocks tiny-input substitution
          -- here, and the admitted paired batch binds the exact input SHA
          -- (5a2c14107672e8e3c9ec518a852ab9cf78eb5ae8e0faacf8ca64110c950f6117)
          -- before execution.
          normal <- case planMetadataTransport raw of
            Left why -> ioError (userError ("opaque export refused on the normal route: " ++ why))
            Right value -> pure value
          legacy <- legacyStagedPlanBytes raw
          assert "normal and legacy staged routes emit byte-identical plans" (legacy == Right normal)
          case Encoding.decodeUtf8' normal of
            Left why -> ioError (userError ("opaque plan is not UTF-8: " ++ show why))
            Right planText -> assert "opaque plan round-trips canonically"
              ((renderCanonical <$> parseCanonical (Text.unpack planText)) == Right (Text.unpack planText))

-- | Legacy-staged mirror of planMetadataTransport over the old full
-- composition (decodeTransportInner, planTransportReachability,
-- renderTransportPlan). Timing sinks to memory only; the byte output must
-- equal the normal two-pass route. This is full-versus-skeleton
-- graph/filter composition parity with shared rendering
-- (renderLinkBytes/assemblePlan), NOT an independent expected-bytes oracle
-- and NOT production timed CLI qualification: the retained P17 plan is the
-- independent expected bytes, and the admitted paired batch runs the
-- actual helper.
legacyStagedPlanBytes :: BS.ByteString -> IO (Either String BS.ByteString)
legacyStagedPlanBytes bytes = do
  timing <- newTimingLog
  let inputSize = toInteger (BS.length bytes)
      silent = timedPhaseWith (\_ -> pure ())
      outcome tag result = case result of
        Left _ -> ("refused", 0)
        Right _ -> (tag, inputSize)
  outerResult <- silent (Just timing) "outer_parse" inputSize (outcome "parsed")
    (pure (decodeTransportOuter bytes))
  case outerResult of
    Left why -> pure (Left why)
    Right outerValue -> do
      innerResult <- silent (Just timing) "inner" inputSize (outcome "inner")
        (pure (decodeTransportInner outerValue))
      case innerResult of
        Left why -> pure (Left why)
        Right parsedValue -> silent (Just timing) "render_output" inputSize bytesOutcome
          (pure (planTransportReachability parsedValue >>= renderTransportPlan))
  where
    bytesOutcome result = case result of
      Left _ -> ("refused", 0)
      Right rendered -> ("rendered", toInteger (BS.length rendered))

canonicalDecimal :: JVal -> Bool
canonicalDecimal (JStr []) = False
canonicalDecimal (JStr value@(first : _)) =
  not (null value) && all (\c -> c >= '0' && c <= '9') value
    && (value == "0" || first /= '0')
canonicalDecimal (JObj _) = False
canonicalDecimal (JArr _) = False
canonicalDecimal (JNum _) = False
canonicalDecimal (JBool _) = False

accepted :: BS.ByteString -> IO JVal
accepted bytes = case planMetadataTransport bytes of
  Left why -> ioError (userError ("valid export refused: " ++ why))
  Right planBytes -> case Encoding.decodeUtf8' planBytes of
    Left why -> ioError (userError ("plan is not UTF-8: " ++ show why))
    Right planText -> case parseCanonical (Text.unpack planText) of
      Left why -> ioError (userError ("plan is not canonical: " ++ why))
      Right value -> do
        assert "plan canonical round trip is byte-exact"
          (encode value == planBytes && renderCanonical value == Text.unpack planText)
        pure value

parsed :: String -> IO JVal
parsed text = case parseCanonical text of
  Left why -> ioError (userError ("invalid canonical JSON: " ++ why))
  Right value -> pure value

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

objectFields :: JVal -> [(String, JVal)]
objectFields (JObj fields) = fields
objectFields (JArr _) = []
objectFields (JStr _) = []
objectFields (JNum _) = []
objectFields (JBool _) = []

keys :: [(String, JVal)] -> [String]
keys = map fst

encode :: JVal -> BS.ByteString
encode = encodeText . renderCanonical

encodeRaw :: String -> BS.ByteString
encodeRaw = encodeText

encodeText :: String -> BS.ByteString
encodeText = Encoding.encodeUtf8 . Text.pack

decodeUtf8 :: BS.ByteString -> String
decodeUtf8 bytes = case Encoding.decodeUtf8' bytes of
  Left why -> error (show why)
  Right text -> Text.unpack text

replaceOnce :: String -> String -> String -> String
replaceOnce needle replacement source = case breakOn needle source of
  Nothing -> error ("test mutation target missing: " ++ needle)
  Just (before, after) -> before ++ replacement ++ after
  where
    breakOn _ [] = Nothing
    breakOn patternText input@(first : rest)
      | patternText `isPrefixOf` input = Just ([], drop (length patternText) input)
      | otherwise = do
          (before, after) <- breakOn patternText rest
          pure (first : before, after)

programSha :: String
programSha = replicate 64 'a'

validExport :: JVal -> [(String, String)] -> JVal
validExport entry links = JObj
  [ ("entry", JStr (renderCanonical entry))
  , ("format", JStr "ghc-jvm-metadata-prune-export")
  , ("links", JArr (map link links))
  , ("program_sha256", JStr programSha)
  , ("version", JNum 1)
  ]
  where
    link (path, metadata) = JObj [("metadata", JStr metadata), ("path", JStr path)]

defaultEntry :: JVal
defaultEntry = entryValue (JNum 1)

entryValue :: JVal -> JVal
entryValue schema = JObj
  [ ("declaring_module", JStr "Main")
  , ("entry", rootId)
  , ("io", JBool True)
  , ("schema", schema)
  ]

rootId, deadId :: JVal
rootId = JObj
  [ ("entity", JStr "binding"), ("module", JStr ":Main")
  , ("name", JStr "main"), ("ns", JStr "v"), ("unit", JStr "main")
  ]
deadId = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Main")
  , ("name", JStr "unused"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

rootBinding, deadBinding :: JVal
rootBinding = JObj
  [ ("id", rootId), ("kind", JStr "static"), ("refs", JArr []) ]
deadBinding = JObj
  [ ("id", deadId), ("kind", JStr "function"), ("refs", JArr []) ]

rootStatic, unkeyableStatic, nonObjectStatic :: JVal
rootStatic = JObj [("args", JArr []), ("id", rootId), ("opaque", JStr "keep")]
unkeyableStatic = JObj [("opaque_future", JBool True)]
nonObjectStatic = JStr "opaque static row"

mainLink, unusedLink :: JVal
mainLink = JObj
  [ ("bindings", JArr [rootBinding, deadBinding])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("future_opaque", JObj [("z", JBool True)])
  , ("module", JStr "Main")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("static_defs", JArr [rootStatic, deadStatic, unkeyableStatic, nonObjectStatic])
  , ("version", JNum 3)
  ]
  where
    deadStatic = JObj [("args", JArr []), ("id", deadId)]
unusedLink = JObj
  [ ("bindings", JArr [])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr "Unused")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("version", JNum 3)
  ]
