-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused planner, boundary, and owned-file publication controls.
module Main (main) where

import Control.Exception (IOException, catch, finally, try)
import Control.Monad (unless)
import Data.Char (chr)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPruneMain (outputAbsent, publishStagedNoReplace)
import MetadataPruneEnvelope (EnvelopeValue (..), decodeEnvelopeString, parseEnvelopeCanonical)
import MetadataPruneTransport
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (createSymbolicLink)

main :: IO ()
main = do
  positiveAndOpaqueRows
  orderedCoverage
  malformedRefusals
  stagedValidationOrder
  documentStageParityAndOrdering
  utf8SizeBoundaries
  outerParserParity
  exactSizeBoundaries
  canonicalCounts
  noClobberPublication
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
    (forceTransportOuter (Right undefined) == ())
  assert "inner timing boundary does not traverse already-validated payloads"
    (forceTransportParsed (Right undefined) == ())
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
    replaceField _ _ value = value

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
    replaceField _ _ value = value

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
          expectedBytes = toInteger (payloadBytes + 2) -- canonical JSON quotes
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

canonicalDecimal :: JVal -> Bool
canonicalDecimal (JStr []) = False
canonicalDecimal (JStr value@(first : _)) =
  not (null value) && all (\c -> c >= '0' && c <= '9') value
    && (value == "0" || first /= '0')
canonicalDecimal _ = False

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
objectFields _ = []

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
  , ("version", JNum 2)
  ]
  where
    deadStatic = JObj [("args", JArr []), ("id", deadId)]
unusedLink = JObj
  [ ("bindings", JArr [])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr "Unused")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("version", JNum 2)
  ]
