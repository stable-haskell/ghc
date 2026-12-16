-- SPDX-License-Identifier: Apache-2.0
-- | Focused parity checks for the 'MetadataPruneCompact' core against the
-- legacy staged API: parse/render agreement (accepted values, byte-exact
-- output, and every refusal diagnostic), reachability/filtering agreement
-- (reachable keys, roots, pruned documents, counts, refusal diagnostics),
-- link-render agreement and the preserved 32 MiB filtered-link size cap.
-- Fixture files passed as arguments must round-trip byte-exactly.
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata (JVal (..), parseCanonical, renderCanonical)
import MetadataPruneCompact
import MetadataPrunePlan (PruneCounts (..), PrunePlan (..), planMetadataPrune)
import MetadataPruneTransport (renderLinkBytes)
import MetadataReachability (Reachability (..))
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  parseRenderParity
  refusalParity
  projectorRefusalParity
  projectorAcceptShapes
  unicodeKeyOrder
  trailingOffsets
  reachFilterParity
  reachRefusalParity
  staticArgEdges
  lastValidDefinition
  addrOptionalRefs
  flushRoots
  displayRoots
  namedUnitEntry
  sizeCapParity
  mapM_ runFixtureFile args
  putStrLn "MetadataPruneCompactCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

encode :: JVal -> BS.ByteString
encode = Encoding.encodeUtf8 . Text.pack . renderCanonical

-- | Legacy value through canonical bytes into the compact core.
mustCompact :: String -> JVal -> IO CompactValue
mustCompact what value =
  case parseCompactDocument what (Text.pack (renderCanonical value)) of
    Left err -> ioError (userError (what ++ ": compact refused canonical legacy output: " ++ err))
    Right parsed -> pure parsed

-- | Compact value back to the legacy type for value agreement ('CNull'
-- never arises from parsing, so it has no legacy counterpart).
toJValCompact :: CompactValue -> Maybe JVal
toJValCompact CNull = Nothing
toJValCompact (CBool flag) = Just (JBool flag)
toJValCompact (CNum lexeme) = Just (JNum (accumulate 0 lexeme))
  where
    step total digit = total * 10 + ord digit - ord '0'
    -- Total: explicit strict tail recursion over digits (no bare 'foldl'').
    accumulate !total rest = case Text.uncons rest of
      Nothing -> total
      Just (digit, after) -> accumulate (step total digit) after
toJValCompact (CStr text) = Just (JStr (Text.unpack text))
toJValCompact (CArr values) = JArr <$> mapM toJValCompact values
toJValCompact (CObj fields) =
  JObj <$> mapM (\(key, value) -> (,) (Text.unpack key) <$> toJValCompact value) fields

-- | Every accepted legacy document parses compactly to the same value and
-- renders back to the same bytes.
parseRenderParity :: IO ()
parseRenderParity = do
  mapM_ (uncurry checkAccept) acceptCorpus
  assert "object renders keys sorted"
    (renderCompactCanonical (CObj [(Text.pack "b", CNum (Text.pack "0")), (Text.pack "a", CNum (Text.pack "1"))])
      == encode (JObj [("b", JNum 0), ("a", JNum 1)]))
  assert "control escapes render lowercase"
    (renderCompactCanonical (CStr (Text.pack "\x00\x1f\"\\")) == encode (JStr "\x00\x1f\"\\"))
  assert "astral characters render raw UTF-8"
    (renderCompactCanonical (CStr (Text.pack "\x10000\xE000")) == encode (JStr "\x10000\xE000"))
  assert "null renders" (renderCompactCanonical CNull == Encoding.encodeUtf8 (Text.pack "null"))
  where
    checkAccept label text = do
      legacy <- case parseCanonical text of
        Left err -> ioError (userError (label ++ ": legacy refused accept corpus: " ++ err))
        Right value -> pure value
      compact <- case parseCompactDocument "doc" (Text.pack text) of
        Left err -> ioError (userError (label ++ ": compact refused accept corpus: " ++ err))
        Right value -> pure value
      assert (label ++ ": values agree") (toJValCompact compact == Just legacy)
      assert (label ++ ": bytes agree") (renderCompactCanonical compact == encode legacy)

acceptCorpus :: [(String, String)]
acceptCorpus =
  [ ("zero", "0")
  , ("2^31-1", "2147483647")
  , ("two digits", "10")
  , ("true", "true")
  , ("false", "false")
  , ("empty string", "\"\"")
  , ("empty object", "{}")
  , ("empty array", "[]")
  , ("control escapes", "\"\\u0000\\u001f\"")
  , ("quote escapes", "\"\\\"\\\\\"")
  , ("unicode raw", "\"\955\128512\"")
  , ("astral raw", "\"\x10000\xE000\"")
  , ("sorted keys", "{\"a\":1,\"b\":0}")
  , ("unicode sorted keys", "{\"z\":0,\"\233\":1}")
  , ("astral sorted keys", "{\"\57344\":0,\"\65536\":1}")
  , ("nested", "[0,[1,{\"a\":true}]]")
  , ("depth 128 admitted", replicate 128 '[' ++ "0" ++ replicate 128 ']')
  ]

-- | Every legacy refusal is a compact refusal with the same diagnostic
-- (modulo the document-stage prefix).
refusalParity :: IO ()
refusalParity = mapM_ (uncurry checkRefuse) refusalCorpus
  where
    checkRefuse label text = case parseCanonical text of
      Right _ -> ioError (userError (label ++ ": legacy accepted a refusal case"))
      Left err -> assert label (parseCompactDocument "doc" (Text.pack text) == Left ("doc: " ++ err))

refusalCorpus :: [(String, String)]
refusalCorpus =
  [ ("empty", "")
  , ("blank", " ")
  , ("lone open brace", "{")
  , ("lone open bracket", "[")
  , ("lone quote", "\"")
  , ("unterminated string", "\"a")
  , ("unterminated escape", "\"\\")
  , ("short unicode escape", "\"\\u00")
  , ("non-control escape", "\"\\u0020\"")
  , ("uppercase hex escape", "\"\\u001F\"")
  , ("short named escape", "\"\\n\"")
  , ("lone surrogate escape", "\"\\uD800\"")
  , ("raw control", "\"\SOH\"")
  , ("byte-order mark", "\xFEFF{}")
  , ("trailing input", "\"a\"x")
  , ("null", "null")
  , ("null prefix", "nul")
  , ("true prefix", "tru")
  , ("capitalized", "True")
  , ("negative", "-1")
  , ("leading zero", "01")
  , ("fraction", "1.0")
  , ("exponent", "1e0")
  , ("2^31", "2147483648")
  , ("long number", "99999999999")
  , ("trailing comma", "[1,]")
  , ("missing comma", "[1 2]")
  , ("trailing member comma", "{\"a\":1,}")
  , ("missing value", "{\"a\"}")
  , ("truncated object", "{\"a\":1")
  , ("non-key", "{:1}")
  , ("missing colon", "{\"a\";1}")
  , ("unsorted keys", "{\"b\":0,\"a\":1}")
  , ("unicode unsorted keys", "{\"\233\":1,\"z\":0}")
  , ("astral unsorted keys", "{\"\65536\":1,\"\57344\":0}")
  , ("trailing after object", "{\"a\":1}  ")
  , ("trailing after array", "[0]xyz")
  , ("trailing after multibyte", "\"\233\"!")
  , ("duplicate keys", "{\"a\":1,\"a\":2}")
  , ("depth 129", replicate 129 '[' ++ "0" ++ replicate 129 ']')
  ]

-- | The streaming projector refuses exactly the DOM parser's language with
-- the same diagnostic (modulo the document-stage prefix): the validation
-- walk that gates every projection agrees with 'parseCompactDocument' on
-- the full refusal corpus, so the production index path can never admit an
-- input the DOM pipeline refuses, or refuse one it admits.
projectorRefusalParity :: IO ()
projectorRefusalParity = mapM_ (uncurry checkRefuse) refusalCorpus
  where
    checkRefuse label text = case parseCanonical text of
      Right _ -> ioError (userError (label ++ ": legacy accepted a projector refusal case"))
      Left err -> assert (label ++ ": projector refuses with the DOM diagnostic")
        (projectCompactDocument "test" (Text.pack text) == Left ("test: " ++ err))

-- | The projector accepts manifest shapes and extracts the indexed
-- envelope: declaring module, binding and constructor counts.
projectorAcceptShapes :: IO ()
projectorAcceptShapes = do
  checkLink "main" mainLinkJ "Main" 2 1
  checkLink "util" utilLinkJ "Util" 1 0
  where
    checkLink label link expectedModule expectedBindings expectedCtors =
      case projectCompactDocument label (Text.pack (renderCanonical link)) of
        Left err -> ioError (userError (label ++ ": projector refused a fixture: " ++ err))
        Right projected -> do
          assert (label ++ ": projected module") (plModule projected == Text.pack expectedModule)
          assert (label ++ ": projected bindings")
            (length (plBindings projected) == expectedBindings)
          assert (label ++ ": projected constructors")
            (length (plConstructors projected) == expectedCtors)

-- | Non-ASCII keys order by code point on both sides, and each refusal
-- diagnostic names the offending key.
unicodeKeyOrder :: IO ()
unicodeKeyOrder = do
  checkAcceptPair "unicode sorted keys" "{\"z\":0,\"\233\":1}"
  checkAcceptPair "astral sorted keys" "{\"\57344\":0,\"\65536\":1}"
  checkBothRefuse "unicode unsorted keys" "{\"\233\":1,\"z\":0}"
  checkBothRefuse "astral unsorted keys" "{\"\65536\":1,\"\57344\":0}"
  where
    checkAcceptPair label text = do
      legacy <- case parseCanonical text of
        Left err -> ioError (userError (label ++ ": legacy refused: " ++ err))
        Right value -> pure value
      compact <- case parseCompactDocument "doc" (Text.pack text) of
        Left err -> ioError (userError (label ++ ": compact refused: " ++ err))
        Right value -> pure value
      assert (label ++ ": values agree") (toJValCompact compact == Just legacy)
      assert (label ++ ": bytes agree") (renderCompactCanonical compact == encode legacy)
    checkBothRefuse label text =
      case (parseCanonical text, parseCompactDocument "doc" (Text.pack text)) of
        (Left legacyErr, Left compactErr) ->
          assert (label ++ ": diagnostics agree") (compactErr == "doc: " ++ legacyErr)
        (Right _, _) -> ioError (userError (label ++ ": legacy accepted unsorted keys"))
        (_, Right _) -> ioError (userError (label ++ ": compact accepted unsorted keys"))

-- | Trailing bytes report the exact consumed offset in characters (not
-- bytes or UTF-16 units): the multibyte row pins character-based counting.
trailingOffsets :: IO ()
trailingOffsets = mapM_ checkRow rows
  where
    rows :: [(String, Int)]
    rows =
      [ ("\"a\"x", 3)
      , ("{\"a\":1}  ", 7)
      , ("[0]xyz", 3)
      , ("\"\233\"!", 3)
      ]
    checkRow (text, offset) =
      assert ("trailing offset " ++ show offset ++ ": " ++ text)
        (parseCompactDocument "doc" (Text.pack text)
          == Left ("doc: V1.1: trailing input at offset " ++ show offset))

-- ------------------------------------------------------------ graph fixtures

rootIdJ, deadIdJ, ctorIdJ :: JVal
rootIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr ":Main")
  , ("name", JStr "main"), ("ns", JStr "v"), ("unit", JStr "main")
  ]
deadIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Main")
  , ("name", JStr "unused"), ("ns", JStr "v"), ("unit", JStr "main")
  ]
ctorIdJ = JObj
  [ ("entity", JStr "constructor"), ("module", JStr "Main")
  , ("name", JStr "C"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

entryJ :: JVal
entryJ = JObj
  [ ("declaring_module", JStr "Main")
  , ("entry", rootIdJ)
  , ("io", JBool True)
  , ("schema", JNum 1)
  ]

rootBindingJ, deadBindingJ :: JVal
rootBindingJ = JObj
  [ ("id", rootIdJ), ("kind", JStr "static"), ("refs", JArr [ctorIdJ]) ]
deadBindingJ = JObj
  [ ("id", deadIdJ), ("kind", JStr "function"), ("refs", JArr []) ]

mainLinkJ :: JVal
mainLinkJ = JObj
  [ ("bindings", JArr [rootBindingJ, deadBindingJ])
  , ("constructors", JArr [JObj [("id", ctorIdJ)]])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr "Main")
  , ("note", JStr "caf\xE9 \x2603 \x10000")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("static_defs", JArr [rootStaticJ, unkeyableJ, nonObjectJ])
  , ("version", JNum 3)
  ]
  where
    rootStaticJ = JObj [("args", JArr []), ("id", rootIdJ), ("opaque", JStr "keep")]
    unkeyableJ = JObj [("opaque_future", JBool True)]
    nonObjectJ = JStr "opaque static row"

utilIdJ :: JVal
utilIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Util")
  , ("name", JStr "helper"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

utilLinkJ :: JVal
utilLinkJ = JObj
  [ ("bindings", JArr [JObj [("id", utilIdJ), ("kind", JStr "function"), ("refs", JArr [])]])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr "Util")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("version", JNum 3)
  ]

-- | The two-link pipeline agrees on reachable keys, roots, pruned
-- documents, counts and per-link plan bytes.
reachFilterParity :: IO ()
reachFilterParity = do
  cEntry <- mustCompact "entry" entryJ
  cMain <- mustCompact "link" mainLinkJ
  cUtil <- mustCompact "link" utilLinkJ
  legacyPlan <- case planMetadataPrune entryJ [mainLinkJ, utilLinkJ] of
    Left err -> ioError (userError ("legacy plan refused fixtures: " ++ err))
    Right plan -> pure plan
  reach <- case analyzeCompactLinks cEntry [cMain, cUtil] of
    Left err -> ioError (userError ("compact reachability refused fixtures: " ++ err))
    Right resolved -> pure resolved
  assert "reachable keys agree"
    (Set.fromList (reachableKeys (planReachability legacyPlan)) == compactReachableKeys reach)
  assert "root keys agree"
    (Set.fromList (rootKeys (planReachability legacyPlan)) == Set.fromList (compactRootKeys reach))
  (cPruned, cCounts) <- case filterCompactLinks (compactReachableKeys reach) [cMain, cUtil] of
    Left err -> ioError (userError ("compact filter refused fixtures: " ++ err))
    Right pruned -> pure pruned
  assert "pruned links agree"
    (map encode (prunedLinks legacyPlan) == map renderCompactCanonical cPruned)
  assert "counts agree" (pruneCounts legacyPlan == cCounts)
  assert "counts pinned" (cCounts == PruneCounts 2 3 1 3 3)
  let rendered = zip3 ["hs/main/Main.link.json", "hs/util/Util.link.json"] (prunedLinks legacyPlan) cPruned
  mapM_ checkLinkRender rendered
  where
    checkLinkRender (path, legacy, compact) =
      assert ("link render agrees: " ++ path) (renderLinkBytes path legacy == renderCompactLink path compact)

-- | Graph refusals carry the same diagnostic on both sides.
reachRefusalParity :: IO ()
reachRefusalParity = do
  checkBoth "duplicate manifest" entryJ [mainLinkJ, mainLinkJ]
  checkBoth "undeclared root" otherEntryJ [mainLinkJ]
  checkBoth "missing constructor" entryJ [noCtorLinkJ]
  checkBoth "duplicate binding" entryJ [dupBindingLinkJ]
  where
    otherEntryJ = JObj
      [ ("declaring_module", JStr "Other")
      , ("entry", rootIdJ)
      , ("io", JBool True)
      , ("schema", JNum 1)
      ]
    noCtorLinkJ = setField "constructors" (JArr []) mainLinkJ
    dupBindingLinkJ = setField "bindings" (JArr [rootBindingJ, rootBindingJ]) mainLinkJ
    checkBoth label entry links = do
      cEntry <- mustCompact "entry" entry
      cLinks <- mapM (mustCompact "link") links
      let legacy = planMetadataPrune entry links
          compact = analyzeCompactLinks cEntry cLinks
      case (legacy, compact) of
        (Left legacyErr, Left compactErr) ->
          assert (label ++ ": diagnostics agree") (legacyErr == compactErr)
        (Right _, Right _) ->
          ioError (userError (label ++ ": expected a refusal on both sides"))
        (Left legacyErr, Right _) ->
          ioError (userError (label ++ ": compact accepted legacy refusal: " ++ legacyErr))
        (Right _, Left compactErr) ->
          ioError (userError (label ++ ": legacy accepted compact refusal: " ++ compactErr))

setField :: String -> JVal -> JVal -> JVal
setField key value (JObj fields) = JObj (map replace fields)
  where
    replace (name, _) | name == key = (name, value)
    replace other = other
setField _ _ other = other

helperIdJ :: JVal
helperIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr "Main")
  , ("name", JStr "helper"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

flushIdJ :: JVal
flushIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr "GHC.Internal.TopHandler")
  , ("name", JStr "flushStdHandles"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

displayIdJ :: JVal
displayIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr "GHC.Internal.Exception.Type")
  , ("name", JStr "displayExceptionWithInfo"), ("ns", JStr "v"), ("unit", JStr "main")
  ]

-- | A one-binding link in the given module carrying the given binding id.
namedRootLink :: String -> JVal -> JVal
namedRootLink moduleName bindingId = JObj
  [ ("bindings", JArr [JObj [("id", bindingId), ("kind", JStr "function"), ("refs", JArr [])]])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr moduleName)
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("version", JNum 3)
  ]

-- | A one-module link whose root static binding carries the given
-- static definition rows.
staticTestLink :: [JVal] -> JVal
staticTestLink staticRows = JObj
  [ ("bindings", JArr [staticRootJ, helperBindingJ])
  , ("constructors", JArr [])
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr "Main")
  , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
  , ("static_defs", JArr staticRows)
  , ("version", JNum 3)
  ]
  where
    staticRootJ = JObj [("id", rootIdJ), ("kind", JStr "static"), ("refs", JArr [])]
    helperBindingJ = JObj [("id", helperIdJ), ("kind", JStr "function"), ("refs", JArr [])]

-- | Run the legacy plan and the compact analysis together, pinning
-- reachable-key agreement between the two sides.
mustReach :: String -> JVal -> [JVal] -> IO (PrunePlan, CompactReach)
mustReach label entry links = do
  legacy <- case planMetadataPrune entry links of
    Left err -> ioError (userError (label ++ ": legacy refused: " ++ err))
    Right plan -> pure plan
  cEntry <- mustCompact "entry" entry
  cLinks <- mapM (mustCompact "link") links
  reach <- case analyzeCompactLinks cEntry cLinks of
    Left err -> ioError (userError (label ++ ": compact refused: " ++ err))
    Right resolved -> pure resolved
  assert (label ++ ": reachable keys agree")
    (Set.fromList (reachableKeys (planReachability legacy)) == compactReachableKeys reach)
  pure (legacy, reach)

-- | A static definition 'args' entry with a binding identity pulls that
-- binding into the reachable set on both sides.
staticArgEdges :: IO ()
staticArgEdges = do
  let staticRow = JObj [("args", JArr [JObj [("static", helperIdJ)]]), ("id", rootIdJ)]
  (_, reach) <- mustReach "static-args" entryJ [staticTestLink [staticRow]]
  assert "static arg target is reachable" (Set.size (compactReachableKeys reach) == 2)

-- | When several valid static definitions share an identity, the last one
-- wins; unkeyable rows never clobber the last valid definition.
lastValidDefinition :: IO ()
lastValidDefinition = do
  let withEdge = JObj [("args", JArr [JObj [("static", helperIdJ)]]), ("id", rootIdJ)]
      withoutEdge = JObj [("args", JArr []), ("id", rootIdJ)]
      opaqueRow = JStr "opaque static row"
  (_, lateEmpty) <- mustReach "late empty wins" entryJ [staticTestLink [withEdge, withoutEdge]]
  assert "late empty definition drops the edge" (Set.size (compactReachableKeys lateEmpty) == 1)
  (_, lateEdge) <- mustReach "late edge wins" entryJ [staticTestLink [withoutEdge, withEdge]]
  assert "late edge definition restores the edge" (Set.size (compactReachableKeys lateEdge) == 2)
  (_, opaqueLast) <- mustReach "opaque row ignored" entryJ [staticTestLink [withEdge, withoutEdge, opaqueRow]]
  assert "opaque row does not clobber" (Set.size (compactReachableKeys opaqueLast) == 1)

-- | 'addr' bindings carry no 'refs' array; reachability accepts them without
-- demanding one.
addrOptionalRefs :: IO ()
addrOptionalRefs = do
  let addrRoot = JObj [("id", rootIdJ), ("kind", JStr "addr")]
      link = JObj
        [ ("bindings", JArr [addrRoot])
        , ("constructors", JArr [])
        , ("format", JStr "ghc-jvm-link")
        , ("module", JStr "Main")
        , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
        , ("static_defs", JArr [])
        , ("version", JNum 3)
        ]
  (_, reach) <- mustReach "addr" entryJ [link]
  assert "addr root resolves alone" (Set.size (compactReachableKeys reach) == 1)

-- | A GHC.Internal.TopHandler flushStdHandles binding joins the entry root
-- in the root set on both sides.
flushRoots :: IO ()
flushRoots = do
  let flushBinding = JObj [("id", flushIdJ), ("kind", JStr "function"), ("refs", JArr [])]
      flushLink = JObj
        [ ("bindings", JArr [flushBinding])
        , ("constructors", JArr [])
        , ("format", JStr "ghc-jvm-link")
        , ("module", JStr "GHC.Internal.TopHandler")
        , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
        , ("version", JNum 3)
        ]
  cEntry <- mustCompact "entry" entryJ
  cMain <- mustCompact "link" mainLinkJ
  cFlush <- mustCompact "link" flushLink
  legacyPlan <- case planMetadataPrune entryJ [mainLinkJ, flushLink] of
    Left err -> ioError (userError ("flushroots legacy refused: " ++ err))
    Right plan -> pure plan
  reach <- case analyzeCompactLinks cEntry [cMain, cFlush] of
    Left err -> ioError (userError ("flushroots compact refused: " ++ err))
    Right resolved -> pure resolved
  assert "flush root sets agree"
    (Set.fromList (rootKeys (planReachability legacyPlan)) == Set.fromList (compactRootKeys reach))
  assert "entry and flush roots resolve" (length (compactRootKeys reach) == 2)

-- | The optional displayExceptionWithInfo root mirrors flushStdHandles on
-- every path: exact module, exact unnumbered name, absent acceptable,
-- ambiguous refuses. The legacy plan ('planMetadataPrune') calls
-- 'analyzeReachability', so it agrees with the compact paths here.
displayRoots :: IO ()
displayRoots = do
  let displayKey = renderCanonical displayIdJ
      flushKey = renderCanonical flushIdJ
      typeModule = "GHC.Internal.Exception.Type"
      displayLink = namedRootLink typeModule displayIdJ
      flushLink = namedRootLink "GHC.Internal.TopHandler" flushIdJ
      numberedDisplayId = JObj
        [ ("entity", JStr "binding"), ("module", JStr "GHC.Internal.Exception.Type")
        , ("name", JStr "displayExceptionWithInfo"), ("ns", JStr "v")
        , ("ord", JNum 1), ("unit", JStr "main")
        ]
      altDisplayId = setField "ns" (JStr "w") displayIdJ
      ambiguousLink = JObj
        [ ("bindings", JArr
            [ JObj [("id", displayIdJ), ("kind", JStr "function"), ("refs", JArr [])]
            , JObj [("id", altDisplayId), ("kind", JStr "function"), ("refs", JArr [])]
            ])
        , ("constructors", JArr [])
        , ("format", JStr "ghc-jvm-link")
        , ("module", JStr typeModule)
        , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
        , ("version", JNum 3)
        ]
      ambiguousMsg =
        "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root"
  cEntry <- mustCompact "entry" entryJ
  bothPaths cEntry "display root retained" [mainLinkJ, displayLink] $ \roots reached -> do
    assert "display root joins entry root" (length roots == 2)
    assert "display key is a root" (displayKey `elem` roots)
    assert "display key is reachable" (displayKey `elem` reached)
  bothPaths cEntry "display and flush roots coexist" [mainLinkJ, displayLink, flushLink] $ \roots _ -> do
    assert "entry, display and flush roots" (length roots == 3)
    assert "flush key is a root" (flushKey `elem` roots)
    assert "display key is a root with flush" (displayKey `elem` roots)
  bothPaths cEntry "display absent acceptable" [mainLinkJ] $ \roots _ ->
    assert "entry root alone when display absent" (length roots == 1)
  bothPaths cEntry "numbered display not rooted"
      [mainLinkJ, namedRootLink typeModule numberedDisplayId] $ \roots reached -> do
    assert "numbered display leaves entry root alone" (length roots == 1)
    assert "numbered display pruned" (renderCanonical numberedDisplayId `notElem` reached)
  bothPaths cEntry "mismatched id module display not rooted"
      [mainLinkJ, namedRootLink typeModule (setField "module" (JStr "Main") displayIdJ)] $ \roots _ ->
    assert "mismatched id module leaves entry root alone" (length roots == 1)
  bothPathsRefused cEntry "ambiguous display refuses" [mainLinkJ, ambiguousLink] ambiguousMsg
  where
    bothPaths entry label links check = do
      let cEntry = entry
      cLinks <- mapM (mustCompact "link") links
      compact <- case analyzeCompactLinks cEntry cLinks of
        Left err -> ioError (userError (label ++ ": compact refused: " ++ err))
        Right resolved -> pure resolved
      _ <- check (compactRootKeys compact) (Set.toList (compactReachableKeys compact))
      legacy <- case planMetadataPrune entryJ links of
        Left err -> ioError (userError (label ++ ": legacy refused: " ++ err))
        Right plan -> pure plan
      assert (label ++ ": legacy roots agree with compact")
        (Set.fromList (rootKeys (planReachability legacy)) == Set.fromList (compactRootKeys compact))
      assert (label ++ ": legacy reachable agrees with compact")
        (Set.fromList (reachableKeys (planReachability legacy)) == compactReachableKeys compact)
      projectedLinks <- mapM mustProject links
      projected <- case analyzeProjectedLinks cEntry projectedLinks of
        Left err -> ioError (userError (label ++ ": projected refused: " ++ err))
        Right resolved -> pure resolved
      assert (label ++ ": projected roots agree with compact")
        (compactRootKeys projected == compactRootKeys compact)
      assert (label ++ ": projected reachable agrees with compact")
        (compactReachableKeys projected == compactReachableKeys compact)
    bothPathsRefused cEntry label links expected = do
      cLinks <- mapM (mustCompact "link") links
      assert (label ++ ": compact refuses") (analyzeCompactLinks cEntry cLinks == Left expected)
      projectedLinks <- mapM mustProject links
      assert (label ++ ": projected refuses")
        (analyzeProjectedLinks cEntry projectedLinks == Left expected)
    mustProject link = case projectCompactDocument "link" (Text.pack (renderCanonical link)) of
      Left err -> ioError (userError ("displayroots projected refused a fixture: " ++ err))
      Right projected -> pure projected

-- | Named home-unit entry triad. Regression: an entry recorded under an
-- explicit @-this-unit-id@ (unit other than the legacy default @main@)
-- used to refuse on both sides, and the projected/deferred route
-- dropped the entry unit entirely, silently accepting cross-unit and
-- malformed manifest units there. Positive: named unit accepts when
-- the exact identity unit agrees with the declaring manifest and the
-- recorded entry; legacy @main@ accepts with an explicit matching
-- manifest unit and with no manifest unit (old synthetic fixtures);
-- a grammar-boundary unit (@[_A-Za-z0-9][A-Za-z0-9_+.-]*@, the exact
-- @GhcdMain.validThisUnitId@ grammar) accepts. Negative: cross-unit,
-- unit-less (named), non-string, empty and bad-grammar manifest
-- units, entry/binding unit substitution, invalid-grammar entry
-- units, numbered/empty-unit/extra-field roots, a duplicate declaring
-- manifest and an absent declaring manifest refuse identically on
-- the legacy DOM, compact, real-projection and deferred routes.
namedUnitEntry :: IO ()
namedUnitEntry = do
  acceptAll "named unit" namedEntryJ
    [withUnit "acme-1.0" namedMainLinkJ] (renderCanonical namedRootIdJ)
  acceptAll "legacy main explicit manifest unit" entryJ
    [withUnit "main" mainLinkJ] (renderCanonical rootIdJ)
  acceptAll "legacy main unit-less manifest" entryJ
    [mainLinkJ] (renderCanonical rootIdJ)
  acceptAll "grammar boundary unit" (entryForUnit boundaryUnit)
    [linkForUnit boundaryUnit] (renderCanonical (rootIdForUnit boundaryUnit))
  refuseAll "cross-unit manifest" namedEntryJ
    [withUnit "main" namedMainLinkJ] unitMsg
  refuseAll "named entry against unit-less manifest" namedEntryJ
    [namedMainLinkJ] unitMsg
  refuseAll "malformed manifest unit number" namedEntryJ
    [withUnitRaw (JNum 3) namedMainLinkJ] unitMsg
  refuseAll "malformed manifest unit empty" namedEntryJ
    [withUnit "" namedMainLinkJ] unitMsg
  refuseAll "malformed manifest unit grammar" namedEntryJ
    [withUnit "acme:1" namedMainLinkJ] unitMsg
  refuseAll "legacy entry against named manifest" entryJ
    [withUnit "acme-1.0" namedMainLinkJ] absentMsg
  refuseAll "declaring manifest absent" namedEntryJ [utilLinkJ] absentMsg
  refuseAll "numbered named root" (entryWithId numberedIdJ) [namedMainLinkJ] shapeMsg
  refuseAll "empty unit root" (entryWithId (setField "unit" (JStr "") namedRootIdJ))
    [namedMainLinkJ] shapeMsg
  refuseAll "extra-field root" (entryWithId parentIdJ) [namedMainLinkJ] shapeMsg
  mapM_ (\bad -> refuseAll ("invalid entry unit grammar " ++ show bad)
                 (entryForUnit bad) [linkForUnit bad] shapeMsg)
    invalidUnits
  refuseAll "duplicate declaring manifest" namedEntryJ
    [ withUnit "acme-1.0" namedMainLinkJ
    , withUnit "main" namedMainLinkJ ] dupMsg
  refuseDeferredDuplicate
  refuseDeferredSchema
  where
    unitMsg =
      "entry.json: recorded entry unit does not agree with declaring manifest unit"
    shapeMsg =
      "entry.json: only the recorded unnumbered :Main.main root is supported"
    absentMsg = "recorded entry root is absent from the link manifests"
    dupMsg = "duplicate manifest for module Main"
    boundaryUnit = "_a+b.c-d_e9"
    invalidUnits = ["-acme", ".acme", "+acme", "acme:1", "acme/1", "acme 1", "acm\233"]
    withUnit unit (JObj fields) = JObj (("unit", JStr unit) : fields)
    withUnit _ other = other
    withUnitRaw value (JObj fields) = JObj (("unit", value) : fields)
    withUnitRaw _ other = other
    rootIdForUnit unit = setField "unit" (JStr unit) namedRootIdJ
    entryForUnit unit = entryWithId (rootIdForUnit unit)
    linkForUnit unit = withUnit unit (mainLinkForRoot (rootIdForUnit unit))
    entryWithId ident = JObj
      [ ("declaring_module", JStr "Main")
      , ("entry", ident)
      , ("io", JBool True)
      , ("schema", JNum 1)
      ]
    numberedIdJ = case namedRootIdJ of
      JObj fields -> JObj (fields ++ [("ord", JNum 0)])
      other -> other
    parentIdJ = case namedRootIdJ of
      JObj fields -> JObj (fields ++ [("parent", JStr "Main")])
      other -> other
    mainLinkForRoot rootId = JObj
      [ ("bindings", JArr [rootBinding, deadBindingJ])
      , ("constructors", JArr [JObj [("id", ctorIdJ)]])
      , ("format", JStr "ghc-jvm-link")
      , ("module", JStr "Main")
      , ("rts_abi", JStr "ghc-jvm-rts-0.4-draft")
      , ("static_defs", JArr [rootStatic])
      , ("version", JNum 3)
      ]
      where
        rootBinding =
          JObj [ ("id", rootId), ("kind", JStr "static"), ("refs", JArr [ctorIdJ]) ]
        rootStatic = JObj [("args", JArr []), ("id", rootId), ("opaque", JStr "keep")]
    namedMainLinkJ = mainLinkForRoot namedRootIdJ
    acceptAll label entry links expectedRoot = do
      (plan, reach) <- mustReach label entry links
      assert (label ++ ": sole root agrees")
        (rootKeys (planReachability plan) == [expectedRoot]
          && compactRootKeys reach == [expectedRoot])
      cEntry <- mustCompact "entry" entry
      projs <- mapM mustProjectNamed links
      projected <- case analyzeProjectedLinks cEntry projs of
        Left err -> ioError (userError (label ++ ": projected refused: " ++ err))
        Right resolved -> pure resolved
      assert (label ++ ": projected root agrees")
        (compactRootKeys projected == [expectedRoot])
      let deferred = zip (map (Text.pack . renderCanonical) links) (map Right projs)
      deferredReach <- case analyzeProjectedDeferred cEntry deferred of
        Left err -> ioError (userError (label ++ ": deferred refused: " ++ err))
        Right resolved -> pure resolved
      assert (label ++ ": deferred root agrees")
        (compactRootKeys deferredReach == [expectedRoot])
    refuseAll label entry links expected = do
      cEntry <- mustCompact "entry" entry
      cLinks <- mapM (mustCompact "link") links
      projs <- mapM mustProjectNamed links
      let deferred = zip (map (Text.pack . renderCanonical) links) (map Right projs)
      assert (label ++ ": every route refuses identically")
        (planMetadataPrune entry links == Left expected
          && analyzeCompactLinks cEntry cLinks == Left expected
          && analyzeProjectedLinks cEntry projs == Left expected
          && analyzeProjectedDeferred cEntry deferred == Left expected)
    refuseDeferredDuplicate = do
      cEntry <- mustCompact "entry" namedEntryJ
      let firstLink = withUnit "acme-1.0" namedMainLinkJ
          secondLink = withUnit "main" namedMainLinkJ
      first <- mustProjectNamed firstLink
      let deferred =
            [ (Text.pack (renderCanonical firstLink), Right first)
            , (Text.pack (renderCanonical secondLink), Left "deferred schema refusal")
            ]
      assert "deferred duplicate manifest wins over schema refusal"
        (analyzeProjectedDeferred cEntry deferred == Left dupMsg)
    refuseDeferredSchema = do
      cEntry <- mustCompact "entry" namedEntryJ
      let deferred =
            [(Text.pack (renderCanonical namedMainLinkJ),
              Left "deferred schema refusal")]
      assert "deferred schema refusal preserved"
        (analyzeProjectedDeferred cEntry deferred == Left "deferred schema refusal")
    mustProjectNamed link =
      case projectCompactDocument "link" (Text.pack (renderCanonical link)) of
        Left err -> ioError (userError ("named-unit projected refused a fixture: " ++ err))
        Right projected -> pure projected

namedRootIdJ, namedEntryJ :: JVal
namedRootIdJ = JObj
  [ ("entity", JStr "binding"), ("module", JStr ":Main")
  , ("name", JStr "main"), ("ns", JStr "v"), ("unit", JStr "acme-1.0")
  ]
namedEntryJ = JObj
  [ ("declaring_module", JStr "Main")
  , ("entry", namedRootIdJ)
  , ("io", JBool True)
  , ("schema", JNum 1)
  ]

-- | Reported sizes agree (including multi-byte scalars) and the 32 MiB
-- filtered-link cap is preserved exactly.
sizeCapParity :: IO ()
sizeCapParity = do
  let uni = JStr "\955\128512\x10000\xE000"
  cUni <- mustCompact "unicode" uni
  assert "unicode link render agrees"
    (renderLinkBytes "u.link.json" uni == renderCompactLink "u.link.json" cUni)
  let big = Text.replicate (32 * 1024 * 1024 + 1 :: Int) (Text.pack "a")
  assert "oversized link refused"
    (renderCompactLink "big.link.json" (CStr big) == Left "filtered canonical link exceeds 32 MiB")
  let edge = Text.replicate (32 * 1024 * 1024 - 2 :: Int) (Text.pack "a")
  case renderCompactLink "edge.link.json" (CStr edge) of
    Left err -> ioError (userError ("cap-edge value refused: " ++ err))
    Right (_, size) -> assert "cap-edge size" (size == 32 * 1024 * 1024)

-- | Fixture files passed as arguments must parse and round-trip
-- byte-exactly (they are canonical by construction).
runFixtureFile :: FilePath -> IO ()
runFixtureFile path = do
  raw <- BS.readFile path
  text <- case Encoding.decodeUtf8' raw of
    Left err -> ioError (userError ("fixture is not UTF-8: " ++ path ++ ": " ++ show err))
    Right value -> pure value
  compact <- case parseCompactDocument path text of
    Left err -> ioError (userError ("fixture refused: " ++ err))
    Right value -> pure value
  assert ("fixture round-trips byte-exactly: " ++ path) (renderCompactCanonical compact == raw)
