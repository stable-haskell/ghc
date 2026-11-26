-- SPDX-License-Identifier: Apache-2.0
-- | Embedded vectors for 'PruneCore' (base only).
--
-- Covers: reachable/unreachable shadowing (last-match-wins on
-- duplicate keys plus an unreachable same-prefix binding that must
-- still drop), cycle termination, bad-CRC refusal for STORED and
-- DEFLATED entries, alias refusal, empty-roots refusal, and the
-- metadata-only rule: unreachable 'Payload' entries always keep
-- with @payload-byte-identical@ (even when a reachable binding
-- shares the name), while keep/drop by reachability applies only
-- to 'MetadataBinding'/'MetadataStaticDef' records.
-- Exit non-zero on any unexpected verdict.
--
-- Pinned toolchain identity: GHC 9.14
-- (binary sha256 4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483)
-- with provisioned boot package base-4.22.0.0 only. No cabal, no
-- extra packages, no handwritten FFI.
--
-- Decide mode (@--decide MODEL.json@): reads a model document
-- describing already-observed JAR metadata, prints one
-- machine-readable JSON verdict, and exits 0 (decided), 1
-- (refused) or 2 (usage/schema error). The model reuses the
-- committed 'Jstg.Json' parser read-only (no parser fork); this
-- binary performs no ZIP parsing, CRC computation, hashing,
-- filesystem observation, or process calls beyond reading the
-- single model file named on the command line.
--
-- Model schema (all strings are opaque identities to this binary):
-- @{"source": "...", "dest": "...", "aliases": [["a", "b"]],
--   "roots": ["..."],
--   "refs": [["name", ["dep"]]] | {"name": ["dep"]},
--   "statics": [["name", ["dep"]]] | {"name": ["dep"]},
--   "entries": [{"name": "...", "kind": "binding" | "static" | "payload",
--                "size": 0, "crc": 0,
--                "compressed": true, "crcOk": true}]}@
-- @"compressed"@ and @"crcOk"@ default to @false@ and @true@ when
-- absent. @"kind"@ spellings @"staticdef"@ and @"static-def"@ are
-- accepted for @"static"@.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.List (intercalate)
import Data.Word (Word32)
import Jstg.Json (JVal (..), parseJson)
import PruneCore
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  hPutStrLn stderr ("FAIL " ++ name)
  exitFailure

mkEntry :: EntryKind -> String -> Bool -> Entry
mkEntry kind name compressed =
  Entry { entryName = name, entryKind = kind, entrySize = 10
        , entryCrc32 = 0x12345678 :: Word32
        , entryCompressed = compressed
        }

-- | Roots reach A -> B -> C; D is unreachable despite sharing the
-- "mod." prefix (shadowing); the duplicate B row resolves
-- last-match-wins so C (not the shadowed Z) is reached.
shadowRefs :: RefMap
shadowRefs =
  [ ("A", ["B"])
  , ("B", ["Z"])
  , ("B", ["C"])
  , ("C", [])
  , ("D", [])
  ]

-- | Static-arg edges resolve last-match-wins: S last points at Y,
-- so reaching S pulls Y, never the shadowed X.
shadowStatics :: StaticDefs
shadowStatics = [("S", ["X"]), ("S", ["Y"])]

staticRefs :: RefMap
staticRefs =
  [ ("A", ["S"])
  , ("S", [])
  , ("X", [])
  , ("Y", [])
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runVectors
    ["--decide", modelPath] -> runDecide modelPath
    _ -> do
      hPutStrLn stderr "usage: PruneCoreCheck [--decide MODEL.json]"
      exitWith (ExitFailure 2)

-- | Embedded vectors (no arguments): exit non-zero on any
-- unexpected verdict.
runVectors :: IO ()
runVectors = do
  -- Reachable set with shadowing: last-match B wins, Z dropped.
  check "shadow-reach"
    (reachableSet (Roots ["A"]) shadowRefs [] == Right ["A", "B", "C"])
  -- Static last-match shadowing: S pulls Y, not X.
  check "static-shadow-reach"
    (reachableSet (Roots ["A"]) staticRefs shadowStatics
      == Right ["A", "S", "Y"])
  -- Cycle terminates with both members reached.
  check "cycle-terminates"
    (reachableSet (Roots ["A"]) [("A", ["B"]), ("B", ["A"])] []
      == Right ["A", "B"])
  -- Self-loop terminates.
  check "self-loop-terminates"
    (reachableSet (Roots ["A"]) [("A", ["A"])] [] == Right ["A"])
  -- Missing transitive ref refuses instead of silently dropping.
  check "missing-ref-refuses"
    (reachableSet (Roots ["A"]) [("A", ["Ghost"])] []
      == Left (RefusalMissingRef "Ghost"))
  -- Empty roots refuses.
  check "empty-roots-refuses"
    (reachableSet (Roots []) shadowRefs [] == Left RefusalEmptyRoots)
  -- Bad CRC refuses for STORED and DEFLATED alike, naming both.
  -- Payload-kind entries refuse too: corrupt bytes are never
  -- silently repacked, even when the payload would keep verbatim.
  let badEntries =
        [ (mkEntry Payload "a.class" False, CrcMismatch)
        , (mkEntry Payload "b.class" True, CrcMismatch)
        , (mkEntry Payload "c.class" True, CrcOk)
        ]
  check "bad-crc-refuses-both-methods"
    (checkCrcs badEntries == Left (RefusalBadCrc ["a.class", "b.class"]))
  check "bad-crc-prune-refuses"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs [] badEntries
      == Left (RefusalBadCrc ["a.class", "b.class"]))
  -- Alias refusal: dest aliases source.
  check "alias-refuses"
    (checkIdentity "a.jar" "b.jar" [("b.jar", "a.jar")]
      == Left (RefusalAliasIdentity "a.jar"))
  check "alias-chain-refuses"
    (checkIdentity "a.jar" "c.jar" [("a.jar", "b.jar"), ("b.jar", "c.jar")]
      == Left (RefusalAliasIdentity "a.jar"))
  check "distinct-paths-pass"
    (checkIdentity "a.jar" "d.jar" [("b.jar", "a.jar")] == Right ())
  -- Full decision over metadata records: A root-kept, B/C
  -- transitively kept, D dropped.
  let entries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry MetadataBinding "B" True, CrcOk)
        , (mkEntry MetadataBinding "C" False, CrcOk)
        , (mkEntry MetadataBinding "D" True, CrcOk)
        ]
      want =
        [ Decision "A" True "root-member"
        , Decision "B" True "transitively-reachable"
        , Decision "C" True "transitively-reachable"
        , Decision "D" False "unreachable-from-roots"
        ]
  check "prune-decision"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs [] entries
      == Right want)
  -- Metadata-only rule: unreachable Payload entries keep
  -- byte-identical. "B" names a reachable binding yet still keeps
  -- as a payload: kind, not name, decides.
  let payloadEntries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry Payload "lib/native.so" True, CrcOk)
        , (mkEntry Payload "B" False, CrcOk)
        ]
      payloadWant =
        [ Decision "A" True "root-member"
        , Decision "lib/native.so" True "payload-byte-identical"
        , Decision "B" True "payload-byte-identical"
        ]
  check "payload-unreachable-kept"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs []
      payloadEntries == Right payloadWant)
  -- Keep/drop by reachability applies only to metadata records:
  -- unreachable binding and static-def entries still drop.
  let metaEntries =
        [ (mkEntry MetadataBinding "A" True, CrcOk)
        , (mkEntry MetadataBinding "D" True, CrcOk)
        , (mkEntry MetadataStaticDef "S" True, CrcOk)
        ]
      metaWant =
        [ Decision "A" True "root-member"
        , Decision "D" False "unreachable-from-roots"
        , Decision "S" False "unreachable-from-roots"
        ]
  check "metadata-unreachable-dropped"
    (pruneDecision "s.jar" "d.jar" [] (Roots ["A"]) shadowRefs []
      metaEntries == Right metaWant)
  -- Decision with empty roots refuses.
  check "prune-empty-roots-refuses"
    (pruneDecision "s.jar" "d.jar" [] (Roots []) shadowRefs [] entries
      == Left RefusalEmptyRoots)
  -- Decision with aliased source/destination refuses.
  check "prune-alias-refuses"
    (pruneDecision "s.jar" "s.jar" [] (Roots ["A"]) shadowRefs [] entries
      == Left (RefusalAliasIdentity "s.jar"))
  putStrLn "ALL PRUNE-CORE CHECKS PASSED"

-- ---------------------------------------------------------------------------
-- Decide mode: @--decide MODEL.json@
-- ---------------------------------------------------------------------------

-- | Decide mode entry point. Exit 0 prints the decided verdict,
-- exit 1 prints the refusal, exit 2 reports unreadable models and
-- schema violations on stderr.
runDecide :: FilePath -> IO ()
runDecide modelPath = do
  rawResult <- try (readFile modelPath) :: IO (Either SomeException String)
  case rawResult of
    Left err -> usage ("cannot read model file: " ++ show err)
    Right raw -> case parseJson raw of
      Left err -> usage ("model is not valid JSON: " ++ err)
      Right val -> case decodeModel val of
        Left err -> usage ("model schema error: " ++ err)
        Right (source, dest, aliases, roots, refs, statics, entries) ->
          case pruneDecision source dest aliases roots refs statics entries of
            Left refusal -> do
              putStrLn ("{\"status\":\"refused\",\"refusal\":" ++ jsonStr (renderRefusal refusal) ++ "}")
              exitWith (ExitFailure 1)
            Right decisions -> do
              putStrLn ("{\"status\":\"decided\",\"decisions\":[" ++ intercalate "," (map jsonDecision decisions) ++ "]}")
              exitWith ExitSuccess

-- | Usage/schema failure: human message on stderr, exit 2.
usage :: String -> IO ()
usage msg = do
  hPutStrLn stderr ("PruneCoreCheck: " ++ msg)
  exitWith (ExitFailure 2)

-- | Render one per-entry verdict as a JSON object.
jsonDecision :: Decision -> String
jsonDecision decision =
  "{\"name\":" ++ jsonStr (decName decision)
    ++ ",\"keep\":" ++ (if decKeep decision then "true" else "false")
    ++ ",\"reason\":" ++ jsonStr (decReason decision)
    ++ "}"

-- | Render a string as a JSON string literal (ASCII-safe escaping).
jsonStr :: String -> String
jsonStr content = '"' : concatMap escChar content ++ "\""
  where
    escChar :: Char -> String
    escChar '"' = "\\\""
    escChar '\\' = "\\\\"
    escChar '\n' = "\\n"
    escChar '\t' = "\\t"
    escChar '\r' = "\\r"
    escChar c
      | c < ' ' = "\\u00" ++ hexByte (fromEnum c)
      | otherwise = [c]
    hexByte :: Int -> String
    hexByte n = [hexDigit (n `div` 16), hexDigit (n `mod` 16)]
    hexDigit :: Int -> Char
    hexDigit n
      | n < 10 = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'a' + n - 10)

-- | Decode the whole model document into 'pruneDecision' inputs.
decodeModel
  :: JVal
  -> Either String (String, String, AliasPairs, Roots, RefMap, StaticDefs, [(Entry, CrcStatus)])
decodeModel val = do
  obj <- asObject val "model must be a JSON object"
  source <- field obj "source" >>= asString "source must be a string"
  dest <- field obj "dest" >>= asString "dest must be a string"
  aliases <- optField obj "aliases" decodeAliases (Right [])
  rootNames <- field obj "roots" >>= asStringList "roots must be an array of strings"
  refs <- optField obj "refs" decodeRefMap (Right [])
  statics <- optField obj "statics" decodeRefMap (Right [])
  entryVals <- field obj "entries" >>= asArray "entries must be an array"
  entries <- mapM decodeEntry entryVals
  return (source, dest, aliases, Roots rootNames, refs, statics, entries)

-- | Decode alias pairs: an array of two-element string arrays.
decodeAliases :: JVal -> Either String AliasPairs
decodeAliases val = do
  rows <- asArray "aliases must be an array of pairs" val
  mapM decodePair rows
  where
    decodePair :: JVal -> Either String (String, String)
    decodePair row = case row of
      JArr [JStr a, JStr b] -> Right (a, b)
      _ -> Left "each alias must be a two-element string array"

-- | Decode a reference map, either as an object (@{"name": ["dep"]}@)
-- preserving document order, or as an array of @["name", ["dep"]]@
-- pairs preserving array order.
decodeRefMap :: JVal -> Either String [(String, [String])]
decodeRefMap (JObj pairs) = mapM decodeRow pairs
  where
    decodeRow (key, deps) = do
      names <- asStringList ("refs of " ++ key ++ " must be an array of strings") deps
      return (key, names)
decodeRefMap (JArr rows) = mapM decodeRow rows
  where
    decodeRow row = case row of
      JArr [JStr key, deps] -> do
        names <- asStringList ("refs of " ++ key ++ " must be an array of strings") deps
        return (key, names)
      _ -> Left "each ref row must be a [name, [dep]] pair"
decodeRefMap _ = Left "refs/statics must be an object or an array of pairs"

-- | Decode one model entry into its observed metadata plus the
-- caller-observed CRC verdict (computation lives outside).
decodeEntry :: JVal -> Either String (Entry, CrcStatus)
decodeEntry val = do
  obj <- asObject val "each entry must be an object"
  name <- field obj "name" >>= asString "entry name must be a string"
  kindText <- field obj "kind" >>= asString "entry kind must be a string"
  kind <- case kindText of
    "binding" -> Right MetadataBinding
    "static" -> Right MetadataStaticDef
    "staticdef" -> Right MetadataStaticDef
    "static-def" -> Right MetadataStaticDef
    "payload" -> Right Payload
    _ -> Left ("unknown entry kind: " ++ kindText)
  sizeNum <- field obj "size" >>= asInteger "entry size must be an integer"
  crcNum <- field obj "crc" >>= asInteger "entry crc must be an integer"
  size <- if sizeNum >= 0 then Right sizeNum else Left "entry size must be non-negative"
  crcWord <-
    if crcNum >= 0 && crcNum <= 4294967295
      then Right (fromInteger crcNum :: Word32)
      else Left "entry crc must fit in 32 bits"
  compressed <- optField obj "compressed" (asBool "entry compressed must be a boolean") (Right False)
  crcOk <- optField obj "crcOk" (asBool "entry crcOk must be a boolean") (Right True)
  let entry =
        Entry
          { entryName = name
          , entryKind = kind
          , entrySize = size
          , entryCrc32 = crcWord
          , entryCompressed = compressed
          }
  return (entry, if crcOk then CrcOk else CrcMismatch)

-- | Required object field.
field :: [(String, JVal)] -> String -> Either String JVal
field obj key = case lookup key obj of
  Just val -> Right val
  Nothing -> Left ("model is missing field: " ++ key)

-- | Optional object field with a default.
optField :: [(String, JVal)] -> String -> (JVal -> Either String a) -> Either String a -> Either String a
optField obj key decode def = case lookup key obj of
  Just val -> decode val
  Nothing -> def

-- | JSON value coercions with schema-blaming errors.
asObject :: JVal -> String -> Either String [(String, JVal)]
asObject (JObj pairs) _ = Right pairs
asObject _ msg = Left msg

asArray :: String -> JVal -> Either String [JVal]
asArray _ (JArr vals) = Right vals
asArray msg _ = Left msg

asString :: String -> JVal -> Either String String
asString _ (JStr text) = Right text
asString msg _ = Left msg

asBool :: String -> JVal -> Either String Bool
asBool _ (JBool flag) = Right flag
asBool msg _ = Left msg

asInteger :: String -> JVal -> Either String Integer
asInteger _ (JNum raw) = case reads raw of
  [(n, "")] -> Right n
  _ -> Left ("malformed JSON number: " ++ raw)
asInteger msg _ = Left msg

asStringList :: String -> JVal -> Either String [String]
asStringList _ (JArr vals) = mapM toString vals
  where
    toString (JStr text) = Right text
    toString _ = Left "expected an array of strings"
asStringList msg _ = Left msg
