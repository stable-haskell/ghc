-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | Installer-owned persisted native boot-validation receipt (Goal29 lane C).
--
-- A 'BootNativeValidated' receipt minted by one fresh native FullValidation
-- pass (setup only, during @prepare-boot-archive@) is persisted beside the
-- bootlib index as @boot-native-receipt.json@ plus its SHA-256 record
-- (@boot-native-receipt.json.sha256@, @<64 hex><LF>@). The gate
-- ('SourceToJar.validateBootDocsNative') tries fast reuse first: it
-- re-derives the fresh 'BootNativeContext', re-hashes every bound document
-- through the caller provider, and returns 'BootNativeValidated' WITHOUT
-- semantic revalidation only when 'checkBootReuse' accepts the stored
-- receipt over the fresh context and bindings exactly. Anything else --
-- missing, unreadable, oversized, malformed, or drifting inputs -- refuses
-- reuse and takes the full 'gateAutomaticBootFiles' fallback. Reuse never
-- skips validation silently and never asserts provenance: a receipt only
-- proceeds when the current bytes still match.
--
-- Strict bindings carried by the receipt: the framing versioned schema
-- tag and bound schema text plus exactly nine stamp bindings -- (1) the
-- owner cap, (2) the validator identity, (3) the install-bound tool
-- (java), (4) the source profile string (ghc\/jdk\/ABI\/machine tuple),
-- (5) the pinned schema hash, (6) the index hash, (7) the frontend hash,
-- (8) the ordered dependency snapshot hashes, and (9) the ordered
-- @(relpath, digest)@ document bindings (paths relative to the index
-- directory, never absolute, never escaping; see
-- 'bootNativeReceiptStampKeys'). Document bytes are bound by hash, never
-- trusted by path. Every boundary -- receipt parse, receipt mint and gate
-- reuse -- enforces all nine strictly: a partial stamp (any binding
-- missing, empty, malformed or duplicated) or a stale stamp (any binding
-- drifted against the freshly derived context) refuses, and the gate
-- falls back to full validation. A base-only implementation backs these
-- checks: the strict recipe closure exposes no @containers@ package, so
-- membership and duplicate probes run over plain lists with the local
-- total strict left fold 'strictLeftFold' below (base-only, so GHC 9.8.4
-- and 9.14 both compile @-Wall -Werror@ clean with no extra import).
--
-- Reuse decision rule (see 'SourceToJar.tryBootNativeReuse'): the stored
-- context must equal the freshly derived context field-for-field and the
-- stored bindings must equal the freshly observed bindings, compared with
-- 'checkBootReuse'. The index\/frontend hash fields are additionally
-- cross-checked against the fresh dependency snapshots.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck plus the focused 'BootNativeReceiptCheck' legs are owed to a
-- Root strict window; no GHC\/JVM launch happened here.
module BootNativeReceipt
  ( bootNativeReceiptSchemaVersion
  , bootNativeReceiptFileName
  , bootNativeReceiptShaFileName
  , bootNativeReceiptCap
  , bootNativeReceiptStampKeys
  , PersistedBootNativeReceipt (..)
  , renderBootNativeReceiptJson
  , parseBootNativeReceipt
  , persistedContextAndBindings
  , mintPersistedReceipt
  , isHexSha256
  ) where

import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  )
import Data.Char (isDigit, ord)
import InstalledResources (schemaSha256)
import Jstg.Json (JVal (..), parseJson)
import Numeric (showHex)
import System.FilePath (isAbsolute, makeRelative, normalise, splitDirectories, (</>))

-- | Versioned receipt document tag. Compared exactly; any other tag
-- refuses reuse before any byte is trusted.
bootNativeReceiptSchemaVersion :: String
bootNativeReceiptSchemaVersion = "boot-native-receipt/1"

-- | Receipt file name beside the bootlib index (same directory, same
-- installer ownership as the boot-archive manifest). The matching
-- 'InstalledResources' path helper keeps this exact spelling.
bootNativeReceiptFileName :: String
bootNativeReceiptFileName = "boot-native-receipt.json"

-- | SHA-256 record file name beside the receipt: @<64 hex><LF>@ over the
-- exact receipt bytes, mirroring the boot-archive SHA records.
bootNativeReceiptShaFileName :: String
bootNativeReceiptShaFileName = "boot-native-receipt.json.sha256"

-- | Receipt read cap (bytes). Mirrors the 1 MiB metadata-record bound used
-- for installer-owned records elsewhere; anything larger refuses before
-- parsing. Enforced by the caller through the bounded read; the parser
-- never truncates.
bootNativeReceiptCap :: Integer
bootNativeReceiptCap = 1048576

-- | Parsed persisted receipt. Document paths are relative to the index
-- directory (never absolute, never escaping); the absolute bindings
-- are resolved at use against the CURRENT index directory.
data PersistedBootNativeReceipt = PersistedBootNativeReceipt
  { persistedCap :: !Integer
  , persistedValidator :: !String
  , persistedTool :: !String
  , persistedProfile :: !String
  , persistedSchemaSha256 :: !String
  , persistedIndexSha256 :: !String
  , persistedFrontendSha256 :: !String
  , persistedSchemaText :: !String
  , persistedDependencies :: ![String]
  , persistedDocs :: ![(String, String)]
  } deriving (Eq, Show)

-- | Lowercase hex predicate hoisted out of every per-document and
-- per-dependency digest check: constant time per character with no
-- per-call table allocation.
isHexLower :: Char -> Bool
isHexLower c = isDigit c || (c >= 'a' && c <= 'f')

-- | Lowercase hex SHA-256 predicate (64 digits, never empty-accepting).
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Length and content are checked in one fused strict pass: the old
-- @length sha == 64 && all isHexLower sha@ spelling traversed the
-- digest twice. Verdicts are unchanged.
isHexSha256 :: String -> Bool
isHexSha256 = go (0 :: Int)
  where
    go !n [] = n == 64
    go !n (c : rest)
      | n >= 64 = False
      | isHexLower c = go (n + 1) rest
      | otherwise = False

-- | Total strict left fold over plain lists: the same strictness and
-- result as a strict library fold with no extra import, so the module
-- stays base-only on both GHC 9.8.4 and 9.14. Total on every input;
-- the step function runs exactly once per element, left to right.
strictLeftFold :: (b -> a -> b) -> b -> [a] -> b
strictLeftFold f = go
  where
    go !acc [] = acc
    go !acc (x : xs) = go (f acc x) xs

-- | Duplicate probe over an unordered binding list: one strict seen-list
-- pass over the paths with early exit. Verdicts are identical to the old
-- set-size spelling; the list shape keeps the strict recipe closure
-- base-only (no @containers@ package exposed). Quadratic worst case,
-- negligible beside JSON parsing for boot-scale binding lists.
hasDuplicateBindings :: [(String, String)] -> Bool
hasDuplicateBindings rows =
  fst (strictLeftFold step (False, []) (map fst rows))
  where
    step (True, _) _ = (True, [])
    step (False, seen) path
      | path `elem` seen = (True, [])
      | otherwise = (False, path : seen)

-- | Duplicate probe over the ordered dependency snapshot list: a
-- duplicated snapshot hash proves a partial or stale stamp (the minter
-- never emits one entry twice), so the stamp refuses. Same strict
-- seen-list shape as 'hasDuplicateBindings'.
hasDuplicateDependencies :: [String] -> Bool
hasDuplicateDependencies digests =
  fst (strictLeftFold step (False, []) digests)
  where
    step (True, _) _ = (True, [])
    step (False, seen) digest
      | digest `elem` seen = (True, [])
      | otherwise = (False, digest : seen)

-- | First duplicated top-level key, if any: a doubled field makes the
-- "first value wins" lookup ambiguous against any last-wins reader of
-- the same SHA-bound bytes, so the parser refuses it outright.
firstDuplicateKey :: [String] -> Maybe String
firstDuplicateKey = go []
  where
    go _ [] = Nothing
    go seen (key : rest)
      | key `elem` seen = Just key
      | otherwise = go (key : seen) rest

-- | Exact receipt top-level keys in render order. The parser requires
-- exactly this set: no missing, no unexpected field, no duplicate.
receiptKeys :: [String]
receiptKeys =
  [ "manifest", "cap", "validator", "tool", "profile"
  , "schema_sha256", "index_sha256", "frontend_sha256"
  , "schema_text", "dependencies", "docs"
  ]

-- | The nine strict stamp bindings every receipt carries (see the module
-- header): the framing @manifest@ tag and @schema_text@ payload are
-- checked separately, while these nine must each be present, well-formed
-- and unstale at parse, mint and reuse. Partial (missing, empty,
-- malformed, duplicated) or stale (drifted) bindings refuse.
bootNativeReceiptStampKeys :: [String]
bootNativeReceiptStampKeys =
  [ "cap", "validator", "tool", "profile"
  , "schema_sha256", "index_sha256", "frontend_sha256"
  , "dependencies", "docs"
  ]

-- | Deterministic JSON string escaping (double-quote, backslash and
-- C0 controls escaped; nothing else touched; output stays UTF-8 like
-- the installer emitter it mirrors). Built as a 'ShowS' difference
-- list: one allocation pass with no intermediate per-character strings,
-- byte-identical to the old 'concatMap' spelling.
escapeJsonString :: String -> String
escapeJsonString text = build text ""
  where
    build :: String -> ShowS
    build [] = id
    build (c : rest) = escapeChar c . build rest
    escapeChar '"' = showString "\\\""
    escapeChar '\\' = showString "\\\\"
    escapeChar '\n' = showString "\\n"
    escapeChar '\r' = showString "\\r"
    escapeChar '\t' = showString "\\t"
    escapeChar '\b' = showString "\\b"
    escapeChar '\f' = showString "\\f"
    escapeChar c
      | ord c < 0x20 = showString "\\u00" . showString (padHex (ord c))
      | otherwise = showChar c
    padHex n =
      let raw = showHex n ""
      in replicate (2 - length raw) '0' ++ raw

-- | Render one JSON array over already-quoted items: @[]@ when empty,
-- one item per line with no trailing comma otherwise. Built as a
-- 'ShowS' difference list: one allocation pass with no intermediate
-- per-item strings, byte-identical to the old
-- @intercalate@-over-@map@ spelling.
renderJsonArray :: [String] -> String
renderJsonArray [] = "[]"
renderJsonArray items = ("[\n" ++) . itemsBody . ("\n  ]" ++) $ ""
  where
    itemsBody = go items
    go [] = id
    go [item] = showString "    " . showString item
    go (item : rest) =
      showString "    " . showString item . showString ",\n" . go rest

-- | Render one persisted receipt deterministically: fixed key order,
-- two-space indent, trailing newline. The SHA record binds these exact
-- bytes, so rendering must never drift. Built as a single 'ShowS'
-- difference-list pass: byte-identical to the old @(++)@-chain
-- spelling with no intermediate per-field strings.
renderBootNativeReceiptJson :: PersistedBootNativeReceipt -> String
renderBootNativeReceiptJson receipt = build ""
  where
    build =
      showString "{\n"
      . showString "  \"manifest\": \"" . showString bootNativeReceiptSchemaVersion . showString "\",\n"
      . showString "  \"cap\": " . shows (persistedCap receipt) . showString ",\n"
      . showString "  \"validator\": \"" . showString (escapeJsonString (persistedValidator receipt)) . showString "\",\n"
      . showString "  \"tool\": \"" . showString (escapeJsonString (persistedTool receipt)) . showString "\",\n"
      . showString "  \"profile\": \"" . showString (escapeJsonString (persistedProfile receipt)) . showString "\",\n"
      . showString "  \"schema_sha256\": \"" . showString (persistedSchemaSha256 receipt) . showString "\",\n"
      . showString "  \"index_sha256\": \"" . showString (persistedIndexSha256 receipt) . showString "\",\n"
      . showString "  \"frontend_sha256\": \"" . showString (persistedFrontendSha256 receipt) . showString "\",\n"
      . showString "  \"schema_text\": \"" . showString (escapeJsonString (persistedSchemaText receipt)) . showString "\",\n"
      . showString "  \"dependencies\": " . showString (renderJsonArray (map quote (persistedDependencies receipt))) . showString ",\n"
      . showString "  \"docs\": " . showString (renderJsonArray (map quoteDoc (persistedDocs receipt))) . showString "\n"
      . showString "}\n"
    quote sha = "\"" ++ sha ++ "\""
    quoteDoc (path, sha) =
      "{\"path\": \"" ++ escapeJsonString path ++ "\", \"sha256\": \"" ++ sha ++ "\"}"

-- | Parse failure reason (the caller maps it to a reuse refusal that
-- falls back to full validation, never to a run failure).
parseRefusal :: FilePath -> String -> Either String a
parseRefusal path why = Left ("boot native receipt refused at " ++ path ++ ": " ++ why)

-- | Relative-path discipline shared by the parser and the resolver: a
-- binding must be non-empty, NUL-free, relative, must not resolve to
-- the index directory itself, and must not escape the index directory
-- through a @..@ component.
checkRelPath :: FilePath -> String -> Either String String
checkRelPath path rel
  | null rel || any (== '\0') rel =
      parseRefusal path "document binding path is empty or NUL-carrying; refusing"
  | isAbsolute rel =
      parseRefusal path ("document binding path must be relative: " ++ rel)
  | normalise rel == "." =
      parseRefusal path ("document binding path resolves to the index directory itself: " ++ rel)
  | any (== "..") (splitDirectories (normalise rel)) =
      parseRefusal path ("document binding escapes the index directory: " ++ rel)
  | otherwise = Right rel

-- | Strict receipt parser: bounded bytes in, exact keys, exact schema tag,
-- pinned validator identity, in-range cap, bound tool\/profile strings,
-- pinned schema hash, valid index\/frontend\/dependency hashes, non-empty
-- ordered relative document bindings with valid hashes and no duplicate
-- paths, no duplicate dependency snapshots, and a schema text that
-- parses. Any drift refuses.
parseBootNativeReceipt :: FilePath -> String -> Either String PersistedBootNativeReceipt
parseBootNativeReceipt path raw = do
  top <- case parseJson raw of
    Left err -> parseRefusal path ("unparsable JSON: " ++ err)
    Right value -> Right value
  pairs <- case top of
    JObj fields -> Right fields
    _ -> parseRefusal path "top level must be an object"
  _ <- case firstDuplicateKey (map fst pairs) of
    Just dup -> parseRefusal path ("duplicate field: " ++ dup)
    Nothing -> Right ()
  let keys = map fst pairs
  case [key | key <- keys, not (key `elem` receiptKeys)] of
    (bad : _) -> parseRefusal path ("unexpected field: " ++ bad)
    [] -> case [key | key <- receiptKeys, not (key `elem` keys)] of
      (missing : _) -> parseRefusal path ("missing field: " ++ missing)
      [] -> do
        tag <- requireString path pairs "manifest"
        if tag /= bootNativeReceiptSchemaVersion
          then parseRefusal path ("unknown boot native receipt schema: " ++ tag)
          else do
            cap <- requireCap path pairs
            validator <- requireString path pairs "validator"
            if validator /= bootNativeValidatorId
              then parseRefusal path "validator is not the bound native pipeline; refusing"
              else do
                tool <- requireString path pairs "tool"
                if null tool || any (`elem` ("\0\r\n" :: String)) tool
                  then parseRefusal path "tool binding is empty or carries control bytes; refusing"
                  else do
                    profile <- requireString path pairs "profile"
                    if null profile || any (`elem` ("\0\r\n" :: String)) profile
                      then parseRefusal path "profile binding is empty or carries control bytes; refusing"
                      else do
                        schemaSha <- requireSha path pairs "schema_sha256"
                        if schemaSha /= schemaSha256
                          then parseRefusal path "schema hash is not the pinned schema; refusing"
                          else do
                            indexSha <- requireSha path pairs "index_sha256"
                            frontendSha <- requireSha path pairs "frontend_sha256"
                            schemaText <- requireString path pairs "schema_text"
                            if null schemaText
                              then parseRefusal path "schema text is empty; refusing"
                              else case parseJson schemaText of
                                Left err -> parseRefusal path ("schema text unparsable: " ++ err)
                                Right _ -> do
                                  deps <- requireShaArray path pairs "dependencies"
                                  if null deps
                                    then parseRefusal path "dependency list is empty; refusing"
                                    else if hasDuplicateDependencies deps
                                      then parseRefusal path "duplicate dependency snapshot; refusing"
                                      else do
                                        docs <- requireDocRows path pairs
                                        if null docs
                                          then parseRefusal path "document list is empty; refusing"
                                          else if hasDuplicateBindings docs
                                            then parseRefusal path "duplicate document binding; refusing"
                                            else Right (PersistedBootNativeReceipt cap validator tool profile schemaSha indexSha frontendSha schemaText deps docs)

requireField :: FilePath -> [(String, JVal)] -> String -> Either String JVal
requireField path pairs key = case lookup key pairs of
  Just value -> Right value
  Nothing -> parseRefusal path ("missing field: " ++ key)

requireString :: FilePath -> [(String, JVal)] -> String -> Either String String
requireString path pairs key = do
  value <- requireField path pairs key
  case value of
    JStr text -> Right text
    _ -> parseRefusal path ("field is not a string: " ++ key)

requireCap :: FilePath -> [(String, JVal)] -> Either String Integer
requireCap path pairs = do
  value <- requireField path pairs "cap"
  case value of
    JNum raw -> case parseDecimal raw of
      Just n
        | n >= 0 && n <= bootNativeCapMax -> Right n
        | otherwise -> parseRefusal path "cap is outside 0..16777216; refusing"
      Nothing -> parseRefusal path "cap is not an integer; refusing"
    _ -> parseRefusal path "cap is not a number; refusing"

parseDecimal :: String -> Maybe Integer
parseDecimal [] = Nothing
parseDecimal text
  | all isDigit text = Just (strictLeftFold step 0 text)
  | otherwise = Nothing
  where
    step acc c = acc * 10 + toInteger (ord c - ord '0')

requireSha :: FilePath -> [(String, JVal)] -> String -> Either String String
requireSha path pairs key = do
  text <- requireString path pairs key
  if isHexSha256 text
    then Right text
    else parseRefusal path ("field is not a lowercase SHA-256: " ++ key)

requireShaArray :: FilePath -> [(String, JVal)] -> String -> Either String [String]
requireShaArray path pairs key = do
  value <- requireField path pairs key
  case value of
    JArr items -> mapM requireItem items
    _ -> parseRefusal path ("field is not an array: " ++ key)
  where
    requireItem (JStr text)
      | isHexSha256 text = Right text
      | otherwise = parseRefusal path ("array entry is not a lowercase SHA-256: " ++ key)
    requireItem _ = parseRefusal path ("array entry is not a string: " ++ key)

-- | Order-free two-field shape probe: exactly the @path@ and @sha256@
-- keys, in either order, with no extras. Constant time per row.
isPathShaRow :: [(String, a)] -> Bool
isPathShaRow [first, second] =
  (fst first == "path" && fst second == "sha256")
  || (fst first == "sha256" && fst second == "path")
isPathShaRow _ = False

-- | Document rows: exactly @{path, sha256}@, relative non-escaping paths,
-- valid hashes, index order preserved. The two-key shape check is a
-- constant-time direct probe (order-free): the old
-- @sort (map fst fields) == ["path", "sha256"]@ spelling re-sorted
-- every row.
requireDocRows :: FilePath -> [(String, JVal)] -> Either String [(String, String)]
requireDocRows path pairs = do
  value <- requireField path pairs "docs"
  case value of
    JArr rows -> mapM requireRow rows
    _ -> parseRefusal path "docs is not an array"
  where
    requireRow (JObj fields)
      | isPathShaRow fields = do
          docPath <- case lookup "path" fields of
            Just (JStr text) -> Right text
            _ -> parseRefusal path "docs[] path is not a string"
          sha <- case lookup "sha256" fields of
            Just (JStr text) -> Right text
            _ -> parseRefusal path "docs[] sha256 is not a string"
          if not (isHexSha256 sha)
            then parseRefusal path ("docs[] sha256 is not a lowercase SHA-256: " ++ docPath)
            else do
              rel <- checkRelPath path docPath
              Right (rel, sha)
      | otherwise = parseRefusal path "docs[] row must hold exactly path+sha256"
    requireRow _ = parseRefusal path "docs[] row is not an object"

-- | Resolve a parsed receipt against the CURRENT index directory: parse
-- the stored schema text and resolve every relative binding. The stored
-- receipt's own context is rebuilt here so 'checkBootReuse' can compare
-- it field-for-field against the fresh one.
persistedContextAndBindings
  :: PersistedBootNativeReceipt -> FilePath -> Either String (BootNativeContext, [(FilePath, String)])
persistedContextAndBindings receipt indexDir = do
  schema <- case parseJson (persistedSchemaText receipt) of
    Left err -> Left ("boot native receipt schema text unparsable: " ++ err)
    Right value -> Right value
  bindings <- mapM (resolveRow indexDir) (persistedDocs receipt)
  let context = BootNativeContext
        { nativeContextSchema = schema
        , nativeContextCap = persistedCap receipt
        , nativeContextValidator = persistedValidator receipt
        , nativeContextTool = persistedTool receipt
        , nativeContextProfile = persistedProfile receipt
        , nativeContextDependencies = persistedDependencies receipt
        }
  Right (context, bindings)
  where
    resolveRow dir (rel, sha) = do
      checked <- checkRelPath "boot native receipt binding" rel
      Right (normalise (dir </> checked), sha)

-- | Mint a persistable receipt from a fresh 'BootNativeValidated' pass:
-- the context and bindings come from the validated receipt itself, the
-- auxiliary hashes name the pinned schema, the bound index and the
-- verified frontend, and every absolute binding must relativize under
-- the minting index directory without escaping. A refused receipt never
-- mints. The nine stamp bindings are re-validated from the live
-- validated context before anything persists, exactly as the parser
-- enforces them: a partial stamp (out-of-range cap, foreign validator,
-- empty or control-carrying tool, empty profile, empty, malformed or
-- duplicated dependency snapshots, malformed or duplicated binding
-- digests) refuses here, so a partial receipt is never written only to
-- fail at re-read.
mintPersistedReceipt
  :: FilePath -> BootNativeReceipt -> String -> String -> String
  -> Either String PersistedBootNativeReceipt
mintPersistedReceipt _ (BootNativeRefused reasons) _ _ _ =
  Left ("boot native receipt mint refused: the fresh pass did not validate: " ++ show reasons)
mintPersistedReceipt indexDir (BootNativeValidated context bindings) schemaText indexSha frontendSha
  | null schemaText =
      Left "boot native receipt mint refused: schema text is empty"
  | not (isHexSha256 indexSha) =
      Left "boot native receipt mint refused: index hash malformed"
  | not (isHexSha256 frontendSha) =
      Left "boot native receipt mint refused: frontend hash malformed"
  | cap < 0 || cap > bootNativeCapMax =
      Left "boot native receipt mint refused: cap is outside 0..16777216"
  | validator /= bootNativeValidatorId =
      Left "boot native receipt mint refused: validator is not the bound native pipeline"
  | null tool || any (`elem` ("\0\r\n" :: String)) tool =
      Left "boot native receipt mint refused: tool binding is empty or carries control bytes"
  | null profile || any (`elem` ("\0\r\n" :: String)) profile =
      Left "boot native receipt mint refused: profile binding is empty or carries control bytes"
  | null dependencies =
      Left "boot native receipt mint refused: no dependency snapshots"
  | any (not . isHexSha256) dependencies =
      Left "boot native receipt mint refused: dependency snapshot malformed"
  | hasDuplicateDependencies dependencies =
      Left "boot native receipt mint refused: duplicate dependency snapshot"
  | null bindings =
      Left "boot native receipt mint refused: no document bindings"
  | hasDuplicateBindings bindings =
      Left "boot native receipt mint refused: duplicate document bindings"
  | any (not . isHexSha256 . snd) bindings =
      Left "boot native receipt mint refused: document binding digest malformed"
  | otherwise = do
      rels <- mapM (relativize indexDir) bindings
      Right (PersistedBootNativeReceipt
        { persistedCap = cap
        , persistedValidator = validator
        , persistedTool = tool
        , persistedProfile = profile
        , persistedSchemaSha256 = schemaSha256
        , persistedIndexSha256 = indexSha
        , persistedFrontendSha256 = frontendSha
        , persistedSchemaText = schemaText
        , persistedDependencies = dependencies
        , persistedDocs = rels
        })
  where
    cap = nativeContextCap context
    validator = nativeContextValidator context
    tool = nativeContextTool context
    profile = nativeContextProfile context
    dependencies = nativeContextDependencies context
    relativize dir (absolute, sha) = do
      let rel = makeRelative dir absolute
      checked <- checkRelPath ("boot native receipt mint binding: " ++ absolute) rel
      Right (checked, sha)
