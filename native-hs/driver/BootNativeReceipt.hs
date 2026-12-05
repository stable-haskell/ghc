-- SPDX-License-Identifier: Apache-2.0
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
-- Strict bindings carried by the receipt: the versioned schema tag, the
-- owner cap, the validator identity, the install-bound tool (java),
-- the source profile string (ghc\/jdk\/ABI\/machine tuple), the pinned
-- schema hash, the index and frontend hashes, the ordered dependency
-- snapshot hashes, and the ordered @(relpath, digest)@ document bindings
-- (paths relative to the index directory, never absolute, never escaping).
-- Document bytes are bound by hash, never trusted by path.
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
import Data.List (intercalate, sort)
import qualified Data.Set as Set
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
isHexSha256 :: String -> Bool
isHexSha256 sha = length sha == 64 && all isHexLower sha

-- | Duplicate probe over an unordered binding list: exactly the old
-- duplicate-list verdict, decided by one set-insertion pass.
hasDuplicateBindings :: [(String, String)] -> Bool
hasDuplicateBindings rows =
  Set.size (Set.fromList (map fst rows)) /= length rows

-- | Exact receipt top-level keys in render order. The parser requires
-- exactly this set: no missing, no unexpected field.
receiptKeys :: [String]
receiptKeys =
  [ "manifest", "cap", "validator", "tool", "profile"
  , "schema_sha256", "index_sha256", "frontend_sha256"
  , "schema_text", "dependencies", "docs"
  ]

-- | Exact receipt key set as a set, hoisted out of the per-key
-- membership checks in 'parseBootNativeReceipt'.
receiptKeySet :: Set.Set String
receiptKeySet = Set.fromList receiptKeys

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
-- one item per line with no trailing comma otherwise.
renderJsonArray :: [String] -> String
renderJsonArray [] = "[]"
renderJsonArray items =
  "[\n" ++ intercalate ",\n" (map ("    " ++) items) ++ "\n  ]"

-- | Render one persisted receipt deterministically: fixed key order,
-- two-space indent, trailing newline. The SHA record binds these exact
-- bytes, so rendering must never drift.
renderBootNativeReceiptJson :: PersistedBootNativeReceipt -> String
renderBootNativeReceiptJson receipt =
  "{\n"
  ++ "  \"manifest\": \"" ++ bootNativeReceiptSchemaVersion ++ "\",\n"
  ++ "  \"cap\": " ++ show (persistedCap receipt) ++ ",\n"
  ++ "  \"validator\": \"" ++ escapeJsonString (persistedValidator receipt) ++ "\",\n"
  ++ "  \"tool\": \"" ++ escapeJsonString (persistedTool receipt) ++ "\",\n"
  ++ "  \"profile\": \"" ++ escapeJsonString (persistedProfile receipt) ++ "\",\n"
  ++ "  \"schema_sha256\": \"" ++ persistedSchemaSha256 receipt ++ "\",\n"
  ++ "  \"index_sha256\": \"" ++ persistedIndexSha256 receipt ++ "\",\n"
  ++ "  \"frontend_sha256\": \"" ++ persistedFrontendSha256 receipt ++ "\",\n"
  ++ "  \"schema_text\": \"" ++ escapeJsonString (persistedSchemaText receipt) ++ "\",\n"
  ++ "  \"dependencies\": " ++ renderJsonArray (map quote (persistedDependencies receipt)) ++ ",\n"
  ++ "  \"docs\": " ++ renderJsonArray (map quoteDoc (persistedDocs receipt)) ++ "\n"
  ++ "}\n"
  where
    quote sha = "\"" ++ sha ++ "\""
    quoteDoc (path, sha) =
      "{\"path\": \"" ++ escapeJsonString path ++ "\", \"sha256\": \"" ++ sha ++ "\"}"

-- | Parse failure reason (the caller maps it to a reuse refusal that
-- falls back to full validation, never to a run failure).
parseRefusal :: FilePath -> String -> Either String a
parseRefusal path why = Left ("boot native receipt refused at " ++ path ++ ": " ++ why)

-- | Relative-path discipline shared by the parser and the resolver: a
-- binding must be non-empty, NUL-free, relative, and must not escape
-- the index directory through a @..@ component.
checkRelPath :: FilePath -> String -> Either String String
checkRelPath path rel
  | null rel || any (== '\0') rel =
      parseRefusal path "document binding path is empty or NUL-carrying; refusing"
  | isAbsolute rel =
      parseRefusal path ("document binding path must be relative: " ++ rel)
  | any (== "..") (splitDirectories (normalise rel)) =
      parseRefusal path ("document binding escapes the index directory: " ++ rel)
  | otherwise = Right rel

-- | Strict receipt parser: bounded bytes in, exact keys, exact schema tag,
-- pinned validator identity, in-range cap, bound tool\/profile strings,
-- pinned schema hash, valid index\/frontend\/dependency hashes, non-empty
-- ordered relative document bindings with valid hashes and no duplicate
-- paths, and a schema text that parses. Any drift refuses.
parseBootNativeReceipt :: FilePath -> String -> Either String PersistedBootNativeReceipt
parseBootNativeReceipt path raw = do
  top <- case parseJson raw of
    Left err -> parseRefusal path ("unparsable JSON: " ++ err)
    Right value -> Right value
  pairs <- case top of
    JObj fields -> Right fields
    _ -> parseRefusal path "top level must be an object"
  let keys = map fst pairs
      keySet = Set.fromList keys
  case [key | key <- keys, key `Set.notMember` receiptKeySet] of
    (bad : _) -> parseRefusal path ("unexpected field: " ++ bad)
    [] -> case [key | key <- receiptKeys, key `Set.notMember` keySet] of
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
                    if null profile
                      then parseRefusal path "profile binding is empty; refusing"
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
  | all isDigit text = Just (foldl' step 0 text)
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

-- | Document rows: exactly @{path, sha256}@, relative non-escaping paths,
-- valid hashes, index order preserved.
requireDocRows :: FilePath -> [(String, JVal)] -> Either String [(String, String)]
requireDocRows path pairs = do
  value <- requireField path pairs "docs"
  case value of
    JArr rows -> mapM requireRow rows
    _ -> parseRefusal path "docs is not an array"
  where
    requireRow (JObj fields)
      | sort (map fst fields) == ["path", "sha256"] = do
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
-- mints.
mintPersistedReceipt
  :: FilePath -> BootNativeReceipt -> String -> String -> String
  -> Either String PersistedBootNativeReceipt
mintPersistedReceipt indexDir receipt schemaText indexSha frontendSha =
  case receipt of
    BootNativeRefused reasons ->
      Left ("boot native receipt mint refused: the fresh pass did not validate: " ++ show reasons)
    BootNativeValidated context bindings
      | null schemaText ->
          Left "boot native receipt mint refused: schema text is empty"
      | not (isHexSha256 indexSha) ->
          Left "boot native receipt mint refused: index hash malformed"
      | not (isHexSha256 frontendSha) ->
          Left "boot native receipt mint refused: frontend hash malformed"
      | null bindings ->
          Left "boot native receipt mint refused: no document bindings"
      | hasDuplicateBindings bindings ->
          Left "boot native receipt mint refused: duplicate document bindings"
      | otherwise -> do
          rels <- mapM (relativize indexDir) bindings
          Right (PersistedBootNativeReceipt
            { persistedCap = nativeContextCap context
            , persistedValidator = nativeContextValidator context
            , persistedTool = nativeContextTool context
            , persistedProfile = nativeContextProfile context
            , persistedSchemaSha256 = schemaSha256
            , persistedIndexSha256 = indexSha
            , persistedFrontendSha256 = frontendSha
            , persistedSchemaText = schemaText
            , persistedDependencies = nativeContextDependencies context
            , persistedDocs = rels
            })
  where
    relativize dir (absolute, sha) = do
      let rel = makeRelative dir absolute
      checked <- checkRelPath ("boot native receipt mint binding: " ++ absolute) rel
      Right (checked, sha)
