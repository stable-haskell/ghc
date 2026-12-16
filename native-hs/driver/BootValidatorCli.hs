-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure command/result contracts for the compiler-owned Java validator CLI.
--
-- This module prepares and strictly parses ValidatorCli invocations; it
-- spawns no process and reads no files. Actual supervised execution, jar
-- path binding and deadline supervision stay future parent-owned
-- integration work. No consumer depends on this interface yet.
--
-- Pinned contract (code-evident from jvm/compiler and jvm/validator):
-- engine ghcjvm.validator 1.0.0, schema jstg-v2.schema.json at the SHA
-- below, CLI "ghcjvm-validator-cli 1.0.0", versions 2.0/2.1/2.2-draft/2.3-draft.
-- The CLI prints exactly one tab-separated line per document in argument
-- order: "VALID <doc>" or "REFUSED <doc> <rule> <path> <message>", with
-- backslash, tab, LF and CR escaped. Exit 0 means every document valid,
-- 1 means refusal (or watchdog self-expiry, disambiguated by parsing the
-- TIMEOUT line), 2 means usage error. Absolute document paths only.
module BootValidatorCli
  ( CliContract (..)
  , pinnedContract
  , DocVerdict (..)
  , ExitMeaning (..)
  , buildArgv
  , validateContractInputs
  , parseVersionLine
  , parseResultLine
  , interpretExit
  , aggregateResults
  , dropTrailingEmpty
  , firstRefusalRow
  , deadlineFits
  ) where

-- | Caller-owned invocation contract. The jar/classpath binding is NOT
-- carried here: the future supervised caller binds the exact R5-built
-- validator artifact and passes its launch path through 'cliJava'.
data CliContract = CliContract
  { cliJava :: !FilePath
  , cliDeadlineMs :: !Integer
  , cliEngine :: !String
  , cliEngineVersion :: !String
  , cliSchemaId :: !String
  , cliSchemaSha256 :: !String
  } deriving (Eq, Show)

-- | The pinned R5 contract. Any field mismatch at runtime refuses; never
-- weaken these to match a diverged helper.
pinnedContract :: FilePath -> Integer -> CliContract
pinnedContract java deadline = CliContract
  { cliJava = java
  , cliDeadlineMs = deadline
  , cliEngine = "ghcjvm.validator"
  , cliEngineVersion = "1.0.0"
  , cliSchemaId = "jstg-v2.schema.json"
  , cliSchemaSha256 = "840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd"
  }

-- | One parsed result line. Only the first finding per document is
-- reported by the CLI; its rule names the refusing stage.
data DocVerdict
  = DocValid !FilePath
  | DocRefused !FilePath !String !String !String
  deriving (Eq, Show)

-- | Exit-code meaning after parsing stdout. A nonzero exit with no
-- parsable lines is an infrastructure failure, never a verdict.
data ExitMeaning
  = ExitAllValid
  | ExitRefused
  | ExitTimeout
  | ExitUsage !String
  | ExitNoEvidence !String
  deriving (Eq, Show)

-- | B3: shared cold-path diagnostic truncation bound. The refusal
-- strings below are never verdict inputs; one named constant keeps
-- every truncation identical without re-deriving it per call.
diagnosticChars :: Int
diagnosticChars = 256

-- | Exact argv: java, deadline flag, absolute documents in order. Relative
-- documents refuse here, matching the CLI's absolute-path gate.
buildArgv :: CliContract -> [FilePath] -> Either String [String]
buildArgv contract documents = do
  validateContractInputs contract documents
  -- B3: cons the fixed three-element prefix directly onto the caller
  -- list instead of copying it through an intermediate (++) spine.
  Right (cliJava contract : "--deadline-ms" : show (cliDeadlineMs contract) : documents)

validateContractInputs :: CliContract -> [FilePath] -> Either String ()
validateContractInputs contract documents
  | cliDeadlineMs contract < 1 = Left "deadline must be at least 1ms"
  | null documents = Left "at least one document is required"
  | not (all isAbsolute documents) = Left "document paths must be absolute"
  | null (cliJava contract) || '\0' `elem` cliJava contract
      = Left "java binary path must be nonempty and NUL-free"
  | any hasNul documents = Left "document paths must be NUL-free"
  | not pinnedFields = Left "contract does not match the pinned validator contract"
  | otherwise = Right ()
  where
    isAbsolute ('/' : _) = True
    isAbsolute _ = False
    hasNul doc = '\0' `elem` doc
    pinned = pinnedContract (cliJava contract) (cliDeadlineMs contract)
    pinnedFields =
      cliEngine contract == cliEngine pinned
        && cliEngineVersion contract == cliEngineVersion pinned
        && cliSchemaId contract == cliSchemaId pinned
        && cliSchemaSha256 contract == cliSchemaSha256 pinned

-- | Pin the --version line against the expected contract. The line shape
-- is "<cli-version> contract schema=<id>@<sha> engine=<engine>/<version>".
parseVersionLine :: CliContract -> String -> Either String ()
parseVersionLine contract line =
  case words line of
    ("ghcjvm-validator-cli" : "1.0.0" : "contract" : rest) ->
      case rest of
        [schemaPart, enginePart] ->
          case (stripPrefix "schema=" schemaPart, stripPrefix "engine=" enginePart) of
            (Just schemaRef, Just engineRef) ->
              case (break (== '@') schemaRef, break (== '/') engineRef) of
                ((schemaId, '@' : sha), (engine, '/' : version))
                  | schemaId == cliSchemaId contract
                  , sha == cliSchemaSha256 contract
                  , engine == cliEngine contract
                  , version == cliEngineVersion contract -> Right ()
                _ -> Left ("version line contract mismatch: " ++ take 256 line)
            _ -> Left ("version line contract mismatch: " ++ take diagnosticChars line)
        _ -> Left ("version line contract mismatch: " ++ take diagnosticChars line)
    _ -> Left ("version line is not a validator CLI version: " ++ take diagnosticChars line)

stripPrefix :: String -> String -> Maybe String
stripPrefix [] rest = Just rest
stripPrefix _ [] = Nothing
stripPrefix (p : ps) (c : cs)
  | p == c = stripPrefix ps cs
  | otherwise = Nothing

-- | Strict TSV parse: "VALID <doc>" (2 fields) or
-- "REFUSED <doc> <rule> <path> <message>" (5 fields). Anything else,
-- including a blank line or a wrong verdict word, refuses.
parseResultLine :: String -> Either String DocVerdict
parseResultLine line = case splitTabs line of
  ["VALID", doc] -> DocValid <$> unescapeField doc
  ["REFUSED", doc, rule, path, message] ->
    DocRefused <$> unescapeField doc <*> unescapeField rule
      <*> unescapeField path <*> unescapeField message
  _ -> Left ("unexpected validator output line: " ++ take 256 line)

-- B3: single left-to-right pass with an explicit reversed-field
-- accumulator. The old right-nested shape rebuilt every leading field
-- per character with call-stack depth proportional to the line length;
-- this version runs in constant stack with one allocation per field.
splitTabs :: String -> [String]
splitTabs = go [] []
  where
    go :: String -> [String] -> String -> [String]
    go current fields [] = reverse (reverse current : fields)
    go current fields ('\t' : rest) = go [] (reverse current : fields) rest
    go current fields (c : rest) = go (c : current) fields rest

-- B3: tail-recursive single pass with a reversed accumulator instead
-- of the old right-nested (<$>) chain, whose stack depth grew with
-- the field length. Output bytes are identical, including refusal
-- positions: the first offending escape or raw control still wins.
unescapeField :: String -> Either String String
unescapeField = go []
  where
    go :: String -> String -> Either String String
    go acc [] = Right (reverse acc)
    go acc ('\\' : 't' : rest) = go ('\t' : acc) rest
    go acc ('\\' : 'n' : rest) = go ('\n' : acc) rest
    go acc ('\\' : 'r' : rest) = go ('\r' : acc) rest
    go acc ('\\' : '\\' : rest) = go ('\\' : acc) rest
    go _ ('\\' : c : _) = Left ("bad escape in validator field: \\" ++ [c])
    go _ ('\t' : _) = Left "raw tab inside validator field"
    go _ ('\n' : _) = Left "raw newline inside validator field"
    go _ ('\r' : _) = Left "raw carriage return inside validator field"
    go acc (c : rest) = go (c : acc) rest

-- B3: single-pass row classifier. The old shape ran up to three
-- separate 'all'/'any' scans over the rows per exit code; this strict
-- walk collects every flag in one left-to-right pass with strict
-- fields so no per-row thunk chain is retained. Meanings are unchanged.
data VerdictFlags = VerdictFlags
  { flagsAllValid :: !Bool
  , flagsAnyRefused :: !Bool
  , flagsAnyTimeout :: !Bool
  , flagsEmpty :: !Bool
  }

classifyVerdicts :: [DocVerdict] -> VerdictFlags
classifyVerdicts = go (VerdictFlags True False False True)
  where
    go :: VerdictFlags -> [DocVerdict] -> VerdictFlags
    go acc [] = acc
    go acc (verdict : rest) =
      let acc' = step acc verdict
      in acc' `seq` go acc' rest
    step acc verdict = VerdictFlags
      (flagsAllValid acc && isValid verdict)
      (flagsAnyRefused acc || isRefused verdict)
      (flagsAnyTimeout acc || isTimeout verdict)
      False

-- | Exit-code meaning given the parsed stdout lines. Exit 1 with a
-- TIMEOUT line is a timeout, not an ordinary refusal; exit 1 with no
-- parsable lines carries no verdict at all.
interpretExit :: Int -> [DocVerdict] -> ExitMeaning
interpretExit code verdicts = case code of
  0
    | flagsEmpty flags -> ExitNoEvidence "exit 0 with no output lines"
    | flagsAllValid flags -> ExitAllValid
    | otherwise -> ExitNoEvidence "exit 0 with a non-valid line"
  1
    | flagsAnyTimeout flags -> ExitTimeout
    | flagsAnyRefused flags -> ExitRefused
    | otherwise -> ExitNoEvidence "exit 1 with no refusal row"
  2 -> ExitUsage "validator CLI usage error"
  _ -> ExitNoEvidence ("validator CLI unexpected exit: " ++ show code)
  where
    flags = classifyVerdicts verdicts

-- | Coverage-checked aggregation for a future consumer: the parsed rows
-- must cover EXACTLY the requested paths, one-to-one in order. Missing,
-- duplicate, reordered or unexpected rows refuse here, so partial rows can
-- never launder into an all-valid PASS. Exit meaning follows 'interpretExit'.
aggregateResults :: Int -> [FilePath] -> [DocVerdict] -> Either String ExitMeaning
aggregateResults code requested verdicts
  | rowsCover requested verdicts = Right (interpretExit code verdicts)
  | otherwise =
      Left ("validator rows do not cover the requested paths one-to-one in order")
  where
    -- B3: direct one-to-one ordered comparison without materializing
    -- the intermediate projected path list the old (/=) shape built.
    rowsCover :: [FilePath] -> [DocVerdict] -> Bool
    rowsCover [] [] = True
    rowsCover (want : wants) (DocValid got : rest) =
      want == got && rowsCover wants rest
    rowsCover (want : wants) (DocRefused got _ _ _ : rest) =
      want == got && rowsCover wants rest
    rowsCover _ _ = False

isValid :: DocVerdict -> Bool
isValid (DocValid _) = True
isValid _ = False

isRefused :: DocVerdict -> Bool
isRefused (DocRefused _ _ _ _) = True
isRefused _ = False

isTimeout :: DocVerdict -> Bool
isTimeout (DocRefused _ rule _ _) = rule == "TIMEOUT"
isTimeout _ = False

-- | Drop exactly one trailing empty line (the CLI's final newline).
-- Anything else, including interior blanks, is kept for the parser.
-- B3: single left-to-right pass; the old shape reversed the whole row
-- list twice to inspect the last element.
dropTrailingEmpty :: [String] -> [String]
dropTrailingEmpty [] = []
dropTrailingEmpty [row]
  | null row = []
  | otherwise = [row]
dropTrailingEmpty (row : rest) = row : dropTrailingEmpty rest

-- | First refusal row, if any.
firstRefusalRow :: [DocVerdict] -> Maybe DocVerdict
firstRefusalRow [] = Nothing
firstRefusalRow (row@(DocRefused _ _ _ _) : _) = Just row
firstRefusalRow (_ : rest) = firstRefusalRow rest

-- | True when the Java deadline (ms) is strictly below the supervisor
-- timeout (s): the supervisor always outlives the tool budget.
deadlineFits :: Integer -> Double -> Bool
deadlineFits deadlineMs timeoutSecs =
  timeoutSecs > 0 && fromIntegral deadlineMs / 1000 < timeoutSecs
