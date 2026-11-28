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

-- | Exact argv: java, deadline flag, absolute documents in order. Relative
-- documents refuse here, matching the CLI's absolute-path gate.
buildArgv :: CliContract -> [FilePath] -> Either String [String]
buildArgv contract documents = do
  validateContractInputs contract documents
  Right ([cliJava contract, "--deadline-ms", show (cliDeadlineMs contract)] ++ documents)

validateContractInputs :: CliContract -> [FilePath] -> Either String ()
validateContractInputs contract documents
  | cliDeadlineMs contract < 1 = Left "deadline must be at least 1ms"
  | null documents = Left "at least one document is required"
  | not (all isAbsolute documents) = Left "document paths must be absolute"
  | otherwise = Right ()
  where
    isAbsolute ('/' : _) = True
    isAbsolute _ = False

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
            _ -> Left ("version line contract mismatch: " ++ take 256 line)
        _ -> Left ("version line contract mismatch: " ++ take 256 line)
    _ -> Left ("version line is not a validator CLI version: " ++ take 256 line)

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

splitTabs :: String -> [String]
splitTabs [] = [""]
splitTabs ('\t' : rest) = "" : splitTabs rest
splitTabs (c : rest) = case splitTabs rest of
  (first : others) -> (c : first) : others
  [] -> [[c]]

unescapeField :: String -> Either String String
unescapeField = go
  where
    go [] = Right []
    go ('\\' : 't' : rest) = ('\t' :) <$> go rest
    go ('\\' : 'n' : rest) = ('\n' :) <$> go rest
    go ('\\' : 'r' : rest) = ('\r' :) <$> go rest
    go ('\\' : '\\' : rest) = ('\\' :) <$> go rest
    go ('\\' : c : _) = Left ("bad escape in validator field: \\" ++ [c])
    go ('\t' : _) = Left "raw tab inside validator field"
    go ('\n' : _) = Left "raw newline inside validator field"
    go ('\r' : _) = Left "raw carriage return inside validator field"
    go (c : rest) = (c :) <$> go rest

-- | Exit-code meaning given the parsed stdout lines. Exit 1 with a
-- TIMEOUT line is a timeout, not an ordinary refusal; exit 1 with no
-- parsable lines carries no verdict at all.
interpretExit :: Int -> [DocVerdict] -> ExitMeaning
interpretExit 0 [] = ExitNoEvidence "exit 0 with no output lines"
interpretExit 0 verdicts
  | all isValid verdicts = ExitAllValid
  | otherwise = ExitNoEvidence "exit 0 with a non-valid line"
interpretExit 1 verdicts
  | any isTimeout verdicts = ExitTimeout
  | any isRefused verdicts = ExitRefused
  | otherwise = ExitNoEvidence "exit 1 with no refusal row"
interpretExit 2 _ = ExitUsage "validator CLI usage error"
interpretExit code _ = ExitNoEvidence ("validator CLI unexpected exit: " ++ show code)

-- | Coverage-checked aggregation for a future consumer: the parsed rows
-- must cover EXACTLY the requested paths, one-to-one in order. Missing,
-- duplicate, reordered or unexpected rows refuse here, so partial rows can
-- never launder into an all-valid PASS. Exit meaning follows 'interpretExit'.
aggregateResults :: Int -> [FilePath] -> [DocVerdict] -> Either String ExitMeaning
aggregateResults code requested verdicts
  | verdictPaths verdicts /= requested =
      Left ("validator rows do not cover the requested paths one-to-one in order")
  | otherwise = Right (interpretExit code verdicts)

verdictPaths :: [DocVerdict] -> [FilePath]
verdictPaths = map pathOf
  where
    pathOf (DocValid path) = path
    pathOf (DocRefused path _ _ _) = path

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
dropTrailingEmpty :: [String] -> [String]
dropTrailingEmpty [] = []
dropTrailingEmpty rows = case reverse rows of
  ("" : rest) -> reverse rest
  _ -> rows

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
