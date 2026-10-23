-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused boot-document validation controls and an explicit real-document
-- traversal mode. The no-argument refusal controls use a synthetic schema and
-- are NOT producer evidence. They preserve input, stage, ordering and
-- determinism checks only.
--
-- Usage: boot-validation-check [--controls | --documents SCHEMA MAX_BYTES DOCUMENT...
--   | --probe-largest SCHEMA DOC [REF] | --corpus-denominator SCHEMA LIST MAX_BYTES]
-- The documents mode requires the caller-bound exact JSTG schema and at least
-- one document in validated index order. It admits only if every bounded read
-- and all ten FullValidation stages pass. MAX_BYTES is an explicit integer in
-- 1..16777216; larger files refuse rather than widening the boot canonical
-- decoder's 16 MiB character bound. Schema reads retain their separate 1 MiB
-- cap. The caller binds schema/document identities and order. The 207-document
-- boot corpus is NOT claimed to pass. Actual schema/document execution remains
-- UNRUN until the bounded pinned-GHC qualification window.
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory and filepath,
-- with -i boot-validation, jstg-input, jstg-validate, jstg-reader.
module Main (main) where

import BootCanonicalJson (decodeBootCanonical)
import BootValidation (BootFailure (..), validateBootDocuments, validateBootTexts)
import BoundedInput (BoundedInput (..), InputFailure, readBoundedInput)
import Control.Exception (bracket, onException)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import FullValidation (validateBootPipelineStages)
import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (validateBootSchemaWithStats)
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory,
                         removeDirectoryRecursive, removeFile)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, openTempFile, stderr)
import System.Environment (getArgs)
import Validate (Verdict (..))

-- | Refusal-model schema placeholder: synthetic refusals below never depend
-- on the verdict it would give a real JSTG document.
schema :: JVal
schema = JObj [("const", JNull)]

isSemantic :: Either BootFailure () -> Bool
isSemantic (Left (BootSemantic _ _ _)) = True
isSemantic _ = False

isSuccess :: Either BootFailure () -> Bool
isSuccess (Right ()) = True
isSuccess _ = False

isInput :: Either BootFailure () -> Bool
isInput (Left (BootInput _)) = True
isInput _ = False

semanticStage :: Either BootFailure () -> String
semanticStage (Left (BootSemantic _ stage _)) = stage
semanticStage _ = "no-semantic-failure"

failurePath :: Either BootFailure () -> FilePath
failurePath (Left (BootSemantic path _ _)) = path
failurePath _ = "no-semantic-failure"

sameBootOutcome :: Either BootFailure () -> Either BootFailure () -> Bool
sameBootOutcome (Right ()) (Right ()) = True
sameBootOutcome (Left (BootSemantic pathA stageA reasonA))
                (Left (BootSemantic pathB stageB reasonB)) =
  pathA == pathB && stageA == stageB && reasonA == reasonB
sameBootOutcome _ _ = False

isCanonicalUncovered :: Either BootFailure () -> Bool
isCanonicalUncovered (Left (BootSemantic _ "canonical" reason)) =
  "uncovered:" `isPrefixOf` reason
isCanonicalUncovered _ = False

refuse :: String -> IO a
refuse message = hPutStrLn stderr ("BootValidationCheck: " ++ message) >> exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

data SchemaFailure = SchemaInputFailure !InputFailure | SchemaParseFailure !String
  deriving (Show)

loadSchema :: Integer -> FilePath -> IO (Either SchemaFailure JVal)
loadSchema cap path = do
  input <- readBoundedInput cap path
  case input of
    Left failure -> return (Left (SchemaInputFailure failure))
    Right bounded -> case parseJson (decodedText bounded) of
      Left failure -> return (Left (SchemaParseFailure failure))
      Right parsed -> return (Right parsed)

isSchemaInputFailure :: Either SchemaFailure JVal -> Bool
isSchemaInputFailure (Left (SchemaInputFailure _)) = True
isSchemaInputFailure _ = False

isSchemaParseFailure :: Either SchemaFailure JVal -> Bool
isSchemaParseFailure (Left (SchemaParseFailure _)) = True
isSchemaParseFailure _ = False

-- Reserve a unique marker atomically, then create a fresh sibling directory
-- while that marker still excludes collisions. The bracket removes only the
-- directory this invocation created; it never probes or deletes a fixed path.
withOwnedScratch :: (FilePath -> IO a) -> IO a
withOwnedScratch = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      tmp <- getTemporaryDirectory
      (marker, handle) <- openTempFile tmp "boot-validation-check-"
      hClose handle `onException` removeFile marker
      let scratch = marker ++ ".dir"
      createDirectory scratch `onException` removeFile marker
      removeFile marker `onException` removeDirectoryRecursive scratch
      return scratch

runControls :: IO ()
runControls = withOwnedScratch $ \scratch -> do
  let missing = scratch </> "absent.json"
      big = scratch </> "oversize.json"
      raw = scratch </> "binary.json"
      tooDeep = replicate 513 '[' ++ "0" ++ replicate 513 ']'
  writeFile big "null"
  BS.writeFile raw (BS.pack [0xFF, 0xFE, 0x00])
  writeFile (scratch </> "malformed.json") "nul"
  writeFile (scratch </> "noncanonical.json") "{\"b\":1,\"a\":0}"
  writeFile (scratch </> "semantic.json") "0"
  missingCase <- validateBootDocuments schema 1048576 [missing]
  bigCase <- validateBootDocuments schema 3 [big]
  rawCase <- validateBootDocuments schema 1048576 [raw]
  semanticCase <- validateBootDocuments schema 1048576 [scratch </> "semantic.json"]
  missingSchema <- loadSchema 1048576 missing
  oversizeSchema <- loadSchema 3 big
  malformedSchema <- loadSchema 1048576 (scratch </> "malformed.json")
  results <- sequence
    [ check "empty index succeeds" (isSuccess (validateBootTexts schema []))
    , check "missing document is an input refusal" (isInput missingCase)
    , check "oversize document is an input refusal" (isInput bigCase)
    , check "non-UTF8 document is an input refusal" (isInput rawCase)
    , check "malformed document refuses at canonical preflight"
        (semanticStage (validateBootTexts schema [("m", "nul")]) == "canonical")
    , check "null document refuses at canonical preflight"
        (semanticStage (validateBootTexts schema [("z", "null")]) == "canonical")
    , check "canonical depth limit is an uncovered canonical refusal"
        (isCanonicalUncovered (validateBootTexts schema [("d", tooDeep)]))
    , check "noncanonical document fails at canonical"
        (semanticStage (validateBootTexts schema [("n", "{\"b\":1,\"a\":0}")]) == "canonical")
    , check "canonical scalar reaches later semantic validation"
        (isSemantic semanticCase && semanticStage semanticCase /= "canonical")
    , check "first refusal wins in document order"
        (failurePath (validateBootTexts schema [("a", "nul"), ("b", "null")]) == "a"
          && failurePath (validateBootTexts schema [("b", "null"), ("a", "nul")]) == "b")
    , check "same input gives the same failure"
        (sameBootOutcome
          (validateBootTexts schema [("a", "nul"), ("b", "null")])
          (validateBootTexts schema [("a", "nul"), ("b", "null")]))
    , check "document cap accepts both supported endpoints"
        (parseCap "1" == Just 1 && parseCap "16777216" == Just 16777216)
    , check "document cap rejects values outside its supported range"
        (parseCap "0" == Nothing && parseCap "16777217" == Nothing)
    , check "missing schema is a bounded-input refusal" (isSchemaInputFailure missingSchema)
    , check "oversize schema is a bounded-input refusal" (isSchemaInputFailure oversizeSchema)
    , check "malformed schema fails at parse" (isSchemaParseFailure malformedSchema)
    ]
  if and results
    then hPutStrLn stderr ("BootValidationCheck: " ++ show (length results) ++ " checks passed")
    else exitFailure

parseCap :: String -> Maybe Integer
parseCap raw = case reads raw of
  [(cap, "")] | cap >= 1 && cap <= 16777216 -> Just cap
  _ -> Nothing

runDocuments :: FilePath -> Integer -> [FilePath] -> IO ()
runDocuments schemaPath cap documents = do
  schemaResult <- loadSchema 1048576 schemaPath
  case schemaResult of
    Left (SchemaInputFailure failure) ->
      refuse ("schema input refusal: " ++ show failure)
    Left (SchemaParseFailure failure) ->
      refuse ("malformed schema " ++ schemaPath ++ ": " ++ take 512 failure)
    Right actualSchema -> do
      result <- validateBootDocuments actualSchema cap documents
      case result of
        Right () -> putStrLn ("PASS bounded boot-document traversal: " ++ show (length documents)
                              ++ " ordered documents; cap=" ++ show cap)
        Left (BootInput failure) -> refuse ("input refusal: " ++ show failure)
        Left (BootSemantic path stage reason) ->
          refuse ("semantic refusal at " ++ stage ++ " for " ++ path ++ ": " ++ take 512 reason)
-- | Largest-document native selected-domain probe. The caller binds SCHEMA
-- and DOC (expected: the 207-document retained corpus member
-- @retained/GHC.Internal.Classes.jstg.json@); absent fixtures report SKIP
-- and exit zero without touching the corpus. A present document is read
-- under the 16 MiB boot character cap and staged through
-- 'validateBootPipelineStages'; when canonical, the decoded tree is also
-- measured once with 'validateBootSchemaWithStats' so the probe carries
-- selected-domain shape counters alongside the verdict. An optional REF
-- file holds the
-- caller-bound independent pinned-reference summary line (for example
-- produced by the pinned Python oracle); a mismatch refuses. A reported
-- refusal is a diagnostic finding, never an admission, and no corpus-wide
-- qualification is claimed.
runLargestDoc :: FilePath -> FilePath -> Maybe FilePath -> IO ()
runLargestDoc schemaPath docPath maybeRef = do
  haveSchema <- doesFileExist schemaPath
  haveDoc <- doesFileExist docPath
  if not haveSchema || not haveDoc
    then putStrLn ("SKIP largest-doc probe: absent fixture"
      ++ (if not haveSchema then " schema=" ++ schemaPath else "")
      ++ (if not haveDoc then " doc=" ++ docPath else ""))
    else do
      schemaResult <- loadSchema 1048576 schemaPath
      case schemaResult of
        Left failure -> refuse ("schema problem: " ++ show failure)
        Right actualSchema -> do
          input <- readBoundedInput 16777216 docPath
          case input of
            Left failure -> refuse ("input refusal: " ++ show failure)
            Right bounded -> do
              let raw = decodedText bounded
                  stages = validateBootPipelineStages actualSchema raw
              mapM_ (\(stage, verdict) -> putStrLn ("stage " ++ stage ++ " " ++ show verdict)) stages
              case decodeBootCanonical raw of
                Left failure -> putStrLn ("stats none: canonical refusal " ++ show failure)
                Right doc ->
                  let (verdict, stats) = validateBootSchemaWithStats actualSchema doc
                  in do
                    putStrLn ("verdict " ++ show verdict)
                    putStrLn ("stats " ++ show stats)
              putStrLn ("summary " ++ summarizeStages stages)
              case maybeRef of
                Nothing -> pure ()
                Just refPath -> do
                  haveRef <- doesFileExist refPath
                  if not haveRef
                    then putStrLn ("SKIP reference comparison: absent " ++ refPath)
                    else do
                      expected <- readFile refPath
                      let want = firstLine expected
                          got = summarizeStages stages
                      if want == got
                        then putStrLn "reference MATCH"
                        else refuse ("reference MISMATCH: native " ++ got ++ " reference " ++ want)
  where
    refuse message = hPutStrLn stderr ("BootValidationCheck: " ++ message) >> exitFailure

summarizeStages :: [(String, Verdict)] -> String
summarizeStages stages = case dropWhile (isPass . snd) stages of
  [] -> "PASS"
  (stage, Fail _) : _ -> "REFUSAL@" ++ stage ++ ":Fail"
  (stage, Uncovered _) : _ -> "REFUSAL@" ++ stage ++ ":Uncovered"
  _ -> "REFUSAL@unknown"
  where
    isPass Pass = True
    isPass _ = False

firstLine :: String -> String
firstLine content = case lines content of
  (line : _) -> filter (/= '\r') line
  [] -> ""

-- | Truthful corpus denominator. The caller binds SCHEMA and LIST (one
-- document path per line, expected: the 207 retained corpus paths in
-- validated index order); an absent list reports SKIP and exits zero.
-- Every listed document is classified independently -- pass, input, the
-- canonical preflight outcome, unsupported, or the refusing semantic stage
-- -- and the counts are reported with the denominator. This command exits
-- zero as a diagnostic report even when nothing passes; it never claims
-- corpus qualification.
runCorpusDenominator :: FilePath -> FilePath -> Integer -> IO ()
runCorpusDenominator schemaPath listPath cap = do
  haveSchema <- doesFileExist schemaPath
  haveList <- doesFileExist listPath
  if not haveSchema || not haveList
    then putStrLn ("SKIP corpus denominator: absent fixture"
      ++ (if not haveSchema then " schema=" ++ schemaPath else "")
      ++ (if not haveList then " list=" ++ listPath else ""))
    else do
      schemaResult <- loadSchema 1048576 schemaPath
      case schemaResult of
        Left failure -> refuse ("schema problem: " ++ show failure)
        Right actualSchema -> do
          content <- readBoundedInput 1048576 listPath
          case content of
            Left failure -> refuse ("list input refusal: " ++ show failure)
            Right bounded -> do
              let paths = [line | line <- lines (decodedText bounded), not (null line)]
              results <- mapM (classifyOne actualSchema cap) paths
              mapM_ (\(path, cls) -> putStrLn ("doc " ++ cls ++ " " ++ path)) results
              let tally cls = length [() | (_, found) <- results, found == cls]
              putStrLn ("denominator " ++ show (length results)
                ++ " pass=" ++ show (tally "pass")
                ++ " input=" ++ show (tally "input")
                ++ " canonical=" ++ show (tally "canonical")
                ++ " canonical-boundary=" ++ show (tally "canonical-boundary")
                ++ " unsupported=" ++ show (tally "unsupported")
                ++ " other-semantic=" ++ show (length
                    [() | (_, found) <- results, "semantic:" `isPrefixOf` found]))
  where
    refuse message = hPutStrLn stderr ("BootValidationCheck: " ++ message) >> exitFailure

classifyOne :: JVal -> Integer -> FilePath -> IO (FilePath, String)
classifyOne boundSchema cap path = do
  input <- readBoundedInput cap path
  case input of
    Left _ -> return (path, "input")
    Right bounded ->
      case validateBootTexts boundSchema [(path, decodedText bounded)] of
        Right () -> return (path, "pass")
        Left (BootInput _) -> return (path, "input")
        Left (BootSemantic _ stage reason)
          | stage == "canonical" && "uncovered:" `isPrefixOf` reason ->
              return (path, "canonical-boundary")
          | stage == "canonical" -> return (path, "canonical")
          | "uncovered:" `isPrefixOf` reason -> return (path, "unsupported")
          | otherwise -> return (path, "semantic:" ++ stage)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runControls
    ["--controls"] -> runControls
    ["--documents", _, _] -> usage
    ("--documents" : schemaPath : capRaw : documents) ->
      case (parseCap capRaw, documents) of
        (Just cap, _ : _) -> runDocuments schemaPath cap documents
        (Nothing, _) -> usage
        (_, []) -> usage
    ["--probe-largest", schemaPath, docPath] ->
      runLargestDoc schemaPath docPath Nothing
    ["--probe-largest", schemaPath, docPath, refPath] ->
      runLargestDoc schemaPath docPath (Just refPath)
    ["--corpus-denominator", schemaPath, listPath, capRaw] ->
      case parseCap capRaw of
        Just cap -> runCorpusDenominator schemaPath listPath cap
        Nothing -> usage
    _ -> usage
  where
    usage = do
      hPutStrLn stderr ("usage: boot-validation-check [--controls"
        ++ " | --documents SCHEMA MAX_BYTES_16M DOCUMENT..."
        ++ " | --probe-largest SCHEMA DOC [REF]"
        ++ " | --corpus-denominator SCHEMA LIST MAX_BYTES_16M]")
      exitFailure
