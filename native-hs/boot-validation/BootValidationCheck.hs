-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused boot-document validation controls and an explicit real-document
-- traversal mode. The no-argument refusal controls use a synthetic schema and
-- are NOT producer evidence. They preserve input, stage, ordering and
-- determinism checks only.
--
-- Usage: boot-validation-check [--controls | --documents SCHEMA MAX_BYTES DOCUMENT...]
-- The documents mode requires the caller-bound exact JSTG schema and at least
-- one document in validated index order. It admits only if every bounded read
-- and all ten FullValidation stages pass. MAX_BYTES is an explicit integer in
-- 1..1048576; larger files refuse rather than widening the canonical 1 MiB
-- preflight. The caller binds schema/document identities and order. The
-- 207-document boot corpus is NOT claimed to pass: 19 documents exceed this
-- envelope. Actual schema/document execution remains UNRUN until the bounded
-- pinned-GHC qualification window.
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory and filepath,
-- with -i boot-validation, jstg-input, jstg-validate, jstg-reader.
module Main (main) where

import BootValidation (BootFailure (..), validateBootDocuments, validateBootTexts)
import BoundedInput (BoundedInput (..), InputFailure, readBoundedInput)
import Control.Exception (bracket, onException)
import qualified Data.ByteString as BS
import Jstg.Json (JVal (..), parseJson)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive,
                         removeFile)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, openTempFile, stderr)
import System.Environment (getArgs)

-- | Refusal-model schema placeholder: synthetic refusals below never depend
-- on the verdict it would give a real JSTG document.
schema :: JVal
schema = JObj [("const", JNull)]

isSemantic :: Either BootFailure () -> Bool
isSemantic (Left (BootSemantic _ _ _)) = True
isSemantic _ = False

isInput :: Either BootFailure () -> Bool
isInput (Left (BootInput _)) = True
isInput _ = False

semanticStage :: Either BootFailure () -> String
semanticStage (Left (BootSemantic _ stage _)) = stage
semanticStage _ = "no-semantic-failure"

failurePath :: Either BootFailure () -> FilePath
failurePath (Left (BootSemantic path _ _)) = path
failurePath _ = "no-semantic-failure"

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
  writeFile big "null"
  BS.writeFile raw (BS.pack [0xFF, 0xFE, 0x00])
  writeFile (scratch </> "malformed.json") "nul"
  writeFile (scratch </> "noncanonical.json") "{\"b\":1,\"a\":0}"
  writeFile (scratch </> "semantic.json") "null"
  missingCase <- validateBootDocuments schema 1048576 [missing]
  bigCase <- validateBootDocuments schema 3 [big]
  rawCase <- validateBootDocuments schema 1048576 [raw]
  semanticCase <- validateBootDocuments schema 1048576 [scratch </> "semantic.json"]
  missingSchema <- loadSchema 1048576 missing
  oversizeSchema <- loadSchema 3 big
  malformedSchema <- loadSchema 1048576 (scratch </> "malformed.json")
  results <- sequence
    [ check "empty index succeeds" (validateBootTexts schema [] == Right ())
    , check "missing document is an input refusal" (isInput missingCase)
    , check "oversize document is an input refusal" (isInput bigCase)
    , check "non-UTF8 document is an input refusal" (isInput rawCase)
    , check "malformed document fails at parse"
        (semanticStage (validateBootTexts schema [("m", "nul")]) == "parse")
    , check "noncanonical document fails at canonical"
        (semanticStage (validateBootTexts schema [("n", "{\"b\":1,\"a\":0}")]) == "canonical")
    , check "parsed-but-rejected document is semantic" (isSemantic semanticCase)
    , check "first failure wins in order"
        (failurePath (validateBootTexts schema [("a", "nul"), ("b", "null")]) == "a"
          && failurePath (validateBootTexts schema [("b", "null"), ("a", "nul")]) == "b")
    , check "same input gives the same failure"
        (validateBootTexts schema [("a", "nul"), ("b", "null")]
          == validateBootTexts schema [("a", "nul"), ("b", "null")])
    , check "missing schema is a bounded-input refusal" (isSchemaInputFailure missingSchema)
    , check "oversize schema is a bounded-input refusal" (isSchemaInputFailure oversizeSchema)
    , check "malformed schema fails at parse" (isSchemaParseFailure malformedSchema)
    ]
  if and results
    then hPutStrLn stderr ("BootValidationCheck: " ++ show (length results) ++ " checks passed")
    else exitFailure

parseCap :: String -> Maybe Integer
parseCap raw = case reads raw of
  [(cap, "")] | cap >= 1 && cap <= 1048576 -> Just cap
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
  where
    refuse message = hPutStrLn stderr ("BootValidationCheck: " ++ message) >> exitFailure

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
    _ -> usage
  where
    usage = do
      hPutStrLn stderr "usage: boot-validation-check [--controls | --documents SCHEMA MAX_BYTES DOCUMENT...]"
      exitFailure
