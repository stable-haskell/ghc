-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused boot-document validation controls. Synthetic models are NOT
-- captured frontend output or native/JVM oracles. Original full-document
-- validation, hashes and actual target binding remain caller prerequisites.
-- Fresh fixture shape/native/JAR execution is UNRUN.
--
-- The schema below is a refusal-model placeholder, never producer evidence:
-- every synthetic refusal here is decided before or at the schema stage, so
-- no case depends on which verdict the placeholder schema would give a real
-- document. A genuine all-documents-Pass traversal is exercised only at Root
-- qualification with retained schema and index documents, exactly like
-- CanonicalDepthCheck's SCHEMA/DOCUMENT argv mode; this Check pins the
-- refusal, determinism and first-failure-order contract instead.
--
-- Strict pinned GHC -Wall -Werror, base, bytestring, directory and filepath,
-- with -i boot-validation, jstg-input, jstg-validate, jstg-reader.
-- Use the existing bounded resource/sandbox runner.
module Main (main) where

import BootValidation (BootFailure (..), validateBootDocuments, validateBootTexts)
import Control.Exception (IOException, catch)
import qualified Data.ByteString as BS
import Jstg.Json (JVal (..))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Refusal-model schema placeholder (see header): refusals below never
-- depend on its verdict for a real document.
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

ignoreMissing :: IOException -> IO ()
ignoreMissing _ = return ()

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let scratch = tmp </> "boot-validation-check"
  removeDirectoryRecursive scratch `catch` ignoreMissing
  createDirectoryIfMissing True scratch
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
    ]
  removeDirectoryRecursive scratch `catch` ignoreMissing
  if and results
    then hPutStrLn stderr ("BootValidationCheck: " ++ show (length results) ++ " checks passed")
    else exitFailure
