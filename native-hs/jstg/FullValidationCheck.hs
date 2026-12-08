-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'FullValidation' pipeline (base
-- only). UNRUN source: execution belongs to a later strict window.
--
-- Usage: @FullValidationCheck SCHEMA DOC...@ parses the bound
-- pinned schema once, then prints one verdict class per document
-- (@pass@, @fail@, @uncovered@) plus the refusing stage, exiting
-- non-zero unless every document passes. Unlike 'ComposerCheck'
-- FILE mode, 'Uncovered' IS an error here: the pipeline is an
-- admission gate, and anything but 'Pass' refuses. Real-document
-- legs use one integrated actual doc plus per-stage bad cases (no
-- repeated port suites): e.g. the retained @ae554@ MVP doc must
-- pass all ten stages; each stage mutant must refuse at exactly
-- its stage with later stages barred. The protected Python oracle
-- and schema stay read-only references.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror@, base only.
module Main (main) where

import FullValidation (validatePipeline, validatePipelineStages)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

-- | Admission verdict: only 'Pass' admits; 'Fail' and 'Uncovered'
-- both refuse (the latter explicitly, never silently).
isAdmitted :: Verdict -> Bool
isAdmitted Pass = True
isAdmitted _ = False

checkFile :: JVal -> FilePath -> IO Bool
checkFile schema path = do
  content <- readFile path
  let verdict = validatePipeline schema content
      stages = validatePipelineStages schema content
      refusedAt = case filter (not . isAdmitted . snd) stages of
        (name, _) : _ -> name
        [] -> "-"
  putStrLn (verdictClass verdict ++ " @" ++ refusedAt ++ ": " ++ path)
  return (isAdmitted verdict)

main :: IO ()
main = do
  args <- getArgs
  case args of
    (schemaPath : docs) | not (null docs) -> do
      schemaRaw <- readFile schemaPath
      case parseJson schemaRaw of
        Left err -> do
          hPutStrLn stderr ("BAD SCHEMA " ++ schemaPath ++ ": " ++ err)
          exitFailure
        Right schema -> do
          results <- mapM (checkFile schema) docs
          if and results then return () else exitFailure
    _ -> do
      hPutStrLn stderr "usage: FullValidationCheck SCHEMA DOC..."
      exitFailure
