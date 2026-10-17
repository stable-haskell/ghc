-- SPDX-License-Identifier: Apache-2.0
-- | Protected-header-function second checker; not full-schema admission.
--
-- Pinned GHC 9.14, base only:
-- ghc --make -Wall -Werror -hide-all-packages -package base
--   -inative-hs/jstg-reader -inative-hs/jstg-validate
--   native-hs/jstg-validate/HeaderValidateCheck.hs -outputdir OWNED -o OWNED/check
-- check ACTUAL_AE554.json native-hs/jstg-validate/fixtures/header-native
-- Compare verdict classes AND owned-rule finding counts with the independent
-- protected header.py oracle. Canonical bytes/full schema/program semantics
-- are separate prerequisites, deliberately not claimed by these checks.
module Main where

import Control.Monad (forM, unless)
import Data.List (group, intercalate, sort)
import HeaderValidate (validateHeader)
import Jstg.Json (JVal, parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, utf8, withFile)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

-- Corpus keys do not contain rule tokens; every owned error starts with its
-- rule id in HeaderValidate. Counts discriminate short-circuit/phase mistakes
-- without treating its human-readable wording as an oracle.
ruleCounts :: Verdict -> String
ruleCounts (Fail message) =
  let ids = ["V1.2", "V2.1", "V2.2", "V2.3", "V2.4", "V2.6", "V2.7"]
      grouped = group (sort (filter (`elem` ids) (words message)))
  in intercalate "," [name ++ "=" ++ show (length names) | names@(name : _) <- grouped]
ruleCounts _ = "-"

readDoc :: FilePath -> IO JVal
readDoc path = withFile path ReadMode $ \handle -> do
  hSetEncoding handle utf8
  raw <- hGetContents' handle
  case parseJson raw of
    Left err -> ioError (userError (path ++ ": " ++ err))
    Right doc -> pure doc

check :: String -> String -> String -> JVal -> IO Bool
check name want counts doc = do
  let verdict = validateHeader doc
      ok = verdictClass verdict == want && ruleCounts verdict == counts
  if ok then putStrLn ("PASS " ++ name ++ " -> " ++ want ++ " " ++ counts)
        else hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " " ++ counts ++ ", got " ++ show verdict ++ " " ++ ruleCounts verdict)
  pure ok

main :: IO ()
main = do
  args <- getArgs
  case args of
    [actual, corpus] -> do
      baseline <- readDoc actual >>= check "actual-ae554" "pass" "-"
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      results <- forM rows $ \row -> case words row of
        [name, want, counts] | want `elem` ["pass", "fail", "uncovered"] ->
          readDoc (corpus ++ "/" ++ name) >>= check name want counts
        _ -> ioError (userError ("invalid oracle.tsv row: " ++ row))
      unless (baseline && and results) exitFailure
      putStrLn ("ALL " ++ show (length results + 1) ++ " header checks passed")
    _ -> do
      hPutStrLn stderr "usage: header-check ACTUAL_AE554.json fixtures/header-native"
      exitFailure
