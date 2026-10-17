-- SPDX-License-Identifier: Apache-2.0
-- | V2.5-only second-checker corpus driver; never the independent oracle.
--
-- ghc --make -Wall -Werror -inative-hs/jstg-reader
--   -inative-hs/jstg-validate native-hs/jstg-validate/FeatureValidateCheck.hs
--   -outputdir OWNED -o OWNED/feature-check
-- feature-check ACTUAL_AE554.json native-hs/jstg-validate/fixtures/features
--
-- The companion check_oracle.py binds ACTUAL bytes and protected reference
-- hashes, checks schema/header prerequisites, and verifies the independent
-- V2.5 counts in oracle.tsv. This executable checks those same immutable
-- vectors and dynamically removes/adds known feature declarations in the
-- actual producer document. No frontend/producer/full-validator claim.
module Main where

import Control.Monad (forM, unless)
import Data.List (sort)
import FeatureValidate (validateFeatures)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

check :: String -> String -> JVal -> IO Bool
check name want value = do
  let got = validateFeatures value
      ok = verdictClass got == want
  if ok then putStrLn ("PASS " ++ name ++ " -> " ++ verdictClass got)
        else hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ ", got " ++ show got)
  pure ok

readDoc :: FilePath -> IO JVal
readDoc path = do
  raw <- readFile path
  case parseJson raw of
    Left err -> ioError (userError (path ++ ": " ++ err))
    Right doc -> pure doc

allFeatures :: [String]
allFeatures = ["bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec"]

actualChecks :: FilePath -> IO [Bool]
actualChecks path = do
  doc <- readDoc path
  baseline <- check "actual-ae554" "pass" doc
  case doc of
    JObj obj -> case lookup "requires" obj of
      Just (JArr declared) -> do
        let names = [s | JStr s <- declared]
            change ns = JObj [(k, if k == "requires" then JArr (map JStr ns) else v) | (k, v) <- obj]
        missing <- forM names $ \name -> check ("actual-remove-" ++ name) "fail" (change (filter (/= name) names))
        extra <- forM (filter (`notElem` names) allFeatures) $ \name ->
          check ("actual-extra-" ++ name) "fail" (change (sort (name : names)))
        pure (baseline : missing ++ extra)
      _ -> ioError (userError "actual document lacks requires array")
    _ -> ioError (userError "actual document is not object")

corpusChecks :: FilePath -> IO [Bool]
corpusChecks dir = do
  rows <- lines <$> readFile (dir ++ "/oracle.tsv")
  forM rows $ \row -> case words row of
    [name, want, _count] | want `elem` ["pass", "fail", "uncovered"] ->
      readDoc (dir ++ "/" ++ name) >>= check name want
    _ -> ioError (userError ("invalid oracle.tsv row: " ++ row))

main :: IO ()
main = do
  args <- getArgs
  case args of
    [actual, corpus] -> do
      a <- actualChecks actual
      c <- corpusChecks corpus
      unless (and (a ++ c)) exitFailure
      putStrLn ("ALL " ++ show (length a + length c) ++ " feature checks passed")
    _ -> do
      hPutStrLn stderr "usage: feature-check ACTUAL_AE554.json fixtures/features"
      exitFailure
