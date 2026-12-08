-- SPDX-License-Identifier: Apache-2.0
-- | Mandatory actual-document check plus protected-oracle fixture counts.
--
-- Usage: ScopeValidateCheck ACTUAL_MAIN_JSTG FIXTURES_SCOPE_DIR
-- First run fixtures/scope/check_oracle.py --actual ACTUAL --native BINARY:
-- it checks the captured document SHA-256, protected Python validator
-- SHA-256, full baseline admission and independent V4.1 mutant/vector counts.
-- This executable must consume that actual document, not only model vectors.
-- No-argument invocation fails rather than claiming a fixture-only pass.
module Main (main) where

import Data.List (isInfixOf)
import Jstg.Json (JVal (..), parseJson)
import ScopeValidate (validateScope)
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
  let verdict = validateScope value
      correct = verdictClass verdict == want && case verdict of
        Fail message -> "V4.1:" `isInfixOf` message
        _ -> True
  if correct
    then putStrLn ("PASS " ++ name ++ " -> " ++ show verdict) >> pure True
    else hPutStrLn stderr ("MISMATCH " ++ name ++ ": expected " ++ want ++ ", got " ++ show verdict) >> pure False

readDoc :: FilePath -> IO JVal
readDoc path = do
  source <- readFile path
  case parseJson source of
    Right value -> pure value
    Left message -> hPutStrLn stderr ("invalid JSON fixture " ++ path ++ ": " ++ message) >> exitFailure

-- Mirror the documented mutations of the ACTUAL document in the independent
-- oracle probe; never mutate binder ids while changing variable references.
localOrdMutant :: JVal -> JVal
localOrdMutant (JArr values) = JArr (map localOrdMutant values)
localOrdMutant (JObj fields) = JObj (map change fields)
  where
    change ("var", JObj ident)
      | lookup "name" ident == Just (JStr "ww") && lookup "unit" ident == Nothing =
          ("var", JObj [(k, if k == "ord" then JNum "99" else v) | (k, v) <- ident])
    change (k, value) = (k, localOrdMutant value)
localOrdMutant value = value

missingExternal :: JVal -> JVal
missingExternal (JObj fields) = JObj (map change fields)
  where
    change ("externals", JArr (_ : rest)) = ("externals", JArr rest)
    change pair = pair
missingExternal value = value

reverseKeys :: JVal -> JVal
reverseKeys (JObj fields) = JObj (reverse [(k, reverseKeys v) | (k, v) <- fields])
reverseKeys (JArr values) = JArr (map reverseKeys values)
reverseKeys value = value

main :: IO ()
main = do
  args <- getArgs
  case args of
    [actualPath, corpus] -> do
      actual <- readDoc actualPath
      actualResults <- sequence
        [ check "actual-unmodified-Main" "pass" actual
        , check "actual-object-key-order" "pass" (reverseKeys actual)
        , check "actual-local-ord" "fail" (localOrdMutant actual)
        , check "actual-missing-external" "fail" (missingExternal actual)
        ]
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      vectorResults <- mapM (checkRow corpus) rows
      if not (null rows) && and (actualResults ++ vectorResults)
        then putStrLn ("PASS V4.1 only: actual + 3 probes + " ++ show (length rows) ++ " vectors")
        else exitFailure
    _ -> hPutStrLn stderr "usage: ScopeValidateCheck ACTUAL_MAIN_JSTG FIXTURES_SCOPE_DIR (actual document required)" >> exitFailure
  where
    checkRow corpus row = case words row of
      [name, want, _oracleCount] -> readDoc (corpus ++ "/" ++ name) >>= check name want
      _ -> hPutStrLn stderr ("invalid oracle.tsv row: " ++ row) >> pure False
