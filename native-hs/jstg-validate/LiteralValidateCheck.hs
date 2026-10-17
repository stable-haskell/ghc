-- SPDX-License-Identifier: Apache-2.0
-- | V7.2-only second-checker corpus driver, not a full validator.
--
-- Pinned GHC 9.14, base only:
-- ghc --make -Wall -Werror -hide-all-packages -package base
--   -inative-hs/jstg-reader -inative-hs/jstg-validate
--   native-hs/jstg-validate/LiteralValidateCheck.hs -outputdir OWNED -o OWNED/check
-- check ACTUAL_AE554.json native-hs/jstg-validate/fixtures/literals
-- Companion check_oracle.py binds all protected references and byte-identical
-- real captures; this executable checks their same fixed V7.2 expectations.
module Main where

import Control.Monad (forM, unless)
import Jstg.Json (JVal (..), parseJson)
import LiteralValidate (validateLiterals)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

readDoc :: FilePath -> IO JVal
readDoc path = do
  raw <- readFile path
  case parseJson raw of
    Left err -> ioError (userError (path ++ ": " ++ err))
    Right val -> pure val

check :: String -> String -> JVal -> IO Bool
check name want val = do
  let verdict = validateLiterals val
      ok = verdictClass verdict == want
  if ok then putStrLn ("PASS " ++ name ++ " -> " ++ want)
        else hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ ", got " ++ show verdict)
  pure ok

-- Change the first actual numeric/char literal, preserving every other node.
-- These are test mutants only; the actual immutable document stays untouched.
replaceFirst :: JVal -> JVal -> (Bool, JVal)
replaceFirst replacement (JObj obj)
  | lookup "l" obj `elem` [Just (JStr "number"), Just (JStr "char")] = (True, replacement)
  | otherwise = let (found, fields) = fieldsFirst obj in (found, JObj fields)
  where
    fieldsFirst [] = (False, [])
    fieldsFirst ((key, val) : rest) =
      case replaceFirst replacement val of
        (True, changed) -> (True, (key, changed) : rest)
        (False, _) -> let (found, more) = fieldsFirst rest in (found, (key, val) : more)
replaceFirst replacement (JArr values) =
  let (found, changed) = valuesFirst values in (found, JArr changed)
  where
    valuesFirst [] = (False, [])
    valuesFirst (val : rest) = case replaceFirst replacement val of
      (True, changed) -> (True, changed : rest)
      (False, _) -> let (found, more) = valuesFirst rest in (found, val : more)
replaceFirst _ value = (False, value)

actualChecks :: JVal -> IO [Bool]
actualChecks doc = forM vectors $ \(name, want, replacement) -> do
  let (found, changed) = replaceFirst replacement doc
  unless found (ioError (userError "actual document has no numeric/char literal"))
  check ("actual-" ++ name) want changed
  where
    num ty val = JObj [("l", JStr "number"), ("type", JStr ty), ("value", JStr val)]
    char val = JObj [("l", JStr "char"), ("value", JStr val)]
    vectors = [("int64-min", "pass", num "int64" "-9223372036854775808"),
               ("int64-below", "fail", num "int64" "-9223372036854775809"),
               ("word64-max", "pass", num "word64" "18446744073709551615"),
               ("word64-above", "fail", num "word64" "18446744073709551616"),
               ("char-max", "pass", char "1114111"),
               ("char-above", "fail", char "1114112")]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [actual, corpus] -> do
      doc <- readDoc actual
      a <- check "actual-ae554" "pass" doc
      actualResults <- actualChecks doc
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      results <- forM rows $ \row -> case words row of
        [name, want, _n] | want `elem` ["pass", "fail", "uncovered"] ->
          readDoc (corpus ++ "/" ++ name) >>= check name want
        _ -> ioError (userError ("invalid oracle.tsv row: " ++ row))
      unless (a && and (actualResults ++ results)) exitFailure
      putStrLn ("ALL " ++ show (length results + length actualResults + 1) ++ " literal checks passed")
    _ -> do
      hPutStrLn stderr "usage: literal-check ACTUAL_AE554.json fixtures/literals"
      exitFailure
