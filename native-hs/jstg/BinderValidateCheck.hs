-- SPDX-License-Identifier: Apache-2.0
-- | Usage: BinderValidateCheck ACTUAL_MAIN_JSTG FIXTURES_BINDERS_DIR.
-- The actual document is mandatory. Run via fixtures/binders/check_oracle.py
-- --actual ACTUAL --native BINARY to bind inputs, recheck the protected
-- Python V3 counts, and execute this checker in the maintained native sandbox.
module Main (main) where

import BinderValidate (validateBinders)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Uncovered _) = "uncovered"
verdictClass (Fail message) = "fail-" ++ takeWhile (/= ':') message

check :: String -> String -> JVal -> IO Bool
check name want value = do
  let verdict = validateBinders value
  if verdictClass verdict == want
    then putStrLn ("PASS " ++ name ++ " -> " ++ show verdict) >> pure True
    else hPutStrLn stderr ("MISMATCH " ++ name ++ ": expected " ++ want ++ ", got " ++ show verdict) >> pure False

readDoc :: FilePath -> IO JVal
readDoc path = do
  source <- readFile path
  case parseJson source of
    Right value -> pure value
    Left message -> hPutStrLn stderr ("invalid JSON fixture " ++ path ++ ": " ++ message) >> exitFailure

-- Mutate only binder/entry id slots, leaving variable USE identities alone.
idMutant :: Bool -> JVal -> JVal
idMutant local (JArr values) = JArr (map (idMutant local) values)
idMutant local (JObj fields) = JObj (map change fields)
  where
    change ("id", JObj ident)
      | local && lookup "unit" ident == Nothing && lookup "name" ident == Just (JStr "ww") =
          ("id", JObj [(k, if k == "ord" then JNum "99" else v) | (k, v) <- ident])
      | not local && lookup "unit" ident /= Nothing && lookup "name" ident == Just (JStr "$trModule4") =
          ("id", JObj (("ord", JNum "1") : ident))
    change (k, value) = (k, idMutant local value)
idMutant _ value = value

duplicateTop :: JVal -> JVal
duplicateTop (JObj fields) = JObj (map change fields)
  where
    change ("bindings", JArr values@(first : _)) = ("bindings", JArr (values ++ [reverseKeys first]))
    change pair = pair
duplicateTop value = value

wrongModule :: JVal -> JVal
wrongModule (JObj fields) = JObj (map change fields)
  where
    change ("module", JObj ident) = ("module", JObj [(k, if k == "name" then JStr "Other" else v) | (k, v) <- ident])
    change pair = pair
wrongModule value = value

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
        [ check "actual-unmodified-Main-and-root-main" "pass" actual
        , check "actual-object-key-order" "pass" (reverseKeys actual)
        , check "actual-local-binder-ord" "fail-V3.4" (idMutant True actual)
        , check "actual-internal-top-ord" "fail-V3.3" (idMutant False actual)
        , check "actual-duplicate-top" "fail-V3.2" (duplicateTop actual)
        , check "actual-wrong-module" "fail-V3.2" (wrongModule actual)
        ]
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      results <- mapM (checkRow corpus) rows
      if not (null rows) && and (actualResults ++ results)
        then putStrLn ("PASS V3.2/V3.3/V3.4 only: actual + 5 probes + " ++ show (length rows) ++ " vectors")
        else exitFailure
    _ -> hPutStrLn stderr "usage: BinderValidateCheck ACTUAL_MAIN_JSTG FIXTURES_BINDERS_DIR (actual document required)" >> exitFailure
  where
    checkRow corpus row = case words row of
      [name, want, _v32, _v33, _v34] -> readDoc (corpus ++ "/" ++ name) >>= check name want
      _ -> hPutStrLn stderr ("invalid oracle.tsv row: " ++ row) >> pure False
