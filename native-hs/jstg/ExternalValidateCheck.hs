-- SPDX-License-Identifier: Apache-2.0
-- | Usage: ExternalValidateCheck ACTUAL_MAIN_JSTG REAL_TOUCH_JSTG CORPUS.
-- The original actual document and pinned real fixture are mandatory.
-- fixtures/externals/check_oracle.py binds their bytes and the protected
-- Python oracle, then runs this executable in the maintained native sandbox.
module Main (main) where

import Data.List (isPrefixOf)
import ExternalValidate (validateExternals)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import Validate (Verdict (..))

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

check :: String -> String -> JVal -> IO Bool
check name want value = do
  let verdict = validateExternals value
      correct = verdictClass verdict == want && case verdict of
        Fail message -> "V4.3:" `isPrefixOf` message
        _ -> True
  if correct
    then putStrLn ("PASS " ++ name ++ " -> " ++ show verdict) >> pure True
    else hPutStrLn stderr ("MISMATCH " ++ name ++ ": expected " ++ want ++ ", got " ++ show verdict) >> pure False

readDoc :: FilePath -> IO JVal
readDoc path = do
  source <- withFile path ReadMode (\handle -> hSetEncoding handle utf8 >> hGetContents' handle)
  case parseJson source of
    Right value -> pure value
    Left message -> hPutStrLn stderr ("invalid JSON fixture " ++ path ++ ": " ++ message) >> exitFailure

externalList :: ([JVal] -> [JVal]) -> JVal -> JVal
externalList change (JObj fields) = JObj
  [(k, case (k, value) of ("externals", JArr values) -> JArr (change values); _ -> value)
   | (k, value) <- fields]
externalList _ value = value

duplicate :: [JVal] -> [JVal]
duplicate (first : rest) = first : reverseKeys first : rest
duplicate [] = []

dropFirst :: [JVal] -> [JVal]
dropFirst (_ : rest) = rest
dropFirst [] = []

extra :: String -> String -> JVal
extra unit modul = JObj
  [("id", JObj [("entity", JStr "binding"), ("unit", JStr unit), ("module", JStr modul),
                ("name", JStr "externalProofUnused"), ("ns", JStr "v")]),
   ("arity", JNum "0"), ("details", JStr "other"), ("lf", JStr "unknown")]

homeExternal :: JVal -> JVal
homeExternal value@(JObj fields) = case lookup "module" fields of
  Just (JObj home) -> case (lookup "unit" home, lookup "name" home) of
    (Just (JStr unit), Just (JStr modul)) -> externalList (++ [extra unit modul]) value
    _ -> value
  _ -> value
homeExternal value = value

clearBindings :: JVal -> JVal
clearBindings (JObj fields) = JObj [(k, if k == "bindings" then JArr [] else v) | (k, v) <- fields]
clearBindings value = value

reverseKeys :: JVal -> JVal
reverseKeys (JObj fields) = JObj (reverse [(k, reverseKeys v) | (k, v) <- fields])
reverseKeys (JArr values) = JArr (map reverseKeys values)
reverseKeys value = value

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    [actualPath, realPath, corpus] -> do
      actual <- readDoc actualPath
      real <- readDoc realPath
      actualResults <- sequence
        [ check "actual-unmodified-Main" "pass" actual
        , check "actual-object-key-order" "pass" (reverseKeys actual)
        , check "actual-duplicate-external" "fail" (externalList duplicate actual)
        , check "actual-reversed-external-order" "fail" (externalList reverse actual)
        , check "actual-unused-external" "fail" (externalList (++ [extra "external-proof" "ZZZ"]) actual)
        , check "actual-home-external" "fail" (homeExternal actual)
        , check "actual-missing-external-is-V4.1-owned" "pass" (externalList dropFirst actual)
        , check "real-pinned-touch" "pass" real
        , check "real-pinned-touch-unused-table" "fail" (clearBindings real)
        ]
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      results <- mapM (checkRow corpus) rows
      if not (null rows) && and (actualResults ++ results)
        then putStrLn ("PASS V4.3 only: 2 real documents + 7 probes + " ++ show (length rows) ++ " vectors")
        else exitFailure
    _ -> hPutStrLn stderr "usage: ExternalValidateCheck ACTUAL_MAIN_JSTG REAL_TOUCH_JSTG CORPUS (both real documents required)" >> exitFailure
  where
    checkRow corpus row = case words row of
      [name, want, _oracleCount] -> readDoc (corpus ++ "/" ++ name) >>= check name want
      _ -> hPutStrLn stderr ("invalid oracle.tsv row: " ++ row) >> pure False
