-- SPDX-License-Identifier: Apache-2.0
-- | Bound schema, actual producer document and corpus are mandatory arguments.
-- check_oracle.py supplies and binds the additional real producer fixtures.
module Main (main) where

import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (validateSchema)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import Text.Read (readMaybe)
import Validate (Verdict (..))

readDoc :: FilePath -> IO JVal
readDoc path = do
  source <- withFile path ReadMode (\handle -> hSetEncoding handle utf8 >> hGetContents' handle)
  case parseJson source of
    Right value -> pure value
    Left reason -> hPutStrLn stderr (path ++ ": JSON fixture parse failure: " ++ reason) >> exitFailure

classification :: Verdict -> String
classification Pass = "pass"
classification (Fail _) = "fail"
classification (Uncovered _) = "uncovered"

check :: JVal -> String -> String -> JVal -> IO Bool
check schema name want doc = do
  let result = validateSchema schema doc
  if classification result == want
    then putStrLn ("PASS " ++ name ++ " -> " ++ show result) >> pure True
    else hPutStrLn stderr ("MISMATCH " ++ name ++ ": expected " ++ want ++ ", got " ++ show result) >> pure False

project :: JVal -> String -> Maybe JVal
project root "-" = Just root
project root@(JObj fields) pointer = do
  defs <- lookup "$defs" fields
  fragment <- select (split pointer) root
  pure (JObj [("$defs", defs), ("allOf", JArr [fragment])])
  where
    split value = case break (== '/') value of (part, '/' : rest) -> part : split rest; (part, _) -> [part]
    select [] value = Just value
    select (key : rest) (JObj values) = lookup key values >>= select rest
    select (key : rest) (JArr values) = do
      index <- readMaybe key :: Maybe Int
      case drop index values of
        value : _ | index >= 0 -> select rest value
        _ -> Nothing
    select _ _ = Nothing
project _ _ = Nothing

reverseKeys :: JVal -> JVal
reverseKeys (JObj fields) = JObj (reverse [(key, reverseKeys value) | (key, value) <- fields])
reverseKeys (JArr values) = JArr (map reverseKeys values)
reverseKeys value = value

badNamespace :: JVal -> JVal
badNamespace (JObj fields) = JObj [(key, if key == "ns" then JStr "invalid" else badNamespace value) | (key, value) <- fields]
badNamespace (JArr values) = JArr (map badNamespace values)
badNamespace value = value

boundaries :: JVal -> JVal -> IO [Bool]
boundaries schema@(JObj fields) actual = do
  let defs = maybe (JObj []) id (lookup "$defs" fields)
      small extra = JObj (("$defs", defs) : extra)
      unknown = JObj (("futureKeyword", JBool True) : fields)
      cycleSchema = JObj [("$defs", JObj [("cycle", JObj [("$ref", JStr "#/$defs/cycle")])]), ("$ref", JStr "#/$defs/cycle")]
      deep = foldr (\_ value -> JArr [value]) JNull [1 :: Int .. 4097]
  sequence
    [ check schema "actual-reordered-object-keys" "pass" (reverseKeys actual)
    , check schema "actual-nested-identity-mutation" "fail" (badNamespace actual)
    , check unknown "unknown-schema-keyword" "uncovered" actual
    , check (small [("anyOf", JArr [JObj []])]) "unused-keyword-anyOf" "uncovered" actual
    , check (small [("pattern", JStr "unknown")]) "unknown-pattern" "uncovered" (JStr "x")
    , check (small [("$ref", JStr "#/$defs/missing")]) "unresolved-ref" "uncovered" actual
    , check (JObj []) "missing-bound-schema-defs" "uncovered" actual
    , check (small [("oneOf", JArr [JObj [], JObj []])]) "oneOf-two-successes" "fail" JNull
    , check (small [("const", JObj [("a", JNum "1"), ("b", JBool True)])]) "constant-object-order-numeric-equality" "pass" (JObj [("b", JBool True), ("a", JNum "1.0")])
    , check (small [("uniqueItems", JBool True)]) "unique-object-order-numeric-equality" "fail" (JArr [JObj [("a", JNum "1"), ("b", JBool True)], JObj [("b", JBool True), ("a", JNum "1.0")]])
    , check (small [("uniqueItems", JBool True)]) "boolean-is-not-number" "pass" (JArr [JBool True, JNum "1"])
    , check schema "document-depth-bound" "uncovered" deep
    , check schema "document-string-bound" "uncovered" (JStr (replicate 1048577 'a'))
    , check schema "document-number-bound" "uncovered" (JNum "1e4097")
    , check cycleSchema "schema-ref-cycle-bound" "uncovered" JNull
    ]
boundaries _ _ = hPutStrLn stderr "bound schema is not object" >> pure [False]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    [schemaPath, actualPath, c4Path, touchPath, ioPath, corpus, originalRoot] -> do
      schema <- readDoc schemaPath
      actual <- readDoc actualPath
      real <- sequence [readDoc c4Path, readDoc touchPath, readDoc ioPath]
      realResults <- sequence ([check schema "actual-unmodified-Main" "pass" actual] ++
        zipWith (\name value -> check schema name "pass" value) ["real-C4", "real-touch", "real-IO"] real)
      extra <- boundaries schema actual
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      vectors <- mapM (checkRow schema corpus) rows
      originals <- lines <$> readFile (corpus ++ "/existing.tsv")
      originalResults <- mapM (checkOriginal schema originalRoot) originals
      if not (null rows) && not (null originals) && and (realResults ++ extra ++ vectors ++ originalResults)
        then putStrLn ("PASS closed schema only: 4 real documents + " ++ show (length extra) ++ " boundaries + " ++ show (length rows) ++ " projected vectors + " ++ show (length originals) ++ " existing fixtures")
        else exitFailure
    _ -> hPutStrLn stderr "usage: SchemaValidateCheck SCHEMA ACTUAL C4 TOUCH IO CORPUS REPO_ROOT" >> exitFailure
  where
    checkRow schema corpus row = case words row of
      [name, pointer, want, _count] -> case project schema pointer of
        Just fragment -> readDoc (corpus ++ "/" ++ name) >>= check fragment name want
        Nothing -> hPutStrLn stderr ("invalid projection " ++ pointer) >> pure False
      _ -> hPutStrLn stderr ("invalid oracle.tsv row: " ++ row) >> pure False
    checkOriginal schema root row = case words row of
      [name, want, _count, _hash] -> readDoc (root ++ "/" ++ name) >>= check schema name want
      _ -> hPutStrLn stderr ("invalid existing.tsv row: " ++ row) >> pure False
