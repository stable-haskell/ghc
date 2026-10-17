-- SPDX-License-Identifier: Apache-2.0
-- | V9.1/V9.2/V9.3 only; schema/header caller prerequisite.
-- ghc --make -Wall -Werror -hide-all-packages -package base
-- -inative-hs/jstg-reader -inative-hs/jstg-validate
-- native-hs/jstg-validate/TableValidateCheck.hs -outputdir OWNED -o OWNED/check
-- Run: check FIXTURE_DIR [REAL_DOCUMENT ...]
module Main (main) where

import Control.Monad (forM_, unless)
import Control.Exception (evaluate)
import Data.List (isPrefixOf)
import TableValidate (validateTables)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)
import Validate (Verdict (..))

cases :: [(FilePath, String)]
cases =
  [ ("neg-V9.1.neg.constructor-twice.json", "Fail"),
    ("neg-V9.1.neg.constructors-unsorted.json", "Fail"),
    ("unc-V9.1.neg.field-reps-and-unboxed.json", "Uncovered"),
    ("neg-V9.1.neg.result-tycon-constructor-missing.json", "Fail"),
    ("unc-V9.1.neg.tag-zero.json", "Uncovered"),
    ("unc-V9.1.neg.tycon-listing-binding-identity.json", "Uncovered"),
    ("neg-V9.1.neg.used-constructor-missing.json", "Fail"),
    ("neg-V9.1.neg.used-local-con-constructor-missing.json", "Fail"),
    ("unc-V9.2.neg.listing-tag-zero.json", "Uncovered"),
    ("neg-V9.2.neg.result-tycon-unknown-tycon.json", "Fail"),
    ("neg-V9.2.neg.tags-not-one-to-n.json", "Fail"),
    ("neg-V9.2.neg.tycon-of-alternative-missing.json", "Fail"),
    ("neg-V9.2.neg.tycon-of-constructor-entry-missing.json", "Fail"),
    ("neg-V9.2.neg.tycon-twice.json", "Fail"),
    ("neg-V9.2.neg.tycons-unsorted.json", "Fail"),
    ("neg-V9.3.neg.tag-disagrees.json", "Fail"),
    ("neg-V9.3.neg.tycon-does-not-list-constructor.json", "Fail"),
    ("pos-real-pos.C4Rec-O0.json", "Pass"),
    ("pos-real-pos.C5Unar-O1.json", "Pass"),
    ("pos-real-pos.C6Xmod-O0.json", "Pass"),
    ("pos-real-V6.6.pos.synthetic-tagtoenum-bool.json", "Pass"),
    ("pos-real-V6.6.pos.synthetic-tagtoenum-unit.json", "Pass"),
    ("pos-empty-tables.json", "Pass"),
    ("pos-unused-tycon-list-exempt.json", "Pass"),
    ("pos-unused-complete-constructor-entry.json", "Pass"),
    ("pos-empty-unused-tycon.json", "Pass"),
    ("pos-listing-duplicate-id-with-matching-tag.json", "Pass"),
    ("pos-field-reps-not-arity-count.json", "Pass"),
    ("pos-unboxed-tuple.json", "Pass"),
    ("pos-unboxed-sum.json", "Pass"),
    ("pos-canonical-constructor-json-order.json", "Pass"),
    ("neg-raw-name-order-is-not-canonical.json", "Fail"),
    ("pos-canonical-tycon-json-order.json", "Pass"),
    ("neg-raw-tycon-name-order-is-not-canonical.json", "Fail"),
    ("pos-collect-con-expression.json", "Pass"),
    ("neg-missing-used-con-expression.json", "Fail"),
    ("pos-collect-top-con-rhs.json", "Pass"),
    ("neg-missing-used-top-con-rhs.json", "Fail"),
    ("pos-collect-local-con-rhs.json", "Pass"),
    ("neg-missing-used-local-con-rhs.json", "Fail"),
    ("pos-collect-noescape-local-con-rhs.json", "Pass"),
    ("neg-missing-used-noescape-local-con-rhs.json", "Fail"),
    ("pos-collect-data-alternative.json", "Pass"),
    ("neg-missing-used-data-alternative.json", "Fail"),
    ("neg-constructor-unit-is-part-of-id.json", "Fail"),
    ("neg-crosslisting-full-identity.json", "Fail"),
    ("neg-result-tycon-list-not-exempt.json", "Fail"),
    ("pos-result-tycon-complete.json", "Pass"),
    ("neg-result-tycon-unknown-type.json", "Fail"),
    ("pos-wrong-op-present-v66-only.json", "Pass"),
    ("neg-wrong-op-still-v9-obligation.json", "Fail"),
    ("pos-missing-result-field-v66-only.json", "Pass"),
    ("pos-empty-enum-v66-only.json", "Pass"),
    ("neg-alg-case-needs-tycon.json", "Fail"),
    ("pos-alg-case-unused-con-list-exempt.json", "Pass"),
    ("unc-constructors-not-array.json", "Uncovered"),
    ("unc-constructor-extra-id-field.json", "Uncovered"),
    ("unc-unknown-expression.json", "Uncovered"),
    ("unc-tag-overflow.json", "Uncovered")
  ]

classification :: Verdict -> String
classification Pass = "Pass"
classification (Fail _) = "Fail"
classification (Uncovered _) = "Uncovered"

-- Object ordering is not part of identity equality. This in-memory probe
-- preserves every field and value; canonical-byte admission belongs upstream.
reorder :: JVal -> JVal
reorder (JObj fields) = JObj (reverse [(k, reorder v) | (k,v) <- fields])
reorder (JArr values) = JArr (map reorder values)
reorder value = value

checkFile :: String -> FilePath -> IO ()
checkFile expected path = do
  raw <- withFile path ReadMode $ \handle -> do
    hSetEncoding handle utf8
    content <- hGetContents handle
    _ <- evaluate (length content)
    pure content
  value <- case parseJson raw of
    Left err -> putStrLn ("FAIL parse " ++ path ++ ": " ++ err) >> exitFailure
    Right parsed -> pure parsed
  let verdict = validateTables value
      sameClass = classification verdict == expected
      ruleNamed = case verdict of
        Fail detail -> "V9." `isPrefixOf` detail
        _ -> True
  unless (sameClass && ruleNamed && validateTables (reorder value) == verdict) $ do
    putStrLn ("FAIL " ++ path ++ ": expected " ++ expected ++ ", got " ++ show verdict)
    exitFailure
  putStrLn ("PASS " ++ expected ++ " " ++ path)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> putStrLn "usage: check FIXTURE_DIR [REAL_DOCUMENT ...]" >> exitFailure
    dir : actual -> do
      forM_ cases $ \(name, expected) -> checkFile expected (dir ++ "/" ++ name)
      forM_ actual (checkFile "Pass")
      putStrLn ("PASS V9 tables: " ++ show (length cases) ++ " fixtures, "
        ++ show (length actual) ++ " real documents; full schema/header prerequisite remains")
