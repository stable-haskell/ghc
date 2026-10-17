-- SPDX-License-Identifier: Apache-2.0
-- | ONLY V6.4 dead_end declarations and V6.6; full schema/header prerequisite.
-- ghc --make -Wall -Werror -hide-all-packages -package base
-- -inative-hs/jstg-reader -inative-hs/jstg-validate
-- native-hs/jstg-validate/MetadataValidateCheck.hs -outputdir OWNED -o OWNED/check
-- Run: check FIXTURE_DIR [BOUND_DOCUMENT ...]
module Main (main) where

import Control.Monad (forM_, unless)
import Control.Exception (evaluate)
import Data.List (isPrefixOf)
import MetadataValidate (validateMetadata)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)
import Validate (Verdict (..))

cases :: [(FilePath, String)]
cases =
  [ ("neg-V6.6.neg.field-on-foreign-op.json", "Fail"),
    ("neg-V6.6.neg.field-on-non-enum-primop.json", "Fail"),
    ("neg-V6.6.neg.field-on-primcall-op.json", "Fail"),
    ("neg-V6.6.neg.non-enumeration-tycon.json", "Fail"),
    ("neg-V6.6.neg.raise-at-bool-field-present.json", "Fail"),
    ("neg-V6.6.neg.result-tycon-empty.json", "Fail"),
    ("neg-V6.6.neg.tagtoenum-missing-field.json", "Fail"),
    ("neg-V6.6.neg.tagtoenum-result-reps-int.json", "Fail"),
    ("neg-V6.6.neg.tagtoenum-two-args.json", "Fail"),
    ("pos-V6.6.pos.synthetic-tagtoenum-bool.json", "Pass"),
    ("pos-V6.6.pos.synthetic-tagtoenum-tag-0.json", "Pass"),
    ("pos-V6.6.pos.synthetic-tagtoenum-tag-1.json", "Pass"),
    ("pos-V6.6.pos.synthetic-tagtoenum-tag-2.json", "Pass"),
    ("pos-V6.6.pos.synthetic-tagtoenum-tag-neg1.json", "Pass"),
    ("pos-V6.6.pos.synthetic-tagtoenum-unit.json", "Pass"),
    ("neg-declaration-empty-alts-dead-end-on-thunk.json", "Fail"),
    ("neg-declaration-empty-alts-dead-end-on-let-closure.json", "Fail"),
    ("neg-declaration-empty-alts-dead-end-on-absent-external.json", "Fail"),
    ("neg-declaration-dead-end-on-2-1.json", "Fail"),
    ("pos-case-check-owned-elsewhere-empty-alts-missing-fact.json", "Pass"),
    ("pos-case-check-owned-elsewhere-empty-alts-missing-external-fact.json", "Pass"),
    ("pos-case-check-owned-elsewhere-empty-alts-multi-arity.json", "Pass"),
    ("pos-captured-pos.C3Clos-O1.json", "Pass"),
    ("pos-captured-V6.4.pos.synthetic-empty-alts-prim.json", "Pass"),
    ("pos-ordinary-unmarked-2.0-draft.json", "Pass"),
    ("neg-dead-end-version-2.0-draft.json", "Fail"),
    ("pos-tagtoenum-supported-2.0-draft.json", "Pass"),
    ("pos-ordinary-unmarked-2.1-draft.json", "Pass"),
    ("neg-dead-end-version-2.1-draft.json", "Fail"),
    ("pos-tagtoenum-supported-2.1-draft.json", "Pass"),
    ("pos-ordinary-unmarked-2.2-draft.json", "Pass"),
    ("pos-dead-end-version-2.2-draft.json", "Pass"),
    ("pos-tagtoenum-supported-2.2-draft.json", "Pass"),
    ("pos-dead-end-void-formal-still-nonempty.json", "Pass"),
    ("neg-dead-end-zero-formals.json", "Fail"),
    ("neg-dead-end-update-updatable.json", "Fail"),
    ("neg-dead-end-update-single-entry.json", "Fail"),
    ("neg-dead-end-update-jumped-to.json", "Fail"),
    ("neg-let-declaration-is-not-top.json", "Fail"),
    ("neg-noescape-declaration-is-not-top.json", "Fail"),
    ("pos-external-lf-function.json", "Pass"),
    ("neg-external-lf-thunk.json", "Fail"),
    ("neg-external-lf-constructor.json", "Fail"),
    ("neg-external-lf-unknown.json", "Fail"),
    ("neg-external-lf-unlifted.json", "Fail"),
    ("neg-external-lf-let-no-escape.json", "Fail"),
    ("neg-external-lf-absent.json", "Fail"),
    ("neg-external-pre22-2.0-draft.json", "Fail"),
    ("neg-external-pre22-2.1-draft.json", "Fail"),
    ("neg-tagtoenum-arity-0.json", "Fail"),
    ("neg-tagtoenum-arity-2.json", "Fail"),
    ("neg-tagtoenum-result-reps-0-other.json", "Fail"),
    ("neg-tagtoenum-result-reps-1-int.json", "Fail"),
    ("neg-tagtoenum-result-reps-2-other.json", "Fail"),
    ("pos-other-primop-no-field-tagToEnumhashextra.json", "Pass"),
    ("neg-other-primop-field-tagToEnumhashextra.json", "Fail"),
    ("pos-other-primop-no-field-TagToEnumhash.json", "Pass"),
    ("neg-other-primop-field-TagToEnumhash.json", "Fail"),
    ("pos-other-primop-no-field-tagToEnum.json", "Pass"),
    ("neg-other-primop-field-tagToEnum.json", "Fail"),
    ("pos-other-primop-no-field-raisehash.json", "Pass"),
    ("neg-other-primop-field-raisehash.json", "Fail"),
    ("pos-other-primop-no-field-plushash.json", "Pass"),
    ("neg-other-primop-field-plushash.json", "Fail"),
    ("pos-primcall-label-is-not-primop.json", "Pass"),
    ("neg-primcall-label-with-field.json", "Fail"),
    ("pos-foreign-label-is-not-primop.json", "Pass"),
    ("neg-foreign-label-with-field.json", "Fail"),
    ("neg-rep-arity-must-zero.json", "Fail"),
    ("neg-field-reps-must-empty.json", "Fail"),
    ("neg-unboxed-is-not-explicit-field-reps.json", "Fail"),
    ("neg-empty-enumeration-list.json", "Fail"),
    ("pos-missing-tycon-is-v9-only.json", "Pass"),
    ("pos-missing-constructor-is-v9-only.json", "Pass"),
    ("pos-full-tycon-identity-miss-is-v9-only.json", "Pass"),
    ("pos-full-constructor-identity-miss-is-v9-only.json", "Pass"),
    ("pos-first-constructor-entry-wins.json", "Pass"),
    ("neg-first-constructor-entry-wins.json", "Fail"),
    ("pos-first-tycon-entry-wins.json", "Pass"),
    ("neg-first-tycon-entry-wins.json", "Fail"),
    ("pos-literal-tag--1.json", "Pass"),
    ("pos-literal-tag-1.json", "Pass"),
    ("pos-literal-tag-2.json", "Pass"),
    ("pos-literal-tag-9223372036854775807.json", "Pass"),
    ("neg-nested-op-let.json", "Fail"),
    ("neg-nested-op-tick.json", "Fail"),
    ("neg-nested-op-scrutinee.json", "Fail"),
    ("neg-nested-op-alternative.json", "Fail"),
    ("unc-false-dead-end.json", "Uncovered"),
    ("unc-result-identity-extra-field.json", "Uncovered"),
    ("unc-unknown-expression.json", "Uncovered"),
    ("unc-unknown-op.json", "Uncovered"),
    ("unc-args-not-array.json", "Uncovered")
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
  let verdict = validateMetadata value
      sameClass = classification verdict == expected
      ruleNamed = case verdict of
        Fail detail -> any (\prefix -> prefix `isPrefixOf` detail) ["V6.4:", "V6.6:"]
        _ -> True
  unless (sameClass && ruleNamed && validateMetadata (reorder value) == verdict) $ do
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
      putStrLn ("PASS declaration/op metadata: " ++ show (length cases) ++ " fixtures, "
        ++ show (length actual) ++ " bound documents; full schema/header prerequisite remains")
