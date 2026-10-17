-- SPDX-License-Identifier: Apache-2.0
-- | Maintained V4.2-only checks. Pinned GHC 9.14/base 4.22, no extra deps.
-- Compile: ghc --make -Wall -Werror -hide-all-packages -package base
--   -inative-hs/jstg-reader -inative-hs/jstg-validate
--   native-hs/jstg-validate/FreeValidateCheck.hs -outputdir OWNED -o OWNED/check
-- Run: check FIXTURE_DIR [PRODUCTION_MAIN REAL_CAPTURE_DOCUMENT ...]
-- Fixture expectations are fixed independently from protected Python V4.2.
-- Uncovered means malformed walk prerequisite; it never means acceptance.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (isPrefixOf)
import FreeValidate (validateFree)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Validate (Verdict (..))

cases :: [(FilePath, String)]
cases =
  [ ("neg-alt-binder-in-scrutinee.json", "Fail"),
    ("neg-alt-sibling-leak.json", "Fail"),
    ("neg-case-binder-not-in-scrutinee.json", "Fail"),
    ("neg-duplicate-capture.json", "Fail"),
    ("neg-global-capture.json", "Fail"),
    ("neg-internal-global-capture.json", "Fail"),
    ("neg-name-is-part-of-identity.json", "Fail"),
    ("neg-namespace-is-part-of-identity.json", "Fail"),
    ("neg-noescape-nonrec-self.json", "Fail"),
    ("neg-nonrecursive-self-in-rhs.json", "Fail"),
    ("neg-ordinal-is-part-of-identity.json", "Fail"),
    ("neg-own-argument-not-in-definition-scope.json", "Fail"),
    ("neg-parent-is-part-of-identity.json", "Fail"),
    ("neg-scrutinee-case-binder-leak.json", "Fail"),
    ("neg-sibling-closure-argument-leak.json", "Fail"),
    ("neg-tick-traversal.json", "Fail"),
    ("neg-top-global-capture.json", "Fail"),
    ("neg-top-local-capture.json", "Fail"),
    ("neg-unbound-capture.json", "Fail"),
    ("pos-alt-binder-capture.json", "Pass"),
    ("pos-ancestor-not-listed-by-parent-capture.json", "Pass"),
    ("pos-case-binder-in-alt.json", "Pass"),
    ("pos-closure-outer-scope-survives-same-id.json", "Pass"),
    ("pos-multiple-distinct-captures.json", "Pass"),
    ("pos-noescape-recursive-capture.json", "Pass"),
    ("pos-nonrecursive-binder-in-body.json", "Pass"),
    ("pos-outer-argument.json", "Pass"),
    ("pos-outer-survives-inner-sibling.json", "Pass"),
    ("pos-real-C4Rec-O0.json", "Pass"),
    ("pos-recursive-group-in-rhs.json", "Pass"),
    ("pos-same-name-different-ordinal.json", "Pass"),
    ("pos-same-name-different-parent.json", "Pass"),
    ("pos-tick-traversal.json", "Pass"),
    ("pos-top-empty.json", "Pass"),
    ("pos-unlisted-body-use-not-v42.json", "Pass"),
    ("pos-unused-capture-is-legal.json", "Pass"),
    ("unc-constructor-is-not-binding.json", "Uncovered"),
    ("unc-free-not-array.json", "Uncovered"),
    ("unc-identity-extra-field.json", "Uncovered"),
    ("unc-let-rec-not-bool.json", "Uncovered"),
    ("unc-missing-bindings.json", "Uncovered"),
    ("unc-missing-closure-body.json", "Uncovered"),
    ("unc-unknown-expression.json", "Uncovered")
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
  raw <- readFile path
  value <- case parseJson raw of
    Left err -> putStrLn ("FAIL parse " ++ path ++ ": " ++ err) >> exitFailure
    Right parsed -> pure parsed
  let verdict = validateFree value
      sameClass = classification verdict == expected
      ruleNamed = case verdict of
        Fail detail -> "V4.2:" `isPrefixOf` detail
        _ -> True
  unless (sameClass && ruleNamed && validateFree (reorder value) == verdict) $ do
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
      putStrLn ("PASS V4.2 checks: " ++ show (length cases) ++ " fixtures, "
        ++ show (length actual) ++ " real documents; full schema/header prerequisite remains")
