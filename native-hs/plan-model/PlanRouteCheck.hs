-- SPDX-License-Identifier: Apache-2.0
-- | Focused lane-pairing regression for 'PlanRoute' (base only).
--
-- Run from @native-hs/plan-model@ (fixtures resolve relatively):
--
-- > ghc --make PlanRouteCheck.hs -o /tmp/planroutecheck -i. -i../jstg-reader -i../jstg-lowerer -i../worker-encoder -i../plan-equality
-- > /tmp/planroutecheck
--
-- What this proves, using the committed Eq synthetic fixture plus a
-- single-operator text swap (@==#@ to @<#@; the alt shapes are
-- identical in both projectors):
--
-- * the LT projector refuses the actual @==#@ document (Eq-on-LT
--   refusal: the LT lane can never admit an equality worker);
-- * the Eq projector admits it, and 'routeWorker' lowers it to a plan
--   containing @ifeq@ and no @iflt@;
-- * the Eq projector refuses the swapped @<#@ document (LT-on-Eq
--   refusal);
-- * the LT projector admits the swapped document, and 'routeWorker'
--   lowers it to a plan containing @iflt@ and no @ifeq@ (so a
--   swapped-lane plan is never silently rewritten);
-- * an unknown comparison operator refuses on both lanes (malformed
--   Eq never falls back anywhere).
--
-- The swap legs guard their own single-occurrence assumption: if the
-- fixture ever gains another @==#@, setup fails loudly asking for an
-- update instead of testing a half-swapped document. Exit non-zero on
-- any unexpected verdict.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- compile plus execution are owed to a Root strict window; no
-- GHC\/java\/build launch happened here.
module Main where

import Data.List (isInfixOf, isPrefixOf)
import EqualProject (projectEqualWorker)
import Jstg.Json (JVal, parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel (Op (..), Plan (..), validatePlan)
import PlanRoute (routeWorker)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | The committed Eq synthetic worker identity.
wantEq :: WantedWorker
wantEq = WantedWorker "main" "Main" "$wequalWorker" "v"

-- | Carried method binding (production bank shape; op routing does not
-- depend on it).
methodEq :: MethodSpec
methodEq = MethodSpec "hs/main/Equal" "b0" 0 1

docHashA, docHashB :: String
docHashA = replicate 64 'a'
docHashB = replicate 64 'b'

eqFixture :: FilePath
eqFixture = "../plan-equality/fixtures/eq/synthetic-equal.jstg.json"

-- | First-occurrence substring replacement; Nothing when absent.
-- Mirrors 'PlanModelCheck.replaceOnce'.
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce _ _ [] = Nothing
replaceOnce needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = Just (repl ++ drop (length needle) hay)
  | otherwise = fmap (c :) (replaceOnce needle repl cs)

-- | Branch-op presence probe over a lowered plan.
hasOp :: (Op -> Bool) -> Plan -> Bool
hasOp p plan = any p (pCode plan)

isIfeq, isIflt :: Op -> Bool
isIfeq (OIfeq _) = True
isIfeq _ = False
isIflt (OIflt _) = True
isIflt _ = False

check :: String -> Bool -> IO Int
check name True = putStrLn ("PASS " ++ name) >> return 0
check name False = hPutStrLn stderr ("FAIL " ++ name) >> return 1

-- | A routed plan must additionally validate.
routedPlan :: String -> Either String Plan -> IO (Maybe Plan)
routedPlan name result =
  case result of
    Left why -> do
      hPutStrLn stderr ("FAIL " ++ name ++ " refused: " ++ why)
      return Nothing
    Right plan ->
      case validatePlan plan of
        Left why -> do
          hPutStrLn stderr ("FAIL " ++ name ++ " invalid: " ++ why)
          return Nothing
        Right () -> return (Just plan)

loadDoc :: String -> IO JVal
loadDoc text =
  case parseJson text of
    Left err -> do
      hPutStrLn stderr ("FAIL fixture unparsable: " ++ err)
      exitFailure
    Right val -> return val

-- | The swapped @<#@ document (fatal setup failure, never a leg).
loadSwapped :: String -> IO JVal
loadSwapped eqText =
  case replaceOnce "==#" "<#" eqText of
    Nothing -> do
      hPutStrLn stderr "FAIL swap assumption broken: no ==# in fixture"
      exitFailure
    Just swapped
      | "==#" `isInfixOf` swapped -> do
          hPutStrLn stderr "FAIL swap assumption broken: fixture gained ==# occurrences; leg needs updating"
          exitFailure
      | otherwise -> loadDoc swapped

main :: IO ()
main = do
  eqText <- readFile eqFixture
  docEq <- loadDoc eqText
  docLt <- loadSwapped eqText
  badText <-
    case replaceOnce "==#" "===#" eqText of
      Nothing -> do
        hPutStrLn stderr "FAIL malformed-doc setup broken: no ==# in fixture"
        exitFailure
      Just malformed -> return malformed
  docBad <- loadDoc badText
  eqPlan <- routedPlan "Eq document routes" (routeWorker wantEq methodEq docHashA docHashB docEq)
  ltPlan <- routedPlan "swapped document routes" (routeWorker wantEq methodEq docHashA docHashB docLt)
  fails <-
    fmap sum
      (sequence
        [ check
            "LT projector refuses actual ==# document"
            (case projectMvpWorker wantEq methodEq docHashA docHashB docEq of
              Left _ -> True
              Right _ -> False)
        , check
            "Eq projector admits actual ==# document"
            (case projectEqualWorker wantEq methodEq docHashA docHashB docEq of
              Left _ -> False
              Right _ -> True)
        , check
            "routed Eq plan holds ifeq and no iflt"
            (maybe False (\p -> hasOp isIfeq p && not (hasOp isIflt p)) eqPlan)
        , check
            "Eq projector refuses swapped <# document"
            (case projectEqualWorker wantEq methodEq docHashA docHashB docLt of
              Left _ -> True
              Right _ -> False)
        , check
            "LT projector admits swapped <# document"
            (case projectMvpWorker wantEq methodEq docHashA docHashB docLt of
              Left _ -> False
              Right _ -> True)
        , check
            "routed LT plan holds iflt and no ifeq"
            (maybe False (\p -> hasOp isIflt p && not (hasOp isIfeq p)) ltPlan)
        , check
            "unknown comparison operator refuses on both lanes"
            (case routeWorker wantEq methodEq docHashA docHashB docBad of
              Left _ -> True
              Right _ -> False)
        ])
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " plan-route check(s) failed")
      exitFailure
    else putStrLn "PlanRouteCheck: all checks passed"
