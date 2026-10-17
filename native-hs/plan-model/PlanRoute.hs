-- SPDX-License-Identifier: Apache-2.0
-- | Production lane router: pair each projector strictly with its
-- lowerer, selected by the document's ACTUAL comparison operator --
-- never by a CLI flag, never by fallback.
--
-- FROZEN shared-owner seam (parent-owned; declared to the Eq author
-- before capture\/consumer layers depend on it):
--
-- * an actual @<#@\/@>#@ worker routes @projectMvpWorker@ ONLY into
--   @lowerMvpWorker@ (the @<#@ lane; @>#@ arrives operand-swapped);
-- * an actual @==#@ worker routes @projectEqualWorker@ ONLY into
--   @lowerEqualWorker@ (the @==#@ lane);
-- * a document neither projector admits refuses outright -- a
--   malformed Eq worker is never reinterpreted as LT (and vice versa),
--   and there is no Java-side fallback;
-- * a document BOTH projectors admit refuses as ambiguous rather than
--   guessing (unreachable for single-operator worker bodies, kept
--   fail-closed);
-- * the 'PlanModel' ABI and receipt shape are unchanged: routing only
--   chooses which whole-method lowering proves the plan.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck is owed to a Root strict window; no GHC\/java\/build
-- launch happened here.
module PlanRoute (routeWorker) where

import EqualProject (projectEqualWorker)
import Jstg.Json (JVal)
import PlanAdmission (MethodSpec, WantedWorker, projectMvpWorker)
import PlanLower (lowerEqualWorker, lowerMvpWorker)
import PlanModel (Plan)

-- | Route one worker document to exactly one lane's plan. Pure: every
-- refusal is a value, so malformed input can never escape as a
-- wrong-lane plan.
routeWorker :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
routeWorker want method docHash srcHash doc =
  case ( projectMvpWorker want method docHash srcHash doc
       , projectEqualWorker want method docHash srcHash doc) of
    (Right ltSpec, Left _) -> lowerMvpWorker ltSpec
    (Left _, Right eqSpec) -> lowerEqualWorker eqSpec
    (Left ltWhy, Left eqWhy) ->
      Left ("no lane admitted (LT refused: " ++ ltWhy ++ "; Eq refused: " ++ eqWhy ++ ")")
    (Right _, Right _) ->
      Left "ambiguous: both LT and Eq lanes admitted; refusing rather than guessing"
