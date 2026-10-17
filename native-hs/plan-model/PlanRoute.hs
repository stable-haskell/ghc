-- SPDX-License-Identifier: Apache-2.0
-- | Production lane router: pair each projector strictly with its
-- lowering, selected by the document's ACTUAL operator -- never by a
-- CLI flag, never by fallback.
--
-- FROZEN shared-owner seam (parent-owned; declared to the Eq author
-- before capture\/consumer layers depend on it, extended for the
-- arithmetic author under the same fail-closed rule):
--
-- * an actual @<#@\/@>#@ worker routes @projectMvpWorker@ ONLY into
--   @lowerMvpWorker@ (the @<#@ lane; @>#@ arrives operand-swapped);
-- * an actual @==#@ worker routes @projectEqualWorker@ ONLY into
--   @lowerEqualWorker@ (the @==#@ lane);
-- * an actual direct @+#@/@-#@/@*#@ worker routes @projectArithmeticPlan@
--   ONLY into its own already-physical plan (the Arithmetic lane; no
--   lowerer, the projector spells the full method);
-- * an actual direct comparison worker (@<#@/@<=#@/@>#@/@>=#@/@==#@/@/=#@,
--   @Int#@ 0/1 result) routes @projectPredicatePlan@ ONLY into its own
--   already-physical plan (the Predicate lane; @lcmp@ plus branch and
--   join labels from existing IR only, no lowerer). The arithmetic
--   gate stays exact: comparison ops never enter the Arithmetic lane;
-- * one strict unboxed DEFAULT-case binder with a direct arithmetic
--   tail routes @projectChainPlan@ ONLY into its own already-physical
--   plan (the Chain lane; scrutinee plus tail from existing arithmetic
--   IR only, no lowerer). Single-DEFAULT cases never enter the LT/Eq
--   lanes (both demand a @1#@ arm), and case bodies never enter the
--   Arithmetic/Predicate lanes (both demand @e == "op" bodies);
-- * a document no projector admits refuses outright -- a malformed Eq
--   worker is never reinterpreted as any other lane (and vice versa
--   for every pair), and there is no Java-side fallback;
-- * a document MORE THAN ONE projector admits refuses as ambiguous
--   rather than guessing (unreachable for single-operator worker
--   bodies -- @case@ on @<#@/@==#@ versus direct @op@ @+#@/@-#@/@*#@
--   are mutually exclusive tags -- kept fail-closed);
-- * the 'PlanModel' ABI and receipt shape are unchanged: routing only
--   chooses which whole-method lowering proves the plan.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck is owed to a Root strict window; no GHC\/java\/build
-- launch happened here.
module PlanRoute (routeWorker) where

import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntChain (projectChainPlan)
import IntPredicate (projectPredicatePlan)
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
       , projectEqualWorker want method docHash srcHash doc
       , projectArithmeticPlan want method docHash srcHash doc
       , projectPredicatePlan want method docHash srcHash doc
       , projectChainPlan want method docHash srcHash doc) of
    (Right ltSpec, Left _, Left _, Left _, Left _) -> lowerMvpWorker ltSpec
    (Left _, Right eqSpec, Left _, Left _, Left _) -> lowerEqualWorker eqSpec
    (Left _, Left _, Right arithPlan, Left _, Left _) -> Right arithPlan
    (Left _, Left _, Left _, Right predPlan, Left _) -> Right predPlan
    (Left _, Left _, Left _, Left _, Right chainPlan) -> Right chainPlan
    (Left ltWhy, Left eqWhy, Left arithWhy, Left predWhy, Left chainWhy) ->
      Left ("no lane admitted (LT refused: " ++ ltWhy ++ "; Eq refused: " ++ eqWhy
        ++ "; Arithmetic refused: " ++ arithWhy ++ "; Predicate refused: " ++ predWhy
        ++ "; Chain refused: " ++ chainWhy ++ ")")
    _ ->
      Left "ambiguous: more than one lane admitted; refusing rather than guessing"
