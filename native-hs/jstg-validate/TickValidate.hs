-- SPDX-License-Identifier: Apache-2.0
-- | Bounded tick-expression slice over 'JVal' (second checker, never the oracle).
--
-- Covers the schema-derived tick envelope as a pure function
-- @(JVal -> Verdict)@ recursion seam, reusing the 'Validate.Verdict'
-- constructors (this slice owns no verdict fork: @Validate@ is imported
-- read-only and never edited). This slice takes no dependency on
-- 'ExprValidate' or 'CaseValidate' internals: every helper it needs
-- (closed-object discipline, the tick-kind vocabulary) is replicated
-- locally, importing only the stable 'Jstg.Json.JVal' and
-- 'Validate.Verdict' seam.
--
-- Implemented rules, each citing @schemas/jstg-v2.schema.json@ (frozen,
-- read-only):
--
-- * R-TICK (schema @$defs\/tickExpr@): the closed @body@\/@e@\/@tick@
--   envelope; @e@ is const @tick@, @tick@ is a @$defs\/tickKind@
--   member (@prof@, @hpc@, @breakpoint@, @source@), and @body@ is an
--   object (the body expression's inner shape belongs to the caller,
--   so it crosses this boundary only through the @Recurse@ callback,
--   mirroring the oracle's shallow closure legs).
--
-- Anything outside this slice (a missing or unknown @e@
-- discriminator, or any deeper shape this slice does not own) yields
-- 'Uncovered', never a pass. Wrong shapes of the in-slice @tick@
-- form yield 'Fail', never a pass. A nested @body@ verdict lifts
-- unchanged: a nested 'Fail' refuses and a nested 'Uncovered' stays
-- uncovered, never a pass.
module TickValidate
  ( Recurse
  , validateTick
  , tickKinds
  ) where

import Jstg.Json (JVal (..))
import Validate (Verdict (..))

-- | Callback checking the nested @body@ expression. The parent wires
-- the expression slice here later; this slice only lifts its verdict
-- (a nested 'Fail' refuses, a nested 'Uncovered' stays uncovered,
-- never a pass).
type Recurse = JVal -> Verdict

-- | Schema @$defs\/tickKind@.
tickKinds :: [String]
tickKinds = ["prof", "hpc", "breakpoint", "source"]

-- | R-TICK entry point. A @tick@ node checks its closed envelope and
-- deepens @body@ through the callback. Any other @e@ (including a
-- missing @e@) is outside the slice: 'Uncovered'.
validateTick :: Recurse -> JVal -> Verdict
validateTick rec (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e) | e == "tick" ->
      case tickErr kvs of
        Left err -> Fail ("R-TICK: " ++ err)
        Right body -> liftRecurse (rec body)
    Just (JStr e) -> Uncovered ("outside tick slice: expression kind: " ++ e)
    _ -> Uncovered "outside tick slice: expression has no string e"
validateTick _ _ = Fail "R-TICK: tick is not an object"

-- | R-TICK envelope legs (schema @$defs\/tickExpr@): required keys,
-- @e@ const @tick@, @tick@ enum, object @body@. Returns the
-- dispatched body.
tickErr :: [(String, JVal)] -> Either String JVal
tickErr kvs = do
  closedKeys ["body", "e", "tick"] [] kvs
  case lookup "e" kvs of
    Just (JStr "tick") -> Right ()
    _ -> Left "tick e is not tick"
  tick <- getKey "tick" kvs
  case tick of
    JStr k | k `elem` tickKinds -> Right ()
    _ -> Left "unknown tick kind"
  body <- getKey "body" kvs
  case body of
    JObj _ -> Right body
    _ -> Left "tick body is not an object"

-- | Lift a nested body verdict: a nested 'Fail' refuses, a nested
-- 'Uncovered' (a subshape the callback defers) stays uncovered.
liftRecurse :: Verdict -> Verdict
liftRecurse = id

-- | Closed-object key discipline (schema @additionalProperties: false@
-- plus @required@): every required key present, no other key admitted.
closedKeys :: [String] -> [String] -> [(String, JVal)] -> Either String ()
closedKeys required optional kvs = do
  mapM_ (requireKey kvs) required
  case filter (`notElem` (required ++ optional)) (map fst kvs) of
    (k : _) -> Left ("unexpected key: " ++ k)
    [] -> Right ()

requireKey :: [(String, JVal)] -> String -> Either String ()
requireKey kvs k
  | k `elem` map fst kvs = Right ()
  | otherwise = Left ("missing key: " ++ k)

getKey :: String -> [(String, JVal)] -> Either String JVal
getKey k kvs =
  case lookup k kvs of
    Just v -> Right v
    Nothing -> Left ("missing key: " ++ k)
