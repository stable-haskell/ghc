-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Reference-dispatch regression, not a replacement schema oracle.
-- Caller binds SCHEMA to 840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd
-- and two real pinned-producer documents.
-- The original F O0 pair (cad3d194/9cde0bbb, upstream-int8 worktree) is
-- absent here; the caller substitutes retained boot-corpus producer docs and
-- records their hashes at invocation. Their expected Pass comes from the
-- protected Python oracle (rechecked per substitution, never edited here);
-- the preceding 77cc kernel exhausted its unchanged 2m fuel on the originals.
-- Read/parse uses the established bounded UTF8 helper. No fixture is rewritten.
-- Existing boot dependencies: base, bytestring-0.12.2.0 (BSD-3-Clause),
-- text-2.1.3 (BSD-2-Clause); see SchemaProbe.hs for the common strict closure.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Monad (unless)
import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (SchemaStats (..), validateSchema, validateSchemaWithStats)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

withDefs :: [(String, JVal)] -> [(String, JVal)] -> JVal
withDefs defs fields = JObj (("$defs", JObj defs) : fields)

ref :: String -> JVal
ref name = JObj [("$ref", JStr ("#/$defs/" ++ name))]

integer :: JVal
integer = JObj [("type", JStr "integer")]

anyRef :: [(String, JVal)] -> JVal
anyRef fields = withDefs [("any", JObj [])] (("$ref", JStr "#/$defs/any") : fields)

violation :: Verdict
violation = Fail "schema: document violates the bound JSTG schema"

loopSchema :: [(String, JVal)] -> JVal
loopSchema = withDefs [("loop", ref "loop")]

controls :: [(String, JVal, JVal, Verdict)]
controls =
  [ ("reference-only true target", anyRef [], JNull, Pass)
  , ("reference-only false target", withDefs [("target", integer)] [("$ref", JStr "#/$defs/target")], JStr "x", violation)
  , ("recognized annotations and unused valid defs", withDefs [("any", JObj []), ("unused", integer)]
      [("$ref", JStr "#/$defs/any"), ("$schema", JStr "test"), ("$id", JStr "test"),
       ("title", JStr "test"), ("description", JStr "test")], JNull, Pass)
  , ("sibling type remains conjunctive", anyRef [("type", JStr "integer")], JStr "x", violation)
  , ("sibling type positive", anyRef [("type", JStr "integer")], JNum "1", Pass)
  , ("sibling properties are evaluated", anyRef [("properties", JObj [("x", integer)])], JObj [("x", JStr "x")], violation)
  , ("sibling items are evaluated", anyRef [("items", integer)], JArr [JStr "x"], violation)
  , ("sibling not is evaluated", anyRef [("not", JObj [])], JNull, violation)
  , ("sibling if then is evaluated", anyRef [("if", JObj []), ("then", JObj [("const", JNum "1")])], JNum "0", violation)
  , ("sibling if else is evaluated", anyRef [("if", integer), ("else", JObj [("const", JStr "good")])], JStr "bad", violation)
  , ("sibling allOf is evaluated", anyRef [("allOf", JArr [integer])], JStr "x", violation)
  , ("sibling oneOf overlap still fails", anyRef [("oneOf", JArr [JObj [], JObj []])], JNull, violation)
  , ("sibling const remains conjunctive", anyRef [("const", JNum "1")], JNum "0", violation)
  , ("referenced false is local under not", withDefs [("integer", integer)] [("not", ref "integer")], JStr "x", Pass)
  , ("both reference branches still count in oneOf", withDefs [("any", JObj [])] [("oneOf", JArr [ref "any", ref "any"])], JNull, violation)
  , ("unresolved reference still refuses", withDefs [] [("$ref", JStr "#/$defs/missing")], JNull,
      Uncovered "schema: unsupported/unresolved $ref")
  , ("unused unsupported schema still refuses", withDefs [("any", JObj []), ("unused", JObj [("futureKeyword", JBool True)])]
      [("$ref", JStr "#/$defs/any")], JNull, Uncovered "schema: unsupported keyword futureKeyword")
  , ("unused unsupported conditional still refuses", anyRef [("if", JObj []), ("then", JObj []),
      ("else", JObj [("futureKeyword", JBool True)])], JNull, Uncovered "schema: unsupported keyword futureKeyword")
  , ("whole raw document is checked before reference", anyRef [], JObj [("x", JNull), ("x", JNull)],
      Uncovered "duplicate JSON keys require canonical-reader rejection")
  , ("whole document node bound remains", anyRef [], JArr (replicate 200000 JNull),
      Uncovered "input node/depth bound exceeded")
  , ("whole document depth bound remains", anyRef [], foldr (\_ value -> JArr [value]) JNull [1 :: Int .. 4097],
      Uncovered "input node/depth bound exceeded")
  , ("reference-only cycle still refuses", loopSchema [("$ref", JStr "#/$defs/loop")], JNull,
      Uncovered "schema evaluation depth bound exceeded")
  , ("basic false does not hide sibling reference cycle", loopSchema [("type", JStr "string"), ("$ref", JStr "#/$defs/loop")], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("allOf false does not hide cycle", loopSchema [("allOf", JArr [JObj [("type", JStr "string")], ref "loop"])], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("oneOf two true branches do not hide cycle", loopSchema [("oneOf", JArr [JObj [], JObj [], ref "loop"])], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("false referenced target still visits its properties", withDefs
      [("target", JObj [("type", JStr "string"), ("properties", JObj [("x", ref "loop")])]), ("loop", ref "loop")]
      [("$ref", JStr "#/$defs/target")], JObj [("x", JNum "0")], Uncovered "schema evaluation depth bound exceeded")
  , ("false reference result does not hide sibling cycle", withDefs [("false", integer), ("loop", ref "loop")]
      [("$ref", JStr "#/$defs/false"), ("allOf", JArr [ref "loop"])], JStr "x", Uncovered "schema evaluation depth bound exceeded")
  , ("non-reference fuel boundary remains", withDefs [] [("items", JObj [("oneOf", JArr (replicate 64 integer))])],
      JArr (replicate 12000 (JNum "0")), Uncovered "schema evaluation step bound exceeded")
  ]


-- H measured this exact eligibility whitelist before fusion. The three
-- eligible schedules now omit Push/Collect; all other expectations remain.
constCounterControls :: [(String, JVal, JVal, Verdict, (Int, Int, Int, Int))]
constCounterControls =
  [ ("const-only true", withDefs [] [("const", JNum "0")], JNum "0", Pass, (1, 1, 0, 0))
  , ("const-only false", withDefs [] [("const", JNum "0")], JNum "1", violation, (1, 0, 1, 0))
  , ("const annotations and unused defs", withDefs [("unused", integer)]
      [("const", JNum "0"), ("$schema", JStr "test"), ("$id", JStr "test"),
       ("title", JStr "test"), ("description", JStr "test")], JNum "0", Pass, (1, 1, 0, 0))
  , ("const type sibling excluded", withDefs [] [("const", JNum "0"), ("type", JStr "integer")], JNum "0", Pass, none)
  , ("const properties sibling excluded", withDefs [] [("const", JObj [("x", JNum "0")]),
      ("properties", JObj [("x", integer)])], JObj [("x", JNum "0")], Pass, none)
  , ("const items sibling excluded", withDefs [] [("const", JArr [JNum "0"]), ("items", integer)],
      JArr [JNum "0"], Pass, none)
  , ("const not sibling excluded", withDefs [] [("const", JNum "0"), ("not", JObj [])], JNum "0", violation, none)
  , ("const if sibling excluded", withDefs [] [("const", JNum "0"), ("if", JObj [])], JNum "0", Pass, none)
  , ("const allOf sibling excluded", withDefs [] [("const", JNum "0"), ("allOf", JArr [integer])], JNum "0", Pass, none)
  , ("const oneOf sibling excluded", withDefs [] [("const", JNum "0"), ("oneOf", JArr [integer])], JNum "0", Pass, none)
  , ("const reference sibling excluded", withDefs [("target", integer)]
      [("const", JNum "0"), ("$ref", JStr "#/$defs/target")], JNum "0", Pass, none)
  , ("const standalone then conservatively excluded", withDefs [] [("const", JNum "0"), ("then", JObj [])], JNum "0", Pass, none)
  , ("const standalone else conservatively excluded", withDefs [] [("const", JNum "0"), ("else", JObj [])], JNum "0", Pass, none)
  , ("const unused unsupported defs still preflight", withDefs [("unused", JObj [("futureKeyword", JBool True)])]
      [("const", JNum "0")], JNum "0", Uncovered "schema: unsupported keyword futureKeyword", none)
  , ("const raw duplicates still preflight", withDefs [] [("const", JObj [("x", JNull)])],
      JObj [("x", JNull), ("x", JNull)], Uncovered "duplicate JSON keys require canonical-reader rejection", none)
  , ("const false cannot hide reference cycle", loopSchema [("const", JNum "0"), ("$ref", JStr "#/$defs/loop")],
      JNum "1", Uncovered "schema evaluation depth bound exceeded", none)
  ]
  where
    none = (0, 0, 0, 0)

constCounterChecks :: [(String, Bool)]
constCounterChecks = concatMap check constCounterControls
  where
    check (name, schema, doc, want, counts) =
      let normal = validateSchema schema doc
          (measured, stats) = validateSchemaWithStats schema doc
          actualCounts = (ssConstOnlyEvalEvents stats, ssConstOnlyTrueEvents stats,
                          ssConstOnlyFalseEvents stats, ssConstOnlyWrapperTasksScheduled stats)
      in [(name ++ " instrumentation-only verdict/parity", normal == want && measured == normal)
         ,(name ++ " exact eligibility counters", actualCounts == counts)]


-- These complement the original 98 assertions, whose completion requirements
-- remain intact. The original protected 53/884 checks are not edited.
constFusionChecks :: [(String, Bool)]
constFusionChecks = concatMap control controls' ++ physical
  where
    zero = withDefs [] [("const", JNum "0")]
    controls' =
      [("const retains whole-document node bound", withDefs [] [("const", JNull)], JArr (replicate 200000 JNull),
          Uncovered "input node/depth bound exceeded", 0)
      ,("const retains whole-document depth bound", withDefs [] [("const", JNull)],
          foldr (\_ value -> JArr [value]) JNull [1 :: Int .. 4097], Uncovered "input node/depth bound exceeded", 0)
      ,("const does not execute unused supported cycle", loopSchema [("const", JNum "0")], JNum "0", Pass, 1)
      ,("const false stays local under not", withDefs [] [("not", JObj [("const", JNum "0")])], JNum "1", Pass, 1)
      ,("const oneOf overlap is still invalid", withDefs [] [("oneOf", JArr [JObj [("const", JNum "0")], JObj [("const", JNum "0")]])],
          JNum "0", violation, 2)
      ,("const false does not hide sibling allOf cycle", loopSchema [("const", JNum "0"), ("allOf", JArr [ref "loop"])],
          JNum "1", Uncovered "schema evaluation depth bound exceeded", 0)]
    control (name, schema, doc, want, fused) =
      let normal = validateSchema schema doc
          (measured, stats) = validateSchemaWithStats schema doc
      in [(name ++ " exact verdict/parity", normal == want && measured == normal)
         ,(name ++ " exact fused-event counter", ssConstOnlyFusedEvents stats == fused
            && ssConstOnlyEvalEvents stats == fused && ssConstOnlyWrapperTasksScheduled stats == 0)]
    (_, positive) = validateSchemaWithStats zero (JNum "0")
    (_, negative) = validateSchemaWithStats zero (JNum "1")
    (_, sibling) = validateSchemaWithStats (withDefs [] [("const", JNum "0"), ("type", JStr "integer")]) (JNum "0")
    (_, siblingFalse) = validateSchemaWithStats (withDefs [] [("const", JNum "0"), ("type", JStr "integer")]) (JNum "1")
    (_, overlapStats) = validateSchemaWithStats
      (withDefs [] [("oneOf", JArr [JObj [("const", JNum "0")], JObj [("const", JNum "0")]])]) (JNum "0")
    physical =
      [("const true/false each execute exactly one ordinary Eval unit", all oneTask [positive, negative])
      ,("false assertion events retain actual schedule meaning on both paths", ssFalseBasicEvents negative == 1
          && ssFalseBasicTasksScheduled negative == 0 && ssFalseBasicRefEvalsScheduled negative == 0
          && ssFalseBasicEvents siblingFalse == 1 && ssFalseBasicTasksScheduled siblingFalse == 2
          && ssFalseBasicRefEvalsScheduled siblingFalse == 0)
      ,("const sibling retains three-task assertion path", ssFuelConsumed sibling == 3 && ssTasksDispatched sibling == 3
          && ssEvalTasks sibling == 1 && ssPushTasks sibling == 1 && ssCollectEveryTasks sibling == 1
          && ssConstOnlyFusedEvents sibling == 0)
      ,("two const oneOf branches both execute before collection", ssFuelConsumed overlapStats == 6
          && ssTasksDispatched overlapStats == 6 && ssEvalTasks overlapStats == 3
          && ssPushTasks overlapStats == 1 && ssCollectOneTasks overlapStats == 1 && ssCollectEveryTasks overlapStats == 1
          && ssConstOnlyFusedEvents overlapStats == 2)]
    oneTask stats = ssFuelConsumed stats == 1 && ssTasksDispatched stats == 1 && ssTasksScheduled stats == 1
      && ssEvalTasks stats == 1 && ssPushTasks stats == 0 && ssCollectEveryTasks stats == 0
      && ssConstOnlyEvalEvents stats == 1 && ssConstOnlyFusedEvents stats == 1 && ssConstOnlyWrapperTasksScheduled stats == 0


-- Independent-review adversarial regressions (exact-pinned-schema scope).
-- certParent must refuse any nested deviation (extra keys in if/then/else)
-- and keep the generic expansion, which fails documents the buggy direct
-- verdict would accept. Push-elided conjunctions only run with basic True;
-- basic False keeps generic so a later Uncovered still overrides Fail.
-- Certified dispatch Sites are bounded (fail-closed to generic) and preserve
-- quiet/stats parity. These use synthetic schemas only, never the corpus.
certAdversarialChecks :: [(String, Bool)]
certAdversarialChecks =
  [ ("certParent exact shape passes parent-present", exactPass == Pass)
  , ("certParent exact shape passes parent-absent", exactAbsentPass == Pass)
  , ("certParent then extra not refuses (generic Fail)", mutatedThen == violation)
  , ("certParent else extra const refuses (generic Fail)", mutatedElse == violation)
  , ("certParent if extra const refuses (generic Fail)", mutatedIf == violation)
  , ("certParent quiet/stats parity", and parentParity)
  , ("certified expr dispatches single branch (Pass)", exprPass == Pass)
  , ("certified expr rejects unknown tag (Fail)", exprReject == violation)
  , ("certified expr quiet/stats parity", exprPassStats == exprPass && exprRejectStats == exprReject)
  , ("certified expr dispatches (DispatchHits)", ssDispatchHits exprPassSt > 0)
  , ("certified basic False still surfaces cycle Uncovered", certLoop == Uncovered "schema evaluation depth bound exceeded")
  , ("certified basic False quiet/stats parity", certLoopStats == certLoop)
  , ("certified bindingIdentity dispatches global/internal/local (Pass)", [identGlob, identInt, identLoc] == [Pass, Pass, Pass])
  , ("certified bindingIdentity quiet/stats parity", and identParity)
  , ("certified bindingIdentity dispatches (no generic oneOf branches)", ssOneOfBranchesScheduled identGlobSt == 0 && ssOneOfGroups identGlobSt == 0 && ssDispatchHits identGlobSt > 0)
  , ("certified bindingIdentity unmatched doc keeps generic Fail", identNone == violation)
  , ("certified bindingIdentity unmatched quiet/stats parity", identNoneStats == identNone)
  , ("uncertified bindingIdentity mutant keeps generic branches", ssOneOfBranchesScheduled identMutSt == 3 && ssOneOfGroups identMutSt == 1)
  , ("uncertified bindingIdentity mutant still passes passing doc", identMut == Pass)
  , ("uncertified bindingIdentity mutant quiet/stats parity", identMutStats == identMut)
  , ("certified topBinder.id dispatches (no generic oneOf branches)", ssOneOfBranchesScheduled topIdGlobSt == 0 && topIdGlob == Pass)
  , ("certified topBinder.id quiet/stats parity", topIdGlobStats == topIdGlob)
  , ("uncertified topBinder.id mutant keeps generic branches", ssOneOfBranchesScheduled topIdMutSt == 2 && topIdMut == Pass)
  , ("uncertified topBinder.id mutant quiet/stats parity", topIdMutStats == topIdMut)
  ]
  where
    parentRuleExact = JObj
      [ ("if", JObj [("required", JArr [JStr "ns"])
        , ("properties", JObj [("ns", JObj [("const", JStr "f")])])])
      , ("then", JObj [("required", JArr [JStr "parent"])])
      , ("else", JObj [("not", JObj [("required", JArr [JStr "parent"])])])
      ]
    parentRuleThenExtra = JObj
      [ ("if", JObj [("required", JArr [JStr "ns"])
        , ("properties", JObj [("ns", JObj [("const", JStr "f")])])])
      , ("then", JObj [("required", JArr [JStr "parent"])
        , ("not", JObj [])])
      , ("else", JObj [("not", JObj [("required", JArr [JStr "parent"])])])
      ]
    parentRuleElseExtra = JObj
      [ ("if", JObj [("required", JArr [JStr "ns"])
        , ("properties", JObj [("ns", JObj [("const", JStr "f")])])])
      , ("then", JObj [("required", JArr [JStr "parent"])])
      , ("else", JObj [("not", JObj [("required", JArr [JStr "parent"])])
        , ("const", JNum "0")])
      ]
    parentRuleIfExtra = JObj
      [ ("if", JObj [("required", JArr [JStr "ns"])
        , ("properties", JObj [("ns", JObj [("const", JStr "f")])])
        , ("const", JNum "0")])
      , ("then", JObj [("required", JArr [JStr "parent"])])
      , ("else", JObj [("not", JObj [("required", JArr [JStr "parent"])])])
      ]
    refParent rule = withDefs [("parentRule", rule)] [("$ref", JStr "#/$defs/parentRule")]
    docPresent = JObj [("ns", JStr "f"), ("parent", JStr "x")]
    docAbsent = JObj [("ns", JStr "g")]
    parentCases =
      [ (refParent parentRuleExact, docPresent, Pass)
      , (refParent parentRuleExact, docAbsent, Pass)
      , (refParent parentRuleThenExtra, docPresent, violation)
      , (refParent parentRuleElseExtra, docAbsent, violation)
      , (refParent parentRuleIfExtra, docPresent, violation)
      ]
    parentResults = [(s, d, validateSchema s d, validateSchemaWithStats s d) | (s, d, _) <- parentCases]
    exactPass = validateSchema (refParent parentRuleExact) docPresent
    exactAbsentPass = validateSchema (refParent parentRuleExact) docAbsent
    mutatedThen = validateSchema (refParent parentRuleThenExtra) docPresent
    mutatedElse = validateSchema (refParent parentRuleElseExtra) docAbsent
    mutatedIf = validateSchema (refParent parentRuleIfExtra) docPresent
    parentParity =
      [ normal == want && measured == normal
      | ((_, _, want), (_, _, normal, (measured, _))) <- zip parentCases parentResults
      ]
    branch tag = JObj
      [ ("type", JStr "object"), ("additionalProperties", JBool False)
      , ("required", JArr [JStr "e"])
      , ("properties", JObj [("e", JObj [("const", JStr tag)])])
      ]
    exprGroup = JObj [("oneOf", JArr [branch "a", branch "b"])]
    exprSchema = withDefs [("expr", exprGroup)] [("$ref", JStr "#/$defs/expr")]
    exprPass = validateSchema exprSchema (JObj [("e", JStr "a")])
    exprReject = validateSchema exprSchema (JObj [("e", JStr "c")])
    (exprPassStats, exprPassSt) = validateSchemaWithStats exprSchema (JObj [("e", JStr "a")])
    (exprRejectStats, _) = validateSchemaWithStats exprSchema (JObj [("e", JStr "c")])
    certLoopSchema = withDefs
      [ ("expr", exprGroup)
      , ("loop", ref "loop")
      ] [("type", JStr "string"), ("$ref", JStr "#/$defs/loop")]
    certLoop = validateSchema certLoopSchema (JNum "0")
    (certLoopStats, _) = validateSchemaWithStats certLoopSchema (JNum "0")
    -- Synthetic bindingIdentity/topBinder.id with the exact certified
    -- parentRule allOf. Required keys are all listed in properties so
    -- additionalProperties holds; docs carry no ns/parent so the exact
    -- parentRule passes both arms. The mutant adds a shallow "not" to one
    -- branch target, which refuses certification and keeps generic.
    parentFrag = parentRuleExact
    parentRef = JObj [("$ref", JStr "#/$defs/parentRule")]
    identBranch reqs = JObj
      [ ("type", JStr "object"), ("additionalProperties", JBool False)
      , ("required", JArr (map JStr reqs))
      , ("properties", JObj [(key, JObj []) | key <- reqs])
      , ("allOf", JArr [parentRef])
      ]
    identDefs =
      [ ("parentRule", parentFrag)
      , ("glob", identBranch ["entity", "module", "unit"])
      , ("int", identBranch ["entity", "module", "unit", "ord"])
      , ("loc", identBranch ["entity", "ord"])
      , ("bindingIdentity", JObj [("oneOf", JArr [ref "glob", ref "int", ref "loc"])])
      ]
    identSchema = withDefs identDefs [("$ref", JStr "#/$defs/bindingIdentity")]
    identMutDefs =
      [ ("parentRule", parentFrag)
      , ("glob", identBranch ["entity", "module", "unit"])
      , ("int", identBranch ["entity", "module", "unit", "ord"])
      , ("loc", JObj
          [ ("type", JStr "object"), ("additionalProperties", JBool False)
          , ("required", JArr [JStr "entity", JStr "ord"])
          , ("properties", JObj [("entity", JObj []), ("ord", JObj [])])
          , ("allOf", JArr [parentRef])
          , ("not", JObj [])
          ])
      , ("bindingIdentity", JObj [("oneOf", JArr [ref "glob", ref "int", ref "loc"])])
      ]
    identMutSchema = withDefs identMutDefs [("$ref", JStr "#/$defs/bindingIdentity")]
    ent keys = JObj [(key, JStr "v") | key <- keys]
    docGlob = ent ["entity", "module", "unit"]
    docInt = ent ["entity", "module", "unit", "ord"]
    docLoc = ent ["entity", "ord"]
    docNone = ent ["entity"]
    identGlob = validateSchema identSchema docGlob
    identInt = validateSchema identSchema docInt
    identLoc = validateSchema identSchema docLoc
    identNone = validateSchema identSchema docNone
    identMut = validateSchema identMutSchema docGlob
    (identGlobStats, identGlobSt) = validateSchemaWithStats identSchema docGlob
    (identIntStats, _) = validateSchemaWithStats identSchema docInt
    (identLocStats, _) = validateSchemaWithStats identSchema docLoc
    (identNoneStats, _) = validateSchemaWithStats identSchema docNone
    (identMutStats, identMutSt) = validateSchemaWithStats identMutSchema docGlob
    identParity =
      [ identGlobStats == identGlob
      , identIntStats == identInt
      , identLocStats == identLoc
      ]
    -- Synthetic topBinder with a two-branch parentRule-allOf id oneOf.
    topIdDefs =
      [ ("parentRule", parentFrag)
      , ("glob", identBranch ["entity", "module", "unit"])
      , ("int", identBranch ["entity", "module", "unit", "ord"])
      , ("topBinder", JObj
          [ ("type", JStr "object"), ("additionalProperties", JBool False)
          , ("required", JArr [JStr "id"])
          , ("properties", JObj
              [ ("id", JObj [("oneOf", JArr [ref "glob", ref "int"])])
              ])
          ])
      ]
    topIdSchema = withDefs topIdDefs
      [("$ref", JStr "#/$defs/topBinder")]
    topIdMutDefs =
      [ ("parentRule", parentFrag)
      , ("glob", identBranch ["entity", "module", "unit"])
      , ("int", JObj
          [ ("type", JStr "object"), ("additionalProperties", JBool False)
          , ("required", JArr (map JStr ["entity", "module", "unit", "ord"]))
          , ("properties", JObj [(key, JObj []) | key <- ["entity", "module", "unit", "ord"]])
          , ("allOf", JArr [parentRef])
          , ("not", JObj [])
          ])
      , ("topBinder", JObj
          [ ("type", JStr "object"), ("additionalProperties", JBool False)
          , ("required", JArr [JStr "id"])
          , ("properties", JObj
              [ ("id", JObj [("oneOf", JArr [ref "glob", ref "int"])])
              ])
          ])
      ]
    topIdMutSchema = withDefs topIdMutDefs
      [("$ref", JStr "#/$defs/topBinder")]
    topIdDoc = JObj [("id", docGlob)]
    topIdGlob = validateSchema topIdSchema topIdDoc
    topIdMut = validateSchema topIdMutSchema topIdDoc
    (topIdGlobStats, topIdGlobSt) = validateSchemaWithStats topIdSchema topIdDoc
    (topIdMutStats, topIdMutSt) = validateSchemaWithStats topIdMutSchema topIdDoc

-- Classification fixtures take let/tick fragments from the independently bound
-- schema, never the kernel's private diagnostic signatures. Other definitions
-- stay prepared; four referenced leaves are empty to isolate local schedules.
bodyScheduleChecks :: JVal -> [(String, Bool)]
bodyScheduleChecks (JObj schemaFields)
  | Just (JObj boundDefinitions) <- lookup "$defs" schemaFields
  , Just boundLet <- lookup "letExpr" boundDefinitions
  , Just boundTick <- lookup "tickExpr" boundDefinitions =
      concatMap check (cases boundDefinitions boundLet boundTick)
      ++ physical boundDefinitions boundLet boundTick
  where
    check (name, schema, doc, want, bucket) =
      let normal = validateSchema schema doc
          (measured, stats) = validateSchemaWithStats schema doc
          expected = [if bucket == Just index then 1 else 0 | index <- [0 :: Int .. 7]]
      in [(name ++ " exact verdict/parity", normal == want && measured == normal)
         ,(name ++ " one fresh body-prefix bucket", bodyCounters stats == expected)]
    wrap definitions target overrides =
      let changed = ("probe", target) : overrides
          originals = [(key, if key `elem` ["binder", "rhs", "expr", "tickKind"] then JObj [] else value)
                      | (key, value) <- definitions, key `notElem` map fst changed]
      in withDefs (changed ++ originals) [("$ref", JStr "#/$defs/probe")]
    letDoc = JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [JObj [("binder", JNull), ("rhs", JNull)]]), ("body", JNull)]
    tickDoc = JObj [("e", JStr "tick"), ("tick", JNull), ("body", JNull)]
    change key replacement (JObj values) = JObj ((key, replacement) : filter ((/= key) . fst) values)
    change _ _ value = value
    remove key (JObj values) = JObj (filter ((/= key) . fst) values)
    remove _ value = value
    cases definitions letSchema tickSchema =
      let w target = wrap definitions target []
          entry name target doc want bucket = (name, w target, doc, want, bucket)
          lookalike = JObj [("type", JStr "object"), ("properties", JObj
            [("e", JObj [("const", JStr "tick")]), ("body", ref "expr")])]
          extraSibling = case letSchema of
            JObj values -> JObj (("allOf", JArr [JObj []]) : values)
            value -> value
      in [entry "actual pinned let" letSchema letDoc Pass (Just 0)
         ,entry "actual pinned let-no-escape" letSchema (change "e" (JStr "let-no-escape") letDoc) Pass (Just 0)
         ,entry "actual pinned tick" tickSchema tickDoc Pass (Just 4)
         ,entry "tick schema on actual let" tickSchema letDoc violation (Just 5)
         ,entry "let schema on actual tick" letSchema tickDoc violation (Just 1)
         ,entry "let unknown string tag" letSchema (change "e" (JStr "future") letDoc) violation (Just 1)
         ,entry "let missing tag" letSchema (remove "e" letDoc) violation (Just 2)
         ,entry "tick missing tag" tickSchema (remove "e" tickDoc) violation (Just 6)
         ,entry "let illtyped tag" letSchema (change "e" (JNum "0") letDoc) violation (Just 3)
         ,entry "tick illtyped tag" tickSchema (change "e" (JBool True) tickDoc) violation (Just 7)
         ,entry "let absent body has no schedule" letSchema (remove "body" letDoc) violation Nothing
         ,entry "tick absent body has no schedule" tickSchema (remove "body" tickDoc) violation Nothing
         ,entry "nonobject has no local body schedule" letSchema JNull violation Nothing
         ,entry "unrelated partial lookalike excluded" lookalike tickDoc Pass Nothing
         ,entry "extra sibling excludes exact-fragment label" extraSibling letDoc Pass Nothing
         ,entry "reference child counted once at target" (ref "letExpr") letDoc Pass (Just 0)
         ,("body cycle preserves depth refusal", wrap definitions letSchema [("expr", ref "expr")], letDoc,
             Uncovered "schema evaluation depth bound exceeded", Just 0)
         ,("unsupported unused schema precedes body counter", wrap definitions letSchema
             [("unused", JObj [("futureKeyword", JBool True)])], letDoc,
             Uncovered "schema: unsupported keyword futureKeyword", Nothing)
         ,entry "raw duplicate precedes body counter" letSchema (case letDoc of
             JObj values -> JObj (("body", JNull) : values); value -> value)
             (Uncovered "duplicate JSON keys require canonical-reader rejection") Nothing]
    physical definitions letSchema tickSchema =
      let stats target doc = snd (validateSchemaWithStats (wrap definitions target []) doc)
          onePrefix target doc =
            let present = stats target doc
                absent = stats target (remove "body" doc)
            -- The body child $ref Eval fuses to its target depth directly and
            -- the basic-True conjunction drops its Push, so a present body
            -- costs no net reference/task units over the absent shape while
            -- still counting exactly one fresh body-prefix bucket.
            in ssRefEvalsScheduled present == ssRefEvalsScheduled absent
               && ssTasksScheduled present == ssTasksScheduled absent
               && sum (bodyCounters present) == 1 && sum (bodyCounters absent) == 0
      in [("let fresh local body prefix is fused to zero net reference/task units", onePrefix letSchema letDoc)
         ,("tick fresh local body prefix is fused to zero net reference/task units", onePrefix tickSchema tickDoc)]
bodyScheduleChecks _ = [("bound schema let/tick fragments available", False)]

bodyCounters :: SchemaStats -> [Int]
bodyCounters stats =
  [ssLetBodyTagMatchSchedules stats, ssLetBodyTagMismatchSchedules stats,
   ssLetBodyTagMissingSchedules stats, ssLetBodyTagIllTypedSchedules stats,
   ssTickBodyTagMatchSchedules stats, ssTickBodyTagMismatchSchedules stats,
   ssTickBodyTagMissingSchedules stats, ssTickBodyTagIllTypedSchedules stats]

-- Completed observations are tested through the public diagnostic seam only.
-- The expression fragment is supplied by the bound schema; the seven leaves
-- are controlled independently here. Exact task costs count EVERY dispatched
-- actual evaluator task inclusively, not elapsed time or additive savings.
-- The completed-expression memo keeps the original non-hit task sequence,
-- while a hit is one Eval and has actual relative depth zero. Logical depth
-- proof is separate from these physical observations. The pre-memo exact
-- trace remains bound by 2c3055de and the K qualification record; only the
-- three hit-sensitive trace assertions below change with this algorithm.
pairObservationChecks :: JVal -> [(String, Bool)]
pairObservationChecks (JObj fields)
  | Just (JObj definitions) <- lookup "$defs" fields
  , Just fragment <- lookup "expr" definitions =
      let names = ["appExpr", "litExpr", "conExpr", "opExpr", "caseExpr", "letExpr", "tickExpr"]
          never = JObj [("const", JStr "not-an-observed-expression")]
          constant value = JObj [("const", value)]
          controlled replacements root = withDefs
            [(key, case lookup key replacements of
                Just replacement -> replacement
                Nothing | key `elem` names -> never
                Nothing -> value) | (key, value) <- definitions] root
          simple root = controlled [("appExpr", constant (JNum "0"))] root
          single = simple [("$ref", JStr "#/$defs/expr")]
          siblings = simple [("items", fragment)]
          leaf = JNum "0"
          (yes, yesStats) = validateSchemaWithStats single leaf
          (no, noStats) = validateSchemaWithStats single (JNum "2")
          repeatedDoc = JArr [leaf, leaf]
          (repeated, repeatedStats) = validateSchemaWithStats siblings repeatedDoc
          app = JObj [("type", JStr "object"), ("required", JArr [JStr "body"]),
            ("additionalProperties", JBool False), ("properties", JObj [("body", ref "expr")])]
          nestedSchema root = controlled [("appExpr", app), ("litExpr", constant leaf)] root
          nestedDoc = JObj [("body", leaf)]
          nestedFalseDoc = JObj [("body", JNum "2")]
          nestedRoot = nestedSchema [("$ref", JStr "#/$defs/expr")]
          (nested, nestedStats) = validateSchemaWithStats nestedRoot nestedDoc
          (nestedFalse, nestedFalseStats) = validateSchemaWithStats nestedRoot nestedFalseDoc
          nestedSiblings = nestedSchema [("items", fragment)]
          deepThenShallow = JArr [nestedDoc, leaf]
          (mixed, mixedStats) = validateSchemaWithStats nestedSiblings deepThenShallow
          cycleSchema = controlled [("appExpr", fragment)] [("$ref", JStr "#/$defs/expr")]
          (cycleVerdict, cycleStats') = validateSchemaWithStats cycleSchema leaf
          large = JArr (map (JNum . show) [0 :: Int .. 4096])
          (saturatedVerdict, saturatedStats) = validateSchemaWithStats siblings large
          arrayApp = JObj [("type", JStr "array"), ("items", fragment)]
          saturatedOuter = controlled [("appExpr", arrayApp), ("litExpr", constant leaf)]
            [("$ref", JStr "#/$defs/expr")]
          (outerVerdict, outerStats) = validateSchemaWithStats saturatedOuter
            (JArr (map (JNum . show) [0 :: Int .. 4095]))
          fuelApp = JObj [("items", JObj [("oneOf", JArr (replicate 64 integer))])]
          fuelSchema = controlled [("appExpr", fuelApp)] [("$ref", JStr "#/$defs/expr")]
          fuelDoc = JArr (replicate 30000 leaf)
          (fuelVerdict, fuelStats) = validateSchemaWithStats fuelSchema fuelDoc
          annotated = case fragment of
            JObj fs -> JObj (("title", JStr "not the exact fragment") : fs)
            value -> value
          excluded = simple [("items", annotated)]
          (_, excludedStats) = validateSchemaWithStats excluded repeatedDoc
          (preflightVerdict, preflightStats) = validateSchemaWithStats
            (withDefs (("unused", JObj [("futureKeyword", JBool True)]) : definitions)
              [("items", fragment)]) repeatedDoc
          (duplicateVerdict, duplicateStats) = validateSchemaWithStats single (JObj [("x", JNull), ("x", JNull)])
          completed st starts values trueCount falseCount =
            ssExprObservedStarts st == starts && ssExprObservedValues st == values
            && ssExprCompletedEvaluations st == starts && ssExprCompletedValues st == values
            && ssExprCompletedTrue st == trueCount && ssExprCompletedFalse st == falseCount
            && ssExprIncompleteEvaluations st == 0 && ssExprObservationBoundaryMisses st == 0
          ranges st low high shallow deep = ssExprCompletedTaskMin st == low
            && ssExprCompletedTaskMax st == high && ssExprCompletedRelativeDepthMin st == shallow
            && ssExprCompletedRelativeDepthMax st == deep
          noVariation st = ssExprValuesWithCostVariation st == 0
            && ssExprValuesWithDepthVariation st == 0 && ssExprRepeatedBooleanDifferences st == 0
          parity schema doc verdict = validateSchema schema doc == verdict
      in [("expr terminal completion returns observed true Bool", yes == Pass && completed yesStats 1 1 1 0)
         ,("expr terminal completion returns observed false Bool", no == violation && completed noStats 1 1 0 1)
         ,("expr completed inclusive cost is 10 dispatched tasks, relative Eval peak is 2",
             ranges yesStats 10 10 2 2 && ranges noStats 10 10 2 2)
         ,("expr terminal frame closes at end without a following dispatch", ssExprCompletedEvaluations yesStats == 1
             && ssExprIncompleteEvaluations yesStats == 0 && ssFuelConsumed yesStats == 11)
         ,("equal values at distinct sibling occurrences are observations not occurrence IDs",
             repeated == Pass && completed repeatedStats 2 1 2 0)
         ,("completed sibling closes BEFORE opening the next same-pending frame",
             ssExprPostCompletionReentries repeatedStats == 1 && ssExprInProgressReentries repeatedStats == 0
             && ssExprMemoHits repeatedStats == 1
             && ssFuelConsumed repeatedStats == 13 && ranges repeatedStats 1 10 0 2)
         ,("nested expr frames close both child and parent with true Bools",
             nested == Pass && completed nestedStats 2 2 2 0)
         ,("nested completed inclusive costs are exactly child10 and parent20, relative peaks2 and6",
             ranges nestedStats 10 20 2 6 && ssFuelConsumed nestedStats == 21)
         ,("nested false completion is never counted as success",
             nestedFalse == violation && completed nestedFalseStats 2 2 0 2 && ranges nestedFalseStats 10 20 2 6)
         ,("equal completed values at different absolute depths retain local relative peaks",
             mixed == Pass && completed mixedStats 3 2 3 0 && ranges mixedStats 1 20 0 6
             && ssExprPostCompletionReentries mixedStats == 1 && ssExprMemoHits mixedStats == 1
             && ssExprValuesWithCostVariation mixedStats == 1
             && ssExprValuesWithDepthVariation mixedStats == 1
             && ssExprRepeatedBooleanDifferences mixedStats == 0)
         ,("in-progress equal value reentry retains unchanged depth8193 refusal",
             cycleVerdict == Uncovered "schema evaluation depth bound exceeded"
             && ssMaxEvalDepth cycleStats' == 8193
             && ssTasksDispatched cycleStats' == ssFuelConsumed cycleStats' + 1)
         ,("in-progress entries never produce a completed Bool observation",
             ssExprObservedStarts cycleStats' == 4096 && ssExprObservedValues cycleStats' == 1
             && ssExprInProgressReentries cycleStats' == 4095 && ssExprPostCompletionReentries cycleStats' == 0
             && ssExprCompletedEvaluations cycleStats' == 0 && ssExprCompletedTrue cycleStats' == 0
             && ssExprCompletedFalse cycleStats' == 0 && ssExprIncompleteEvaluations cycleStats' == 4096)
         ,("4096 value saturation stops observation only and leaves all40972 evaluator tasks",
             saturatedVerdict == violation && ssExprObservationSaturated saturatedStats
             && completed saturatedStats 4096 4096 1 4095 && ssFuelConsumed saturatedStats == 40972)
         ,("open outer frame may complete after value-table saturation",
             outerVerdict == violation && ssExprObservationSaturated outerStats
             && completed outerStats 4096 4096 1 4095 && ranges outerStats 10 40971 2 5)
         ,("fuel exhaustion leaves unfinished expr incomplete at original two-million units",
             fuelVerdict == Uncovered "schema evaluation step bound exceeded"
             && ssFuelConsumed fuelStats == 2000000 && ssTasksDispatched fuelStats == 2000000
             && ssExprObservedStarts fuelStats == 1 && ssExprCompletedEvaluations fuelStats == 0
             && ssExprIncompleteEvaluations fuelStats == 1)
         ,("nonexact annotated fragment creates no value observation", ssExprObservedStarts excludedStats == 0)
         ,("unsupported unused schema is refused before any expr observation", preflightVerdict ==
             Uncovered "schema: unsupported keyword futureKeyword" && ssExprObservedStarts preflightStats == 0
             && ssTasksDispatched preflightStats == 0)
         ,("raw duplicate is refused before any expr observation", duplicateVerdict ==
             Uncovered "duplicate JSON keys require canonical-reader rejection" && ssExprObservedStarts duplicateStats == 0
             && ssTasksDispatched duplicateStats == 0)
         ,("all bounded observer controls retain quiet verdict parity", and
             [parity single leaf yes, parity single (JNum "2") no, parity siblings repeatedDoc repeated,
              parity nestedRoot nestedDoc nested, parity nestedRoot nestedFalseDoc nestedFalse,
              parity nestedSiblings deepThenShallow mixed, parity cycleSchema leaf cycleVerdict,
              parity siblings large saturatedVerdict, parity fuelSchema fuelDoc fuelVerdict])
         ,("completed observations vary only by the one-task zero-depth memo hits",
             all noVariation [yesStats, noStats, nestedStats, nestedFalseStats]
             && all (\st -> ssExprRepeatedBooleanDifferences st == 0
                  && ssExprValuesWithCostVariation st == 1
                  && ssExprValuesWithDepthVariation st == 1) [repeatedStats, mixedStats])
         ,("normal completed observers do not saturate or miss numeric boundaries", all
             (\st -> not (ssExprObservationSaturated st) && ssExprObservationBoundaryMisses st == 0)
             [yesStats, noStats, repeatedStats, nestedStats, nestedFalseStats, mixedStats, cycleStats', fuelStats])]
pairObservationChecks _ = [("bound schema expr fragment available for completed observations", False)]

-- Independent memo safety cases. Schema definitions stay shallow even for
-- the 8192 Eval-depth boundary: long chains consist of flat local references.
-- The padding DAG has O(log n) distinct definitions and exactly n original
-- tasks. It tests the real two-million-unit boundary without a budget API.
paddingDefinitions :: Int -> [(String, JVal)]
paddingDefinitions wanted = [(name n, node n) | n <- closure [wanted] []]
  where
    name n = "memoPad" ++ show n
    children n
      | n == 1 = []
      | n < 8 = [n - 1]
      | otherwise = let a = (n - 6) `div` 2 in [a, n - 6 - a]
    closure [] found = found
    closure (n : rest) found
      | n `elem` found = closure rest found
      | otherwise = closure (children n ++ rest) (n : found)
    node 1 = JObj [("const", JNum "0")]
    node n
      | n < 8 = ref (name (n - 1))
      | otherwise = JObj [("allOf", JArr (map (ref . name) (children n)))]

memoSafetyChecks :: JVal -> [(String, Bool)]
memoSafetyChecks (JObj fields)
  | Just (JObj definitions) <- lookup "$defs" fields
  , Just fragment <- lookup "expr" definitions =
      let names = ["appExpr", "litExpr", "conExpr", "opExpr", "caseExpr", "letExpr", "tickExpr"]
          never = JObj [("const", JStr "not-a-memo-expression")]
          constant value = JObj [("const", value)]
          build replacements extra root = withDefs
            ([(key, case lookup key replacements of
                Just replacement -> replacement
                Nothing | key `elem` names -> never
                Nothing -> value) | (key, value) <- definitions] ++ extra) root
          simple = build [("appExpr", constant (JNum "0"))]
          pair = JArr [JNum "0", JNum "0"]
          falseSchema = simple [] [("items", JObj [("not", fragment)])]
          falseDoc = JArr [JNum "2", JNum "2"]
          (falseLocal, falseStats) = validateSchemaWithStats falseSchema falseDoc
          withLoop = simple [("memoLoop", ref "memoLoop")]
            [("allOf", JArr [fragment, fragment, ref "memoLoop"])]
          (trueLoop, trueLoopStats) = validateSchemaWithStats withLoop (JNum "0")
          (falseLoop, falseLoopStats) = validateSchemaWithStats withLoop (JNum "2")
          left = JObj [("x", JNum "0"), ("y", JNum "1")]
          right = JObj [("y", JNum "1"), ("x", JNum "0")]
          orderedSchema = build [("appExpr", JObj [("type", JStr "object")])] [] [("items", fragment)]
          orderedDoc = JArr [left, right]
          (ordered, orderedStats) = validateSchemaWithStats orderedSchema orderedDoc
          constrained = case fragment of
            JObj fs -> JObj (("type", JStr "string") : fs)
            value -> value
          siblingSchema = simple [] [("allOf", JArr [fragment, constrained])]
          (sibling, siblingStats) = validateSchemaWithStats siblingSchema (JNum "0")
          firstSchema = simple [] [("items", fragment)]
          secondSchema = build [("appExpr", constant (JNum "1"))] [] [("items", fragment)]
          (firstRun, _) = validateSchemaWithStats firstSchema pair
          (newRun, newRunStats) = validateSchemaWithStats secondSchema pair
          objectApp = JObj [("type", JStr "object"), ("required", JArr [JStr "body"]),
            ("additionalProperties", JBool False), ("properties", JObj [("body", ref "expr")])]
          objectBuild = build [("appExpr", objectApp), ("litExpr", constant (JNum "0"))]
          objectValue = JObj [("body", JNum "0")]
          depthName :: Int -> String
          depthName n = "memoDepth" ++ show n
          depthSchema :: Int -> JVal
          depthSchema count = objectBuild
            [(depthName n, ref (if n + 1 == count then "expr" else depthName (n + 1)))
              | n <- [0 .. count - 1]]
            [("properties", JObj [("first", fragment), ("second", fragment), ("third", ref (depthName 0))])]
          depthDoc = JObj [("first", JNum "0"), ("second", objectValue), ("third", objectValue)]
          -- The leaf first learns r=2. The object learns LOGICAL r=6 from
          -- that hit at object+4, despite ACTUAL r=4. N flat definitions
          -- put the third expr at N+2: 8186+6=8192, 8187+6=8193.
          safeSchema = depthSchema 8184
          unsafeSchema = depthSchema 8185
          (safeDepth, safeStats) = validateSchemaWithStats safeSchema depthDoc
          (unsafeDepth, unsafeStats) = validateSchemaWithStats unsafeSchema depthDoc
          saturated = build [("appExpr", JObj [("type", JStr "array"), ("items", fragment)]),
            ("litExpr", integer)] []
            [("properties", JObj [("first", fragment), ("second", fragment)])]
          saturationDoc = JObj [("first", JNum "0"),
            ("second", JArr (map (JNum . show) [0 :: Int .. 4096]))]
          (saturation, saturationStats) = validateSchemaWithStats saturated saturationDoc
          conditional condition otherwiseFields = build
            [("appExpr", JObj (("if", constant (JNum (if condition then "0" else "1"))) : otherwiseFields))]
            [("memoLoop", ref "memoLoop")] [("items", fragment)]
          branchEvalSchema = conditional True
            [("then", constant (JNum "0")), ("else", ref "memoLoop")]
          branchPushSchema = conditional False [("then", ref "memoLoop")]
          branchFalseSchema = build [("appExpr", JObj [("if", constant (JNum "0")),
              ("then", constant (JNum "1")), ("else", ref "memoLoop")])]
            [("memoLoop", ref "memoLoop")] [("items", JObj [("not", fragment)])]
          (branchEval, branchEvalStats) = validateSchemaWithStats branchEvalSchema pair
          (branchPush, branchPushStats) = validateSchemaWithStats branchPushSchema pair
          (branchFalse, branchFalseStats) = validateSchemaWithStats branchFalseSchema pair
          -- root Eval/Push + warm expr18 precede a ref-to-pad(n), cost n+1.
          -- n=1999979 leaves zero before the hit; n=1999978 leaves one.
          -- In the latter case two CollectEvery tasks still remain.
          padded n = simple (paddingDefinitions n)
            [("allOf", JArr [fragment, ref ("memoPad" ++ show n), fragment])]
          noFuelSchema = padded 1999979
          oneFuelSchema = padded 1999978
          (noFuel, noFuelStats) = validateSchemaWithStats noFuelSchema (JNum "0")
          (oneFuel, oneFuelStats) = validateSchemaWithStats oneFuelSchema (JNum "0")
          finalRoot = withDefs (paddingDefinitions 1999999) [("$ref", JStr "#/$defs/memoPad1999999")]
          (lastResult, lastStats) = validateSchemaWithStats finalRoot (JNum "0")
          padCost n =
            let padSchema = withDefs (paddingDefinitions n)
                  [("$ref", JStr ("#/$defs/memoPad" ++ show n))]
                (verdict, st) = validateSchemaWithStats padSchema (JNum "0")
            in verdict == Pass && validateSchema padSchema (JNum "0") == verdict
                && ssFuelConsumed st == n + 1 && ssExprMemoHits st == 0
          quietPairs =
            [(falseSchema, falseDoc, falseLocal),
             (withLoop, JNum "0", trueLoop), (withLoop, JNum "2", falseLoop),
             (orderedSchema, orderedDoc, ordered), (siblingSchema, JNum "0", sibling),
             (firstSchema, pair, firstRun), (secondSchema, pair, newRun),
             (saturated, saturationDoc, saturation),
             (branchEvalSchema, pair, branchEval), (branchPushSchema, pair, branchPush),
             (branchFalseSchema, pair, branchFalse),
             (noFuelSchema, JNum "0", noFuel), (oneFuelSchema, JNum "0", oneFuel),
             (finalRoot, JNum "0", lastResult)]
          depthFailure = Uncovered "schema evaluation depth bound exceeded"
          fuelFailure = Uncovered "schema evaluation step bound exceeded"
      in [("memo cached false remains local under not", falseLocal == Pass
             && ssExprMemoHits falseStats == 1 && ssExprCompletedFalse falseStats == 2)
         ,("memo cached true never hides a reachable sibling cycle", trueLoop == depthFailure
             && ssExprMemoHits trueLoopStats == 1 && ssMaxEvalDepth trueLoopStats == 8193)
         ,("memo cached false never hides a reachable sibling cycle", falseLoop == depthFailure
             && ssExprMemoHits falseLoopStats == 1 && ssMaxEvalDepth falseLoopStats == 8193)
         ,("memo keys preserve structural object field order", ordered == Pass
             && ssExprMemoHits orderedStats == 0 && ssExprCompletedValues orderedStats == 2)
         ,("memo never drops sibling constraints from eligibility", sibling == violation
             && ssExprMemoHits siblingStats == 0)
         ,("memo definitions and completed values never cross runs", firstRun == Pass && newRun == violation
             && ssExprMemoHits newRunStats == 1 && ssExprCompletedFalse newRunStats == 2)
         ,("memo composed logical depth at8192 permits the warmed hit", safeDepth == Pass
             && ssExprMemoHits safeStats == 2 && ssExprMemoDepthFallbacks safeStats == 0
             && ssMaxEvalDepth safeStats == 8186 && validateSchema safeSchema depthDoc == Pass)
         ,("memo composed logical depth8193 falls back to original evaluation", unsafeDepth == depthFailure
             && ssExprMemoHits unsafeStats == 1 && ssExprMemoDepthFallbacks unsafeStats >= 2
             && ssMaxEvalDepth unsafeStats == 8193 && validateSchema unsafeSchema depthDoc == depthFailure)
         ,("memo saturation preserves open ancestors and full validation", saturation == Pass
             && ssExprMemoHits saturationStats >= 1 && ssExprObservationSaturated saturationStats
             && ssExprObservationBoundaryMisses saturationStats == 0 && ssExprIncompleteEvaluations saturationStats == 0)
         ,("memo tracks Branch-created Eval before completing the proof", branchEval == Pass
             && ssExprMemoHits branchEvalStats == 1 && ssExprCompletedTrue branchEvalStats == 2
             && ssExprObservationBoundaryMisses branchEvalStats == 0)
         ,("memo tracks Branch-created Push before completing the proof", branchPush == Pass
             && ssExprMemoHits branchPushStats == 1 && ssExprCompletedTrue branchPushStats == 2
             && ssExprObservationBoundaryMisses branchPushStats == 0)
         ,("memo Branch-created false result remains local under not", branchFalse == Pass
             && ssExprMemoHits branchFalseStats == 1 && ssExprCompletedFalse branchFalseStats == 2
             && ssExprObservationBoundaryMisses branchFalseStats == 0)
         ,("memo padding DAG preserves independent exact task arithmetic",
             all padCost [1, 2, 7, 8, 9, 17, 64, 1000])
         ,("memo fuel0 refuses before lookup even with a completed value", noFuel == fuelFailure
             && ssExprMemoHits noFuelStats == 0 && ssFuelConsumed noFuelStats == 2000000
             && ssTasksDispatched noFuelStats == 2000000)
         ,("memo last-unit hit cannot bypass remaining Collect tasks", oneFuel == fuelFailure
             && ssExprMemoHits oneFuelStats == 1 && ssFuelConsumed oneFuelStats == 2000000
             && ssTasksDispatched oneFuelStats == 2000000)
         ,("memo retains completed empty-worklist success at fuel0", lastResult == Pass
             && ssFuelConsumed lastStats == 2000000 && ssTasksDispatched lastStats == 2000000)
         ,("memo remaining new controls retain quiet/stats verdict parity",
             all (\(s, doc, verdict) -> validateSchema s doc == verdict) quietPairs)]
memoSafetyChecks _ = [("bound schema expr fragment available for memo safety", False)]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [schemaPath, intPath, wordPath] -> do
      schema <- readDoc 1048576 schemaPath
      intDoc <- readDoc (64 * 1024 * 1024) intPath
      wordDoc <- readDoc (64 * 1024 * 1024) wordPath
      let paired = [(name, want, validateSchema s doc, validateSchemaWithStats s doc)
                   | (name, s, doc, want) <- controls]
          inline = [(name ++ " expected verdict", normal == want)
                   | (name, want, normal, _) <- paired]
                ++ [(name ++ " quiet/stats parity", measured == normal)
                   | (name, _, normal, (measured, _)) <- paired]
          (_, tailStats) = validateSchemaWithStats (anyRef []) JNull
          chain = withDefs [("a", ref "b"), ("b", ref "c"), ("c", integer)] [("$ref", JStr "#/$defs/a")]
          (chainVerdict, chainStats) = validateSchemaWithStats chain (JNum "1")
          (_, siblingStats) = validateSchemaWithStats (anyRef [("type", JStr "integer")]) (JStr "x")
          (_, cycleStats) = validateSchemaWithStats (loopSchema [("$ref", JStr "#/$defs/loop")]) JNull
          physical =
            [ ("tail reference executes four actual tasks", ssFuelConsumed tailStats == 4
                && ssTasksDispatched tailStats == 4 && ssTasksScheduled tailStats == 4
                && ssEvalTasks tailStats == 2 && ssPushTasks tailStats == 1 && ssCollectEveryTasks tailStats == 1)
            , ("reference chain keeps each target Eval and depth", chainVerdict == Pass
                && ssFuelConsumed chainStats == 6 && ssEvalTasks chainStats == 4
                && ssRefEvalsScheduled chainStats == 3 && ssMaxEvalDepth chainStats == 3)
            , ("sibling type retains original six-task path", ssFuelConsumed siblingStats == 6
                && ssRefEvalsScheduled siblingStats == 1)
            , ("cycle retains depth refusal before final decrement", ssMaxEvalDepth cycleStats == 8193
                && ssTasksDispatched cycleStats == ssFuelConsumed cycleStats + 1 && not (ssFuelExhausted cycleStats))
            ]
          actual = concatMap (actualChecks schema) [("caller-bound producer doc 1", intDoc), ("caller-bound producer doc 2", wordDoc)]
          checks = inline ++ physical ++ constCounterChecks ++ constFusionChecks ++ certAdversarialChecks ++ bodyScheduleChecks schema ++ pairObservationChecks schema ++ memoSafetyChecks schema ++ actual
      mapM_ report checks
      unless (all snd checks) exitFailure
      putStrLn ("SchemaWorkCheck: " ++ show (length checks) ++ " checks passed")
    _ -> hPutStrLn stderr "usage: SchemaWorkCheck SCHEMA PRODUCER_DOC1 PRODUCER_DOC2" >> exitFailure

actualChecks :: JVal -> (String, JVal) -> [(String, Bool)]
actualChecks schema (name, doc) =
  let normal = validateSchema schema doc
      (measured, stats) = validateSchemaWithStats schema doc
  in [(name ++ " independent Python schema Pass", normal == Pass)
     ,(name ++ " quiet/stats parity", measured == normal)
     ,(name ++ " below unchanged two-million work cap", not (ssFuelExhausted stats) && ssFuelConsumed stats <= 2000000)]

report :: (String, Bool) -> IO ()
report (name, ok)
  | ok = putStrLn ("PASS " ++ name)
  | otherwise = hPutStrLn stderr ("FAIL " ++ name)

readDoc :: Integer -> FilePath -> IO JVal
readDoc cap path = do
  result <- readBoundedInput cap path
  input <- require result
  require (parseJson (decodedText input))

require :: Show error => Either error value -> IO value
require (Right value) = pure value
require (Left reason) = hPutStrLn stderr (show reason) >> exitFailure
