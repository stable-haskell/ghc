-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Reference-dispatch regression, not a replacement schema oracle.
-- Caller binds SCHEMA to 28acda00 and the two original F O0 producer documents
-- to cad3d194/9cde0bbb. Their expected Pass comes from the protected Python
-- oracle; the preceding 77cc kernel exhausted its unchanged 2m fuel on both.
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
            -- body contains one reference Eval and an ordinary empty-schema
            -- Eval/Push/Collect, hence one ref and four task units differ.
            in ssRefEvalsScheduled present == ssRefEvalsScheduled absent + 1
               && ssTasksScheduled present == ssTasksScheduled absent + 4
               && sum (bodyCounters present) == 1 && sum (bodyCounters absent) == 0
      in [("let fresh local body prefix is exactly one reference/four tasks", onePrefix letSchema letDoc)
         ,("tick fresh local body prefix is exactly one reference/four tasks", onePrefix tickSchema tickDoc)]
bodyScheduleChecks _ = [("bound schema let/tick fragments available", False)]

bodyCounters :: SchemaStats -> [Int]
bodyCounters stats =
  [ssLetBodyTagMatchSchedules stats, ssLetBodyTagMismatchSchedules stats,
   ssLetBodyTagMissingSchedules stats, ssLetBodyTagIllTypedSchedules stats,
   ssTickBodyTagMatchSchedules stats, ssTickBodyTagMismatchSchedules stats,
   ssTickBodyTagMissingSchedules stats, ssTickBodyTagIllTypedSchedules stats]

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
          actual = concatMap (actualChecks schema) [("original CmpInt8 O0", intDoc), ("original CmpWord8 O0", wordDoc)]
          checks = inline ++ physical ++ constCounterChecks ++ constFusionChecks ++ bodyScheduleChecks schema ++ actual
      mapM_ report checks
      unless (all snd checks) exitFailure
      putStrLn ("SchemaWorkCheck: " ++ show (length checks) ++ " checks passed")
    _ -> hPutStrLn stderr "usage: SchemaWorkCheck SCHEMA ORIGINAL_CMPINT8_DOC ORIGINAL_CMPWORD8_DOC" >> exitFailure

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
