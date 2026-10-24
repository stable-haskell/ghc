-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Instrumentation parity/trace controls, NOT a replacement schema oracle.
-- The schema and known positive document are mandatory caller-bound inputs.
-- Synthetic trace expectations below come from closed task schedules; the
-- protected SchemaValidateCheck/fixtures/schema/Python oracle stay unchanged.
-- Same strict build/dependency flags as SchemaProbe.hs; distinct owned Main.o.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Monad (unless)
import Data.List (intercalate, isInfixOf)
import FullValidation (validateBootPipelineStages)
import Jstg.Json (JVal (..), parseJson)
import SchemaProbeInput
  ( DocumentMode (..), ProbeOptions (..), parseProbeArgs, parseProbeDocument )
import SchemaValidate
  ( SchemaPhase (..), SchemaStats (..), validateSchema, validateSchemaWithStats
  , validateBootSchemaWithStats )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

small :: [(String, JVal)] -> JVal
small fields = JObj (("$defs", JObj []) : fields)

integer :: JVal
integer = JObj [("type", JStr "integer")]

controls :: [(String, JVal, JVal, Verdict)]
controls =
  [ ("empty schema", small [], JNull, Pass)
  , ("basic false", small [("type", JStr "integer")], JStr "x", violation)
  , ("false basic still schedules reference", withRef, JStr "x", violation)
  , ("oneOf exactly one", small [("oneOf", JArr [integer, JObj [("type", JStr "string")]])], JNum "0", Pass)
  , ("oneOf both true", small [("oneOf", JArr [JObj [], JObj []])], JNull, violation)
  , ("allOf", small [("allOf", JArr [JObj [], JObj []])], JNull, Pass)
  , ("not", small [("not", JObj [])], JNull, violation)
  , ("if then", conditional, JNum "1", Pass)
  , ("if else", conditional, JStr "x", Pass)
  , ("unknown schema keyword", small [("futureKeyword", JBool True)], JNull,
      Uncovered "schema: unsupported keyword futureKeyword")
  , ("document node bound", small [], JArr (replicate 200000 JNull),
      Uncovered "input node/depth bound exceeded")
  , ("document depth bound", small [], foldr (\_ value -> JArr [value]) JNull [1 :: Int .. 4097],
      Uncovered "input node/depth bound exceeded")
  , ("evaluation depth bound", cycleSchema, JNull,
      Uncovered "schema evaluation depth bound exceeded")
  , ("unchanged two million evaluation fuel", fuelSchema, JArr (replicate 12000 (JNum "0")),
      Uncovered "schema evaluation step bound exceeded")
  , ("false basic does not hide reachable reference cycle", loopSchema [("type", JStr "string"), ("$ref", JStr "#/$defs/loop")], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("allOf false does not hide reachable cycle", loopSchema [("allOf", JArr [JObj [("type", JStr "string")], loopRef])], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("oneOf two successes do not hide reachable cycle", loopSchema [("oneOf", JArr [JObj [], JObj [], loopRef])], JNum "0",
      Uncovered "schema evaluation depth bound exceeded")
  , ("unused defs are still prepared", JObj [("$defs", JObj [("unused", JObj [("futureKeyword", JBool True)])])], JNull,
      Uncovered "schema: unsupported keyword futureKeyword")
  , ("unused conditional branch is still prepared", small [("if", JObj []), ("then", JObj []), ("else", JObj [("futureKeyword", JBool True)])], JNull,
      Uncovered "schema: unsupported keyword futureKeyword")
  , ("all raw document checked before basic false", small [("type", JStr "integer")], JObj [("x", JNull), ("x", JNull)],
      Uncovered "duplicate JSON keys require canonical-reader rejection")
  , ("not preserves a local false", small [("not", integer)], JStr "x", Pass)
  ]
  where
    loopRef = JObj [("$ref", JStr "#/$defs/loop")]
    loopSchema fields = JObj (("$defs", JObj [("loop", loopRef)]) : fields)
    withRef = JObj [("$defs", JObj [("any", JObj [])]),
      ("type", JStr "integer"), ("$ref", JStr "#/$defs/any")]
    conditional = small [("if", integer), ("then", JObj [("const", JNum "1")]),
      ("else", JObj [("const", JStr "x")])]
    cycleSchema = JObj [("$defs", JObj [("cycle", JObj [("$ref", JStr "#/$defs/cycle")])]),
      ("$ref", JStr "#/$defs/cycle")]
    -- Below all unchanged node/depth/schema limits, but >2m task decrements.
    -- This intentionally invalid oneOf still must return Uncovered BEFORE its
    -- completed boolean result, exactly as the uninstrumented evaluator does.
    fuelSchema = small [("items", JObj [("oneOf", JArr (replicate 64 integer))])]

violation :: Verdict
violation = Fail "schema: document violates the bound JSTG schema"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [schemaPath, positivePath] -> do
      schema <- readDoc 1048576 schemaPath
      positive <- readDoc (64 * 1024 * 1024) positivePath
      let measured = [(name, want, validateSchema schema' doc, validateSchemaWithStats schema' doc)
                     | (name, schema', doc, want) <- controls]
          checks = [(name ++ " exact verdict parity", normal == want && observed == normal)
                   | (name, want, normal, (observed, _)) <- measured]
                ++ [(name ++ " dispatched task categories", categoryTotal stats == ssTasksDispatched stats)
                   | (name, _, _, (_, stats)) <- measured]
                ++ traceChecks
                ++ inputChecks
                ++ bootPipelineChecks
                ++ [("bound actual positive normal/stats", validateSchema schema positive == Pass
                     && fst (validateSchemaWithStats schema positive) == Pass)]
          failures = [name | (name, ok) <- checks, not ok]
      mapM_ (\(name, ok) -> if ok then putStrLn ("PASS " ++ name)
             else hPutStrLn stderr ("FAIL " ++ name)) checks
      unless (null failures) exitFailure
      putStrLn ("SchemaProbeCheck: " ++ show (length checks) ++ " checks passed")
    _ -> hPutStrLn stderr "usage: SchemaProbeCheck SCHEMA KNOWN_POSITIVE_DOC" >> exitFailure

-- These cover the probe's input selector, not an alternate schema oracle.
-- In particular boot canonical decoding must not bypass the existing schema
-- node guard: the exact boundary passes and one extra value still refuses.
inputChecks :: [(String, Bool)]
inputChecks =
  [ ("ordinary probe arguments preserve default mode", parsed [] OrdinaryDocument False False)
  , ("ordinary timing arguments preserved", parsed ["--timings"] OrdinaryDocument True False)
  , ("ordinary counter arguments preserved", parsed ["--stats"] OrdinaryDocument True True)
  , ("explicit boot arguments select canonical input", parsed ["--boot"] CanonicalBootDocument False False)
  , ("boot timing arguments select ordinary evaluator", parsed ["--boot", "--timings"] CanonicalBootDocument True False)
  , ("boot counter arguments select measured evaluator", parsed ["--boot", "--stats"] CanonicalBootDocument True True)
  , ("boot mode requires schema and document", inputRefuses (parseProbeArgs ["--boot"]))
  , ("incomplete boot mode cannot become ordinary input", inputRefuses
      (parseProbeArgs ["--boot", "schema.json"]))
  , ("incomplete boot stats cannot become a schema path", inputRefuses
      (parseProbeArgs ["--boot", "--stats", "schema.json"]))
  , ("incomplete boot timings cannot become a schema path", inputRefuses
      (parseProbeArgs ["--boot", "--timings", "schema.json"]))
  , ("repeated boot selector refuses", inputRefuses
      (parseProbeArgs ["--boot", "--boot", "document.json"]))
  , ("incomplete ordinary stats refuses", inputRefuses
      (parseProbeArgs ["--stats", "schema.json"]))
  , ("incomplete ordinary timings refuses", inputRefuses
      (parseProbeArgs ["--timings", "schema.json"]))
  , ("boot mode requires the documented flag order", inputRefuses
      (parseProbeArgs ["--stats", "--boot", "schema", "document"]))
  , ("boot mode does not ignore trailing options", inputRefuses
      (parseProbeArgs ["--boot", "schema", "document", "--future"]))
  , ("boot and ordinary parser agree on canonical values",
      let raw = "{\"a\":[0,true,1,\"x\"]}"
          expected = Right (JObj [("a", JArr [JNum "0", JBool True, JNum "1", JStr "x"])])
      in parseProbeDocument CanonicalBootDocument raw == expected
        && parseProbeDocument OrdinaryDocument raw == expected)
  , ("ordinary diagnostic retains whitespace acceptance",
      parseProbeDocument OrdinaryDocument " null " == Right JNull)
  , ("boot diagnostic rejects noncanonical whitespace",
      inputRefuses (parseProbeDocument CanonicalBootDocument " 0 "))
  , ("boot diagnostic retains explicit null refusal",
      inputRefuses (parseProbeDocument CanonicalBootDocument "null"))
  , ("ordinary diagnostic retains duplicate-key parse behavior",
      parseProbeDocument OrdinaryDocument "{\"a\":null,\"a\":null}"
        == Right (JObj [("a", JNull), ("a", JNull)]))
  , ("boot diagnostic rejects duplicate keys",
      inputRefuses (parseProbeDocument CanonicalBootDocument "{\"a\":0,\"a\":0}"))
  , ("boot refusal does not echo input fragments", case
        parseProbeDocument CanonicalBootDocument "{\"private_marker\":}" of
      Left reason -> not ("private_marker" `isInfixOf` reason)
      Right _ -> False)
  , ("boot decode preserves exact schema node boundary",
      bootVerdict (boundaryDocument 799) == Right Pass)
  , ("boot decode preserves schema refusal one value above boundary",
      bootVerdict (boundaryDocument 800) == Right (Uncovered "input node/depth bound exceeded"))
  ]
  where
    parsed flags mode timings counters =
      parseProbeArgs (flags ++ ["schema with spaces.json", "document with spaces.json"])
        == Right (ProbeOptions mode timings counters "schema with spaces.json" "document with spaces.json")
    bootVerdict raw = validateSchema (small []) <$> parseProbeDocument CanonicalBootDocument raw
    -- Root +199*(array+1000 leaves)+(array+799 leaves) =200000 values.
    -- Every array is well inside the independent boot width bound.
    boundaryDocument finalLeaves = "[" ++ intercalate ","
      (replicate 199 (arrayOf 1000) ++ [arrayOf finalLeaves]) ++ "]"
    arrayOf count = "[" ++ intercalate "," (replicate count "0") ++ "]"

inputRefuses :: Either a b -> Bool
inputRefuses (Left _) = True
inputRefuses (Right _) = False

-- Boot-schema domain route through FullValidation.validateBootPipelineStages.
-- Additive to the frozen boot barrier check: canonical Unicode / escaping /
-- numbers / key order / duplicate keys / size-depth caps, refusal-vs-barrier
-- ordering, and stats-shape of the selected-domain evaluator. The synthetic
-- object schema below is NOT the bound JSTG schema; no synthetic outcome
-- below qualifies real boot input.
bootObjectSchema :: JVal
bootObjectSchema = JObj [("$defs", JObj []), ("type", JStr "object")]

bootStages :: String -> [(String, Verdict)]
bootStages = validateBootPipelineStages bootObjectSchema

bootStageNames :: [String]
bootStageNames = ["canonical", "parse", "schema", "header", "features",
  "externals", "metadata", "literals", "tables", "composed"]

bootIsFail, bootIsUncovered :: Verdict -> Bool
bootIsFail (Fail _) = True
bootIsFail _ = False
bootIsUncovered (Uncovered _) = True
bootIsUncovered _ = False

bootCanonicalOnly :: (Verdict -> Bool) -> [(String, Verdict)] -> Bool
bootCanonicalOnly predicate [("canonical", verdict)] = predicate verdict
bootCanonicalOnly _ _ = False

-- Independently require the full expected pass prefix, exactly one refusal,
-- and the unchanged literal barred tail. No stage after the refusal appears.
bootStopsAt :: String -> (Verdict -> Bool) -> [(String, Verdict)] -> Bool
bootStopsAt target predicate stages =
  let prefix = takeWhile (/= target) bootStageNames
  in case splitAt (length prefix) stages of
    (before, [(name, verdict), ("barred", Uncovered reason)]) ->
      before == [(stage, Pass) | stage <- prefix] && name == target
        && predicate verdict && reason == "later stages not evaluated past refusal"
    _ -> False

bootPipelineChecks :: [(String, Bool)]
bootPipelineChecks =
  [ ("boot route canonical empty object reaches header barrier",
      bootStopsAt "header" bootIsFail (bootStages "{}"))
  , ("boot route canonical scalar reaches schema barrier",
      bootStopsAt "schema" bootIsFail (bootStages "0"))
  , ("boot route literal non-ASCII scalar decodes",
      bootStopsAt "header" bootIsFail (bootStages "{\"caf\xe9\":0}"))
  , ("boot route lowercase control escape decodes",
      bootStopsAt "schema" bootIsFail (bootStages "\"\\u0001\""))
  , ("boot route quote and backslash escapes decode",
      bootStopsAt "schema" bootIsFail (bootStages "\"\\\"\\\\\""))
  , ("boot route maximum natural decodes",
      bootStopsAt "schema" bootIsFail (bootStages "2147483647"))
  , ("boot route null is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "null"))
  , ("boot route negative is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "-1"))
  , ("boot route leading zero is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "01"))
  , ("boot route natural overflow is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "2147483648"))
  , ("boot route backslash-n is a non-canonical escape",
      bootCanonicalOnly bootIsFail (bootStages "\"\\n\""))
  , ("boot route uppercase hex escape is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "\"\\u001F\""))
  , ("boot route out-of-range u00 escape is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "\"\\u0020\""))
  , ("boot route raw control character is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "\"\x01\""))
  , ("boot route lone surrogate is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "\"\xD800\""))
  , ("boot route unordered keys are canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "{\"b\":0,\"a\":0}"))
  , ("boot route duplicate keys are canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "{\"a\":0,\"a\":0}"))
  , ("boot route trailing whitespace is canonical refusal",
      bootCanonicalOnly bootIsFail (bootStages "0 "))
  , ("boot route maximum width reaches schema barrier",
      bootStopsAt "schema" bootIsFail (bootStages (bootArray 32768)))
  , ("boot route excessive width is canonical uncovered",
      bootCanonicalOnly bootIsUncovered (bootStages (bootArray 32769)))
  , ("boot route maximum depth reaches schema barrier",
      bootStopsAt "schema" bootIsFail (bootStages (bootNested 512)))
  , ("boot route excessive depth is canonical uncovered",
      bootCanonicalOnly bootIsUncovered (bootStages (bootNested 513)))
  , ("boot route maximum key reaches header barrier",
      bootStopsAt "header" bootIsFail (bootStages (bootKeyed 64)))
  , ("boot route excessive key is canonical uncovered",
      bootCanonicalOnly bootIsUncovered (bootStages (bootKeyed 65)))
  , ("boot route maximum value string reaches schema barrier",
      bootStopsAt "schema" bootIsFail (bootStages (bootQuoted 65536)))
  , ("boot route excessive value string is canonical uncovered",
      bootCanonicalOnly bootIsUncovered (bootStages (bootQuoted 65537)))
  , ("boot route grouped 200202-node object passes schema to header barrier",
      bootStopsAt "header" bootIsFail (bootStages bootGroupedMidRaw))
  , ("ordinary route uncovers grouped 200202-node object at schema",
      case parseProbeDocument CanonicalBootDocument bootGroupedMidRaw of
        Right doc -> case validateSchema bootObjectSchema doc of
          Uncovered _ -> True
          _ -> False
        Left _ -> False)
  , ("boot schema admits exactly 2097152 grouped nodes",
      fst (validateBootSchemaWithStats bootObjectSchema bootLimitDoc) == Pass)
  , ("boot schema uncovers exactly 2097153 grouped nodes",
      case fst (validateBootSchemaWithStats bootObjectSchema bootLimitPlusOneDoc) of
        Uncovered _ -> True
        _ -> False)
  , ("boot route grouped limit tree passes schema to header barrier",
      bootStopsAt "header" bootIsFail (bootStages bootLimitRaw))
  , ("boot route grouped limit-plus-one tree is canonical uncovered",
      bootCanonicalOnly bootIsUncovered (bootStages bootLimitPlusOneRaw))
  , ("boot route malformed input never evaluates schema",
      bootCanonicalOnly bootIsFail
        (validateBootPipelineStages
          (error "schema evaluated before canonical refusal") "null"))
  , ("boot route decoded document keeps evaluator stats shape",
      case parseProbeDocument CanonicalBootDocument "{\"a\":0}" of
        Right doc ->
          let (verdict, stats) = validateBootSchemaWithStats bootObjectSchema doc
          in verdict == Pass && not (ssFuelExhausted stats)
            && ssTasksDispatched stats == categoryTotal stats
        Left _ -> False)
  ]
  where
    bootArray count = "[" ++ intercalate "," (replicate count "0") ++ "]"
    bootNested count = replicate count '[' ++ "0" ++ replicate count ']'
    bootQuoted count = '"' : replicate count 'x' ++ "\""
    bootKeyed count = "{" ++ bootQuoted count ++ ":0}"
    -- Grouped canonical trees: every inner width stays far inside the
    -- independent boot width bound, so node counts exercise the schema
    -- and document barriers instead of the width barrier.
    bootGroupedDoc :: [Int] -> JVal
    bootGroupedDoc inners =
      JObj [("a", JArr (map (\leaves -> JArr (replicate leaves (JNum 0))) inners)))]
    -- 1 root + 1 outer + 200 inners + 200000 leaves = 200202 nodes;
    -- maximum width 1000, depth 3, about 400KB of canonical text.
    bootGroupedMidDoc = bootGroupedDoc (replicate 200 1000)
    -- 2 + 2095 + (2094*1000 + 1055) = 2097152 nodes exactly.
    bootLimitDoc = bootGroupedDoc (replicate 2094 1000 ++ [1055])
    -- One leaf more than the boot document domain bound.
    bootLimitPlusOneDoc = bootGroupedDoc (replicate 2094 1000 ++ [1056])
    bootGroupedRaw :: [Int] -> String
    bootGroupedRaw inners =
      "{\"a\":[" ++ intercalate "," (map arrayOf inners) ++ "]}"
    bootGroupedMidRaw = bootGroupedRaw (replicate 200 1000)
    bootLimitRaw = bootGroupedRaw (replicate 2094 1000 ++ [1055])
    bootLimitPlusOneRaw = bootGroupedRaw (replicate 2094 1000 ++ [1056])

traceChecks :: [(String, Bool)]
traceChecks =
  [ ("empty trace consumes three tasks", ssFuelConsumed empty == 3 && ssTasksScheduled empty == 3
      && ssTasksDispatched empty == 3 && ssEvalTasks empty == 1 && ssPushTasks empty == 1
      && ssCollectEveryTasks empty == 1 && ssMaxEvalDepth empty == 0)
  , ("false basic counts immediate scheduled prefix", ssFalseBasicEvents falseRef == 1
      && ssFalseBasicTasksScheduled falseRef == 3 && ssFalseBasicRefEvalsScheduled falseRef == 1
      && ssRefEvalsScheduled falseRef == 1 && ssFuelConsumed falseRef == 6)
  , ("oneOf category trace", ssOneOfGroups one == 1 && ssOneOfBranchesScheduled one == 2
      && ssCollectOneTasks one == 1 && ssCollectEveryTasks one == 3
      && ssFuelConsumed one == 10 && ssMaxEvalDepth one == 1)
  , ("allOf category trace", ssAllOfGroups allStats == 1 && ssAllOfBranchesScheduled allStats == 2
      && ssCollectEveryTasks allStats == 4 && ssFuelConsumed allStats == 10)
  , ("negation category trace", ssNegateTasks negated == 1 && ssFuelConsumed negated == 7)
  , ("conditional category trace", ssBranchTasks branched == 1 && ssFuelConsumed branched == 8
      && ssConstOnlyFusedEvents branched == 1)
  , ("schema preparation refusal has no evaluator work", ssPhase unknown == SchemaPreparation
      && ssTasksDispatched unknown == 0 && ssFuelConsumed unknown == 0)
  , ("document bound refusal has no evaluator work", ssPhase nodeBound == DocumentBounds
      && ssTasksDispatched nodeBound == 0 && ssFuelConsumed nodeBound == 0)
  , ("depth error dispatched but did not decrement final task", ssPhase depthBound == SchemaEvaluation
      && ssMaxEvalDepth depthBound == 8193 && ssTasksDispatched depthBound == ssFuelConsumed depthBound + 1
      && not (ssFuelExhausted depthBound))
  , ("fuel exhaustion is exactly unchanged two million", ssFuelConsumed exhausted == 2000000
      && ssTasksDispatched exhausted == 2000000 && ssFuelExhausted exhausted)
  ]
  where
    statsFor name = case [snd (validateSchemaWithStats schema doc)
                        | (label, schema, doc, _) <- controls, label == name] of
      [stats] -> stats
      _ -> error "internal closed test control missing/ambiguous"
    empty = statsFor "empty schema"
    falseRef = statsFor "false basic still schedules reference"
    one = statsFor "oneOf exactly one"
    allStats = statsFor "allOf"
    negated = statsFor "not"
    branched = statsFor "if then"
    unknown = statsFor "unknown schema keyword"
    nodeBound = statsFor "document node bound"
    depthBound = statsFor "evaluation depth bound"
    exhausted = statsFor "unchanged two million evaluation fuel"

categoryTotal :: SchemaStats -> Int
categoryTotal stats = ssEvalTasks stats + ssPushTasks stats + ssCollectEveryTasks stats
  + ssCollectOneTasks stats + ssNegateTasks stats + ssBranchTasks stats

readDoc :: Integer -> FilePath -> IO JVal
readDoc cap path = do
  input <- readBoundedInput cap path >>= require
  require (parseJson (decodedText input))

require :: Show error => Either error value -> IO value
require (Left reason) = hPutStrLn stderr (show reason) >> exitFailure
require (Right value) = pure value
