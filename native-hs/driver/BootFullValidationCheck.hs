-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Regression for the additive private boot-domain validation entry point.
-- Synthetic schemas/documents exercise barrier wiring, not the bound real
-- JSTG schema, corpus admission, UTF-8/byte IO, heap fit or a compiled program.
-- Strict UTF-8 and a separate 16 MiB byte cap remain caller prerequisites.
-- The frozen boot API is supplied by shared integration; no validator is
-- copied here. Compilation and all controls remain UNRUN until admitted.
module Main (main) where

import Data.List (intercalate)
import FullValidation (validateBootPipelineStages, validatePipelineStages)
import Jstg.Json (JVal (..))
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Validate (Verdict (..))

type Stages = [(String, Verdict)]

-- SchemaValidate's supported schema dialect requires an explicit $defs.
-- Deliberately simple: semantic mutants are not asserted to satisfy the
-- actual protected JSTG schema, and no synthetic pass qualifies real input.
objectSchema :: JVal
objectSchema = JObj [("$defs", JObj []), ("type", JStr "object")]

stageNames :: [String]
stageNames = ["canonical", "parse", "schema", "header", "features",
              "externals", "metadata", "literals", "tables", "composed"]

isFail, isUncovered :: Verdict -> Bool
isFail (Fail _) = True
isFail _ = False
isUncovered (Uncovered _) = True
isUncovered _ = False

canonicalOnly :: (Verdict -> Bool) -> Stages -> Bool
canonicalOnly predicate [("canonical", verdict)] = predicate verdict
canonicalOnly _ _ = False

-- Independently require the full expected pass prefix, exactly one refusal,
-- and the unchanged literal barred tail. No stage after the refusal appears.
stopsAt :: String -> (Verdict -> Bool) -> Stages -> Bool
stopsAt target predicate stages =
  let prefix = takeWhile (/= target) stageNames
  in case splitAt (length prefix) stages of
    (before, [(name, verdict), ("barred", Uncovered reason)]) ->
      before == [(stage, Pass) | stage <- prefix] && name == target
        && predicate verdict && reason == "later stages not evaluated past refusal"
    _ -> False

boot, small :: String -> Stages
boot = validateBootPipelineStages objectSchema
small = validatePipelineStages objectSchema

document :: String -> String -> String -> String -> String -> String
document bindings constructors externals producerDoc required =
  "{\"bindings\":" ++ bindings ++ ",\"constructors\":" ++ constructors
  ++ ",\"externals\":" ++ externals ++ ",\"format\":\"jstg\""
  ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
  ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
  ++ ",\"producer\":" ++ producerDoc
  ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
  ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
  ++ ",\"requires\":" ++ required ++ ",\"tycons\":[],\"version\":\"2.2-draft\"}"

producer, emptyDocument :: String
producer = "{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
emptyDocument = document "[]" "[]" "[]" producer "[]"

closure :: String -> String
closure body = "[{\"binds\":[{\"binder\":{\"exported\":true,\"id\":{"
  ++ "\"entity\":\"binding\",\"module\":\"M\",\"name\":\"f\",\"ns\":\"v\",\"unit\":\"main\"},"
  ++ "\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":" ++ body
  ++ ",\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],"
  ++ "\"kind\":\"bind\",\"rec\":false}]"

-- These mutants target eight independently specified barrier positions.
-- Each raw document is canonical; objectSchema intentionally leaves the
-- selected semantic issue to the named existing validator.
barrierCases :: [(String, String)]
barrierCases =
  [ ("schema", "[]")
  , ("header", "{}")
  , ("features", document "[]" "[]" "[]" producer "[\"ffi\"]")
  , ("externals", document "[]" "[]"
      "[{\"arity\":0,\"details\":\"vanilla\",\"id\":{\"entity\":\"binding\",\"module\":\"Other\",\"name\":\"unused\",\"ns\":\"v\",\"unit\":\"other\"},\"lf\":\"function\"}]"
      producer "[]")
  , ("metadata", document (closure
      "{\"args\":[{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"0\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"tagToEnum#\"},\"result_reps\":[\"lifted\"]}")
      "[]" "[]" producer "[]")
  , ("literals", document (closure
      "{\"e\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int8\",\"value\":\"128\"}}")
      "[]" "[]" producer "[]")
  , ("tables", document "[]"
      "[{\"field_reps\":[],\"id\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\",\"ns\":\"d\",\"unit\":\"main\"},\"rep_arity\":0,\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":\"M\",\"name\":\"T\",\"ns\":\"t\",\"unit\":\"main\"}}]"
      "[]" producer "[]")
  , ("composed", document "[]" "[]" "[]"
      "{\"frontend\":0,\"ghc\":\"9.14\"}" "[]")
  ]

array :: Int -> String
array count = "[" ++ intercalate "," (replicate count "0") ++ "]"

nested :: Int -> String
nested count = replicate count '[' ++ "0" ++ replicate count ']'

quoted :: Int -> String
quoted count = '"' : replicate count 'x' ++ "\""

keyed :: Int -> String
keyed count = "{" ++ quoted count ++ ":0}"

checks :: [(String, Bool)]
checks =
  [ ("synthetic empty document visits all ten stages", boot emptyDocument ==
      [(name, Pass) | name <- stageNames])
  , ("small-domain positive behavior remains identical", small emptyDocument == boot emptyDocument)
  , ("unsupported schema is uncovered and bars header", stopsAt "schema" isUncovered
      (validateBootPipelineStages (JObj []) emptyDocument))
  , ("schema refusal parity on supported synthetic schema", small "[]" == boot "[]")
  , ("old width 2049 remains inside its actual comma-count domain",
      stopsAt "schema" isFail (small (array 2049)))
  , ("boot width 2049 reaches schema refusal", stopsAt "schema" isFail (boot (array 2049)))
  , ("old width 2050 is still canonical uncovered", canonicalOnly isUncovered (small (array 2050)))
  , ("boot width 2050 reaches schema refusal", stopsAt "schema" isFail (boot (array 2050)))
  , ("old depth 257 is still canonical uncovered", canonicalOnly isUncovered (small (nested 257)))
  , ("boot depth 257 reaches schema refusal", stopsAt "schema" isFail (boot (nested 257)))
  , ("boot maximum width reaches the unchanged schema barrier",
      stopsAt "schema" isFail (boot (array 32768)))
  , ("boot excessive width is canonical uncovered",
      canonicalOnly isUncovered (boot (array 32769)))
  , ("boot maximum depth reaches the unchanged schema barrier",
      stopsAt "schema" isFail (boot (nested 512)))
  , ("boot excessive depth is canonical uncovered",
      canonicalOnly isUncovered (boot (nested 513)))
  , ("boot maximum value string reaches schema refusal",
      stopsAt "schema" isFail (boot (quoted 65536)))
  , ("boot excessive value string is canonical uncovered",
      canonicalOnly isUncovered (boot (quoted 65537)))
  , ("boot maximum key reaches header refusal", stopsAt "header" isFail (boot (keyed 64)))
  , ("boot excessive key is canonical uncovered", canonicalOnly isUncovered (boot (keyed 65)))
  , ("malformed canonical input never evaluates schema", canonicalOnly isFail
      (validateBootPipelineStages (error "schema evaluated before canonical refusal") "null"))
  ]
  ++ [("boot canonical malformed refusal " ++ label, canonicalOnly isFail (boot raw))
     | (label, raw) <- [("unterminated", "["), ("trailing-comma", "[0,]"),
         ("null", "null"), ("leading-whitespace", " {}"), ("trailing-LF", "{}\n"),
         ("key-order", "{\"b\":0,\"a\":0}"), ("duplicate", "{\"a\":0,\"a\":0}"),
         ("noncanonical-escape", "\"\\n\""), ("leading-zero", "01"),
         ("negative", "-1"), ("natural-overflow", "2147483648")]]
  ++ [("first failure at " ++ target ++ " with exact barred tail", stopsAt target isFail (boot raw))
     | (target, raw) <- barrierCases]
  ++ [("small/boot same semantic barriers at " ++ target, small raw == boot raw)
     | (target, raw) <- barrierCases]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("Boot full validation barriers: " ++ show (length checks) ++ " controls passed")
    else exitFailure
