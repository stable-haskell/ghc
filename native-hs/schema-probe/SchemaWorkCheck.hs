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
          checks = inline ++ physical ++ actual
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
