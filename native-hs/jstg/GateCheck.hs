-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'Jstg.Gate.requirePlusOneWorker'.
--
-- Usage: @GateCheck REAL-O1-SCALAR-DOC@: gates the @$wplusOne@ binding
-- found in the real captured document (must accept), then gates
-- embedded mutated workers (each must refuse). Exit non-zero on any
-- unexpected verdict. The embedded base worker mirrors the captured O1
-- body field-for-field; the real file remains the acceptance anchor
-- and is never modified here.
module Main (main) where

import Jstg.Gate (requirePlusOneWorker)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError)
import Data.List (isPrefixOf, isInfixOf)
import T1Encoder (selectTopWorker)

-- | Minimal worker mirroring the captured O1 @$wplusOne@ binding body
-- (compact JSON, no spaces, so the negative mutations below match
-- exactly one site each).
baseWorker :: String
baseWorker =
  "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}},{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"+#\"},\"result_reps\":[\"int\"]},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"int\"],\"update\":\"reentrant\"}}"

-- | First-occurrence substring replacement; Nothing when absent.
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce _ _ [] = Nothing
replaceOnce needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = Just (repl ++ drop (length needle) hay)
  | otherwise = fmap (c :) (replaceOnce needle repl cs)

negatives :: [(String, String -> Maybe String)]
negatives =
  [ ("op-minus", replaceOnce "\"name\":\"+#\"" "\"name\":\"-#\"")
  , ("wrong-literal", replaceOnce "\"value\":\"1\"" "\"value\":\"2\"")
  , ("x-plus-x", replaceOnce "{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}" "{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}}")
  , ("wrong-ref-ord", replaceOnce "\"ord\":0" "\"ord\":1")
  , ("extra-body-arg", replaceOnce "],\"e\":\"op\"" "},{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}],\"e\":\"op\"")
  , ("result-word", replaceOnce "\"result_reps\":[\"int\"]" "\"result_reps\":[\"word\"]")
  , ("kind-thunk", replaceOnce "\"kind\":\"closure\"" "\"kind\":\"thunk\"")
  , ("missing-free", replaceOnce ",\"free\":[]" "")
  , ("missing-type-reps", replaceOnce ",\"type_reps\":[\"int\"]" "")
  , ("operand-other-module", replaceOnce "{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}}" "{\"var\":{\"entity\":\"binding\",\"module\":\"Decoy\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}}")
  , ("update-single-shot", replaceOnce "\"update\":\"reentrant\"" "\"update\":\"single-shot\"")
  , ("update-updatable", replaceOnce "\"update\":\"reentrant\"" "\"update\":\"updatable\"")
  ]

gateText :: String -> Either String ()
gateText text =
  case parseJson text of
    Left err -> Left ("unparsable test worker: " ++ err)
    Right val -> requirePlusOneWorker val

-- | Find the @$wplusOne@ binding value inside a parsed document.
findWorker :: JVal -> Maybe JVal
findWorker = go
  where
    go (JObj kvs) =
      case (lookup "binder" kvs, lookup "rhs" kvs) of
        (Just (JObj bkvs), Just _) ->
          case lookup "id" bkvs of
            Just (JObj ikvs) ->
              case lookup "name" ikvs of
                Just (JStr "$wplusOne") -> Just (JObj kvs)
                _ -> descend
            _ -> descend
        _ -> descend
      where descend = firstJust (map (go . snd) kvs)
    go (JArr vs) = firstJust (map go vs)
    go _ = Nothing
    firstJust [] = Nothing
    firstJust (Just v : _) = Just v
    firstJust (Nothing : rest) = firstJust rest

main :: IO ()
main = do
  args <- getArgs
  docPath <- case args of
    [p] -> return p
    _ -> do
      hPutStrLn stderr "usage: GateCheck REAL-O1-SCALAR-DOC"
      exitFailure
  content <- catchIOError (readFile docPath)
    (\e -> do
      hPutStrLn stderr ("cannot read real doc: " ++ show e)
      exitFailure)
  realVal <- case parseJson content of
    Left err -> do
      hPutStrLn stderr ("real doc unparsable: " ++ err)
      exitFailure
    Right val -> return val
  realWorker <- case findWorker realVal of
    Nothing -> do
      hPutStrLn stderr "real doc has no $wplusOne binding"
      exitFailure
    Just worker -> return worker
  selFails <- checkSelectAll
  failures <- fmap sum (sequence
    (checkAccept realWorker : map checkRefuse negatives))
  let failures' = failures + selFails
  if failures' /= 0
    then do
      hPutStrLn stderr (show failures' ++ " gate check(s) failed")
      exitFailure
    else putStrLn "GateCheck: all checks passed"

checkAccept :: JVal -> IO Int
checkAccept worker =
  case requirePlusOneWorker worker of
    Right () -> do
      putStrLn "PASS real-O1-worker accepted"
      return 0
    Left why -> do
      hPutStrLn stderr ("FAIL real-O1-worker refused: " ++ why)
      return 1

checkRefuse :: (String, String -> Maybe String) -> IO Int
checkRefuse (label, mutate) =
  case mutate baseWorker of
    Nothing -> do
      hPutStrLn stderr ("FAIL negative has no mutation site: " ++ label)
      return 1
    Just text ->
      case gateText text of
        Left _ -> do
          putStrLn ("PASS negative refused: " ++ label)
          return 0
        Right () -> do
          hPutStrLn stderr ("FAIL negative accepted: " ++ label)
          return 1

-- | Embedded documents for the 'selectTopWorker' production selector.
-- Wanted identity is unit @main@, module @ScalarSupport@, name
-- @$wplusOne@, ns @v@.
selGood :: String
selGood =
  "{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{\"kind\":\"closure\"}}"

selOtherModule :: String
selOtherModule =
  "{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"Other\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{\"kind\":\"closure\"}}"

selDupSecond :: String
selDupSecond =
  "{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{\"kind\":\"closure\",\"note\":2}}"

selNested :: String
selNested =
  "{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{\"kind\":\"closure\",\"body\":{\"args\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{\"kind\":\"thunk\"}}]}}}"

selSingle, selNestedDoc, selModuleDecoy, selGroup, selDup, selMissing :: String
selSingle = "{\"bindings\":[" ++ selGood ++ "]}"
selNestedDoc = "{\"bindings\":[" ++ selNested ++ "]}"
selModuleDecoy = "{\"bindings\":[" ++ selOtherModule ++ "," ++ selGood ++ "]}"
selGroup = "{\"bindings\":[{\"kind\":\"bind\",\"binds\":[" ++ selGood ++ "]}]}"
selDup = "{\"bindings\":[" ++ selGood ++ "," ++ selDupSecond ++ "]}"
selMissing = "{\"bindings\":[" ++ selOtherModule ++ "]}"

runSelect :: String -> Either String JVal
runSelect text =
  case parseJson text of
    Left err -> Left ("unparsable selector doc: " ++ err)
    Right doc -> selectTopWorker "main" "ScalarSupport" "$wplusOne" "v" doc

checkSelectAll :: IO Int
checkSelectAll =
  fmap sum (sequence
    [ checkSelectAccept "select-top-ok" selSingle
    , checkSelectAccept "select-nested-decoy-ignored" selNestedDoc
    , checkSelectAccept "select-module-decoy" selModuleDecoy
    , checkSelectAccept "select-bind-group" selGroup
    , checkSelectRefuse "select-duplicate-ambiguous" selDup "ambiguous"
    , checkSelectRefuse "select-missing" selMissing "no binding"
    ])

checkSelectAccept :: String -> String -> IO Int
checkSelectAccept label text =
  case runSelect text of
    Right _ -> do
      putStrLn ("PASS selector accepted: " ++ label)
      return 0
    Left why -> do
      hPutStrLn stderr ("FAIL selector refused: " ++ label ++ ": " ++ why)
      return 1

checkSelectRefuse :: String -> String -> String -> IO Int
checkSelectRefuse label text wantFrag =
  case runSelect text of
    Left why
      | wantFrag `isInfixOf` why -> do
          putStrLn ("PASS selector refused: " ++ label)
          return 0
      | otherwise -> do
          hPutStrLn stderr ("FAIL selector wrong refusal: " ++ label ++ ": " ++ why)
          return 1
    Right _ -> do
      hPutStrLn stderr ("FAIL selector accepted: " ++ label)
      return 1
