-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'LowerAddLiteral.lowerAddLiteralWorker'.
--
-- The embedded accept worker mirrors the captured O1 @$wplusOne@
-- binding body field-for-field as embedded in
-- @native-hs/jstg-reader/GateCheck.hs@ (@baseWorker@); the real
-- captured document is NOT visible in this checkout, so no real-file
-- acceptance is claimed here -- the integrator runs that leg at
-- intake (compiles with pinned GHC 9.14 @--make -Wall@, base-only,
-- and runs this check). Accept vectors cover several in-range
-- literals (the value must be carried into @ConstI64@ exactly);
-- every negative must refuse with no emission, and the literal,
-- identity, and shape refusal messages must be pairwise distinct.
-- Exit non-zero on any unexpected verdict.
module Main where

import Data.List (isPrefixOf)
import LowerAddLiteral (int64Max, int64Min, lowerAddLiteralWorker)
import Lowerer (IrNode (..), renderIr)
import Jstg.Json (parseJson)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Minimal worker mirroring the captured O1 @$wplusOne@ binding body
-- (source: @native-hs/jstg-lowerer/LowererCheck.hs@ @baseWorker@;
-- compact JSON, no spaces, so the mutations below match exactly one
-- site each). Place @LIT@ where the literal text goes.
workerWith :: String -> String
workerWith lit =
  "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"ScalarSupport\",\"name\":\"$wplusOne\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}},{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\""
    ++ lit
    ++ "\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"+#\"},\"result_reps\":[\"int\"]},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"int\"],\"update\":\"reentrant\"}}"

-- | First-occurrence substring replacement; Nothing when absent.
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce _ _ [] = Nothing
replaceOnce needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = Just (repl ++ drop (length needle) hay)
  | otherwise = fmap (c :) (replaceOnce needle repl cs)

-- | (label, literal text, expected value) accept vectors.
accepts :: [(String, String, Integer)]
accepts =
  [ ("lit-1", "1", 1)
  , ("lit-0", "0", 0)
  , ("lit-42", "42", 42)
  , ("lit-neg", "-7", -7)
  , ("lit-max", "9223372036854775807", 9223372036854775807)
  , ("lit-min", "-9223372036854775808", -9223372036854775808)
  ]

-- | (label, mutation of the @lit-1@ worker) negatives; each must
-- refuse with no emission.
negatives :: [(String, String -> Maybe String)]
negatives =
  [ ("lit-hi-range", replaceOnce "\"value\":\"1\"" "\"value\":\"9223372036854775808\"")
  , ("lit-lo-range", replaceOnce "\"value\":\"1\"" "\"value\":\"-9223372036854775809\"")
  , ("lit-huge", replaceOnce "\"value\":\"1\"" "\"value\":\"99999999999999999999999\"")
  , ("lit-leading-zero", replaceOnce "\"value\":\"1\"" "\"value\":\"01\"")
  , ("lit-plus", replaceOnce "\"value\":\"1\"" "\"value\":\"+1\"")
  , ("lit-neg-zero", replaceOnce "\"value\":\"1\"" "\"value\":\"-0\"")
  , ("lit-float", replaceOnce "\"value\":\"1\"" "\"value\":\"1.0\"")
  , ("lit-spaces", replaceOnce "\"value\":\"1\"" "\"value\":\" 1\"")
  , ("lit-num-json", replaceOnce "\"value\":\"1\"" "\"value\":1")
  , ("lit-word-type", replaceOnce "\"type\":\"int\"" "\"type\":\"word\"")
  , ("op-minus", replaceOnce "\"name\":\"+#\"" "\"name\":\"-#\"")
  , ("x-plus-x", replaceOnce "{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}" "{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}}")
  , ("wrong-ord", replaceOnce "\"ord\":0" "\"ord\":1")
  , ("decoy-module", replaceOnce "{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}" "{\"entity\":\"binding\",\"module\":\"Evil\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}")
  , ("extra-arg", replaceOnce "],\"e\":\"op\"" "},{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}],\"e\":\"op\"")
  , ("kind-thunk", replaceOnce "\"kind\":\"closure\"" "\"kind\":\"thunk\"")
  , ("update-once", replaceOnce "\"update\":\"reentrant\"" "\"update\":\"single-shot\"")
  , ("free-nonempty", replaceOnce "\"free\":[]" "\"free\":[{}]")
  , ("arg-word", replaceOnce "\"reps\":[\"int\"]" "\"reps\":[\"word\"]")
  ]

lowerText :: String -> Either String [IrNode]
lowerText text =
  case parseJson text of
    Left err -> Left ("unparsable test worker: " ++ err)
    Right val -> lowerAddLiteralWorker val

main :: IO ()
main = do
  rangeFails <- checkBounds
  acceptFails <- fmap sum (mapM checkAccept accepts)
  refuseFails <- fmap sum (mapM checkRefuse negatives)
  distinctFails <- checkDistinct
  let failures = rangeFails + acceptFails + refuseFails + distinctFails
  if failures /= 0
    then do
      hPutStrLn stderr (show failures ++ " add-literal check(s) failed")
      exitFailure
    else putStrLn "LowerAddLiteralCheck: all checks passed"

-- | The exported bounds must be exactly the @int64@ limits the frozen
-- T1 @ConstI64@ vocabulary enforces (see @T1Encoder.renderNode@).
checkBounds :: IO Int
checkBounds =
  if int64Min == -9223372036854775808 && int64Max == 9223372036854775807
    then do
      putStrLn "PASS int64 bounds match frozen T1 ConstI64 range"
      return 0
    else do
      hPutStrLn stderr "FAIL int64 bounds do not match frozen T1 range"
      return 1

checkAccept :: (String, String, Integer) -> IO Int
checkAccept (label, lit, want) =
  let expected = [Param 0, ConstI64 want, PrimAddInt 0 1]
  in case lowerText (workerWith lit) of
    Right nodes
      | nodes == expected -> do
          putStrLn ("PASS accepted with exact IrV0 emission: " ++ label)
          mapM_ (putStrLn . ("  " ++)) (renderIr nodes)
          return 0
      | otherwise -> do
          hPutStrLn stderr ("FAIL wrong emission: " ++ label ++ " " ++ show nodes)
          return 1
    Left why -> do
      hPutStrLn stderr ("FAIL refused: " ++ label ++ " " ++ why)
      return 1

checkRefuse :: (String, String -> Maybe String) -> IO Int
checkRefuse (label, mutate) =
  case mutate (workerWith "1") of
    Nothing -> do
      hPutStrLn stderr ("FAIL negative has no mutation site: " ++ label)
      return 1
    Just text ->
      case lowerText text of
        Left _ -> do
          putStrLn ("PASS negative refused with no emission: " ++ label)
          return 0
        Right nodes -> do
          hPutStrLn stderr ("FAIL negative emitted: " ++ label ++ " " ++ show nodes)
          return 1

-- | The three refusal classes (literal, operand identity, worker
-- shape) must report pairwise distinct messages.
checkDistinct :: IO Int
checkDistinct = do
  let litMsg = refusalOf "lit-hi-range"
      identMsg = refusalOf "wrong-ord"
      shapeMsg = refusalOf "kind-thunk"
  if litMsg /= identMsg && identMsg /= shapeMsg && litMsg /= shapeMsg
    then do
      putStrLn "PASS refusal classes carry distinct messages:"
      putStrLn ("  literal:  " ++ litMsg)
      putStrLn ("  identity: " ++ identMsg)
      putStrLn ("  shape:    " ++ shapeMsg)
      return 0
    else do
      hPutStrLn stderr "FAIL refusal messages are not distinct"
      return 1
  where
    refusalOf label =
      case lookup label negatives of
        Nothing -> "missing negative: " ++ label
        Just mutate ->
          case mutate (workerWith "1") of
            Nothing -> "no mutation site: " ++ label
            Just text ->
              case lowerText text of
                Left why -> why
                Right nodes -> "EMITTED: " ++ show nodes
