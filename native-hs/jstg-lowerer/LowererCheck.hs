-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'Lowerer.lowerPlusOneWorker'.
--
-- The embedded accept worker mirrors the captured O1 @$wplusOne@
-- binding body field-for-field as embedded in
-- @native-hs/jstg-reader/GateCheck.hs@ (@baseWorker@); the real
-- captured document is NOT visible in this checkout, so no real-file
-- acceptance is claimed here -- the integrator runs that leg at
-- intake. Each of the six mutated negatives must refuse with no
-- emission. Exit non-zero on any unexpected verdict.
module Main where

import Data.List (isPrefixOf)
import Lowerer (IrNode (..), lowerPlusOneWorker, renderIr)
import Jstg.Json (parseJson)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Minimal worker mirroring the captured O1 @$wplusOne@ binding body
-- (source: @native-hs/jstg-reader/GateCheck.hs@ @baseWorker@; compact
-- JSON, no spaces, so the negative mutations below match exactly one
-- site each).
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
  , ("lit-2", replaceOnce "\"value\":\"1\"" "\"value\":\"2\"")
  , ("x-plus-x", replaceOnce "{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"1\"}}" "{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}}")
  , ("wrong-ord", replaceOnce "\"ord\":0" "\"ord\":1")
  , ("extra-arg", replaceOnce "],\"e\":\"op\"" "},{\"var\":{\"entity\":\"binding\",\"name\":\"ww\",\"ns\":\"v\",\"ord\":0}],\"e\":\"op\"")
  , ("kind-thunk", replaceOnce "\"kind\":\"closure\"" "\"kind\":\"thunk\"")
  ]

expectedIr :: [IrNode]
expectedIr = [Param 0, ConstI64 1, PrimAddInt 0 1]

lowerText :: String -> Either String [IrNode]
lowerText text =
  case parseJson text of
    Left err -> Left ("unparsable test worker: " ++ err)
    Right val -> lowerPlusOneWorker val

main :: IO ()
main = do
  acceptFails <- checkAccept
  refuseFails <- fmap sum (mapM checkRefuse negatives)
  let failures = acceptFails + refuseFails
  if failures /= 0
    then do
      hPutStrLn stderr (show failures ++ " lowerer check(s) failed")
      exitFailure
    else putStrLn "LowererCheck: all checks passed"

checkAccept :: IO Int
checkAccept =
  case lowerText baseWorker of
    Right nodes
      | nodes == expectedIr -> do
          putStrLn "PASS embedded-worker accepted with exact IrV0 emission:"
          mapM_ (putStrLn . ("  " ++)) (renderIr nodes)
          return 0
      | otherwise -> do
          hPutStrLn stderr ("FAIL embedded-worker wrong emission: " ++ show nodes)
          return 1
    Left why -> do
      hPutStrLn stderr ("FAIL embedded-worker refused: " ++ why)
      return 1

checkRefuse :: (String, String -> Maybe String) -> IO Int
checkRefuse (label, mutate) =
  case mutate baseWorker of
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
