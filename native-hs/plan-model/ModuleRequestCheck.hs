-- SPDX-License-Identifier: Apache-2.0
-- | Focused checks for the finished-module request contract: canonical
-- bytes, strict parse/decode round-trips, structural validation and
-- every refusal shape. No fixture or JVM execution.
module Main (main) where

import Control.Monad (unless)
import Data.List (isPrefixOf)
import ModuleRequest
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , WorkerIdent (..)
  , exactReserved
  , planGate
  )

main :: IO ()
main = do
  goldenEmptyBytes
  envelopeRoundTrip
  positiveValidation
  refusalRows
  putStrLn "ModuleRequestCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

testWorker :: WorkerIdent
testWorker = WorkerIdent "test-unit" "hs/mymod/Main" "main" "v"

testHashes :: (String, String)
testHashes = (replicate 64 'a', replicate 64 'b')

-- | Minimal flow-valid plan: entry label with the reserved slots
-- initialized, one int constant, terminal return.
miniPlan :: Plan
miniPlan =
  Plan testWorker (MethodRef "hs/mymod/Main" "b0") docHash srcHash
    exactReserved [] [OLabel "b0" [0, 1], OLdcInt 0, OIReturn]
    (Admission testWorker docHash srcHash planGate)
  where
    (docHash, srcHash) = testHashes

miniBinding :: ModuleBinding
miniBinding = ModuleBinding testWorker BFunction miniPlan

miniRequest :: ModuleRequest
miniRequest =
  ModuleRequest "test-unit" "hs/mymod/Main" testWorker docHash srcHash
    ["hs/base/Prelude"] [] [] [] [] [miniBinding] []
  where
    (docHash, srcHash) = testHashes

-- | The empty request has exactly these canonical bytes: every key in
-- sorted order, no whitespace. Entry resolution is a validation
-- refusal, not a decode failure.
goldenEmptyBytes :: IO ()
goldenEmptyBytes = do
  let (docHash, srcHash) = testHashes
      req = ModuleRequest "test-unit" "hs/mymod/Main" testWorker docHash srcHash
        [] [] [] [] [] [] []
      want =
        "{\"bindings\":[],\"cafs\":[],\"constructors\":[],\"coverage\":\"full\""
          ++ ",\"doc_sha256\":\"" ++ docHash ++ "\""
          ++ ",\"entry\":{\"module\":\"hs/mymod/Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"test-unit\"}"
          ++ ",\"imports\":[],\"link_refs\":[],\"literals\":[],\"module\":\"hs/mymod/Main\""
          ++ ",\"module_schema\":1,\"profile\":\"mplan-module-v1\""
          ++ ",\"source_sha256\":\"" ++ srcHash ++ "\""
          ++ ",\"statics\":[],\"unit\":\"test-unit\"}"
  assert "empty request golden bytes" (encodeModuleRequest req == want)
  case parseModuleRequest want of
    Left why -> ioError (userError ("golden request refused: " ++ why))
    Right back -> do
      assert "golden request round-trips" (back == req)
      assert "golden request fails entry validation"
        (validateModuleRequest back == Left "request.entry does not resolve to a binding or CAF worker")

envelopeRoundTrip :: IO ()
envelopeRoundTrip = do
  let text = encodeModuleRequest miniRequest
  case parseModuleRequest text of
    Left why -> ioError (userError ("mini request refused: " ++ why))
    Right back -> do
      assert "mini request round-trips" (back == miniRequest)
      assert "mini request re-encodes byte-identically" (encodeModuleRequest back == text)

positiveValidation :: IO ()
positiveValidation = do
  assert "mini request validates"
    (validateModuleRequest miniRequest == Right ())

refusalRows :: IO ()
refusalRows = do
  let text = encodeModuleRequest miniRequest
  assert "bad schema refuses" (isLeft (parseModuleRequest (swap "\"module_schema\":1" "\"module_schema\":2" text)))
  assert "bad profile refuses" (isLeft (parseModuleRequest (swap "mplan-module-v1" "mplan-module-v2" text)))
  assert "bad coverage refuses" (isLeft (parseModuleRequest (swap "\"coverage\":\"full\"" "\"coverage\":\"partial\"" text)))
  assert "extra key refuses" (isLeft (parseModuleRequest (swap "\"profile\":" "\"zzz\":1,\"profile\":" text)))
  assert "missing key refuses" (isLeft (parseModuleRequest (swap ",\"coverage\":\"full\"" "" text)))
  assert "duplicated key refuses"
    (isLeft (parseModuleRequest ("{\"coverage\":\"full\",\"coverage\":\"full\",\"bindings\":[],\"cafs\":[],\"constructors\":[],\"doc_sha256\":\"" ++ replicate 64 'a' ++ "\",\"entry\":{\"module\":\"m\",\"name\":\"n\",\"ns\":\"v\",\"unit\":\"u\"},\"imports\":[],\"link_refs\":[],\"literals\":[],\"module\":\"m\",\"module_schema\":1,\"profile\":\"mplan-module-v1\",\"source_sha256\":\"" ++ replicate 64 'b' ++ "\",\"statics\":[],\"unit\":\"u\"}")))
  assert "unknown kind refuses" (isLeft (parseModuleRequest (swap "\"function\"" "\"worker\"" text)))
  assert "unknown literal kind refuses"
    (isLeft (parseModuleRequest (swap "\"literals\":[]" "\"literals\":[{\"kind\":\"nope\",\"value\":\"x\"}]" text)))
  assert "empty literal value refuses"
    (isLeft (parseModuleRequest (swap "\"literals\":[]" "\"literals\":[{\"kind\":\"string\",\"value\":\"\"}]" text)))
  assert "negative tag refuses"
    (isLeft
      (parseModuleRequest
        (swap "\"constructors\":[]" "\"constructors\":[{\"arity\":0,\"layout\":{\"form\":\"fields\",\"reps\":[]},\"module\":\"m\",\"name\":\"C\",\"tag\":-1,\"unit\":\"u\"}]" text)
        >>= \req -> validateModuleRequest req >> pure req))
  assert "unknown layout form refuses"
    (isLeft (parseModuleRequest (swap "\"constructors\":[]" "\"constructors\":[{\"arity\":0,\"layout\":{\"form\":\"weird\"},\"module\":\"m\",\"name\":\"C\",\"tag\":0,\"unit\":\"u\"}]" text)))
  assert "duplicate workers refuse"
    (isLeft (validateModuleRequest (miniRequest {mrBindings = [miniBinding, miniBinding]})))
  assert "entry outside bindings refuses"
    (validateModuleRequest (miniRequest {mrEntry = WorkerIdent "test-unit" "hs/mymod/Main" "other" "v"})
      == Left "request.entry does not resolve to a binding or CAF worker")
  assert "bad embedded gate propagates"
    (validateModuleRequest (miniRequest {mrBindings = [miniBinding {mbPlan = miniPlan {pAdmission = (pAdmission miniPlan) {aGate = "nope"}}}]})
      == Left "admission.gate is not native-plan-v1, native-plan-v1.1, native-plan-v1.2, native-plan-v1.3, native-plan-v1.4, native-plan-v1.5, or native-plan-v1.6")
-- | Single textual substitution; the test inputs are fixed strings, so
-- a missing needle is a test bug, not a refusal case.
swap :: String -> String -> String -> String
swap _ _ [] = []
swap needle replacement hay@(c : cs)
  | needle `isPrefixOf` hay = replacement ++ drop (length needle) hay
  | otherwise = c : swap needle replacement cs
