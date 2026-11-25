-- SPDX-License-Identifier: Apache-2.0
-- | Focused checks for the finished-module request contract: canonical
-- bytes, strict parse/decode round-trips, structural validation and
-- every refusal shape. No fixture or JVM execution.
module Main (main) where

import Control.Monad (unless)
import Data.List (isPrefixOf)
import FinishedMethod (InfoKind (..))
import qualified LinkMetadata as LM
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
  goldenAddrBytes
  envelopeRoundTrip
  positiveValidation
  emptyLiteralValid
  staticPositive
  refusalRows
  bodyAltPositive
  bodyAltNegative
  wmainDriverAgreement
  putStrLn "ModuleRequestCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

testIdent :: LM.Identity
testIdent = LM.Identity "binding" "test-unit" "hs/mymod/Main" "main" "v" (Just 0) Nothing

testHashes :: (String, String)
testHashes = (replicate 64 'a', replicate 64 'b')

-- | Minimal flow-valid plan: entry label with the reserved slots
-- initialized, one int constant, terminal return.
miniPlan :: Plan
miniPlan =
  Plan testWorker (MethodRef "hs/mymod/Main" "b0") docHash srcHash
    exactReserved [] [OLabel "b0" [0, 1], OLdcInt 2, OIReturn]
    (Admission testWorker docHash srcHash planGate)
  where
    testWorker = WorkerIdent "test-unit" "hs/mymod/Main" "main" "v"
    (docHash, srcHash) = testHashes

miniInfo :: BodyInfo
miniInfo = BodyInfo "b0.info" [] [] Nothing

miniFuncBinding :: ModuleBinding
miniFuncBinding =
  ModuleBinding testIdent LM.KindFunction (Just 1) (Just 0) (Just [])
    (Just ["I"]) Nothing Nothing [] (Just miniPlan) (Just miniInfo)

otherWorker :: WorkerIdent
otherWorker = WorkerIdent "test-unit" "hs/mymod/Main" "other" "v"

otherIdent :: LM.Identity
otherIdent = LM.Identity "binding" "test-unit" "hs/mymod/Main" "other" "v" (Just 1) Nothing

-- | Same method name, different worker: isolates the method
-- uniqueness rule from the identity agreement rule.
otherBinding :: ModuleBinding
otherBinding =
  ModuleBinding otherIdent LM.KindFunction (Just 2) (Just 0) (Just [])
    (Just ["I"]) Nothing Nothing [] (Just otherPlan) (Just miniInfo)
  where
    otherPlan = miniPlan
      { pWorker = otherWorker
      , pAdmission = (pAdmission miniPlan) {aWorker = otherWorker}
      }

miniRequest :: ModuleRequest
miniRequest = ModuleRequest
  { mrUnit = "test-unit"
  , mrModule = "hs/mymod/Main"
  , mrDocHash = docHash
  , mrSrcHash = srcHash
  , mrBlockEntries = [testIdent]
  , mrProgramEntry = Just (ProgramEntry testIdent "hs/mymod/Main")
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [miniFuncBinding]
  , mrInventory = [testIdent]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    (docHash, srcHash) = testHashes

-- | The address-only request has exactly these canonical bytes: every
-- key sorted, no whitespace, optional program entry omitted. Entry
-- resolution holds, so validation passes with no plans at all.
goldenAddrBytes :: IO ()
goldenAddrBytes = do
  let (docHash, srcHash) = testHashes
      identJson = "{\"entity\":\"binding\",\"module\":\"hs/mymod/Main\",\"name\":\"main\",\"ns\":\"v\",\"ord\":0,\"unit\":\"test-unit\"}"
      addrBinding =
        "{\"bytes\":\"00\",\"id\":" ++ identJson ++ ",\"kind\":\"addr\",\"refs\":[]}"
      req = ModuleRequest "test-unit" "hs/mymod/Main" docHash srcHash
        [testIdent] Nothing [] [] [] [] []
        [ ModuleBinding testIdent LM.KindAddr Nothing Nothing Nothing
            Nothing (Just "00") Nothing [] Nothing Nothing
        ]
        [testIdent] [] [] []
      want =
        "{\"bindings\":[" ++ addrBinding ++ "]"
          ++ ",\"block_entries\":[" ++ identJson ++ "]"
          ++ ",\"body_alts\":[]"
          ++ ",\"constructors\":[],\"coverage\":\"full\""
          ++ ",\"doc_sha256\":\"" ++ docHash ++ "\""
          ++ ",\"imports\":[],\"inventory\":[" ++ identJson ++ "]"
          ++ ",\"literals\":[],\"module\":\"hs/mymod/Main\""
          ++ ",\"module_schema\":3,\"profile\":\"mplan-module-v2\""
          ++ ",\"refused_bindings\":[],\"refused_refs\":[]"
          ++ ",\"source_sha256\":\"" ++ srcHash ++ "\""
          ++ ",\"static_defs\":[],\"statics\":[],\"unit\":\"test-unit\"}"
  assert "addr request golden bytes" (encodeModuleRequest req == want)
  case parseModuleRequest want of
    Left why -> ioError (userError ("golden request refused: " ++ why))
    Right back -> do
      assert "golden request round-trips" (back == req)
      assert "golden addr request validates" (validateModuleRequest back == Right ())

envelopeRoundTrip :: IO ()
envelopeRoundTrip = do
  let text = encodeModuleRequest miniRequest
  case parseModuleRequest text of
    Left why -> ioError (userError ("mini request refused: " ++ why))
    Right back -> do
      assert "mini request round-trips" (back == miniRequest)
      assert "mini request re-encodes byte-identically" (encodeModuleRequest back == text)

positiveValidation :: IO ()
positiveValidation =
  assert "mini request validates" (validateModuleRequest miniRequest == Right ())

-- | An empty string literal is valid and validates.
emptyLiteralValid :: IO ()
emptyLiteralValid =
  assert "empty string literal validates"
    (validateModuleRequest (miniRequest {mrLiterals = [LiteralEntry "l0" "string" ""]})
      == Right ())

-- | A plan-less Function binding with a matching body alternative
-- round-trips and validates: the alternative carries the placement
-- facts the scalar plan would have embedded, and the request agrees
-- on both.
bodyAltPositive :: IO ()
bodyAltPositive = do
  let text = encodeModuleRequest altRequest
  case parseModuleRequest text of
    Left why -> ioError (userError ("alt request refused: " ++ why))
    Right back -> do
      assert "alt request round-trips" (back == altRequest)
      assert "alt request validates" (validateModuleRequest back == Right ())
  where
    altRequest = miniRequest {mrBindings = [altBinding], mrBodyAlts = [altFixture]}

altFixture :: RefBodyAlt
altFixture = RefBodyAlt testIdent 7 Function 1 7 [] [] ["void"] ["lifted"]

altBinding :: ModuleBinding
altBinding =
  ModuleBinding testIdent LM.KindFunction (Just 7) (Just 1) (Just ["void"])
    (Just ["lifted"]) Nothing Nothing [] Nothing (Just (BodyInfo "b7.info" ["void"] [] Nothing))

-- | A forged alternative and a double carrier both refuse, and the
-- old plan-less gap still refuses: the alternative track never
-- weakens the planned-binding gate.
bodyAltNegative :: IO ()
bodyAltNegative = do
  let base = miniRequest {mrBindings = [altBinding]}
  assert "wrong alt label refuses"
    (isLeft (validateModuleRequest (base {mrBodyAlts = [altFixture {rbaLabel = 8}]})))
  assert "wrong alt arity refuses"
    (isLeft (validateModuleRequest (base {mrBodyAlts = [altFixture {rbaArity = 2}]})))
  assert "return-point alt kind refuses"
    (isLeft (validateModuleRequest (base {mrBodyAlts = [altFixture {rbaKind = ReturnPoint}]})))
  assert "double carrier refuses"
    (isLeft (validateModuleRequest
      (base {mrBindings = [altBinding {mbBody = Just miniPlan}], mrBodyAlts = [altFixture]})))
  assert "plan-less binding without alt refuses"
    (isLeft (validateModuleRequest base))
  assert "divergent alt refs refuse"
    (isLeft (validateModuleRequest (base {mrBodyAlts = [altFixture {rbaRefs = [testIdent]}]})))
  assert "divergent alt captures refuse"
    (isLeft (validateModuleRequest (base {mrBodyAlts = [altFixture {rbaCaptures = [testIdent]}]})))
  assert "divergent alt formal spells refuse"
    (isLeft (validateModuleRequest
      (base { mrBindings = [altBinding {mbInfo = Just (BodyInfo "b7.info" ["addr"] [] Nothing)}]
            , mrBodyAlts = [altFixture]})))

-- | The $wmain driver shape files its source-proven worker refs in
-- both the binding row and the body alternative: exact agreement
-- (same workers, same order) validates, while each single-sided
-- mutation — the binding row dropping a worker, the alternative
-- adding a foreign ref, or the alternative swapping worker order —
-- refuses at the agreement gate.
wmainDriverAgreement :: IO ()
wmainDriverAgreement = do
  assert "wmain driver agreement validates"
    (validateModuleRequest wmainDriverRequest == Right ())
  assert "wmain driver binding dropping a worker refuses"
    (isLeft (validateModuleRequest (wmainDriverRequest
      { mrBindings =
          [ wmainDriverBinding {mbRefs = [wmainWorkerA]}
          , workerABinding
          , workerBBinding
          ]
      })))
  assert "wmain driver alt adding a foreign ref refuses"
    (isLeft (validateModuleRequest (wmainDriverRequest
      { mrBodyAlts =
          [wmainDriverAlt {rbaRefs = [wmainWorkerA, wmainWorkerB, otherIdent]}]
      })))
  assert "wmain driver alt swapping worker order refuses"
    (isLeft (validateModuleRequest (wmainDriverRequest
      { mrBodyAlts =
          [wmainDriverAlt {rbaRefs = [wmainWorkerB, wmainWorkerA]}]
      })))

wmainWorkerA :: LM.Identity
wmainWorkerA =
  LM.Identity "binding" "test-unit" "hs/mymod/Main" "wA" "v" (Just 11) Nothing

wmainWorkerB :: LM.Identity
wmainWorkerB =
  LM.Identity "binding" "test-unit" "hs/mymod/Main" "wB" "v" (Just 12) Nothing

wmainWorkerPlan :: WorkerIdent -> String -> Plan
wmainWorkerPlan worker method =
  Plan worker (MethodRef "hs/mymod/Main" method) docHash srcHash
    exactReserved [] [OLabel method [0, 1], OLdcInt 2, OIReturn]
    (Admission worker docHash srcHash planGate)
  where
    (docHash, srcHash) = testHashes

workerABinding :: ModuleBinding
workerABinding =
  ModuleBinding wmainWorkerA LM.KindFunction (Just 10) (Just 0) (Just [])
    (Just ["I"]) Nothing Nothing [] (Just (wmainWorkerPlan workerA "b10"))
    (Just (BodyInfo "b10.info" [] [] Nothing))
  where
    workerA = WorkerIdent "test-unit" "hs/mymod/Main" "wA" "v"

workerBBinding :: ModuleBinding
workerBBinding =
  ModuleBinding wmainWorkerB LM.KindFunction (Just 11) (Just 0) (Just [])
    (Just ["I"]) Nothing Nothing [] (Just (wmainWorkerPlan workerB "b11"))
    (Just (BodyInfo "b11.info" [] [] Nothing))
  where
    workerB = WorkerIdent "test-unit" "hs/mymod/Main" "wB" "v"

wmainDriverBinding :: ModuleBinding
wmainDriverBinding =
  ModuleBinding testIdent LM.KindFunction (Just 7) (Just 1) (Just ["void"])
    (Just ["lifted"]) Nothing Nothing [wmainWorkerA, wmainWorkerB] Nothing
    (Just (BodyInfo "b7.info" ["void"] [] Nothing))

wmainDriverAlt :: RefBodyAlt
wmainDriverAlt =
  RefBodyAlt testIdent 7 Function 1 7 [wmainWorkerA, wmainWorkerB] [] ["void"] ["lifted"]

wmainDriverRequest :: ModuleRequest
wmainDriverRequest = miniRequest
  { mrBindings = [wmainDriverBinding, workerABinding, workerBBinding]
  , mrBlockEntries = [testIdent]
  , mrInventory = [testIdent, wmainWorkerA, wmainWorkerB]
  , mrBodyAlts = [wmainDriverAlt]
  }

refusalRows :: IO ()
refusalRows = do
  let text = encodeModuleRequest miniRequest
  assert "bad schema refuses" (isLeft (parseModuleRequest (swap "\"module_schema\":3" "\"module_schema\":9" text)))
  assert "bad profile refuses" (isLeft (parseModuleRequest (swap "mplan-module-v2" "mplan-module-v3" text)))
  assert "bad coverage refuses" (isLeft (parseModuleRequest (swap "\"coverage\":\"full\"" "\"coverage\":\"partial\"" text)))
  assert "extra key refuses" (isLeft (parseModuleRequest (swap "\"profile\":" "\"zzz\":1,\"profile\":" text)))
  assert "missing key refuses" (isLeft (parseModuleRequest (swap ",\"coverage\":\"full\"" "" text)))
  assert "duplicated key refuses"
    (isLeft (parseModuleRequest ("{\"coverage\":\"full\",\"coverage\":\"full\",\"bindings\":[],\"block_entries\":[],\"body_alts\":[],\"constructors\":[],\"doc_sha256\":\"" ++ replicate 64 'a' ++ "\",\"imports\":[],\"inventory\":[],\"literals\":[],\"module\":\"m\",\"module_schema\":3,\"profile\":\"mplan-module-v2\",\"refused_bindings\":[],\"refused_refs\":[],\"source_sha256\":\"" ++ replicate 64 'b' ++ "\",\"static_defs\":[],\"statics\":[],\"unit\":\"u\"}")))
  assert "unknown kind refuses" (isLeft (parseModuleRequest (swap "\"kind\":\"function\"" "\"kind\":\"worker\"" text)))
  assert "unknown literal kind refuses"
    (isLeft (parseModuleRequest (swap "\"literals\":[]" "\"literals\":[{\"kind\":\"nope\",\"label\":\"l\",\"value\":\"x\"}]" text)))
  assert "empty literal label refuses"
    (isLeft (parseModuleRequest (swap "\"literals\":[]" "\"literals\":[{\"kind\":\"string\",\"label\":\"\",\"value\":\"\"}]" text)))
  assert "negative tag refuses"
    (isLeft (parseModuleRequest (swap "\"constructors\":[]" "\"constructors\":[{\"field_reps\":[],\"id\":{\"entity\":\"constructor\",\"module\":\"m\",\"name\":\"C\",\"ns\":\"v\",\"unit\":\"u\"},\"tag\":-1}]" text)))
  assert "unknown binding key refuses"
    (isLeft (parseModuleRequest (swap "\"info\":" "\"infoX\":" text)))
  assert "duplicate workers refuse"
    (isLeft (validateModuleRequest (miniRequest {mrBindings = [miniFuncBinding, miniFuncBinding]})))
  assert "duplicate methods refuse"
    (isLeft (validateModuleRequest (miniRequest
      {mrBindings = [miniFuncBinding, otherBinding]})))
  assert "identity disagreement refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrBindings = [miniFuncBinding {mbId = otherIdent}]})))
  assert "hash mismatch refuses"
    (isLeft (validateModuleRequest (miniRequest {mrDocHash = replicate 64 'c'})))
  assert "unresolved ref refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrBindings = [miniFuncBinding {mbRefs = [otherIdent]}]})))
  assert "unresolved inventory refuses"
    (isLeft (validateModuleRequest (miniRequest {mrInventory = [otherIdent]})))
  assert "entry outside bindings refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrBlockEntries = [otherIdent]})))
  assert "program entry outside bindings refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrProgramEntry = Just (ProgramEntry otherIdent "hs/mymod/Main")})))
  assert "refused list under full coverage refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrRefusedBindings = [RefusedBinding otherIdent "lowering gap"]})))
  assert "unplanned function body refuses"
    (isLeft (validateModuleRequest (miniRequest
      {mrBindings = [miniFuncBinding {mbBody = Nothing}]})))
  assert "addr with body refuses"
    (isLeft (validateModuleRequest addrRequest))
  assert "static without static def refuses"
    (isLeft (validateModuleRequest (miniRequest
      { mrBindings = [staticBinding]
      , mrBlockEntries = [testIdent]
      , mrInventory = [testIdent]
      })))
  -- The constructor row is valid and declared: the refusal isolates
  -- the binding-only inventory rule, not an unresolved identity.
  assert "constructor in inventory refuses"
    (isLeft (validateModuleRequest (miniRequest
      { mrInventory = [testIdent, conIdent]
      , mrConstructors = [LM.Constructor conIdent 0 []]
      })))
  where
    addrRequest = miniRequest
      { mrBindings =
          [ ModuleBinding testIdent LM.KindAddr Nothing Nothing Nothing
              Nothing (Just "00") Nothing [] (Just miniPlan) Nothing
          ]
      , mrBlockEntries = [testIdent]
      , mrInventory = [testIdent]
      }
    staticBinding =
      ModuleBinding testIdent LM.KindStatic Nothing Nothing Nothing
        Nothing Nothing Nothing [] Nothing Nothing
    conIdent = LM.Identity "constructor" "test-unit" "hs/mymod/Main" "Mk" "d" Nothing Nothing

-- | A static binding with its matching definition, constructor row
-- and refs validates: the table owns the payload.
staticPositive :: IO ()
staticPositive =
  assert "static with static def validates"
    (validateModuleRequest staticRequest == Right ())
  where
    conIdent = LM.Identity "constructor" "test-unit" "hs/mymod/Main" "Mk" "d" Nothing Nothing
    con = LM.Constructor conIdent 0 []
    staticBinding =
      ModuleBinding testIdent LM.KindStatic Nothing Nothing Nothing
        Nothing Nothing Nothing [conIdent] Nothing Nothing
    staticRequest = miniRequest
      { mrBindings = [staticBinding]
      , mrBlockEntries = [testIdent]
      , mrInventory = [testIdent]
      , mrStatics = [LM.StaticEntry testIdent "static"]
      , mrStaticDefs = [LM.StaticDef testIdent conIdent []]
      , mrConstructors = [con]
      }

-- | Single textual substitution; the test inputs are fixed strings, so
-- a missing needle is a test bug, not a refusal case.
swap :: String -> String -> String -> String
swap _ _ [] = []
swap needle replacement hay@(c : cs)
  | needle `isPrefixOf` hay = replacement ++ drop (length needle) hay
  | otherwise = c : swap needle replacement cs
