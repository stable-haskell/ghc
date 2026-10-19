-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | v1.11 frame projector/pair check against the retained real 9.14 capture.
--
-- Provenance: Main.hs SHA256 c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed;
-- frontend SHA256 830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e;
-- captured JSTG SHA256 05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea
-- (8713 bytes, owned by the sibling matcher lane and referenced here,
-- never copied). The doc/source hash bindings below reuse those exact
-- retained digests. The callee entry-map lookup is a check-scoped stub
-- obeying the recorded owner/class/label law; the final Codegen
-- entry-map binding stays a replay-time prerequisite.
-- Run from native-hs/plan-int-nontail-frame so the fixture path is explicit.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import IntNonTailCallFrame
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

capturedBytes :: Int
capturedBytes = 8713

wantedCaller :: WantedWorker
wantedCaller = WantedWorker "main" "Main" "rawCaller" "v"

callerMethod :: MethodSpec
callerMethod = MethodSpec "hs/main/Main" "b1" 0 1

calleeIdent :: AstIdent
calleeIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawCallee" Nothing Nothing

expectedCallee :: TargetBinding
expectedCallee = TargetBinding "binding" "main" "Main" "rawCallee" "v"
  Nothing Nothing (MethodRef "hs/main/Main" "b0") "hs/main/Main.class"

docHash :: String
docHash = "05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea"

sourceHash :: String
sourceHash = "c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed"

-- | Check-scoped entry-map stub: resolves exactly the retained callee
-- identity to the law-abiding binding above and refuses anything
-- else. Production replay supplies the final Codegen entry map.
resolveExact :: AstIdent -> Either String TargetBinding
resolveExact ident =
  if ident == calleeIdent
    then Right expectedCallee
    else Left "check lookup saw a foreign identity"

project :: AstDoc -> Either String NonTailCallPlan
project = projectIntNonTailCallFrame wantedCaller callerMethod docHash sourceHash resolveExact

expectedEntry :: [Op]
expectedEntry =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OALoad 1, OLdcInt 1, OLdcInt 1, OReserve 1 1
  , OIfeq "reserve_failed"
  , OGoto "entry_ok"
  , OLabel "reserve_failed" [0, 1, 2, 4]
  , OALoad 1, OReserveFailed, OIReturn
  , OLabel "entry_ok" [0, 1, 2, 4]
  , OALoad 1, OLLoad 2, OPushW
  , OALoad 1, OALoad 0, OResumeInfo "return_point", OPushInfo
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
  , OALoad 1, OALoad 0, OGetCalleeInfo expectedCallee, OPutNext
  , OLdcInt 0, OIReturn ]

expectedResume :: [Op]
expectedResume =
  [ OLabel "return_point" [0, 1]
  , OALoad 1, OPopInfo
  , OALoad 1, OPopW, OLStore 2
  , OALoad 1, OGetField, OLdcInt 0, OLALoad
  , OLLoad 2, OLAdd
  , OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore
  , OLdcInt 2, OIReturn ]

retarget :: Op -> Op -> [Op] -> [Op]
retarget from to = map replace
  where
    replace op = if op == from then to else op

replaceFirst :: String -> String -> String -> String
replaceFirst _ _ [] = []
replaceFirst old new text@(first : rest)
  | take (length old) text == old = new ++ drop (length old) text
  | otherwise = first : replaceFirst old new rest

decodeText :: String -> Either String NonTailCallPlan
decodeText text = case parseJson text of
  Left why -> Left ("frame JSON parse failed: " ++ why)
  Right val -> decodeNonTailCallPlan val

decodePlanText :: String -> Either String Plan
decodePlanText text = case parseJson text of
  Left why -> Left ("plan JSON parse failed: " ++ why)
  Right val -> decodePlan val

frozenEntryInfoText :: String
frozenEntryInfoText =
  "{\"arity\":2,\"kind\":\"FUNCTION\",\"refs\":0,\"saved_refs\":0,\"saved_words\":0,\"words\":2}"

frozenResumeInfoText :: String
frozenResumeInfoText =
  "{\"arity\":1,\"kind\":\"RETURN_POINT\",\"refs\":0,\"saved_refs\":0,\"saved_words\":1,\"words\":1}"

positives :: NonTailCallPlan -> String -> [(String, Bool)]
positives plan encoded =
  [ ("projection carries the resolved callee at gate native-plan-v1.11",
      fCallee plan == expectedCallee && aGate (fAdmission plan) == planGateV111)
  , ("entry body is the frozen reserve/push/transfer sequence",
      pCode (fEntry plan) == expectedEntry)
  , ("resume body is the frozen pop/compute/return sequence",
      pCode (fResume plan) == expectedResume)
  , ("pair linkage validates", validateNonTailCallPlan plan == Right ())
  , ("per-body plans validate",
      validatePlan (fEntry plan) == Right () && validatePlan (fResume plan) == Right ())
  , ("produced entry decodes (v1.11 put_next arm)",
      decodePlanText (encodePlan (fEntry plan)) == Right (fEntry plan))
  , ("descriptors are the frozen Haskell-owned pair",
      fEntryInfo plan == entryInfoDescriptor && fResumeInfo plan == resumeInfoDescriptor)
  , ("descriptor JSON is the frozen canonical text",
      encodeInfoDescriptor (fEntryInfo plan) == frozenEntryInfoText
        && encodeInfoDescriptor (fResumeInfo plan) == frozenResumeInfoText)
  , ("expanded emissions are 44 entry / 21 resume",
      expandedEmissions (pCode (fEntry plan)) == 44
        && expandedEmissions (pCode (fResume plan)) == 21)
  , ("wrapper round-trips byte-identically",
      decodeText encoded == Right plan && encodeNonTailCallPlan plan == encoded)
  , ("wrapper leads with the exact entry key",
      take 9 encoded == "{\"entry\":")
  ]

negatives :: AstDoc -> NonTailCallPlan -> String -> [(String, Bool)]
negatives doc plan encoded =
  [ ("non X0/Y1 banks refuse", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod {msBankX = 1, msBankY = 0}
        docHash sourceHash resolveExact doc))
  , ("foreign method owner refuses", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod {msOwner = "hs/main/Other"}
        docHash sourceHash resolveExact doc))
  , ("non-canonical method name refuses", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod {msName = "x9"}
        docHash sourceHash resolveExact doc))
  , ("callee lookup refusal propagates", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod
        docHash sourceHash (const (Left "no entry")) doc))
  , ("foreign-unit callee binding refuses", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod
        docHash sourceHash (const (Right expectedCallee {tbUnit = "other"})) doc))
  , ("self-method callee binding refuses", isLeft
      (projectIntNonTailCallFrame wantedCaller callerMethod
        docHash sourceHash
        (const (Right expectedCallee {tbMethod = MethodRef "hs/main/Main" "b1"})) doc))
  , ("wrong module identity refuses", isLeft (project (doc {astModule = "Other"})))
  , ("reserve (1,2) breaks the frozen entry template", isLeft
      (validatePlan ((fEntry plan)
        {pCode = retarget (OReserve 1 1) (OReserve 1 2) (pCode (fEntry plan))})))
  , ("RETURN 0 breaks the frozen resume template", isLeft
      (validatePlan ((fResume plan) {pCode = retarget (OLdcInt 2) (OLdcInt 0) (pCode (fResume plan))})))
  , ("foreign resume reference breaks the entry template", isLeft
      (validatePlan ((fEntry plan) {pCode =
        retarget (OResumeInfo "return_point") (OResumeInfo "elsewhere") (pCode (fEntry plan))})))
  , ("swapped entry/resume bodies refuse pair linkage", isLeft
      (validateNonTailCallPlan (plan {fEntry = fResume plan, fResume = fEntry plan})))
  , ("wrong wrapper kind refuses", isLeft
      (decodeText (replaceFirst "non-tail-call-frame-v1" "other-kind" encoded)))
  , ("extra wrapper key refuses", isLeft
      (decodeText (replaceFirst "{\"entry\":" "{\"extra\":1,\"entry\":" encoded)))
  , ("downgraded v1.10 entry gate refuses", isLeft
      (let downgraded = (fEntry plan)
            {pAdmission = (fAdmission plan) {aGate = planGateV110}}
        in decodeText (encodeNonTailCallPlan (plan {fEntry = downgraded}))))
  , ("produced entry under v1.10 still refuses put_next", isLeft
      (decodePlanText
        (replaceFirst "native-plan-v1.11" "native-plan-v1.10" (encodePlan (fEntry plan)))))
  , ("mutated entry_info arity refuses", isLeft
      (decodeText (replaceFirst "\"arity\":2" "\"arity\":3" encoded)))
  , ("mutated resume_info kind refuses", isLeft
      (decodeText (replaceFirst "RETURN_POINT" "FUNCTION" encoded)))
  , ("mutated entry descriptor value refuses pair validation", isLeft
      (validateNonTailCallPlan (plan {fEntryInfo = entryInfoDescriptor {idWords = 3}})))
  , ("negative descriptor count refuses before narrowing", isLeft
      (decodeText (replaceFirst "\"words\":2" "\"words\":-1" encoded)))
  , ("oversized descriptor count refuses before narrowing", isLeft
      (decodeText
        (replaceFirst "\"words\":2" "\"words\":18446744073709551617" encoded)))
  , ("missing entry_info refuses", isLeft
      (decodeText (replaceFirst (",\"entry_info\":" ++ frozenEntryInfoText) "" encoded)))
  , ("legacy 3-key wrapper refuses", isLeft
      (decodeText
        (replaceFirst (",\"entry_info\":" ++ frozenEntryInfoText) ""
          (replaceFirst (",\"resume_info\":" ++ frozenResumeInfoText) "" encoded))))
  ]

main :: IO ()
main = do
  contents <- readFile "../plan-int-nontail-call/fixtures/single-word/Main.jstg.json"
  unless (length contents == capturedBytes) $ do
    hPutStrLn stderr "retained capture byte length differs"
    exitFailure
  doc <- case parseJson contents >>= readAstDoc of
    Left why -> hPutStrLn stderr ("retained capture parse failed: " ++ why) >> exitFailure
    Right parsed -> pure parsed
  plan <- case project doc of
    Left why -> hPutStrLn stderr ("frame projection failed: " ++ why) >> exitFailure
    Right projected -> pure projected
  let encoded = encodeNonTailCallPlan plan
      allChecks = positives plan encoded ++ negatives doc plan encoded
      failed = [name | (name, ok) <- allChecks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  putStrLn ("non-tail frame checks passed: " ++ show (length allChecks))
