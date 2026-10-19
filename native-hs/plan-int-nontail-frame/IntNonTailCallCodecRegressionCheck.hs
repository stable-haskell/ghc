-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Independent v1.11 public-API codec and verifier regressions.
--
-- Run after the frame modules build from @native-hs/plan-int-nontail-frame@.
-- This check deliberately exercises projection, validation, and decoding as
-- distinct stages; it does not repeat the frozen op-template equality test.
module IntNonTailCallCodecRegressionCheck (main) where

import Control.Monad (unless)
import Data.Either (isLeft, isRight)
import IntNonTailCallFrame
import Jstg.Ast (AstIdent (..), AstDoc, Entity (..), readAstDoc)
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

capturedBytes :: Int
capturedBytes = 8713

docHash :: String
docHash = "05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea"

sourceHash :: String
sourceHash = "c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed"

wantedCaller :: WantedWorker
wantedCaller = WantedWorker "main" "Main" "rawCaller" "v"

callerMethod :: MethodSpec
callerMethod = MethodSpec "hs/main/Main" "b1" 0 1

calleeIdentity :: AstIdent
calleeIdentity = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "rawCallee" Nothing Nothing

resolvedCallee :: TargetBinding
resolvedCallee = TargetBinding "binding" "main" "Main" "rawCallee" "v"
  Nothing Nothing (MethodRef "hs/main/Main" "b0") "hs/main/Main.class"

resolveCapturedCallee :: AstIdent -> Either String TargetBinding
resolveCapturedCallee identity
  | identity == calleeIdentity = Right resolvedCallee
  | otherwise = Left "regression resolver received a different full identity"

project :: AstDoc -> Either String NonTailCallPlan
project = projectIntNonTailCallFrame wantedCaller callerMethod
  docHash sourceHash resolveCapturedCallee

decodeEncodedPlan :: String -> Either String Plan
decodeEncodedPlan encoded = parseJson encoded >>= decodePlan

decodeEncodedFrame :: String -> Either String NonTailCallPlan
decodeEncodedFrame encoded = parseJson encoded >>= decodeNonTailCallPlan

-- This minimal encoded plan is used only to test the decoder's Integer-to-Int
-- boundary. decodePlan intentionally parses structure without validating flow.
countPlan :: Plan
countPlan =
  let worker = WorkerIdent "main" "Main" "rawCaller" "v"
      method = MethodRef "hs/main/Main" "b1"
      admission = Admission worker docHash sourceHash planGateV111
  in Plan worker method docHash sourceHash exactReserved []
      [OLabel "entry" [0, 1], OLdcInt 1, OLdcInt 1, OReserve 1 1, OIReturn]
      admission

replaceOnce :: String -> String -> String -> Maybe String
replaceOnce needle replacement = go
  where
    go [] = Nothing
    go text@(first : rest)
      | take (length needle) text == needle =
          Just (replacement ++ drop (length needle) text)
      | otherwise = (first :) <$> go rest

occurrences :: String -> String -> Int
occurrences needle = count
  where
    count [] = 0
    count text@(_ : rest)
      | take (length needle) text == needle = 1 + count (drop (length needle) text)
      | otherwise = count rest

reserveCountRefuses :: String -> String -> Bool
reserveCountRefuses key value =
  let encoded = encodePlan countPlan
      marker = "\"" ++ key ++ "\":1"
      replacement = "\"" ++ key ++ "\":" ++ value
  in occurrences marker encoded == 1
      && case replaceOnce marker replacement encoded of
        Nothing -> False
        Just changed -> isLeft (decodeEncodedPlan changed)

checks :: Either String AstDoc -> [(String, Bool)]
checks parsed = case parsed of
  Left why -> [("retained capture parses", False), ("frame codec checks", False), (why, False)]
  Right doc -> case project doc of
    Left why ->
      [ ("retained capture parses", True)
      , ("projector returns a frame whose entry/resume validate", False)
      , ("projected entry validates separately", False)
      , ("produced entry decodes", False)
      , ("produced frame round-trips", False)
      , ("projector validation diagnostic", False)
      , (why, False)
      ]
    Right plan ->
      let entry = fEntry plan
          encodedEntry = encodePlan entry
          encodedFrame = encodeNonTailCallPlan plan
      in [ ("retained capture parses", True)
         , ("projector returns a frame whose entry/resume validate",
             validateNonTailCallPlan plan == Right ())
         , ("projected entry validates separately", validatePlan entry == Right ())
         , ("produced entry decodes", isRight (decodeEncodedPlan encodedEntry))
         , ("produced frame round-trips",
             decodeEncodedFrame encodedFrame == Right plan
               && encodeNonTailCallPlan plan == encodedFrame)
         ]
main :: IO ()
main = do
  contents <- readFile "../plan-int-nontail-call/fixtures/single-word/Main.jstg.json"
  let parseChecks =
        if length contents == capturedBytes
          then checks (parseJson contents >>= readAstDoc)
          else [("retained capture byte length matches", False)]
      countChecks =
        [ ("canonical reserve count decodes", decodeEncodedPlan (encodePlan countPlan) == Right countPlan)
        , ("negative reserve words refuse during decode", reserveCountRefuses "words" "-1")
        , ("negative reserve refs refuse during decode", reserveCountRefuses "refs" "-1")
        , ("oversized reserve words refuse before Int narrowing",
            reserveCountRefuses "words" "18446744073709551617")
        , ("oversized reserve refs refuse before Int narrowing",
            reserveCountRefuses "refs" "18446744073709551617")
        ]
      allChecks = parseChecks ++ countChecks
      failed = [name | (name, ok) <- allChecks, not ok]
  unless (null failed) $ do
    mapM_ (hPutStrLn stderr) failed
    exitFailure
  putStrLn ("non-tail codec regression checks passed: " ++ show (length allChecks))
