-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | v1.11 frame family sidecar check against the retained real 9.14 capture.
--
-- Provenance: Main.hs SHA256 c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed;
-- captured JSTG SHA256 05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea
-- (8713 bytes, owned by the sibling matcher lane and referenced here,
-- never copied). Binds the retained capture with the check-scoped
-- callee stub (@hs/main/Main@ @b0@, unary FUNCTION W1/R0), projects
-- the canonical sidecar via 'projectIntNonTailCallFrameSidecar',
-- asserts the sidecar text decodes via 'decodeNonTailCallPlan',
-- asserts both descriptors equal the frozen values, asserts the
-- wrapper kind and 5-key shape, and asserts the foreign-identity
-- refusal. Bounded pure check only.
-- Run from native-hs/plan-int-nontail-frame so the fixture path is explicit.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (sort)
import IntNonTailCallFrame
import IntNonTailCallFrameFamily (projectIntNonTailCallFrameSidecar)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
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

foreignIdent :: AstIdent
foreignIdent =
  AstIdent BindingEntity (Just "main") (Just "Main") "v" "foreignWorker" Nothing Nothing

sidecar :: AstDoc -> Either String String
sidecar = projectIntNonTailCallFrameSidecar
  wantedCaller callerMethod docHash sourceHash resolveExact

decodeText :: String -> Either String NonTailCallPlan
decodeText text = case parseJson text of
  Left why -> Left ("frame JSON parse failed: " ++ why)
  Right val -> decodeNonTailCallPlan val

frozenEntryInfoText :: String
frozenEntryInfoText =
  "{\"arity\":2,\"kind\":\"FUNCTION\",\"refs\":0,\"saved_refs\":0,\"saved_words\":0,\"words\":2}"

frozenResumeInfoText :: String
frozenResumeInfoText =
  "{\"arity\":1,\"kind\":\"RETURN_POINT\",\"refs\":0,\"saved_refs\":0,\"saved_words\":1,\"words\":1}"

-- | Wrapper kind plus exact 5-key shape, checked on the parsed sidecar
-- value independently of 'decodeNonTailCallPlan'.
wrapperShape :: String -> Bool
wrapperShape text = case parseJson text of
  Left _ -> False
  Right (JObj kvs) ->
    sort (map fst kvs) == ["entry", "entry_info", "kind", "resume", "resume_info"]
      && lookup "kind" kvs == Just (JStr frameKind)
  Right _ -> False

main :: IO ()
main = do
  contents <- readFile "../plan-int-nontail-call/fixtures/single-word/Main.jstg.json"
  unless (length contents == capturedBytes) $ do
    hPutStrLn stderr "retained capture byte length differs"
    exitFailure
  doc <- case parseJson contents >>= readAstDoc of
    Left why -> hPutStrLn stderr ("retained capture parse failed: " ++ why) >> exitFailure
    Right parsed -> pure parsed
  encoded <- case sidecar doc of
    Left why -> hPutStrLn stderr ("frame sidecar projection failed: " ++ why) >> exitFailure
    Right text -> pure text
  plan <- case decodeText encoded of
    Left why -> hPutStrLn stderr ("frame sidecar decode failed: " ++ why) >> exitFailure
    Right decoded -> pure decoded
  let allChecks =
        [ ("sidecar wrapper has the frozen kind and exact 5-key shape",
            wrapperShape encoded)
        , ("sidecar decodes and re-encodes byte-identically",
            decodeText encoded == Right plan && encodeNonTailCallPlan plan == encoded)
        , ("decoded plan carries the resolved callee",
            fCallee plan == expectedCallee)
        , ("decoded entry descriptor is the frozen FUNCTION arity2/W2/R0",
            fEntryInfo plan == entryInfoDescriptor
              && encodeInfoDescriptor (fEntryInfo plan) == frozenEntryInfoText)
        , ("decoded resume descriptor is the frozen RETURN_POINT incomingW1/R0 savedW1/R0",
            fResumeInfo plan == resumeInfoDescriptor
              && encodeInfoDescriptor (fResumeInfo plan) == frozenResumeInfoText)
        , ("decoded pair linkage validates",
            validateNonTailCallPlan plan == Right ())
        , ("foreign identity refuses via the check-scoped stub",
            isLeft (resolveExact foreignIdent))
        , ("sidecar propagates the lookup refusal with no fallback",
            isLeft (projectIntNonTailCallFrameSidecar
              wantedCaller callerMethod docHash sourceHash
              (const (Left "no entry")) doc))
        ]
      failed = [name | (name, ok) <- allChecks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  putStrLn ("non-tail frame family checks passed: " ++ show (length allChecks))
