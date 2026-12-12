-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 'LM.KindBottomCaf' at the plan seams: it is a
-- manifest link kind (ordinary @caf@ plus @dead_end@:true), never a
-- plan input. Regression: a hand-built bottom binding hit the
-- non-exhaustive kind cases (crash / -Werror build failure) instead
-- of refusing. Positive: ordinary CAF requests validate and
-- round-trip on the legacy wire (no @dead_end@), place as thunks,
-- and a produced bottom binding encodes faithfully in an envelope.
-- Negative: bottom rows refuse in validation and placement (with
-- or without a body), and @dead_end@ refuses on the plan wire.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import qualified LinkMetadata as LM
import ModuleCollection (collectionPlacements)
import ModuleEnvelope (Envelope (..), encodeEnvelope)
import ModuleRequest
import PlanModel (Admission (..), MethodRef (..), Op (..), Plan (..),
  WorkerIdent (..), exactReserved, planGate)

main :: IO ()
main = do
  positiveCaf
  regressionBottomRefuses
  negativeBottomRefuses
  positiveEnvelopeBottom
  putStrLn "ModuleBindingKindBottomPlan52Check: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

testIdent :: LM.Identity
testIdent = LM.Identity "binding" "test-unit" "hs/mymod/Main" "main" "v" (Just 0) Nothing

miniPlan :: Plan
miniPlan = Plan worker (MethodRef "hs/mymod/Main" "b0") docHash srcHash
    exactReserved [] [OLabel "b0" [0, 1], OLdcInt 2, OIReturn]
    (Admission worker docHash srcHash planGate)
  where
    worker = WorkerIdent "test-unit" "hs/mymod/Main" "main" "v"
    (docHash, srcHash) = (replicate 64 'a', replicate 64 'b')

miniInfo :: BodyInfo
miniInfo = BodyInfo "b0.info" [] [] Nothing

cafBinding :: ModuleBinding
cafBinding = ModuleBinding testIdent LM.KindCaf (Just 1) Nothing Nothing
  Nothing Nothing Nothing [] (Just miniPlan) (Just miniInfo)

bottomBinding :: ModuleBinding
bottomBinding = cafBinding {mbKind = LM.KindBottomCaf}

cafRequest :: ModuleRequest
cafRequest = ModuleRequest
  { mrUnit = "test-unit", mrModule = "hs/mymod/Main"
  , mrDocHash = replicate 64 'a', mrSrcHash = replicate 64 'b'
  , mrBlockEntries = [testIdent]
  , mrProgramEntry = Just (ProgramEntry testIdent "hs/mymod/Main")
  , mrImports = [], mrStatics = [], mrStaticDefs = [], mrConstructors = []
  , mrLiterals = [], mrBindings = [cafBinding], mrInventory = [testIdent]
  , mrRefusedBindings = [], mrRefusedRefs = [], mrBodyAlts = []
  }

bottomRequest :: ModuleBinding -> ModuleRequest
bottomRequest binding = cafRequest {mrBindings = [binding]}

-- Positive: the ordinary CAF keeps the exact legacy plan wire.
positiveCaf :: IO ()
positiveCaf = do
  assert "ordinary CAF request validates" (validateModuleRequest cafRequest == Right ())
  let text = encodeModuleRequest cafRequest
  assert "ordinary CAF wire has no dead_end key" (not ("dead_end" `isInfixOf` text))
  case parseModuleRequest text of
    Left why -> ioError (userError ("ordinary CAF request refused: " ++ why))
    Right back -> assert "ordinary CAF request round-trips" (back == cafRequest)
  case collectionPlacements cafRequest of
    Left why -> ioError (userError ("ordinary CAF placement refused: " ++ why))
    Right methods -> assert "ordinary CAF places exactly once" (length methods == 1)

-- Regression: a bottom row is a deterministic refusal, not a crash
-- from a missing pattern in the exhaustive kind cases.
regressionBottomRefuses :: IO ()
regressionBottomRefuses =
  assert "bottom CAF request refuses validation"
    (isLeft (validateModuleRequest (bottomRequest bottomBinding)))

-- Negative: bottom refuses with or without a body at every plan
-- seam, and the marker itself is not plan wire.
negativeBottomRefuses :: IO ()
negativeBottomRefuses = do
  assert "bottom placements refuse (with body)"
    (isLeft (collectionPlacements (bottomRequest bottomBinding)))
  assert "bottom placements refuse (plan-less)"
    (isLeft (collectionPlacements (bottomRequest bottomBinding {mbBody = Nothing})))
  assert "bottom validation refuses (plan-less)"
    (isLeft (validateModuleRequest (bottomRequest bottomBinding {mbBody = Nothing})))
  let forged = replaceOnce "\"kind\":\"caf\""
        ("\"dead_end\":true,\"kind\":\"caf\"") (encodeModuleRequest cafRequest)
  assert "dead_end marker refused on plan wire" (isLeft (parseModuleRequest forged))

replaceOnce :: String -> String -> String -> String
replaceOnce needle replacement = go
  where
    go [] = []
    go s@(c : cs)
      | needle `isPrefixOf` s = replacement ++ drop (length needle) s
      | otherwise = c : go cs

-- Positive: a produced bottom binding is the canonical ordinary
-- CAF link kind, so the envelope wire carries the marker exactly
-- once; the plain CAF row keeps the legacy wire without it.
positiveEnvelopeBottom :: IO ()
positiveEnvelopeBottom = do
  let bottomText = encodeEnvelope (envelopeWith LM.KindBottomCaf)
      cafText = encodeEnvelope (envelopeWith LM.KindCaf)
  assert "bottom envelope carries dead_end:true"
    ("\"dead_end\":true" `isInfixOf` bottomText && "\"kind\":\"caf\"" `isInfixOf` bottomText)
  assert "plain CAF envelope keeps legacy wire"
    (not ("dead_end" `isInfixOf` cafText) && "\"kind\":\"caf\"" `isInfixOf` cafText)

envelopeWith :: LM.BindingKind -> Envelope
envelopeWith kind = Envelope
  { envUnit = "test-unit", envModule = "hs/mymod/Main"
  , envOwner = "test-unit/hs/mymod/Main"
  , envDocHash = replicate 64 'a', envSrcHash = replicate 64 'b'
  , envPrivateInfos = [], envLexicalInfos = [], envLocalFunctionInfos = []
  , envAlgebraicInfos = [], envBodyLiterals = [], envMethods = []
  , envImports = [], envStatics = [], envDataBindings = []
  , envEntry = testIdent, envEntryModule = "hs/mymod/Main", envEntryLabel = 1
  , envBindings = [LM.Binding testIdent [] kind (Just 1) Nothing Nothing Nothing Nothing Nothing]
  , envImportRows = [], envStaticRows = [], envCtors = [], envStaticDefs = []
  , envSpineScopes = [], envCapturedThunks = [], envMainGroups = []
  }
