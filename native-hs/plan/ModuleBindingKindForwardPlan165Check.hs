-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 'LM.KindForwardFunction' at the plan seams:
-- a manifest link kind (ordinary @function@ plus @forwarded@:true),
-- never a plan input. Regression: the strict (-Wall -Werror) build
-- failed with non-exhaustive kind cases instead of refusing /
-- carrying the marker. Positive: ordinary functions validate,
-- round-trip (no @forwarded@) and place; produced forwarded rows
-- encode faithfully. Negative: forwarded rows refuse validation
-- and placement (with or without a body); @forwarded@ off-wire.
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
  positiveFunction
  regressionForwardRefuses
  negativeForwardRefuses
  positiveEnvelopeForward
  putStrLn "ModuleBindingKindForwardPlan165Check ok"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

refusedWith :: String -> Either String a -> Bool
refusedWith needle (Left why) = needle `isInfixOf` why
refusedWith _ (Right _) = False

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

functionBinding :: ModuleBinding
functionBinding = ModuleBinding testIdent LM.KindFunction (Just 1) (Just 1)
  (Just ["lifted"]) Nothing Nothing Nothing [] (Just miniPlan) (Just miniInfo)

forwardBinding :: ModuleBinding
forwardBinding = functionBinding {mbKind = LM.KindForwardFunction}

functionRequest :: ModuleRequest
functionRequest = ModuleRequest
  { mrUnit = "test-unit", mrModule = "hs/mymod/Main"
  , mrDocHash = replicate 64 'a', mrSrcHash = replicate 64 'b'
  , mrBlockEntries = [testIdent]
  , mrProgramEntry = Just (ProgramEntry testIdent "hs/mymod/Main")
  , mrImports = [], mrStatics = [], mrStaticDefs = [], mrConstructors = []
  , mrLiterals = [], mrBindings = [functionBinding], mrInventory = [testIdent]
  , mrRefusedBindings = [], mrRefusedRefs = [], mrBodyAlts = []
  }

forwardRequest :: ModuleBinding -> ModuleRequest
forwardRequest binding = functionRequest {mrBindings = [binding]}

-- Positive: the ordinary function keeps the exact legacy plan wire.
positiveFunction :: IO ()
positiveFunction = do
  assert "ordinary function request validates" (validateModuleRequest functionRequest == Right ())
  let text = encodeModuleRequest functionRequest
  assert "ordinary function wire has no forwarded key" (not ("forwarded" `isInfixOf` text))
  case parseModuleRequest text of
    Left why -> ioError (userError ("ordinary function request refused: " ++ why))
    Right back -> assert "ordinary function request round-trips" (back == functionRequest)
  case collectionPlacements functionRequest of
    Left why -> ioError (userError ("ordinary function placement refused: " ++ why))
    Right methods -> assert "ordinary function places exactly once" (length methods == 1)
  putStrLn "PASS +ordinary-function-validates-roundtrips-places"

-- Regression: a forwarded row is a deterministic refusal naming
-- the kind, not a missing-pattern crash / -Werror build failure.
regressionForwardRefuses :: IO ()
regressionForwardRefuses = do
  assert "forwarded request refuses validation"
    (refusedWith "forwarded function kind is not a plan binding kind"
      (validateModuleRequest (forwardRequest forwardBinding)))
  assert "forwarded placements refuse"
    (refusedWith "forwarded function kind is not a plan binding kind"
      (collectionPlacements (forwardRequest forwardBinding)))
  putStrLn "PASS R+forward-kind-refuses-deterministically"

-- Negative: forwarded refuses with or without a body at every plan
-- seam, and the marker itself is not plan wire.
negativeForwardRefuses :: IO ()
negativeForwardRefuses = do
  assert "forward placements refuse (plan-less)"
    (isLeft (collectionPlacements (forwardRequest forwardBinding {mbBody = Nothing})))
  assert "forward validation refuses (plan-less)"
    (isLeft (validateModuleRequest (forwardRequest forwardBinding {mbBody = Nothing})))
  let marked = encodeModuleRequest (forwardRequest forwardBinding {mbBody = Nothing})
  assert "hand-built claim cannot round trip" ("\"forwarded\":true" `isInfixOf` marked && isLeft (parseModuleRequest marked))
  let forged = replaceOnce "\"kind\":\"function\""
        ("\"forwarded\":true,\"kind\":\"function\"") (encodeModuleRequest functionRequest)
  assert "forwarded marker refused on plan wire" (isLeft (parseModuleRequest forged))
  putStrLn "PASS -forward-refuses-planless-and-marker-off-wire"

replaceOnce :: String -> String -> String -> String
replaceOnce needle replacement = go
  where
    go [] = []
    go s@(c : cs)
      | needle `isPrefixOf` s = replacement ++ drop (length needle) s
      | otherwise = c : go cs

-- Positive: a produced forwarded binding is the canonical
-- ordinary function link kind, so the envelope wire carries the
-- marker exactly once; the plain function row keeps the legacy
-- wire without it. The marker is never dropped by aliasing.
positiveEnvelopeForward :: IO ()
positiveEnvelopeForward = do
  let forwardText = encodeEnvelope (envelopeWith LM.KindForwardFunction)
      plainText = encodeEnvelope (envelopeWith LM.KindFunction)
  assert "forward envelope carries forwarded:true"
    ("\"forwarded\":true" `isInfixOf` forwardText && "\"kind\":\"function\"" `isInfixOf` forwardText)
  assert "plain function envelope keeps legacy wire"
    (not ("forwarded" `isInfixOf` plainText) && "\"kind\":\"function\"" `isInfixOf` plainText)
  putStrLn "PASS +forward-envelope-carries-forwarded-marker"

envelopeWith :: LM.BindingKind -> Envelope
envelopeWith kind = Envelope
  { envUnit = "test-unit", envModule = "hs/mymod/Main"
  , envOwner = "test-unit/hs/mymod/Main"
  , envDocHash = replicate 64 'a', envSrcHash = replicate 64 'b'
  , envPrivateInfos = [], envLexicalInfos = [], envLocalFunctionInfos = []
  , envAlgebraicInfos = [], envBodyLiterals = [], envMethods = []
  , envImports = [], envStatics = [], envDataBindings = []
  , envEntry = testIdent, envEntryModule = "hs/mymod/Main", envEntryLabel = 1
  , envBindings = [LM.Binding testIdent [] kind (Just 1) (Just 1) (Just ["lifted"]) Nothing Nothing Nothing]
  , envImportRows = [], envStaticRows = [], envCtors = [], envStaticDefs = []
  , envSpineScopes = [], envCapturedThunks = [], envMainGroups = []
  }
