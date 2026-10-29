-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived nested boxed-Int CAF case facts and refusal controls.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (Thunk))
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleNestedCaseLower
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleNestedCaseLowerCheck [captured-T7689-Main.jstg.json]"
  spine <- right "nested CAF case analysis" (analyzeNestedIntCaseSpine nestedDoc mainIdentity)
  assert "CAF identity remains exact" (ncsEntry spine == mainIdentity)
  assert "entry stays a zero-arity THUNK" (ncsEntryKind spine == Thunk && ncsEntryArity spine == 0)
  assert "two source cases receive preorder ordinals"
    (map ncsOrdinal (ncsSites spine) == [0, 1])
  assert "both boxed Int scrutinees return one REF and no W"
    (all (\site -> ncsIncomingW site == 0 && ncsIncomingR site == 1) (ncsSites spine))
  assert "I# patterns prove the source Int constructor tag"
    (map ncsConstructorTag (ncsSites spine) == [1, 1])
  assert "first point has no earlier words to save"
    (case ncsSites spine of
      first : _ -> null (ncsSavedWords first)
      _ -> False)
  assert "second point saves live outer x as a W lane"
    (map ncsSavedWords (ncsSites spine) == [[], [xIdent]])
  assert "unused outer word is not spuriously live"
    (case analyzeNestedIntCaseSpine (docWithBody noOuterUseBody) mainIdentity of
      Right result -> map ncsSavedWords (ncsSites result) == [[], []]
      Left _ -> False)
  refusal "FUNCTION is not a CAF entry"
    (AstClosure "reentrant" "caf" [] [] nestedBody (Just [lifted]) Nothing)
    "nested Int case entry is not a closed lifted CAF"
  refusal "non-lifted CAF entry refuses"
    (AstClosure "updatable" "caf" [] [] nestedBody (Just [intRep]) Nothing)
    "nested Int case entry is not a closed lifted CAF"
  refuses "missing I# layout refuses"
    "nested I# case lacks a source-proven single INT field layout"
    (nestedDoc {astConstructors = []})
  refuses "duplicate I# layout refuses"
    "nested I# constructor layout is missing, duplicate, or incompatible"
    (nestedDoc {astConstructors = astConstructors nestedDoc ++ [intConstructor]})
  refuses "incompatible duplicate I# declaration is not hidden"
    "nested I# constructor layout is missing, duplicate, or incompatible"
    (nestedDoc {astConstructors = astConstructors nestedDoc
      ++ [AstConstructor intCon intTycon 1 0 (FieldReps [])]})
  let duplicatedEntry = nestedDoc {astItems = [AstBindGroup False
        [ AstBind (AstBinder mainIdent [lifted] (Just True))
            (AstClosure "updatable" "caf" [] [] nestedBody (Just [lifted]) Nothing)
        , AstBind (AstBinder mainIdent [lifted] (Just True))
            (AstConRhs "updatable" intCon [] Nothing)
        ]]}
  refuses "non-closure duplicate CAF identity is not hidden"
    "nested Int case entry is not unique in the source document" duplicatedEntry
  refuses "constructor tag must agree with source tycon"
    "nested I# tag disagrees with the unique source Int tycon"
    (nestedDoc {astTycons = [AstTycon intTycon [(intCon, 2)]]})
  refuses "duplicate external declaration refuses"
    "nested Int case callee source declaration is ambiguous or incompatible"
    (nestedDoc {astExternals = astExternals nestedDoc ++ [external maxBoundIdent 1 "class-op"]})
  refuses "incorrect dictionary identity refuses"
    "nested Int case does not use the source Bounded Int dictionary"
    (docWithBody badDictionaryBody)
  refuses "missing inner case refuses"
    "nested Int case prefix is not a case expression"
    (docWithBody outerOnly)
  refuses "multiple alternatives refuse"
    "nested Int case shape is not exactly one I# alternative"
    (docWithBody multipleOuterAlts)
  refuses "wrong pattern rep refuses"
    "nested I# pattern does not bind one local INT word"
    (docWithBody badPatternRep)
  refuses "boxed case binder rep is source checked"
    "nested Int case does not return a boxed Int reference"
    (docWithBody badCaseBinderRep)
  refuses "callee identity is source checked"
    "nested Int case callee is outside the maxBound/minBound source prefix"
    (docWithBody badCalleeBody)
  refuses "missing callee source declaration refuses"
    "nested Int case callee has no source external declaration"
    (nestedDoc {astExternals = filter ((/= maxBoundIdent) . externalId) (astExternals nestedDoc)})
  case analyzeNestedIntCaseSpine nestedDoc otherMainIdentity of
    Left got -> assert ("wrong entry identity refuses (got: " ++ got ++ ")")
      (got == "nested Int case entry is missing from the source document")
    Right _ -> fail "wrong entry identity unexpectedly admitted"
  putStrLn "ModuleNestedCaseLowerCheck: nested boxed-Int CAF facts and source refusals passed"
  where
    refusal label rhs expected = case analyzeNestedIntCaseSpine (mkDoc rhs) mainIdentity of
      Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
      Right _ -> fail (label ++ ": unexpectedly admitted")
    refuses label expected doc = case analyzeNestedIntCaseSpine doc mainIdentity of
      Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
      Right _ -> fail (label ++ ": unexpectedly admitted")

checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured T7689 JSON" (parseJson raw)
  doc <- right "captured T7689 JSTG" (readAstDoc value)
  let ident = LM.Identity "binding" "main" "Main" "main" "v" Nothing Nothing
  spine <- right "captured T7689 nested CAF case prefix"
    (analyzeNestedIntCaseSpine doc ident)
  assert "captured T7689 keeps its updatable zero-arity THUNK"
    (ncsEntryKind spine == Thunk && ncsEntryArity spine == 0)
  assert "captured T7689 case calls are source maxBound then minBound"
    (map (LM.identName . ncsCallee) (ncsSites spine) == ["maxBound", "minBound"])
  assert "captured T7689 scrutinee returns are boxed references"
    (all (\site -> ncsIncomingW site == 0 && ncsIncomingR site == 1) (ncsSites spine))
  let saved = map (map identName . ncsSavedWords) (ncsSites spine)
  assert ("captured T7689 continuation liveness is " ++ show saved)
    (saved == [[], ["x"]])
  putStrLn "ModuleNestedCaseLowerCheck: captured T7689 AST prefix and W liveness passed"
-- Synthetic source control mirrors the first two cases of captured T7689
-- and the standalone nested-case source in fixtures/nested-case-lower.
unit, modul :: String
unit = "refsynth"
modul = "ReNested"

mainIdentity, otherMainIdentity :: LM.Identity
mainIdentity = LM.Identity "binding" unit modul "main" "v" Nothing Nothing
otherMainIdentity = LM.Identity "binding" unit modul "other" "v" Nothing Nothing

mainIdent :: AstIdent
mainIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "main" Nothing Nothing

maxBoundIdent, minBoundIdent, dictIdent :: AstIdent
maxBoundIdent = global "GHC.Internal.Enum" "maxBound"
minBoundIdent = global "GHC.Internal.Enum" "minBound"
dictIdent = global "GHC.Internal.Enum" "$fBoundedInt"

intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Int" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing

intConstructor :: AstConstructor
intConstructor = AstConstructor intCon intTycon 1 1 (FieldReps [intRep])

xIdent, yIdent :: AstIdent
xIdent = local "x" 0
yIdent = local "x1" 0

lifted, intRep :: AstRep
lifted = AstRep "lifted"
intRep = AstRep "int"

outerBinder, innerBinder :: AstBinder
outerBinder = AstBinder (local "wild" 0) [lifted] Nothing
innerBinder = AstBinder (local "wild1" 0) [lifted] Nothing

xBinder, yBinder :: AstBinder
xBinder = AstBinder xIdent [intRep] Nothing
yBinder = AstBinder yIdent [intRep] Nothing

maxBoundCall, minBoundCall :: AstExpr
maxBoundCall = AstApp maxBoundIdent [AstVar dictIdent]
minBoundCall = AstApp minBoundIdent [AstVar dictIdent]

probeIdent :: AstIdent
probeIdent = global "ReNested" "observe"

terminalBody, noOuterUse, nestedBody, noOuterUseBody, badDictionaryBody, outerOnly,
  multipleOuterAlts, badPatternRep, badCaseBinderRep, badCalleeBody :: AstExpr
terminalBody = AstApp probeIdent [AstVar xIdent, AstVar yIdent]
noOuterUse = AstApp probeIdent [AstVar yIdent]
nestedBody = AstCase maxBoundCall outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] terminalBody])]
noOuterUseBody = AstCase maxBoundCall outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] noOuterUse])]
badDictionaryBody = AstCase
  (AstApp maxBoundIdent [AstVar (global "GHC.Internal.Enum" "$fBoundedWord")])
  outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] terminalBody])]
outerOnly = AstCase maxBoundCall outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder] terminalBody]
multipleOuterAlts = AstCase maxBoundCall outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder] nestedBody, AstAlt (DataAlt intCon) [xBinder] nestedBody]
badPatternRep = AstCase maxBoundCall outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [AstBinder xIdent [lifted] Nothing]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] terminalBody])]
badCaseBinderRep = AstCase maxBoundCall (AstBinder (local "wild" 0) [intRep] Nothing)
  (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] terminalBody])]
badCalleeBody = AstCase (AstApp (global "GHC.Internal.Enum" "otherBound") [AstVar dictIdent])
  outerBinder (AlgAlt intTycon)
  [AstAlt (DataAlt intCon) [xBinder]
    (AstCase minBoundCall innerBinder (AlgAlt intTycon)
      [AstAlt (DataAlt intCon) [yBinder] terminalBody])]

dictExternal :: AstExternal
dictExternal = AstExternal dictIdent 0 "absent" "other" (Just [lifted]) Nothing

external :: AstIdent -> Integer -> String -> AstExternal
external ident arity details = AstExternal ident arity "absent" details (Just [lifted]) Nothing

baseDoc :: AstDoc
baseDoc = AstDoc "2.2-draft" unit modul [] [] [intConstructor]
  [AstTycon intTycon [(intCon, 1)]]
  [ external maxBoundIdent 1 "class-op"
  , external minBoundIdent 1 "class-op"
  , dictExternal
  ]

nestedDoc :: AstDoc
nestedDoc = docWithBody nestedBody

mkDoc :: AstRhs -> AstDoc
mkDoc rhs = baseDoc
  { astItems = [AstBindGroup False [AstBind (AstBinder mainIdent [lifted] (Just True)) rhs]] }

docWithBody :: AstExpr -> AstDoc
docWithBody body = mkDoc (AstClosure "updatable" "caf" [] [] body (Just [lifted]) Nothing)

global :: String -> String -> AstIdent
global owner name = AstIdent BindingEntity
  (Just (if owner == modul then unit else "ghc-internal"))
  (Just owner) "v" name Nothing Nothing

local :: String -> Integer -> AstIdent
local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

externalId :: AstExternal -> AstIdent
externalId (AstExternal ident _ _ _ _ _) = ident
