-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Captured-source facts and refusal controls for boxed Float bitcast cases.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import FinishedMethod
import ModuleBoxedFpCaseLower
import ModuleRequest
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  unless (length args <= 1) (fail "usage: ModuleBoxedFpCaseLowerCheck [actual-module-request.json]")
  raw <- readFile "native-hs/plan/fixtures/plan-model/boxed-fp-case/Main.jstg.json"
  doc <- right "captured boxed Float source" (parseJson raw >>= readAstDoc)
  source <- case findBoxedFpCases doc of
    [one] -> pure one
    found -> fail ("expected one source-proven boxed Float body, got " ++ show (length found))
  assert "source is the exact 1-LSB Float payload" (bfcFloatBits source == "00000001")
  assert "source entry stays in its captured module"
    (LM.identModule (bfcEntry source) == "Main" && LM.identUnit (bfcEntry source) == "main")
  assert "boxed Float static identity is source derived"
    (LM.identName (bfcStaticFloat source) == "edge")
  assert "tail is source itos plus source empty-list constructor"
    (LM.identName (bfcItos source) == "itos" && LM.identName (bfcNil source) == "[]")
  assert "exact source body remains admitted" (boxedFpCaseShape doc (bfcEntry source))
  let (request, alternative) = requestFor source
      provided = map mbId (mrBindings request)
        ++ map LM.staticEntryId (mrStatics request)
        ++ map LM.ctorId (mrConstructors request)
      imported = map LM.importId (mrImports request)
  right "body alternative contract" (validateBodyAlt request provided imported alternative)
  methods <- right "lower captured boxed Float body" (lowerBoxedFpCaseMethods doc request alternative)
  assert "lowerer emits one ordinary CAF entry with no return point"
    (map fmName methods == ["b0"] && map (map miKind . fmInfos) methods == [[Thunk]])
  mapM_ (\method -> right "finished method contract"
    (validateFinishedMethod [bfcEntry source] [(bfcEntry source, 0)] methods method)) methods
  assert "CAF uses raw word lane and generic Word apply"
    (case methods of
      [method] -> FCheckCast "ghcjvm.rts.Con$W1" `elem` fmCode method
        && FLdcLong 4294967295 `elem` fmCode method
        && FLAnd `elem` fmCode method
        && FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" `elem` fmCode method
      _ -> False)
  case lowerBoxedFpCaseMethods doc request
      (alternative {rbaKind = Function}) of
    Left why -> assert "function kind cannot replace source CAF" (why == "boxed Float body alternative disagrees with its source CAF references")
    Right _ -> fail "wrong source entry kind unexpectedly lowered"
  let wrongPayload = request {mrStaticDefs = [LM.StaticDef (bfcStaticFloat source) fConId [LM.ArgWord "2"]]}
  case lowerBoxedFpCaseMethods doc wrongPayload alternative of
    Left why -> assert "forged request payload refuses" (why == "boxed Float static request definition differs from source F# payload")
    Right _ -> fail "forged request payload unexpectedly lowered"
  let wrongKindDuplicate = request {mrStatics = mrStatics request
        ++ [LM.StaticEntry (bfcStaticFloat source) "caf"]}
  case lowerBoxedFpCaseMethods doc wrongKindDuplicate alternative of
    Left why -> assert "wrong-kind duplicate static row remains visible"
      (why == "boxed Float source has duplicate static rows: " ++ LM.identityKey (bfcStaticFloat source))
    Right _ -> fail "wrong-kind duplicate static row unexpectedly lowered"
  refuses "incompatible duplicate F# constructor is visible"
    "boxed Float F# constructor source declaration is duplicate or incompatible"
    (doc {astConstructors = astConstructors doc ++ [AstConstructor fCon fTycon 1 0 (FieldReps [])]})
  refuses "changed static payload is rejected"
    "boxed Float static payload: static FP bits need exact-width lowercase hexadecimal"
    (replaceStatic doc (FloatBits "zz"))
  refuses "entry duplicate with a non-closure RHS is visible"
    "boxed Float case entry is not unique in the source document"
    (duplicateEntry doc source)
  case args of
    [path] -> checkActualRequest path doc source
    [] -> pure ()
    _ -> pure ()
  putStrLn "ModuleBoxedFpCaseLowerCheck: captured source and refusal controls passed"
  where
    assert label ok = unless ok (fail label)
    refuses label expected doc = case findBoxedFpCases doc of
      [] -> do
        -- Resolve the same source identity from the original capture by finding
        -- the entry carried by its successful source proof before mutation.
        original <- readFile "native-hs/plan/fixtures/plan-model/boxed-fp-case/Main.jstg.json"
        base <- right "base capture" (parseJson original >>= readAstDoc)
        source <- case findBoxedFpCases base of
          [one] -> pure one
          _ -> fail "base capture lost its unique accepted source"
        case analyzeBoxedFpCase doc (bfcEntry source) of
          Left got -> assert (label ++ ": " ++ got) (got == expected)
          Right _ -> fail (label ++ ": unexpectedly admitted")
      _ -> fail (label ++ ": malformed source was still discovered as supported")
    right label = either (fail . ((label ++ ": ") ++)) pure

checkActualRequest :: FilePath -> AstDoc -> BoxedFpCaseSource -> IO ()
checkActualRequest path doc source = do
  raw <- readFile path
  request <- right "actual produced module request" (parseModuleRequest raw)
  alternative <- case [alt | alt <- mrBodyAlts request, rbaIdent alt == bfcEntry source] of
    [one] -> pure one
    rows -> fail ("actual request has " ++ show (length rows) ++ " alternatives for the captured CAF")
  let provided = map mbId (mrBindings request)
        ++ map LM.staticEntryId (mrStatics request)
        ++ map LM.ctorId (mrConstructors request)
      imported = map LM.importId (mrImports request)
      labels = [(mbId binding, label) | binding <- mrBindings request, Just label <- [mbLabel binding]]
        ++ [(rbaIdent alt, crLabel resume) | alt <- mrBodyAlts request, resume <- bodyAltResumes alt]
  right "actual body alternative" (validateBodyAlt request provided imported alternative)
  let unrelatedInfoImports = filter (`elem` [bfcItos source, bfcNil source]) imported
  assertIO "actual generic Apply route has no invented itos/[] Info imports" (null unrelatedInfoImports)
  methods <- right "lower actual produced request" (lowerBoxedFpCaseMethods doc request alternative)
  mapM_ (\method -> right "actual finished method contract"
    (validateFinishedMethod (map mbId (mrBindings request)) labels methods method)) methods
  assertIO "actual request lowers to exactly one source CAF method" (length methods == 1)
  where
    right label = either (fail . ((label ++ ": ") ++)) pure
    assertIO label ok = unless ok (fail label)

requestFor :: BoxedFpCaseSource -> (ModuleRequest, RefBodyAlt)
requestFor source = (request, alternative)
  where
    entry = bfcEntry source
    refs = [bfcStaticFloat source, bfcItos source, bfcNil source]
    alternative = RefBodyAlt entry 0 Thunk 0 0 refs [] [] ["lifted"]
    binding = ModuleBinding entry LM.KindCaf (Just 0) Nothing Nothing Nothing Nothing Nothing refs Nothing
      (Just (BodyInfo "b0.info" [] [] Nothing))
    request = ModuleRequest
      { mrUnit = LM.identUnit entry
      , mrModule = LM.identModule entry
      , mrDocHash = "fixture-doc"
      , mrSrcHash = "fixture-source"
      , mrBlockEntries = [entry]
      , mrProgramEntry = Nothing
      , mrImports = []
      , mrStatics =
          [ LM.StaticEntry (bfcStaticFloat source) "static"
          , LM.StaticEntry (bfcItos source) "closure"
          , LM.StaticEntry (bfcNil source) "static"
          ]
      , mrStaticDefs = [LM.StaticDef (bfcStaticFloat source) fConId [LM.ArgWord "1"]]
      , mrConstructors = [LM.Constructor fConId (bfcFloatConstructorTag source) ["float"]]
      , mrLiterals = []
      , mrBindings = [binding]
      , mrInventory = [entry]
      , mrRefusedBindings = []
      , mrRefusedRefs = []
      , mrBodyAlts = [alternative]
      }

fCon, fTycon :: AstIdent
fCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "F#" Nothing Nothing
fTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Float" Nothing Nothing

fConId :: LM.Identity
fConId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "F#" "d" Nothing Nothing

replaceStatic :: AstDoc -> AstLiteral -> AstDoc
replaceStatic doc literal = doc {astItems = map updateItem (astItems doc)}
  where
    updateItem (AstBindGroup rec binds) = AstBindGroup rec (map updateBind binds)
    updateItem item = item
    updateBind (AstBind binder (AstConRhs ccs con _ args))
      | identName (binderIdent binder) == "edge" =
          AstBind binder (AstConRhs ccs con [AstLitArg literal] args)
    updateBind bind = bind

duplicateEntry :: AstDoc -> BoxedFpCaseSource -> AstDoc
duplicateEntry doc source = doc {astItems = astItems doc ++ [AstBindGroup False
  [AstBind (AstBinder entry [AstRep "lifted"] (Just True))
    (AstConRhs "dont-care" fCon [AstLitArg (FloatBits "00000001")] Nothing)]]}
  where
    entry = AstIdent BindingEntity (Just (LM.identUnit (bfcEntry source)))
      (Just (LM.identModule (bfcEntry source))) "v" (LM.identName (bfcEntry source))
      (LM.identParent (bfcEntry source)) (fmap fromIntegral (LM.identOrd (bfcEntry source)))
