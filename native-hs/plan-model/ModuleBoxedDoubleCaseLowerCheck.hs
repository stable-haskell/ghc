-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Captured Double64 source facts, lowering and refusal controls.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleBoxedDoubleCaseLower
import ModuleRequest
import StaticFpPayload (staticFpPayloadFor)

main :: IO ()
main = do
  raw <- readFile "native-hs/plan-model/fixtures/boxed-double-case/Main.jstg.json"
  doc <- right "captured boxed Double source" (parseJson raw >>= readAstDoc)
  source <- case findBoxedDoubleCases doc of
    [one] -> pure one
    found -> fail ("expected one source-proven boxed Double body, got " ++ show (length found))
  assert "source is the exact min-subnormal Double payload"
    (bdcDoubleBits source == "0000000000000001")
  assert "D# layout/tag comes from source" (bdcConstructorTag source == 1)
  assert "tail uses the exact Word64-to-Integer and show functions"
    (LM.identName (bdcFromWord64 source) == "integerFromWord64#"
      && LM.identName (bdcShowsPrec source) == "$w$cshowsPrec2")
  assert "exact captured source remains admitted" (boxedDoubleCaseShape doc (bdcEntry source))
  (request, alternative) <- right "synthetic source request" (requestFor source)
  let provided = map mbId (mrBindings request)
        ++ map LM.staticEntryId (mrStatics request)
        ++ map LM.ctorId (mrConstructors request)
      imported = map LM.importId (mrImports request)
  right "body alternative contract" (validateBodyAlt request provided imported alternative)
  methods <- right "lower captured Double body" (lowerBoxedDoubleCaseMethods doc request alternative)
  assert "emits one CAF entry and exactly one return point"
    (map fmName methods == ["b0", "b1"]
      && map (map miKind . fmInfos) methods == [[Thunk], [ReturnPoint]])
  mapM_ (\method -> right "finished method contract"
    (validateFinishedMethod [bdcEntry source]
      [(bdcEntry source, 0), (bdcEntry source, 1)] methods method)) methods
  assert "entry reads the complete raw 64-bit payload without masking"
    (case methods of
      [entry, _] -> FGetField "ghcjvm.rts.Con$W1" "w0" "J" `elem` fmCode entry
        && FStoreWord 2 `elem` fmCode entry
        && FLdcLong 4294967295 `notElem` fmCode entry
      _ -> False)
  assert "aastore receives array/index/static-value in JVM operand order"
    (case methods of
      [entry, _] -> [FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",FLdcInt 0
        ,FLoadRef 0,FGetField "hs/main/Main" "statics" "[Ljava/lang/Object;",FLdcInt 0,FArrayLoad,FArrayStore] `isInfixOf` fmCode entry
      _ -> False)
  assert "Integer result stays rooted for source formatter application"
    (case methods of
      [_, resume] -> countApplyWord (fmCode resume) == 1
        && FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;" `elem` fmCode resume
      _ -> False)
  refusesLower "incorrect CAF lane refuses"
    "boxed Double body alternative disagrees with its source CAF references"
    doc request (alternative {rbaKind = Function})
  let wrongPayload = request {mrStaticDefs = [LM.StaticDef (bdcStaticDouble source) dConId [LM.ArgWord "2"]]}
  refusesLower "request Double bits are source checked"
    "boxed Double static request definition differs from source D# payload"
    doc wrongPayload alternative
  let missingWord64Import = request {mrImports = filter
        ((/= bdcFromWord64 source) . LM.importId) (mrImports request)}
  refusesLower "source Word64 import contract is required"
    "boxed Double integerFromWord64# import differs from source call"
    doc missingWord64Import alternative
  let wrongKindDuplicate = request {mrStatics = mrStatics request
        ++ [LM.StaticEntry (bdcStaticDouble source) "caf"]}
  refusesLower "wrong-kind duplicate static remains visible"
    ("boxed Double source has duplicate static rows: " ++ LM.identityKey (bdcStaticDouble source))
    doc wrongKindDuplicate alternative
  refuses "incompatible duplicate D# declaration refuses"
    "boxed Double D# source declaration is duplicate or incompatible"
    (doc {astConstructors = astConstructors doc ++ [AstConstructor dCon dTycon 1 0 (FieldReps [])]})
  refuses "malformed Double source payload refuses"
    "boxed Double static payload: static FP bits need exact-width lowercase hexadecimal"
    (replaceStatic doc source (DoubleBits "xyz"))
  putStrLn "ModuleBoxedDoubleCaseLowerCheck: captured source and refusal controls passed"
  where
    assert label ok = unless ok (fail label)
    right label = either (fail . ((label ++ ": ") ++)) pure
    refuses label expected doc = case findBoxedDoubleCases doc of
      [] -> do
        baseRaw <- readFile "native-hs/plan-model/fixtures/boxed-double-case/Main.jstg.json"
        base <- right "base capture" (parseJson baseRaw >>= readAstDoc)
        original <- case findBoxedDoubleCases base of
          [one] -> pure one
          _ -> fail "base Double capture lost its unique source"
        case analyzeBoxedDoubleCase doc (bdcEntry original) of
          Left got -> assert (label ++ ": " ++ got) (got == expected)
          Right _ -> fail (label ++ ": unexpectedly admitted")
      _ -> fail (label ++ ": malformed source was still admitted")
    refusesLower label expected doc request alt = case lowerBoxedDoubleCaseMethods doc request alt of
      Left got -> assert (label ++ ": " ++ got) (got == expected)
      Right _ -> fail (label ++ ": unexpectedly lowered")

countApplyWord :: [FinishedOp] -> Int
countApplyWord = length . filter (== FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
  "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")

requestFor :: BoxedDoubleCaseSource -> Either String (ModuleRequest, RefBodyAlt)
requestFor source = do
  payload <- staticFpPayloadFor "double" (DoubleBits (bdcDoubleBits source))
  let entry = bdcEntry source
      refs = [bdcStaticDouble source, bdcFromWord64 source, bdcShowsPrec source, bdcNil source]
      alternative = RefCaseBodyAlt entry 0 Thunk 0 0 refs [] [] ["lifted"] [CaseResume 1 1 0]
      binding = ModuleBinding entry LM.KindCaf (Just 0) Nothing Nothing Nothing Nothing Nothing refs Nothing
        (Just (BodyInfo "b0.info" [] [] (Just entry)))
      request = ModuleRequest
        { mrUnit = LM.identUnit entry
        , mrModule = LM.identModule entry
        , mrDocHash = "fixture-doc"
        , mrSrcHash = "fixture-source"
        , mrBlockEntries = [entry]
        , mrProgramEntry = Nothing
        , mrImports =
            [ LM.Import (bdcFromWord64 source) 1 ["word64"] (Just ["lifted"])
            , LM.Import (bdcShowsPrec source) 3 ["int", "lifted", "lifted"] (Just ["lifted"])
            ]
        , mrStatics =
            [ LM.StaticEntry (bdcStaticDouble source) "static"
            , LM.StaticEntry (bdcFromWord64 source) "closure"
            , LM.StaticEntry (bdcShowsPrec source) "closure"
            , LM.StaticEntry (bdcNil source) "static"
            ]
        , mrStaticDefs = [LM.StaticDef (bdcStaticDouble source) dConId [payload]]
        , mrConstructors = [LM.Constructor dConId (bdcConstructorTag source) ["double"]]
        , mrLiterals = []
        , mrBindings = [binding]
        , mrInventory = [entry]
        , mrRefusedBindings = []
        , mrRefusedRefs = []
        , mrBodyAlts = [alternative]
        }
  pure (request, alternative)

dCon, dTycon :: AstIdent
dCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "D#" Nothing Nothing
dTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Double" Nothing Nothing

dConId :: LM.Identity
dConId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "D#" "d" Nothing Nothing

replaceStatic :: AstDoc -> BoxedDoubleCaseSource -> AstLiteral -> AstDoc
replaceStatic doc source literal = doc {astItems = map updateItem (astItems doc)}
  where
    updateItem (AstBindGroup rec binds) = AstBindGroup rec (map updateBind binds)
    updateItem item = item
    updateBind (AstBind binder (AstConRhs ccs con _ args))
      | toGlobalIdentity (binderIdent binder) == Just (bdcStaticDouble source) =
          AstBind binder (AstConRhs ccs con [AstLitArg literal] args)
    updateBind bind = bind
    toGlobalIdentity (AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordinal) =
      Just (LM.Identity "binding" unit modul name ns (fmap fromInteger ordinal) parent)
    toGlobalIdentity _ = Nothing
