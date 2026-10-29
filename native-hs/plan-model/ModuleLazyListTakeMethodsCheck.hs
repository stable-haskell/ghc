-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound method geometry checks. The small ModuleRequest below is
-- deliberately a fixture for this unit seam; it is not producer acceptance.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleLazyListTakeMethods
import ModuleLazyListTakePlan
import ModulePrivateInfo (PrivateInfo (..))
import ModuleProduce (bindingPlacement)
import ModuleRequest

main :: IO ()
main = do
  raw <- readFile "tests/e2e/fixtures/upstream-cgrun006/Main.jstg.json"
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  let entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
      lengthId = global "GHC.Internal.Data.Foldable" "length"
      dictionaryId = global "GHC.Internal.Data.Foldable" "$fFoldableList"
      takeId = global "GHC.Internal.List" "take"
      constructors = lazyListTakeSourceConstructors doc
  plan <- either fail pure (lowerLazyListTakePlan doc constructors entry)
  let ones = lazyListTakeCycleHead plan
      ones1 = lazyListTakeCycleTail plan
  headWord <- either fail pure
    (sourceIntStaticWord doc ones (lazyListTakeIntConstructor plan))
  (baseLabel, blockLabels, _) <- either fail pure (bindingPlacement doc entry)
  unless (blockLabels == [baseLabel, baseLabel + 1])
    (fail "captured owner must have one primary and one private method label")
  let privateLabel = baseLabel + 1
      refs = lazyListTakeRefs plan
      private = PrivateInfo entry (lazyListTakePrivateThunk plan)
        (lazyListTakePrivatePath plan) privateLabel (fromInteger privateLabel)
      alt = RefLetBodyAlt entry baseLabel Thunk 0 (fromInteger baseLabel)
        refs [] [] ["lifted"] [private]
      ownerBinding = ModuleBinding entry LM.KindCaf (Just baseLabel)
        Nothing Nothing Nothing Nothing Nothing refs Nothing
        (Just (BodyInfo ("b" ++ show baseLabel ++ ".info") [] [] Nothing))
      headBinding = ModuleBinding ones LM.KindStatic Nothing Nothing Nothing Nothing
        Nothing Nothing [lazyListTakeIntConstructor plan] Nothing Nothing
      cycleBinding = ModuleBinding ones1 LM.KindStatic Nothing Nothing Nothing Nothing
        Nothing Nothing [lazyListTakeListConstructor plan, ones, ones1] Nothing Nothing
      statics =
        [ LM.StaticEntry lengthId "closure"
        , LM.StaticEntry dictionaryId "closure"
        , LM.StaticEntry takeId "closure"
        , LM.StaticEntry ones "static"
        , LM.StaticEntry ones1 "static"
        ]
      headDefinition = LM.StaticDef ones (lazyListTakeIntConstructor plan)
        [LM.ArgWord (show headWord)]
      cycleDefinition = LM.StaticDef ones1 (lazyListTakeListConstructor plan)
        [LM.ArgStatic ones "binding", LM.ArgStatic ones1 "binding"]
      req = ModuleRequest "main" "Main" docHash srcHash [] Nothing [] statics
        [headDefinition, cycleDefinition] constructors [] [ownerBinding, headBinding, cycleBinding]
        [entry, ones, ones1] [] [] [alt]
      wrongPrivateAlt = case alt of
        RefLetBodyAlt{} -> alt {rbaPrivateInfos = [private {piPath = [0]}]}
        _ -> alt
  methods <- either fail pure (lowerLazyListTakeMethods doc req alt)
  (ownerMethod, privateMethod) <- case methods of
    [owner, privateMethod_] -> pure (owner, privateMethod_)
    _ -> fail "method lowering must return one owner and one private method"
  assert "primary and private source labels are consecutive"
    (map fmName methods == ["b" ++ show baseLabel, "b" ++ show privateLabel])
  assert "private_infos0 wire path names the allocating root Let while typed RHS path remains separate"
    (piPath private == [] && lazyListTakePrivateSourcePath plan == [LetRhsAt 0])
  count12Plan <- either fail pure
    (lowerLazyListTakePlan (mapI13To12 doc) constructors entry)
  count12Methods <- either fail pure
    (lowerLazyListTakeMethods (mapI13To12 doc) req alt)
  assert "method uses a changed source count instead of the captured example constant"
    (lazyListTakeIntWord count12Plan == 12
      && case count12Methods of
        [_, private12] -> count (FLdcLong 12) (fmCode private12) == 1
          && count (FLdcLong 13) (fmCode private12) == 0
        _ -> False)
  renamedDoc <- either fail pure (parseJson (renameFixtureIds raw) >>= readAstDoc)
  renamedPlan <- either fail pure (lowerLazyListTakePlan renamedDoc constructors entry)
  let renamedHead = lazyListTakeCycleHead renamedPlan
      renamedTail = lazyListTakeCycleTail renamedPlan
      renamedRefs = lazyListTakeRefs renamedPlan
      renamedPrivate = private
        { piLocal = lazyListTakePrivateThunk renamedPlan
        , piPath = lazyListTakePrivatePath renamedPlan
        }
      renamedAlt = case alt of
        RefLetBodyAlt{} -> alt {rbaRefs = renamedRefs, rbaPrivateInfos = [renamedPrivate]}
        _ -> alt
      renamedOwner = ownerBinding {mbRefs = renamedRefs}
      renamedHeadBinding = headBinding {mbId = renamedHead}
      renamedCycle = cycleBinding
        { mbId = renamedTail
        , mbRefs = [lazyListTakeListConstructor renamedPlan, renamedHead, renamedTail]
        }
      renamedHeadDefinition = LM.StaticDef renamedHead
        (lazyListTakeIntConstructor renamedPlan) [LM.ArgWord (show headWord)]
      renamedRequest = req
        { mrStatics = take 3 statics ++
            [LM.StaticEntry renamedHead "static", LM.StaticEntry renamedTail "static"]
        , mrStaticDefs = [renamedHeadDefinition,
            LM.StaticDef renamedTail (lazyListTakeListConstructor renamedPlan)
              [LM.ArgStatic renamedHead "binding", LM.ArgStatic renamedTail "binding"]]
        , mrBindings = [renamedOwner, renamedHeadBinding, renamedCycle]
        , mrInventory = [entry, renamedHead, renamedTail]
        , mrBodyAlts = [renamedAlt]
        }
  renamedMethods <- either fail pure
    (lowerLazyListTakeMethods renamedDoc renamedRequest renamedAlt)
  assert "renamed static knot and local binders remain source-derived through method lowering"
    (LM.identName renamedHead == "streamHead" && LM.identName renamedTail == "streamCycle"
      && identName (lazyListTakePrivateThunk renamedPlan) == "delayedLocal"
      && length renamedMethods == 2)
  assert "method identity, source hashes, locals, and thunk infos bind to request"
    (all (\method -> fmBinding method == entry && fmOwner method == "hs/main/Main"
      && fmDescriptor method == refDescriptor && fmDocHash method == docHash
      && fmSrcHash method == srcHash && fmMaxLocals method == 3) methods
      && map fmInfos methods ==
        [ [MethodInfo (fromInteger baseLabel) Thunk ("b" ++ show baseLabel) 0 0 0 0 0 False]
        , [MethodInfo (fromInteger privateLabel) Thunk ("b" ++ show privateLabel) 0 0 0 0 0 False]
        ])
  let ownerCode = fmCode ownerMethod
      privateCode = fmCode privateMethod
  assert "owner reserves exactly one pending REF frame before ordinary Thunk allocation"
    (reserveCount ownerCode == Just 2
      && count (FNew "ghcjvm.rts.Thunk") ownerCode == 1
      && count (FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;") ownerCode == 1
      && count (FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V") ownerCode == 1
      && count (FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V") ownerCode == 1)
  assert "owner loads source length/dictionary statics then returns apply status"
    (containsSubsequence (loadStatic "hs/main/Main" 0 ++ loadStatic "hs/main/Main" 1
      ++ [applyRef, FIReturn]) ownerCode)
  assert "private method charges I# only after successful construction and queues the source cycle tail"
    (reserveCount privateCode == Just 2
      && count (FNew "ghcjvm.rts.Con$W1") privateCode == 1
      && count (FLdcLong 13) privateCode == 1
      && count (FLdcLong 16) privateCode == 1
      && count (chargeAfterSuccess) privateCode == 1
      && containsSubsequence (loadStatic "hs/main/Main" 4 ++ [pushR, applyFrame, pushInfo]) privateCode
      && count applyRef privateCode == 1
      && last privateCode == FIReturn)
  assert "private method keeps I# in a physical local through apply and never pushes it as a raw stack root"
    (containsSubsequence [FStoreRef 2, FLoadRef 1] privateCode
      && not (containsSubsequence [FLoadRef 1, FLoadRef 2, pushR] privateCode))
  assert "source constructor index selects I# and methods use exact source function statics"
    (lazyListTakeIntConstructorIndex plan == 1
      && containsSubsequence (loadStatic "hs/main/Main" 2 ++ [FLoadRef 2, applyRef]) privateCode)
  assert "wrong constructor request order refuses"
    (isLeft (lowerLazyListTakeMethods doc req {mrConstructors = reverse constructors} alt))
  assert "private path cannot be rebound to another AST local"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBodyAlts = [wrongPrivateAlt]} wrongPrivateAlt))
  assert "source recursive static cannot borrow a closure lifetime"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrStatics = take 4 statics ++ [LM.StaticEntry ones1 "closure"]} alt))
  assert "owner refs cannot omit take or the cyclic static"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBodyAlts = [alt {rbaRefs = take 3 refs}]} (alt {rbaRefs = take 3 refs})))
  assert "owner binding refs retain the private body's transitive callees and static"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBindings = ownerBinding {mbRefs = [lengthId, dictionaryId]} : [headBinding, cycleBinding]} alt))
  assert "request head I# word remains joined to its source static payload"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrStaticDefs = LM.StaticDef ones (lazyListTakeIntConstructor plan)
        [LM.ArgWord (show (headWord + 1))] : [cycleDefinition]} alt))
  putStrLn "ModuleLazyListTakeMethodsCheck: source-bound method geometry passed; request fixture is not producer acceptance"
  where
    docHash = "cgrun006-method-check-doc"
    srcHash = "cgrun006-method-check-source"
    fiber = "ghcjvm.rts.Fiber"
    applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
    pushR = FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
    applyFrame = FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
    pushInfo = FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
    chargeAfterSuccess = FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
    reserveCount code = case
      [refs | FLoadRef 1 : FLdcInt 0 : FLdcInt refs : FInvokeVirtual o n d : _ <- tails code
        , (o,n,d)==(fiber,"reserve","(II)Z")] of
      [one] -> Just one
      _ -> Nothing
    count wanted = length . filter (== wanted)
    containsSubsequence needle haystack = any (needle `prefixOf`) (tails haystack)
    prefixOf [] _ = True
    prefixOf _ [] = False
    prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys
    tails [] = [[]]
    tails xs@(_:rest) = xs : tails rest
    renameFixtureIds = replaceAll "\"entity\":\"binding\",\"name\":\"main_sat\",\"ns\":\"v\",\"ord\":0"
        "\"entity\":\"binding\",\"name\":\"delayedLocal\",\"ns\":\"v\",\"ord\":0"
      . replaceAll "\"entity\":\"binding\",\"name\":\"main_sat\",\"ns\":\"v\",\"ord\":1"
        "\"entity\":\"binding\",\"name\":\"countLocal\",\"ns\":\"v\",\"ord\":1"
      . replaceAll "\"name\":\"ones1\"" "\"name\":\"streamCycle\""
      . replaceAll "\"name\":\"ones\"" "\"name\":\"streamHead\""
    replaceAll needle replacement = go
      where
        go [] = []
        go input@(char:rest)
          | needle `isPrefixOf` input = replacement ++ go (drop (length needle) input)
          | otherwise = char : go rest
    loadStatic owner slot =
      [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]
    refDescriptor = "(Lghcjvm/rts/Fiber;)I"
    assert label condition = unless condition (fail ("assertion failed: " ++ label))
    global modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing

sourceIntStaticWord :: AstDoc -> LM.Identity -> LM.Identity -> Either String Integer
sourceIntStaticWord doc key constructor = case
  [spelling | AstBindGroup False [AstBind binder (AstConRhs _ con
    [AstLitArg (NumberLiteral "int" spelling)] ticks)] <- astItems doc
    , fullBinding (binderIdent binder) == Just key
    , constructorKey con == Just constructor
    , ticks == Nothing || ticks == Just []] of
  [spelling] -> case reads spelling of
    [(value, "")] -> Right value
    _ -> Left "cycle head I# source word is not an integer"
  _ -> Left "cycle head source static must provide one I# INT word"
  where
    fullBinding (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
      | not (null unit) && not (null modul) && not (null name) =
          Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
    fullBinding _ = Nothing
    constructorKey (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
      | not (null unit) && not (null modul) && not (null name) =
          Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
    constructorKey _ = Nothing

mapI13To12 :: AstDoc -> AstDoc
mapI13To12 doc = doc {astItems = map mapItem (astItems doc)}
  where
    mapItem (AstBindGroup recursive binds) = AstBindGroup recursive (map mapBind binds)
    mapItem item@AstString{} = item
    mapBind (AstBind binder rhs) = AstBind binder (mapRhs rhs)
    mapRhs rhs = case rhs of
      closure@AstClosure{} -> closure {closureBody = mapExpr (closureBody closure)}
      AstConRhs ccs con [AstLitArg (NumberLiteral "int" "13")] ticks ->
        AstConRhs ccs con [AstLitArg (NumberLiteral "int" "12")] ticks
      other -> other
    mapExpr expr = case expr of
      AstLet recursive binds body -> AstLet recursive (map mapBind binds) (mapExpr body)
      AstLetNoEscape recursive binds body -> AstLetNoEscape recursive (map mapBind binds) (mapExpr body)
      AstCase scrut binder altType alts -> AstCase (mapExpr scrut) binder altType
        [AstAlt con binders (mapExpr body) | AstAlt con binders body <- alts]
      AstTick tick body -> AstTick tick (mapExpr body)
      other -> other
