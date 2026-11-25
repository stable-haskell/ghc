-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Producer-to-envelope checks for cgrun006's closed lazy-list take thunk.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (elemIndex, isPrefixOf)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleEnvelope
import ModuleLazyListTakeMethods
import ModuleLazyListTakePlan
import ModulePrivateInfo (PrivateInfo (..))
import ModuleProduce (ProducedModule (pmRequest), bindingPlacement, produceModule)
import ModuleRequest

global :: String -> String -> LM.Identity
global modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing

main :: IO ()
main = do
  args <- getArgs
  output <- case args of
    [] -> pure Nothing
    [directory] -> pure (Just directory)
    _ -> fail "usage: lazy-list-take-methods-check [output-directory]"
  raw <- readFile "tests/e2e/fixtures/upstream-cgrun006/Main.jstg.json"
  value <- either fail pure (parseJson raw)
  doc <- either fail pure (readAstDoc value)
  produced <- either fail pure (produceModule doc docHash sourceHash [])
  let req = pmRequest produced
  decoded <- either fail pure (parseModuleRequest (encodeModuleRequest req))
  assert "whole-module request round-trips exactly" (decoded == req)
  either fail pure (validateSourceModuleRequest doc req)
  plan <- either fail pure (lowerLazyListTakePlan doc (mrConstructors req) entry)
  let cycleTail = lazyListTakeCycleTail plan
      lengthId = global "GHC.Internal.Data.Foldable" "length"
      dictionaryId = global "GHC.Internal.Data.Foldable" "$fFoldableList"
      takeId = global "GHC.Internal.List" "take"
  alt <- case [a | a@RefLetBodyAlt{} <- mrBodyAlts req, rbaIdent a == entry] of
    [one] -> pure one
    _ -> fail "actual producer must emit exactly one cgrun006 RefLetBodyAlt"
  private <- case bodyAltPrivateInfos alt of
    [one] -> pure one
    _ -> fail "actual producer private context must contain exactly one row"
  (baseLabel, blockLabels, _) <- either fail pure (bindingPlacement doc entry)
  lengthSlot <- maybe (fail "actual request omitted source length static") pure
    (elemIndex lengthId (map LM.staticEntryId (mrStatics req)))
  dictionarySlot <- maybe (fail "actual request omitted source dictionary static") pure
    (elemIndex dictionaryId (map LM.staticEntryId (mrStatics req)))
  takeSlot <- maybe (fail "actual request omitted source take static") pure
    (elemIndex takeId (map LM.staticEntryId (mrStatics req)))
  cycleSlot <- maybe (fail "actual request omitted recursive cycle static") pure
    (elemIndex cycleTail (map LM.staticEntryId (mrStatics req)))
  direct <- either fail pure (lowerLazyListTakeMethods doc req alt)
  let privateDeclarations = [(piOwner private, piLabel private)]
      providedBindings = map mbId (mrBindings req)
      methodLabels = [(fmBinding method, toInteger (miIndex info))
        | method <- direct, info <- fmInfos method]
      carrier methods method = validateFinishedMethodWithPrivateInfos
        privateDeclarations providedBindings methodLabels methods method
  case direct of
    [owner, privateMethod] -> do
      assert "finished-method carrier accepts the declared source private thunk"
        (not (isLeft (carrier direct privateMethod)))
      assert "finished-method carrier rejects private reserve(4,0) for one REF frame"
        (isLeft (carrier [owner, privateMethod
          {fmCode = changePrivateReserve (fmCode privateMethod)}] privateMethod
          {fmCode = changePrivateReserve (fmCode privateMethod)}))
      assert "finished-method carrier rejects an extra pending REF frame"
        (isLeft (carrier [owner, privateMethod
          {fmCode = addPrivateFrame (fmCode privateMethod)}] privateMethod
          {fmCode = addPrivateFrame (fmCode privateMethod)}))
      assert "actual source placement reserves one public and one private method"
        (blockLabels == [baseLabel, baseLabel + 1]
          && map fmName direct == ["b" ++ show baseLabel, "b" ++ show (baseLabel + 1)])
      assert "private_infos0 names the allocating root Let with an empty path"
        (piPath private == [] && lazyListTakePrivatePath plan == [])
      assert "typed source proof keeps the private RHS path separate"
        (lazyListTakePrivateSourcePath plan == [LetRhsAt 0])
      assert "the emitted private thunk Info uses the producer's exact private label/index"
        (piLabel private == baseLabel + 1 && piInfoIndex private == fromInteger (baseLabel + 1)
          && case fmInfos privateMethod of
            [methodInfo] -> miIndex methodInfo == piInfoIndex private
            _ -> False)
      assert "method owner, descriptor, captured hashes, locals, and Info rows bind to the real request"
        (all (\method -> fmBinding method == entry && fmOwner method == "hs/main/Main"
          && fmDescriptor method == refDescriptor && fmDocHash method == docHash
          && fmSrcHash method == sourceHash && fmMaxLocals method == 3) direct
          && map fmInfos direct ==
            [ [MethodInfo (fromInteger baseLabel) Thunk ("b" ++ show baseLabel) 0 0 0 0 0 False]
            , [MethodInfo (fromInteger (baseLabel + 1)) Thunk ("b" ++ show (baseLabel + 1)) 0 0 0 0 0 False]
            ])
      assert "owner reserves one REF slot per private thunk and apply frame before construction"
        (reserveCount (fmCode owner) == Just 2
          && count (FNew "ghcjvm.rts.Thunk") (fmCode owner) == 1
          && count (FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V")
              (fmCode owner) == 1
          && count pushR (fmCode owner) == 1
          && count pushInfo (fmCode owner) == 1)
      assert "owner applies source length to the exact source dictionary static"
        (containsSubsequence (loadStatic "hs/main/Main" lengthSlot
          ++ loadStatic "hs/main/Main" dictionarySlot ++ [applyRef, FIReturn]) (fmCode owner))
      assert "private method charges exactly one I# only after successful construction"
        (reserveCount (fmCode privateMethod) == Just 2
          && count (FNew "ghcjvm.rts.Con$W1") (fmCode privateMethod) == 1
          && count (FLdcLong (lazyListTakeIntWord plan)) (fmCode privateMethod) == 1
          && count (FLdcLong 16) (fmCode privateMethod) == 1
          && count chargeAfterSuccess (fmCode privateMethod) == 1
          && count applyRef (fmCode privateMethod) == 1
          && count (FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;")
              (fmCode privateMethod) == 1)
      assert "private method keeps the I# in a Java scratch local and never as a raw explicit-stack root"
        (containsSubsequence [FStoreRef 2, FLoadRef 1] (fmCode privateMethod)
          && not (containsSubsequence [FLoadRef 1, FLoadRef 2, pushR]
            (fmCode privateMethod)))
      assert "private apply uses the captured take static and recursive tail slot"
        (containsSubsequence (loadStatic "hs/main/Main" cycleSlot
          ++ [pushR, FLoadRef 1,
              FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;",
              pushInfo, FLoadRef 1] ++ loadStatic "hs/main/Main" takeSlot
          ++ [FLoadRef 2, applyRef])
          (fmCode privateMethod))
    _ -> fail "source method lowering must return exactly the owner and private thunk"

  env <- either (fail . show) pure (produceEnvelopeNative docHash sourceHash value doc)
  assert "native envelope carries the source-derived private context"
    (envPrivateInfos env == [private])
  assert "full producer envelope methods exactly match source-bound method lowering"
    ([m | m <- envMethods env, fmBinding m == entry] == direct)
  assert "envelope remains bound to captured cgrun006 source and JSTG"
    (envDocHash env == docHash && envSrcHash env == sourceHash
      && length (envMethods env) == 4)

  -- Prove the emitter follows source payload and static identity rather than
  -- the captured count or the example's top-level names.
  count12Doc <- either fail pure (parseJson (mapI13To12Json raw) >>= readAstDoc)
  count12Produced <- either fail pure (produceModule count12Doc docHash sourceHash [])
  count12Req <- pure (pmRequest count12Produced)
  count12Plan <- either fail pure (lowerLazyListTakePlan count12Doc
    (mrConstructors count12Req) entry)
  count12Alt <- sourceAlt count12Req
  count12Methods <- either fail pure (lowerLazyListTakeMethods count12Doc count12Req count12Alt)
  assert "changing only the source count changes the emitted I# payload"
    (lazyListTakeIntWord count12Plan == 12
      && case count12Methods of
        [_, privateMethod] -> count (FLdcLong 12) (fmCode privateMethod) == 1
          && count (FLdcLong 13) (fmCode privateMethod) == 0
        _ -> False)

  renamedDoc <- either fail pure (parseJson (renameFixtureIds raw) >>= readAstDoc)
  renamedProduced <- either fail pure (produceModule renamedDoc docHash sourceHash [])
  let renamedReq = pmRequest renamedProduced
  renamedPlan <- either fail pure (lowerLazyListTakePlan renamedDoc
    (mrConstructors renamedReq) entry)
  renamedAlt <- sourceAlt renamedReq
  renamedMethods <- either fail pure (lowerLazyListTakeMethods renamedDoc renamedReq renamedAlt)
  assert "source-renamed static knot and local thunk survive real producer lowering"
    (LM.identName (lazyListTakeCycleHead renamedPlan) == "streamHead"
      && LM.identName (lazyListTakeCycleTail renamedPlan) == "streamCycle"
      && identName (lazyListTakePrivateThunk renamedPlan) == "delayedLocal"
      && length renamedMethods == 2)

  badPath <- case alt of
    RefLetBodyAlt{} -> pure (alt {rbaPrivateInfos = [private {piPath = [0]}]})
    _ -> fail "actual lazy-list owner must retain RefLetBodyAlt"
  let replaceAlt request replacement = request
        {mrBodyAlts = [if rbaIdent old == entry then replacement else old
                      | old <- mrBodyAlts request]}
  assert "private path cannot be rebound from the allocating root Let to its RHS"
    (isLeft (lowerLazyListTakeMethods doc (replaceAlt req badPath) badPath))
  assert "native source request validator rejects a non-root private allocation path"
    (isLeft (validateSourceModuleRequest doc (replaceAlt req badPath)))
  badPrivateOwner <- case alt of
    RefLetBodyAlt{} -> pure (alt {rbaPrivateInfos = [private {piOwner = entry {LM.identOrd = Just 1}}]})
    _ -> fail "actual lazy-list owner must retain RefLetBodyAlt"
  assert "private Info owner identity cannot be rebound to a different source ordinal"
    (isLeft (lowerLazyListTakeMethods doc (replaceAlt req badPrivateOwner) badPrivateOwner))
  badPrivateLocal <- case alt of
    RefLetBodyAlt{} -> pure (alt {rbaPrivateInfos = [private
      {piLocal = lazyListTakeIntCell plan}]})
    _ -> fail "actual lazy-list owner must retain RefLetBodyAlt"
  assert "private Info local identity cannot be rebound to the local count constructor"
    (isLeft (lowerLazyListTakeMethods doc (replaceAlt req badPrivateLocal) badPrivateLocal))
  assert "wrong constructor order is refused against source declarations"
    (isLeft (lowerLazyListTakeMethods doc req {mrConstructors = reverse (mrConstructors req)} alt))
  assert "recursive source static cannot borrow a closure lifetime"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrStatics = map (changeStaticKind cycleTail "closure") (mrStatics req)} alt))
  assert "request cannot drop the private body's transitive source refs"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBodyAlts = [alt {rbaRefs = take 2 (rbaRefs alt)}]}
      (alt {rbaRefs = take 2 (rbaRefs alt)})))
  assert "owner binding refs cannot omit private-body callees and the cycle static"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBindings = map (omitOwnerRefs entry lengthId dictionaryId) (mrBindings req)} alt))
  assert "request recursive static tail cannot be changed to its cycle head"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrStaticDefs = map (replaceCycleTail cycleTail (lazyListTakeCycleHead plan))
        (mrStaticDefs req)} alt))
  assert "request cycle-head payload remains joined to the source I# literal"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrStaticDefs = map (changeHeadWord (lazyListTakeCycleHead plan)) (mrStaticDefs req)} alt))
  assert "take external declaration cannot change from generic value to direct function profile"
    (isLeft (lowerLazyListTakeMethods (docWithFunctionTake doc) req alt))
  assert "request module identity cannot be changed independently of its source document"
    (isLeft (lowerLazyListTakeMethods doc req {mrModule = "Other"} alt))
  assert "empty request document-hash profile refuses"
    (isLeft (lowerLazyListTakeMethods doc req {mrDocHash = ""} alt))

  case output of
    Nothing -> pure ()
    Just directory -> do
      createDirectoryIfMissing True directory
      writeFile (directory </> "envelope.json") (encodeEnvelope env)
  putStrLn "ModuleLazyListTakeMethodsCheck: actual producer/envelope, source controls, and method geometry passed"
  where
    docHash = "9a306449d0b09ad8232f7a7e99669379b9030a058da16f6dda18dcd3292631b8"
    sourceHash = "8ebf6f7f55e1a67a8c5694ac73b5498c8d16ebc804b2000810850ed9fe5aea82"
    entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
    fiber = "ghcjvm.rts.Fiber"
    refDescriptor = "(Lghcjvm/rts/Fiber;)I"
    pushR = FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
    pushInfo = FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
    applyRef = FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
    chargeAfterSuccess = FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
    reserveCount code = case
      [refs | FLoadRef 1 : FLdcInt 0 : FLdcInt refs : FInvokeVirtual o n d : _ <- tails code
        , (o,n,d) == (fiber,"reserve","(II)Z")] of
      [one] -> Just one
      _ -> Nothing
    count wanted = length . filter (== wanted)
    containsSubsequence needle haystack = any (needle `prefixOf`) (tails haystack)
    prefixOf [] _ = True
    prefixOf _ [] = False
    prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys
    tails [] = [[]]
    tails xs@(_:rest) = xs : tails rest
    assert label condition = unless condition (fail ("assertion failed: " ++ label))
    loadStatic owner slot =
      [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]
    sourceAlt request = case [a | a@RefLetBodyAlt{} <- mrBodyAlts request, rbaIdent a == entry] of
      [one] -> pure one
      _ -> fail "actual producer must emit exactly one cgrun006 RefLetBodyAlt"
    changePrivateReserve (FLoadRef 1 : FLdcInt 0 : FLdcInt 2 : rest) =
      FLoadRef 1 : FLdcInt 4 : FLdcInt 0 : changePrivateReserve rest
    changePrivateReserve (op:rest) = op : changePrivateReserve rest
    changePrivateReserve [] = []
    addPrivateFrame code = case break (== pushInfo) code of
      (prefix, op:suffix) -> prefix ++ [op, FLoadRef 1, FLoadRef 2, pushR,
        FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;",
        pushInfo] ++ suffix
      (_, []) -> code
    changeStaticKind key kind row
      | LM.staticEntryId row == key = row {LM.staticEntryKind = kind}
      | otherwise = row
    omitOwnerRefs key lengthId dictionaryId binding
      | mbId binding == key = binding {mbRefs = [lengthId, dictionaryId]}
      | otherwise = binding
    replaceCycleTail key headKey definition
      | LM.staticDefId definition == key = case LM.staticDefArgs definition of
          [headArg, _] -> definition {LM.staticDefArgs = [headArg, LM.ArgStatic headKey "binding"]}
          _ -> definition
      | otherwise = definition
    changeHeadWord key definition
      | LM.staticDefId definition == key = case LM.staticDefArgs definition of
          [LM.ArgWord spelling] -> case (reads spelling :: [(Integer, String)]) of
            [(value, "")] -> definition {LM.staticDefArgs = [LM.ArgWord (show (value + 1))]}
            _ -> definition
          _ -> definition
      | otherwise = definition
    mapI13To12Json text = replaceAll "\"value\":\"13\"" "\"value\":\"12\"" text
    renameFixtureIds = replaceAll "\"entity\":\"binding\",\"name\":\"main_sat\",\"ns\":\"v\",\"ord\":0"
        "\"entity\":\"binding\",\"name\":\"delayedLocal\",\"ns\":\"v\",\"ord\":0"
      . replaceAll "\"name\":\"ones1\"" "\"name\":\"streamCycle\""
      . replaceAll "\"name\":\"ones\"" "\"name\":\"streamHead\""
    replaceAll needle replacement = go
      where
        go [] = []
        go input@(char:rest)
          | needle `isPrefixOf` input = replacement ++ go (drop (length needle) input)
          | otherwise = char : go rest
    docWithFunctionTake source = source
      {astExternals = map changeTake (astExternals source)}
    changeTake (AstExternal ident arity _ details reps dead)
      | identName ident == "take" && identModule ident == Just "GHC.Internal.List" =
          AstExternal ident arity "function" details reps dead
    changeTake external = external

