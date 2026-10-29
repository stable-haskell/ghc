-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Producer-to-envelope checks for cgrun006's closed lazy-list take thunk.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (isPrefixOf)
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
  alt <- case [a | a@RefLetBodyAlt{} <- mrBodyAlts req, rbaIdent a == entry] of
    [one] -> pure one
    _ -> fail "actual producer must emit exactly one cgrun006 RefLetBodyAlt"
  private <- case bodyAltPrivateInfos alt of
    [one] -> pure one
    _ -> fail "actual producer private context must contain exactly one row"
  (baseLabel, blockLabels, _) <- either fail pure (bindingPlacement doc entry)
  direct <- either fail pure (lowerLazyListTakeMethods doc req alt)
  case direct of
    [owner, privateMethod] -> do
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
      assert "owner reserves one REF slot per private thunk and apply frame before construction"
        (reserveCount (fmCode owner) == Just 2
          && count (FNew "ghcjvm.rts.Thunk") (fmCode owner) == 1
          && count (FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V")
              (fmCode owner) == 1
          && count pushR (fmCode owner) == 1
          && count pushInfo (fmCode owner) == 1)
      assert "private method charges exactly one I# only after successful construction"
        (reserveCount (fmCode privateMethod) == Just 2
          && count (FNew "ghcjvm.rts.Con$W1") (fmCode privateMethod) == 1
          && count (FLdcLong (lazyListTakeIntWord plan)) (fmCode privateMethod) == 1
          && count (FLdcLong 16) (fmCode privateMethod) == 1
          && count chargeAfterSuccess (fmCode privateMethod) == 1
          && count applyRef (fmCode privateMethod) == 1)
      assert "private method keeps the I# in a Java scratch local and never as a raw explicit-stack root"
        (containsSubsequence [FStoreRef 2, FLoadRef 1] (fmCode privateMethod)
          && not (containsSubsequence [FLoadRef 1, FLoadRef 2, pushR]
            (fmCode privateMethod)))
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
  let badRequest request = request {mrBodyAlts = [badPath]}
  assert "private path cannot be rebound from the allocating root Let to its RHS"
    (isLeft (lowerLazyListTakeMethods doc (badRequest req) badPath))
  assert "wrong constructor order is refused against source declarations"
    (isLeft (lowerLazyListTakeMethods doc req {mrConstructors = reverse (mrConstructors req)} alt))
  assert "request cannot drop the private body's transitive source refs"
    (isLeft (lowerLazyListTakeMethods doc req
      {mrBodyAlts = [alt {rbaRefs = take 2 (rbaRefs alt)}]}
      (alt {rbaRefs = take 2 (rbaRefs alt)})))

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
    sourceAlt request = case [a | a@RefLetBodyAlt{} <- mrBodyAlts request, rbaIdent a == entry] of
      [one] -> pure one
      _ -> fail "actual producer must emit exactly one cgrun006 RefLetBodyAlt"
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

