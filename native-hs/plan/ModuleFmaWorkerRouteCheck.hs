-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual full worker-library capture; no Main caller is claimed.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleEnvelope
import ModuleRefCaseLower
import System.Environment (getArgs)

data WorkerSet = WorkerSet
  { workerFixture :: FilePath
  , workerDocHash :: String
  , workerSourceHash :: String
  , workerNames :: [String]
  , workerLabel :: String
  }

twoWorkers, allEightWorkers :: WorkerSet
twoWorkers = WorkerSet
  "native-hs/plan/fixtures/plan-model/fma-worker/NativeFma.jstg.json"
  "89cf3932f7e0882bd13fb1c082ef0ed6f8569db40d8b78f8501b2c5748db04a5"
  "a810cc9950af2a708c35c9b2dafe6f6e983864da0158fa9c91ec962d8931f17b"
  ["fmaFloat", "fmaDouble"]
  "two-worker"

allEightWorkers = WorkerSet
  "native-hs/plan/fixtures/plan-model/fma-worker-all8/NativeFma.jstg.json"
  "830662d7b11169d2a5dd2eddc4111cf2a87c2f4113630a734715e2f526d9a402"
  "0eb421151ba2bd2720e29c5c49707de5be991c363e8c57ad67f4f19d1ad7eddc"
  [ "fmaFloat", "fmsubFloat", "fnmaddFloat", "fnmsubFloat"
  , "fmaDouble", "fmsubDouble", "fnmaddDouble", "fnmsubDouble"
  ]
  "all-eight-worker"

main :: IO ()
main = do
 argv <- getArgs
 (workers, output) <- either fail pure (select argv)
 run workers output

select :: [String] -> Either String (WorkerSet, Maybe FilePath)
select [] = Right (twoWorkers, Nothing)
select ["--all8"] = Right (allEightWorkers, Nothing)
select ["--all8", path] = Right (allEightWorkers, Just path)
select [path] = Right (twoWorkers, Just path)
select _ = Left "usage: fma-worker-route-check [--all8] [library-envelope.json]"

run :: WorkerSet -> Maybe FilePath -> IO ()
run workers output = do
 raw <- readFile (workerFixture workers)
 value <- right "actual library JSON" (parseJson raw)
 doc <- right "actual library source" (readAstDoc value)
 produced <- right "actual full library producer"
   (produceModule doc (workerDocHash workers) (workerSourceHash workers) [])
 let req = pmRequest produced
 decoded <- right "actual request wire" (parseModuleRequest (encodeModuleRequest req))
 assert "full request roundtrip/no program entry"
   (req == decoded && mrProgramEntry req == Nothing)
 helper <- right "actual full library terminal"
   (either (Left . show) Right
     (produceHelperEnvelope (workerDocHash workers) (workerSourceHash workers) value doc))
 let methods = libMethods helper
     names = workerNames workers
     reps = map resultRep names
     expectedDescriptors = map descriptor reps
     functions = [binding | binding <- mrBindings req, mbKind binding == LM.KindFunction]
     functionNames = map (LM.identName . mbId) functions
 assert "all selected source workers retained in exact order"
   (map (LM.identName . fmBinding) methods == names && functionNames == names)
 assert "every selected source worker remains a W3 function"
   (length methods == length names && all isW3Function methods)
 assert "no fake continuations" (all (null . bodyAltResumes) (mrBodyAlts req))
 assert "source/request body alternatives match worker placement"
   (map (LM.identName . rbaIdent) (mrBodyAlts req) == names
     && map rbaLabel (mrBodyAlts req) == ([0 .. fromIntegral (length names - 1)] :: [Integer])
     && map rbaInfoIndex (mrBodyAlts req) == ([0 .. length names - 1] :: [Int]))
 let loads = concat
       [[FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt bank,
         FArrayLoadLong, FStoreWord slot] | (bank, slot) <- [(0,2),(1,4),(2,6)]]
     outputOps = [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
                , FLoadWord 2, FArrayStoreLong, FLdcInt 2, FIReturn ]
 assert "all three source word formals and result store are emitted"
   (all (\m -> loads `isInfixOf` fmCode m && outputOps `isInfixOf` fmCode m) methods)
 assert "exact overloaded Math.fma methods are emitted"
   ([d | m <- methods, FInvokeStatic "java.lang.Math" "fma" d <- fmCode m]
     == expectedDescriptors)
 assert "source body metadata preserves operation argument/result contracts"
   (map sourceContract functions ==
     [ (argumentReps rep, Just [rep], Just Nothing, Nothing) | rep <- reps ])
 mapM_ (checkAlt doc req) (mrBodyAlts req)
 assert "omitting a selected worker cannot retain a valid full-source request"
   (isLeft (validateSourceModuleRequest doc (req {mrBindings = drop 1 (mrBindings req)})))
 assert "whole-program entry path cannot guess a library root"
   (isLeft (produceEnvelopeNative (workerDocHash workers) (workerSourceHash workers) value doc))
 case output of
   Nothing -> pure ()
   Just path -> writeFile path (encodeLibraryEnvelope helper)
 putStrLn $ "ModuleFmaWorkerRouteCheck: actual " ++ workerLabel workers
   ++ " W3 Float/Double worker library and source/refusal checks passed; complete Main/JVM program UNRUN"
 where
  resultRep name
    | "Float" `suffixOf` name = "float"
    | otherwise = "double"
  argumentReps rep = Just [rep, rep, rep]
  descriptor rep
    | rep == "float" = "(FFF)F"
    | otherwise = "(DDD)D"
  isW3Function method =
    [(miKind info, miFormalArity info, miIncomingW info, miIncomingR info)
      | info <- fmInfos method] == [(Function, 3, 3, 0)]
  sourceContract binding =
    (mbArgReps binding, mbResultReps binding, fmap biResume (mbInfo binding), mbBody binding)
  suffixOf suffix text = reverse suffix `prefixOf` reverse text
  prefixOf prefix text = take (length prefix) text == prefix
  checkAlt doc req alt = do
    _ <- right "actual source full-method replay" (lowerRefCaseMethods doc req alt)
    assert "coherently shifted label cannot defeat source placement"
      (isLeft (lowerRefCaseMethods doc req
        (alt {rbaLabel = rbaLabel alt + 1, rbaInfoIndex = rbaInfoIndex alt + 1})))
    assert "FP formals cannot masquerade as integer formals"
      (isLeft (lowerRefCaseMethods doc req (alt {rbaArgSpells = ["int","int","int"]})))
    let forged = RefCaseBodyAlt (rbaIdent alt) (rbaLabel alt) (rbaKind alt)
          (rbaArity alt) (rbaInfoIndex alt) (rbaRefs alt) (rbaCaptures alt)
          (rbaArgSpells alt) (rbaResultReps alt) [CaseResume (rbaLabel alt + 1) 1 0]
    assert "direct primitive worker cannot invent a continuation"
      (isLeft (lowerRefCaseMethods doc req forged))
  assert label ok = unless ok (fail label)
  right label = either (fail . ((label ++ ": ") ++)) pure
  isLeft (Left _) = True
  isLeft _ = False
