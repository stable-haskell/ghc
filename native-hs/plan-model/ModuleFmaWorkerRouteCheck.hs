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

main :: IO ()
main = do
 raw <- readFile "native-hs/plan-model/fixtures/fma-worker/NativeFma.jstg.json"
 value <- right "actual library JSON" (parseJson raw)
 doc <- right "actual library source" (readAstDoc value)
 produced <- right "actual full library producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 decoded <- right "actual request wire" (parseModuleRequest (encodeModuleRequest req))
 assert "full request roundtrip/no program entry" (req==decoded && mrProgramEntry req==Nothing)
 helper <- right "actual full library terminal" (either (Left . show) Right (produceHelperEnvelope docHash srcHash value doc))
 let methods=libMethods helper
 assert "all exported workers retained as W3 functions" (length methods==2 && all (\m -> [(miKind i,miFormalArity i,miIncomingW i,miIncomingR i) | i<-fmInfos m]==[(Function,3,3,0)]) methods)
 assert "no fake continuations" (all (null . bodyAltResumes) (mrBodyAlts req))
 let loads=concat [[FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "w" "[J",FLdcInt bank,FArrayLoadLong,FStoreWord slot] | (bank,slot)<-[(0,2),(1,4),(2,6)]]
     output=[FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "w" "[J",FLdcInt 0,FLoadWord 2,FArrayStoreLong,FLdcInt 2,FIReturn]
 mapM_ (\m -> assert "three source word formals and correct array/index/result store" (loads `isInfixOf` fmCode m && output `isInfixOf` fmCode m)) methods
 assert "exact Math.fma overloads emitted" ([descriptor | m<-methods,FInvokeStatic "java.lang.Math" "fma" descriptor<-fmCode m]==["(FFF)F","(DDD)D"])
 assert "source body metadata carries primitive result contract" ([(mbArgReps b,mbResultReps b,fmap biResume (mbInfo b),mbBody b) | b<-mrBindings req,mbKind b==LM.KindFunction]==[(Just ["float","float","float"],Just ["float"],Just Nothing,Nothing),(Just ["double","double","double"],Just ["double"],Just Nothing,Nothing)])
 mapM_ (checkAlt doc req) (mrBodyAlts req)
 assert "omitted worker cannot retain a valid full-source request" (isLeft (validateSourceModuleRequest doc (req {mrBindings=drop 1 (mrBindings req)})))
 assert "whole-program entry path cannot guess a library root" (isLeft (produceEnvelopeNative docHash srcHash value doc))
 argv <- getArgs
 case argv of
  [] -> pure ()
  [path] -> writeFile path (encodeLibraryEnvelope helper)
  _ -> fail "usage: fma-worker-route-check [library-envelope.json]"
 putStrLn "ModuleFmaWorkerRouteCheck: actual full W3 Float/Double worker library and source/refusal checks passed; complete Main/JVM program UNRUN"
 where
 docHash="89cf3932f7e0882bd13fb1c082ef0ed6f8569db40d8b78f8501b2c5748db04a5"
 srcHash="a810cc9950af2a708c35c9b2dafe6f6e983864da0158fa9c91ec962d8931f17b"
 checkAlt doc req alt=do
  _ <- right "actual source full-method replay" (lowerRefCaseMethods doc req alt)
  assert "coherently shifted label cannot defeat source placement" (isLeft (lowerRefCaseMethods doc req (alt {rbaLabel=rbaLabel alt+1,rbaInfoIndex=rbaInfoIndex alt+1})))
  assert "FP formals cannot masquerade as integer formals" (isLeft (lowerRefCaseMethods doc req (alt {rbaArgSpells=["int","int","int"]})))
  let forged=RefCaseBodyAlt (rbaIdent alt) (rbaLabel alt) (rbaKind alt) (rbaArity alt) (rbaInfoIndex alt) (rbaRefs alt) (rbaCaptures alt) (rbaArgSpells alt) (rbaResultReps alt) [CaseResume (rbaLabel alt+1) 1 0]
  assert "direct primitive worker cannot invent a continuation" (isLeft (lowerRefCaseMethods doc req forged))
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
