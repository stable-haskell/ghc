-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned -O0 value-sensitive capture; mutants are synthetic.
module Main (main) where
import Control.Monad (unless)
import Data.List (elemIndex, isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleEnvelope
import ModuleRequest
import ModuleRefCaseLower
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection)
import System.Environment (getArgs)

main :: IO ()
main = do
 raw <- readFile "tests/e2e/fixtures/native-boxed-int-cases/value-sensitive/Main.jstg.json"
 val <- right "actual JSON" (parseJson raw)
 doc <- right "actual source" (readAstDoc val)
 produced <- right "actual whole producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 roundtrip <- right "request wire" (parseModuleRequest (encodeModuleRequest req))
 assert "ordinary function request roundtrip" (req==roundtrip)
 alt <- case [a | a<-mrBodyAlts req,LM.identName (rbaIdent a)=="consume"] of [a] -> pure a; _ -> fail "source constructor-let alternative"
 methods <- right "source whole method" (lowerRefCaseMethods doc req alt)
 method <- case methods of [m] -> pure m; _ -> fail "constructor-let must remain one ordinary method"
 let code=fmCode method
     owner="hs/main/Main"
     loads=concat [[FLoadRef 1,FGetField fiber "w" "[J",FLdcInt n,FArrayLoadLong,FStoreWord slot] | (n,slot)<-[(0,2),(1,4)]]
     allocation=FNew "ghcjvm.rts.Con$W1"
     charge=FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
 assert "ordinary W2 FUNCTION, no private thunk or resume" ([(miKind i,miFormalArity i,miIncomingW i,miIncomingR i) | i<-fmInfos method]==[(Function,2,2,0)] && null (bodyAltResumes alt))
 assert "source formal bank positions become exact two-slot locals" (loads `isInfixOf` code)
 assert "reserve failure precedes formal loads and allocation" (case code of
   FLabel _:FLoadRef 1:FLdcInt 0:FLdcInt 2:FInvokeVirtual _ "reserve" "(II)Z":FIfNe ok:FLoadRef 1:FInvokeVirtual _ "reserveFailed" "()I":FIReturn:FLabel ready:_ -> ok==ready
   _ -> False)
 assert "reserve before new, new before charge" (before (FInvokeVirtual fiber "reserve" "(II)Z") allocation code && before allocation charge code)
 assert "single fresh allocation and exact pinned 16-byte charge" (length (filter (==allocation) code)==1 && [FLoadRef 1,FLdcLong 16,charge,FStoreRef 6] `isInfixOf` code)
 assert "complete manifest ctor sequence supplies cons index" ([FLoadRef 0,FGetField owner "cons" "[Lghcjvm/rts/Info;",FLdcInt 0,FArrayLoad,FLoadWord 2] `isInfixOf` code)
 assert "allocated box rooted before explicit frame publication" ([FStoreRef 6,FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef 6,FArrayStore,FLoadRef 1,FLoadRef 6,FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"] `isInfixOf` code)
 let mutatedRequests=[req {mrConstructors=reverse (mrConstructors req)},req {mrConstructors=drop 1 (mrConstructors req)}
       ,req {mrConstructors=[if LM.identName (LM.ctorId c)=="I#" then c {LM.ctorFieldReps=["addr"]} else c | c<-mrConstructors req]}]
 mapM_ (\r -> assert "request ctor order/layout/count mutation refuses" (isLeft (lowerRefCaseMethods doc r alt))) mutatedRequests
 let incompatible=doc {astConstructors=astConstructors doc++[AstConstructor ci tc tag ar (UnboxedLayout "tuple") | AstConstructor ci tc tag ar _<-astConstructors doc,identName ci=="I#"]}
 assert "incompatible source ctor duplicate refuses full method" (isLeft (lowerRefCaseMethods incompatible req alt))
 putStrLn "ModuleLocalIntConstructorCheck: actual whole producer/method and constructor/reservation/root controls passed"
 env <- right "actual terminal native envelope" (either (Left . show) Right (produceEnvelopeNative docHash srcHash val doc))
 assert "terminal retains all five source-owned methods" (length (envMethods env)==5)
 geo <- right "actual collection geometry" (collectionGeometry req)
 let replace m=[if fmName original==fmName m then m else original | original<-envMethods env]
     staleLocal=method {fmCode=[case op of FLoadWord 2 -> FLoadWord 4; _ -> op | op<-code]}
     noRoot=method {fmCode=filter (/=FArrayStore) code}
 mapM_ (\m -> assert "forged full constructor method refuses source assembly" (isLeft (assembleCollection doc geo req (replace m)))) [staleLocal,noRoot]
 argv <- getArgs
 case argv of [] -> pure (); [path] -> writeFile path (encodeEnvelope env); _ -> fail "usage: local-int-check [envelope.json]"
 putStrLn "ModuleLocalIntConstructorCheck: actual terminal envelope/source replay passed; compiled JVM value-sensitive execution UNRUN"
 where
 docHash="ec0c03ff89be71a2b5347267c3d041a71596c163b3d3008e32587761db10c988"
 srcHash="2a1b3968e5104e7c7cf32fc1f49a9f778e148937ff40c7ac7a468723e681f5dd"
 fiber="ghcjvm.rts.Fiber"
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
 before a b code=case (elemIndex a code,elemIndex b code) of (Just x,Just y)->x<y; _->False
