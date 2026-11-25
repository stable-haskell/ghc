-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned Float min-subnormal capture; source/request mutants are synthetic.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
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
 raw <- readFile "native-hs/plan/fixtures/plan-model/boxed-fp-case/Main.jstg.json"
 value <- right "actual JSON" (parseJson raw)
 doc <- right "actual AST" (readAstDoc value)
 produced <- right "actual producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 decoded <- right "request roundtrip" (parseModuleRequest (encodeModuleRequest req))
 assert "ordinary CAF wire preserved" (decoded==req)
 alt <- case [a | a<-mrBodyAlts req,rbaIdent a==entry] of [a] -> pure a; _ -> fail "source Float CAF alternative"
 assert "source static-WHNF case has no continuation" (case alt of RefBodyAlt{} -> rbaKind alt==Thunk && rbaArity alt==0 && null (bodyAltResumes alt); _ -> False)
 assert "zero-resume CAF has no fabricated source-entry wrapper" ([mbInfo b | b<-mrBindings req,mbId b==entry]==[Just (BodyInfo "b0.info" [] [] Nothing)])
 assert "Apply operands do not invent callable Info imports" (null [i | i<-mrImports req,LM.identName (LM.importId i) `elem` ["itos","[]"]])
 env <- right "actual terminal" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
 method <- case [m | m<-envMethods env,fmBinding m==entry] of [m] -> pure m; _ -> fail "source Float CAF method"
 assert "complete source methods, no synthetic return point" (length (envMethods env)==5 && [(miKind i,miFormalArity i,miIncomingW i,miIncomingR i) | i<-fmInfos method]==[(Thunk,0,0,0)])
 assert "Float static bits retain float source layout" ([LM.ctorFieldReps c | c<-envCtors env,LM.identName (LM.ctorId c)=="F#"]==[["float"]]
   && [LM.staticDefArgs d | d<-envStaticDefs env,LM.identName (LM.staticDefId d)=="edge"]==[[LM.ArgWord "1"]])
 assert "static value store uses JVM array/index/value operand order"
   ([FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",FLdcInt 0
    ,FLoadRef 0,FGetField "hs/main/Main" "statics" "[Ljava/lang/Object;",FLdcInt 0,FArrayLoad,FArrayStore] `isInfixOf` fmCode method)
 assert "mask is computed from actual constructor payload" ([FGetField "ghcjvm.rts.Con$W1" "w0" "J",FStoreWord 2,FLoadWord 2,FLdcLong 4294967295,FLAnd,FStoreWord 2] `isInfixOf` fmCode method)
 assert "real itos call receives a word actual" (FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" `elem` fmCode method)
 _ <- right "source replay" (lowerRefCaseMethods doc req alt)
 let requestMutants=[req {mrStaticDefs=[if LM.identName (LM.staticDefId d)=="edge" then d {LM.staticDefArgs=[LM.ArgWord "2"]} else d | d<-mrStaticDefs req]}
       ,req {mrStatics=[if LM.identName (LM.staticEntryId r)=="edge" then r {LM.staticEntryKind="caf"} else r | r<-mrStatics req]}]
 mapM_ (\r -> assert "request static payload/lifetime cannot contradict source" (isLeft (lowerRefCaseMethods doc r alt))) requestMutants
 let sourceBits=doc {astItems=[case g of AstBindGroup rec bs -> AstBindGroup rec [case b of AstBind binder (AstConRhs ccs con _ ticks) | identName (binderIdent binder)=="edge" -> AstBind binder (AstConRhs ccs con [AstLitArg (FloatBits "00000002")] ticks); _ -> b | b<-bs]; _ -> g | g<-astItems doc]}
 assert "changed source bits cannot reuse old request payload" (isLeft (lowerRefCaseMethods sourceBits req alt))
 assert "source allocator rejects coherent-but-stale placement" (isLeft (lowerRefCaseMethods doc req (alt {rbaLabel=rbaLabel alt+1,rbaInfoIndex=rbaInfoIndex alt+1})))
 assert "CAF cannot claim FUNCTION" (isLeft (lowerRefCaseMethods doc req (alt {rbaKind=Function})))
 geo <- right "actual geometry" (collectionGeometry req)
 let stale=method {fmCode=[case op of FLdcLong 4294967295 -> FLdcLong 0; _ -> op | op<-fmCode method]}
 assert "forged mask refuses complete source assembly" (isLeft (assembleCollection doc geo req [if fmBinding m==entry then stale else m | m<-envMethods env]))
 -- Explicitly synthetic entryless variant, retaining every library export.
 helperValue <- case value of
  JObj fields -> pure (JObj [(k,case (k,v) of ("bindings",JArr items) -> JArr [item | (item,sourceItem)<-zip items (astItems doc),not (recordedRoot sourceItem)]; _ -> v) | (k,v)<-fields])
  _ -> fail "document root"
 helperDoc <- right "entryless AST" (readAstDoc helperValue)
 helper <- right "entryless native envelope" (either (Left . show) Right (produceHelperEnvelope docHash srcHash helperValue helperDoc))
 assert "library keeps all Float CAF and remaining methods" (length (libMethods helper)==4 && length [m | m<-libMethods helper,fmBinding m==entry]==1)
 argv <- getArgs
 case argv of [] -> pure (); [path] -> writeFile path (encodeEnvelope env); _ -> fail "usage: boxed-fp-route-check [envelope.json]"
 putStrLn "ModuleBoxedFpCaseRouteCheck: actual Float min-subnormal entry/library envelopes and source/static/placement refusals passed; JVM/Double UNRUN"
 where
 docHash="3b1509fe9b45ac20fca3512f8fa440e0de20eb22b29ba60b472e79f79c7b593b"
 srcHash="104056a5a4d18fa2e3704bf481b727bffd267f7fa5fa36b2abc2adddf5d4d11c"
 entry=LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
 recordedRoot (AstBindGroup _ bs)=any (\(AstBind b _) -> identModule (binderIdent b)==Just ":Main") bs
 recordedRoot _=False
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
