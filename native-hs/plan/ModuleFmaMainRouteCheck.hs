-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual complete Main capture; all refusal mutants are explicitly synthetic.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf,isPrefixOf,elemIndex)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleEnvelope
import ModuleFpFmaCallLower
import ModuleRefCaseLower
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection)
import System.Environment (getArgs)

main :: IO ()
main = do
 raw <- readFile "native-hs/plan/fixtures/plan-model/fma-main/Main.jstg.json"
 value <- right "actual JSON" (parseJson raw)
 doc <- right "actual AST" (readAstDoc value)
 produced <- right "actual Main producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 decoded <- right "word-result request roundtrip" (parseModuleRequest (encodeModuleRequest req))
 assert "request preserves actual recorded program entry" (decoded==req && mrProgramEntry req/=Nothing)
 alt@RefCaseBodyAlt{} <- case [a | a<-mrBodyAlts req,fpFmaCallShape doc (rbaIdent a)] of [a] -> pure a; _ -> fail "source caller alternative"
 assert "word result claim retains physical W1/R0" (bodyAltResumes alt==[CaseWordResultResume (rbaLabel alt+1) 0 0 1])
 let encoded=encodeModuleRequest req
 mapM_ (\replacement -> assert "malformed incoming word claim refuses closed wire" (isLeft (parseModuleRequest (replace "\"incoming_w\":1" replacement encoded))))
   ["\"incoming_w\":0","\"incoming_w\":2","\"incoming_w\":-1","\"incoming_w\":1,\"saved_w\":1"]
 env <- right "actual Main native envelope" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
 (entry,resume) <- case [m | m<-envMethods env,fmBinding m==rbaIdent alt] of [a,b] -> pure (a,b); _ -> fail "source word continuation pair"
 assert "complete Main keeps worker, caller, resume and runMainIO wrappers" (length (envMethods env)==7)
 assert "CAF and primitive-result return point keep independent arities" ([(miKind i,miFormalArity i,miIncomingW i,miIncomingR i,miSavedW i,miSavedR i) | m<-[entry,resume],i<-fmInfos m]==[(Thunk,0,0,0,0,0),(ReturnPoint,1,1,0,0,0)])
 assert "source worker still performs Math.fma" (length [() | m<-envMethods env,FInvokeStatic "java.lang.Math" "fma" "(FFF)F"<-fmCode m]==1)
 assert "reserve precedes literal argument mutation" (before (FInvokeVirtual fiber "reserve" "(II)Z") FArrayStoreLong (fmCode entry))
 assert "resume frame is published before word banks" (before (FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V") FArrayStoreLong (fmCode entry))
 mapM_ (\(bank,bits) -> assert "each FP actual uses array/index/long JVM order" ([FLoadRef 1,FGetField fiber "w" "[J",FLdcInt bank,FLdcLong bits,FArrayStoreLong] `isInfixOf` fmCode entry)) [(0,1065353217),(1,1065353214),(2,3212836864)]
 assert "worker call bounces through Fiber.next" (FPutField fiber "next" "Lghcjvm/rts/Info;" `elem` fmCode entry && drop (length (fmCode entry)-2) (fmCode entry)==[FLdcInt 0,FIReturn])
 assert "resume failure leaves old explicit frame intact" (case fmCode resume of FLabel _:FLoadRef 1:FLdcInt 0:FLdcInt 2:FInvokeVirtual _ "reserveCurrentSegment" "(II)Z":FIfNe ok:FLoadRef 1:FInvokeVirtual _ "reserveFailed" "()I":FIReturn:FLabel ready:FLoadRef 1:FInvokeVirtual _ "popR" "()Ljava/lang/Object;":FPop:_ -> ok==ready; _ -> False)
 assert "raw float return is read from W0 then masked" ([FLoadRef 1,FGetField fiber "w" "[J",FLdcInt 0,FArrayLoadLong,FStoreWord 2,FLoadWord 2,FLdcLong 4294967295,FLAnd,FStoreWord 2] `isInfixOf` fmCode resume)
 assert "itos remains a real generic call" (FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" `elem` fmCode resume)
 let claim label=CaseWordResultResume label 0 0 1
     badClaims=[[],[claim (rbaLabel alt+2)],[CaseResume (rbaLabel alt+1) 1 0],[CaseWordResultResume (rbaLabel alt+1) 1 0 1],[CaseWordResultResume (rbaLabel alt+1) 0 0 0],bodyAltResumes alt++bodyAltResumes alt]
 mapM_ (\claims -> assert "wrong result-bank/label/count refuses source replay" (isLeft (lowerRefCaseMethods doc req (alt {rbaResumes=claims})))) badClaims
 callee <- right "owned source worker identity" (fpFmaCallCallee doc (rbaIdent alt))
 let staleWorker=req {mrBindings=[if mbId b==callee then b {mbLabel=Just (rbaLabel alt)} else b | b<-mrBindings req]}
 assert "forged callee label refuses source placement" (isLeft (lowerRefCaseMethods doc staleWorker alt))
 let mutateArgs f=doc {astItems=[case item of AstBindGroup rec bs -> AstBindGroup rec [case binding of AstBind b c@AstClosure{closureBody=AstCase (AstApp fun args) binder typ alts} | fpFmaCallShape doc (toId (binderIdent b)) -> AstBind b (c {closureBody=AstCase (AstApp fun (f args)) binder typ alts}); _ -> binding | binding<-bs]; _ -> item | item<-astItems doc]}
     wrongLiteral=mutateArgs (\args -> AstLitArg (NumberLiteral "int" "1"):drop 1 args)
 assert "integer actual cannot masquerade as source Float bits" (isLeft (lowerRefCaseMethods wrongLiteral req alt))
 geo <- right "actual geometry" (collectionGeometry req)
 let ordinary=resume {fmCode=[case op of FInvokeVirtual o "reserveCurrentSegment" d -> FInvokeVirtual o "reserve" d; _ -> op | op<-fmCode resume]}
     wrongBank=entry {fmCode=[case op of FLdcLong 1065353217 -> FLdcLong 0; _ -> op | op<-fmCode entry]}
     replaceMethod m=[if fmName original==fmName m then m else original | original<-envMethods env]
 mapM_ (\m -> assert "forged reservation/literal refuses complete source assembly" (isLeft (assembleCollection doc geo req (replaceMethod m)))) [ordinary,wrongBank]
 argv <- getArgs
 case argv of [] -> pure (); [path] -> writeFile path (encodeEnvelope env); _ -> fail "usage: fma-main-route-check [envelope.json]"
 putStrLn "ModuleFmaMainRouteCheck: actual complete Main native envelope/word continuation and refusal controls passed; installed execution UNRUN"
 where
 docHash="06999dde86e17b7bf63471da5210b30c3f0f282679befd32ba51c87e0ccc1f46"
 srcHash="38960623ca937d1d134bde4fbbac00c60181fa4f87c978f74e463bd52ab06915"
 fiber="ghcjvm.rts.Fiber"
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
 before a b code=case (elemIndex a code,elemIndex b code) of (Just x,Just y)->x<y; _->False
 replace a b input | a `isPrefixOf` input=b++drop (length a) input
 replace a b (c:rest)=c:replace a b rest
 replace _ _ []=[]
 toId (AstIdent BindingEntity (Just u) (Just m) "v" n p o)=LM.Identity "binding" u m n "v" (fmap fromInteger o) p
 toId _=LM.Identity "" "" "" "" "" Nothing Nothing
