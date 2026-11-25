-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned -O0 capture, plus explicitly synthetic refusal controls.
module Main (main) where
import Control.Monad (unless)
import Data.List (elemIndex)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleEnvelope
import ModuleRefCaseLower
import ModuleRequest
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection, joinCafRegistrations)
import System.Environment (getArgs)

main :: IO ()
main = do
 raw <- readFile "native-hs/plan/fixtures/plan-model/nested-int-caf/Main.jstg.json"
 val <- right "actual JSON" (parseJson raw)
 doc <- right "actual AST" (readAstDoc val)
 produced <- right "actual producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 decoded <- right "word claim wire" (parseModuleRequest (encodeModuleRequest req))
 assert "exact word claim roundtrip" (decoded==req)
 env <- right "actual terminal" (either (Left . show) Right (produceEnvelopeNative docHash srcHash val doc))
 registrations <- right "CAF registration" (joinCafRegistrations (map LM.staticEntryId (mrStatics req)) (envMethods env))
 assert "each CAF registers only its entry" (length registrations==2 && [index | (_,_,index)<-registrations]==[1,4])
 let ms=[m | m<-envMethods env,fmBinding m==mainId]
 assert "actual CAF plus two return points" (map (map miKind . fmInfos) ms==[[Thunk],[ReturnPoint],[ReturnPoint]])
 assert "boxed results remain REF, outer x saved as WORD" (map (map (\i -> (miIncomingW i,miIncomingR i,miSavedW i,miSavedR i)) . fmInfos) ms==[[(0,0,0,0)],[(0,1,0,0)],[(0,1,1,0)]])
 assert "word-tail consumer incomingW2" ([(miFormalArity i,miIncomingW i,miIncomingR i) | m<-envMethods env,LM.identName (fmBinding m)=="consume",i<-fmInfos m]==[(2,2,0)])
 assert "each source I# resume reads exactly one W1 field" (all (\m -> length [() | FGetField "ghcjvm.rts.Con$W1" "w0" "J"<-fmCode m]==1) (drop 1 ms))
 case ms of
  [_,first,second] -> do
   geo <- right "geometry" (collectionGeometry req)
   let replace changed=[if fmName m==fmName changed then changed else m | m<-envMethods env]
       ordinary=first {fmCode=[case op of FInvokeVirtual owner "reserveCurrentSegment" descriptor -> FInvokeVirtual owner "reserve" descriptor; _ -> op | op<-fmCode first]}
       staleWord=second {fmCode=[case op of FStoreWord slot -> FStoreWord (slot+1); _ -> op | op<-fmCode second]}
       missingRestore=second {fmCode=filter (/= FArrayStoreLong) (fmCode second)}
   mapM_ (\m -> assert "forged word/root/reserve ordering refuses full source assembly" (isLeft (assembleCollection doc geo req (replace m)))) [ordinary,staleWord,missingRestore]

   assert "reserve failure leaves previous explicit frame intact" (case fmCode first of FLabel _:FLoadRef 1:FLdcInt 1:FLdcInt 1:FInvokeVirtual _ "reserveCurrentSegment" "(II)Z":FIfNe ok:FLoadRef 1:FInvokeVirtual _ "reserveFailed" "()I":FIReturn:FLabel ready:_ -> ok==ready; _ -> False)
   assert "first resume reserves stable segment before any pop" (before (FInvokeVirtual fiber "reserveCurrentSegment" "(II)Z") (FInvokeVirtual fiber "popR" "()Ljava/lang/Object;") (fmCode first))
   assert "spill-capable reserve absent from resumes" (all (notElem (FInvokeVirtual fiber "reserve" "(II)Z") . fmCode) [first,second])
   assert "outer word physically saved" (FInvokeVirtual fiber "pushW" "(J)V" `elem` fmCode first)
   assert "outer word physically restored" (FInvokeVirtual fiber "popW" "()J" `elem` fmCode second)
  _ -> fail "case method count"
 let sourceRhs = [r | AstBindGroup _ bs<-astItems doc,AstBind b r<-bs,binderIdent b==astMain]
 assert "unique source CAF" (length sourceRhs==1)
 assert "source-derived exact word resume layout" (caseResumeLayout doc mainId==Right [(1,0,0),(1,0,1)])
 let mutateRhs f = doc {astItems=[case g of AstBindGroup rec bs -> AstBindGroup rec [if binderIdent b==astMain then AstBind b (f r) else AstBind b r | AstBind b r<-bs]; _ -> g | g<-astItems doc]}
     sourceMutants=[("not updatable",mutateRhs (\r -> case r of c@AstClosure{} -> c {closureUpdate="reentrant"}; _ -> r))
       ,("not lifted",mutateRhs (\r -> case r of c@AstClosure{} -> c {closureTypeReps=Just [AstRep "int"]}; _ -> r))
       ,("duplicate I#",doc {astConstructors=astConstructors doc++[c | c@(AstConstructor i _ _ _ _)<-astConstructors doc,identName i=="I#"]})
       ,("incompatible duplicate I#",doc {astConstructors=astConstructors doc++[AstConstructor i tc tag ar (UnboxedLayout "tuple") | AstConstructor i tc tag ar _<-astConstructors doc,identName i=="I#"]})
       ,("missing I#",doc {astConstructors=[c | c@(AstConstructor i _ _ _ _)<-astConstructors doc,identName i/="I#"]})
       ,("wrong I# rep",doc {astConstructors=[if identName i=="I#" then AstConstructor i tc tag ar (FieldReps [AstRep "addr"]) else c | c@(AstConstructor i tc tag ar _)<-astConstructors doc]})]
 mapM_ (\(label,d) -> assert label (isLeft (caseResumeLayout d mainId))) sourceMutants
 alt@RefCaseBodyAlt{} <- case [a | a<-mrBodyAlts req,rbaIdent a==mainId] of [a] -> pure a; _ -> fail "case alt"
 let badAlts=[alt {rbaResumes=take 1 (bodyAltResumes alt)},alt {rbaResumes=bodyAltResumes alt++take 1 (bodyAltResumes alt)}
       ,alt {rbaResumes=[CaseResume (crLabel r) (crIncomingR r) 0 | r<-bodyAltResumes alt]}
       ,alt {rbaResumes=[r {crLabel=crLabel r+1} | r<-bodyAltResumes alt]}]
 mapM_ (\a -> assert "forged resume placement/liveness refuses" (isLeft (lowerRefCaseMethods doc req a))) badAlts
 let consumeIds=[mbId b | b<-mrBindings req,LM.identName (mbId b)=="consume"]
 consumeId <- case consumeIds of [i] -> pure i; _ -> fail "consume source identity"
 let changeConsumer f=doc {astItems=[case g of AstBindGroup rec bs -> AstBindGroup rec [if identName (binderIdent b)=="consume" then AstBind b (f r) else AstBind b r | AstBind b r<-bs]; _ -> g | g<-astItems doc]}
     useFormal r=case r of c@AstClosure{closureArgs=b:_,closureBody=AstApp fun _} -> c {closureBody=AstApp fun [AstVar (binderIdent b)]}; _ -> r
 assert "word-tail does not admit used word formals" (not (caseShape (changeConsumer useFormal) consumeId))
 assert "zero word claim variant cannot erase itself on wire" (isLeft (validateSourceModuleRequest doc (req {mrBodyAlts=[case a of c@RefCaseBodyAlt{} | rbaIdent c==mainId -> c {rbaResumes=[CaseWordResume (crLabel r) (crIncomingR r) (crSavedR r) 0 | r<-bodyAltResumes c]}; _ -> a | a<-mrBodyAlts req]})))
 _ <- right "actual source replay" (lowerRefCaseMethods doc req alt)
 argv <- getArgs
 case argv of [] -> pure (); [path] -> writeFile path (encodeEnvelope env); _ -> fail "usage: boxed-int-check [envelope.json]"
 putStrLn "ModuleBoxedIntCaseCheck: actual producer/terminal/replay and boxed-Int source/resume refusals passed; JVM/value-sensitive program UNRUN"
 where
 docHash="cbf65c3c697799285d62d90c8cf8359bb9bfe0ea96b8acc030d7beaa2c41ce0d"
 srcHash="424e27fd2b61ff9752305197250d797ca0f962a73f2a1ec15fc620372e02ae6c"
 mainId=LM.Identity "binding" "main" "Main" "main" "v" Nothing Nothing
 astMain=AstIdent BindingEntity (Just "main") (Just "Main") "v" "main" Nothing Nothing
 fiber="ghcjvm.rts.Fiber"
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
 before a b code=case (elemIndex a code,elemIndex b code) of (Just x,Just y)->x<y; _->False
