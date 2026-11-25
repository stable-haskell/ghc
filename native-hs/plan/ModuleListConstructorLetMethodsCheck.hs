-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleEnvelope
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection)
import ModuleListConstructorLetLower
import ModuleListConstructorLetMethods
import FinishedMethod

main :: IO ()
main=do
 args<-getArgs
 output<-case args of
   []->pure Nothing
   [directory]->pure (Just directory)
   _->fail "usage: list-constructor-let-methods-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
 value<-either fail pure (parseJson raw)
 doc<-either fail pure (readAstDoc value)
 produced<-either fail pure (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 decoded<-either fail pure (parseModuleRequest (encodeModuleRequest req))
 unless (decoded==req) (fail "actual list request wire changed")
 alt@RefBodyAlt{}<-case [a | a<-mrBodyAlts req,listConstructorLetShape doc (rbaIdent a)] of
   [a]->pure a
   _->fail "one source list-let alternative expected"
 direct<-either fail pure (lowerListConstructorLetMethods doc req alt)
 env<-either (fail.show) pure (produceEnvelopeNative docHash sourceHash value doc)
 unless ([m | m<-envMethods env,fmBinding m==rbaIdent alt]==direct) (fail "actual complete envelope differs from list source lowering")
 let rebound a=req{mrBodyAlts=[if rbaIdent old==rbaIdent alt then a else old | old<-mrBodyAlts req]}
     reject label request bodyAlt=unless (isLeft (lowerListConstructorLetMethods doc request bodyAlt)) (fail label)
     stale=alt{rbaLabel=rbaLabel alt+1,rbaInfoIndex=rbaInfoIndex alt+1}
     staleReq=(rebound stale){mrBindings=[if mbId b==rbaIdent alt then b{mbLabel=Just (rbaLabel stale),mbInfo=Just (BodyInfo ("b"++show (rbaLabel stale)++".info") [] [] Nothing)} else b | b<-mrBindings req]}
 reject "self-consistent request placement cannot replace source placement" staleReq stale
 reject "request constructor order cannot replace source order" req{mrConstructors=reverse (mrConstructors req)} alt
 reject "request CAF slot cannot change lifetime" req{mrStatics=[if LM.staticEntryId row==rbaIdent alt then row{LM.staticEntryKind="closure"} else row | row<-mrStatics req]} alt
 reject "request constructor fields must agree with source lifted layout" req{mrConstructors=[if LM.identName (LM.ctorId row)==":" then row{LM.ctorFieldReps=["addr","lifted"]} else row | row<-mrConstructors req]} alt
 let refs=rbaRefs alt
 reject "source call target cannot become a CAF static" req{mrStatics=[if LM.staticEntryId row `elem` take 1 refs then row{LM.staticEntryKind="caf"} else row | row<-mrStatics req]} alt
 let badSource=doc{astItems=[case item of
       AstBindGroup recursive bs->AstBindGroup recursive [case binding of
         AstBind b c@AstClosure{} | identName (binderIdent b)==LM.identName (rbaIdent alt) && identOrdinal (binderIdent b)==fmap toInteger (LM.identOrd (rbaIdent alt)) -> AstBind b c{closureBody=swapCons (closureBody c)}
         _->binding | binding<-bs]
       _->item | item<-astItems doc]}
 unless (isLeft (lowerListConstructorLetMethods badSource req alt)) (fail "source cons head/tail order cannot be swapped")
 geo<-either fail pure (collectionGeometry req)
 let changed=[m{fmCode=[case op of FLdcLong 8->FLdcLong 7; _->op | op<-fmCode m]} | m<-envMethods env]
 unless (length (envMethods env)==3 && all (\m->fmDocHash m==docHash && fmSrcHash m==sourceHash) (envMethods env)) (fail "actual source methods/hash coverage changed")
 unless (isLeft (assembleCollection doc geo req changed)) (fail "source-exact allocation charge mutation accepted")
 let replayRefuses label transform=unless (isLeft (assembleCollection doc geo req
       [if fmBinding m==rbaIdent alt then m{fmCode=transform (fmCode m)} else m | m<-envMethods env])) (fail label)
 replayRefuses "source-exact list template mutation accepted" (map (\op->case op of FNew "ghcjvm.rts.Con$R2"->FNew "ghcjvm.rts.Con$R1"; _->op))
 replayRefuses "source-exact scratch store mutation accepted" wrongScratchStore
 replayRefuses "semantic callback inside allocation accelerator accepted" (callbackBeforeSecondAllocation 0)

 case output of
   Nothing->pure ()
   Just directory->do
     createDirectoryIfMissing True directory
     writeFile (directory </> "request.json") (encodeModuleRequest req)
     writeFile (directory </> "envelope.json") (encodeEnvelope env)
 putStrLn "ModuleListConstructorLetMethodsCheck: actual producer/envelope/source replay passed; JVM program UNRUN"
 where
 docHash="5eda5bcc7e8f11095504cd4bedfe6c6a945277ef00de7fd93bf1c08e524c3cce"
 sourceHash="1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4"
 isLeft (Left _)=True
 isLeft _=False

-- Synthetic AST mutation keeps both fields physically lifted, so the exact
-- source-local head/tail relation (not just REF bank agreement) must refuse.
swapCons :: AstExpr -> AstExpr
swapCons (AstLet rec [AstBind b (AstConRhs c con [headArg,tailArg] ticks)] rest)
 | identName con==":"=AstLet rec [AstBind b (AstConRhs c con [tailArg,headArg] ticks)] rest
swapCons (AstLet rec bs rest)=AstLet rec bs (swapCons rest)
swapCons body=body

wrongScratchStore :: [FinishedOp] -> [FinishedOp]
wrongScratchStore (FLoadRef 1:FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;":FLdcInt 1:FLoadRef 2:FArrayStore:rest)=
 FLoadRef 1:FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;":FLdcInt 0:FLoadRef 2:FArrayStore:rest
wrongScratchStore (op:rest)=op:wrongScratchStore rest
wrongScratchStore []=[]

callbackBeforeSecondAllocation :: Int -> [FinishedOp] -> [FinishedOp]
callbackBeforeSecondAllocation 1 ops@(FNew _:_)=[FLoadRef 1,FInvokeStatic "ghcjvm.rts.Dispatcher" "run" "(Lghcjvm/rts/Fiber;)I",FPop]++ops
callbackBeforeSecondAllocation count (op@FNew{}:rest)=op:callbackBeforeSecondAllocation (count+1) rest
callbackBeforeSecondAllocation count (op:rest)=op:callbackBeforeSecondAllocation count rest
callbackBeforeSecondAllocation _ []=[]
