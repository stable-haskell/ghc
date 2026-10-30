-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json
import FinishedMethod
import ModuleProduce
import ModuleRequest
import ModuleLexicalInfo
import ModuleLexicalThunkMethods
import ModuleLexicalThunkPlan (LocalFunction (..), LocalFunctionGroup (..), analyzeLocalFunctionGroups, lowerKnownCaptureList)
import PlanModel (PJson (PArr),renderJson)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main=do
 recursiveFunctionControls
 args<-getArgs
 output<-case args of []->pure Nothing;[directory]->pure (Just directory);_->fail "usage: lexical-thunk-methods-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json"
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 produced<-either fail pure (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 alt@RefLexicalBodyAlt{}<-case [a | a@RefLexicalBodyAlt{}<-mrBodyAlts req] of [a]->pure a;_->fail "actual lexical owner missing"
 methods<-either fail pure (lowerLexicalThunkMethods doc req alt)
 assert "actual complete 141-method lexical body" (map fmName methods==map (("b"++).show) [0::Int ..140])
 assert "actual methods retain full source owner and hashes" (all (\m->fmBinding m==rbaIdent alt && fmDocHash m==docHash && fmSrcHash m==sourceHash) methods)
 assert "source info geometry retained" (concatMap fmInfos (drop 1 methods)==map lexicalMethodInfo (bodyAltLexicalInfos alt))
 first:remaining<-pure methods
 [entryInfo]<-pure (fmInfos first)
 let owner=rbaIdent alt
     scope=LexicalMethodScope owner entryInfo 0 False :
       [LexicalMethodScope owner (lexicalMethodInfo row) (case row of LexicalThunkInfo _ label _ _ _->fromInteger label; LexicalResumeInfo _ _ entry _ _->fromInteger entry)
         (case row of LexicalThunkInfo{}->True;_->False) | row<-bodyAltLexicalInfos alt]
     literals=[(owner,fromInteger (luEntryLabel u),luIndex u) | u<-bodyAltLiteralUses alt]
     labels=[(owner,toInteger (miIndex info)) | m<-methods,info<-fmInfos m]
     carrier ms m=validateFinishedMethodWithLexicalInfos scope literals (mrConstructors req) [owner] labels ms m
 mapM_ (either fail pure . carrier methods) methods
 let mutated change=let bad=change first;ms=bad:remaining in isLeft (carrier ms bad)
 assert "carrier refuses missing reservation" (mutated (\m->m{fmCode=drop 10 (fmCode m)}))
 assert "carrier refuses inner backedge" (mutated (\m->m{fmCode=init (fmCode m)++[FGoto (fmName m),FIReturn]}))
 copying:_<-pure [m | m<-methods,wordCopyOp `elem` fmCode m]
 let copyMutant=copying{fmCode=[if op==wordCopyOp then FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[Ljava/lang/Object;" else op | op<-fmCode copying]}
 let forbiddenArrays=copying{fmCode=[if op==wordCopyOp then FInvokeStatic "java.util.Arrays" "copyOf" "([JI)[J" else op | op<-fmCode copying]}
 assert "carrier refuses generated references to java.util.Arrays" (isLeft (carrier (forbiddenArrays:filter ((/=fmName copying).fmName) methods) forbiddenArrays))
 assert "default carrier does not admit contextual capture helpers" (isLeft (validateFinishedMethod [owner] labels methods copying))
 assert "carrier refuses copied-array descriptor mismatch" (isLeft (carrier (copyMutant:filter ((/=fmName copying).fmName) methods) copyMutant))
 literalMethod:_<-pure [m | m<-methods,any isLiteral (fmCode m)]
 let literalMutant=literalMethod{fmCode=[if isLiteral op then FGetField (fmOwner literalMethod) "bodyLiterals" "[J" else op | op<-fmCode literalMethod]}
 assert "carrier refuses literal field descriptor mismatch" (isLeft (carrier (literalMutant:filter ((/=fmName literalMethod).fmName) methods) literalMutant))
 conN:_<-pure [m | m<-methods,FInvokeSpecial "ghcjvm.rts.Con$ConN" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V" `elem` fmCode m]
 let nonexistentConN=conN{fmCode=[if op==FNew "ghcjvm.rts.Con$ConN" then FNew "ghcjvm.rts.ConN" else op | op<-fmCode conN]}
 assert "carrier refuses the nonexistent unnested ConN owner" (isLeft (carrier (nonexistentConN:filter ((/=fmName conN).fmName) methods) nonexistentConN))
 let wrongLayouts=[row{LM.ctorFieldReps=[if rep=="int" then "lifted" else rep | rep<-LM.ctorFieldReps row]} | row<-mrConstructors req]
 assert "carrier pins ConN prefixes to source constructor layout"
   (isLeft (validateFinishedMethodWithLexicalInfos scope literals wrongLayouts [owner] labels methods conN))
 assert "carrier refuses orphan unadmitted RTS allocation" (mutated (\m->m{fmCode=take 10 (fmCode m)++[FNew "ghcjvm.rts.Dispatcher",FPop]++drop 10 (fmCode m)}))
 assert "carrier refuses excess reserve capacity" (mutated (\m->m{fmCode=case fmCode m of a:b:FLdcInt n:rest->a:b:FLdcInt (n+1):rest;ops->ops}))
 assert "carrier refuses extra source Info on target" (isLeft (carrier (first{fmInfos=entryInfo:fmInfos first}:remaining) first))
 let mutateCopy transform=let bad=copying{fmCode=transform (fmCode copying)} in isLeft (carrier (bad:filter ((/=fmName copying).fmName) methods) bad)
 assert "carrier refuses wrong captured prefix count" (mutateCopy wrongPrefix)
 assert "carrier refuses call before complete tail transfer" (mutated (\m->m{fmCode=init (fmCode m)++[FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",FIReturn]}))
 let code=concatMap fmCode methods
 assert "generated captures stay inside the RTS boundary" (null [() | FInvokeStatic "java.util.Arrays" _ _<-code]
   && length [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"<-code]==137
   && length [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"<-code]==137)
 assert "all four source literal occurrences load the owned data pool"
   (length [() | FGetField _ "bodyLiterals" "[Ljava/lang/Object;"<-code]==4)
 assert "ordinary dynamic captured thunk construction, never a CAF factory"
   (length [() | FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"<-code]==136
    && null [() | FInvokeStatic _ "cafThunk" _<-code])
 assert "source SrcLoc uses its mixed-word/reference constructor"
   (length [() | FInvokeSpecial "ghcjvm.rts.Con$ConN" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"<-code]==1)
 let rebound a=req{mrBodyAlts=[if rbaIdent old==rbaIdent alt then a else old | old<-mrBodyAlts req]}
     forged=alt{rbaLiteralUses=[u{luEntryLabel=0} | u<-bodyAltLiteralUses alt]}
 assert "source literal occurrence cannot change physical method" (isLeft (lowerLexicalThunkMethods doc (rebound forged) forged))
 case output of
   Nothing->pure ()
   Just directory->do
     createDirectoryIfMissing True directory
     writeFile (directory </> "methods.json") (renderJson (PArr (map encodeFinishedMethodValue methods)))
     writeFile (directory </> "request.json") (encodeModuleRequest req)
 putStrLn "ModuleLexicalThunkMethodsCheck: actual 141 source-bound lexical methods and contextual native carrier checks passed; JVM/program execution PENDING"
 where
 wrongPrefix (a:b:FLdcInt n:copy:rest) | copy==wordCopyOp = a:b:FLdcInt (n+1):copy:rest
 wrongPrefix (op:rest)=op:wrongPrefix rest
 wrongPrefix []=[]
 wordCopyOp=FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"
 isLiteral (FGetField _ "bodyLiterals" _)=True
 isLiteral _=False
 docHash="947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"
 sourceHash="cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e"
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False

recursiveFunctionControls :: IO ()
recursiveFunctionControls=do
 let dataId=local "data" 0
     outerId=local "outer" 1
     innerId=local "inner" 2
     outerArg=local "outer_arg" 3
     innerArg=local "inner_arg" 4
     thunkId=local "deferred" 5
     sinkId=local "sink" 6
     binder ident reps=AstBinder ident reps Nothing
     lifted=[AstRep "lifted"]
     closure free args body=AstClosure "reentrant" "dont-care" free args body (Just lifted) Nothing
     dataBinder=binder dataId lifted
     outer=AstBind (binder outerId lifted) (closure [outerId] [binder outerArg lifted] (AstApp outerId [AstVar outerArg]))
     thunk=AstBind (binder thunkId lifted) (AstClosure "updatable" "current" [dataId,innerId] []
       (AstApp innerId [AstVar dataId]) (Just lifted) Nothing)
     inner=AstBind (binder innerId lifted) (closure [dataId,innerId,outerId] [binder innerArg lifted]
       (AstLet False [thunk] (AstApp innerId [AstVar innerArg])))
     source=AstLet False [AstBind dataBinder (AstConRhs "current" dataId [] Nothing)]
       (AstLet True [outer,inner] (AstApp outerId [AstVar dataId]))
 groups<-either fail pure (analyzeLocalFunctionGroups source)
 group<-case groups of [one]->pure one;_->fail "expected one source recursive local-function group"
 fn<-case [candidate | candidate<-localFunctionGroupMembers group,localFunctionIdentity candidate==innerId] of
   [candidate]->pure candidate
   _->fail "nested recursive local function missing from plan"
 assert "recursive function source captures retain closure order" (localFunctionSourceCaptures fn==[dataId,innerId,outerId])
 assert "self and outer code identities lower to the exact data environment"
   (localFunctionPhysicalCaptures fn==[dataId]
     && map physicalCaptureIdentities (localFunctionCaptureMap fn)==[[dataId],[],[]])
 (thunkMap,thunkEnv)<-either fail pure
   (lowerKnownCaptureList (localFunctionGroupMembers group) [(sinkId,lifted),(dataId,lifted)] [sinkId,innerId])
 assert "nested thunk replaces a static-known target with all transitive captures"
   (map physicalCaptureIdentities thunkMap==[[sinkId],[dataId]] && thunkEnv==[sinkId,dataId])
 assert "nested thunk refuses a missing transitive capture"
   (isLeft (lowerKnownCaptureList (localFunctionGroupMembers group) [] [innerId]))
 let escape=case inner of
       AstBind b AstClosure{closureBody=_}->AstBind b (closure [dataId,innerId,outerId] [binder innerArg lifted]
         (AstApp outerId [AstVar innerId]))
       _->inner
     escapingSource=AstLet False [AstBind dataBinder (AstConRhs "current" dataId [] Nothing)]
       (AstLet True [outer,escape] (AstApp outerId [AstVar dataId]))
 assert "local function-as-argument use refuses closure conversion"
   (isLeft (analyzeLocalFunctionGroups escapingSource))
 putStrLn "ModuleLexicalThunkMethodsCheck: recursive local-function capture controls passed"
 where
  local name ordinal=AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False
