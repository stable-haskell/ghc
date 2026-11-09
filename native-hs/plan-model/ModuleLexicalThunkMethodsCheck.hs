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
import ModuleLexicalThunkMethods hiding (local)
import ModuleLexicalThunkPlan (LocalClosureEnvironment (..), LocalFunction (..), LocalFunctionCapture (..), LocalFunctionGroup (..), analyzeLocalFunctionGroups, deriveLocalClosureEnvironments, lowerKnownCaptureList)
import PlanModel (PJson (PArr),renderJson)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main=do
 recursiveFunctionControls
 strictThunkControls
 factoryThunkControls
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
       [LexicalMethodScope owner (lexicalMethodInfo row) (case row of LexicalThunkInfo _ label _ _ _ _->fromInteger label; LexicalResumeInfo _ _ entry _ _ _->fromInteger entry)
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
   && length [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"<-code]==42
   && length [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"<-code]==42)
 assert "all four source literal occurrences load the owned data pool"
   (length [() | FGetField _ "bodyLiterals" "[Ljava/lang/Object;"<-code]==4)
 -- Zero-capture thunks share the runtime's canonical empty lanes through
 -- the strict @Thunk(Info)@ initializer (no capture call, no empty
 -- array); small-capture thunks ride the matching @ofRef1@\/@ofWord1@\/
 -- @ofWord1Ref1@ factory (shared empty lane, no capture call, no env
 -- array, no clone); the rest keep the captured-array initializer. The
 -- split is exact: 41 captured-array plus 47 strict plus 4 @ofRef1@
 -- plus 8 @ofWord1@ plus 36 @ofWord1Ref1@ cover all 136 thunks.
 assert "ordinary dynamic captured thunk construction, never a CAF factory"
   (length [() | FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"<-code]==41
    && null [() | FInvokeStatic _ "cafThunk" _<-code])
 assert "zero-capture thunks share the canonical empty lanes"
   (length [() | FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V"<-code]==47)
 assert "small-capture thunks share the empty lane through factories"
   (length [() | FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;"<-code]==4
    && length [() | FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1" "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;"<-code]==8
    && length [() | FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1Ref1" "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;"<-code]==36)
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

-- | Zero-capture strict-@Thunk(Info)@ controls: the lowering shares the
-- runtime's canonical empty lanes instead of emitting @captureWords@\/
-- @captureRefs@ plus @new long[0]@\/@new Object[0]@. A hand-built
-- closed-thunk method carrying the exact strict window must validate;
-- a non-private target, a captured-geometry target, an undeclared
-- target and a dangling @FNew@ must each refuse.
strictThunkControls :: IO ()
strictThunkControls=do
 let owner=LM.Identity "binding" "u" "M" "tmod" "v" Nothing Nothing
     cls="hs/u/M"
     infoM=MethodInfo 5 Thunk "b5" 0 0 0 0 0 False
     infoT=MethodInfo 7 Thunk "b7" 0 0 0 0 0 False
     strictCode target=
       [FLabel "b5",FLoadRef 1,FLdcInt 0,FLdcInt 0
       ,FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z",FIfNe "ok"
       ,FLoadRef 1,FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I",FIReturn,FLabel "ok"
       ,FNew "ghcjvm.rts.Thunk",FDup
       ,FLoadRef 0,FGetField cls "infos" "[Lghcjvm/rts/Info;",FLdcInt target,FArrayLoad
       ,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V"
       ,FStoreRef 2,FLdcInt 2,FIReturn]
     mkMethod info code=FinishedMethod owner cls (miName info) "(Lghcjvm/rts/Fiber;)I"
       "aa" "bb" 4 [info] code
     stubTarget info=mkMethod info [FLabel (miName info),FLdcInt 2,FIReturn]
     scope privT=LexicalMethodScope owner infoM 5 False
       : [LexicalMethodScope owner info 7 privT | info <- [infoT]]
     carrier rows ms m=
       validateFinishedMethodWithLexicalInfos (scope rows) [] [] [owner]
         [(owner,5),(owner,7)] ms m
     good=mkMethod infoM (strictCode 7)
     goodTarget=stubTarget infoT
 assert "zero-capture strict Thunk window validates"
   (isRight (carrier True [good,goodTarget] good))
 assert "strict Thunk refuses a non-private target"
   (isLeft (carrier False [good,goodTarget] good))
 let capturedT=infoT{miFormalArity=1,miIncomingW=1,miSavedW=1,miCaptureFullWidth=True}
     capturedTarget=stubTarget capturedT
     capturedScope=LexicalMethodScope owner infoM 5 False
       : [LexicalMethodScope owner capturedT 7 True]
 assert "strict Thunk refuses a captured-geometry target"
   (isLeft (validateFinishedMethodWithLexicalInfos capturedScope [] [] [owner]
     [(owner,5),(owner,7)] [good,capturedTarget] good))
 let dangling=mkMethod infoM (take 16 (strictCode 7) ++ drop 17 (strictCode 7))
 assert "strict Thunk refuses a dangling allocation"
   (isLeft (carrier True [dangling,goodTarget] dangling))
 let missing=mkMethod infoM (strictCode 9)
 assert "strict Thunk refuses an undeclared target"
   (isLeft (carrier True [missing,goodTarget] missing))
 assert "strict Thunk emits no capture call and no empty array"
   (null [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" _ _ <- fmCode good]
    && null [() | FNewWordArray _ <- fmCode good]
    && null [() | FNewRefArray _ <- fmCode good])
 putStrLn "ModuleLexicalThunkMethodsCheck: zero-capture strict-Thunk sharing controls passed"
 where
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False
  isRight (Right _)=True
  isRight _=False

-- | Small-capture factory controls: @ofRef1@\/@ofWord1@\/@ofWord1Ref1@
-- share the empty lane through the admitted triple. Hand-built methods
-- carrying each exact factory window must validate; a wrong-geometry
-- target, an unstaged reference, a non-load word value and an
-- undeclared target must each refuse.
factoryThunkControls :: IO ()
factoryThunkControls=do
 let owner=LM.Identity "binding" "u" "M" "tmod" "v" Nothing Nothing
     cls="hs/u/M"
     infoM=MethodInfo 5 Thunk "b5" 0 0 0 0 0 False
     infoR1=MethodInfo 7 Thunk "b7" 1 0 1 0 1 False
     infoW1=MethodInfo 7 Thunk "b7" 1 1 0 1 0 True
     infoW1R1=MethodInfo 7 Thunk "b7" 2 1 1 1 1 True
     prefix=[FLabel "b5",FLoadRef 1,FLdcInt 0,FLdcInt 0
       ,FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z",FIfNe "ok"
       ,FLoadRef 1,FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I",FIReturn,FLabel "ok"]
     ownInfo7=[FLoadRef 0,FGetField cls "infos" "[Lghcjvm/rts/Info;",FLdcInt 7,FArrayLoad]
     end=[FLdcInt 2,FIReturn]
     mkMethod info code=FinishedMethod owner cls (miName info) "(Lghcjvm/rts/Fiber;)I"
       "aa" "bb" 4 [info] code
     stubTarget info=mkMethod info [FLabel (miName info),FLdcInt 2,FIReturn]
     scopeFor info privT=[LexicalMethodScope owner infoM 5 False,LexicalMethodScope owner info 7 privT]
     carrier info privT ms m=
       validateFinishedMethodWithLexicalInfos (scopeFor info privT) [] [] [owner]
         [(owner,5),(owner,7)] ms m
     goodR1=mkMethod infoM (prefix++[FLoadRef 2,FStoreRef 3]++ownInfo7
       ++[FLoadRef 3,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
     goodW1=mkMethod infoM (prefix++ownInfo7
       ++[FLoadWord 2,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1" "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
     goodW1R1=mkMethod infoM (prefix++[FLoadRef 2,FStoreRef 3]++ownInfo7
       ++[FLoadWord 2,FLoadRef 3,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1Ref1" "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
 assert "ofRef1 window validates"
   (isRight (carrier infoR1 True [goodR1,stubTarget infoR1] goodR1))
 assert "ofWord1 window validates"
   (isRight (carrier infoW1 True [goodW1,stubTarget infoW1] goodW1))
 assert "ofWord1Ref1 window validates"
   (isRight (carrier infoW1R1 True [goodW1R1,stubTarget infoW1R1] goodW1R1))
 assert "factory refuses a wrong-geometry target"
   (isLeft (carrier infoW1R1 True [goodR1,stubTarget infoW1R1] goodR1))
 let unstaged=mkMethod infoM (prefix++ownInfo7
       ++[FLoadRef 2,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
 assert "factory refuses an unstaged reference"
   (isLeft (carrier infoR1 True [unstaged,stubTarget infoR1] unstaged))
 let badWord=mkMethod infoM (prefix++ownInfo7
       ++[FLoadRef 2,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1" "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
 assert "factory refuses a non-load word value"
   (isLeft (carrier infoW1 True [badWord,stubTarget infoW1] badWord))
 let missing=mkMethod infoM (prefix++[FLoadRef 2,FStoreRef 3]
       ++[FLoadRef 0,FGetField cls "infos" "[Lghcjvm/rts/Info;",FLdcInt 9,FArrayLoad]
       ++[FLoadRef 3,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 2]++end)
 assert "factory refuses an undeclared target"
   (isLeft (carrier infoR1 True [missing,stubTarget infoR1] missing))
 putStrLn "ModuleLexicalThunkMethodsCheck: factory-Thunk sharing controls passed"
 where
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False
  isRight (Right _)=True
  isRight _=False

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
 (derivedGroups,closures)<-either fail pure (deriveLocalClosureEnvironments source)
 assert "closure environment walk retains the exact function groups" (derivedGroups==groups)
 group<-case groups of [one]->pure one;_->fail "expected one source recursive local-function group"
 fn<-case [candidate | candidate<-localFunctionGroupMembers group,localFunctionIdentity candidate==innerId] of
   [candidate]->pure candidate
   _->fail "nested recursive local function missing from plan"
 assert "recursive function source captures retain closure order" (localFunctionSourceCaptures fn==[dataId,innerId,outerId])
 -- A static-known call target expands to its transitive data
 -- environment (matching the nested-thunk derivation below, which
 -- already maps the same inner identity to @[dataId]@): @dataId@ rides
 -- itself, self @innerId@ rides inner's data @[dataId]@, and @outerId@
 -- (whose own transitive data is empty) rides nothing.
 assert "self and outer code identities lower to their transitive data environments"
   (localFunctionPhysicalCaptures fn==[dataId]
     && map physicalCaptureIdentities (localFunctionCaptureMap fn)==[[dataId],[dataId],[]])
 (thunkMap,thunkEnv)<-either fail pure
   (lowerKnownCaptureList (localFunctionGroupMembers group) [(sinkId,lifted),(dataId,lifted)] [sinkId,innerId])
 assert "nested thunk replaces a static-known target with all transitive captures"
   (map physicalCaptureIdentities thunkMap==[[sinkId],[dataId]] && thunkEnv==[sinkId,dataId])
 env<-case [entry | entry<-closures,localClosureIdentity entry==thunkId] of
   [entry]->pure entry
   _->fail "nested thunk closure environment missing from source walk"
 assert "nested thunk source vector and physical environment stay distinct"
   (localClosureSourceCaptures env==[dataId,innerId]
     && localClosurePhysicalCaptures env==[dataId]
     && map physicalCaptureIdentities (localClosureCaptureMap env)==[[dataId],[dataId]])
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
 let escapeTail=AstLet True [outer,inner] (AstApp outerId [AstVar innerId])
 assert "local function-as-argument in the recursive let tail refuses"
   (isLeft (analyzeLocalFunctionGroups escapeTail))
 assert "missing declared transitive data capture refuses"
   (isLeft (analyzeLocalFunctionGroups (AstLet False [AstBind dataBinder (AstConRhs "current" dataId [] Nothing)]
     (AstLet True [outer,AstBind (binder innerId lifted) (closure [sinkId,innerId] [binder innerArg lifted]
       (AstApp innerId [AstVar innerArg]))] (AstApp innerId [AstVar dataId])))))
 let mutualAId=local "mutual_a" 7
     mutualBId=local "mutual_b" 8
     otherId=local "other_data" 9
     mutualArgA=local "mutual_arg_a" 10
     mutualArgB=local "mutual_arg_b" 11
     -- Recursive callees declare themselves, exactly like the single-recursive
     -- scenario above declares @innerId@\/@outerId@: the retained-environment
     -- rule admits only formals and declared captures in a body.
     mutualA=AstBind (binder mutualAId lifted) (closure [mutualAId,mutualBId,dataId] [binder mutualArgA lifted]
       (AstApp mutualAId [AstVar mutualArgA]))
     mutualB=AstBind (binder mutualBId lifted) (closure [mutualBId,mutualAId,otherId] [binder mutualArgB lifted]
       (AstApp mutualBId [AstVar mutualArgB]))
     mutualSource=AstLet False [AstBind dataBinder (AstConRhs "current" dataId [] Nothing)]
       (AstLet False [AstBind (binder otherId lifted) (AstConRhs "current" otherId [] Nothing)]
         (AstLet True [mutualA,mutualB] (AstApp mutualAId [AstVar dataId])))
 mutualGroups<-either fail pure (analyzeLocalFunctionGroups mutualSource)
 mutual<-case mutualGroups of [one]->pure one;_->fail "mutual-recursive source group missing"
 -- Set completeness is the load-bearing property here, not order: both
 -- bodies only ever call themselves, so each method stages and reads
 -- its own lanes self-consistently and no cross-method order is ever
 -- compared (cross-calls stage the callee's own ordered ABI instead).
 -- The fixpoint resolves sibling-transitive data before own-direct
 -- data (hence @[other,data]@ versus @[data,other]@); what must hold
 -- is that the SCC is stable (self-cycles converge) and complete
 -- (exactly the two transitive data idents, nothing else).
 assert "mutual recursive SCC reaches a stable complete physical environment"
   (all (\penv -> length penv == 2 && dataId `elem` penv && otherId `elem` penv)
     (map localFunctionPhysicalCaptures (localFunctionGroupMembers mutual)))
 let branchFn ident ordinal=AstLet True
       [AstBind (binder ident lifted) (closure [ident] [binder (local ("arg_"++identName ident) ordinal) lifted]
         (AstApp ident [AstVar (local ("arg_"++identName ident) ordinal)]))]
       -- The tail calls with the case scrutinee: the closure formal is
       -- bound only inside the closure body, so reusing it at the tail
       -- is an out-of-scope use the use checker correctly refuses.
       (AstApp ident [AstVar (local "case_value" 12)])
     branchSource=AstCase (AstLit (NumberLiteral "int" "0")) (binder (local "case_value" 12) [AstRep "int"])
       (PrimAlt (AstRep "int"))
       [AstAlt (LitAlt (NumberLiteral "int" "0")) [] (branchFn (local "left_fn" 13) 14)
       ,AstAlt (LitAlt (NumberLiteral "int" "1")) [] (branchFn (local "right_fn" 15) 16)]
 branchGroups<-either fail pure (analyzeLocalFunctionGroups branchSource)
 assert "recursive group source paths remain unique across case alternatives"
   (length branchGroups==2 && distinct (map localFunctionGroupPath branchGroups))
 putStrLn "ModuleLexicalThunkMethodsCheck: recursive local-function capture controls passed"
 where
  local name ordinal=AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
  distinct values=pairwise values
  pairwise []=True
  pairwise (value:rest)=value `notElem` rest && pairwise rest
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False
