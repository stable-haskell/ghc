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
 mixedCaptureFactoryControls
 resumeUnpackControls
 multiwayDispatchControls
 arith001LexicalControls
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
 assert "carrier refuses inner backedge" (mutated (\m->m{fmCode=dropLastOp (fmCode m)++[FGoto (fmName m),FIReturn]}))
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
 assert "carrier refuses call before complete tail transfer" (mutated (\m->m{fmCode=dropLastOp (fmCode m)++[FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",FIReturn]}))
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
 -- Mixed capture/factory regression: every T7689 method that packs a
 -- multi-capture array AND stages a factory thunk must stage outside
 -- the captured bank-array locals, or 'LexicalFinishedChecks' refuses
 -- the whole envelope fail-closed. See Note [Thunk factory staging
 -- slot] in ModuleLexicalThunkMethods.
 let mixedMethods=[m | m<-methods
       ,wordCopyOp `elem` fmCode m || refCopyOp `elem` fmCode m
       ,any isFactoryOp (fmCode m)]
     refCopyOp=FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"
 assert "T7689 lowers methods mixing multi-capture and factory thunks" (length mixedMethods==18)
 mapM_ checkMixedStage mixedMethods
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
 checkMixedStage m=case factoryStageDisjoint (fmCode m) of
   Right ()->pure ()
   Left detail->fail ("mixed capture/factory stage overlap at " ++ fmName m ++ ": " ++ detail)
 isLiteral (FGetField _ "bodyLiterals" _)=True
 isLiteral _=False
 docHash="947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"
 sourceHash="cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e"
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False

-- Note [INV-QUAL-004 Strict totality]
-- 'dropLastOp' is the total replacement for the partial 'init' at the
-- two 'mutated' sites above: identical on non-empty method bodies,
-- fail-closed (@[]@) on empty instead of crashing.
dropLastOp :: [FinishedOp] -> [FinishedOp]
dropLastOp [] = []
dropLastOp [_] = []
dropLastOp (op : rest) = op : dropLastOp rest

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

-- | A reference-staging factory call: only @ofRef1@ and @ofWord1Ref1@
-- stage a reference through a scratch store (@ofWord1@ carries its
-- word as a direct local load, so the slot rule cannot see it).
isFactoryOp :: FinishedOp -> Bool
isFactoryOp op=case op of
 FInvokeStatic "ghcjvm.rts.Thunk" name _->name=="ofRef1" || name=="ofWord1Ref1"
 _->False

-- | Java-parity factory-staging discipline for mixed capture/factory
-- methods: mirrors the @LexicalFinishedChecks@
-- @checkOfRef1Window@\/@checkOfWord1Ref1Window@ refusal, which rejects
-- a factory stage store through a captured bank-array local with
-- "thunk factory stage reuses a captured bank array local". The
-- Haskell carrier exempts verified staging positions by construction,
-- so this predicate (not the carrier) is what pins the fixed slot
-- choice on real emitter output.
-- See Note [Thunk factory staging slot] in ModuleLexicalThunkMethods.
factoryStageDisjoint :: [FinishedOp] -> Either String ()
factoryStageDisjoint code=do
 arrays<-mapM arraySlot [i | (i,FInvokeStatic "ghcjvm.rts.HeapClosureOps" name _) <- indexed
   ,name=="captureWords" || name=="captureRefs"]
 stages<-mapM stageSlot [(i,name) | (i,FInvokeStatic "ghcjvm.rts.Thunk" name _) <- indexed
   ,name=="ofRef1" || name=="ofWord1Ref1"]
 unless (null [kept | kept<-stages,kept `elem` arrays])
   (Left "thunk factory stage reuses a captured bank array local")
 where
  indexed=zip [0 :: Int ..] code
  arraySlot i=case drop (i+1) code of
   FStoreRef kept : _->Right kept
   _->Left "capture helper has no array store"
  stageSlot (i,name)=case drop (i-offset name) code of
   FStoreRef kept : _ | i>=offset name->Right kept
   _->Left "factory call has no staging store"
  offset name=if name=="ofRef1" then 6 else 7

-- | Mixed capture/factory controls -- See Note [Thunk factory staging
-- slot] in ModuleLexicalThunkMethods: one method packs a @(1,1)@
-- captured-array thunk AND stages two factory thunks (@ofRef1@,
-- @ofWord1Ref1@) through the method scratch slot. The mixed method
-- validates through the native carrier and satisfies the Java-parity
-- slot rule; the same method with one stage rewritten onto the
-- captured refs array slot (the pre-fix emitter shape) violates the
-- slot rule with the exact Java diagnostic; and capture prefixes that
-- disagree with the target geometry still refuse through the carrier.
mixedCaptureFactoryControls :: IO ()
mixedCaptureFactoryControls=do
 let owner=LM.Identity "binding" "u" "M" "tmod" "v" Nothing Nothing
     cls="hs/u/M"
     infoM=MethodInfo 5 Thunk "b5" 0 0 0 0 0 False
     infoCap=MethodInfo 6 Thunk "b6" 2 1 1 1 1 True
     infoR1=MethodInfo 7 Thunk "b7" 1 0 1 0 1 False
     infoW1R1=MethodInfo 8 Thunk "b8" 2 1 1 1 1 True
     prefix=[FLabel "b5",FLoadRef 1,FLdcInt 0,FLdcInt 0
       ,FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z",FIfNe "ok"
       ,FLoadRef 1,FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I",FIReturn,FLabel "ok"]
     ownInfoAt target=[FLoadRef 0,FGetField cls "infos" "[Lghcjvm/rts/Info;",FLdcInt target,FArrayLoad]
     end=[FLdcInt 2,FIReturn]
     mkMethod info code=FinishedMethod owner cls (miName info) "(Lghcjvm/rts/Fiber;)I"
       "aa" "bb" 10 [info] code
     stubTarget info=mkMethod info [FLabel (miName info),FLdcInt 2,FIReturn]
     scope=[LexicalMethodScope owner infoM 5 False
       ,LexicalMethodScope owner infoCap 6 True
       ,LexicalMethodScope owner infoR1 7 True
       ,LexicalMethodScope owner infoW1R1 8 True]
     carrier ms m=
       validateFinishedMethodWithLexicalInfos scope [] [] [owner]
         [(owner,5),(owner,6),(owner,7),(owner,8)] ms m
     capturedWindow=
       [FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "w" "[J",FLdcInt 1
       ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J",FStoreRef 2
       ,FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",FLdcInt 1
       ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;",FStoreRef 3
       ,FNew "ghcjvm.rts.Thunk",FDup]++ownInfoAt 6
       ++[FLoadRef 2,FLoadRef 3
       ,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",FStoreRef 4]
     factoryR1=
       [FLoadRef 4,FStoreRef 5]++ownInfoAt 7
       ++[FLoadRef 5,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 6]
     factoryW1R1=
       [FLoadRef 6,FStoreRef 5]++ownInfoAt 8
       ++[FLoadWord 7,FLoadRef 5
       ,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1Ref1" "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 9]
     good=mkMethod infoM (prefix++capturedWindow++factoryR1++factoryW1R1++end)
     targets=map stubTarget [infoCap,infoR1,infoW1R1]
 assert "mixed capture/factory method validates through the native carrier"
   (isRight (carrier (good:targets) good))
 assert "mixed method stages factories outside the captured array locals"
   (isRight (factoryStageDisjoint (fmCode good)))
 let colliding=mkMethod infoM (prefix++capturedWindow
       ++[FLoadRef 4,FStoreRef 3]++ownInfoAt 7
       ++[FLoadRef 3,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",FStoreRef 6]
       ++factoryW1R1++end)
 assert "factory stage through the captured refs array refuses the Java slot rule"
   (factoryStageDisjoint (fmCode colliding)==Left "thunk factory stage reuses a captured bank array local")
 let badCounts=mkMethod infoM (prefix
       ++[FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "w" "[J",FLdcInt 2
       ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J",FStoreRef 2
       ,FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",FLdcInt 1
       ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;",FStoreRef 3
       ,FNew "ghcjvm.rts.Thunk",FDup]++ownInfoAt 6
       ++[FLoadRef 2,FLoadRef 3
       ,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",FStoreRef 4]
       ++factoryR1++factoryW1R1++end)
 assert "mixed method with capture prefixes disagreeing with its target refuses"
   (isLeft (carrier (badCounts:targets) badCounts))
 putStrLn "ModuleLexicalThunkMethodsCheck: mixed capture/factory stage-slot controls passed"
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

-- | Lexical resume-unpack controls -- See Note [General lexical resume unpacking]
-- in ModuleLexicalThunkMethods: the decision table behind
-- lowering lone-DEFAULT and multi-field unpack resumes. A lifted pair
-- projects @r0@/@r1@, a single reference projects @r0@, a single word
-- projects @w0@, and the empty shape projects nothing; the emitted
-- windows are exactly the carrier validator's feed/use shapes. A
-- third field, a double payload, a binder/layout disagreement, an
-- unboxed layout and a missing request descriptor each refuse.
resumeUnpackControls :: IO ()
resumeUnpackControls=do
 assert "lifted pair projects r0/r1 through R2"
   (resumeFieldReads pairCtx pairLocals (conIdent "(,)") [sBinder,eBinder]
     ==Right [(sLocal,r2,"r0",obj),(eLocal,r2,"r1",obj)])
 assert "R2 field reads reload the delivered constructor per field"
   ((concat <$> mapM resumeFieldRead [(sLocal,r2,"r0",obj),(eLocal,r2,"r1",obj)])
     ==Right [FLoadRef 1,rBank,FLdcInt 0,FArrayLoad,FCheckCast r2,FGetField r2 "r0" obj,FStoreRef 3
             ,FLoadRef 1,rBank,FLdcInt 0,FArrayLoad,FCheckCast r2,FGetField r2 "r1" obj,FStoreRef 4])
 assert "single reference projects r0 through R1"
   (resumeFieldReads soloCtx soloLocals (conIdent "Solo") [sBinder]
     ==Right [(sLocal,r1,"r0",obj)])
 assert "R1 field read keeps the exact validator window"
   (resumeFieldRead (sLocal,r1,"r0",obj)
     ==Right [FLoadRef 1,rBank,FLdcInt 0,FArrayLoad,FCheckCast r1,FGetField r1 "r0" obj,FStoreRef 3])
 assert "single word projects w0 through W1"
   (resumeFieldReads intCtx intLocals (conIdent "I#") [nBinder]
     ==Right [(nLocal,w1,"w0","J")])
 assert "W1 field read keeps the exact validator window"
   (resumeFieldRead (nLocal,w1,"w0","J")
     ==Right [FLoadRef 1,rBank,FLdcInt 0,FArrayLoad,FCheckCast w1,FGetField w1 "w0" "J",FStoreWord 5])
 assert "empty shape projects no field"
   (resumeFieldReads unitCtx unitLocals (conIdent "()") []==Right [])
 assert "third field leaves the validated carrier read set"
   (isLeft (resumeFieldReads tripleCtx tripleLocals (conIdent "(,,)") [sBinder,eBinder,tBinder]))
 assert "double payload leaves the INT/REF carrier family"
   (isLeft (resumeFieldReads doubleCtx doubleLocals (conIdent "D#") [dBinder]))
 assert "request/source field disagreement refuses"
   (isLeft (resumeFieldReads mismatchCtx pairLocals (conIdent "(,)") [sBinder,eBinder]))
 assert "binder/source field disagreement refuses"
   (isLeft (resumeFieldReads pairCtx pairLocals (conIdent "(,)") [nBinder,eBinder]))
 assert "unboxed layout refuses"
   (isLeft (resumeFieldReads unboxedCtx pairLocals (conIdent "(,)") [sBinder,eBinder]))
 assert "missing request descriptor refuses"
   (isLeft (resumeFieldReads missingCtx pairLocals (conIdent "(,)") [sBinder,eBinder]))
 putStrLn "ModuleLexicalThunkMethodsCheck: resume-unpack decision controls passed"
 where
  lifted=[AstRep "lifted"]
  word=[AstRep "int"]
  obj="Ljava/lang/Object;"
  r1="ghcjvm.rts.Con$R1"
  r2="ghcjvm.rts.Con$R2"
  w1="ghcjvm.rts.Con$W1"
  rBank=FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  conIdent name=AstIdent ConstructorEntity (Just "u") (Just "M") "d" name Nothing Nothing
  tyconIdent name=AstIdent TyconEntity (Just "u") (Just "M") "t" name Nothing Nothing
  conId name=LM.Identity "constructor" "u" "M" name "d" Nothing Nothing
  binder name reps ordinal=AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) reps Nothing
  sBinder=binder "s" lifted 10
  eBinder=binder "e" lifted 11
  tBinder=binder "t" lifted 12
  nBinder=binder "n" word 13
  dBinder=binder "d" [AstRep "double"] 14
  sLocal=Local (AstIdent BindingEntity Nothing Nothing "v" "s" Nothing (Just 10)) R 3
  eLocal=Local (AstIdent BindingEntity Nothing Nothing "v" "e" Nothing (Just 11)) R 4
  tLocal=Local (AstIdent BindingEntity Nothing Nothing "v" "t" Nothing (Just 12)) R 5
  nLocal=Local (AstIdent BindingEntity Nothing Nothing "v" "n" Nothing (Just 13)) W 5
  wildLocal=Local (AstIdent BindingEntity Nothing Nothing "v" "wild" Nothing (Just 9)) R 2
  pairLocals=[wildLocal,sLocal,eLocal]
  soloLocals=[wildLocal,sLocal]
  intLocals=[wildLocal,nLocal]
  unitLocals=[wildLocal]
  tripleLocals=[wildLocal,sLocal,eLocal,tLocal]
  doubleLocals=[wildLocal,Local (AstIdent BindingEntity Nothing Nothing "v" "d" Nothing (Just 14)) R 3]
  mkDoc con tycon tag arity layout=AstDoc "" "u" "M" [] []
    [AstConstructor con tycon tag arity layout] [] []
  mkReq name tag reps=ModuleRequest "u" "M" "aa" "bb" [] Nothing [] [] []
    [LM.Constructor (conId name) (fromInteger tag) reps] [] [] [] [] [] []
  mkCtx reqName con tycon tag arity layout reqReps=Context
    (mkDoc con tycon tag arity layout) (mkReq reqName tag reqReps)
    dummyAlt dummyBody []
  dummyAlt=RefLexicalBodyAlt owner 0 Thunk 0 0 [] [] [] [] [] [] []
  dummyBody=AstLit (NumberLiteral "int" "0")
  owner=LM.Identity "binding" "u" "M" "tmod" "v" Nothing Nothing
  pairCtx=mkCtx "(,)" (conIdent "(,)") (tyconIdent "(,)") 1 2
    (FieldReps [AstRep "lifted",AstRep "lifted"]) ["lifted","lifted"]
  soloCtx=Context
    (mkDoc (conIdent "Solo") (tyconIdent "Solo") 1 1 (FieldReps [AstRep "lifted"]))
    (mkReq "Solo" 1 ["lifted"]) dummyAlt dummyBody []
  intCtx=Context
    (mkDoc (conIdent "I#") (tyconIdent "Int") 1 1 (FieldReps [AstRep "int"]))
    (mkReq "I#" 1 ["int"]) dummyAlt dummyBody []
  unitCtx=Context
    (mkDoc (conIdent "()") (tyconIdent "()") 1 0 (FieldReps []))
    (mkReq "()" 1 []) dummyAlt dummyBody []
  tripleDoc=AstDoc "" "u" "M" [] []
    [AstConstructor (conIdent "(,,)") (tyconIdent "(,,)") 1 3
      (FieldReps [AstRep "lifted",AstRep "lifted",AstRep "lifted"])] [] []
  tripleCtx=Context tripleDoc (mkReq "(,,)" 1 ["lifted","lifted","lifted"]) dummyAlt dummyBody []
  doubleDoc=AstDoc "" "u" "M" [] []
    [AstConstructor (conIdent "D#") (tyconIdent "Double") 1 1 (FieldReps [AstRep "double"])] [] []
  doubleCtx=Context doubleDoc (mkReq "D#" 1 ["double"]) dummyAlt dummyBody []
  mismatchCtx=mkCtx "(,)" (conIdent "(,)") (tyconIdent "(,)") 1 2
    (FieldReps [AstRep "int",AstRep "int"]) ["lifted","lifted"]
  unboxedCtx=mkCtx "(,)" (conIdent "(,)") (tyconIdent "(,)") 1 2
    (UnboxedLayout "tuple") ["lifted","lifted"]
  missingCtx=Context
    (mkDoc (conIdent "(,)") (tyconIdent "(,)") 1 2 (FieldReps [AstRep "lifted",AstRep "lifted"]))
    (mkReq "Other" 1 ["lifted"]) dummyAlt dummyBody []
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False

-- | Multi-way dispatch resume controls -- See Note [General lexical
-- multi-way resume dispatch] in ModuleLexicalThunkMethods: a
-- suspending two-data-alternative case over an application lowers to a
-- flat tag dispatch with per-arm source-driven field projection. The
-- empty/single-reference shape validates through the native carrier
-- (the exact tag window, one compare, the @R1@ projection on the
-- single-field arm and no projection on the empty arm); a double
-- payload, a request/source field disagreement, a duplicated
-- constructor, a non-data alternative and a doubled DEFAULT each
-- refuse, and the split discipline keeps a lone DEFAULT out of the
-- dispatch lane.
multiwayDispatchControls :: IO ()
multiwayDispatchControls=do
  assert "two-way empty/single-reference case splits into two data arms"
    (splitDispatchAlts [nothingAlt unitBranch, justAlt unitBranch]
      ==Right ([(0, nothingCon, [], unitBranch), (1, justCon, [rBinder], unitBranch)], Nothing))
  assert "three-way case splits into three data arms"
    (splitDispatchAlts [nothingAlt unitBranch, justAlt unitBranch, secondJustAlt unitBranch]
      ==Right ([(0, nothingCon, [], unitBranch), (1, justCon, [rBinder], unitBranch)
        , (2, justCon2, [rBinder], unitBranch)], Nothing))
  assert "trailing DEFAULT becomes the untargeted fallthrough"
    (splitDispatchAlts [nothingAlt unitBranch, justAlt unitBranch, defaultAlt unitBranch]
      ==Right ([(0, nothingCon, [], unitBranch), (1, justCon, [rBinder], unitBranch)], Just (2, unitBranch)))
  assert "single data alternative with DEFAULT keeps one compare"
    (splitDispatchAlts [justAlt unitBranch, defaultAlt unitBranch]
      ==Right ([(0, justCon, [rBinder], unitBranch)], Just (1, unitBranch)))
  assert "lone DEFAULT is not a dispatch"
    (isLeft (splitDispatchAlts [defaultAlt unitBranch]))
  assert "doubled DEFAULT refuses"
    (isLeft (splitDispatchAlts [nothingAlt unitBranch, defaultAlt unitBranch, defaultAlt unitBranch]))
  assert "non-trailing DEFAULT refuses"
    (isLeft (splitDispatchAlts [nothingAlt unitBranch, defaultAlt unitBranch, justAlt unitBranch]))
  assert "non-data alternative refuses"
    (isLeft (splitDispatchAlts [nothingAlt unitBranch, litAlt unitBranch]))
  assert "repeated constructor refuses"
    (isLeft (splitDispatchAlts [nothingAlt unitBranch, nothingAlt unitBranch]))
  assert "DEFAULT with binders refuses"
    (isLeft (splitDispatchAlts [nothingAlt unitBranch, AstAlt DefaultAlt [rBinder] unitBranch]))
  lowered<-either fail pure (lowerDispatchResume entryCtx entryResume wildBinder [nothingAlt unitBranch, justAlt unitBranch])
  assert "dispatch resume keeps its source owner and return-point geometry"
    (fmBinding lowered==owner && fmInfos lowered==[lexicalMethodInfo entryResume])
  let code=fmCode lowered
  assert "dispatch opens the exact tag window on the delivered constructor"
    (hasWindow code)
  assert "first data arm compares its source tag and jumps to its label"
    (hasSubsequence [FLoadInt wordSlot, FI2L, FLdcLong 1, FLCmp, FIfEq "alt0", FGoto "alt1"] code)
  assert "empty arm stores the delivered value with no projection"
    (hasSubsequence [FLabel "alt0", FLoadRef 1, rBank, FLdcInt 0, FArrayLoad
      , FStoreRef wildSlot] code)
  assert "single-reference arm projects r0 through R1"
    (hasSubsequence [FCheckCast r1, FGetField r1 "r0" obj, FStoreRef refSlot] code
      && length [() | FCheckCast cls<-code, cls==r2]==0)
  assert "dispatch resume carries two arms plus the reserve-fail return"
    (length [() | FIReturn<-code]==3 && length [() | FLabel _<-code]==4)
  either fail pure (carrier [stubEntry, lowered] lowered)
  assert "binder against its source field representation refuses"
    (isLeft (lowerDispatchResume entryCtx entryResume wildBinder [nothingAlt unitBranch, intFieldAlt unitBranch]))
  assert "request/source field disagreement refuses"
    (isLeft (lowerDispatchResume mismatchCtx entryResume wildBinder [nothingAlt unitBranch, justAlt unitBranch]))
  assert "unknown constructor identity refuses"
    (isLeft (lowerDispatchResume entryCtx entryResume wildBinder [nothingAlt unitBranch, unknownAlt unitBranch]))
  assert "triple-field arm leaves the validated carrier read set"
    (isLeft (lowerDispatchResume tripleCtx entryResume wildBinder [tripleAlt unitBranch, justAlt unitBranch]))
  putStrLn "ModuleLexicalThunkMethodsCheck: multi-way dispatch resume controls passed"
 where
  lifted=[AstRep "lifted"]
  obj="Ljava/lang/Object;"
  r1="ghcjvm.rts.Con$R1"
  r2="ghcjvm.rts.Con$R2"
  rBank=FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  nothingCon=conIdent "Nothing"
  justCon=conIdent "Just"
  justCon2=conIdent "Just2"
  unknownCon=conIdent "Unknown"
  tripleCon=conIdent "(,,)"
  maybeTy=tyconIdent "Maybe"
  unitTy=tyconIdent "()"
  unitCon=conIdent "()"
  wildBinder=binder "wild" lifted 9
  rBinder=binder "r" lifted 10
  wildSlot=2
  refSlot=3
  wordSlot=4
  unitBranch=AstCon unitCon [] []
  nothingAlt branch=AstAlt (DataAlt nothingCon) [] branch
  justAlt branch=AstAlt (DataAlt justCon) [rBinder] branch
  intFieldAlt branch=AstAlt (DataAlt justCon) [binder "n" [AstRep "int"] 13] branch
  secondJustAlt branch=AstAlt (DataAlt justCon2) [rBinder] branch
  unknownAlt branch=AstAlt (DataAlt unknownCon) [rBinder] branch
  tripleAlt branch=AstAlt (DataAlt tripleCon)
    [binder "u" lifted 15, binder "s" lifted 11, binder "t" lifted 12] branch
  litAlt branch=AstAlt (LitAlt (NumberLiteral "int" "0")) [] branch
  defaultAlt branch=AstAlt DefaultAlt [] branch
  conIdent name=AstIdent ConstructorEntity (Just "u") (Just "M") "d" name Nothing Nothing
  tyconIdent name=AstIdent TyconEntity (Just "u") (Just "M") "t" name Nothing Nothing
  binder name reps ordinal=AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) reps Nothing
  owner=LM.Identity "binding" "u" "M" "tmod" "v" Nothing Nothing
  entryInfo=MethodInfo 0 Thunk "b0" 0 0 0 0 0 False
  entryResume=LexicalResumeInfo owner 5 0 [0] [] Nothing
  entryAlt=RefLexicalBodyAlt owner 0 Thunk 0 0 [] [] [] ["lifted"] [] [] []
  entryBody=AstCase (AstApp (binderIdent (binder "f" lifted 20)) []) wildBinder (AlgAlt maybeTy)
    [nothingAlt unitBranch, justAlt unitBranch]
  entryDoc=AstDoc "" "u" "M" [] []
    [ AstConstructor nothingCon maybeTy 1 0 (FieldReps [])
    , AstConstructor justCon maybeTy 2 1 (FieldReps lifted)
    , AstConstructor justCon2 maybeTy 3 1 (FieldReps lifted)
    , AstConstructor unknownCon maybeTy 5 1 (FieldReps lifted)
    , AstConstructor unitCon unitTy 1 0 (FieldReps []) ]
    [ AstTycon maybeTy [(nothingCon, 1), (justCon, 2), (justCon2, 3), (unknownCon, 5)]
    , AstTycon unitTy [(unitCon, 1)] ] []
  entryReq=ModuleRequest "u" "M" "aa" "bb" [] Nothing [] [] []
    [ LM.Constructor (conId "Nothing") 1 []
    , LM.Constructor (conId "Just") 2 ["lifted"]
    , LM.Constructor (conId "Just2") 3 ["lifted"]
    , LM.Constructor (conId "()") 1 [] ] [] [] [] [] [] []
  entryCtx=Context entryDoc entryReq entryAlt entryBody []
  mismatchReq=ModuleRequest "u" "M" "aa" "bb" [] Nothing [] [] []
    [ LM.Constructor (conId "Nothing") 1 []
    , LM.Constructor (conId "Just") 2 ["int"]
    , LM.Constructor (conId "()") 1 [] ] [] [] [] [] [] []
  mismatchCtx=Context entryDoc mismatchReq entryAlt entryBody []
  tripleDoc=AstDoc "" "u" "M" [] []
    [ AstConstructor tripleCon maybeTy 4 3 (FieldReps [AstRep "lifted", AstRep "lifted", AstRep "lifted"])
    , AstConstructor justCon maybeTy 2 1 (FieldReps lifted)
    , AstConstructor unitCon unitTy 1 0 (FieldReps []) ]
    [ AstTycon maybeTy [(tripleCon, 4), (justCon, 2)]
    , AstTycon unitTy [(unitCon, 1)] ] []
  tripleReq=ModuleRequest "u" "M" "aa" "bb" [] Nothing [] [] []
    [ LM.Constructor (conId "(,,)") 4 ["lifted", "lifted", "lifted"]
    , LM.Constructor (conId "Just") 2 ["lifted"]
    , LM.Constructor (conId "()") 1 [] ] [] [] [] [] [] []
  tripleCtx=Context tripleDoc tripleReq entryAlt entryBody []
  conId name=LM.Identity "constructor" "u" "M" name "d" Nothing Nothing
  stubEntry=FinishedMethod owner "hs/u/M" "b0" "(Lghcjvm/rts/Fiber;)I" "aa" "bb" 2 [entryInfo]
    [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 0
    , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "rok0"
    , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn, FLabel "rok0"
    , FLoadRef 1, FLdcInt 2, FIReturn ]
  scope=[LexicalMethodScope owner entryInfo 0 False
    , LexicalMethodScope owner (lexicalMethodInfo entryResume) 0 False]
  carrier ms m=validateFinishedMethodWithLexicalInfos scope [] (mrConstructors entryReq) [owner]
    [(owner, 0), (owner, 5)] ms m
  hasWindow code=case dropWhile (/=FCheckCast "ghcjvm.rts.Con") code of
    FCheckCast _ : FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
      : FGetField "ghcjvm.rts.Info" "tag" "I" : FStoreInt tagSlot : _ | tagSlot==wordSlot->True
    _->False
  hasSubsequence needle haystack=or [take (length needle) dropped==needle | dropped<-tails haystack]
  tails []=[]
  tails rest@(_ : more)=rest : tails more
  assert label ok=unless ok (fail label)
  isLeft (Left _)=True
  isLeft _=False

-- | Upstream @arith001@ lexical controls: the pinned @Main.jstg.json@
-- fixture lowers its @main_sat@ (nested lets over lone-DEFAULT and
-- lifted-pair unpacks) through the lexical lane, every emitted method
-- validates through the native carrier, the four pair resumes carry
-- the exact @R2@ projection window, and exactly one resume (the lone
-- DEFAULT) carries no projection at all.
arith001LexicalControls :: IO ()
arith001LexicalControls=do
 raw<-readFile "tests/e2e/fixtures/upstream-arith001/Main.jstg.json"
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 produced<-either fail pure (produceModule doc (replicate 64 'a') (replicate 64 'b') [])
 let req=pmRequest produced
 alt@RefLexicalBodyAlt{}<-case [a | a@RefLexicalBodyAlt{}<-mrBodyAlts req,rbaIdent a==satOwner] of
   [found]->pure found
   _->fail "arith001 lexical main_sat alternative missing"
 methods<-either fail pure (lowerLexicalThunkMethods doc req alt)
 first:_<-pure methods
 [entryInfo]<-pure (fmInfos first)
 let owner=satOwner
     scope=LexicalMethodScope owner entryInfo 0 False :
       [LexicalMethodScope owner (lexicalMethodInfo row) (case row of LexicalThunkInfo _ label _ _ _ _->fromInteger label; LexicalResumeInfo _ _ entry _ _ _->fromInteger entry)
         (case row of LexicalThunkInfo{}->True;_->False) | row<-bodyAltLexicalInfos alt]
     literals=[(owner,fromInteger (luEntryLabel use),luIndex use) | use<-bodyAltLiteralUses alt]
     labels=[(owner,toInteger (miIndex info)) | method<-methods,info<-fmInfos method]
     carrier ms method=validateFinishedMethodWithLexicalInfos scope literals (mrConstructors req) [owner] labels ms method
     resumes=[method | method<-methods,[info]<-pure (fmInfos method),miKind info==ReturnPoint]
     r2casts method=length [() | FCheckCast "ghcjvm.rts.Con$R2"<-fmCode method]
 mapM_ (either fail pure . carrier methods) methods
 assert "arith001 main_sat lowers entry plus every thunk and resume" (length methods==44)
 assert "arith001 every emitted method keeps its source owner" (all ((==owner) . fmBinding) methods)
 assert "arith001 four pair resumes carry the R2 projection window"
   (length [method | method<-resumes,r2casts method==2]==4)
 assert "arith001 lone DEFAULT resume carries no projection"
   (length [method | method<-resumes,r2casts method==0]==1)
 assert "arith001 no resume reads outside the R2 window" (null
   [() | FCheckCast cls<-concatMap fmCode resumes,cls `notElem` ["ghcjvm.rts.Con$R2"]])
 putStrLn "ModuleLexicalThunkMethodsCheck: upstream arith001 lexical controls passed"
 where
  satOwner=LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
  assert label ok=unless ok (fail label)
