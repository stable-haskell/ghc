-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned T7689 baseline plus explicitly synthetic source mutations.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleLexicalThunkPlan
import System.Environment (getArgs)

main :: IO ()
main=do
 args<-getArgs
 path<-case args of
   []->pure "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json"
   [input]->pure input
   _->fail "usage: lexical-thunk-plan-check [actual-T7689.jstg.json]"
 raw<-readFile path
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 let owner=LM.Identity "binding" "main" "Main" "main" "v" Nothing Nothing
 plan<-either fail pure (analyzeLexicalThunkPlan doc owner)
 let thunks=lexicalThunks plan
     layouts=[(length [() | c<-thunkCaptures t,captureReps c==[AstRep "int"]]
              ,length [() | c<-thunkCaptures t,captureReps c==[AstRep "lifted"]]) | t<-thunks]
     saved=[(length [() | c<-caseSaved site,captureReps c==[AstRep "int"]]
            ,length [() | c<-caseSaved site,captureReps c==[AstRep "lifted"]]) | site<-lexicalCases plan]
 assert "actual local thunk inventory" (length thunks==136)
 assert "actual captured environment maximum" (strictMaxLayout layouts==(4,4))
 assert "actual boxed-case suspension liveness" (saved==[(0,0),(1,0),(2,3),(3,3)])
 assert "source thunk arities remain nullary" (all ((==0) . thunkSourceArity) thunks)
 assert "actual source byte literals" (length (lexicalLiterals plan)==4)
 complex<-case [t | t<-thunks,length (thunkCaptures t)==8] of t:_->pure t; _->fail "actual mixed capture example missing"
 assert "actual mixed environment keeps source capture order"
   (map captureReps (thunkCaptures complex)==map (\r->[AstRep r]) ["int","int","lifted","int","lifted","int","lifted","lifted"])
 oldRaw<-readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
 oldDoc<-either fail pure (parseJson oldRaw >>= readAstDoc)
 oldPlan<-either fail pure (analyzeLexicalThunkPlan oldDoc owner{LM.identName="main_sat",LM.identOrd=Just 0})
 assert "existing closed-zero private allocation paths retain their convention"
   (map thunkPath (lexicalThunks oldPlan)==[[1],[1,0,1],[1,0,1,0,1]])
 print ("actual saved W/R",saved)
 print ("typed metadata example",thunkLocal complex,thunkPath complex,thunkSourceArity complex,thunkIncomingWords complex,thunkIncomingRefs complex)
 let duplicates=[item | item@(AstBindGroup _ bs)<-astItems doc,any (\(AstBind b _)->binderIdent b==ownerAst) bs]
 assert "duplicate exact owner refuses" (refuses (analyzeLexicalThunkPlan doc{astItems=astItems doc++duplicates} owner))
 let badConstructors=[AstConstructor i tc tag arity (UnboxedLayout "tuple") | AstConstructor i tc tag arity _<-astConstructors doc,identName i=="I#"]
 assert "invalid duplicate constructor is not filtered away" (refuses (analyzeLexicalThunkPlan doc{astConstructors=astConstructors doc++badConstructors} owner))
 let captureMutation=mutateThunks (\rhs->case rhs of closure@AstClosure{}->closure{closureFree=closureFree closure++[AstIdent BindingEntity Nothing Nothing "v" "absent" Nothing (Just 999)]}; _->rhs) doc
 assert "out-of-scope capture refuses" (refuses (analyzeLexicalThunkPlan captureMutation owner))
 let updateMutation=mutateThunks (\rhs->case rhs of closure@AstClosure{}->closure{closureUpdate="reentrant"}; _->rhs) doc
 assert "local thunk updatability is preserved" (refuses (analyzeLexicalThunkPlan updateMutation owner))
 putStrLn "ModuleLexicalThunkPlanCheck: actual typed capture/case/literal inventory and synthetic refusal controls passed; method emission UNIMPLEMENTED"
 where
 ownerAst=AstIdent BindingEntity (Just "main") (Just "Main") "v" "main" Nothing Nothing
 assert label ok=unless ok (fail label)
 refuses (Left _)=True
 refuses _=False

-- | Total strict maximum over captured-environment layout pairs
-- (INV-QUAL-004: no partial 'maximum'): identical to 'maximum' on the
-- non-empty layout list (the seed @(0,0)@ sits below every layout, so
-- the seeded fold agrees with the unseeded one); the empty input maps
-- to the seed instead of crashing.
strictMaxLayout :: [(Int, Int)] -> (Int, Int)
strictMaxLayout = go (0, 0)
  where
    go acc [] = acc
    go acc (p : ps) =
      let acc2 = if p > acc then p else acc
       in acc2 `seq` go acc2 ps

-- The mapper is called only with closures, but its type stays total to avoid
-- using partial record updates in synthetic tests.
mutateThunks :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mutateThunks f doc=doc{astItems=[case item of AstBindGroup rec bs->AstBindGroup rec (map top bs); _->item | item<-astItems doc]}
 where
 top (AstBind b c@AstClosure{})=AstBind b c{closureBody=walk (closureBody c)}
 top binding=binding
 walk (AstLet rec bs body)=AstLet rec [case binding of AstBind b c@AstClosure{}->AstBind b (f c); _->binding | binding<-bs] (walk body)
 walk (AstCase scrut b typ alts)=AstCase (walk scrut) b typ [AstAlt con fields (walk body) | AstAlt con fields body<-alts]
 walk body=body
