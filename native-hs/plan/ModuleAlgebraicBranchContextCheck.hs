-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleAlgebraicTreePlan
import ModuleAlgebraicBranchContext

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
 doc<-right "actual captured source" (parseJson raw >>= readAstDoc)
 plan<-planFor doc
 context<-right "actual typed FUNCTION branch context" (deriveAlgebraicBranchContext doc plan)
 let arms=treeCaseAlternatives context
     entries=treeCasePrivateEntries context
 assert "one logical FUNCTION argument is preserved" (binderReps (treeCaseArgument context)==[AstRep "lifted"] && treeCaseOwner context==heightTreeFunction (algebraicTreeFunction plan))
 assert "actual source alternatives have explicit indices, full identities and distinct tags"
   (map treeAlternativeIndex arms==[0,1] && length arms==2
     && [treeAlternativeConstructor arm | arm<-arms,length (treeAlternativeFields arm)==1]==[heightTreeLeafConstructor (algebraicTreeFunction plan)]
     && [treeAlternativeConstructor arm | arm<-arms,length (treeAlternativeFields arm)==2]==[heightTreeBranchConstructor (algebraicTreeFunction plan)]
     && distinctSourceTags arms)
 assert "Leaf arm does not reserve Branch outgoing frames" (map treeAlternativeOutgoing arms==[(0,0),(0,4)] && treeCaseEntryOutgoing context==(0,1))
 assert "actual source private capture banks are separately derived" (map treePrivateCaptureBanks entries==[(0,2),(0,1),(0,1)] && map treePrivateSourceArity entries==[0,0,0])
 assert "allocation paths include the source alternative index"
   (map treePrivatePath entries==[[TreeCaseAlternative 1],[TreeCaseAlternative 1,TreeLetRhs],[TreeCaseAlternative 1,TreeLetRhs,TreeLetTail]])
 case entries of
   parent:left:rightEntry:[]->do
     assert "outer result thunk belongs to public FUNCTION" (treePrivateParent parent==TreePublicEntry (treeCaseOwner context))
     let privateOwner=TreePrivateEntry (treeCaseOwner context) (treePrivatePath parent) (treePrivateLocal parent)
     assert "child thunks belong to the outer private RHS, not to its tail" (map treePrivateParent [left,rightEntry]==[privateOwner,privateOwner])
   _->fail "actual private source inventory changed"
 -- Reversing source alternative order preserves semantics but changes path
 -- ownership. Tags do not imply source alternative indices.
 let reversed=changeFunctionCase (\scrut binder typ alts->AstCase scrut binder typ (reverse alts)) doc
 reversePlan<-planFor reversed
 reverseContext<-right "synthetic reordered source alternatives" (deriveAlgebraicBranchContext reversed reversePlan)
 assert "source order, not tag minus one, determines the branch path"
   (map treeAlternativeTag (treeCaseAlternatives reverseContext)==reverse (map treeAlternativeTag arms)
    && map treePrivatePath (treeCasePrivateEntries reverseContext)==[[TreeCaseAlternative 0],[TreeCaseAlternative 0,TreeLetRhs],[TreeCaseAlternative 0,TreeLetRhs,TreeLetTail]])
 let stale=plan{algebraicTreeFunction=(algebraicTreeFunction plan){heightTreeFunction=(treeCaseOwner context){LM.identModule="Foreign"}}}
 assert "a source plan cannot certify a foreign owner" (isLeft (deriveAlgebraicBranchContext doc stale))
 let noBranch=changeFunctionCase (\scrut binder typ alts->AstCase scrut binder typ (take 1 alts)) doc
 assert "missing alternative refuses" (isLeft (deriveAlgebraicBranchContext noBranch plan))
 let repeated=changeFunctionCase (\scrut binder typ alts->AstCase scrut binder typ (take 1 alts++take 1 alts)) doc
 assert "duplicated constructor alternative refuses" (isLeft (deriveAlgebraicBranchContext repeated plan))
 let badIArity=doc{astConstructors=[case row of AstConstructor con tc tag _ reps | identName con=="I#"->AstConstructor con tc tag 0 reps;_->row | row<-astConstructors doc]}
 -- The older pure tree plan did not yet consume the I# representation arity;
 -- the execution context must prove it before any constructor can be emitted.
 badIPlan<-planFor badIArity
 assert "execution context checks source I# representation arity" (isLeft (deriveAlgebraicBranchContext badIArity badIPlan))
 let ints=[row | row@(AstTycon ident _)<-astTycons doc,identName ident=="Int"]
     duplicateInt=doc{astTycons=astTycons doc++ints}
 duplicatePlan<-planFor duplicateInt
 assert "execution context rejects duplicate boxed-result parent declarations" (isLeft (deriveAlgebraicBranchContext duplicateInt duplicatePlan))
 let maxRows=[row | row@(AstExternal ident _ _ _ _ _)<-astExternals doc,identName ident=="max"]
     badRows=[AstExternal ident arity lf details (Just [AstRep "addr"]) dead | AstExternal ident arity lf details _ dead<-maxRows]
     duplicateExternal=doc{astExternals=astExternals doc++badRows}
 duplicateExternalPlan<-planFor duplicateExternal
 assert "invalid duplicate external is not filtered out of source proof" (isLeft (deriveAlgebraicBranchContext duplicateExternal duplicateExternalPlan))
 let outOfScope=changeFunctionCase (\scrut binder typ alts->AstCase scrut binder typ [AstAlt con fields (rewriteChildCalls body) | AstAlt con fields body<-alts]) doc
 outOfScopePlan<-planFor outOfScope
 assert "captured recursive-call operands must resolve in the allocating lexical scope" (isLeft (deriveAlgebraicBranchContext outOfScope outOfScopePlan))
 let worker=heightTreeFunction (algebraicTreeFunction plan)
     duplicateOwner=doc{astItems=astItems doc++[item | item@(AstBindGroup _ binds)<-astItems doc,any (\(AstBind binder _)->matches worker (binderIdent binder)) binds]}
 assert "duplicate full FUNCTION owner refuses" (isLeft (deriveAlgebraicBranchContext duplicateOwner plan))
 putStrLn "ModuleAlgebraicBranchContextCheck: actual cgrun007 FUNCTION/alternative/private ownership and synthetic refusal checks passed; no wire/method/runtime claim"
 where
 entry=LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
 planFor doc=do constructors<-right "source constructors" (algebraicTreeSourceConstructors doc);right "source tree plan" (lowerAlgebraicTreePlan doc constructors entry)
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False

-- | Total strict distinctness over the first two source alternative
-- tags. Pattern-matched: fewer than two alternatives refuse.
distinctSourceTags :: [TreeAlternativeContext]->Bool
distinctSourceTags (first:second:_)=treeAlternativeTag first/=treeAlternativeTag second
distinctSourceTags _=False

matches :: LM.Identity -> AstIdent -> Bool
matches wanted ident=identEntity ident==BindingEntity && identUnit ident==Just (LM.identUnit wanted)
 && identModule ident==Just (LM.identModule wanted) && identNamespace ident==LM.identNs wanted && identName ident==LM.identName wanted
 && fmap fromInteger (identOrdinal ident)==LM.identOrd wanted && identParent ident==LM.identParent wanted

changeFunctionCase :: (AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> AstExpr) -> AstDoc -> AstDoc
changeFunctionCase f doc=doc{astItems=map item (astItems doc)}
 where
 item (AstBindGroup recursive binds)=AstBindGroup recursive (map binding binds)
 item other=other
 binding (AstBind binder closure@AstClosure{closureBody=AstCase scrut caseBinder typ alts})
   | length alts==2=AstBind binder closure{closureBody=f scrut caseBinder typ alts}
 binding other=other

-- A syntactically valid synthetic capture/call pair can still name no binder
-- in its allocating scope. The semantic context must reject that pair.
rewriteChildCalls :: AstExpr -> AstExpr
rewriteChildCalls (AstLet recursive binds tailBody)=AstLet recursive (map binding binds) (rewriteChildCalls tailBody)
 where
 binding (AstBind binder closure@AstClosure{closureBody=AstApp fun [_]})
   | identEntity fun==BindingEntity=AstBind binder closure{closureFree=[ghost],closureBody=AstApp fun [AstVar ghost]}
 binding (AstBind binder closure@AstClosure{})=AstBind binder closure{closureBody=rewriteChildCalls (closureBody closure)}
 binding other=other
 ghost=AstIdent BindingEntity Nothing Nothing "v" "outOfScopeChild" Nothing (Just 99)
rewriteChildCalls body=body
