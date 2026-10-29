-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Discriminating carrier refusals for the cgrun007 algebraic FUNCTION
-- profile: codec, source-projection, branch-ownership and liveness
-- controls over the source-derived profile. Positive legs replay the
-- actual capture through codec, source rows, lowering and the finished
-- carrier; each refusal leg rejects exactly one malformed input.
-- Old lexical/private profiles are untouched (Hello/T7689 stable).
-- This is not an executable qualification: JVM/program UNRUN.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import FinishedMethod
import ModuleAlgebraicBranchContext
import ModuleAlgebraicCaseMethods (lowerAlgebraicCaseMethods)
import ModuleAlgebraicInfo
import ModuleProduce
import ModuleRequest
import PlanModel (renderJson)

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
 doc<-right "actual captured AST" (parseJson raw >>= readAstDoc)
 produced<-right "actual complete source producer" (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 alt@RefAlgebraicBodyAlt{}<-case [a | a@RefAlgebraicBodyAlt{}<-mrBodyAlts req] of [a]->pure a;_->fail "one algebraic Function alternative expected"
 let owner=rbaIdent alt
     base=rbaLabel alt
     rows=bodyAltAlgebraicInfos alt
 right "actual source rows validate" (validateAlgebraicSourceRows doc owner base rows)
 right "actual codec roundtrips every source row" (mapM_ checkRow rows)
 methods<-right "actual five algebraic source methods" (lowerAlgebraicCaseMethods doc req alt)
 assert "five singleton source methods keep entry/private placement"
   (map fmName methods==["b2","b3","b4","b5","b6"] && all ((==1).length.fmInfos) methods)
 context<-right "actual FUNCTION branch context" (deriveAlgebraicFunctionContext doc owner)
 branchIndex<-case [treeAlternativeIndex alternative | alternative<-treeCaseAlternatives context,length (treeAlternativeFields alternative)==2] of
   [index]->pure index;_->fail "one two-field Branch arm expected"
 leafArm<-case [treeAlternativeIndex alternative | alternative<-treeCaseAlternatives context,length (treeAlternativeFields alternative)==1] of
   [index]->pure index;_->fail "one single-field Leaf arm expected"
 let profile=AlgebraicProfile owner (algebraicEntryInfo base) (map algebraicMethodInfo rows) branchIndex
     labelMap=[(owner,label) | label<-[base..base+4]]
     carrier=validateFinishedMethodWithAlgebraicInfos [profile] (mrConstructors req) [owner] labelMap methods
 right "actual carrier validates all five source methods" (mapM_ carrier methods)
 resume<-case methods of (_:second:_)->pure second;_->fail "five source methods expected"
 thunkRow<-case [row | row@AlgebraicThunkInfo{}<-rows] of (row:_)->pure row;_->fail "actual thunk row missing"
 encoded<-right "actual thunk row encodes" (parseJson (renderJson (encodeAlgebraicInfo encodeIdentity thunkRow)))
 wrongArity<-case encoded of
   JObj fields->pure (JObj [(field,if field=="source_arity" then JNum "1" else value) | (field,value)<-fields])
   _->fail "actual thunk row must encode as an object"
 let refuses label input=assert label (isLeft input)
 refuses "non-nullary source arity refuses" (decodeAlgebraicInfo decodeIdentity "carrier" wrongArity)
 refuses "a foreign-module owner cannot borrow source rows"
   (validateAlgebraicSourceRows doc (owner {LM.identModule="Foreign"}) base rows)
 let reordered=changeFunctionCase (\scrut binder typ alts->AstCase scrut binder typ (reverse alts)) doc
 refuses "stale rows cannot certify reordered source alternatives"
   (validateAlgebraicSourceRows reordered owner base rows)
 relocated<-case rows of
   (resumeRow@(AlgebraicResumeInfo{}):AlgebraicThunkInfo identity label local _ captures:rest)->
     pure (resumeRow:AlgebraicThunkInfo identity label local [TreeCaseAlternative leafArm] captures:rest)
   _->fail "actual one-resume three-thunk rows expected"
 refuses "a Leaf-arm Info placement refuses" (validateAlgebraicInfoRows owner base relocated)
 refuses "relocated rows disagree with source projection" (validateAlgebraicSourceRows doc owner base relocated)
 refuses "a branch-arm method name refuses" (carrier (resume {fmName="tree_alt0"}))
 -- The duplicate below doubles the resume method in the module context;
 -- validating the doubled method must refuse at the module declaration
 -- gate before any deep window runs.
 refuses "a duplicated live Info declaration refuses"
   (validateFinishedMethodWithAlgebraicInfos [profile] (mrConstructors req) [owner] labelMap (methods++[resume]) resume)
 putStrLn "ModuleAlgebraicCarrierCheck: actual cgrun007 codec/source/branch/liveness positives and carrier refusals passed; JVM/program UNRUN"
 where
 docHash="6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
 sourceHash="99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False
 checkRow row=case parseJson (renderJson (encodeAlgebraicInfo encodeIdentity row)) >>= decodeAlgebraicInfo decodeIdentity "carrier" of
   Right back->unless (back==row) (Left "codec roundtrip changed a source row")
   Left err->Left err

changeFunctionCase :: (AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> AstExpr) -> AstDoc -> AstDoc
changeFunctionCase f doc=doc{astItems=map item (astItems doc)}
 where
 item (AstBindGroup recursive binds)=AstBindGroup recursive (map binding binds)
 item other=other
 binding (AstBind binder closure@AstClosure{closureBody=AstCase scrut caseBinder typ alts})
  | identName (binderIdent binder)=="height"=AstBind binder closure{closureBody=f scrut caseBinder typ alts}
 binding other=other
