-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-exact FUNCTION/two-alternative lowering. Branch labels are local
-- JVM control flow, never Info entries. Source recursion always bounces through
-- Fiber.next; private thunks are fresh ordinary captured cells.
module ModuleAlgebraicCaseMethods (lowerAlgebraicCaseMethods,lowerAlgebraicEntryMethods) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleAlgebraicBranchContext
import ModuleAlgebraicInfo
import ModuleAlgebraicSource
import ModuleAlgebraicTreeMainMethods (lowerAlgebraicTreeMainMethods)
import ModuleConstructorWorkerPlan (constructorWorkerShape)
import ModuleConstructorWorkerMethods (lowerConstructorWorkerMethods)
import ModuleLexicalThunkPlan (LexicalCapture (..))
import ModuleLexicalThunkMethods
import ModuleProduce (bindingPlacement)
import ModuleRequest

-- | Total strict maximum over arm scratch maxima (INV-QUAL-004: no
-- partial 'maximum'): identical to @maximum (3 : xs)@ on every input;
-- the accumulator is forced at each step so no thunks accumulate.
strictMaxScratch :: [Int] -> Int
strictMaxScratch = go 3
  where
    go acc [] = acc
    go acc (x : xs) =
      let acc2 = if x > acc then x else acc
       in acc2 `seq` go acc2 xs

lowerAlgebraicCaseMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerAlgebraicCaseMethods doc req alt@RefAlgebraicBodyAlt{}=do
 validateSourceModuleRequest doc req
 source<-deriveAlgebraicFunctionContext doc (rbaIdent alt)
 expected<-deriveAlgebraicFunctionInfos doc (rbaIdent alt) (rbaLabel alt)
 (base,labels,_)<-bindingPlacement doc (rbaIdent alt)
 unless (base==rbaLabel alt && rbaInfoIndex alt==fromInteger base && labels==base:map algebraicInfoLabel expected
   && bodyAltAlgebraicInfos alt==expected && alt `elem` mrBodyAlts req)
   (Left "algebraic case alternative does not match source/global placement")
 body<-case [expression | AstBindGroup _ binds<-astItems doc,AstBind binder AstClosure{closureBody=expression}<-binds,key (binderIdent binder)==Just (rbaIdent alt)] of
   [expression]->Right expression
   _->Left "algebraic source owner body is ambiguous"
 let ctx=Context doc req alt body []
     rows=bodyAltAlgebraicInfos alt
     owner="hs/"++astUnit doc++"/"++map (\c->if c=='.' then '/' else c) (astModule doc)
     make label info maxLocals code=FinishedMethod (rbaIdent alt) owner (name label) "(Lghcjvm/rts/Fiber;)I"
       (mrDocHash req) (mrSrcHash req) maxLocals [info] (FLabel (name label):code)
     resumeLabel=base+1
     entry=make base (algebraicEntryInfo base) 2
       (reserve "reserve" (0,1)++[FLoadRef 1]++ownInfo ctx resumeLabel
        ++[FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V",FLdcInt 1,FIReturn])
 arms<-mapM (arm ctx rows source) (treeCaseAlternatives source)
 let leaf=[(treeAlternativeTag a,treeAlternativeIndex a) | a<-treeCaseAlternatives source,length (treeAlternativeFields a)==1]
     branch=[treeAlternativeIndex a | a<-treeCaseAlternatives source,length (treeAlternativeFields a)==2]
 (leafTag,leafIndex,branchIndex)<-case (leaf,branch) of ([(tag,index)],[other])->Right (tag,index,other);_->Left "algebraic dispatch lacks exact Leaf/Branch source arms"
 -- DEFAULT-only algebraic cases never reach this dispatch: the line above
 -- refuses anything but exact Leaf/Branch data arms. Were a DEFAULT-only
 -- case (T5913/T7126 superclass selection, scrutinee a bare function Pap)
 -- to arrive here, the Con checkcast below must be skipped per the
 -- Codegen.java alg guard (@if (!alts.isEmpty())@).
 let dispatch=bankRead R 0++[FCheckCast "ghcjvm.rts.Con",FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
       ,FGetField "ghcjvm.rts.Info" "tag" "I",FStoreInt 2,FLoadInt 2,FI2L,FLdcLong (toInteger leafTag),FLCmp
       ,FIfEq (armLabel leafIndex),FGoto (armLabel branchIndex)]
     resumeInfo=algebraicMethodInfo (AlgebraicResumeInfo (rbaIdent alt) resumeLabel base [])
     resumeMethod=make resumeLabel resumeInfo (strictMaxScratch (map fst arms)) (dispatch++concatMap snd arms)
 private<-mapM (privateMethod ctx rows source make) [row | row@AlgebraicThunkInfo{}<-rows]
 pure (entry:resumeMethod:private)
lowerAlgebraicCaseMethods _ _ _=Left "algebraic case methods require the explicit algebraic alternative"

arm :: Context -> [AlgebraicInfo] -> TreeBranchContext -> TreeAlternativeContext -> Either String (Int,[FinishedOp])
arm ctx rows source alternative=do
 let captures=[LexicalCapture (binderIdent b) (binderReps b) | b<-treeCaseBinder source:treeAlternativeFields alternative]
 locals<-localsFor captures (treeAlternativeBody alternative)
 let (_,_,scratch)=temps locals
     popInfo=[FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop]
     prefix=[FLabel (armLabel (treeAlternativeIndex alternative))]
 if length (treeAlternativeFields alternative)==1 then case treeAlternativeBody alternative of
   AstCon con args _->do
     target<-local locals (binderIdent (treeCaseBinder source))
     allocated<-constructorAllocation ctx locals target con args
     pure (scratch+1,prefix++popInfo++allocated++clearRefs locals++bankWrite R 0 [load target]++[FLdcInt 2,FIReturn])
   _->Left "algebraic Leaf source result changed"
 else do
   extracted<-concat <$> mapM (\(index,binder)->do
     target<-local locals (binderIdent binder)
     pure (bankRead R 0++[FCheckCast "ghcjvm.rts.Con$R2",FGetField "ghcjvm.rts.Con$R2" ("r"++show index) "Ljava/lang/Object;",store target]))
       (zip [0::Int ..] (treeAlternativeFields alternative))
   emitted<-emitSpine ctx rows locals (treeAlternativePath alternative) (treeAlternativeBody alternative)
   -- The old frame and incoming cons remain intact on reservation failure.
   -- After success, extraction/allocation is one non-semantic-point region.
   pure (scratch+1,prefix++reserveWith "tree_branch_ready" "reserveCurrentSegment" (treeAlternativeOutgoing alternative)
     ++popInfo++extracted++emitted)

privateMethod :: Context -> [AlgebraicInfo] -> TreeBranchContext
 -> (Integer -> MethodInfo -> Int -> [FinishedOp] -> FinishedMethod) -> AlgebraicInfo -> Either String FinishedMethod
privateMethod ctx rows source make row@(AlgebraicThunkInfo _ label ident path captures)=do
 entry<-case [entry | entry<-treeCasePrivateEntries source,treePrivatePath entry==path,treePrivateLocal entry==ident,treePrivateCaptures entry==captures] of
   [entry]->Right entry
   _->Left "algebraic private source entry is not exact"
 let body=treePrivateBody entry
 locals<-localsFor captures body
 loads<-concat <$> mapM (\(index,capture)->do
   target<-local locals (captureIdentity capture)
   pure (bankRead R index++[store target])) (zip [0..] captures)
 cost<-budget body
 emitted<-emitSpine ctx rows locals (path++[TreeLetRhs]) body
 let (_,_,scratch)=temps locals
 pure (make label (algebraicMethodInfo row) (scratch+1) (reserve "reserve" cost++loads++emitted))
privateMethod _ _ _ _ _=Left "algebraic private method expected a thunk row"

emitSpine :: Context -> [AlgebraicInfo] -> [Local] -> [TreePathStep] -> AstExpr -> Either String [FinishedOp]
emitSpine ctx@(Context _ req alt _ _) rows locals path expression=case expression of
 AstLet False [AstBind binder rhs] body->do
   target<-local locals (binderIdent binder)
   allocated<-case rhs of
     AstClosure{}->do
       (label,captures)<-case [(label,captures) | AlgebraicThunkInfo _ label ident actualPath captures<-rows,actualPath==path,ident==binderIdent binder] of
         [match]->Right match
         _->Left "algebraic allocation has no exact private source row"
       values<-mapM (loadVar ctx locals . captureIdentity) captures
       arrays<-packArrays locals [] values
       let (wordsTemp,refsTemp,_)=temps locals
       pure (arrays++[FNew "ghcjvm.rts.Thunk",FDup]++ownInfo ctx label
         ++[FLoadRef wordsTemp,FLoadRef refsTemp,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",store target])
     AstConRhs _ con args _->constructorAllocation ctx locals target con args
   remaining<-emitSpine ctx rows locals (path++[TreeLetTail]) body
   pure (allocated++remaining)
 AstApp fun [AstVar child] | key fun==Just (rbaIdent alt)->do
   value<-loadVar ctx locals child
   row<-case [row | row<-mrBindings req,mbId row==rbaIdent alt] of [row]->Right row;_->Left "algebraic own Function declaration is ambiguous"
   unless (mbKind row==LM.KindFunction && mbArity row==Just 1 && mbArgReps row==Just ["lifted"] && mbResultReps row==Just ["lifted"]
     && mbLabel row==Just (rbaLabel alt)) (Left "algebraic own tail call is not exactly saturated source R1")
   pure (clearRefs locals++bankWrite R 0 value++[FLoadRef 1]++ownInfo ctx (rbaLabel alt)
     ++[FPutField fiber "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn])
 AstApp fun args->tailCall ctx locals fun args
 _->Left "algebraic spine source flow changed"

budget :: AstExpr -> Either String (Int,Int)
budget (AstLet False [_] body)=budget body
budget (AstApp _ [_])=Right (0,0)
budget (AstApp _ [_,_,_])=Right (0,4)
budget _=Left "algebraic source outgoing frame spine changed"
reserveWith :: String -> String -> (Int,Int) -> [FinishedOp]
reserveWith ready helper (words_,refs)=[FLoadRef 1,FLdcInt words_,FLdcInt refs,FInvokeVirtual fiber helper "(II)Z",FIfNe ready
 ,FLoadRef 1,FInvokeVirtual fiber "reserveFailed" "()I",FIReturn,FLabel ready]
armLabel :: Int -> String
armLabel index="tree_alt"++show index
name :: Integer -> String
name label="b"++show label
fiber :: String
fiber="ghcjvm.rts.Fiber"
key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just unit) (Just modul) "v" name_ parent ordinal)=Just (LM.Identity "binding" unit modul name_ "v" (fmap fromInteger ordinal) parent)
key _=Nothing


-- Complete source-global placement is checked here, beyond the component
-- helpers' supplied placement inputs. Both entry and library assembly reuse it.
lowerAlgebraicEntryMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerAlgebraicEntryMethods doc req alt
 | constructorWorkerShape doc ident=do
   sourceSingle
   lowerConstructorWorkerMethods doc req alt
 | algebraicTreeMainShape doc ident=do
   sourceSingle
   refs<-algebraicTreeMainRefs doc ident
   case refs of
     [target]->do
       (targetLabel,_,_)<-bindingPlacement doc target
       unless ([mbLabel b | b<-mrBindings req,mbId b==target]==[Just targetLabel])
         (Left "tree CAF provided target is not source-global Function placement")
     _->Left "tree CAF has no exact source Function reference"
   lowerAlgebraicTreeMainMethods doc req alt
 | otherwise=lowerAlgebraicCaseMethods doc req alt
 where
 ident=rbaIdent alt
 sourceSingle=do
   validateSourceModuleRequest doc req
   (label,labels,_)<-bindingPlacement doc ident
   unless (rbaLabel alt==label && rbaInfoIndex alt==fromInteger label && labels==[label])
     (Left "algebraic single entry is not the complete source-global placement")
