-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-exact explicit-stack execution for the bounded lexical family.
-- Each block reserves before mutation. Allocations/array copies form a bounded
-- nonsafepoint region; live values are materialized before a value transfer.
module ModuleLexicalThunkMethods
 ( lowerLexicalThunkMethods
 -- Internal source-emitter primitives shared with the additive algebraic
 -- family. These exports do not relax either family's source/carrier checks.
 , Lane (..), Local (..), Context (..), localsFor, constructorAllocation
 , packArrays, tailCall, loadVar, clearRefs, bankRead, bankWrite
 , ownInfo, local, load, store, slot, temps, reserve ) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLexicalThunkPlan
import ModuleLexicalInfo
import ModuleProduce (bindingPlacement)
import ModuleRequest

data Lane=W | R | A deriving (Eq,Show)
data Local=Local AstIdent Lane Int deriving (Eq,Show)
data Context=Context AstDoc ModuleRequest RefBodyAlt AstExpr [LexicalInfo]

lowerLexicalThunkMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerLexicalThunkMethods doc req alt@RefLexicalBodyAlt{}=do
 validateSourceModuleRequest doc req
 _<-analyzeLexicalThunkPlan doc (rbaIdent alt)
 expectedConstructors<-mapM sourceConstructor (astConstructors doc)
 unless (mrConstructors req==expectedConstructors) (Left "lexical constructor request order/layout/tag disagrees with source")
 (base,labels,_)<-bindingPlacement doc (rbaIdent alt)
 let rows=bodyAltLexicalInfos alt
 unless (alt `elem` mrBodyAlts req && mrUnit req==astUnit doc && mrModule req==astModule doc
   && rbaLabel alt==base && rbaInfoIndex alt==fromInteger base
   && labels==base:map lexicalInfoLabel rows) (Left "lexical method placement is not source-derived")
 body<-case [b | AstBindGroup _ bs<-astItems doc,AstBind binder AstClosure{closureBody=b}<-bs,key (binderIdent binder)==Just (rbaIdent alt)] of
   [b]->Right b
   _->Left "lexical method owner source is ambiguous"
 let ctx=Context doc req alt body rows
 root<-entryMethod ctx base [] [] body (MethodInfo (fromInteger base) Thunk (name base) 0 0 0 0 0 False)
 rest<-mapM (one ctx) rows
 pure (root:rest)
lowerLexicalThunkMethods _ _ _=Left "lexical methods require the explicit lexical alternative"

one :: Context -> LexicalInfo -> Either String FinishedMethod
one ctx row=case row of
 LexicalThunkInfo _ label localId path captures _->do
   node<-atPath (rootBody ctx) path
   body<-case node of
     AstLet False [AstBind b AstClosure{closureBody=body}] _ | binderIdent b==localId->Right body
     _->Left "lexical thunk source allocation path changed"
   entryMethod ctx label path captures body (lexicalMethodInfo row)
 LexicalResumeInfo _ label entry path saved _->do
   (captures,body)<-entrySource ctx entry
   locals<-localsFor captures body
   node<-atPath (rootBody ctx) path
   (binder,field,branch)<-case node of
     AstCase _ b (AlgAlt _) [AstAlt (DataAlt _) [field] branch]->Right (b,field,branch)
     _->Left "lexical resume source is not one boxed-Int case"
   cost<-reservation ctx locals (path++[1]) branch
   restore<-concat <$> mapM (popSaved locals) (reverse [c | c<-saved,captureReps c==[AstRep "lifted"]]
     ++reverse [c | c<-saved,captureReps c==[AstRep "int"]])
   boxed<-local locals (binderIdent binder)
   word<-local locals (binderIdent field)
   let prefix=reserve "reserveCurrentSegment" cost
         ++[FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop]++restore
         ++bankRead R 0++[FStoreRef (slot boxed)]
         ++bankRead R 0++[FCheckCast "ghcjvm.rts.Con$W1",FGetField "ghcjvm.rts.Con$W1" "w0" "J",FStoreWord (slot word)]
   code<-emit ctx label locals (path++[1]) branch
   pure (method ctx label locals (lexicalMethodInfo row) (prefix++code))

entryMethod :: Context -> Integer -> [Int] -> [LexicalCapture] -> AstExpr -> MethodInfo -> Either String FinishedMethod
entryMethod ctx label path captures body info=do
 locals<-localsFor captures body
 cost<-reservation ctx locals (if label==rbaLabel (alternative ctx) then [] else path++[0]) body
 loads<-concat <$> mapM (\(c,index)->do
   l<-local locals (captureIdentity c)
   pure (bankRead (lane l) index++[store l])) (captureIndices captures)
 code<-emit ctx label locals (if label==rbaLabel (alternative ctx) then [] else path++[0]) body
 pure (method ctx label locals info (reserve "reserve" cost++loads++code))

entrySource :: Context -> Integer -> Either String ([LexicalCapture],AstExpr)
entrySource ctx label
 | label==rbaLabel (alternative ctx)=Right ([],rootBody ctx)
 | otherwise=case [row | row@(LexicalThunkInfo _ n _ _ _ _)<-infos ctx,n==label] of
   [LexicalThunkInfo _ _ ident path captures _]->do
     node<-atPath (rootBody ctx) path
     case node of AstLet False [AstBind b AstClosure{closureBody=body}] _ | binderIdent b==ident->Right (captures,body)
                  _->Left "lexical entry source path changed"
   _->Left "lexical resume has no unique execution entry"

emit :: Context -> Integer -> [Local] -> [Int] -> AstExpr -> Either String [FinishedOp]
emit ctx label locals path expression=case expression of
 AstLet False [AstBind binder rhs] rest->do
   target<-local locals (binderIdent binder)
   allocated<-case rhs of
     AstClosure{}->thunkAllocation ctx locals path target
     AstConRhs _ con args _->constructorAllocation ctx locals target con args
   remaining<-emit ctx label locals (path++[1]) rest
   pure (allocated++remaining)
 AstCase scrut b (PrimAlt _) [AstAlt DefaultAlt [] body]->do
   target<-local locals (binderIdent b)
   value<-case scrut of
     AstOp (PrimOp op) args _ _->wordOp ctx locals op args
     AstLit (StringLiteral bytes)->case [u | u<-bodyAltLiteralUses (alternative ctx),luEntryLabel u==label,luPath u==path++[0],luBytes u==bytes] of
       [use]->Right [FLoadRef 0,FGetField (owner ctx) "bodyLiterals" "[Ljava/lang/Object;",FLdcInt (luIndex use),FArrayLoad]
       _->Left "literal load is outside its exact source pool occurrence"
     _->Left "lexical inline case source changed"
   branch<-emit ctx label locals (path++[1]) body
   pure (value++[store target]++branch)
 AstCase (AstApp fun args) _ (AlgAlt _) _->do
   row<-case [r | r@(LexicalResumeInfo _ _ _ p _ _)<-infos ctx,p==path] of
     [r]->Right r
     _->Left "lexical suspension lacks its exact resume row"
   saved<-case row of LexicalResumeInfo _ _ _ _ saved _->Right saved; _->Left "expected resume"
   payload<-concat <$> mapM (pushSaved locals) ([c | c<-saved,captureReps c==[AstRep "int"]]++[c | c<-saved,captureReps c==[AstRep "lifted"]])
   call<-tailCall ctx locals fun args
   pure (payload++[FLoadRef 1]++ownInfo ctx (lexicalInfoLabel row)
     ++[FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]++call)
 AstApp fun args->tailCall ctx locals fun args
 _->Left "lexical block emission encountered unsupported source flow"

thunkAllocation :: Context -> [Local] -> [Int] -> Local -> Either String [FinishedOp]
thunkAllocation ctx locals path target=do
 (label,captures)<-case [(label,caps) | LexicalThunkInfo _ label ident p caps _<-infos ctx,p==path,ident==identity target] of
   [(label,caps)]->Right (label,caps)
   _->Left "fresh thunk allocation lacks its exact source entry/captures"
 wordsCode<-mapM (\c->loadVar ctx locals (captureIdentity c)) [c | c<-captures,captureReps c==[AstRep "int"]]
 refsCode<-mapM (\c->loadVar ctx locals (captureIdentity c)) [c | c<-captures,captureReps c==[AstRep "lifted"]]
 arrays<-packArrays locals wordsCode refsCode
 let (tw,tr,_)=temps locals
 pure (arrays++[FNew "ghcjvm.rts.Thunk",FDup]++ownInfo ctx label
   ++[FLoadRef tw,FLoadRef tr,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",store target])

constructorAllocation :: Context -> [Local] -> Local -> AstIdent -> [AstArg] -> Either String [FinishedOp]
constructorAllocation ctx locals target con args=do
 full<-maybe (Left "constructor allocation has no full source identity") Right (constructorKey con)
 (index,reps)<-case [(i,LM.ctorFieldReps row) | (i,row)<-zip [0..] (mrConstructors (request ctx)),LM.ctorId row==full] of
   [found]->Right found
   _->Left "constructor allocation has no unique request descriptor"
 source<-case [(tag,arity,fields) | AstConstructor c _ tag arity (FieldReps fields)<-astConstructors (document ctx),c==con] of
   [(tag,arity,fields)] | arity==toInteger (length args)->Right (tag,map repSpelling fields)
   _->Left "constructor allocation source field layout changed"
 unless (snd source==reps && length reps==length args
   && [LM.ctorTag row | row<-mrConstructors (request ctx),LM.ctorId row==full]==[fromInteger (fst source)]) (Left "constructor request/source field representations disagree")
 values<-mapM (loadArg ctx locals) args
 let wordsCode=[code | (rep,code)<-zip reps values,rep=="int"]
     refsCode=[code | (rep,code)<-zip reps values,rep=="lifted"]
 unless (length wordsCode+length refsCode==length args) (Left "constructor field is outside lexical INT/REF layout")
 let (cls,desc)=shape (length wordsCode) (length refsCode)
 fields<-if cls=="ghcjvm.rts.Con$ConN" then do
   arrays<-packArrays locals wordsCode refsCode
   let (tw,tr,_)=temps locals
   pure (arrays,[FLoadRef tw,FLoadRef tr])
   else pure ([],concat wordsCode++concat refsCode)
 pure (fst fields++[FNew cls,FDup]++constructorInfo ctx index++snd fields
   ++[FInvokeSpecial cls "<init>" desc,store target]
   ++[FLoadRef 1]++constructorInfo ctx index
   ++[FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I",FI2L,FLdcLong 8,FLMul
     ,FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"])

-- Copies are exact bounded prefixes, consumed only by the subsequent ordinary
-- Thunk/ConN constructor. Input semantic state was reserved before staging.
packArrays :: [Local] -> [[FinishedOp]] -> [[FinishedOp]] -> Either String [FinishedOp]
packArrays locals wordsCode refsCode=do
 unless (length wordsCode<=64 && length refsCode<=64) (Left "lexical environment exceeds register banks")
 let (tw,tr,_)=temps locals
     writes kind values=concat [bankWrite kind i value | (i,value)<-zip [0..] values]
 pure (writes W wordsCode++writes R refsCode
   ++[FLoadRef 1,FGetField fiber "w" "[J",FLdcInt (length wordsCode)
     ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J",FStoreRef tw
     ,FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt (length refsCode)
     ,FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;",FStoreRef tr])

tailCall :: Context -> [Local] -> AstIdent -> [AstArg] -> Either String [FinishedOp]
tailCall ctx locals fun args=do
 target<-loadVar ctx locals fun
 let clear=clearRefs locals
 case args of
   []->pure (clear++bankWrite R 0 target++[FLdcInt 1,FIReturn])
   first:rest->do
     frames<-concat <$> mapM (applyFrame ctx locals) (reverse rest)
     value<-loadArg ctx locals first
     rep<-argLane ctx locals first
     let prefix=frames++clear
         stage=case rep of W->bankWrite W 0 value; _->bankWrite R 0 value
         invoke=case rep of W->("applyWord","(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"); _->("applyRef","(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
     pure (prefix++stage++[FLoadRef 1]++target++value++[FInvokeStatic "ghcjvm.rts.Apply" (fst invoke) (snd invoke),FIReturn])

applyFrame :: Context -> [Local] -> AstArg -> Either String [FinishedOp]
applyFrame ctx locals arg=do
 rep<-argLane ctx locals arg
 value<-loadArg ctx locals arg
 let (push,descriptor,frame)=if rep==W then ("pushW","(J)V","word") else ("pushR","(Ljava/lang/Object;)V","ref")
 pure ([FLoadRef 1]++value++[FInvokeVirtual fiber push descriptor,FLoadRef 1
   ,FInvokeStatic "ghcjvm.rts.ApplyFrame" frame "()Lghcjvm/rts/Info;"
   ,FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"])

reservation :: Context -> [Local] -> [Int] -> AstExpr -> Either String (Int,Int)
reservation ctx locals path expression=case expression of
 AstLet _ _ body->reservation ctx locals (path++[1]) body
 AstCase _ _ (PrimAlt _) [AstAlt _ _ body]->reservation ctx locals (path++[1]) body
 AstCase (AstApp _ args) _ (AlgAlt _) _->do
   saved<-case [saved | LexicalResumeInfo _ _ _ p saved _<-infos ctx,p==path] of [s]->Right s;_->Left "reservation has no source resume"
   tailCost<-callCost args
   pure (plus tailCost (length [() | c<-saved,captureReps c==[AstRep "int"]],1+length [() | c<-saved,captureReps c==[AstRep "lifted"]]))
 AstApp _ args->callCost args
 _->Left "reservation source flow changed"
 where
 callCost []=Right (0,0)
 callCost (_:rest)=do
   lanes<-mapM (argLane ctx locals) rest
   pure (length (filter (==W) lanes),sum [if l==W then 1 else 2 | l<-lanes])
 plus (a,b) (c,d)=(a+c,b+d)

wordOp :: Context -> [Local] -> String -> [AstArg] -> Either String [FinishedOp]
wordOp ctx locals op args=do
 values<-mapM (loadArg ctx locals) args
 case (op,values) of
   ("andI#",[a,b])->Right (a++b++[FLAnd])
   ("orI#",[a,b])->Right (a++b++[FLOr])
   ("xorI#",[a,b])->Right (a++b++[FLXor])
   ("notI#",[a])->Right (a++[FLdcLong (-1),FLXor])
   _->Left "lexical primitive source changed"

loadArg :: Context -> [Local] -> AstArg -> Either String [FinishedOp]
loadArg ctx locals (AstVar ident)=loadVar ctx locals ident
loadArg _ _ (AstLitArg literal)=do value<-staticWordLiteral literal;pure [FLdcLong value]
loadVar :: Context -> [Local] -> AstIdent -> Either String [FinishedOp]
loadVar ctx locals ident=case [l | l<-locals,identity l==ident] of
 [l]->Right [load l]
 []->global ctx ident
 _->Left "lexical variable has ambiguous JVM placement"
argLane :: Context -> [Local] -> AstArg -> Either String Lane
argLane _ _ (AstLitArg NumberLiteral{})=Right W
argLane ctx locals (AstVar ident)=case [lane l | l<-locals,identity l==ident] of
 [l]->Right l
 []->do full<-maybe (Left "global actual lacks source identity") Right (key ident)
        case [LM.staticEntryKind row | row<-mrStatics (request ctx),LM.staticEntryId row==full] of
          ["addr"]->Right A
          [_]->Right R
          _->Left "global actual lacks a unique request slot"
 _->Left "lexical actual has ambiguous placement"
argLane _ _ _=Left "lexical actual is outside the typed family"

global :: Context -> AstIdent -> Either String [FinishedOp]
global ctx ident=do
 full<-maybe (Left "global lexical value lacks a complete identity") Right (key ident)
 expected<-case [(arity,lf,reps,dead) | AstExternal i arity lf _ reps dead<-astExternals (document ctx),i==ident] of
   [(arity,lf,Just [AstRep "lifted"],dead)] | dead/=Just True->Right (case (lf,arity) of ("thunk",0)->"caf";("constructor",0)->"static";_->"closure")
   []->case [rhs | AstBindGroup _ bs<-astItems (document ctx),AstBind b rhs<-bs,binderIdent b==ident] of
     [AstClosure "updatable" "caf" [] [] _ _ _]->Right "caf"
     [AstConRhs{}]->Right "static"
     _->Left "global lexical value has no source lifecycle proof"
   _->Left "global lexical value has ambiguous source declarations"
 index<-case [(i,LM.staticEntryKind row) | (i,row)<-zip [0..] (mrStatics (request ctx)),LM.staticEntryId row==full] of
   [(i,kind)] | kind==expected->Right i
   _->Left "global lexical value request lifecycle disagrees"
 pure [FLoadRef 0,FGetField (owner ctx) "statics" "[Ljava/lang/Object;",FLdcInt index,FArrayLoad]

localsFor :: [LexicalCapture] -> AstExpr -> Either String [Local]
localsFor captures body=go 2 ([(captureIdentity c,captureReps c) | c<-captures]++declarations body)
 where
 go _ []=Right []
 go next ((ident,reps):rest)=do
   l<-case reps of [AstRep "int"]->Right W;[AstRep "lifted"]->Right R;[AstRep "addr"]->Right A;_->Left "lexical local has unsupported representation"
   unless (ident `notElem` map fst rest) (Left "lexical entry repeats a local placement")
   more<-go (next+if l==W then 2 else 1) rest
   pure (Local ident l next:more)
 declarations expression=case expression of
   AstLet _ bs rest->[(binderIdent b,binderReps b) | AstBind b _<-bs]++declarations rest
   AstCase _ b _ alts->(binderIdent b,binderReps b):concat [(map (\field->(binderIdent field,binderReps field)) fields++declarations branch) | AstAlt _ fields branch<-alts]
   _->[]

pushSaved :: [Local] -> LexicalCapture -> Either String [FinishedOp]
pushSaved locals capture=do
 l<-local locals (captureIdentity capture)
 pure [FLoadRef 1,load l,FInvokeVirtual fiber (if lane l==W then "pushW" else "pushR") (if lane l==W then "(J)V" else "(Ljava/lang/Object;)V")]
popSaved :: [Local] -> LexicalCapture -> Either String [FinishedOp]
popSaved locals capture=do
 l<-local locals (captureIdentity capture)
 pure [FLoadRef 1,FInvokeVirtual fiber (if lane l==W then "popW" else "popR") (if lane l==W then "()J" else "()Ljava/lang/Object;"),store l]
captureIndices :: [LexicalCapture] -> [(LexicalCapture,Int)]
captureIndices captures=zip [c | c<-captures,captureReps c==[AstRep "int"]] [0..]++zip [c | c<-captures,captureReps c==[AstRep "lifted"]] [0..]
clearRefs :: [Local] -> [FinishedOp]
clearRefs locals=concat [[FLoadRef 1,FLdcInt i,FInvokeVirtual fiber "takeR" "(I)Ljava/lang/Object;",FStoreRef scratch] | i<-[0..63]] where (_,_,scratch)=temps locals
bankRead :: Lane -> Int -> [FinishedOp]
bankRead W index=[FLoadRef 1,FGetField fiber "w" "[J",FLdcInt index,FArrayLoadLong]
bankRead _ index=[FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt index,FArrayLoad]
bankWrite :: Lane -> Int -> [FinishedOp] -> [FinishedOp]
bankWrite W index value=[FLoadRef 1,FGetField fiber "w" "[J",FLdcInt index]++value++[FArrayStoreLong]
bankWrite _ index value=[FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt index]++value++[FArrayStore]
reserve :: String -> (Int,Int) -> [FinishedOp]
reserve helper (w,r)=[FLoadRef 1,FLdcInt w,FLdcInt r,FInvokeVirtual fiber helper "(II)Z",FIfNe "lexical_reserved",FLoadRef 1,FInvokeVirtual fiber "reserveFailed" "()I",FIReturn,FLabel "lexical_reserved"]
method :: Context -> Integer -> [Local] -> MethodInfo -> [FinishedOp] -> FinishedMethod
method ctx label locals info code=let (_,_,scratch)=temps locals in FinishedMethod (rbaIdent (alternative ctx)) (owner ctx) (name label) "(Lghcjvm/rts/Fiber;)I" (mrDocHash (request ctx)) (mrSrcHash (request ctx)) (scratch+1) [info] (FLabel (name label):code)
temps :: [Local] -> (Int,Int,Int)
temps locals=let next=maximum (2:[slot l+if lane l==W then 2 else 1 | l<-locals]) in (next,next+1,next+2)
identity :: Local -> AstIdent
identity (Local ident _ _)=ident
lane :: Local -> Lane
lane (Local _ l _)=l
slot :: Local -> Int
slot (Local _ _ index)=index
load,store :: Local -> FinishedOp
load l=if lane l==W then FLoadWord (slot l) else FLoadRef (slot l)
store l=if lane l==W then FStoreWord (slot l) else FStoreRef (slot l)
local :: [Local] -> AstIdent -> Either String Local
local locals ident=case [l | l<-locals,identity l==ident] of [l]->Right l;_->Left "lexical variable has no unique JVM local"
atPath :: AstExpr -> [Int] -> Either String AstExpr
atPath body []=Right body
atPath (AstLet False [AstBind _ AstClosure{closureBody=body}] _) (0:rest)=atPath body rest
atPath (AstLet False _ body) (1:rest)=atPath body rest
atPath (AstCase scrut _ _ _) (0:rest)=atPath scrut rest
atPath (AstCase _ _ _ [AstAlt _ _ body]) (1:rest)=atPath body rest
atPath _ _=Left "lexical source path does not resolve"
shape :: Int -> Int -> (String,String)
shape wordCount refs=case (wordCount,refs) of
 (0,0)->("ghcjvm.rts.Con$C0","(Lghcjvm/rts/Info;)V")
 (1,0)->("ghcjvm.rts.Con$W1","(Lghcjvm/rts/Info;J)V")
 (2,0)->("ghcjvm.rts.Con$W2","(Lghcjvm/rts/Info;JJ)V")
 (0,1)->("ghcjvm.rts.Con$R1","(Lghcjvm/rts/Info;Ljava/lang/Object;)V")
 (0,2)->("ghcjvm.rts.Con$R2","(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V")
 (1,1)->("ghcjvm.rts.Con$W1R1","(Lghcjvm/rts/Info;JLjava/lang/Object;)V")
 _->("ghcjvm.rts.Con$ConN","(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V")
ownInfo,constructorInfo :: Context -> Integer -> [FinishedOp]
ownInfo ctx index=[FLoadRef 0,FGetField (owner ctx) "infos" "[Lghcjvm/rts/Info;",FLdcInt (fromInteger index),FArrayLoad]
constructorInfo ctx index=[FLoadRef 0,FGetField (owner ctx) "cons" "[Lghcjvm/rts/Info;",FLdcInt (fromInteger index),FArrayLoad]
rootBody :: Context -> AstExpr
rootBody (Context _ _ _ body _)=body
request :: Context -> ModuleRequest
request (Context _ req _ _ _)=req
document :: Context -> AstDoc
document (Context doc _ _ _ _)=doc
alternative :: Context -> RefBodyAlt
alternative (Context _ _ alt _ _)=alt
infos :: Context -> [LexicalInfo]
infos (Context _ _ _ _ rows)=rows
owner :: Context -> String
owner ctx="hs/"++astUnit (document ctx)++"/"++map (\c->if c=='.' then '/' else c) (astModule (document ctx))
name :: Integer -> String
name label="b"++show label
fiber :: String
fiber="ghcjvm.rts.Fiber"
key,constructorKey :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n parent ordinal)=Just (LM.Identity "binding" u m n "v" (fmap fromInteger ordinal) parent)
key _=Nothing
constructorKey (AstIdent ConstructorEntity (Just u) (Just m) "d" n parent ordinal)=Just (LM.Identity "constructor" u m n "d" (fmap fromInteger ordinal) parent)
constructorKey _=Nothing

sourceConstructor :: AstConstructor -> Either String LM.Constructor
sourceConstructor (AstConstructor ident _ tag arity (FieldReps reps))=do
 full<-maybe (Left "lexical source constructor lacks complete identity") Right (constructorKey ident)
 unless (tag>0 && tag<=2147483647 && arity==toInteger (length reps)) (Left "lexical source constructor tag/arity invalid")
 pure (LM.Constructor full (fromInteger tag) (map repSpelling reps))
sourceConstructor _=Left "lexical constructor table includes an unsupported unboxed layout"
