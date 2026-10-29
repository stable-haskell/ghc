-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed source facts for ordinary local thunks and their continuations.
-- No labels, public binding identities, callable imports or bytecode are
-- invented here. Paths follow let RHS=0/tail=1 and case scrutinee=0/alt=1.
-- A thunk path identifies its allocating let, matching PrivateInfo paths.
module ModuleLexicalThunkPlan
 ( LexicalPlan (..), LexicalThunk (..), LexicalCapture (..), LexicalCase (..)
 , LexicalLiteral (..), thunkSourceArity, thunkIncomingWords, thunkIncomingRefs
 , analyzeLexicalThunkPlan ) where
import Control.Monad (unless)
import Data.List (nub)
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)

data LexicalCapture=LexicalCapture
 { captureIdentity :: AstIdent, captureReps :: [AstRep] } deriving (Eq,Show)
data LexicalThunk=LexicalThunk
 { thunkLocal :: AstIdent, thunkPath :: [Int], thunkCaptures :: [LexicalCapture]
 , thunkBody :: AstExpr } deriving (Eq,Show)
data LexicalCase=LexicalCase
 { caseEntry :: Maybe AstIdent, casePath :: [Int]
 , caseIncoming :: [AstRep], caseSaved :: [LexicalCapture] } deriving (Eq,Show)
data LexicalLiteral=LexicalLiteral
 { literalEntry :: Maybe AstIdent, literalPath :: [Int], literalHexBytes :: String } deriving (Eq,Show)
data LexicalPlan=LexicalPlan
 { lexicalOwner :: LM.Identity, lexicalThunks :: [LexicalThunk]
 , lexicalCases :: [LexicalCase], lexicalLiterals :: [LexicalLiteral] } deriving (Eq,Show)
-- Logical Haskell arity remains zero; execution banks describe the stored
-- environment loaded by Thunk.beginEvaluation, not new source call arguments.
thunkSourceArity :: LexicalThunk -> Int
thunkSourceArity _=0
thunkIncomingWords,thunkIncomingRefs :: LexicalThunk -> Int
thunkIncomingWords=count word . thunkCaptures
thunkIncomingRefs=count lifted . thunkCaptures
type Scope=[LexicalCapture]
type Facts=([LexicalThunk],[LexicalCase],[LexicalLiteral])

analyzeLexicalThunkPlan :: AstDoc -> LM.Identity -> Either String LexicalPlan
analyzeLexicalThunkPlan doc owner=do
 unless (LM.identEntity owner=="binding" && LM.identNs owner=="v"
   && LM.identUnit owner==astUnit doc && LM.identModule owner==astModule doc)
   (Left "lexical thunk owner is outside the source module")
 rhs<-case [(recursive,length binds,b,r) | AstBindGroup recursive binds<-astItems doc
            ,AstBind b r<-binds,key (binderIdent b)==Just owner] of
   [(False,1,b,r)] | binderReps b==lifted->Right r
   _->Left "lexical thunk owner is missing, ambiguous, recursive or not lifted"
 body<-case rhs of
   AstClosure "updatable" "caf" [] [] e (Just reps) dead | reps==lifted && dead/=Just True->Right e
   _->Left "lexical thunk owner is not a closed updatable lifted CAF"
 (thunks,cases,literals)<-walk Nothing [] [] lifted body
 unless (not (null thunks) && length thunks<=256 && length cases<=256
     && nub (map thunkLocal thunks)==map thunkLocal thunks
     && nub (map thunkPath thunks)==map thunkPath thunks)
   (Left "lexical thunk inventory is empty, duplicated or outside bounds")
 pure (LexicalPlan owner thunks cases literals)
 where
 walk entry path scope expected expression=case expression of
   AstLet False [AstBind b r] rest->do
     unless (validLocal (binderIdent b) && binderReps b==lifted
       && binderExported b==Nothing && binderIdent b `notElem` map captureIdentity scope)
       (Left "lexical let binder is not one fresh lifted local")
     nested<-case r of
       AstClosure "updatable" "current" captures [] body (Just reps) dead
         | reps==lifted && dead/=Just True->do
           unless (nub captures==captures) (Left "local thunk repeats a capture")
           captured<-mapM (lookupLocal scope) captures
           unless (all ((`elem` [lifted,word]) . captureReps) captured
             && count word captured<=64 && count lifted captured<=64)
             (Left "local thunk capture layout is outside INT/REF banks")
           facts<-walk (Just (binderIdent b)) (path++[0]) captured lifted body
           pure (append ([LexicalThunk (binderIdent b) path captured body],[],[]) facts)
       AstConRhs "current" con args ticks | ticks==Nothing || ticks==Just []->do
         constructor scope con args
         pure empty
       _->Left "lexical let is not an ordinary updatable thunk or current constructor"
     tailFacts<-walk entry (path++[1]) (scope++[LexicalCapture (binderIdent b) lifted]) expected rest
     pure (append nested tailFacts)
   AstCase scrut b typ [AstAlt con fields branch]->do
     unless (validLocal (binderIdent b) && binderIdent b `notElem` map captureIdentity scope
       && all (validLocal . binderIdent) fields
       && nub (binderIdent b:map binderIdent fields)==binderIdent b:map binderIdent fields
       && all ((`notElem` map captureIdentity scope) . binderIdent) fields)
       (Left "lexical case binder/fields are not fresh source locals")
     (incoming,suspends)<-case (typ,con,fields,scrut) of
       (AlgAlt tc,DataAlt dc,[field],AstApp{}) | canonical TyconEntity "Int" tc
         && canonical ConstructorEntity "I#" dc && binderReps field==word->do
           reps<-constructorLayout dc
           unless (reps==word && [(parent,tag) | AstConstructor i parent tag _ _<-astConstructors doc,i==dc]==[(tc,1)]
             && [tags | AstTycon t tags<-astTycons doc,t==tc]==[[(dc,1)]])
             (Left "boxed Int case lacks its exact I#/Int field/tag proof")
           pure (lifted,True)
       (PrimAlt rep,DefaultAlt,[],AstOp{}) | [rep]==word->pure (word,False)
       (PrimAlt (AstRep "addr"),DefaultAlt,[],AstLit StringLiteral{})->pure ([AstRep "addr"],False)
       _->Left "lexical case is outside single Int/INT/ADDR alternatives"
     unless (binderReps b==incoming) (Left "lexical case binder representation disagrees")
     scrutFacts<-walk entry (path++[0]) scope incoming scrut
     let saved=[c | c<-scope,captureIdentity c `elem` free branch]
     unless (count word saved<=64 && count lifted saved<=64
       && all ((`elem` [word,lifted]) . captureReps) saved)
       (Left "lexical continuation needs unsupported saved representation")
     branchFacts<-walk entry (path++[1]) (scope++map capture (b:fields)) expected branch
     pure (append (if suspends then ([],[LexicalCase entry path incoming saved],[]) else empty)
       (append scrutFacts branchFacts))
   AstApp fun args->do
     funRep<-valueReps scope fun
     unless (funRep==lifted && expected==lifted) (Left "lexical value call is not a lifted result")
     actuals<-mapM (argReps scope) args
     unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
       (Left "lexical call has an unsupported actual representation")
     pure empty
   AstOp (PrimOp op) args reps Nothing->do
     let arity=if op=="notI#" then 1 else 2
     unless (op `elem` ["andI#","orI#","xorI#","notI#"] && length args==arity
       && reps==word && expected==word) (Left "lexical primitive is not an exact INT bit operation")
     actuals<-mapM (argReps scope) args
     unless (all (==word) actuals) (Left "INT bit operation has a non-INT operand")
     pure empty
   AstLit (StringLiteral bytes) | expected==[AstRep "addr"]->
     pure ([],[],[LexicalLiteral entry path bytes])
   _->Left "lexical thunk body has unsupported control/value flow"

 argReps scope (AstVar v)=valueReps scope v
 argReps _ (AstLitArg literal@(NumberLiteral "int" _))=do
   _<-staticWordLiteral literal
   pure word
 argReps _ _=Left "lexical literal actual is outside source INT"
 valueReps scope ident
   | validLocal ident=captureReps <$> lookupLocal scope ident
   | otherwise=do
       full<-maybe (Left "lexical global value lacks a full identity") Right (key ident)
       let externals=[(reps,dead) | AstExternal i _ _ _ reps dead<-astExternals doc,i==ident]
       if LM.identUnit full==astUnit doc && LM.identModule full==astModule doc
         then case ([binderReps b | AstBindGroup _ bs<-astItems doc,AstBind b _<-bs,binderIdent b==ident]
               ++[binderReps b | AstString b _<-astItems doc,binderIdent b==ident],externals) of
           ([r],[])->Right r
           _->Left "lexical owned value is missing or has conflicting declarations"
         else case externals of
           [(Just r,dead)] | dead/=Just True->Right r
           _->Left "lexical external value has no unique typed nondead declaration"
 constructor scope ident args=do
   reps<-constructorLayout ident
   actuals<-mapM (argReps scope) args
   unless (actuals==map (:[]) reps) (Left "lexical constructor fields disagree with source operand representations")
 constructorLayout ident=do
   (tc,tag,reps)<-case [(tc,tag,arity,layout) | AstConstructor i tc tag arity layout<-astConstructors doc,i==ident] of
     [(tc,tag,arity,FieldReps reps)] | arity==toInteger (length reps) && tag>0 && tag<=2147483647->Right (tc,tag,reps)
     _->Left "lexical constructor lacks one exact source field layout"
   unless ([tags | AstTycon t tags<-astTycons doc,t==tc] /= []
     && case [tags | AstTycon t tags<-astTycons doc,t==tc] of
       [tags]->length [() | (c,n)<-tags,c==ident,n==tag]==1
       _->False) (Left "lexical constructor parent/tag is ambiguous")
   unless (length (filter (==AstRep "int") reps)<=64 && length (filter (==AstRep "lifted") reps)<=64
     && all ((`elem` ["int","lifted"]) . repSpelling) reps)
     (Left "lexical constructor has unsupported field representation")
   pure reps

empty :: Facts
empty=([],[],[])
append :: Facts -> Facts -> Facts
append (a,b,c) (d,e,f)=(a++d,b++e,c++f)
capture :: AstBinder -> LexicalCapture
capture b=LexicalCapture (binderIdent b) (binderReps b)
lookupLocal :: Scope -> AstIdent -> Either String LexicalCapture
lookupLocal scope ident=case [c | c<-scope,captureIdentity c==ident] of
 [c]->Right c
 _->Left "lexical local/capture is missing or ambiguous in source scope"
count :: [AstRep] -> Scope -> Int
count reps=length . filter ((==reps) . captureReps)
lifted,word :: [AstRep]
lifted=[AstRep "lifted"]
word=[AstRep "int"]
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just ordinal))=
 not (null n) && ordinal>=0 && ordinal<=2147483647
validLocal _=False
key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p ordinal)
 | not (null u),not (null m),not (null n),maybe True (\o->o>=0 && o<=2147483647) ordinal=
 Just (LM.Identity "binding" u m n "v" (fmap fromInteger ordinal) p)
key _=Nothing
canonical :: Entity -> String -> AstIdent -> Bool
canonical entity name ident=identEntity ident==entity && identUnit ident==Just "ghc-internal"
 && identModule ident==Just "GHC.Internal.Types" && identName ident==name
 && identNamespace ident==(if entity==TyconEntity then "t" else "d")
 && identParent ident==Nothing && identOrdinal ident==Nothing

-- Free source locals include deferred closure capture lists, not the code
-- of those closures as if it ran in the allocating method.
free :: AstExpr -> [AstIdent]
free expression=nub (case expression of
 AstApp f args->f:vars args
 AstOp _ args _ _->vars args
 AstCon _ args _->vars args
 AstCase scrut b _ alts->free scrut++concat [filter (`notElem` (binderIdent b:map binderIdent fields)) (free body) | AstAlt _ fields body<-alts]
 AstLet _ binds rest->concatMap rhsFree binds++filter (`notElem` [binderIdent b | AstBind b _<-binds]) (free rest)
 _->[])
 where
 vars args=[v | AstVar v<-args]
 rhsFree (AstBind _ AstClosure{closureFree=captures})=captures
 rhsFree (AstBind _ (AstConRhs _ _ args _))=vars args
