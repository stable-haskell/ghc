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
 , ownInfo, local, load, store, slot, temps, reserve
 , resumeFieldReads, resumeFieldRead
 , lowerDispatchResume, splitDispatchAlts
 , sumCosts, maxNextSlot, lexicalAltAt ) where
import Control.Monad (unless)
import qualified Data.Set as Set
import Data.Maybe (isJust, isNothing)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLexicalThunkPlan hiding (capture, word, ordNubOn, allUniqueOn, censusBanks)
import ModuleLexicalInfo
import ModuleLocalFunctionInfo (LocalFunctionInfo, lfiIdentity, lfiLabel, lfiPhysicalCaptures, localFunctionMethodInfo)
import ModuleProduce (bindingPlacement)
import ModuleRequest

data Lane=W | R | A deriving (Eq,Show)
data Local=Local AstIdent Lane Int deriving (Eq,Show)
data Context=Context AstDoc ModuleRequest RefBodyAlt AstExpr [LexicalInfo]

-- | Static local-function members of the alternative's owner, joined to
-- their source rows: identity, global label, formals, materialized
-- physical captures and body. Re-derived wherever lowering needs it;
-- the collection join pins the same rows, so disagreement refuses.
memberDetails :: Context -> Either String [(AstIdent, LocalFunctionInfo, [AstBinder], AstExpr)]
memberDetails ctx = do
  let doc = document ctx
      wantedOwner = rbaIdent (alternative ctx)
  body <- case [b | AstBindGroup _ bs<-astItems doc,AstBind binder AstClosure{closureBody=b}<-bs,key (binderIdent binder)==Just wantedOwner] of
    [b]->Right b
    _->Left "member method owner body is missing or ambiguous"
  (groups, _) <- deriveLocalClosureEnvironments body
  let rows = bodyAltLocalFunctionInfos (alternative ctx)
      fns = [fn | group<-groups, fn<-localFunctionGroupMembers group]
        ++ map snd (docClosedValueFunctions body)
  mapM (joinMember fns) rows
 where
  joinMember fns row = case [fn | fn<-fns, localFunctionIdentity fn==lfiIdentity row] of
    [fn]->Right (lfiIdentity row, row, localFunctionArgs fn, localFunctionBody fn)
    _->Left "member method lacks a unique local-function row"

-- | Known static callees visible to one method: every planned group
-- member. Scope discipline is proven by the closure analysis before
-- lowering; the row walk rejects unsaturated or escaped uses.
knownCallees :: Context -> [(AstIdent, Integer, [AstBinder], [LexicalCapture])]
knownCallees ctx = case memberDetails ctx of
  Right details->[(ident, lfiLabel row, args, lfiPhysicalCaptures row) | (ident, row, args, _) <- details]
  Left _->[]
-- | A closed function value binds its own member Info reference, never a
-- thunk. The gate is exact: the source shape must be a closed value and the
-- joined member must carry an empty physical environment. Anything else
-- keeps the historical thunk allocation, so 008 and the thunk family are
-- untouched.
closedMemberLabel :: Context -> AstBinder -> AstRhs -> Maybe Integer
closedMemberLabel ctx binder rhs
  | Just _ <- closedFunctionValue (AstBind binder rhs)
  , [(memberLabel, physicals)] <- [(memberLabel, physicals)
      | (ident, memberLabel, _, physicals) <- knownCallees ctx, ident == binderIdent binder]
  , null physicals = Just memberLabel
  | otherwise = Nothing

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'ordNubOn'/'allUniqueOn' over a
-- strict 'Set' index (keyed on 'show' spellings: 'AstIdent' is
-- 'Eq'-only) replace the quadratic 'nub' scans; 'localsFor' checks slot
-- uniqueness once up front and 'declarations' accumulates through a
-- difference list instead of left-nested '(++)'. Emission order and
-- refusal behavior are unchanged.
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member (keyOf x) seen = go seen xs
      | otherwise = x : go (Set.insert (keyOf x) seen) xs
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs
censusBanks :: [LexicalCapture] -> (Int, Int)
censusBanks = foldr countRep (0, 0)
  where
    countRep c (ni, nr)
      | captureReps c == [AstRep "int"] = (ni + 1, nr)
      | captureReps c == [AstRep "lifted"] = (ni, nr + 1)
      | otherwise = (ni, nr)

lowerLexicalThunkMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerLexicalThunkMethods doc req alt@RefLexicalBodyAlt{}=do
 validateSourceModuleRequest doc req
 _<-analyzeLexicalThunkPlan doc (rbaIdent alt)
 expectedConstructors<-mapM sourceConstructor (astConstructors doc)
 unless (mrConstructors req==expectedConstructors) (Left "lexical constructor request order/layout/tag disagrees with source")
 (base,labels,_)<-bindingPlacement doc (rbaIdent alt)
 let rows=bodyAltLexicalInfos alt
     entryRows=[row | row<-rows, isNothing (lexicalInfoFunction row)]
     memberRows=[row | row<-rows, isJust (lexicalInfoFunction row)]
     locals=bodyAltLocalFunctionInfos alt
 unless (alt `elem` mrBodyAlts req && mrUnit req==astUnit doc && mrModule req==astModule doc
   && rbaLabel alt==base && rbaInfoIndex alt==fromInteger base
   && labels==[base]++map lexicalInfoLabel entryRows++map lfiLabel locals++map lexicalInfoLabel memberRows)
   (Left "lexical method placement is not source-derived")
 body<-case [b | AstBindGroup _ bs<-astItems doc,AstBind binder AstClosure{closureBody=b}<-bs,key (binderIdent binder)==Just (rbaIdent alt)] of
   [b]->Right b
   _->Left "lexical method owner source is ambiguous"
 let ctx=Context doc req alt body entryRows
 root<-entryMethod ctx base [] [] body (MethodInfo (fromInteger base) Thunk (name base) 0 0 0 0 0 False)
 rest<-mapM (one ctx) entryRows
 details<-memberDetails ctx
 memberRowMethods<-concat <$> mapM (lowerMemberRowMethods ctx details) (anchorsInOrder details memberRows)
 localEntries<-mapM (lowerMemberEntry ctx) details
 pure (root : rest ++ localEntries ++ memberRowMethods)
 where
  -- Anchored rows already carry the validated physical label order. Function
  -- entry source order need not agree with the anchors' canonical key order.
  anchorsInOrder _ anchoredRows=ordNubOn show [anchor | row<-anchoredRows, Just anchor<-[lexicalInfoFunction row]]
lowerLexicalThunkMethods _ _ _=Left "lexical methods require the explicit lexical alternative"

-- | One member entry method over a member-rooted context: the
-- explicit-stack prelude reads the formals then the materialized
-- physical captures from the banks the caller stages, then the member
-- body runs. Entries follow the placed local-function row order, ahead
-- of every member row method, matching the collection claim order.
lowerMemberEntry :: Context -> (AstIdent, LocalFunctionInfo, [AstBinder], AstExpr) -> Either String FinishedMethod
lowerMemberEntry ctx (_, row, args, memberBody) = do
  let memberRows=[r | r<-bodyAltLexicalInfos (alternative ctx), lexicalInfoFunction r==Just (lfiIdentity row)]
      memberCtx=Context (document ctx) (request ctx) (alternative ctx) memberBody memberRows
      caps=[LexicalCapture (binderIdent a) (binderReps a) | a<-args]++lfiPhysicalCaptures row
  entryMethodAt memberCtx (lfiLabel row) True [] caps memberBody (localFunctionMethodInfo row)

-- | All methods for one anchored member's rows, in row order: ordinary
-- thunks and single-way resumes reuse the entry-body lowering over a
-- member-rooted context; two-way data suspensions lower a tag-dispatch
-- resume below.
lowerMemberRowMethods :: Context -> [(AstIdent, LocalFunctionInfo, [AstBinder], AstExpr)] -> AstIdent -> Either String [FinishedMethod]
lowerMemberRowMethods ctx details member = do
  memberBody<-case [body | (ident, _, _, body)<-details, ident==member] of
    [found]->Right found
    _->Left "member rows lack a unique planned function"
  let memberRows=[r | r<-bodyAltLexicalInfos (alternative ctx), lexicalInfoFunction r==Just member]
      memberCtx=Context (document ctx) (request ctx) (alternative ctx) memberBody memberRows
  mapM (oneMember memberCtx) memberRows

-- Note [General lexical resume unpacking]
--
-- A suspending entry-body case resumes with the delivered value in REF
-- bank 0 and no tag to dispatch: the plan walk only suspends
-- single-constructor unpacks (whose tycon proves the tag dead, so the
-- tag dispatch the multi-way lane needs would be dead code) and
-- lone DEFAULT effects (which dispatch on no constructor at all). The
-- resume therefore restores the saved banks, binds the delivered
-- object, and projects exactly the source fields the alternative
-- binds. Field extraction is source-driven, never positional folklore:
-- the constructor identity resolves through the request's own
-- constructor table against the document's declared layout
-- (tag/arity/field representations, exactly like
-- 'constructorAllocation'), binder representations must agree
-- positionally, and only the carrier read set the native carrier
-- validator admits ('C0' for the empty shape, 'W1' for one word,
-- 'R1' for one reference, 'R2' for a lifted pair) may be projected.
-- Any other layout (a third field, a wider mixed shape, a double or
-- address payload, a layout/request disagreement) refuses loudly here,
-- so the emitter and the carrier refuse together instead of emitting
-- an unchecked cast. See Note [General lexical function owners].
--
-- Note [General lexical multi-way resume dispatch]
--
-- A suspending multi-way data case (two or more data alternatives
-- with an optional trailing binder-free DEFAULT, exactly the plan
-- walk's 'multiDataAlts' discipline) resumes with a flat tag dispatch
-- over the delivered value in REF bank 0. The resume restores the
-- saved banks, loads the delivered constructor's tag once into a word
-- temp, compares arm by arm (every data arm but the last when no
-- DEFAULT is present, every data arm when a DEFAULT fallthrough
-- exists), and runs the matching arm's straight-line segment. Each
-- data arm binds the delivered object and projects exactly the source
-- fields its alternative binds through 'resumeFieldReads' and
-- 'resumeFieldRead' (see Note [General lexical resume unpacking]),
-- so the emitter and both carriers agree on every admitted layout and
-- anything wider still refuses loudly here. The reservation sums every
-- arm (data and DEFAULT alike), matching the carriers' method-total
-- push accounting. The anchored two-way member lane is the exact
-- two-arm instance of this rule (same prefix, same tag window, same
-- compare order, same arm labels and store order), so member
-- dispatches keep byte-identical output. See Note [General lexical
-- function owners].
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
   case node of
     AstCase (AstApp _ _) binder (AlgAlt _) alts | length alts>=2->
       lowerDispatchResume ctx row binder alts
     _->do
       (binder,branch,projections)<-case node of
         AstCase (AstApp _ _) b (AlgAlt _) [AstAlt DefaultAlt [] branch]->
           Right (b,branch,[])
         AstCase (AstApp _ _) b (AlgAlt _) [AstAlt (DataAlt dc) fields branch]->do
           fieldReads<-resumeFieldReads ctx locals dc fields
           Right (b,branch,fieldReads)
         _->Left "lexical resume source is outside the suspended data/DEFAULT family"
       cost<-reservation ctx locals (path++[1]) branch
       restore<-concat <$> mapM (popSaved locals) (reverse [c | c<-saved,captureReps c==[AstRep "lifted"]]
         ++reverse [c | c<-saved,captureReps c==[AstRep "int"]])
       bound<-local locals (binderIdent binder)
       fieldOps<-concat <$> mapM resumeFieldRead projections
       let prefix=reserve "reserveCurrentSegment" cost
             ++[FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop]++restore
             ++bankRead R 0++[FStoreRef (slot bound)]
             ++fieldOps
       code<-emit ctx label locals (path++[1]) branch
       pure (method ctx label locals (lexicalMethodInfo row) (prefix++code))

-- | Source-driven field projection for one suspending unpack. Each
-- result names the field's JVM local, the carrier class holding the
-- delivered constructor, and the exact field name/descriptor to read.
-- See Note [General lexical resume unpacking].
resumeFieldReads :: Context -> [Local] -> AstIdent -> [AstBinder] -> Either String [(Local,String,String,String)]
resumeFieldReads ctx locals con fields=do
  full<-maybe (Left "lexical resume unpack has no complete constructor identity") Right (constructorKey con)
  want<-case [LM.ctorFieldReps row | row<-mrConstructors (request ctx),LM.ctorId row==full] of
    [found]->Right found
    _->Left "lexical resume unpack has no unique request descriptor"
  proven<-case [(tag,arity,layout) | AstConstructor c _ tag arity (FieldReps layout)<-astConstructors (document ctx),c==con] of
    [(tag,arity,layout)] | arity==toInteger (length fields)->Right (tag,map repSpelling layout)
    _->Left "lexical resume unpack source field layout changed"
  unless (want==snd proven && length want==length fields
    && [LM.ctorTag row | row<-mrConstructors (request ctx),LM.ctorId row==full]==[fromInteger (fst proven)])
    (Left "lexical resume request/source field representations disagree")
  mapM_ checkBinderRep (zip fields want)
  let wordCount=length (filter (=="int") want)
      refCount=length (filter (=="lifted") want)
  unless (wordCount+refCount==length fields) (Left "lexical resume unpack field is outside the INT/REF carrier family")
  carrier<-case shape wordCount refCount of
    ("ghcjvm.rts.Con$C0",_)->Right "ghcjvm.rts.Con$C0"
    ("ghcjvm.rts.Con$W1",_)->Right "ghcjvm.rts.Con$W1"
    ("ghcjvm.rts.Con$R1",_)->Right "ghcjvm.rts.Con$R1"
    ("ghcjvm.rts.Con$R2",_)->Right "ghcjvm.rts.Con$R2"
    _->Left "lexical resume unpack layout is outside the validated carrier read set"
  targets<-mapM (local locals . binderIdent) fields
  pure (assignReads carrier 0 0 (zip targets want))
  where
    checkBinderRep (field,rep)=
      unless (map repSpelling (binderReps field)==[rep])
        (Left "lexical resume unpack binder disagrees with its source field representation")
    assignReads :: String -> Int -> Int -> [(Local,String)] -> [(Local,String,String,String)]
    assignReads _ _ _ []=[]
    assignReads cls wordIndex refIndex ((target,rep):rest)
      | rep=="int"=(target,cls,"w"++show wordIndex,"J"):assignReads cls (wordIndex+1) refIndex rest
      | otherwise=(target,cls,"r"++show refIndex,"Ljava/lang/Object;"):assignReads cls wordIndex (refIndex+1) rest

-- | One validated field projection: reload the delivered constructor
-- from bank 0, cast to its carrier, and store the named field. The
-- reload-per-field window mirrors the carrier validator's exact
-- 'checkW1ReadWindows'/'checkR1ReadWindows'/'checkR2ReadWindows'
-- feed/use shape. See Note [General lexical resume unpacking].
resumeFieldRead :: (Local,String,String,String) -> Either String [FinishedOp]
resumeFieldRead (target,carrier,fieldName,fieldDesc)=
  Right (bankRead R 0++[FCheckCast carrier,FGetField carrier fieldName fieldDesc,store target])

-- | Member rows over a member-rooted context: ordinary thunks and
-- single-way suspensions reuse the entry-body lowering unchanged; a
-- multi-way data suspension shares the general tag-dispatch resume
-- below. See Note [General lexical multi-way resume dispatch].
oneMember :: Context -> LexicalInfo -> Either String FinishedMethod
oneMember ctx row@(LexicalResumeInfo _ _ _ path _ (Just _)) = do
  node<-atPath (rootBody ctx) path
  case node of
    AstCase _ binder (AlgAlt _) alts | length alts>=2->lowerDispatchResume ctx row binder alts
    _->one ctx row
oneMember ctx row = one ctx row

-- | Multi-way data resume over any rooted context (entry or member):
-- restore the pushed continuation, dispatch on the delivered tag with
-- the exact window the validators pin, then run the matching
-- alternative. Every arm is a straight-line segment ending in its own
-- transfer; nested suspensions lower to their own resume methods and
-- never nest a dispatch. The two-arm instance reproduces the
-- historical member dispatch op for op. See Note [General lexical
-- multi-way resume dispatch].
lowerDispatchResume :: Context -> LexicalInfo -> AstBinder -> [AstAlt] -> Either String FinishedMethod
lowerDispatchResume ctx row@(LexicalResumeInfo _ label entry path saved _) binder alts = do
  (dataArms, defaultArm)<-splitDispatchAlts alts
  (captures, body)<-entrySource ctx entry
  locals<-localsFor captures body
  bound<-local locals (binderIdent binder)
  let storeBind=bankRead R 0++[FStoreRef (slot bound)]
  tagged<-mapM (projectDataArm ctx locals storeBind label path) dataArms
  fallthrough<-mapM (\(m, branch)->do
    code<-emit ctx label locals (path++[1,m]) branch
    let arm="alt"++show m
    pure (arm, [FLabel arm]++storeBind++code)) defaultArm
  costs<-mapM (\(n, branch)->reservation ctx locals (path++[1,n]) branch)
    ([(n, branch) | (n, _, _, branch)<-dataArms]++[(m, branch) | Just (m, branch)<-[defaultArm]])
  let (w, r)=sumCosts costs
  restore<-concat <$> mapM (popSaved locals) (reverse [c | c<-saved, captureReps c==[AstRep "lifted"]]
    ++reverse [c | c<-saved, captureReps c==[AstRep "int"]])
  let (wordTemp, _, _)=temps locals
      tagLoad=[FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad
        , FCheckCast "ghcjvm.rts.Con", FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
        , FGetField "ghcjvm.rts.Info" "tag" "I", FStoreInt wordTemp]
      compareOp (tag, arm, _)=[FLoadInt wordTemp, FI2L, FLdcLong tag, FLCmp, FIfEq arm]
      blocks=[code | (_, _, code)<-tagged]
  (compares, tailGoto, armBlocks)<-case fallthrough of
    Just (_, defCode)->pure (concatMap compareOp tagged, [], blocks++[defCode])
    Nothing->case reverse tagged of
      (_, lastArm, _) : revCompared@(_ : _)->
        pure (concatMap compareOp (reverse revCompared), [FGoto lastArm], blocks)
      _->Left "lexical multi-way resume needs two data alternatives"
  let prefix=reserve "reserveCurrentSegment" (w, r)
        ++[FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop]++restore
  pure (method ctx label locals (lexicalMethodInfo row) (prefix++tagLoad++compares++tailGoto++concat armBlocks))
lowerDispatchResume _ _ _ _ = Left "multi-way dispatch resume needs its exact lexical row"

-- | One validated data arm: the source tag proof, the source-driven
-- field projection through the carrier read set, and the arm's
-- straight-line segment under its own label. See Note [General lexical
-- multi-way resume dispatch].
projectDataArm :: Context -> [Local] -> [FinishedOp] -> Integer -> [Int] -> (Int, AstIdent, [AstBinder], AstExpr) -> Either String (Integer, String, [FinishedOp])
projectDataArm ctx locals storeBind label path (n, con, fields, branch) = do
  tag<-memberAltTag ctx con
  projections<-resumeFieldReads ctx locals con fields
  fieldOps<-concat <$> mapM resumeFieldRead projections
  code<-emit ctx label locals (path++[1,n]) branch
  let arm="alt"++show n
  pure (tag, arm, [FLabel arm]++storeBind++fieldOps++code)

-- | Split a multi-way resume node into indexed data arms and an
-- optional trailing DEFAULT fallthrough, enforcing the plan walk's
-- 'multiDataAlts' discipline: distinct data constructors with at most
-- one trailing binder-free DEFAULT. Anything else (a lone or doubled
-- DEFAULT, a non-data alternative, a repeated constructor) refuses
-- loudly here. See Note [General lexical multi-way resume dispatch].
splitDispatchAlts :: [AstAlt] -> Either String ([(Int, AstIdent, [AstBinder], AstExpr)], Maybe (Int, AstExpr))
splitDispatchAlts alts = case reverse (zip [0..] alts) of
  (m, AstAlt DefaultAlt [] defBranch) : revRest | not (null revRest)->do
    arms<-mapM toDataArm (reverse revRest)
    distinct arms
    pure (arms, Just (m, defBranch))
  _->do
    arms<-mapM toDataArm (zip [0..] alts)
    distinct arms
    pure (arms, Nothing)
 where
  toDataArm (n, AstAlt (DataAlt con) fields branch)=pure (n, con, fields, branch)
  toDataArm _=Left "lexical multi-way resume alternative is not a data constructor case"
  distinct arms=unless (allUniqueOn show (map armCon arms))
    (Left "lexical multi-way resume constructors are not distinct")
  armCon (_, con, _, _)=con

-- | Source constructor tag for one dispatch alternative, drawn from the
-- module's constructor table rather than any spelled constant. The
-- tag must be positive, unique, and parented by exactly one type
-- constructor, mirroring the entry-body constructor layout proof.
-- Shared by entry and member multi-way dispatches. See Note [General
-- lexical multi-way resume dispatch].
memberAltTag :: Context -> AstIdent -> Either String Integer
memberAltTag ctx con = case [(tc, tag) | AstConstructor i tc tag _ _<-astConstructors (document ctx), i==con] of
  [(tc, tag)] | tag>0 && tag<=2147483647
    && [tags | AstTycon t tags<-astTycons (document ctx), t==tc]/=[]
    && case [tags | AstTycon t tags<-astTycons (document ctx), t==tc] of
      [tags]->length [() | (c, n)<-tags, c==con, n==tag]==1
      _->False -> Right tag
  _->Left "member two-way alternative lacks a unique source constructor tag"

entryMethod :: Context -> Integer -> [Int] -> [LexicalCapture] -> AstExpr -> MethodInfo -> Either String FinishedMethod
entryMethod ctx label path captures body info=
 entryMethodAt ctx label (label==rbaLabel (alternative ctx)) path captures body info

-- | Entry lowering with an explicit root flag. Owner entries and member
-- roots stage from the body root; nested thunks stage from their source
-- path. Member roots read formals then physical captures, matching the
-- staged bank order the known-call protocol establishes.
entryMethodAt :: Context -> Integer -> Bool -> [Int] -> [LexicalCapture] -> AstExpr -> MethodInfo -> Either String FinishedMethod
entryMethodAt ctx label isRoot path captures body info=do
 locals<-localsFor captures body
 let root=if isRoot then [] else path++[0]
 cost<-reservation ctx locals root body
 loads<-concat <$> mapM (\(c,index)->do
   l<-local locals (captureIdentity c)
   pure (bankRead (lane l) index++[store l])) (captureIndices captures)
 code<-emit ctx label locals root body
 pure (method ctx label locals info (reserve "reserve" cost++loads++code))

entrySource :: Context -> Integer -> Either String ([LexicalCapture],AstExpr)
entrySource ctx label
 | label==rbaLabel (alternative ctx)=Right ([],rootBody ctx)
 | otherwise=case memberEntry label of
   Just found->Right found
   Nothing->case [row | row@(LexicalThunkInfo _ n _ _ _ _)<-infos ctx,n==label] of
     [LexicalThunkInfo _ _ ident path captures _]->do
       node<-atPath (rootBody ctx) path
       case node of AstLet False [AstBind b AstClosure{closureBody=body}] _ | binderIdent b==ident->Right (captures,body)
                    _->Left "lexical entry source path changed"
     _->Left "lexical resume has no unique execution entry"
 where
  memberEntry target=case memberDetails ctx of
    Right details->case [(argCaps args (lfiPhysicalCaptures row), memberBody)
      | (_, row, args, memberBody)<-details, lfiLabel row==target] of
        [found]->Just found
        _->Nothing
    Left _->Nothing
  argCaps args physical=[LexicalCapture (binderIdent a) (binderReps a) | a<-args]++physical

emit :: Context -> Integer -> [Local] -> [Int] -> AstExpr -> Either String [FinishedOp]
emit ctx label locals path expression=case expression of
 AstLet False [AstBind binder rhs] rest->do
   target<-local locals (binderIdent binder)
   allocated<-case rhs of
     AstClosure{}->case closedMemberLabel ctx binder rhs of
       Just memberLabel->pure (ownInfo ctx memberLabel++[store target])
       Nothing->thunkAllocation ctx locals path target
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
   call<-tailTransfer ctx locals fun args
   pure (payload++[FLoadRef 1]++ownInfo ctx (lexicalInfoLabel row)
     ++[FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]++call)
 AstApp fun args->tailTransfer ctx locals fun args
 AstCon con args _->tailCon ctx locals con args
 AstLet True _ rest->emit ctx label locals (path++[1]) rest
 _->Left "lexical block emission encountered unsupported source flow"

-- | Tail transfer: saturated static-known callees stage their formals
-- then physical captures straight into the explicit banks and continue
-- into the callee Info, which the scheduler enters with banks intact;
-- every other callee follows the established Apply protocol. No JVM
-- recursion is introduced on either path.
tailTransfer :: Context -> [Local] -> AstIdent -> [AstArg] -> Either String [FinishedOp]
tailTransfer ctx locals fun args =
 case [(calleeLabel, formals, physicals) | (ident, calleeLabel, formals, physicals)<-knownCallees ctx, ident==fun] of
  [(calleeLabel, formals, physicals)]->knownTailCall ctx locals calleeLabel formals physicals args
  _->tailCall ctx locals fun args

-- | Bounded direct call into a statically known local function: formals
-- then physical captures are staged into the INT/REF banks in source
-- order, matching the callee prelude reads, and control continues into
-- the callee Info. The scheduler bounce keeps the Java stack out of
-- Haskell correctness; recursion still suspends through Apply frames.
knownTailCall :: Context -> [Local] -> Integer -> [AstBinder] -> [LexicalCapture] -> [AstArg] -> Either String [FinishedOp]
knownTailCall ctx locals calleeLabel formals physicals args = do
  unless (length args==length formals) (Left "known local call arity disagrees with source")
  actuals<-mapM (loadArg ctx locals) args
  staged<-mapM (loadVar ctx locals . captureIdentity) physicals
  let clear=clearRefs locals
      lanes=map formalLane formals++map physicalLane physicals
      values=actuals++staged
      stage kind=concat [bankWrite kind i value | (i, value)<-zip [0..] [value | (bank, value)<-zip lanes values, bank==kind]]
  pure (clear++stage W++stage R++[FLoadRef 1]++ownInfo ctx calleeLabel
    ++[FPutField fiber "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn])
 where
  formalLane binder=if binderReps binder==[AstRep "int"] then W else R
  physicalLane capture=if captureReps capture==[AstRep "int"] then W else R

-- | Tail constructor value: allocate the cell, publish it as the
-- incoming result word, and ENTER it. The dispatcher converts an
-- ENTER of evaluated data into a RETURN to the pushed continuation,
-- so no Apply frame is needed for a produced value.
tailCon :: Context -> [Local] -> AstIdent -> [AstArg] -> Either String [FinishedOp]
tailCon ctx locals con args = do
  let (_, _, scratch)=temps locals
      target=Local con R scratch
  allocated<-constructorAllocation ctx locals target con args
  pure (allocated++bankWrite R 0 [FLoadRef scratch]++[FLdcInt 1,FIReturn])

-- | Zero-capture thunks share the runtime's canonical empty lanes: the
-- single-argument @Thunk(Info)@ initializer canonicalizes both lanes to
-- the shared @EMPTY_WORDS@\/@EMPTY_REFS@ instances, so no
-- @captureWords@\/@captureRefs@ call and no @new long[0]@\/
-- @new Object[0]@ allocation is emitted. Single-small-capture thunks
-- ride the matching @Thunk.ofRef1@\/@ofWord1@\/@ofWord1Ref1@ factory,
-- which shares the empty lane the same way while skipping the capture
-- calls, the env arrays and the constructor clones. Reference values
-- stage through the method scratch slot (any value shape, never a
-- captured bank-array slot). See Note [Thunk factory staging slot].
-- Word values must be single local loads (words have no spare scratch
-- pair). Anything else keeps the exact historical captured-array
-- window below.
--
-- Note [Thunk factory staging slot]
--
-- The @ofRef1@ and @ofWord1Ref1@ factories stage the captured
-- reference through a scratch local between its load and the factory
-- call. That staging slot must stay strictly disjoint from the
-- captured bank-array locals: 'packArrays' stores the copied
-- @captureWords@\/@captureRefs@ arrays into the first two 'temps'
-- slots, so staging through @snd (temps locals)@ (the historical
-- choice) hands any method that also packs a multi-capture thunk or a
-- @Con$ConN@ a factory store that clobbers its own captured refs
-- array. 'LexicalFinishedChecks' refuses exactly that overlap
-- fail-closed ("thunk factory stage reuses a captured bank array
-- local"). The staging slot is therefore the third 'temps' slot (the
-- method scratch, already covered by @fmMaxLocals = scratch+1@, so no
-- local is added and 'method' is unchanged). Sharing the method
-- scratch is safe: the staged reference is live only inside its own
-- factory window (stage store, owned @infos@ load, word load plus
-- staged reload, factory call), no other 'temps' use sits inside that
-- window, and the remaining scratch users ('clearRefs' sinks and
-- 'tailCon' targets) run sequentially after every allocation window
-- they could disturb has been consumed.
thunkAllocation :: Context -> [Local] -> [Int] -> Local -> Either String [FinishedOp]
thunkAllocation ctx locals path target=do
 (label,captures)<-case [(label,caps) | LexicalThunkInfo _ label ident p caps _<-infos ctx,p==path,ident==identity target] of
   [(label,caps)]->Right (label,caps)
   _->Left "fresh thunk allocation lacks its exact source entry/captures"
 wordsCode<-mapM (\c->loadVar ctx locals (captureIdentity c)) [c | c<-captures,captureReps c==[AstRep "int"]]
 refsCode<-mapM (\c->loadVar ctx locals (captureIdentity c)) [c | c<-captures,captureReps c==[AstRep "lifted"]]
 let (_,_,stage)=temps locals
 case (wordsCode,refsCode) of
   ([],[])->pure ([FNew "ghcjvm.rts.Thunk",FDup]++ownInfo ctx label
     ++[FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V",store target])
   ([],[refCode])->pure (refCode++[FStoreRef stage]++ownInfo ctx label
     ++[FLoadRef stage,FInvokeStatic "ghcjvm.rts.Thunk" "ofRef1" "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;",store target])
   ([[FLoadWord wordSlot]],[])->pure (ownInfo ctx label++[FLoadWord wordSlot
     ,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1" "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;",store target])
   ([[FLoadWord wordSlot]],[refCode])->pure (refCode++[FStoreRef stage]++ownInfo ctx label
     ++[FLoadWord wordSlot,FLoadRef stage
     ,FInvokeStatic "ghcjvm.rts.Thunk" "ofWord1Ref1" "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;",store target])
   _->do
     arrays<-packArrays locals wordsCode refsCode
     let (tw,trArr,_)=temps locals
     pure (arrays++[FNew "ghcjvm.rts.Thunk",FDup]++ownInfo ctx label
       ++[FLoadRef tw,FLoadRef trArr,FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",store target])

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
 AstCase (AstApp fun args) _ (AlgAlt _) _->do
   saved<-case [saved | LexicalResumeInfo _ _ _ p saved _<-infos ctx,p==path] of [s]->Right s;_->Left "reservation has no source resume"
   tailCost<-callCost fun args
   -- See Note [B3 Native Plan Stm Perf]: one census pass over 'saved'
   -- replaces the two separate counting walks.
   let (savedInts, savedLifted)=censusBanks saved
   pure (plus tailCost (savedInts,1+savedLifted))
 AstApp fun args->callCost fun args
 AstCon _ _ _->Right (0,0)
 _->Left "reservation source flow changed"
 where
 callCost fun args
  | fun `elem` map (\(ident, _, _, _)->ident) (knownCallees ctx)=Right (0,0)
  | otherwise=case args of
     []->Right (0,0)
     (_:rest)->do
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
localsFor captures body=do
 -- See Note [B3 Native Plan Stm Perf]: slot uniqueness is decided once
 -- up front over a 'Set' instead of once per slot over the suffix, and
 -- 'declarations' accumulates through a difference list.
 let rows=[(captureIdentity c,captureReps c) | c<-captures]++declarations body
 unless (allUniqueOn show (map fst rows)) (Left "lexical entry repeats a local placement")
 go 2 rows
 where
 go _ []=Right []
 go next ((ident,reps):rest)=do
   l<-case reps of [AstRep "int"]->Right W;[AstRep "lifted"]->Right R;[AstRep "addr"]->Right A;_->Left "lexical local has unsupported representation"
   more<-go (next+if l==W then 2 else 1) rest
   pure (Local ident l next:more)
 declarations expression=declarationsD expression []
 declarationsD expression rest=case expression of
   AstLet _ bs restExpr->foldr (:) (declarationsD restExpr rest) [(binderIdent b,binderReps b) | AstBind b _<-bs]
   AstCase _ b _ alts->(binderIdent b,binderReps b):foldr (\(AstAlt _ fields branch) acc->
     foldr (:) (declarationsD branch acc) (map (\field->(binderIdent field,binderReps field)) fields)) rest alts
   _->rest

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
temps locals=let next=maxNextSlot locals in (next,next+1,next+2)

-- | Total strict cost sum over reservation pairs: explicit tail
-- recursion with evaluated accumulators, never lazy 'foldl'
-- (INV-QUAL-004; 'foldl\'' is absent from the GHC 9.8.4 Prelude).
sumCosts :: [(Int, Int)] -> (Int, Int)
sumCosts pairs = goCosts 0 0 pairs
  where
    goCosts a b [] = (a, b)
    goCosts a b ((c, d) : rest) =
      let a' = a + c
          b' = b + d
      in a' `seq` b' `seq` goCosts a' b' rest

-- | Total next-temporary probe: explicit strict recursion over the
-- live locals, never partial 'maximum' (INV-QUAL-004). The empty
-- scope reserves from slot 2, matching the old @maximum (2 : ...)@
-- seed on every input.
maxNextSlot :: [Local] -> Int
maxNextSlot locals = goSlots 2 locals
  where
    goSlots acc [] = acc
    goSlots acc (l : ls) =
      let v = slot l + (if lane l == W then 2 else 1)
      in v `seq` goSlots (if v > acc then v else acc) ls

-- | Total alternative index probe: explicit recursion, never partial
-- '(!!)' (INV-QUAL-004). A negative or past-the-end index yields
-- 'Nothing' so the source path refuses instead of crashing.
lexicalAltAt :: Int -> [AstAlt] -> Maybe AstAlt
lexicalAltAt _ [] = Nothing
lexicalAltAt 0 (alt : _) = Just alt
lexicalAltAt n (_ : rest) | n > 0 = lexicalAltAt (n - 1) rest
lexicalAltAt _ _ = Nothing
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
atPath (AstLet True _ body) (1:rest)=atPath body rest
atPath (AstCase scrut _ _ _) (0:rest)=atPath scrut rest
atPath (AstCase _ _ _ alts) (1:n:rest) | length alts>1 = case lexicalAltAt n alts of
  Just alt -> atPath (altBody alt) rest
  Nothing -> Left "lexical source path does not resolve"
atPath (AstCase _ _ _ [AstAlt _ _ body]) (1:rest)=atPath body rest
atPath _ _=Left "lexical source path does not resolve"

altBody :: AstAlt -> AstExpr
altBody (AstAlt _ _ body)=body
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
