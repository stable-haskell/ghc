-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed source ownership for the bounded two-alternative FUNCTION case.
-- This is an analysis result, not a request variant or an Info assignment.
-- Existing numeric lexical paths and their CAF-only profile stay unchanged.
module ModuleAlgebraicBranchContext
  ( TreePathStep (..), TreeLogicalEntry (..), TreePrivateContext (..)
  , TreeAlternativeContext (..), TreeBranchContext (..)
  , deriveAlgebraicBranchContext, deriveAlgebraicFunctionContext, treePrivateCaptureBanks
  ) where
import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleAlgebraicTreePlan
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLexicalThunkPlan (LexicalCapture (..))

data TreePathStep = TreeLetRhs | TreeLetTail | TreeCaseScrutinee | TreeCaseAlternative Int
  deriving (Eq,Show)
data TreeLogicalEntry
  = TreePublicEntry LM.Identity
  | TreePrivateEntry LM.Identity [TreePathStep] AstIdent
  deriving (Eq,Show)
data TreePrivateContext = TreePrivateContext
  { treePrivateOwner :: LM.Identity
  , treePrivateLocal :: AstIdent
  , treePrivatePath :: [TreePathStep]
  , treePrivateParent :: TreeLogicalEntry
  , treePrivateCaptures :: [LexicalCapture]
  , treePrivateBody :: AstExpr
  , treePrivateSourceArity :: Int
  } deriving (Eq,Show)
data TreeAlternativeContext = TreeAlternativeContext
  { treeAlternativeIndex :: Int
  , treeAlternativePath :: [TreePathStep]
  , treeAlternativeConstructor :: LM.Identity
  , treeAlternativeTag :: Int
  , treeAlternativeFields :: [AstBinder]
  , treeAlternativeBody :: AstExpr
  , treeAlternativeOutgoing :: (Int,Int)
  } deriving (Eq,Show)
data TreeBranchContext = TreeBranchContext
  { treeCaseOwner :: LM.Identity
  , treeCaseArgument :: AstBinder
  , treeCaseBinder :: AstBinder
  , treeCaseTycon :: LM.Identity
  , treeCaseAlternatives :: [TreeAlternativeContext]
  , treeCasePrivateEntries :: [TreePrivateContext]
  , treeCaseEntryOutgoing :: (Int,Int)
  } deriving (Eq,Show)

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'allUniqueOn' and 'sameSet' below run
-- over a strict 'Set' index keyed on 'show' spellings ('AstIdent' is
-- 'Eq'-only, so no direct 'Set AstIdent' is possible) and replace the
-- quadratic 'nub' and nested 'elem' scans; 'treePrivateCaptureBanks'
-- fuses its two counting walks into one single pass. Emission order
-- and refusal behavior are unchanged.
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs

treePrivateCaptureBanks :: TreePrivateContext -> (Int,Int)
treePrivateCaptureBanks context = foldr count (0,0) (treePrivateCaptures context)
  where
    count capture (ints,lifted)
      | captureReps capture==[AstRep "int"] = (ints+1,lifted)
      | captureReps capture==[AstRep "lifted"] = (ints,lifted+1)
      | otherwise = (ints,lifted)

-- The caller supplies the existing author's source plan. Re-derive it, then
-- independently gather ALL matching declarations before checking their shape:
-- an incompatible duplicate must never be filtered away as a non-witness.
deriveAlgebraicBranchContext :: AstDoc -> AlgebraicTreePlan -> Either String TreeBranchContext
deriveAlgebraicBranchContext doc plan = do
 constructors<-algebraicTreeSourceConstructors doc
 fresh<-lowerAlgebraicTreePlan doc constructors (algebraicTreeEntry plan)
 unless (fresh==plan) (Left "tree branch context received a stale source plan")
 deriveContext doc (algebraicTreeFunction plan)

-- Direct Function proof does not require an allocating CAF in the same module.
deriveAlgebraicFunctionContext :: AstDoc -> LM.Identity -> Either String TreeBranchContext
deriveAlgebraicFunctionContext doc owner=lowerHeightFunction doc owner >>= deriveContext doc

deriveContext :: AstDoc -> HeightTreePlan -> Either String TreeBranchContext
deriveContext doc height=do
 let owner=heightTreeFunction height
 unless (LM.identUnit owner==astUnit doc && LM.identModule owner==astModule doc)
   (Left "algebraic Function owner is outside its source module")
 (argument,binder,tycon,alternatives)<-case
   [(recursive,b,rhs) | AstBindGroup recursive binds<-astItems doc,AstBind b rhs<-binds,key (binderIdent b)==Just owner] of
   [(True,b,AstClosure "reentrant" "dont-care" [] [arg]
       (AstCase (AstApp scrut []) caseBinder (AlgAlt tc) alts) (Just [AstRep "lifted"]) dead)]
     | binderReps b==lifted && binderReps arg==lifted && scrut==binderIdent arg && dead/=Just True
       && validLocal (binderIdent arg) && validLocal (binderIdent caseBinder)
       && binderReps caseBinder==lifted && binderIdent arg/=binderIdent caseBinder -> Right (arg,caseBinder,tc,alts)
   _->Left "tree case owner is not the exact source FUNCTION1R/case"
 unless (typeKey tycon==Just (heightTreeTycon height) && length alternatives==2)
   (Left "tree case tycon/alternative inventory changed")
 let leaf=heightTreeLeafConstructor height
     branch=heightTreeBranchConstructor height
 leafTag<-constructorShape leaf tycon [AstRep "lifted"]
 branchTag<-constructorShape branch tycon [AstRep "lifted",AstRep "lifted"]
 unless (leaf/=branch && leafTag/=branchTag) (Left "tree case tags are not distinct source alternative tags")
 tags<-case [rows | AstTycon tc rows<-astTycons doc,tc==tycon] of
   [rows]->Right rows
   _->Left "tree case tycon declaration is missing or duplicated"
 unless (length tags==2 && [(constructorKey con,tag) | (con,tag)<-tags]
       `sameSet` [(Just leaf,toInteger leafTag),(Just branch,toInteger branchTag)]) (Left "tree case is not an exhaustive unique source tag table")
 contexts<-mapM (alternative owner argument binder tycon leaf branch) (zip [0..] alternatives)
 unless (map treeAlternativeConstructor contexts `sameSet` [leaf,branch])
   (Left "tree source alternatives are missing or duplicate a constructor")
 private<-concat <$> mapM (\context->walk owner (TreePublicEntry owner)
   (treeAlternativePath context) (map capture (argument:binder:treeAlternativeFields context)) (treeAlternativeBody context)) contexts
 unless (length private==3 && all ((==0).treePrivateSourceArity) private
   && allUniqueOn show (map treePrivatePath private))
   (Left "tree branch private allocation inventory is not source-complete")
 pure (TreeBranchContext owner argument binder (heightTreeTycon height) contexts private (0,1))
 where
 lifted=[AstRep "lifted"]
 capture b=LexicalCapture (binderIdent b) (binderReps b)
 sameSet xs ys=length xs==length ys && Set.fromList (map show xs)==Set.fromList (map show ys)
 constructorShape :: LM.Identity -> AstIdent -> [AstRep] -> Either String Int
 constructorShape wanted tycon expected=case
   [(parent,tag,arity,layout) | AstConstructor con parent tag arity layout<-astConstructors doc,constructorKey con==Just wanted] of
   [(parent,tag,arity,FieldReps reps)] | parent==tycon && arity==toInteger (length expected)
       && reps==expected && 0<tag && tag<=2147483647 -> Right (fromInteger tag)
   _->Left "tree constructor has no unique full source layout/tag/parent"
 alternative owner arg binder tycon leaf branch (index,AstAlt (DataAlt con) fields body)=do
   full<-maybe (Left "tree branch constructor lacks full source identity") Right (constructorKey con)
   unless (all (\field->validLocal (binderIdent field) && binderReps field==lifted) fields
     && allUniqueOn show (map binderIdent fields)
     && all ((`notElem` [binderIdent arg,binderIdent binder]).binderIdent) fields)
     (Left "tree pattern fields are not fresh lifted source locals")
   tag<-constructorShape full tycon (map (const (AstRep "lifted")) fields)
   budget<-if full==leaf then do
     unless (length fields==1) (Left "tree Leaf field count changed")
     validateBoxedLiteral body
     Right (0,0)
     else if full==branch then do
       unless (length fields==2) (Left "tree Branch field count changed")
       tailBudget body
       else Left "tree alternative constructor is outside its source tycon"
   unless (owner==heightTreeFunction height) (Left "tree branch owner changed")
   pure (TreeAlternativeContext index [TreeCaseAlternative index] full tag fields body budget)
 alternative _ _ _ _ _ _ _=Left "tree case requires two source data alternatives"
 validateBoxedLiteral (AstCon con [AstLitArg literal@(NumberLiteral "int" _)] resultReps)=do
   unless (constructorKey con==Just intConstructor && null resultReps)
     (Left "tree Leaf result is not the source boxed Int literal")
   validateIntConstructor con
   _<-staticWordLiteral literal
   Right ()
 validateBoxedLiteral _=Left "tree Leaf result shape changed"
 validateIntConstructor con=case [(tc,tag,arity,layout) | AstConstructor i tc tag arity layout<-astConstructors doc,i==con] of
   [(tc,1,1,FieldReps [AstRep "int"])] | typeKey tc==Just intTycon -> case
       [rows | AstTycon ident rows<-astTycons doc,ident==tc] of
       [[(actualCon,1)]] | actualCon==con -> Right ()
       _->Left "tree boxed Int parent declaration is ambiguous"
   _->Left "tree boxed Int constructor declaration is ambiguous"
 tailBudget (AstLet False [_] body)=tailBudget body
 tailBudget (AstApp _ args)=do
   unless (length args==3 && all isVar args) (Left "tree Branch must have a three-REF tail spine")
   Right (0,2*(length args-1))
 tailBudget _=Left "tree Branch tail shape changed"
 isVar AstVar{}=True
 isVar _=False
 walk owner parent path scope expression=case expression of
   AstLet False [AstBind binder rhs] body->do
     unless (validLocal (binderIdent binder) && binderReps binder==lifted
       && binderIdent binder `notElem` map captureIdentity scope) (Left "tree let binder is not a fresh lifted local")
     entries<-case rhs of
       AstClosure "updatable" "current" free [] rhsBody (Just [AstRep "lifted"]) dead | dead/=Just True->do
         unless (length free<=64 && allUniqueOn show free) (Left "tree private captures are duplicated or too large")
         captures<-mapM (\ident->case [c | c<-scope,captureIdentity c==ident] of
           [c] | captureReps c==lifted -> Right c
           _->Left "tree private capture is outside its lexical source scope") free
         nested<-walk owner (TreePrivateEntry owner path (binderIdent binder)) (path++[TreeLetRhs]) captures rhsBody
         Right (TreePrivateContext owner (binderIdent binder) path parent captures rhsBody 0:nested)
       AstConRhs "current" con [AstLitArg literal@(NumberLiteral "int" _)] ticks
         | ticks==Nothing || ticks==Just [] -> do
           unless (constructorKey con==Just intConstructor) (Left "tree Branch local value is not source I#")
           validateIntConstructor con
           _<-staticWordLiteral literal
           Right []
       _->Left "tree branch let is not an ordinary source thunk or boxed literal"
     rest<-walk owner parent (path++[TreeLetTail]) (scope++[capture binder]) body
     Right (entries++rest)
   AstApp callee args->do
     if key callee==Just owner then unless (length args==1) (Left "tree self call is not exactly saturated")
       else sourceExternal callee
     mapM_ (actual scope) args
     Right []
   AstCon{}->validateBoxedLiteral expression >> Right []
   _->Left "tree branch context encountered unsupported control flow"
 actual scope (AstVar ident)=case [c | c<-scope,captureIdentity c==ident] of
   [c] | captureReps c==lifted -> Right ()
   [] -> sourceExternal ident
   _->Left "tree call operand has ambiguous lexical scope"
 actual _ _=Left "tree branch application operand is not a lifted source value"
 sourceExternal ident=case [row | row@(AstExternal i _ _ _ _ _)<-astExternals doc,i==ident] of
   [AstExternal _ _ "absent" _ (Just [AstRep "lifted"]) dead] | dead/=Just True -> Right ()
   _->Left "tree external value lacks one exact lifted live declaration"

key,constructorKey,typeKey :: AstIdent -> Maybe LM.Identity
key=fullKey BindingEntity "binding" "v"
constructorKey=fullKey ConstructorEntity "constructor" "d"
typeKey=fullKey TyconEntity "tycon" "t"
fullKey :: Entity -> String -> String -> AstIdent -> Maybe LM.Identity
fullKey entity spelling ns (AstIdent actual (Just unit) (Just modul) actualNs name parent ordinal)
 | actual==entity && actualNs==ns && not (null unit) && not (null modul) && not (null name)
 , maybe True (\n->0<=n && n<=2147483647) ordinal =Just (LM.Identity spelling unit modul name ns (fmap fromInteger ordinal) parent)
fullKey _ _ _ _=Nothing
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name _ ordinal)=not (null name) && maybe True (\n->0<=n && n<=2147483647) ordinal
validLocal _=False
intConstructor,intTycon :: LM.Identity
intConstructor=LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
intTycon=LM.Identity "tycon" "ghc-internal" "GHC.Internal.Types" "Int" "t" Nothing Nothing
