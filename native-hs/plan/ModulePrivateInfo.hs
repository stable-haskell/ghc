-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-owned private thunk entries. Local keys never become global
-- LinkMetadata bindings; path 1 follows a let tail, path 0 its thunk RHS body.
module ModulePrivateInfo
  ( PrivateInfo (..), ClosedLet, LetMethod (..)
  , closedLetSource, closedLetShape, closedLetMethods, closedLetRefs
  , closedLetRefsSet
  , closedLetPrivateInfos, sourcePrivateInfos, privateInfoMethodInfo
  ) where
import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod (MethodInfo (..),InfoKind (Thunk))
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLetBodyLower
import ModuleLazyListTakePlan (lowerLazyListTakePlan, lazyListTakeSourceConstructors, lazyListTakePrivateThunk, lazyListTakePrivatePath)

-- Note [B3 Private Refs Set]
-- 'closedLetRefs' used to dedup callee\/first-arg pairs with 'nub':
-- @O(N^2)@ over the let-method family. 'closedLetRefsSet' funnels
-- the pairs through one 'Set' keyed by the canonical identity key,
-- preserving first-occurrence order with identical membership
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

data PrivateInfo = PrivateInfo
  { piOwner :: LM.Identity, piLocal :: AstIdent, piPath :: [Int]
  , piLabel :: Integer, piInfoIndex :: Int
  } deriving (Eq,Show)

data LetMethod = LetMethod
  { letMethodKey :: Maybe (AstIdent,[Int])
  , letMethodBindings :: [LocalBinding]
  , letMethodCallee :: LM.Identity
  , letMethodFirstArg :: LM.Identity
  } deriving (Eq,Show)
newtype ClosedLet = ClosedLet [LetMethod] deriving (Eq,Show)
closedLetMethods :: ClosedLet -> [LetMethod]
closedLetMethods (ClosedLet methods)=methods
closedLetRefs :: ClosedLet -> [LM.Identity]
closedLetRefs (ClosedLet methods)=closedLetRefsSet methods

-- | Order-preserving dedup over the canonical identity key: the
-- exact output of the old 'nub' in @O(N log N)@
-- (See Note [B3 Private Refs Set]).
closedLetRefsSet :: [LetMethod] -> [LM.Identity]
closedLetRefsSet methods = go Set.empty pairs
  where
    pairs = concat [[letMethodCallee m,letMethodFirstArg m] | m<-methods]
    go _ [] = []
    go seen (x : xs)
      | Set.member k seen = go seen xs
      | otherwise = x : go (Set.insert k seen) xs
      where
        k = LM.identityKey x
closedLetShape :: AstDoc -> LM.Identity -> Bool
closedLetShape doc owner=either (const False) (const True) (closedLetSource doc owner)

closedLetSource :: AstDoc -> LM.Identity -> Either String ClosedLet
closedLetSource doc owner=do
 unless (LM.identEntity owner=="binding" && LM.identNs owner=="v" && LM.identUnit owner==astUnit doc && LM.identModule owner==astModule doc)
   (Left "closed let owner is outside the source module")
 rhs <- case [(recursive,length binds,b,r) | AstBindGroup recursive binds<-astItems doc,AstBind b r<-binds,key (binderIdent b)==Just owner] of
   [(False,1,b,r)] | binderReps b==[AstRep "lifted"] -> Right r
   _ -> Left "closed let owner is missing, duplicated, recursive or not lifted"
 body <- case rhs of
   AstClosure "updatable" "caf" [] [] e@AstLet{} (Just [AstRep "lifted"]) dead | dead/=Just True -> Right e
   _ -> Left "closed let owner is not a closed lifted CAF"
 plan <- lowerModuleLetBody body
 validateIntConstructor
 methods <- method Nothing [] plan
 unless (length methods>1 && length methods<=32) (Left "closed let family needs bounded private thunk entries")
 pure (ClosedLet methods)
 where
 method local path plan=do
   (bindings,fun,args) <- flatten path plan
   unless (length bindings==2) (Left "closed let method needs exactly two allocation bindings")
   let ids=[binderIdent b | (_,LocalBinding b _)<-bindings]
   unless (case (ids,args) of
     ([first,second],[AstVar global,AstVar left,AstVar right])->key global/=Nothing && left==second && right==first
     _->False) (Left "closed let allocations are not the once-used reverse surplus spine")
   callee <- external fun
   firstArg <- case args of AstVar v:_->external v; _->Left "closed let first argument is not a rooted global value"
   nested <- concat <$> mapM binding bindings
   pure (LetMethod local (map snd bindings) callee firstArg:nested)
 flatten path (LetBind localBinding tailBody)=do
   (rest,fun,args)<-flatten (path++[1]) tailBody
   pure ((path,localBinding):rest,fun,args)
 flatten _ (LetApply fun args)=Right ([],fun,args)
 binding (path,LocalBinding b value)=do
   unless (binderReps b==[AstRep "lifted"] && validLocal (binderIdent b))
     (Left "closed let allocation binder is not a lifted source local")
   case value of
     LocalConstructor "current" con [AstLitArg literal] ticks
       | canonical ConstructorEntity "I#" con && (ticks==Nothing || ticks==Just []) -> do
           case literal of NumberLiteral "int" _ -> pure (); _->Left "local I# field is not a source INT literal"
           _<-staticWordLiteral literal
           pure []
     LocalThunk local OrdinaryThunkCell "updatable" "current" [] [] nested [AstRep "lifted"] dead
       | local==binderIdent b && dead/=Just True -> method (Just (local,path)) (path++[0]) nested
     _->Left "closed let allocation is not a literal I# or ordinary zero-environment thunk"
 external ident=do
   full <- maybe (Left "closed let tail value lacks a full global identity") Right (key ident)
   unless (LM.identOrd full==Nothing && case [(reps,dead) | AstExternal i _ _ _ reps dead<-astExternals doc,i==ident] of
     [(Just [AstRep "lifted"],dead)]->dead/=Just True
     _->False) (Left "closed let tail value lacks a unique lifted nondead external declaration")
   pure full
 validateIntConstructor=do
   let constructors=[(tc,tag,arity,layout) | AstConstructor con tc tag arity layout<-astConstructors doc,canonical ConstructorEntity "I#" con]
   (con,tc,tag)<-case [(con,tc,tag,arity,layout) | AstConstructor con tc tag arity layout<-astConstructors doc,canonical ConstructorEntity "I#" con] of
     [(con,tc,tag,1,FieldReps [AstRep "int"])] | canonical TyconEntity "Int" tc && tag==1 -> Right (con,tc,tag)
     _->Left "closed let I# lacks one unique source INT field/tag"
   unless (length constructors==1 && [tags | AstTycon ty tags<-astTycons doc,ty==tc]==[[(con,tag)]])
     (Left "closed let I# source tycon/tag is ambiguous")

closedLetPrivateInfos :: AstDoc -> LM.Identity -> Integer -> Either String [PrivateInfo]
closedLetPrivateInfos doc owner label=do
 plan<-closedLetSource doc owner
 let keys=[(local,path) | LetMethod (Just (local,path)) _ _ _<-closedLetMethods plan]
 unless (label>=0 && label+toInteger (length keys)<=2147483647) (Left "private thunk placement exceeds Info-index bounds")
 pure [PrivateInfo owner local path n (fromInteger n) | (n,(local,path))<-zip [label+1..] keys]
-- | All existing zero-capture private families retain the same wire shape.
sourcePrivateInfos :: AstDoc -> LM.Identity -> Integer -> Either String [PrivateInfo]
sourcePrivateInfos doc owner label
 | closedLetShape doc owner = closedLetPrivateInfos doc owner label
 | otherwise = do
   plan <- lowerLazyListTakePlan doc (lazyListTakeSourceConstructors doc) owner
   unless (label >= 0 && label < 2147483647) (Left "lazy-list private placement exceeds Info bounds")
   pure [PrivateInfo owner (lazyListTakePrivateThunk plan) (lazyListTakePrivatePath plan)
     (label+1) (fromInteger (label+1))]

privateInfoMethodInfo :: PrivateInfo -> MethodInfo
privateInfoMethodInfo row=MethodInfo (piInfoIndex row) Thunk ("b"++show (piLabel row)) 0 0 0 0 0 False

key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
 | not (null u),not (null m),not (null n),maybe True (\v->v>=0 && v<=2147483647) o=Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
key _=Nothing
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o))=not (null n) && o>=0 && o<=2147483647
validLocal _=False
canonical :: Entity -> String -> AstIdent -> Bool
canonical entity local ident=identEntity ident==entity && identName ident==local && identUnit ident==Just "ghc-internal"
 && identModule ident==Just "GHC.Internal.Types" && identNamespace ident==(if entity==ConstructorEntity then "d" else "t")
 && identOrdinal ident==Nothing && identParent ident==Nothing
