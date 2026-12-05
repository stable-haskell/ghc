-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound constructor-chain CAF methods. The straight-line allocation
-- region has no semantic safe point under the existing Dispatcher contract.
-- Its JVM locals are physical scratch, not semantic Haskell roots. The final
-- root is published in Fiber.r before the source-proven saturated transfer.
module ModuleAlgebraicTreeMainMethods
  ( lowerAlgebraicTreeMainMethods, checkAlgebraicTreeMainJoin ) where
import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleAlgebraicTreePlan
import ModuleRequest

-- The provided request is a typed placement input. This helper validates every
-- consumed claim against the source, but does not claim a complete module join:
-- the caller must also prove the full source-derived global label namespace.
-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'allUniqueOn' over a strict 'Set'
-- index (keyed on 'show' spellings: 'LM.Identity' is 'Eq'-only)
-- replaces the quadratic 'nub' scans; single inventory probes stay
-- linear scans (an index build would exceed one probe). Emission
-- order and refusal behavior are unchanged.
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs

lowerAlgebraicTreeMainMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerAlgebraicTreeMainMethods doc req alt@RefBodyAlt{}=do
 constructors<-mapM sourceConstructor (astConstructors doc)
 unless (allUniqueOn show (map LM.ctorId constructors)
   && constructors==mrConstructors req) (Left "tree CAF constructor table differs from full source order/identity/layout")
 plan<-lowerAlgebraicTreePlan doc constructors (rbaIdent alt)
 let height=heightTreeFunction (algebraicTreeFunction plan)
     entry=rbaLabel alt
     refs=[height]
     cells=algebraicTreeCells plan
 unless (mrUnit req==astUnit doc && mrModule req==astModule doc
   && validHash (mrDocHash req) && validHash (mrSrcHash req)
   && [a | a<-mrBodyAlts req,rbaIdent a==rbaIdent alt]==[alt] && rbaIdent alt `elem` mrInventory req
   && height `elem` mrInventory req && validLabel entry && rbaInfoIndex alt==fromInteger entry
   && rbaKind alt==Thunk && rbaArity alt==0 && rbaRefs alt==refs
   && null (rbaCaptures alt) && null (rbaArgSpells alt) && rbaResultReps alt==["lifted"])
   (Left "tree CAF ordinary body alternative/source identity disagrees")
 caf<-binding (rbaIdent alt)
 unless (mbKind caf==LM.KindCaf && mbLabel caf==Just entry && mbArity caf==Nothing
   && mbArgReps caf==Nothing && mbResultReps caf==Nothing && mbBody caf==Nothing
   && mbBytes caf==Nothing && mbRefusal caf==Nothing && mbRefs caf==refs
   && mbInfo caf==Just (BodyInfo (name entry++".info") [] [] Nothing)
   && [LM.staticEntryKind row | row<-mrStatics req,LM.staticEntryId row==rbaIdent alt]==["caf"])
   (Left "tree CAF request cell/Info/lifetime metadata disagrees")
 target<-binding height
 targetLabel<-maybe (Left "tree CAF own Function target has no provided label") Right (mbLabel target)
 unless (validLabel targetLabel && targetLabel/=entry && mbKind target==LM.KindFunction
   && mbArity target==Just 1 && mbArgReps target==Just ["lifted"] && mbResultReps target==Just ["lifted"]
   && mbBytes target==Nothing && mbRefusal target==Nothing && mbBody target==Nothing
   && mbInfo target==Just (BodyInfo (name targetLabel++".info") ["lifted"] [] (Just height))
   && [mbId row | row<-mrBindings req,mbLabel row==Just entry]==[rbaIdent alt]
   && [mbId row | row<-mrBindings req,mbLabel row==Just targetLabel]==[height])
   (Left "tree CAF own Function target differs from its source saturated R1 contract")
 validateSourceDescriptors doc (algebraicTreeFunction plan)
 root<-case reverse cells of cell:_->Right cell;_->Left "tree CAF has no source cells"
 unless (length cells>=1 && length cells<=64
   && allUniqueOn show (map treeCellLocal cells)
   && treeCellLocal root==algebraicTreeRoot plan)
   (Left "tree CAF source constructor inventory/root is incomplete")
 code<-concat <$> mapM (emitCell constructors) (zip [0..] cells)
 let owner="hs/"++astUnit doc++"/"++map (\c->if c=='.' then '/' else c) (astModule doc)
     scratch=2+length cells
     info=MethodInfo (fromInteger entry) Thunk (name entry) 0 0 0 0 0 False
     reserve=[FLoadRef 1,FLdcInt 0,FLdcInt 0,FInvokeVirtual fiber "reserve" "(II)Z",FIfNe "tree_cells_ready"
       ,FLoadRef 1,FInvokeVirtual fiber "reserveFailed" "()I",FIReturn,FLabel "tree_cells_ready"]
     clear=concat [[FLoadRef 1,FLdcInt index,FInvokeVirtual fiber "takeR" "(I)Ljava/lang/Object;",FStoreRef scratch] | index<-[0..63]]
     publish=[FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef (1+length cells),FArrayStore]
     transfer=[FLoadRef 1]++table owner "infos" (fromInteger targetLabel)
       ++[FPutField fiber "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn]
 pure [FinishedMethod (rbaIdent alt) owner (name entry) "(Lghcjvm/rts/Fiber;)I" (mrDocHash req) (mrSrcHash req)
   (scratch+1) [info] (FLabel (name entry):reserve++code++clear++publish++transfer)]
 where
 binding ident=case [row | row<-mrBindings req,mbId row==ident] of [row]->Right row;_->Left "tree CAF consumed binding declaration is missing or duplicated"
 emitCell constructors (index,cell)=do
   let ctorIndex=treeCellConstructorIndex cell
   row<-case drop ctorIndex constructors of value:_ | ctorIndex>=0->Right value;_->Left "tree CAF constructor index out of bounds"
   unless (LM.ctorId row==treeCellConstructor cell && LM.ctorTag row==treeCellTag cell
     && LM.ctorFieldReps row==map fieldRep (treeCellFields cell)) (Left "tree CAF constructor identity/tag/fields changed")
   values<-concat <$> mapM (field index) (treeCellFields cell)
   (cls,descriptor)<-case LM.ctorFieldReps row of
     ["int"]->Right ("ghcjvm.rts.Con$W1","(Lghcjvm/rts/Info;J)V")
     ["lifted"]->Right ("ghcjvm.rts.Con$R1","(Lghcjvm/rts/Info;Ljava/lang/Object;)V")
     ["lifted","lifted"]->Right ("ghcjvm.rts.Con$R2","(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V")
     _->Left "tree CAF constructor layout is outside W1/R1/R2"
   let owner="hs/"++astUnit doc++"/"++map (\c->if c=='.' then '/' else c) (astModule doc)
       descriptorCode=table owner "cons" ctorIndex
   pure ([FNew cls,FDup]++descriptorCode++values++[FInvokeSpecial cls "<init>" descriptor,FStoreRef (2+index),FLoadRef 1]
     ++descriptorCode++[FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I",FI2L,FLdcLong 8,FLMul
       ,FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"])
 field index (TreeCellRef earlier)
   | 0<=earlier && earlier<index=Right [FLoadRef (2+earlier)]
   | otherwise=Left "tree CAF field does not name an earlier source cell"
 field _ (TreeIntWord word)
   | negate (2^(63::Int))<=word && word<2^(63::Int)=Right [FLdcLong word]
   | otherwise=Left "tree CAF word exceeds source machine Int"
 fieldRep (TreeCellRef _)="lifted"
 fieldRep (TreeIntWord _)="int"
lowerAlgebraicTreeMainMethods _ _ _=Left "tree CAF requires the ordinary zero-resume alternative"

checkAlgebraicTreeMainJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkAlgebraicTreeMainJoin doc req alt methods=do
 fresh<-lowerAlgebraicTreeMainMethods doc req alt
 unless (fresh==methods) (Left "tree CAF methods are not the complete source re-derivation")

validateSourceDescriptors :: AstDoc -> HeightTreePlan -> Either String ()
validateSourceDescriptors doc height=do
 leafTag<-oneTag (heightTreeLeafConstructor height) (heightTreeTycon height) ["lifted"]
 branchTag<-oneTag (heightTreeBranchConstructor height) (heightTreeTycon height) ["lifted","lifted"]
 unless (heightTreeLeafConstructor height/=heightTreeBranchConstructor height && leafTag/=branchTag)
   (Left "tree CAF constructor parent/tag declaration is ambiguous")
 one (LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing)
   (LM.Identity "tycon" "ghc-internal" "GHC.Internal.Types" "Int" "t" Nothing Nothing) 1 ["int"]
 where
 oneTag ident parent reps=case [(tc,n,arity,layout) | AstConstructor con tc n arity layout<-astConstructors doc,key "constructor" ConstructorEntity "d" con==Just ident] of
   [(tc,n,arity,FieldReps fields)] | key "tycon" TyconEntity "t" tc==Just parent && arity==toInteger (length reps)
       && map repSpelling fields==reps -> case [rows | AstTycon source rows<-astTycons doc,source==tc] of
         [rows] | length [() | (con,sourceTag)<-rows,key "constructor" ConstructorEntity "d" con==Just ident,sourceTag==n]==1 -> Right n
         _->Left "tree CAF constructor parent/tag declaration is ambiguous"
   _->Left "tree CAF constructor source layout/parent/tag declaration is ambiguous"
 one ident parent tag reps=do
   actual<-oneTag ident parent reps
   unless (actual==tag) (Left "tree CAF constructor parent/tag declaration is ambiguous")

sourceConstructor :: AstConstructor -> Either String LM.Constructor
sourceConstructor (AstConstructor ident _ tag arity (FieldReps fields))=do
 full<-maybe (Left "tree CAF source constructor has no full identity") Right (key "constructor" ConstructorEntity "d" ident)
 unless (0<tag && tag<=2147483647 && arity==toInteger (length fields)) (Left "tree CAF source constructor tag/representation arity invalid")
 Right (LM.Constructor full (fromInteger tag) (map repSpelling fields))
sourceConstructor _=Left "tree CAF source constructor table contains an unboxed layout"
key :: String -> Entity -> String -> AstIdent -> Maybe LM.Identity
key spelling entity ns (AstIdent actual (Just unit) (Just modul) namespace name_ parent ordinal)
 | actual==entity && namespace==ns && not (null unit) && not (null modul) && not (null name_)
 , maybe True (\n->0<=n && n<=2147483647) ordinal=Just (LM.Identity spelling unit modul name_ ns (fmap fromInteger ordinal) parent)
key _ _ _ _=Nothing
validHash :: String -> Bool
validHash bytes=length bytes==64 && all isHex bytes
 where isHex c=('0'<=c && c<='9') || ('a'<=c && c<='f')
validLabel :: Integer -> Bool
validLabel index=0<=index && index<=2147483647
name :: Integer -> String
name index="b"++show index
fiber :: String
fiber="ghcjvm.rts.Fiber"
table :: String -> String -> Int -> [FinishedOp]
table owner field index=[FLoadRef 0,FGetField owner field "[Lghcjvm/rts/Info;",FLdcInt index,FArrayLoad]
