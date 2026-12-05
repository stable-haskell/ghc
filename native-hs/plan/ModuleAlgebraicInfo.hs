-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source projection for the additive FUNCTION/two-alternative profile.
-- This module defines native data only; it does not reinterpret old numeric
-- paths or expose a public request schema by itself.
module ModuleAlgebraicInfo
  ( AlgebraicInfo (..), algebraicInfoOwner, algebraicInfoLabel
  , algebraicInfoPath, algebraicMethodInfo, algebraicEntryInfo
  , deriveAlgebraicInfos, deriveAlgebraicFunctionInfos
  , encodeAlgebraicInfo, decodeAlgebraicInfo, validateAlgebraicInfoRows
  , validateAlgebraicSourceRows, algebraicFunctionRefs ) where
import Control.Monad (unless)
import Data.List (sort,sortOn)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast (AstDoc,AstIdent,AstRep (..))
import Jstg.Json (JVal)
import PlanModel (PJson (..),asObj,asArr,asStr,asInt,planField)
import ModuleLexicalInfo (encodeLocal,decodeLocal,encodeCapture,decodeCaptures)
import ModuleAlgebraicBranchContext
import ModuleAlgebraicTreePlan
import ModuleLexicalThunkPlan (LexicalCapture (..))

data AlgebraicInfo
 = AlgebraicThunkInfo LM.Identity Integer AstIdent [TreePathStep] [LexicalCapture]
 | AlgebraicResumeInfo LM.Identity Integer Integer [TreePathStep]
 deriving (Eq,Show)

algebraicInfoOwner :: AlgebraicInfo -> LM.Identity
algebraicInfoOwner (AlgebraicThunkInfo owner _ _ _ _)=owner
algebraicInfoOwner (AlgebraicResumeInfo owner _ _ _)=owner
algebraicInfoLabel :: AlgebraicInfo -> Integer
algebraicInfoLabel (AlgebraicThunkInfo _ label _ _ _)=label
algebraicInfoLabel (AlgebraicResumeInfo _ label _ _)=label
algebraicInfoPath :: AlgebraicInfo -> [TreePathStep]
algebraicInfoPath (AlgebraicThunkInfo _ _ _ path _)=path
algebraicInfoPath (AlgebraicResumeInfo _ _ _ path)=path

-- Logical source thunk arity remains zero. Runtime formal extent describes
-- captured fields restored by the existing thunkBlock factory.
algebraicMethodInfo :: AlgebraicInfo -> MethodInfo
algebraicMethodInfo row=case row of
 AlgebraicThunkInfo _ label _ _ captures->let refs=length captures in
   MethodInfo (fromInteger label) Thunk (name label) refs 0 refs 0 refs False
 AlgebraicResumeInfo _ label _ _->MethodInfo (fromInteger label) ReturnPoint (name label) 1 0 1 0 0 False

algebraicEntryInfo :: Integer -> MethodInfo
algebraicEntryInfo label=MethodInfo (fromInteger label) Function (name label) 1 0 1 0 0 False

deriveAlgebraicInfos :: AstDoc -> AlgebraicTreePlan -> Integer -> Either String [AlgebraicInfo]
deriveAlgebraicInfos doc plan base=do
 context<-deriveAlgebraicBranchContext doc plan
 rowsFor context base

deriveAlgebraicFunctionInfos :: AstDoc -> LM.Identity -> Integer -> Either String [AlgebraicInfo]
deriveAlgebraicFunctionInfos doc owner base=do
 context<-deriveAlgebraicFunctionContext doc owner
 rowsFor context base

rowsFor :: TreeBranchContext -> Integer -> Either String [AlgebraicInfo]
rowsFor context base=do
 let private=treeCasePrivateEntries context
     owner=treeCaseOwner context
 unless (base>=0 && base+1+toInteger (length private)<=2147483647
   && length private==3 && all (all ((==[AstRep "lifted"]).captureReps).treePrivateCaptures) private
   && all (\entry->let (_,r)=treePrivateCaptureBanks entry in r<=64) private)
   (Left "algebraic Info placement/capture extent is outside the checked profile")
 pure (AlgebraicResumeInfo owner (base+1) base []:
   [AlgebraicThunkInfo owner label (treePrivateLocal entry) (treePrivatePath entry) (treePrivateCaptures entry)
   | (label,entry)<-zip [base+2..] private])

name :: Integer -> String
name label="b"++show label

encodeAlgebraicInfo :: (LM.Identity -> PJson) -> AlgebraicInfo -> PJson
encodeAlgebraicInfo encodeIdentity row=object (common++case row of
 AlgebraicThunkInfo _ _ local _ captures->[("captures",PArr (map encodeCapture captures)),("local",encodeLocal local),("role",PStr "thunk"),("source_arity",PInt 0)]
 AlgebraicResumeInfo _ _ entry _->[("entry_label",PInt entry),("incoming",PArr [PStr "lifted"]),("role",PStr "resume"),("saved",PArr [])])
 where
 common=[("info_index",PInt (algebraicInfoLabel row)),("label",PInt (algebraicInfoLabel row)),("owner",encodeIdentity (algebraicInfoOwner row)),("path",PArr (map step (algebraicInfoPath row)))]
 step TreeLetRhs=object [("kind",PStr "let_rhs")]
 step TreeLetTail=object [("kind",PStr "let_tail")]
 step TreeCaseScrutinee=object [("kind",PStr "case_scrutinee")]
 step (TreeCaseAlternative index)=object [("index",PInt (toInteger index)),("kind",PStr "case_alternative")]

decodeAlgebraicInfo :: (String -> JVal -> Either String LM.Identity) -> String -> JVal -> Either String AlgebraicInfo
decodeAlgebraicInfo decodeIdentity ctx value=do
 fields<-asObj ctx value
 role<-string fields "role"
 let common=["owner","label","info_index","path","role"]
 closed (common++case role of "thunk"->["local","source_arity","captures"];"resume"->["entry_label","incoming","saved"];_->[]) fields
 owner<-planField "owner" fields >>= decodeIdentity (ctx++".owner")
 label<-integer fields "label"
 index<-integer fields "info_index"
 path<-planField "path" fields >>= asArr "algebraic path" >>= mapM decodeStep
 unless (validOwner owner && bounded label && label==index && length path<=64) (Left "invalid algebraic owner/label/path")
 case role of
   "thunk"->do
     local<-planField "local" fields >>= decodeLocal
     sourceArity<-integer fields "source_arity"
     captures<-planField "captures" fields >>= decodeCaptures
     unless (sourceArity==0 && length captures<=64 && all ((==[AstRep "lifted"]).captureReps) captures)
       (Left "algebraic private thunk must be nullary with lifted captures")
     Right (AlgebraicThunkInfo owner label local path captures)
   "resume"->do
     entry<-integer fields "entry_label"
     incoming<-planField "incoming" fields >>= asArr "algebraic incoming" >>= mapM (asStr "algebraic incoming[]")
     saved<-planField "saved" fields >>= asArr "algebraic saved"
     unless (bounded entry && entry<label && incoming==["lifted"] && null saved) (Left "algebraic resume is not R1/saved0")
     Right (AlgebraicResumeInfo owner label entry path)
   _->Left "unknown algebraic Info role"
 where
 decodeStep value_=do
   fields<-asObj "algebraic path step" value_
   kind<-string fields "kind"
   case kind of
     "let_rhs"->closed ["kind"] fields >> Right TreeLetRhs
     "let_tail"->closed ["kind"] fields >> Right TreeLetTail
     "case_scrutinee"->closed ["kind"] fields >> Right TreeCaseScrutinee
     "case_alternative"->do
       closed ["kind","index"] fields
       index<-integer fields "index"
       unless (index==0 || index==1) (Left "algebraic alternative index is outside the two-arm profile")
       Right (TreeCaseAlternative (fromInteger index))
     _->Left "unknown algebraic path step"

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'allUniqueOn' runs over a strict
-- 'Set' index keyed on 'show' spellings ('LM.Identity' is 'Eq'-only)
-- and replaces the quadratic 'nub' uniqueness scan; the 'sort'/'sortOn'
-- canonicalizations below are already O(N log N). Emission order and
-- refusal behavior are unchanged.
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs

-- Closed aggregate geometry; source replay additionally compares every row,
-- local key/capture order and alternative index with a fresh source projection.
validateAlgebraicInfoRows :: LM.Identity -> Integer -> [AlgebraicInfo] -> Either String ()
validateAlgebraicInfoRows owner base rows=do
 unless (validOwner owner && bounded base && base+4<=2147483647
   && map algebraicInfoOwner rows==replicate 4 owner && map algebraicInfoLabel rows==[base+1..base+4])
   (Left "algebraic Info rows are not the complete contiguous source block")
 case rows of
   [AlgebraicResumeInfo _ _ entry [],AlgebraicThunkInfo _ _ outer p0 c0,AlgebraicThunkInfo _ _ child0 p1 c1,AlgebraicThunkInfo _ _ child1 p2 c2]->do
     branch<-case p0 of [TreeCaseAlternative index] | index==0 || index==1->Right index;_->Left "algebraic thunk lacks its source alternative path"
     unless (entry==base && p1==[TreeCaseAlternative branch,TreeLetRhs]
       && p2==[TreeCaseAlternative branch,TreeLetRhs,TreeLetTail]
       && [length c0,length c1,length c2]==[2,1,1]
       && allUniqueOn show [outer,child0,child1]
       && all (all ((==[AstRep "lifted"]).captureReps)) [c0,c1,c2])
       (Left "algebraic path/capture geometry disagrees with the closed source profile")
   _->Left "algebraic profile requires one case resume and three private thunks"

object :: [(String,PJson)] -> PJson
object=PObj . sortOn fst
string :: [(String,JVal)] -> String -> Either String String
string fields key=planField key fields >>= asStr key
integer :: [(String,JVal)] -> String -> Either String Integer
integer fields key=planField key fields >>= asInt key
closed :: [String] -> [(String,JVal)] -> Either String ()
closed expected fields=unless (sort (map fst fields)==sort expected) (Left "algebraic object has missing, extra or duplicate fields")
bounded :: Integer -> Bool
bounded index=0<=index && index<=2147483647
validOwner :: LM.Identity -> Bool
validOwner owner=LM.identEntity owner=="binding" && LM.identNs owner=="v" && not (null (LM.identUnit owner)) && not (null (LM.identModule owner))
 && not (null (LM.identName owner)) && maybe True (bounded . toInteger) (LM.identOrd owner)


validateAlgebraicSourceRows :: AstDoc -> LM.Identity -> Integer -> [AlgebraicInfo] -> Either String ()
validateAlgebraicSourceRows doc owner base rows=do
 expected<-deriveAlgebraicFunctionInfos doc owner base
 validateAlgebraicInfoRows owner base rows
 unless (rows==expected) (Left "algebraic owner/path/capture rows disagree with complete source projection")

algebraicFunctionRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
algebraicFunctionRefs doc owner=heightTreeRefs <$> lowerHeightFunction doc owner
