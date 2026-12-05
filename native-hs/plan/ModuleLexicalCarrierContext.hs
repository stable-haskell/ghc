-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Project validated source declarations into the physical carrier context.
module ModuleLexicalCarrierContext
  ( lexicalSourceShape, requestLexicalScopes, requestAlgebraicProfiles, validateRequestFinishedMethods, validateRequestFinishedMethodsWithScopes, validateRequestFinishedMethodsWithScopesAndCapturedInfos ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast (AstDoc)
import FinishedMethod
import ModuleCollection (collectionPlacements,collectionInfo,cmBinding)
import ModuleLexicalInfo
import ModuleLocalFunctionInfo (lexicalRouteIsStandalone, lfiLabel, lfiOwner, localFunctionMethodInfo)
import ModuleAlgebraicInfo
import ModuleAlgebraicBranchContext (TreePathStep (TreeCaseAlternative))
import ModulePrivateInfo (piOwner,piLabel)
import ModuleRequest

lexicalSourceShape :: AstDoc -> LM.Identity -> Bool
lexicalSourceShape doc ident = lexicalRouteIsStandalone doc ident

requestLexicalScopes :: ModuleRequest -> Either String [LexicalMethodScope]
requestLexicalScopes req = do
  placements <- collectionPlacements req
  concat <$> mapM (one placements)
    [alt | alt@RefLexicalBodyAlt{} <- mrBodyAlts req]
  where
    one placements alt = do
      primary <- case [collectionInfo cm | cm <- placements,cmBinding cm == rbaIdent alt] of
        [info] -> Right info
        _ -> Left "lexical owner has no unique source primary Info"
      let owner = rbaIdent alt
          rows = bodyAltLexicalInfos alt
          locals = bodyAltLocalFunctionInfos alt
      pure (LexicalMethodScope owner primary (miIndex primary) False : map scope rows ++ map localScope locals)
    scope row = case row of
      LexicalThunkInfo owner label _ _ _ _ ->
        LexicalMethodScope owner (lexicalMethodInfo row) (fromInteger label) True
      LexicalResumeInfo owner _ entry _ _ _ ->
        LexicalMethodScope owner (lexicalMethodInfo row) (fromInteger entry) False
    -- Private local-function entries are the only other admissible
    -- resume parents: member-anchored resumes record a local-function
    -- label as their logical entry, so the parent lookup needs the
    -- exact source-proven FUNCTION row. Owner, Info, label and
    -- own-label entry come straight from the validated row; no
    -- arbitrary kind or label is ever admitted here.
    localScope row =
      LexicalMethodScope (lfiOwner row) (localFunctionMethodInfo row) (fromInteger (lfiLabel row)) True

validateRequestFinishedMethods
  :: ModuleRequest -> [LM.Identity] -> [(LM.Identity,Integer)]
  -> [FinishedMethod] -> Either String ()
validateRequestFinishedMethods req provided labels methods =
  validateRequestFinishedMethodsWithScopes req provided labels [] methods

-- | Source-derived spine-scope validation: scheduling methods whose
-- (binding, exact info) key matches a derived 'SpineMethodScope' take
-- the scoped prologue/pop windows; every other method keeps the exact
-- generic behaviour (empty scopes select the generic lane everywhere,
-- so existing callers are unchanged). The caller derives scopes from
-- the AST and placement BEFORE validation, never from emitted ops.
validateRequestFinishedMethodsWithScopes
  :: ModuleRequest -> [LM.Identity] -> [(LM.Identity,Integer)]
  -> [SpineMethodScope] -> [FinishedMethod] -> Either String ()
validateRequestFinishedMethodsWithScopes req provided labels spineScopes methods =
  validateRequestFinishedMethodsWithScopesAndCapturedInfos req provided labels spineScopes [] methods

-- | Source-derived captured-provenance validation: the caller derives
-- captured @Thunk@ provenance pairs from the AST and placement BEFORE
-- validation, never from emitted ops. The captured pairs validate
-- structurally FIRST on every path: no duplicates, every owner in
-- 'provided', every pair a recorded label resolving to exactly one
-- capture-geometry method. The established algebraic, lexical-scope
-- and null-scope branches then run unchanged, except the null-scope
-- lane feeds @(closedPrivatePairs ++ capturedPairs)@ to the existing
-- private validator and the algebraic/lexical lanes refuse a
-- non-empty captured list with the established mixed-profile
-- phrasing: captured rows have no supported mixed profile.
validateRequestFinishedMethodsWithScopesAndCapturedInfos
  :: ModuleRequest -> [LM.Identity] -> [(LM.Identity,Integer)]
  -> [SpineMethodScope] -> [(LM.Identity,Integer)]
  -> [FinishedMethod] -> Either String ()
-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'allUniqueOn' over a strict 'Set'
-- index (keyed on 'show' spellings: 'LM.Identity' is 'Eq'-only)
-- replaces the quadratic 'nub' scans; per-call 'provided'/'labels'
-- and per-method info 'Set' indexes replace the repeated 'elem'
-- table scans below. Emission order and refusal behavior are
-- unchanged.
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs

validateRequestFinishedMethodsWithScopesAndCapturedInfos req provided labels spineScopes capturedPairs methods = do
  unless (allUniqueOn show capturedPairs)
    (Left "duplicate captured Info declaration")
  let providedIx = Set.fromList (map show provided)
      labelsIx = Set.fromList (map show labels)
      methodLabelIx = [(m, Set.fromList (map (show . toInteger . miIndex) (fmInfos m))) | m <- methods]
  mapM_ (checkCaptured providedIx labelsIx methodLabelIx) capturedPairs
  scope <- requestLexicalScopes req
  algebraic <- requestAlgebraicProfiles req
  let privateRows = concatMap bodyAltPrivateInfos (mrBodyAlts req)
      literalReads = [(rbaIdent alt,fromInteger (luEntryLabel use),luIndex use)
        | alt <- mrBodyAlts req,use <- bodyAltLiteralUses alt]
  if not (null algebraic) then do
    unless (null scope && null privateRows) (Left "mixed algebraic/legacy private module profiles are unsupported")
    unless (null capturedPairs) (Left "mixed algebraic/captured private module profiles are unsupported")
    mapM_ (validateFinishedMethodWithAlgebraicInfos algebraic (mrConstructors req) provided labels methods) methods
  else if null scope then do
    let pairs = [(piOwner row, piLabel row) | row <- privateRows] ++ capturedPairs
        scopeKey s = (smsOwner s, smsInfo s)
        scopeMatches m =
          let infoIx = Set.fromList (map show (fmInfos m))
          in [s | s <- spineScopes, smsOwner s == fmBinding m, Set.member (show (smsInfo s)) infoIx]
    unless (allUniqueOn show (map scopeKey spineScopes))
      (Left "duplicate scheduling spine scope")
    mapM_ (\m -> if null (scopeMatches m)
      then validateFinishedMethodWithPrivateInfos pairs provided labels methods m
      else validateFinishedMethodWithSpineScopes spineScopes literalReads
        (mrConstructors req) provided labels methods m) methods
  else do
    -- The additive module carrier has one selected private-entry profile.
    -- Mixed old/new private profiles need their own explicit integration slice.
    unless (null privateRows) (Left "mixed closed and lexical private module profiles are unsupported")
    unless (null capturedPairs) (Left "mixed captured and lexical private module profiles are unsupported")
    mapM_ (validateFinishedMethodWithLexicalInfos scope literalReads
      (mrConstructors req) provided labels methods) methods
  where
    checkCaptured providedIx labelsIx methodLabelIx pair@(owner,label) = do
      unless (Set.member (show owner) providedIx)
        (Left "captured Info lacks a provided owner")
      unless (Set.member (show pair) labelsIx)
        (Left "captured Info lacks a recorded label")
      case [m | (m, infoIx) <- methodLabelIx, fmBinding m == owner
              , Set.member (show label) infoIx] of
        [targetMethod] ->
          case [info | info <- fmInfos targetMethod, toInteger (miIndex info) == label] of
            [info] -> unless (isCaptureGeometry info)
              (Left "captured Info is not one declared capture-geometry THUNK method")
            _ -> Left "captured Info is not one declared capture-geometry THUNK method"
        _ -> Left "captured Info is not one declared capture-geometry THUNK method"


requestAlgebraicProfiles :: ModuleRequest -> Either String [AlgebraicProfile]
requestAlgebraicProfiles req=mapM one [alt | alt@RefAlgebraicBodyAlt{}<-mrBodyAlts req]
 where
 one alt=do
   let rows=bodyAltAlgebraicInfos alt
   validateAlgebraicInfoRows (rbaIdent alt) (rbaLabel alt) rows
   branch<-case [index | AlgebraicThunkInfo _ _ _ [TreeCaseAlternative index] _<-rows] of
     [index]->Right index
     _->Left "algebraic case lacks one source Branch alternative"
   pure (AlgebraicProfile (rbaIdent alt) (algebraicEntryInfo (rbaLabel alt)) (map algebraicMethodInfo rows) branch)
