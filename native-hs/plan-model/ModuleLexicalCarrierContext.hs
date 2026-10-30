-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Project validated source declarations into the physical carrier context.
module ModuleLexicalCarrierContext
  ( lexicalSourceShape, requestLexicalScopes, requestAlgebraicProfiles, validateRequestFinishedMethods ) where

import Control.Monad (unless)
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
validateRequestFinishedMethods req provided labels methods = do
  scope <- requestLexicalScopes req
  algebraic <- requestAlgebraicProfiles req
  let privateRows = concatMap bodyAltPrivateInfos (mrBodyAlts req)
      literalReads = [(rbaIdent alt,fromInteger (luEntryLabel use),luIndex use)
        | alt <- mrBodyAlts req,use <- bodyAltLiteralUses alt]
  if not (null algebraic) then do
    unless (null scope && null privateRows) (Left "mixed algebraic/legacy private module profiles are unsupported")
    mapM_ (validateFinishedMethodWithAlgebraicInfos algebraic (mrConstructors req) provided labels methods) methods
  else if null scope then
    mapM_ (validateFinishedMethodWithPrivateInfos
      [(piOwner row,piLabel row) | row <- privateRows] provided labels methods) methods
  else do
    -- The additive module carrier has one selected private-entry profile.
    -- Mixed old/new private profiles need their own explicit integration slice.
    unless (null privateRows) (Left "mixed closed and lexical private module profiles are unsupported")
    mapM_ (validateFinishedMethodWithLexicalInfos scope literalReads
      (mrConstructors req) provided labels methods) methods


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
