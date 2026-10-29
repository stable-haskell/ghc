-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound methods for direct lifted constructor workers. The caller
-- owns module-global placement and supplies it through the validated request;
-- this profile does not assign labels itself.
module ModuleConstructorWorkerMethods (lowerConstructorWorkerMethods) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleConstructorWorkerPlan
import ModuleRequest

lowerConstructorWorkerMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerConstructorWorkerMethods doc req alt@RefBodyAlt{} = do
  plan <- lowerConstructorWorkerPlan doc (mrConstructors req) (rbaIdent alt)
  let label = rbaLabel alt
      arity = workerArity plan
      formals = replicate arity "lifted"
      name = "b" ++ show label
      owner = workerOwner plan
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc
      && rbaIdent alt `elem` mrInventory req && alt `elem` mrBodyAlts req
      && label >= 0 && label <= 2147483647 && rbaLabel alt == label
      && rbaInfoIndex alt == fromInteger label && rbaKind alt == Function
      && rbaArity alt == arity && rbaArgSpells alt == formals
      && rbaResultReps alt == ["lifted"] && null (rbaRefs alt)
      && null (rbaCaptures alt))
    (Left "constructor-worker alternative disagrees with source shape or request placement")
  unless (length [() | candidate <- mrBodyAlts req, rbaLabel candidate == label] == 1)
    (Left "constructor-worker method label is duplicated in the module request")
  row <- case [b | b <- mrBindings req, mbId b == rbaIdent alt] of
    [b] -> Right b
    _ -> Left "constructor-worker request lacks exactly one binding row"
  unless (mbKind row == LM.KindFunction && mbLabel row == Just label
      && mbArity row == Just (toInteger arity) && mbArgReps row == Just formals
      && mbResultReps row == Just ["lifted"] && mbBytes row == Nothing
      && mbRefusal row == Nothing && null (mbRefs row) && mbBody row == Nothing
      && mbInfo row == Just (BodyInfo (name ++ ".info") formals [] Nothing))
    (Left "constructor-worker request binding metadata disagrees with source")
  let info = MethodInfo (fromInteger label) Function name arity 0 arity 0 0 False
      method = FinishedMethod (rbaIdent alt) owner name "(Lghcjvm/rts/Fiber;)I"
        (mrDocHash req) (mrSrcHash req) 3 [info]
        (FLabel name : emitConstructorWorkerBody plan)
  pure [method]
lowerConstructorWorkerMethods _ _ _ =
  Left "constructor-worker method needs the ordinary zero-resume body alternative"
