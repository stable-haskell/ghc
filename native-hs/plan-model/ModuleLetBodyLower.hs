-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Structural lowering for the observed closed, non-recursive let body.
--
-- This module produces a lexical plan, not bytecode or an executable body
-- contract. A 'LetBind' keeps one non-recursive binding in its scope until
-- the tail finishes. A thunk's body is a separate delayed computation and
-- receives only its recorded free-variable list. Update kind, CCS, reps,
-- constructor arguments, call identities, and call argument order remain
-- explicit. No closure is hoisted, forced, reclassified, or placed on the
-- Java stack here.
module ModuleLetBodyLower
  ( LocalValue (..)
  , ThunkAllocation (..)
  , LocalBinding (..)
  , LetBody (..)
  , lowerModuleLetBody
  ) where

import Control.Monad (unless, when)
import Jstg.Ast
  ( AstArg (AstLitArg, AstVar)
  , AstBind (AstBind)
  , AstBinder
  , AstExpr (AstApp, AstCase, AstCon, AstLet, AstLetNoEscape, AstLit, AstOp, AstTick)
  , AstIdent (identEntity, identModule, identName, identNamespace, identOrdinal, identParent, identUnit)
  , AstRhs (AstClosure, AstConRhs, closureArgs, closureBody, closureCcs, closureDeadEnd, closureFree, closureTypeReps, closureUpdate)
  , AstRep
  , repSpelling
  , Entity (BindingEntity)
  , binderIdent
  )

-- | The exact RHS forms admitted by this narrow let-body slice.
data LocalValue
  = LocalConstructor String AstIdent [AstArg] (Maybe [String])
  | LocalThunk AstIdent ThunkAllocation String String [AstIdent] [AstBinder] LetBody [AstRep] (Maybe Bool)
  deriving (Eq, Show)

-- | Local closed closures still allocate ordinary mutable thunk cells. This
-- tag prevents a consumer from mapping a local thunk onto the CAF singleton
-- path; the source binder identity is the entry/Info binding key.
data ThunkAllocation = OrdinaryThunkCell
  deriving (Eq, Show)

-- | Binder identity/representation and its original local RHS.
data LocalBinding = LocalBinding AstBinder LocalValue
  deriving (Eq, Show)

-- | Non-recursive lexical scope ends at the corresponding tail node.
-- Calls preserve the original callee identity and ordered arguments.
data LetBody
  = LetBind LocalBinding LetBody
  | LetApply AstIdent [AstArg]
  deriving (Eq, Show)

-- | Lower only singleton non-recursive lets, local constructor RHSs, closed
-- nullary updatable thunks, and a saturated application as the final body.
-- Unsupported scopes refuse with a diagnostic and do not imply fallback.
lowerModuleLetBody :: AstExpr -> Either String LetBody
lowerModuleLetBody = lower []
  where
    lower scope expression = case expression of
      AstLet False [_] _ ->
        lowerSingleton scope expression
      AstLet False _ _ -> Left "let-body lowerer requires one binding per non-recursive scope"
      AstLet True _ _ -> Left "recursive let is outside the let-body lowerer scope"
      AstLetNoEscape _ _ _ -> Left "let-no-escape is outside the let-body lowerer scope"
      AstApp fun args -> do
        checkLocalReference scope "application callee" fun
        mapM_ (checkArg scope "application argument") args
        pure (LetApply fun args)
      AstCon _ _ _ -> Left "constructor expression body is outside the let-body lowerer scope"
      AstCase _ _ _ _ -> Left "case is outside the let-body lowerer scope"
      AstLit _ -> Left "literal body is outside the let-body lowerer scope"
      AstOp _ _ _ _ -> Left "primop/foreign body is outside the let-body lowerer scope"
      AstTick _ _ -> Left "tick is outside the let-body lowerer scope"

    -- Keep the singleton guard separate so recursive and empty/multi-bind
    -- groups retain distinct refusals before lowering their RHSs.
    lowerSingleton scope (AstLet False [binding] body) = do
      binder <- case binding of
        AstBind binder_ _ -> Right binder_
      let ident = binderIdent binder
      unless (localBindingIdentity ident)
        (Left "let binder must retain a local binding identity with an ordinal")
      when (ident `elem` scope)
        (Left "duplicate local binder identity in nested let scope")
      value <- lowerValue scope binding
      tailBody <- lower (ident : scope) body
      pure (LetBind (LocalBinding binder value) tailBody)
    lowerSingleton _ _ = Left "internal let-body singleton dispatch mismatch"

    lowerValue scope binding = case binding of
      AstBind _ (AstConRhs ccs con args ticks) -> do
        unless (ticks == Nothing || ticks == Just [])
          (Left "ticked constructor RHS is outside the let-body lowerer scope")
        mapM_ (checkArg scope "constructor argument") args
        pure (LocalConstructor ccs con args ticks)
      AstBind binder closure@AstClosure{} -> do
        unless (closureUpdate closure == "updatable")
          (Left "local let closure must retain updatable semantics")
        unless (null (closureArgs closure))
          (Left "local let thunk with formals is outside the let-body lowerer scope")
        when (closureDeadEnd closure == Just True)
          (Left "dead-end local thunk is outside the let-body lowerer scope")
        reps <- case closureTypeReps closure of
          Just [rep] | repSpelling rep == "lifted" -> Right [rep]
          _ -> Left "local let thunk must retain one lifted result representation"
        mapM_ (checkCapture scope) (closureFree closure)
        unless (distinct (closureFree closure))
          (Left "duplicate local thunk capture identity")
        body <- lower (closureFree closure) (closureBody closure)
        pure (LocalThunk (binderIdent binder) OrdinaryThunkCell
              (closureUpdate closure) (closureCcs closure)
              (closureFree closure) (closureArgs closure) body reps
              (closureDeadEnd closure))

    checkArg scope label argument = case argument of
      AstVar ident -> checkLocalReference scope label ident
      AstLitArg _ -> Right ()

    checkLocalReference scope label ident
      | localIdentity ident && ident `notElem` scope =
          Left (label ++ " names an unbound local identity: " ++ identName ident)
      | otherwise = Right ()

    checkCapture scope ident
      | not (localBindingIdentity ident) =
          Left "local thunk capture must be a local binding identity"
      | ident `notElem` scope =
          Left ("local thunk captures an identity outside its lexical scope: " ++ identName ident)
      | otherwise = Right ()

localIdentity :: AstIdent -> Bool
localIdentity ident = identUnit ident == Nothing && identModule ident == Nothing

localBindingIdentity :: AstIdent -> Bool
localBindingIdentity ident =
  identEntity ident == BindingEntity
  && localIdentity ident
  && identNamespace ident == "v"
  && not (null (identName ident))
  && identParent ident == Nothing
  && identOrdinal ident /= Nothing

distinct :: Eq a => [a] -> Bool
distinct [] = True
distinct (value : rest) = value `notElem` rest && distinct rest
