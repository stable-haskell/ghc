-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the terminal @raise#@ REF slice.
--
-- The production frontend captures single-formal reentrant workers whose
-- only body is a direct @raise#@ application of that formal with
-- @dead_end: true@ (e.g. @CatchStmEntry.$wbomb@, which the installed
-- compiler refuses today). This helper recognizes exactly that closed,
-- source-derived shape — reentrant, no frees, one lifted local formal
-- used as the sole operand, lifted result, proven dead end — and emits
-- its complete one-method tail: load the fiber, load the formal from
-- the @r@ bank, invoke the exact @RaiseOps.raise@ bridge, return the
-- status. It dispatches on the validated source shape and full
-- inventory identity, never on generated binding names, and it never
-- extends @PlanModel@. No new Haskell lowering is invented in Java:
-- the bridge owns the @HsException(USER, payload)@ carrier, and this
-- helper only tail-invokes it through the existing @FInvokeStatic@
-- vocabulary with the closed physical @0W1R@ lane. @raiseIO#@ is
-- explicitly deferred, never silently admitted.
module ModuleRaiseTail
  ( RaiseTailShape (..)
  , raiseTailShape
  , lowerRaiseTailMethod
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , astItems
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , BodyInfo (..)
  )

data RaiseTailShape = RaiseTailShape
  { rtsEntry :: LM.Identity
  , rtsFormal :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a terminal raise worker by its full inventory identity.
-- Generated names have no role in selecting or validating this lane.
raiseTailShape :: AstDoc -> LM.Identity -> Bool
raiseTailShape doc wanted = either (const False) (const True) (sourceShape doc wanted)

sourceShape :: AstDoc -> LM.Identity -> Either String RaiseTailShape
sourceShape doc wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc && LM.identNs wanted == "v"
      && not (null (LM.identName wanted)))
    (Left "raise tail entry identity is outside the source module inventory")
  (binder, rhs) <- case
      [(recursive, b, r) | AstBindGroup recursive binds <- astItems doc, AstBind b r <- binds
        , bindingIdentity (binderIdent b) == Just wanted] of
    [(False, b, r)] -> Right (b, r)
    [] -> Left "raise tail entry is missing from the source document"
    [_] -> Left "raise tail source entry belongs to a recursive binding group"
    _ -> Left "raise tail entry is not unique in the source document"
  case rhs of
    AstClosure "reentrant" _ [] [formal] body (Just [AstRep "lifted"]) (Just True) -> do
      unless (binderReps binder == [AstRep "lifted"])
        (Left "raise tail source entry is not a lifted function closure")
      unless (validLiftedLocal formal)
        (Left "raise tail source formal is not one lifted local identity")
      case body of
        AstOp (PrimOp "raise#") [AstVar var] [AstRep "lifted"] Nothing -> do
          unless (var == binderIdent formal)
            (Left "raise tail operation does not raise its own formal")
          Right (RaiseTailShape wanted (binderIdent formal))
        AstOp (PrimOp "raiseIO#") _ _ _ ->
          Left "raise tail defers raiseIO# to its own equally-clear slice"
        AstOp (PrimOp name) _ _ _ ->
          Left ("raise tail body is not the terminal raise# primop: " ++ name)
        AstOp{} -> Left "raise tail operation is not the exact direct primop shape"
        _ -> Left "raise tail body is not a direct primop"
    AstClosure _ _ _ _ _ _ deadEnd | deadEnd /= Just True ->
      Left "raise tail entry lacks the proven dead-end marker"
    AstClosure{} -> Left "raise tail entry is not a closed dead-end reentrant closure"
    _ -> Left "raise tail entry is not a closure"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete terminal method. The collection owns global label
-- allocation; this helper checks that the supplied row and alternative agree.
lowerRaiseTailMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerRaiseTailMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "raise tail request module differs from its source document")
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left "raise tail request lacks source and document hashes")
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left "raise tail source entry is not placed by the request inventory")
  shape <- sourceShape doc (rbaIdent alt)
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left "raise tail source label and info index disagree")
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["lifted"]
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "raise tail body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == rtsEntry shape] of
    [binding] -> Right binding
    [] -> Left "raise tail request has no binding placement row"
    _ -> Left "raise tail request has duplicate binding placement rows"
  checkPlacement shape alt row
  let label = fromInteger (rbaLabel alt)
      info = MethodInfo label Function ("b" ++ show label) 1 0 1 0 0 False
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FInvokeStatic "ghcjvm.rts.RaiseOps" "raise"
               "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
           , FIReturn
           ]
  Right (FinishedMethod
    (rtsEntry shape)
    ("hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc))
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkPlacement _shape alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["lifted"]
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "raise tail binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["lifted"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "raise tail body metadata disagrees with its lifted-formal source closure")
        Nothing -> Left "raise tail binding placement lacks body metadata"

bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

validLiftedLocal :: AstBinder -> Bool
validLiftedLocal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"]
      && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c
