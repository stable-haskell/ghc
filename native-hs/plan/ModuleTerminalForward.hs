-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the terminal-forward REF slice.
--
-- The production frontend captures reentrant workers whose formals are one
-- lifted local plus one erased @VOID@ token and whose only body is a direct
-- tail application forwarding that lifted formal to a proven terminal
-- @raise#@ worker (e.g. a @CatchStmEntry@ wrapper that forwards its payload
-- to @$wbomb@). This helper recognizes exactly that closed, source-derived
-- shape — reentrant, no frees, lifted-plus-VOID formals, the lifted formal
-- used as the sole operand, lifted result, proven dead end, and a callee
-- that itself satisfies the 'ModuleRaiseTail' terminal @raise#@ shape — and
-- emits its complete one-method tail: the @setNext@ dispatch through the
-- module @infos@ window naming the source-proven placed callee info plus
-- the @CONTINUE@ epilogue, with no bank writes (the single live reference
-- rides through unchanged in dense @r0@). It dispatches on the validated
-- source shape and full inventory identity, never on generated binding
-- names, and it never extends @PlanModel@. No new Haskell lowering is
-- invented in Java: the bridge owns the @HsException(USER, payload)@
-- carrier, and this helper only tail-dispatches through the existing
-- @setNext@ vocabulary with the closed physical @0W1R@ lane.
module ModuleTerminalForward
  ( TerminalForwardShape (..)
  , terminalForwardShape
  , terminalForwardFacts
  , terminalForwardDiagnosis
  , lowerTerminalForwardMethod
  , checkTerminalForwardJoin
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
  , AstExpr (AstApp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep, repSpelling)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRaiseTail (raiseTailShape)
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , BodyInfo (..)
  )

data TerminalForwardShape = TerminalForwardShape
  { tfsEntry :: LM.Identity
  , tfsCallee :: LM.Identity
  , tfsFormal :: AstIdent
  -- | Formal spells derived from the source binders: the lifted formal
  -- spelling plus @"void"@ for the erased token (the
  -- @ModuleProduce.formalArgReps@ rule for @[]@ reps). The declared
  -- formal arity is @length@ of this list, never a mirrored constant.
  , tfsSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a terminal-forward worker by its full inventory identity.
-- Generated names have no role in selecting or validating this lane.
terminalForwardShape :: AstDoc -> LM.Identity -> Bool
terminalForwardShape doc wanted = either (const False) (const True) (sourceShape doc wanted)

-- | Total recognition over 'terminalForwardDiagnosis': every refusal
-- maps to 'Nothing' here.
terminalForwardFacts :: AstDoc -> LM.Identity -> Maybe TerminalForwardShape
terminalForwardFacts doc wanted = either (const Nothing) Just (sourceShape doc wanted)

-- | Diagnose one identity against the terminal-forward family: 'Right'
-- carries the validated entry, callee and formal facts; 'Left' names
-- the first source deviation.
terminalForwardDiagnosis :: AstDoc -> LM.Identity -> Either String TerminalForwardShape
terminalForwardDiagnosis = sourceShape

sourceShape :: AstDoc -> LM.Identity -> Either String TerminalForwardShape
sourceShape doc wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc && LM.identNs wanted == "v"
      && not (null (LM.identName wanted)))
    (Left "terminal forward entry identity is outside the source module inventory")
  (binder, rhs) <- case
      [(recursive, b, r) | AstBindGroup recursive binds <- astItems doc, AstBind b r <- binds
        , bindingIdentity (binderIdent b) == Just wanted] of
    [(False, b, r)] -> Right (b, r)
    [] -> Left "terminal forward entry is missing from the source document"
    [_] -> Left "terminal forward source entry belongs to a recursive binding group"
    _ -> Left "terminal forward entry is not unique in the source document"
  case rhs of
    AstClosure "reentrant" _ [] [formalE, formalVoid] (AstApp callee [AstVar var]) (Just [AstRep "lifted"]) (Just True) -> do
      unless (binderReps binder == [AstRep "lifted"])
        (Left "terminal forward source entry is not a lifted function closure")
      unless (validLiftedLocal formalE)
        (Left "terminal forward source formal is not one lifted local identity")
      unless (validVoidFormal formalVoid)
        (Left "terminal forward void formal is not erased")
      unless (var == binderIdent formalE)
        (Left "terminal forward operation does not forward its own formal")
      formalSpell <- case binderReps formalE of
        [rep] -> Right (repSpelling rep)
        _ -> Left "terminal forward source formal carries no single representation"
      calleeKey <- case bindingIdentity callee of
        Just key -> Right key
        Nothing -> Left "terminal forward callee is not a top-level value"
      unless (calleeKey /= wanted)
        (Left "terminal forward callee is its own entry")
      unless (raiseTailShape doc calleeKey)
        (Left "terminal forward callee is not a proven terminal raise worker")
      Right (TerminalForwardShape wanted calleeKey (binderIdent formalE) [formalSpell, "void"])
    AstClosure "reentrant" _ [] [_, _] (AstApp _ [_]) (Just [AstRep "lifted"]) deadEnd | deadEnd /= Just True ->
      Left "terminal forward entry lacks the proven dead-end marker"
    AstClosure "reentrant" _ _ _ _ _ _ ->
      Left "terminal forward entry is not a lifted-void direct forward"
    AstClosure _ _ _ _ _ _ deadEnd | deadEnd /= Just True ->
      Left "terminal forward entry lacks the proven dead-end marker"
    AstClosure{} -> Left "terminal forward entry is not a closed dead-end reentrant closure"
    _ -> Left "terminal forward entry is not a closure"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete terminal method: the @setNext@ dispatch through
-- the module @infos@ window naming the source-proven placed callee info
-- plus the @CONTINUE@ epilogue. The collection owns global label
-- allocation; this helper checks that the supplied row and alternative agree.
lowerTerminalForwardMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerTerminalForwardMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "terminal forward request module differs from its source document")
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left "terminal forward request lacks source and document hashes")
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left "terminal forward source entry is not placed by the request inventory")
  shape <- sourceShape doc (rbaIdent alt)
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left "terminal forward source label and info index disagree")
  unless (rbaKind alt == Function && rbaArity alt == length (tfsSpells shape)
      && rbaArgSpells alt == tfsSpells shape
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "terminal forward body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == tfsEntry shape] of
    [binding] -> Right binding
    [] -> Left "terminal forward request has no binding placement row"
    _ -> Left "terminal forward request has duplicate binding placement rows"
  checkPlacement shape alt row
  calleeRow <- case [binding | binding <- mrBindings req, mbId binding == tfsCallee shape] of
    [binding] -> Right binding
    [] -> Left "terminal forward request has no callee placement row"
    _ -> Left "terminal forward request has duplicate callee placement rows"
  calleeIndex <- case mbLabel calleeRow of
    Just n | 0 <= n && n <= 2147483647 -> Right (fromInteger n)
    _ -> Left "terminal forward callee placement carries no valid label"
  unless (mbKind calleeRow == LM.KindFunction)
    (Left "terminal forward callee placement is not a function")
  let label = fromInteger (rbaLabel alt)
      owner = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)
      -- ADR 0018: the declared formal arity counts every post-unarise
      -- formal including VOID (derived from the source binders above);
      -- the physical lanes stay 0W1R (only the lifted REF is banked).
      info = MethodInfo label Function ("b" ++ show label) (length (tfsSpells shape)) 0 1 0 0 False
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 0
           , FGetField owner "infos" "[Lghcjvm/rts/Info;"
           , FLdcInt calleeIndex
           , FArrayLoad
           , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
           , FLdcInt 0
           , FIReturn
           ]
  Right (FinishedMethod
    (tfsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkPlacement shape_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (tfsSpells shape_))) && mbArgReps row == Just (tfsSpells shape_)
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "terminal forward binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == tfsSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "terminal forward body metadata disagrees with its lifted-formal source closure")
        Nothing -> Left "terminal forward binding placement lacks body metadata"

-- | Assembly re-derivation: re-lower the bound entry from the same
-- validated source and request and demand exact method equality, so a
-- caller-supplied method can never slip in uncompared.
checkTerminalForwardJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkTerminalForwardJoin doc req alt supplied = do
  fresh <- lowerTerminalForwardMethod doc req alt
  unless (fresh == supplied)
    (Left "terminal forward supplied method disagrees with the re-derived method")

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

validVoidFormal :: AstBinder -> Bool
validVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps
      && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c
