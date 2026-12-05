-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | ByteArray lifecycle candidate attachment: recognize the retained
-- pinned-lifecycle worker, agree its classified levels and terminal
-- against the validated document, and mint the agreed body
-- alternative plus the single entry @FUNCTION(Fiber)I@ method.
--
-- The producer ('ModuleProduce') calls 'lifecycleWorkerShape' in its
-- skeleton and assembly dispatch and 'lifecycleCandidate' to build
-- the request row; the envelope calls 'lowerLifecycleEntryMethods'
-- (named by the Root-owned one-line dispatch) to re-derive and mint
-- the method. Every fact is agreed against the validated AST before
-- a method is minted: a forged alternative refuses here, and the
-- generic request validators re-check the row (label, kind, arity,
-- spells, index) before lowering.
module ModuleCandidateRequest
  ( lifecycleWorkerShape
  , lifecycleCandidate
  , lowerLifecycleEntryMethods
  , ScopeSet, scopeKey, scopeFrom, extendScope
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import ByteArrayLifecycleChain
  ( ChainAlt (..)
  , ChainLevel (..)
  , TerminalHold (..)
  , classifyLifecycleChain
  , classifyLifecycleTerminal
  , realWorldTokenIdent
  , voidTokenIdent
  )
import ByteArrayLifecycleEmit
  ( LifecycleMethodInput (..)
  , lifecycleAdmittedTriples
  , lifecycleMethodTriples
  , lowerLifecycleEntry
  )
import FinishedMethod (FinishedMethod (..), InfoKind (Function))
import ModuleAlgebraicInfo (deriveAlgebraicFunctionInfos)
import ModuleLexicalThunkPlan (analyzeLexicalThunkPlan)
import ModulePrivateInfo (sourcePrivateInfos)
import ModuleRequest
  ( LifecycleClaim (..)
  , LifecycleLevel (..)
  , RefBodyAlt (..)
  , bodyAltLifecycleClaim
  )

-- | Whether the binding is the retained lifecycle worker: a
-- reentrant closure with exactly one @int@ formal whose body
-- classifies as a non-empty lifecycle chain ending in the
-- recognized fingerprint join. Anything else is not this family.
lifecycleWorkerShape :: AstDoc -> LM.Identity -> Bool
lifecycleWorkerShape doc ident = case workerClosure doc ident of
  Right (args, body) -> case args of
    [formal]
      | map repSpelling (binderReps formal) == ["int"] ->
          case classifyLifecycleChain body of
            Right (levels, terminal) ->
              not (null levels)
                && classifyLifecycleTerminal terminal == FingerprintJoinBlocked
            Left _ -> False
    _ -> False
  Left _ -> False

-- | The worker is closed apart from its formal: every variable
-- occurrence is proved against the lexical environment at its own
-- position -- the formal, enclosing case and alternative binders,
-- the let-bound join name only in the join body (never in its own
-- right-hand side), and closure formals inside their closure -- with
-- the two erased state tokens (@void#@, @realWorld#@) admitted
-- anywhere because they never materialize. This is a positional
-- lexical proof, not a global name union: a use resolves only where
-- its binder is in scope. Anything else -- an import, a sibling, a
-- literal-table address -- refuses loudly instead of silently
-- dropping a reference from the request row.
-- Note [B3 Candidate Scope Set]
-- The positional lexical proof used to carry the scope as a list
-- with a linear 'elem' probe per variable occurrence: @O(depth^2)@
-- on deep bodies. 'ScopeSet' keys every in-scope binder by its
-- 'Show' rendering (injective over all 'AstIdent' fields) in one
-- 'Set', so each occurrence probes in @O(log N)@ with the identical
-- refusal verdicts (See Note [B3 Native Plan Core Perf] in
-- PlanModel).

-- | In-scope binder set keyed by identity rendering.
type ScopeSet = Set.Set String

scopeKey :: AstIdent -> String
scopeKey = show

scopeFrom :: [AstIdent] -> ScopeSet
scopeFrom = Set.fromList . map scopeKey

extendScope :: [AstIdent] -> ScopeSet -> ScopeSet
extendScope idents env = Set.union (scopeFrom idents) env

requireClosedWorker :: [AstBinder] -> AstExpr -> Either String ()
requireClosedWorker formals body = checkExpr (scopeFrom (map binderIdent formals)) body
  where
    checkExpr env expr = case expr of
      AstApp fun args -> checkIdent env fun >> mapM_ (checkArg env) args
      AstLit _ -> Right ()
      AstCon _ args _ -> mapM_ (checkArg env) args
      AstOp _ args _ _ -> mapM_ (checkArg env) args
      AstCase scrut binder _ alts -> do
        checkExpr env scrut
        mapM_ (checkAlt (extendScope [binderIdent binder] env)) alts
      AstLet _ binds sub -> do
        mapM_ (checkBind (extendScope (map bindIdent binds) env)) binds
        checkExpr (extendScope (map bindIdent binds) env) sub
      AstLetNoEscape _ binds sub -> do
        mapM_ (checkJoinBind env) binds
        checkExpr (extendScope (map bindIdent binds) env) sub
      AstTick _ sub -> checkExpr env sub
    checkAlt env (AstAlt _ binders rhs) =
      checkExpr (extendScope (map binderIdent binders) env) rhs
    checkBind env (AstBind binder rhs) =
      checkRhs (extendScope [binderIdent binder] env) rhs
    checkJoinBind env (AstBind _ rhs) = checkRhs env rhs
    checkRhs env rhs = case rhs of
      AstClosure _ _ _ args sub _ _ ->
        checkExpr (extendScope (map binderIdent args) env) sub
      AstConRhs _ _ args _ -> mapM_ (checkArg env) args
    checkArg env (AstVar v) = checkIdent env v
    checkArg _ _ = Right ()
    checkIdent env v
      | v == voidTokenIdent || v == realWorldTokenIdent = Right ()
      | Set.member (scopeKey v) env = Right ()
      | otherwise = Left
          ("lifecycle worker references a variable outside its lexical scope: " ++ identName v)
    bindIdent (AstBind binder _) = binderIdent binder

-- | Find the validated closure right-hand side of one binding.
-- The worker is the reentrant @int@-result closure it claims to be:
-- update flag and result representation agree with the request row
-- before anything classifies, so a CAF or lifted-result impostor
-- refuses here instead of emitting under a FUNCTION1 row.
workerClosure :: AstDoc -> LM.Identity -> Either String ([AstBinder], AstExpr)
workerClosure doc ident = case
  [(args, body)
  | AstBindGroup _ binds <- astItems doc
  , AstBind binder (AstClosure update _ free args body reps dead) <- binds
  , identMatches ident (binderIdent binder)
  , update == "reentrant"
  , reps == Just [AstRep "int"]
  , free == []
  , dead /= Just True
  ] of
  [found] -> Right found
  [] -> Left "lifecycle worker binding is absent from the validated document"
  _ -> Left "lifecycle worker binding is duplicated in the validated document"
  where
    identMatches want got =
      LM.identEntity want == "binding" && identEntity got == BindingEntity
        && identUnit got == Just (LM.identUnit want)
        && identModule got == Just (LM.identModule want)
        && identName got == LM.identName want
        && identNamespace got == LM.identNs want
        && fmap fromInteger (identOrdinal got) == LM.identOrd want
        && identParent got == LM.identParent want

-- | Build the agreed request row: the body alternative carrying the
-- per-level claims plus the entry method minted from the same
-- re-derived levels. Rival lanes must decline the worker (their
-- probes run here so a competing claim refuses loudly instead of
-- emitting a second alternative), and the emitted method must agree
-- with the row it rides (binding, owner, label, hashes, arity and
-- spells). State tokens never reach the request: @void#@ and
-- @realWorld#@ are erased and filtered from captures, never
-- reachability edges.
lifecycleCandidate
  :: AstDoc -> LM.Identity -> Integer -> String -> String -> String
  -> Either String RefBodyAlt
lifecycleCandidate doc ident label owner docHash srcHash = do
  (args, body) <- workerClosure doc ident
  formals <- case args of
    [formal]
      | map repSpelling (binderReps formal) == ["int"] -> Right [formal]
    _ -> Left "lifecycle worker formal is not the single int worker argument"
  (levels, terminal) <- classifyLifecycleChain body
  unless (not (null levels))
    (Left "lifecycle worker body is not a primop case chain")
  unless (classifyLifecycleTerminal terminal == FingerprintJoinBlocked)
    (Left "lifecycle worker terminal is not the recognized fingerprint join")
  requireClosedWorker formals body
  declineRivals doc ident label
  let claim = LifecycleClaim (map claimLevel levels) "fingerprint-join-blocked"
      alt = RefLifecycleBodyAlt ident label Function 1 (fromInteger label)
        [] [] ["int"] ["int"] claim
  method <- lowerLifecycleEntry (LifecycleMethodInput ident owner label
    docHash srcHash formals levels terminal)
  agreeMethod alt method owner docHash srcHash
  Right alt
  where
    claimLevel level = LifecycleLevel
      (clPrim level) (length (clArgs level)) (clResultReps level)
      (case clAlt level of AltSolo -> "solo"; AltUnit -> "unit"; AltDefault -> "default")
    -- Rival family probes must decline: a competing lane claiming
    -- this worker would emit a second alternative for the same
    -- label. Each probe is the exact function the request validator
    -- runs, so validator and producer agree by construction.
    declineRivals d i l = do
      case sourcePrivateInfos d i l of
        Right _ -> Left "lifecycle worker is claimed by the private-thunk lane"
        Left _ -> Right ()
      case analyzeLexicalThunkPlan d i of
        Right _ -> Left "lifecycle worker is claimed by the lexical-thunk lane"
        Left _ -> Right ()
      case deriveAlgebraicFunctionInfos d i l of
        Right _ -> Left "lifecycle worker is claimed by the algebraic lane"
        Left _ -> Right ()
    -- The minted method agrees with its own request row before it
    -- leaves this module: same binding, owner, label-derived name,
    -- hashes and FUNCTION1 int shape the decoder pins.
    agreeMethod row method wantOwner wantDoc wantSrc = do
      unless (fmBinding method == rbaIdent row)
        (Left "lifecycle method binding disagrees with its request row")
      unless (fmOwner method == wantOwner)
        (Left "lifecycle method owner disagrees with its request row")
      unless (fmName method == "b" ++ show (rbaLabel row))
        (Left "lifecycle method name disagrees with its request label")
      unless (fmDocHash method == wantDoc && fmSrcHash method == wantSrc)
        (Left "lifecycle method hashes disagree with the bound document")
      unless (rbaKind row == Function && rbaArity row == 1
        && rbaArgSpells row == ["int"] && rbaResultReps row == ["int"])
        (Left "lifecycle request row is not the FUNCTION1 int worker")

-- | Lower the entry method for one agreed lifecycle alternative:
-- re-derive levels and terminal from the validated document, agree
-- the claims, and mint the method. This is the envelope entry
-- point named by the Root-owned dispatch guard.
lowerLifecycleEntryMethods
  :: AstDoc -> String -> String -> String -> RefBodyAlt -> Either String [FinishedMethod]
lowerLifecycleEntryMethods doc owner docHash srcHash alt = do
  claim <- case bodyAltLifecycleClaim alt of
    Just found -> Right found
    Nothing -> Left "lifecycle lowering claimed a non-lifecycle alternative"
  (args, body) <- workerClosure doc (rbaIdent alt)
  formals <- case args of
    [formal]
      | map repSpelling (binderReps formal) == ["int"] -> Right [formal]
    _ -> Left "lifecycle worker formal is not the single int worker argument"
  (levels, terminal) <- classifyLifecycleChain body
  unless (map claimLevel levels == lcLevels claim)
    (Left "lifecycle document levels disagree with the request claim")
  unless (classifyLifecycleTerminal terminal == FingerprintJoinBlocked
    && lcTerminal claim == "fingerprint-join-blocked")
    (Left "lifecycle document terminal disagrees with the request claim")
  method <- lowerLifecycleEntry (LifecycleMethodInput (rbaIdent alt) owner
    (rbaLabel alt) docHash srcHash formals levels terminal)
  -- Every static call in the minted method is one of the eight
  -- admitted runtime triples: the mechanical replay admits exactly
  -- these, so anything else refuses here instead of reaching it.
  mapM_ agreeTriple (lifecycleMethodTriples method)
  Right [method]
  where
    claimLevel level = LifecycleLevel
      (clPrim level) (length (clArgs level)) (clResultReps level)
      (case clAlt level of AltSolo -> "solo"; AltUnit -> "unit"; AltDefault -> "default")
    agreeTriple triple =
      unless (triple `elem` lifecycleAdmittedTriples)
        (Left "lifecycle method names a static call outside the admitted eight")
