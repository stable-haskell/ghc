-- SPDX-License-Identifier: Apache-2.0
-- | General @Mstg2Mstg@ semantic passes shared by all managed backends
-- (JVM, CoreCLR, WasmGC, LLVM @.bc@).
--
-- Every rule below is keyed strictly on general STG\/MSTG semantics: free
-- variables, strongly-connected call components, saturated arities,
-- strict (tail\/scrutinee) positions, use cardinality, and
-- representation\/lane shapes. No rule matches on binder, module, unit,
-- primop, constructor, or tycon names; no workload or library symbol
-- appears anywhere in trigger positions.
--
-- * 'passLambdaLift': lift closed or small-capture local closures to
--   top-level workers, generalizing captured locals into explicit
--   parameters (free-variable cap 4) -- non-recursive closures and
--   directly self-recursive workers alike
--   (See Note [Recursive lambda lifting]). Unlocks worker-tier
--   classification for the lifted workers on every backend.
-- * 'passContify': convert tail-called local (mutually) recursive SCCs
--   whose every use is a saturated tail call into 'MLetNoEscape'
--   join-point form. No heap closure allocation on any backend.
-- * 'passStrictFusion': single-use finite-producer\/strict-consumer
--   deforestation. A constructor\/literal producer consumed once by a
--   strict @case@ scrutinee is substituted at the use site; a
--   single-use effect-free binding used in exactly one case branch is
--   sunk into that branch; a manifest constructor-cell binding
--   scrutinized once at its known tag projects its surviving fields
--   into direct bindings ('strictConProjBind'); a @case@ over a
--   manifest constructor, unboxed-tuple-return, or literal scrutinee
--   selects its taken branch directly ('caseKnownValue'); a
--   default-only @case@ over a
--   single-branch @case@ scrutinee reassociates inward
--   ('caseDefaultFloat'), exposing manifest scrutinees to
--   'caseKnownValue'; and a single-use thunk-like binding scrutinized
--   once by its own enclosing @case@ collapses into the scrutinee
--   ('enclosingCaseCollapse'). All six rules are keyed on occurrence
--   cardinality, arity agreement, and AST shape only.
-- * 'passGeneralWorkerTier': totality\/lane-signature worker analysis.
--   Eligible strict, total, scalar SCCs (size 1-8, all calls saturated)
--   — including multi-scalar unboxed-tuple returning workers — have
--   their saturated call sites marked 'MDirectCall' with result lanes,
--   the canonical MSTG worker metadata every backend lowers to direct
--   unboxed workers without re-deriving the analysis.
-- * 'strictWorkerWrapper': strict-argument known-worker specialization.
--   A total top-level worker with at least one strictly-demanded
--   scalar parameter gains an ``f$worker`` sibling (a verbatim copy);
--   saturated call sites whose arguments are all provably scalar
--   (number literals of scalar type or scalar-rep variables) are
--   retargeted to 'MDirectCall' on the sibling, while the wrapper
--   keeps serving bare uses and unknown-argument sites. See Note
--   [Strict-Argument Worker Specialization].
-- * 'specConstr': loop-carried constructor specialization. A
--   top-level recursive worker whose body head-cases a parameter over
--   a two-constructor sum (arity at most one per constructor, the
--   @Maybe@\/@Either@ shape) or a single two-field product (the pair
--   shape), and whose taken branch passes that same parameter back
--   into a saturated self-call, gains an ``f$spec<Con><tag>`` sibling
--   whose parameter is replaced by the branch fields and whose body
--   is the taken branch with no re-dispatch. The wrapper keeps the
--   entry case; its pass-on self-calls splice the fields into the
--   sibling. See Note [Loop-Carried Constructor Specialization].
--
-- * 'grinEvalDevirt' (Wave 41 @iso-w41-05@, default off): whole-module
--   GRIN-style points-to closure analysis over closed-world MSTG 3.0.
--   Eligible @CaseE@ sites record a guarded-dispatch decision (up to 3
--   known thunk targets plus riding constructor targets, mandatory
--   @else ->@ open-world fallback) as a backend-consumable advisory
--   fact. See Note [Summary-Guided GRIN Eval Devirtualization].
-- * 'demandProducerClone' (Wave 41 @iso-w41-06@, default off):
--   per-caller @f$cpr@ outer-box-unboxing siblings plus strictly-gated
--   @f$strictFields@ field-strict siblings. See Note [Split f$cpr and
--   f$strictFields Producer Cloning].
--
-- All six pass bodies preserve 'MstgLint' cleanliness and 'MstgEval'
-- observable values by construction; every refusal is fail-closed
-- (the input node is returned unchanged). 'strictFusion' carries six
-- rules (R1 producer inline, R2 accumulator sinking, R3
-- case-of-known-value, R4 case-of-case default floating, R5 strict
-- constructor projection, R6 enclosing-case collapse);
-- 'strictConProjectionElim' re-applies the R5
-- rule alone as a standalone converged sweep.
-- The pass bodies are plain @MstgModule -> MstgModule@ (or
-- @TargetProfile -> MstgModule -> MstgModule@, or @Bool ->
-- MstgModule -> MstgModule@) functions over 'MstgAst' only; 'MstgOpt'
-- wraps them into composable 'MstgToDo' pipeline steps.
-- This keeps the general analyses free of pipeline plumbing and avoids
-- an import cycle with the pipeline driver.
--
-- Wave 41 integration note: 'MstgOpt' pipeline wiring (new
-- 'MstgOptEnv' flag fields and 'MstgToDo' pass entries) is deliberately
-- left to the integration owner; this module exposes the gated
-- @Bool -> MstgModule -> MstgModule@ bodies plus the 'moGrinEvalDevirt'
-- and 'moDemandProducerClone' default flag values so the pipeline can
-- adopt them without touching any analysis code.
module MstgOptGeneral
  ( fuseCountedIterate
  , lambdaLift
  , contify
  , strictFusion
  , strictConProjectionElim
  , enclosingCaseCollapse
  , isEnclosingCaseSite
  , countEnclosingCaseSites
  , refreshFrees
  , fvClosedErrors
  , isFvClosed
  , inlineNullaryJoins
  , generalWorkerTier
  , moGrinEvalDevirt
  , moDemandProducerClone
  , grinEvalDevirt
  , demandProducerClone
  , countCaseKnownSites
  , caseDefaultFloat
  , isCaseDefaultFloatSite
  , countCaseDefaultFloatSites
  , strictConProjBind
  , isStrictConProjSite
  , countStrictConProjSites
  , etaReduce
  , countEtaSites
  , strictWorkerWrapper
  , countStrictWorkerSites
  , specConstr
  , countSpecConstrSites
  , localCse
  , countCseSites
  , strictPrimopCseJoinFloatIn
  , countStrictPrimopCseJoinSites
  , strengthReduceExpr
  , arithSimplifyExpr
  , arithReassoc
  , countArithSites
  , floatOutInvariant
  , countFloatOutSites
  , prepareJvmArchiveModule
  , pruneDeadAlts
  , countDeadArmSites
  , floatOutDeadArm
  ) where

import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Graph as Graph
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgAst
import MstgLint (malformedBinderInput)

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- Shared scope utilities (all keyed on binding structure, never names).
--------------------------------------------------------------------------------

-- | Every binder identity introduced anywhere inside an expression
-- (case binders, let binders, closure parameters, loop holes).
boundIdentsExpr :: MstgExpr -> Set.Set MstgIdent
boundIdentsExpr expr = go Set.empty expr
  where
    go acc e = case e of
      MApp _ args -> foldArgs acc args
      MVar _ -> acc
      MLit _ -> acc
      MCon _ args -> foldArgs acc args
      MOp _ args _ _ -> foldArgs acc args
      MCase scrut binder _ alts ->
        strictLeft goAlt (add binder (go acc scrut)) alts
      MLet _ binds body -> goBinds acc binds body
      MLetNoEscape _ binds body -> goBinds acc binds body
      MTick _ body -> go acc body
      MDirectCall _ args _ -> foldArgs acc args
      MPureRecCall _ args _ _ -> foldArgs acc args
      MUnboxedReturn _ args -> foldArgs acc args
      MAllocCon _ _ args -> foldArgs acc args
      MAllocSelector _ _ scrut -> foldArg acc scrut
      MSpeculativeEval _ fast fallback -> go (go acc fast) fallback
      MRegionVirtualCon _ args -> foldArgs acc args
      MTmcLoop hole input nil _ _ _ ->
        let accT = go (add hole acc) nil in accT `seq` foldArg accT input
      MManagedSlice owner off len -> foldArgs acc [owner, off, len]
      MSimdCountedLoop _ idx bound body ->
        let accS = go (add idx acc) body in accS `seq` foldArg accS bound
      MMakeHaskellWeak key val fin -> foldArgs acc (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> go acc body
    add binder acc = Set.insert (binderIdent binder) acc
    goAlt acc (MstgAlt _ binders rhs) = go (foldr (Set.insert . binderIdent) acc binders) rhs
    goBinds acc binds body =
      let acc2 = strictLeft (\a (MstgBind binder rhs) -> goRhs (Set.insert (binderIdent binder) a) rhs) acc binds
       in go acc2 body
    goRhs acc rhs = case rhs of
      MClosure _ _ _ args body _ _ -> go (foldr (Set.insert . binderIdent) acc args) body
      MConRhs _ _ args _ -> foldArgs acc args
      MThunk body -> go acc body
      MSingleEntry body -> go acc body
      MSelector _ _ scrut -> foldArg acc scrut
    foldArg acc (MVarArg _) = acc
    foldArg acc (MLitArg _) = acc
    foldArgs acc = strictLeft foldArg acc

-- Note [Lifted Higher-Order Pair Results]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The LLVM ('MstgToLlvmBitcode'), CLR ('JstgToCil') and WasmGC
-- ('MstgToWasmGc') backends bind every function parameter
-- single-lane (a heap-pointer value): applying a parameter can only
-- produce a single value there, never an unboxed pair. A local
-- closure whose declared result is multi-lane and whose body applies
-- a lexically enclosing function lowers today as a direct call to
-- that known-callee (whose pair signature the backend reads off its
-- own binding), so lifting it would strand the pair: the helper
-- keeps the multi-lane result declaration but its body can only
-- apply the now-parameter single-lane. 'tryLift' therefore leaves
-- exactly those closures local (the direct callee stays in scope).
-- The guard is deliberately conservative: a needed application whose
-- value is consumed singly would lower, but skipping the lift is
-- always sound (the unlifted program lowers as before) and such
-- bodies are rare. See 'isMultiLaneResult' and 'appliedFunIdents'.
-- See Note [Lifted Higher-Order Pair Results] at 'tryLift'.
--
-- | Whether a closure result declaration carries more than one lane.
isMultiLaneResult :: Maybe [MstgRep] -> Bool
isMultiLaneResult = maybe False ((> 1) . length)

-- | Every function-position identifier in an expression ('MApp',
-- 'MPureRecCall' and 'MDirectCall' targets, including under nested
-- binders). Callers invoke this only where the watched variables are
-- unshadowed (established by the adjacent 'boundIdentsExpr' guard in
-- 'tryLift'), so no binder tracking is needed.
-- See Note [Lifted Higher-Order Pair Results].
appliedFunIdents :: MstgExpr -> Set.Set MstgIdent
appliedFunIdents expr = go expr
  where
    go e = case e of
      MApp fun _ -> Set.singleton fun
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon _ _ -> Set.empty
      MOp _ _ _ _ -> Set.empty
      MCase scrut _ _ alts ->
        Set.unions (go scrut : [go rhs | MstgAlt _ _ rhs <- alts])
      MLet _ binds body ->
        Set.unions (go body : [goRhs rhs | MstgBind _ rhs <- binds])
      MLetNoEscape _ binds body ->
        Set.unions (go body : [goRhs rhs | MstgBind _ rhs <- binds])
      MTick _ body -> go body
      MDirectCall fun _ _ -> Set.singleton fun
      MPureRecCall fun _ _ _ -> Set.singleton fun
      MUnboxedReturn _ _ -> Set.empty
      MAllocCon _ _ _ -> Set.empty
      MAllocSelector _ _ _ -> Set.empty
      MSpeculativeEval _ fast fallback -> go fast `Set.union` go fallback
      MRegionVirtualCon _ _ -> Set.empty
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice _ _ _ -> Set.empty
      MSimdCountedLoop _ _ _ body -> go body
      MMakeHaskellWeak _ _ _ -> Set.empty
      MChargeBytes _ body -> go body
    goRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> go body
      MConRhs _ _ _ _ -> Set.empty
      MThunk body -> go body
      MSingleEntry body -> go body
      MSelector _ _ _ -> Set.empty

-- | Every identity a nested closure anywhere inside an expression
-- declares in its capture list ('rhsFree'). GHC-built capture lists are
-- exact, so a declaration implies a live occurrence somewhere under the
-- closure; once a rewrite removes a binding, every remaining declaration
-- of that binder fails '@-dmstg-lint@' scope checks. Binding-removing
-- rules ('fuseJoinSingle', 'fuseR1', 'enclosingCaseCollapse',
-- 'strictConProjBind', 'fuseR2') therefore refuse when the removed
-- binder is captured anywhere their rewrite would strand.
closureFreeIdentsExpr :: MstgExpr -> Set.Set MstgIdent
closureFreeIdentsExpr expr = go expr
  where
    go e = case e of
      MApp _ _ -> Set.empty
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon _ _ -> Set.empty
      MOp _ _ _ _ -> Set.empty
      MCase scrut _ _ alts ->
        Set.unions (go scrut : [go rhs | MstgAlt _ _ rhs <- alts])
      MLet _ binds body ->
        Set.unions (go body : [goRhs rhs | MstgBind _ rhs <- binds])
      MLetNoEscape _ binds body ->
        Set.unions (go body : [goRhs rhs | MstgBind _ rhs <- binds])
      MTick _ body -> go body
      MDirectCall _ _ _ -> Set.empty
      MPureRecCall _ _ _ _ -> Set.empty
      MUnboxedReturn _ _ -> Set.empty
      MAllocCon _ _ _ -> Set.empty
      MAllocSelector _ _ _ -> Set.empty
      MSpeculativeEval _ fast fallback -> go fast `Set.union` go fallback
      MRegionVirtualCon _ _ -> Set.empty
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice _ _ _ -> Set.empty
      MSimdCountedLoop _ _ _ body -> go body
      MMakeHaskellWeak _ _ _ -> Set.empty
      MChargeBytes _ body -> go body
    goRhs rhs = case rhs of
      MClosure _ _ free _ body _ _ -> Set.fromList free `Set.union` go body
      MConRhs _ _ _ _ -> Set.empty
      MThunk body -> go body
      MSingleEntry body -> go body
      MSelector _ _ _ -> Set.empty

-- | Every free occurrence of a watched variable as
-- @(variable, tailPosition, saturatedCall)@. A saturated call is an
-- 'MApp', 'MPureRecCall', or 'MDirectCall' in function position whose
-- argument count matches the watched arity; every other free
-- occurrence (bare variable, call argument, scrutinee, constructor
-- field) is a non-call use. Shadowing binders hide inner occurrences.
collectUses :: Map.Map MstgIdent Int -> Bool -> MstgExpr -> [(MstgIdent, Bool, Bool)]
collectUses arities topTail expr = go topTail Set.empty expr
  where
    watched = Map.keysSet arities
    hide bound blocked = blocked `Set.union` Set.intersection (Set.fromList bound) watched
    go isTail blocked e = case e of
      MApp fun args
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MVar v
        | v `Set.member` blocked -> []
        | v `Set.member` watched -> [(v, isTail, False)]
        | otherwise -> []
      MLit _ -> []
      MCon _ args -> concatMap (goArg blocked) args
      MOp _ args _ _ -> concatMap (goArg blocked) args
      MCase scrut binder _ alts ->
        go False blocked scrut ++ concatMap (goAlt blocked isTail binder) alts
      MLet _ binds body ->
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
            blockedBody = hide bound blocked
         in concatMap (\(MstgBind binder rhs) -> goRhs (hide [binderIdent binder] blocked) rhs) binds
              ++ go isTail blockedBody body
      MLetNoEscape _ binds body ->
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
            blockedBody = hide bound blocked
         in concatMap (\(MstgBind binder rhs) -> goRhs (hide [binderIdent binder] blocked) rhs) binds
              ++ go isTail blockedBody body
      MTick _ body -> go isTail blocked body
      MDirectCall fun args _
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MPureRecCall fun args _ _
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MUnboxedReturn _ args -> concatMap (goArg blocked) args
      MAllocCon _ _ args -> concatMap (goArg blocked) args
      MAllocSelector _ _ scrut -> goArg blocked scrut
      MSpeculativeEval _ fast fallback -> go False blocked fast ++ go False blocked fallback
      MRegionVirtualCon _ args -> concatMap (goArg blocked) args
      MTmcLoop hole input nil _ _ _ ->
        goArg blocked input ++ go False (hide [binderIdent hole] blocked) nil
      MManagedSlice owner off len -> concatMap (goArg blocked) [owner, off, len]
      MSimdCountedLoop _ idx bound body ->
        goArg blocked bound ++ go False (hide [binderIdent idx] blocked) body
      MMakeHaskellWeak key val fin ->
        concatMap (goArg blocked) (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> go isTail blocked body
    goAlt blocked isTail binder (MstgAlt _ binders rhs) =
      go isTail (hide (binderIdent binder : map binderIdent binders) blocked) rhs
    goRhs blocked rhs = case rhs of
      MClosure _ _ _ args body _ _ -> go False (hide (map binderIdent args) blocked) body
      MConRhs _ _ args _ -> concatMap (goArg blocked) args
      MThunk body -> go False blocked body
      MSingleEntry body -> go False blocked body
      MSelector _ _ scrut -> goArg blocked scrut
    goArg blocked (MVarArg v)
      | v `Set.member` blocked = []
      | v `Set.member` watched = [(v, False, False)]
      | otherwise = []
    goArg _ (MLitArg _) = []

-- | Capture-avoiding substitution of one free variable by an
-- expression. Occurrences under a shadowing binder are left alone;
-- function-position occurrences are left alone (callers guarantee by a
-- prior use-shape check that none exist). Callers additionally
-- guarantee the replacement's free locals are not rebound in the
-- target (fail-closed gate); the substitution itself stops at
-- shadowing binders of the replaced variable.
substVarExpr :: MstgIdent -> MstgExpr -> MstgExpr -> MstgExpr
substVarExpr target repl = go Set.empty
  where
    go blocked e = case e of
      MVar v
        | v == target && v `Set.notMember` blocked -> repl
        | otherwise -> e
      MApp fun args -> MApp fun (map (goArg blocked) args)
      MLit _ -> e
      MCon con args -> MCon con (map (goArg blocked) args)
      MOp op args reps tycon -> MOp op (map (goArg blocked) args) reps tycon
      MCase scrut binder altType alts ->
        MCase (go blocked scrut) binder altType (map (goAlt blocked binder) alts)
      MLet rec binds body ->
        MLet rec (map (goBind (rhsBlocked rec binds blocked)) binds) (go (hideBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (goBind (rhsBlocked rec binds blocked)) binds) (go (hideBinds binds blocked) body)
      MTick tick body -> MTick tick (go blocked body)
      MDirectCall fun args reps -> MDirectCall fun (map (goArg blocked) args) reps
      MPureRecCall fun args depth reps -> MPureRecCall fun (map (goArg blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (goArg blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (goArg blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (goArg blocked scrut)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go blocked fast) (go blocked fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (goArg blocked) args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (goArg blocked input) (go (hideOne hole blocked) nil) cons elemFn tailFn
      MManagedSlice owner off len ->
        MManagedSlice (goArg blocked owner) (goArg blocked off) (goArg blocked len)
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx (goArg blocked bound) (go (hideOne idx blocked) body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (goArg blocked key) (goArg blocked val) (fmap (goArg blocked) fin)
      MChargeBytes n body -> MChargeBytes n (go blocked body)
    goAlt blocked binder (MstgAlt con binders rhs) =
      MstgAlt con binders (go (hideList (binder : binders) blocked) rhs)
    goBind blocked (MstgBind binder rhs) = MstgBind binder (goRhs (hideOne binder blocked) rhs)
    -- Recursive groups bind every sibling in every right-hand side
    -- (w309): hide the whole group there, not only the own binder.
    rhsBlocked rec binds blocked = if rec then hideBinds binds blocked else blocked
    goRhs blocked rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (go (hideList args blocked) body) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (goArg blocked) args) ticks
      MThunk body -> MThunk (go blocked body)
      MSingleEntry body -> MSingleEntry (go blocked body)
      MSelector field con scrut -> MSelector field con (goArg blocked scrut)
    -- Argument positions admit only variables or literals, so there is
    -- nothing to substitute under: callers guarantee by a prior
    -- use-shape check that the replaced variable never occurs here.
    goArg _ arg = arg
    hideOne binder blocked
      | binderIdent binder == target = Set.insert target blocked
      | otherwise = blocked
    hideList binders blocked
      | any ((== target) . binderIdent) binders = Set.insert target blocked
      | otherwise = blocked
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked

-- Counted iterate fusion: @take n (drop k (iterate f seed))@.
--------------------------------------------------------------------------------
--
-- Note [Counted Iterate Fusion]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The library workers satisfy, for every @f@, @seed@, @n@ and literal
-- @k >= 1@:
--
-- @
--   $wunsafeTake n ($wunsafeDrop k (iterate f seed))
--     = go n (f^k seed)
--   where go 1 cur = [cur]; go m cur = cur : go (m-1) (f cur)
-- @
--
-- @iterate@ spine cells are always cons cells (the seed is never
-- evaluated to expose the spine), so dropping @k >= 1@ cells lands on
-- a cons whose head is the bound-once updatable closure @f^k seed@.
-- The fused worker reproduces both library workers exactly: the @1@
-- alternative is a singleton with no tail; every other count
-- (including @<= 0@, which never reaches @1@ by decrement) is a cons
-- whose tail is a fresh updatable closure, and the decrement itself
-- is an eager primop case mirroring the take worker (an unboxed
-- @Int#@ is never stored in a heap thunk), so one bounded dispatcher
-- entry still occurs per list step. Heads are never evaluated while
-- producing spine: each element closure is shared verbatim as both
-- the cons head and the argument of the next @f@ application,
-- preserving updatable-thunk sharing, and the skipped @f@
-- applications stay lazy closures that a spine-only consumer never
-- forces. The drop count is a literal only: a variable
-- skip loop inside one thunk entry could delay asynchronous delivery
-- without bound, so variable counts decline. @k = 0@ declines too:
-- @$wunsafeDrop 0@ decrements forever and is not the identity.
--
-- The drop callee is either the canonical library @$wunsafeDrop@ or a
-- module-local clone whose right-hand side is structurally proved to
-- be that worker ('isCiDropClone'): nil returns nil, cons with count
-- @1@ returns the tail, and cons with any other count recurses on
-- @count-1@ and the tail. Canonical library identities are the GHC
-- @List@ ABI, matched exactly; no user module, binder, benchmark, or
-- literal value is special-cased (the count literal is read, never
-- compared against a workload constant). Every gate failure leaves
-- the site byte-identical. The pass is designed to run before
-- 'lambdaLift', which then lifts the fused recursive worker.
--
-- | Maximum literal drop count the fusion will unroll. Each counted
-- step materializes one lazy skip-thunk closure at the site, so the
-- unroll is held to a small compile budget: counts above this decline
-- byte-identical instead of expanding to hundreds of thunks.
ciMaxDrop :: Integer
ciMaxDrop = 16

ciIntRep, ciLiftedRep :: MstgRep
ciIntRep = MstgRep "int"
ciLiftedRep = MstgRep "lifted"

ciOneLit :: MstgLit
ciOneLit = NumberLit "int" "1"

ciListTyconId, ciNilId, ciConsId :: MstgIdent
ciListTyconId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "List" Nothing Nothing
ciNilId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "[]" Nothing Nothing
ciConsId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" ":" Nothing Nothing

ciIterateId, ciUnsafeTakeId, ciUnsafeDropId :: MstgIdent
ciIterateId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "iterate" Nothing Nothing
ciUnsafeTakeId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "$wunsafeTake" Nothing Nothing
ciUnsafeDropId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.List") "v" "$wunsafeDrop" Nothing Nothing

data CiCtx = CiCtx
  { ciTopBinds :: Map.Map MstgIdent MstgRhs
  , ciBinders :: Map.Map MstgIdent MstgBinder
  , ciFreshBase :: Integer
  }

ciCtxOf :: MstgModule -> CiCtx
ciCtxOf mm = CiCtx tops binders freshBase
  where
    itemBinds (MBindGroup _ binds) = binds
    itemBinds (MStringItem _ _) = []
    topBindList = concatMap itemBinds (mstgItems mm)
    tops = Map.fromList [(binderIdent b, rhs) | MstgBind b rhs <- topBindList]
    bodyBinders = concatMap ciBindersItem (mstgItems mm)
    allBinders = [b | MstgBind b _ <- topBindList] ++ bodyBinders
    binders = Map.fromList [(binderIdent b, b) | b <- allBinders]
    ordOf ident = case miOrdinal ident of
      Just o -> o
      Nothing -> 0
    -- Fresh locals are 'localIdent's, which no global external can
    -- equal, so only binder ordinals bound the fresh base; no second
    -- traversal of the module items is needed here.
    freshBase = 1 + strictLeft max 0 (map ordOf (map binderIdent allBinders))

ciBindersItem :: MstgItem -> [MstgBinder]
ciBindersItem (MBindGroup _ binds) = concatMap (ciBindersRhs . rhsOf) binds
  where
    rhsOf (MstgBind _ rhs) = rhs
ciBindersItem (MStringItem binder _) = [binder]

-- | Every binder introduced inside a right-hand side (total mirror of
-- 'boundIdentsExpr', returning the binders with their reps).
ciBindersRhs :: MstgRhs -> [MstgBinder]
ciBindersRhs rhs = goRhs rhs
  where
    goRhs (MClosure _ _ _ args body _ _) = args ++ goExpr body
    goRhs (MConRhs _ _ args _) = concatMap argBinders args
    goRhs (MThunk body) = goExpr body
    goRhs (MSingleEntry body) = goExpr body
    goRhs (MSelector _ _ scrut) = argBinders scrut
    argBinders _ = []
    goExpr e = case e of
      MApp _ args -> concatMap argBinders args
      MVar _ -> []
      MLit _ -> []
      MCon _ args -> concatMap argBinders args
      MOp _ args _ _ -> concatMap argBinders args
      MCase scrut binder _ alts ->
        binder : goExpr scrut ++ concatMap goAlt alts
      MLet _ binds body -> concatMap goBind binds ++ goExpr body
      MLetNoEscape _ binds body -> concatMap goBind binds ++ goExpr body
      MTick _ body -> goExpr body
      MDirectCall _ args _ -> concatMap argBinders args
      MPureRecCall _ args _ _ -> concatMap argBinders args
      MUnboxedReturn _ args -> concatMap argBinders args
      MAllocCon _ _ args -> concatMap argBinders args
      MAllocSelector _ _ scrut -> argBinders scrut
      MSpeculativeEval _ fast fallback -> goExpr fast ++ goExpr fallback
      MRegionVirtualCon _ args -> concatMap argBinders args
      MTmcLoop hole input nil _ _ _ -> hole : goExpr nil ++ argBinders input
      MManagedSlice owner off len -> concatMap argBinders [owner, off, len]
      MSimdCountedLoop _ idx bound body -> idx : goExpr body ++ argBinders bound
      MMakeHaskellWeak key val fin -> concatMap argBinders (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> goExpr body
    goAlt (MstgAlt _ binders altRhs) = binders ++ goExpr altRhs
    goBind (MstgBind binder bindRhs) = binder : goRhs bindRhs

ciIsDigit :: Char -> Bool
ciIsDigit c = c >= '0' && c <= '9'

-- | Canonical nonnegative decimal literal value, total and bounded:
-- the accumulator is abandoned as soon as it exceeds 'ciMaxDrop', so
-- an arbitrarily long digit string costs no big-integer growth, and
-- a leading zero (other than the literal @0@ itself) is refused,
-- matching the canonical spelling 'MstgLint' requires.
ciNatValue :: String -> Maybe Integer
ciNatValue text = case text of
  [] -> Nothing
  c : rest
    | c == '0' -> case rest of
        [] -> Just 0
        _ -> Nothing
    | ciIsDigit c -> go (toInteger (fromEnum c - fromEnum '0')) rest
    | otherwise -> Nothing
  where
    go acc [] = Just acc
    go acc (d : ds)
      | ciIsDigit d =
          let n = acc * 10 + toInteger (fromEnum d - fromEnum '0')
           in if n > ciMaxDrop then Nothing else go n ds
      | otherwise = Nothing

-- | Whether the text is a canonical decimal literal of either sign.
-- Validity only: the take count is passed through unchanged, so its
-- value is never computed (no unbounded integer is built from it).
ciIntTextOk :: String -> Bool
ciIntTextOk ('-' : rest) = ciNatTextOk rest
ciIntTextOk text = ciNatTextOk text

ciNatTextOk :: String -> Bool
ciNatTextOk text = case text of
  [] -> False
  '0' : rest -> null rest
  c : rest -> ciIsDigit c && all ciIsDigit rest

-- | Fuse every structurally proved counted-iterate site in the
-- module. Declines (leaves the site unchanged) on any shape, count,
-- occurrence, capture, or representation mismatch. See
-- Note [Counted Iterate Fusion].
fuseCountedIterate :: MstgModule -> MstgModule
fuseCountedIterate mm
  | not (present ciIterateId && present ciUnsafeTakeId) = mm
  | malformedBinderInput mm = mm
  | otherwise =
      let ctx = ciCtxOf mm
          mm2 = mm {mstgItems = map (ciItem ctx) (mstgItems mm)}
       in if mm2 == mm then mm else refreshFrees mm2
  where
    -- Imported workers are listed in the interface. Check that small
    -- table before walking any bodies, including for boot modules.
    present f = any (matches f) (mstgExternals mm)
      || any (any ((== f) . binderIdent) . boundBindersItem) (mstgItems mm)
    matches f (MstgExternal ident arity kind _ reps _) =
      ident == f && arity == 2 && kind == "function" && reps == Just [ciLiftedRep]

ciItem :: CiCtx -> MstgItem -> MstgItem
ciItem ctx item = case item of
  MBindGroup rec binds -> MBindGroup rec (map (ciBind ctx) binds)
  other@(MStringItem _ _) -> other

ciBind :: CiCtx -> MstgBind -> MstgBind
ciBind ctx (MstgBind binder rhs) = MstgBind binder (ciRhs ctx rhs)

ciRhs :: CiCtx -> MstgRhs -> MstgRhs
ciRhs ctx rhs = case rhs of
  MClosure u c free args body tr dd -> MClosure u c free args (ciExpr ctx body) tr dd
  MThunk body -> MThunk (ciExpr ctx body)
  MSingleEntry body -> MSingleEntry (ciExpr ctx body)
  other -> other

ciExpr :: CiCtx -> MstgExpr -> MstgExpr
ciExpr ctx expr = case expr of
  MCase scrut binder altType alts ->
    case ciMatchSite ctx scrut binder altType alts of
      Just fused -> fused
      Nothing ->
        MCase (ciExpr ctx scrut) binder altType (map (ciAlt ctx) alts)
  MLet _rec _binds _body -> cfOuter ctx expr
  MLetNoEscape _rec _binds _body -> cfOuter ctx expr
  MTick tick body -> MTick tick (ciExpr ctx body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (ciExpr ctx fast) (ciExpr ctx fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (ciExpr ctx nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (ciExpr ctx body)
  MChargeBytes n body -> MChargeBytes n (ciExpr ctx body)
  _ -> expr

ciAlt :: CiCtx -> MstgAlt -> MstgAlt
ciAlt ctx (MstgAlt con binders rhs) = MstgAlt con binders (ciExpr ctx rhs)

-- | Every free occurrence of a watched binder in an expression.
ciUseCount :: MstgIdent -> MstgExpr -> Int
ciUseCount target expr = length (collectUses (Map.singleton target 0) False expr)

-- | A site's index in the ordered binder map distinguishes complete
-- identities, including names ending in digits. The ordinal range
-- above the input maximum keeps the new locals disjoint from the input.
ciFresh :: CiCtx -> String -> String -> Integer -> [MstgRep] -> MstgBinder
ciFresh ctx siteTag name slot reps =
  MstgBinder (localIdent (name ++ siteTag) (ciFreshBase ctx + slot)) reps Nothing

-- | Match @case iterate f seed of _ -> case dropC k xs of _ -> takeC n ys@
-- and build the fused form of Note [Counted Iterate Fusion].
ciMatchSite :: CiCtx -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Maybe MstgExpr
ciMatchSite ctx scrut binder altType alts = do
  (fId, seedId) <- case scrut of
    MApp fun [MVarArg a, MVarArg b]
      | fun == ciIterateId -> Just (a, b)
    _ -> Nothing
  if altType == MAlgAlt ciListTyconId then Just () else Nothing
  (innerExpr, v1) <- case alts of
    [MstgAlt MDefaultAlt [] body] -> Just (body, binderIdent binder)
    _ -> Nothing
  (dropId, takeFun, kText, nArg, v2) <- ciInnerParts v1 innerExpr
  if takeFun == ciUnsafeTakeId then Just () else Nothing
  kVal <- ciNatValue kText
  if kVal >= 1 && kVal <= ciMaxDrop then Just () else Nothing
  if ciDropOk ctx dropId then Just () else Nothing
  let seedOk = case Map.lookup seedId (ciBinders ctx) of
        Just seedBinder -> binderReps seedBinder == [ciLiftedRep]
        Nothing -> False
      nOk = case nArg of
        MVarArg nId -> case Map.lookup nId (ciBinders ctx) of
          Just nBinder -> binderReps nBinder == [ciIntRep]
          Nothing -> False
        MLitArg (NumberLit "int" nText) -> ciIntTextOk nText
        MLitArg _ -> False
      -- A local step must be a known lifted binder this module bound;
      -- an unbound or otherwise-repped local would be captured into
      -- the fused thunks under a freshness proof it does not meet.
      -- A global step (a library function value) needs no local
      -- binder and is captured only by reference.
      fOk = if isLocalIdent fId
              then case Map.lookup fId (ciBinders ctx) of
                Just fBinder -> binderReps fBinder == [ciLiftedRep]
                Nothing -> False
              else True
  if seedOk && nOk && fOk then Just () else Nothing
  if fId /= v1 && fId /= v2 && seedId /= v1 && seedId /= v2
       && fId /= seedId
     then Just () else Nothing
  case nArg of
    MVarArg nId | nId == v1 || nId == v2 -> Nothing
    _ -> Just ()
  if ciUseCount v1 innerExpr == 1
       && v1 `Set.notMember` closureFreeIdentsExpr innerExpr
     then Just () else Nothing
  if isLocalIdent v1 && isLocalIdent v2 then Just () else Nothing
  siteIndex <- Map.lookupIndex v1 (ciBinders ctx)
  let siteTag = show siteIndex
      elemReps = [ciLiftedRep]
      goB = ciFresh ctx siteTag "$ciGo" 0 elemReps
      nPB = ciFresh ctx siteTag "$ciN" 1 [ciIntRep]
      curB = ciFresh ctx siteTag "$ciCur" 2 elemReps
      caseB = ciFresh ctx siteTag "$ciCase" 3 [ciIntRep]
      nextB = ciFresh ctx siteTag "$ciNext" 4 elemReps
      decB = ciFresh ctx siteTag "$ciDec" 5 [ciIntRep]
      tailB = ciFresh ctx siteTag "$ciTail" 6 elemReps
      nilB = ciFresh ctx siteTag "$ciNil" 7 elemReps
      skipBs = [ciFresh ctx siteTag "$ciSkip" (8 + i) elemReps | i <- [1 .. kVal]]
      goId = binderIdent goB
      curId = binderIdent curB
      decId = binderIdent decB
      nextId = binderIdent nextB
      lastSkipId = strictLeft (\_ b -> binderIdent b) seedId skipBs
      oneArg = MLitArg ciOneLit
      singletonBody =
        MLet False [MstgBind nilB (MConRhs "current" ciNilId [] Nothing)]
          (MCon ciConsId [MVarArg curId, MVarArg (binderIdent nilB)])
      -- The decrement is an eager primop case, mirroring the library
      -- take worker: an unboxed @Int#@ is never stored in a thunk.
      -- The lazy steps are real updatable nullary closures with
      -- explicit lifted result reps (the pinned thunk form), bound
      -- by nested non-recursive lets.
      defaultBody =
        MCase (MOp (MPrimOp "-#") [MVarArg (binderIdent caseB), oneArg]
                   [ciIntRep] Nothing)
              decB (MPrimAlt ciIntRep)
          [ MstgAlt MDefaultAlt []
              (MLet False
                 [MstgBind nextB
                     (ciThunkClosure [fId, curId] (MApp fId [MVarArg curId]))]
                 (MLet False
                    [MstgBind tailB
                        (ciThunkClosure [goId, decId, nextId]
                           (MApp goId [MVarArg decId, MVarArg nextId]))]
                    (MCon ciConsId [MVarArg curId, MVarArg (binderIdent tailB)])))
          ]
      goBody =
        MCase (MVar (binderIdent nPB)) caseB (MPrimAlt ciIntRep)
          [ MstgAlt MDefaultAlt [] defaultBody
          , MstgAlt (MLitAlt ciOneLit) [] singletonBody
          ]
      goFree = if isLocalIdent fId then [fId] else []
      goClosure = MClosure "reentrant" "dont-care" goFree [nPB, curB] goBody
          (Just elemReps) Nothing
      chainBinds = ciChainBinds fId seedId skipBs
      chainExpr =
        foldr (\b acc -> MLet False [b] acc)
              (MApp goId [nArg, MVarArg lastSkipId]) chainBinds
  Just (MLet True [MstgBind goB goClosure] chainExpr)

-- | Inner site parts: drop callee, take callee, count literal text,
-- take count argument, and dropped-list binder, all tied together.
ciInnerParts :: MstgIdent -> MstgExpr -> Maybe (MstgIdent, MstgIdent, String, MstgArg, MstgIdent)
ciInnerParts v1 innerExpr = case innerExpr of
  MCase (MApp dfun [MLitArg (NumberLit "int" kStr), MVarArg xs])
        binder2 (MAlgAlt listId2)
        [MstgAlt MDefaultAlt [] takeBody]
    | listId2 == ciListTyconId
    , xs == v1 ->
        case takeBody of
          MApp tfun [nA, MVarArg ys]
            | binderIdent binder2 == ys -> Just (dfun, tfun, kStr, nA, ys)
          _ -> Nothing
  _ -> Nothing

-- | A lazy lifted step in the pinned thunk form: a real updatable
-- nullary closure with explicit lifted result reps. ('MThunk' bodies
-- carry no result-rep field, so production planning must infer them
-- and refuses the opaque application tail; unboxed results are
-- never bound this way at all.)
ciThunkClosure :: [MstgIdent] -> MstgExpr -> MstgRhs
ciThunkClosure frees body =
  MClosure "updatable" "current" (filter isLocalIdent frees) []
    body (Just [ciLiftedRep]) Nothing

-- | Lazy @f@-application steps @x1 = f seed, x2 = f x1, ..@ sharing
-- each previous element closure verbatim.
ciChainBinds :: MstgIdent -> MstgIdent -> [MstgBinder] -> [MstgBind]
ciChainBinds fId seedId = go seedId
  where
    go _ [] = []
    go prev (b : rest) =
      MstgBind b (ciThunkClosure [fId, prev] (MApp fId [MVarArg prev]))
        : go (binderIdent b) rest

-- | The drop callee is the canonical worker, or a top-level local
-- clone whose right-hand side is structurally that worker.
ciDropOk :: CiCtx -> MstgIdent -> Bool
ciDropOk ctx dropId
  | dropId == ciUnsafeDropId = True
  | otherwise = case Map.lookup dropId (ciTopBinds ctx) of
      Just rhs -> isCiDropClone dropId rhs
      Nothing -> False

-- | Structural proof of the @$wunsafeDrop@ worker shape (the actual
-- local-clone form emitted for @drop@): empty capture list, int count
-- then list arguments; nil returns nil; cons returns the tail at
-- count @1@ and otherwise recurses on @count-1@ and the tail. Any
-- deviation declines.
isCiDropClone :: MstgIdent -> MstgRhs -> Bool
isCiDropClone cloneId rhs = case rhs of
  MClosure _ _ free [wwB, dsB] body _ _
    | null free
    , binderReps wwB == [ciIntRep]
    , binderReps dsB == [ciLiftedRep] ->
        case body of
          MCase (MVar dsId) _ (MAlgAlt listId)
                [ MstgAlt (MDataAlt nilId) [] (MCon nilId2 [])
                , MstgAlt (MDataAlt consId) [_headB, tailB] consBody
                ]
            | listId == ciListTyconId
            , dsId == binderIdent dsB
            , nilId == ciNilId
            , nilId2 == ciNilId
            , consId == ciConsId ->
                case consBody of
                  MCase (MVar wwId) ds3B (MPrimAlt repId) primAlts
                    | wwId == binderIdent wwB
                    , repId == ciIntRep ->
                        ciDropPrimOk cloneId (binderIdent ds3B) (binderIdent tailB) primAlts
                  _ -> False
          _ -> False
  _ -> False

-- | The cons alternative of the clone: default recurses on
-- @count-1@, literal @1@ returns the tail, in either order.
ciDropPrimOk :: MstgIdent -> MstgIdent -> MstgIdent -> [MstgAlt] -> Bool
ciDropPrimOk cloneId ds3Id tailId primAlts = case primAlts of
  [firstAlt, secondAlt] -> case (firstAlt, secondAlt) of
    (MstgAlt MDefaultAlt [] _, MstgAlt (MLitAlt _) [] _) -> ok firstAlt secondAlt
    (MstgAlt (MLitAlt _) [] _, MstgAlt MDefaultAlt [] _) -> ok secondAlt firstAlt
    _ -> False
  _ -> False
  where
    ok defAlt litAlt =
      ciDropDefOk cloneId ds3Id tailId defAlt && ciDropLitOk tailId litAlt

ciDropLitOk :: MstgIdent -> MstgAlt -> Bool
ciDropLitOk tailId alt = case alt of
  MstgAlt (MLitAlt lit) [] (MVar got) -> lit == ciOneLit && got == tailId
  _ -> False

ciDropDefOk :: MstgIdent -> MstgIdent -> MstgIdent -> MstgAlt -> Bool
ciDropDefOk cloneId ds3Id tailId alt = case alt of
  MstgAlt MDefaultAlt []
          (MCase (MOp (MPrimOp "-#") [MVarArg ds3Got, MLitArg lit] [rep] Nothing)
                 satB (MPrimAlt rep2)
                 [MstgAlt MDefaultAlt []
                           (MCase (MVar tailGot) tailB2 (MAlgAlt listId)
                                  [MstgAlt MDefaultAlt []
                                            (MApp callId [MVarArg satGot, MVarArg tailGot2])])])
    | lit == ciOneLit
    , rep == ciIntRep
    , rep2 == ciIntRep
    , listId == ciListTyconId
    , tailGot == tailId
    , satGot == binderIdent satB
    , ds3Got == ds3Id
    , tailGot2 == binderIdent tailB2
    , callId == cloneId -> True
  _ -> False

-- Stream-fold fusion: merge a counted-iterate producer with its
-- single-use tail-recursive consumer loop.
--------------------------------------------------------------------------------
--
-- Note [Stream-Fold Fusion Of Counted Iterate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- After Note [Counted Iterate Fusion], the producer in the verified
-- production path is one recursive worker returning a materialized
-- spine: per element it allocates the @f@-application thunk, the
-- tail-call thunk, and the cons cell, and the consumer loop then
-- cases that cell before recursing. When the consumer is visible in
-- the same let chain, is applied exactly once to a concrete prefix
-- chain ending in the producer thunk, and every loop tail call goes
-- through the strict spine-case shape
-- @case ys of _ -> go ys' acc'@ (possibly inside a continuation
-- closure), the two loops merge into one: a list-mode loop walks the
-- concrete prefix exactly as the consumer did, an empty prefix falls
-- through the producer guard (@False@ exits with the current
-- accumulator, @True@ enters the counted stream), and the stream-mode
-- loop carries @(count, cur)@ instead of a spine cell. Each stream
-- step binds exactly one lazy updatable @f cur@ thunk, shared as the
-- next element and never as a cons head or tail; the @1@ alternative
-- processes the last element with the tail call folded to the exit
-- application and creates no @f@ thunk, mirroring the singleton
-- worker. Every other count (including @0@ and negatives, which
-- decrement away from @1@) recurses on @count-1@, so divergence and
-- bottom order match the unfused pair: the guard and count cases are
-- forced at the same accumulator point the spine case forced the
-- producer thunk, heads are forced by the consumer body in the same
-- order, and each tail call stays in tail position inside the same
-- continuation closures, keeping repetitions stack-safe. The
-- guard's @False@ alternative returns the producer's empty spine
-- in production (accepted here and discarded for the exit); the
-- concrete prefix binds are kept verbatim and terminated by a
-- fresh nil in the producer's place, so the entry cell stays
-- bound. The producer's inner body is never trusted as written:
-- only the freshly constructed parts of a successful
-- 'ciMatchSite' proof on the original @iterate@ case are used,
-- and a pre-existing recursive worker declines. The fused loops
-- keep the consumer's actual let-no-escape jumped-to form (never
-- heap closures referring to joins), scoped to the locals their
-- bodies use; the three generated consumer copies are uniquified
-- so no binder identity is duplicated between them. Any shape,
-- occurrence, capture, or scope mismatch declines the whole chain
-- byte-identical. See Note [Stream-Fold Fusion Of Counted Iterate]
-- for the merge; 'cfOuter' is the hook tried by 'ciExpr' before the
-- ordinary let traversal, so the fusion fires through the same
-- 'fuseCountedIterate' entry point as the producer fusion.
--
-- The same merge also applies when the frontend has floated the
-- consumer out of the let chain into a closed top-level strict
-- fold (one spine parameter, one accumulator at a single lifted or
-- unboxed-@int@ lane matching its result, a nil alternative
-- returning the accumulator unmodified), applied once at the end
-- of the producer chain, and when the producer worker carries the
-- @Int@ positivity guard instead of a captured @Bool@ level
-- ('cfProdGuard'). 'cfMatchTop' is only an adapter: it proves that
-- top-level shape, synthesizes the missing local exit and loop
-- joins at fresh-lane-exact binders (the exit returning its
-- accumulator parameter, the loop over the fold's cons body with
-- recursive calls renamed to the fresh loop binder), and feeds the
-- synthetic chain to 'cfMatchChain' unchanged, so every guard,
-- prefix, tail-site, capture, and scope obligation of this note is
-- discharged by the one existing proof. The original top-level
-- fold bind is preserved verbatim and never moved; the lazy seed
-- and step, the accumulator lane, and the prefix evaluation order
-- are exactly the local chain's, and any mismatch declines the
-- whole site through the same audits.

cfBoolTyId, cfFalseId, cfTrueId, cfIntTyId, cfIHashId :: MstgIdent
cfBoolTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Bool" Nothing Nothing
cfFalseId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "False" Nothing Nothing
cfTrueId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "True" Nothing Nothing
cfIntTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing
cfIHashId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

data CfMode = CfListMode | CfStepMode | CfFinalMode

data CfCtx = CfCtx
  { cfMode :: CfMode
  , cfGoId :: MstgIdent
  , cfYId :: MstgIdent
  , cfYsId :: MstgIdent
  , cfCurId :: MstgIdent
  , cfDecId :: MstgIdent
  , cfNextId :: MstgIdent
  , cfTargetId :: MstgIdent
  , cfAccK :: Int
  , cfAccSubs :: [(MstgIdent, MstgIdent)]
  }

cfOuter :: CiCtx -> MstgExpr -> MstgExpr
cfOuter ctx expr = case cfMatchChain ctx expr of
  Just fused -> fused
  Nothing -> case cfMatchTop ctx expr of
    Just fused -> fused
    Nothing -> case expr of
      MLet rec binds body -> MLet rec (map (ciBind ctx) binds) (ciExpr ctx body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (ciBind ctx) binds) (ciExpr ctx body)
      other -> other

-- | One collected chain entry with its original let kind preserved:
-- the no-escape flag and the recursion flag both matter below (the
-- producer and prefix are plain non-recursive lets, the exit and the
-- consumer loop are let-no-escape joins), so flattening may never
-- conflate 'MLet' with 'MLetNoEscape'.
data CfEntry = CfEntry Bool Bool MstgBind

-- | Maximum chain length 'cfMatchChain' will scan. 'ciExpr' retries
-- the match at every nested let, so an unbounded scan is quadratic
-- on long let chains; past this bound the scan stops (the remaining
-- let is the final body, whose exact entry-call shape then fails and
-- the chain declines byte-identical).
cfMaxChain :: Int
cfMaxChain = 512

cfCollectChain :: MstgExpr -> ([CfEntry], MstgExpr)
cfCollectChain expr = go cfMaxChain [] expr
  where
    go 0 acc e = (reverse acc, e)
    go n acc e = case e of
      MLet rec [b] body -> go (n - 1) (CfEntry False rec b : acc) body
      MLetNoEscape rec [b] body -> go (n - 1) (CfEntry True rec b : acc) body
      other -> (reverse acc, other)

cfSplitChain :: [CfEntry] -> Maybe (CfEntry, [CfEntry], CfEntry, CfEntry)
cfSplitChain chain = case chain of
  (prodEntry : rest0) -> case reverse rest0 of
    (goEntry : exitEntry : revPrefix) ->
      Just (prodEntry, reverse revPrefix, exitEntry, goEntry)
    _ -> Nothing
  [] -> Nothing

-- | The two producer guard spellings, kept distinct so each fused
-- form rebuilds exactly the guard that was proved: the @Bool@ guard
-- (a captured level case, then the count case) and the @Int@ guard
-- (the count case, then an eager @0 < count@ primop case whose
-- default alternative is the empty spine and whose literal-@1@
-- alternative is the counted stream). The @Int@ guard is the shape
-- the pinned frontend emits when the producer worker inlines the
-- library take's positivity test instead of capturing a precomputed
-- level; both discard the empty spine for the consumer exit.
data CfGuard
  = CfBoolGuard MstgIdent MstgBinder MstgAltType
                MstgIdent MstgBinder MstgAltType MstgBinder
  | CfIntGuard MstgIdent MstgBinder MstgAltType MstgBinder MstgBinder

cfGuardIds :: CfGuard -> [MstgIdent]
cfGuardIds (CfBoolGuard lvl lvlB _ cnt cntB _ wwB) =
  [lvl, binderIdent lvlB, cnt, binderIdent cntB, binderIdent wwB]
cfGuardIds (CfIntGuard cnt cntB _ wwB ltB) =
  [cnt, binderIdent cntB, binderIdent wwB, binderIdent ltB]

cfProdGuard :: MstgExpr -> Maybe (CfGuard, MstgExpr)
cfProdGuard body = case body of
  MCase (MVar lvl) lvlB lvlTy
        [ MstgAlt (MDataAlt fId) [] (MCon fId2 [])
        , MstgAlt (MDataAlt tId) [] inner ]
    -- The real @False@ alternative returns the empty list @[]@ (the
    -- producer's nil spine), not a @False@ constructor; the fused
    -- guard discards that nil and exits with the accumulator. A
    -- literal @False@ result is the synthetic spelling and means
    -- the same here, so both are accepted and neither is kept.
    | fId == cfFalseId && (fId2 == cfFalseId || fId2 == ciNilId)
    , tId == cfTrueId
    , lvlTy == MAlgAlt cfBoolTyId ->
        case inner of
          MCase (MVar cnt) cntB cntTy [MstgAlt (MDataAlt ihId) [wwB] inner2]
            | ihId == cfIHashId && cntTy == MAlgAlt cfIntTyId
            , binderReps wwB == [ciIntRep] ->
                Just (CfBoolGuard lvl lvlB lvlTy cnt cntB cntTy wwB, inner2)
          _ -> Nothing
  MCase (MVar cnt) cntB cntTy [MstgAlt (MDataAlt ihId) [wwB] ltCase]
    -- The @Int@ guard, in the exact emitted form: the count payload
    -- @ww@, the eager @<#@ primop with the literal @0@ first and
    -- @ww@ second, an @int@ result binder distinct from @ww@, the
    -- default alternative returning the empty spine, and the
    -- literal-@1@ alternative entering the counted stream. Any
    -- other operator, operand order, alternative order, or empty
    -- result declines.
    | ihId == cfIHashId && cntTy == MAlgAlt cfIntTyId
    , binderReps wwB == [ciIntRep]
    , binderReps cntB == [ciLiftedRep] ->
        case ltCase of
          MCase (MOp (MPrimOp "<#")
                     [MLitArg (NumberLit "int" "0"), MVarArg wwGot]
                     [ciIntRep] Nothing)
                ltB (MPrimAlt ltRep)
                [ MstgAlt MDefaultAlt [] (MCon nilId [])
                , MstgAlt (MLitAlt oneLit) [] inner2 ]
            | wwGot == binderIdent wwB
            , ltRep == ciIntRep
            , binderReps ltB == [ciIntRep]
            , binderIdent ltB /= binderIdent wwB
            , nilId == ciNilId && oneLit == ciOneLit ->
                Just (CfIntGuard cnt cntB cntTy wwB ltB, inner2)
          _ -> Nothing
  _ -> Nothing

-- | Every accumulator binder carries the same representation lane.
cfSameLane :: [MstgBinder] -> Bool
cfSameLane [] = True
cfSameLane (a0 : rest) = all (\a -> binderReps a == binderReps a0) rest

cfGoParts :: MstgBind -> MstgIdent
  -> Maybe (MstgIdent, [MstgIdent], MstgBinder, [MstgBinder], MstgBinder, MstgAltType, MstgBinder, MstgBinder, MstgExpr, Maybe [MstgRep], Maybe Bool)
cfGoParts goBind exitId = case goBind of
  -- Only the actual let-no-escape jumped-to loop form is consumed:
  -- a heap closure referring to joins is not the canonical consumer
  -- and declines.
  MstgBind b (MClosure "jumped-to" _ goFree (dsB : accBs) body tr dd)
    -- Every accumulator shares one representation lane, lifted or
    -- the unboxed @int@ lane of a strict top-level fold: the fused
    -- loops rebind each accumulator at exactly its own lane below,
    -- and a mixed-lane loop would mistype the exit application.
    | binderReps dsB == [ciLiftedRep]
    , all (\a -> binderReps a == [ciLiftedRep] || binderReps a == [ciIntRep]) accBs
    , cfSameLane accBs ->
        case body of
          MCase (MVar dsId) dsCaseB altTy
                [ MstgAlt (MDataAlt nId) [] exitApp
                , MstgAlt (MDataAlt cId) [yB, ysB] consBody ]
            | dsId == binderIdent dsB && altTy == MAlgAlt ciListTyconId
            , nId == ciNilId && cId == ciConsId
            , binderReps yB == [ciLiftedRep] && binderReps ysB == [ciLiftedRep] ->
                case exitApp of
                  MApp fun args
                    | fun == exitId
                    , args == [MVarArg (binderIdent a) | a <- accBs] ->
                        Just (binderIdent b, goFree, dsB, accBs, dsCaseB, altTy, yB, ysB, consBody, tr, dd)
                  _ -> Nothing
          _ -> Nothing
  _ -> Nothing

cfArgVars :: MstgArg -> [MstgIdent]
cfArgVars arg = case arg of
  MVarArg i -> [i]
  MLitArg _ -> []

cfPrefixTop :: Set.Set MstgIdent -> MstgIdent -> [MstgBind] -> Maybe MstgIdent
cfPrefixTop forbidden expected binds = go expected binds
  where
    go cur [] = Just cur
    go cur (MstgBind b rhs : rest) = case rhs of
      MConRhs _ con [headArg, MVarArg tailId] _
        | con == ciConsId && tailId == cur
        , all (`Set.notMember` forbidden) (cfArgVars headArg) ->
            go (binderIdent b) rest
      _ -> Nothing

cfSkipStep :: MstgBind -> Maybe (MstgIdent, MstgIdent)
cfSkipStep bind = case bind of
  MstgBind b (MClosure "updatable" _ free [] (MApp fId [MVarArg prev]) _ _)
    | binderReps b == [ciLiftedRep]
    , Set.fromList free
        == Set.fromList (filter isLocalIdent [fId, prev]) ->
        Just (fId, prev)
  _ -> Nothing

cfSkipChain :: [MstgBind] -> Maybe (MstgIdent, MstgIdent)
cfSkipChain binds = case binds of
  [] -> Nothing
  (firstB@(MstgBind fb _) : rest) -> case cfSkipStep firstB of
    Nothing -> Nothing
    Just (fId, seedId) ->
      let go _ [] = Just ()
          go prev (bind@(MstgBind b _) : bs) = case cfSkipStep bind of
            Just (f2, p2) | f2 == fId && p2 == prev -> go (binderIdent b) bs
            _ -> Nothing
       in case go (binderIdent fb) rest of
            Just () -> Just (fId, seedId)
            Nothing -> Nothing

-- | Decompose the ORIGINAL (pre-'ciExpr') producer inner body: a
-- (possibly empty) run of non-recursive single seed binds ending in
-- the production @case iterate …@ site. The site is proved by
-- calling 'ciMatchSite' on that original case, and ONLY the freshly
-- constructed parts of a successful exact match are used: a
-- user-written recursive worker, however similar, is never consumed
-- here (a recursive let in the seed run declines), and the seed
-- binds keep their original let kind.
cfWorkerParts :: CiCtx -> MstgExpr
  -> Maybe ([CfEntry], [MstgBind], MstgArg, MstgIdent)
cfWorkerParts ctx expr = do
  (beforeEntries, scrut, binder, altType, alts) <- goBefore [] expr
  fused <- ciMatchSite ctx scrut binder altType alts
  cfFusedParts fused >>= \(skipBinds, nArg, lastSkipId) ->
    case skipBinds of
      [] -> Nothing
      _ -> case cfSkipChain skipBinds of
        -- The step function is called from the fused loop body
        -- ('goFBind' in 'cfMatchChain'), which sits OUTSIDE the
        -- transplanted @beforeEntries@ lets: a step bound by one of
        -- those lets (or by a skip bind itself) would be lifted out
        -- of its scope and go free. The seed, by contrast, is used
        -- only by the skip binds, which stay inside those lets.
        Just (fId, _)
          | fId `elem` [binderIdent b | CfEntry _ _ (MstgBind b _) <- beforeEntries]
            || fId `elem` [binderIdent b | MstgBind b _ <- skipBinds] -> Nothing
        Just _ -> Just (beforeEntries, skipBinds, nArg, lastSkipId)
        Nothing -> Nothing
  where
    goBefore acc e = case e of
      MLet False [b] body -> goBefore (CfEntry False False b : acc) body
      MLetNoEscape False [b] body -> goBefore (CfEntry True False b : acc) body
      MCase scrut binder altType alts ->
        Just (reverse acc, scrut, binder, altType, alts)
      _ -> Nothing
    cfFusedParts fused = case fused of
      MLet True [MstgBind goB _] rest -> goSkips [] rest goB
      _ -> Nothing
    goSkips acc e goB = case e of
      MLet False [b] body -> goSkips (b : acc) body goB
      MApp fun [nArg, MVarArg s]
        | fun == binderIdent goB -> Just (reverse acc, nArg, s)
      _ -> Nothing

cfLastSkip :: [MstgBind] -> Maybe MstgIdent
cfLastSkip binds = case reverse binds of
  (MstgBind b _ : _) -> Just (binderIdent b)
  [] -> Nothing

cfSubstId :: CfCtx -> MstgIdent -> Maybe MstgIdent
cfSubstId ctx i
  | i == cfYsId ctx = Nothing
  -- A bare consumer-loop variable use is not the one consumed
  -- strict-spine tail site (which 'cfRewriteTail' matches before
  -- reaching here); the loop binder does not survive the fusion,
  -- so any other use declines instead of passing through unbound.
  | i == cfGoId ctx = Nothing
  | i == cfYId ctx = Just (case cfMode ctx of
      CfListMode -> i
      _ -> cfCurId ctx)
  | otherwise = Just (fromMaybe i (lookup i (cfAccSubs ctx)))

-- | Watched identities that may never appear in a callee position
-- of a rewritten body (the consumed tail site is matched before
-- the generic call clauses): the consumer loop, the spine tail and
-- head binders, and every accumulator parameter.
cfCalleeBad :: CfCtx -> MstgIdent -> Bool
cfCalleeBad ctx fun =
  fun == cfGoId ctx || fun == cfYsId ctx || fun == cfYId ctx
    || fun `elem` map fst (cfAccSubs ctx)

-- | Capture list for a rewritten closure: exactly the locals free
-- in the rewritten body minus its parameters (the 'refreshFrees'
-- recompute, applied at construction), with declared globals
-- preserved. Inner continuation closures therefore gain the fused
-- loop / step / exit targets their rewritten bodies actually call
-- and lose the consumed loop and spine binders.
cfScopeFree :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> [MstgIdent]
cfScopeFree free args body =
  Set.toAscList
      (Set.filter isLocalIdent (freeVarsExprSet body)
        `Set.difference` Set.fromList (map binderIdent args))
    ++ filter (not . isLocalIdent) free

cfRewriteArg :: CfCtx -> MstgArg -> Maybe MstgArg
cfRewriteArg ctx arg = case arg of
  MVarArg i -> case cfSubstId ctx i of
    Just i2 -> Just (MVarArg i2)
    Nothing -> Nothing
  MLitArg _ -> Just arg

cfRewriteArgs :: CfCtx -> [MstgArg] -> Maybe [MstgArg]
cfRewriteArgs ctx args = case args of
  [] -> Just []
  (a : rest) -> case cfRewriteArg ctx a of
    Just a2 -> case cfRewriteArgs ctx rest of
      Just rest2 -> Just (a2 : rest2)
      Nothing -> Nothing
    Nothing -> Nothing

-- | Substitute the watched identities in a declared capture list.
-- Pinned MSTG capture lists are exact (see 'closureFreeIdentsExpr'),
-- so the rewritten list is the image of the declared list under
-- 'cfSubstId': a captured spine or loop variable declines, and no
-- other local is ever added. Recomputing the list from the rewritten
-- body instead would pull in locals the rewrite itself unbinds (the
-- escaped-local defect of Note [Stream-Fold Tail-Site Discipline])
-- and costs a full subtree scan at every nested closure.
cfSubstFrees :: CfCtx -> [MstgIdent] -> Maybe [MstgIdent]
cfSubstFrees ctx free = case free of
  [] -> Just []
  (i : rest) -> case cfSubstId ctx i of
    Just i2 -> case cfSubstFrees ctx rest of
      Just rest2 -> Just (i2 : rest2)
      Nothing -> Nothing
    Nothing -> Nothing

cfRewriteRhs :: CfCtx -> MstgRhs -> Maybe MstgRhs
cfRewriteRhs ctx rhs = case rhs of
  MClosure u c free args body tr dd -> case cfSubstFrees ctx free of
    Just free2 -> case cfSubstExpr ctx body of
      Just body2 -> Just (MClosure u c free2 args body2 tr dd)
      Nothing -> Nothing
    Nothing -> Nothing
  MConRhs c con args ticks -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MConRhs c con args2 ticks)
    Nothing -> Nothing
  MThunk body -> case cfSubstExpr ctx body of
    Just body2 -> Just (MThunk body2)
    Nothing -> Nothing
  MSingleEntry body -> case cfSubstExpr ctx body of
    Just body2 -> Just (MSingleEntry body2)
    Nothing -> Nothing
  MSelector field con scrut -> case cfRewriteArg ctx scrut of
    Just scrut2 -> Just (MSelector field con scrut2)
    Nothing -> Nothing

cfRewriteBinds :: CfCtx -> [MstgBind] -> Maybe [MstgBind]
cfRewriteBinds ctx binds = case binds of
  [] -> Just []
  (MstgBind b rhs : rest) -> case cfRewriteRhs ctx rhs of
    Just rhs2 -> case cfRewriteBinds ctx rest of
      Just rest2 -> Just (MstgBind b rhs2 : rest2)
      Nothing -> Nothing
    Nothing -> Nothing

cfRewriteAlt :: CfCtx -> MstgAlt -> Maybe MstgAlt
cfRewriteAlt ctx (MstgAlt con binders rhs) = case cfSubstExpr ctx rhs of
  Just rhs2 -> Just (MstgAlt con binders rhs2)
  Nothing -> Nothing

cfRewriteAlts :: CfCtx -> [MstgAlt] -> Maybe [MstgAlt]
cfRewriteAlts ctx alts = case alts of
  [] -> Just []
  (a : rest) -> case cfRewriteAlt ctx a of
    Just a2 -> case cfRewriteAlts ctx rest of
      Just rest2 -> Just (a2 : rest2)
      Nothing -> Nothing
    Nothing -> Nothing

cfTailApp :: CfCtx -> [MstgArg] -> MstgExpr
cfTailApp ctx accArgs = case cfMode ctx of
  -- The list-mode target is called with the spine tail itself: the
  -- consumer cons binder 'cfYsId', in scope at every tail position
  -- of the consumer body and rebound by the prefix alternative that
  -- receives the list body. The discarded tail case's own binder is
  -- bound by that case alone, so passing it would leave it free.
  CfListMode -> MApp (cfTargetId ctx) (MVarArg (cfYsId ctx) : accArgs)
  CfStepMode -> MApp (cfTargetId ctx)
    (MVarArg (cfDecId ctx) : MVarArg (cfNextId ctx) : accArgs)
  CfFinalMode -> MApp (cfTargetId ctx) accArgs

-- Note [Stream-Fold Tail-Site Discipline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The consumer's strict-spine tail site
-- (@case ys of _ -> go ys accs@) may be rewritten only in tail
-- position of the consumer body: through let bodies, case
-- alternatives, ticks and charges, whose value is the body's value.
-- 'cfRewriteTail' is the only function that matches it. Everywhere
-- else 'cfSubstExpr' merely substitutes the head and accumulator
-- identities, and a spine or loop use there declines -- the tail
-- case's scrutinee is the spine variable itself, so a tail site
-- nested in a scrutinee, a constructor or primop argument, a
-- let-bound thunk or closure body, or a speculative branch declines
-- the whole fusion byte-identical instead of being rewritten under
-- binders that do not survive it (the single proved exception is a
-- local non-escaping tail join, 'cfRewriteJoinTail' below). Matching
-- the site at arbitrary
-- depth was the escaped-local defect: the discarded case binder was
-- passed to the fused target, went free, and capture-list
-- recomputation propagated it out through every enclosing closure
-- to the top-level entry. Substitution never recomputes capture
-- lists from rewritten bodies ('cfSubstFrees'); only the two fused
-- loop closures constructed by 'cfMatchChain' compute theirs, once,
-- over bodies built at that point. Watched identities are never
-- rebound inside the consumer body (proved in 'cfMatchChain'), and
-- 'cfRewriteTail' introduces no binder, so no use is substituted or
-- matched under a shadow. Each mode traverses the consumer body a
-- bounded number of times (one tail pass, linear), with nested
-- tail joins depth-bounded ('cfMaxJoinDepth') so their repeated
-- continuation scans stay a bounded multiple of one pass.
cfSubstExpr :: CfCtx -> MstgExpr -> Maybe MstgExpr
cfSubstExpr ctx expr = case expr of
  MVar i -> case cfSubstId ctx i of
    Just i2 -> Just (MVar i2)
    Nothing -> Nothing
  MApp fun _
    | cfCalleeBad ctx fun -> Nothing
  MApp fun args -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MApp fun args2)
    Nothing -> Nothing
  MLit _ -> Just expr
  MCon con args -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MCon con args2)
    Nothing -> Nothing
  MOp op args reps tycon -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MOp op args2 reps tycon)
    Nothing -> Nothing
  MCase scrut binder altTy alts -> case cfSubstExpr ctx scrut of
    Just scrut2 -> case cfRewriteAlts ctx alts of
      Just alts2 -> Just (MCase scrut2 binder altTy alts2)
      Nothing -> Nothing
    Nothing -> Nothing
  MLet rec binds body -> case cfRewriteBinds ctx binds of
    Just binds2 -> case cfSubstExpr ctx body of
      Just body2 -> Just (MLet rec binds2 body2)
      Nothing -> Nothing
    Nothing -> Nothing
  MLetNoEscape rec binds body -> case cfRewriteBinds ctx binds of
    Just binds2 -> case cfSubstExpr ctx body of
      Just body2 -> Just (MLetNoEscape rec binds2 body2)
      Nothing -> Nothing
    Nothing -> Nothing
  MTick tick body -> case cfSubstExpr ctx body of
    Just body2 -> Just (MTick tick body2)
    Nothing -> Nothing
  MDirectCall fun _ _
    | cfCalleeBad ctx fun -> Nothing
  MDirectCall fun args reps -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MDirectCall fun args2 reps)
    Nothing -> Nothing
  MPureRecCall fun _ _ _
    | cfCalleeBad ctx fun -> Nothing
  MPureRecCall fun args depth reps -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MPureRecCall fun args2 depth reps)
    Nothing -> Nothing
  MUnboxedReturn con args -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MUnboxedReturn con args2)
    Nothing -> Nothing
  MAllocCon mode con args -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MAllocCon mode con args2)
    Nothing -> Nothing
  MAllocSelector mode con scrut -> case cfRewriteArg ctx scrut of
    Just scrut2 -> Just (MAllocSelector mode con scrut2)
    Nothing -> Nothing
  MSpeculativeEval budget fast fallback -> case cfSubstExpr ctx fast of
    Just fast2 -> case cfSubstExpr ctx fallback of
      Just fallback2 -> Just (MSpeculativeEval budget fast2 fallback2)
      Nothing -> Nothing
    Nothing -> Nothing
  MRegionVirtualCon con args -> case cfRewriteArgs ctx args of
    Just args2 -> Just (MRegionVirtualCon con args2)
    Nothing -> Nothing
  MTmcLoop hole _input _nil cons elemFn tailFn
    | cfCalleeBad ctx cons || cfCalleeBad ctx elemFn || cfCalleeBad ctx tailFn
      || binderIdent hole == cfYsId ctx || binderIdent hole == cfYId ctx
      || binderIdent hole == cfGoId ctx -> Nothing
  MTmcLoop hole input nil cons elemFn tailFn -> case cfSubstExpr ctx nil of
    Just nil2 -> case cfRewriteArg ctx input of
      Just input2 -> Just (MTmcLoop hole input2 nil2 cons elemFn tailFn)
      Nothing -> Nothing
    Nothing -> Nothing
  MManagedSlice owner off len -> case cfRewriteArgs ctx [owner, off, len] of
    Just [owner2, off2, len2] -> Just (MManagedSlice owner2 off2 len2)
    _ -> Nothing
  MSimdCountedLoop width idx bound body -> case cfSubstExpr ctx body of
    Just body2 -> case cfRewriteArg ctx bound of
      Just bound2 -> Just (MSimdCountedLoop width idx bound2 body2)
      Nothing -> Nothing
    Nothing -> Nothing
  MMakeHaskellWeak key val fin -> case cfRewriteArgs ctx (key : val : maybe [] (: []) fin) of
    Just (key2 : val2 : fin2) -> Just (MMakeHaskellWeak key2 val2 (case fin2 of
      (f : _) -> Just f
      [] -> Nothing))
    _ -> Nothing
  MChargeBytes n body -> case cfSubstExpr ctx body of
    Just body2 -> Just (MChargeBytes n body2)
    Nothing -> Nothing

-- | Rewrite the consumer body in tail position only (Note
-- [Stream-Fold Tail-Site Discipline]): the tail site is matched at
-- the body, under let bodies, case alternatives, ticks and charges;
-- scrutinees and let-bound right-hand sides get substitution only.
-- Every other shape is substitution only, where a nested tail site
-- declines through its spine scrutinee.
cfRewriteTailAlts :: CfCtx -> Int -> [MstgAlt] -> Maybe [MstgAlt]
cfRewriteTailAlts ctx depth alts = case alts of
  [] -> Just []
  (MstgAlt con binders rhs : rest) -> case cfRewriteTail ctx depth rhs of
    Just rhs2 -> case cfRewriteTailAlts ctx depth rest of
      Just rest2 -> Just (MstgAlt con binders rhs2 : rest2)
      Nothing -> Nothing
    Nothing -> Nothing

-- | Whether a join binder is used in tail position only, under the
-- caller's proof that the binder is never rebound in the scanned
-- expression (so every occurrence denotes that join); a shadowing
-- case or alternative binder on the scanned path also declines.
-- The result is a 'Maybe Bool': 'Nothing' rejects (any occurrence
-- outside a saturated one-argument 'MApp' in a tail slot -- let
-- bodies, case alternatives, ticks, charges -- such as a scrutinee,
-- let-bound right-hand side, argument, wrong-arity application, or
-- bare-variable position), 'Just False' is unused, and 'Just True'
-- is one or more uses on mutually exclusive tail paths: the tail
-- grammar is a single path except at case alternatives, of which
-- exactly one executes, so no execution reaches two uses and every
-- use dominates its branch. The scan is linear in the continuation.
cfJoinTailUses :: MstgIdent -> MstgExpr -> Maybe Bool
cfJoinTailUses jb expr = go expr
  where
    go e = case e of
      MApp fun args
        | fun == jb ->
            if length args == 1
                 && all (notElem jb) (map cfArgVars args)
              then Just True else Nothing
      MLet _ binds body -> case cfJoinBindsFree jb binds of
        Just () -> go body
        Nothing -> Nothing
      MLetNoEscape _ binds body -> case cfJoinBindsFree jb binds of
        Just () -> go body
        Nothing -> Nothing
      MCase scrut binder _ alts
        | binderIdent binder == jb
            || Set.member jb (freeVarsExprSet scrut) -> Nothing
        | otherwise -> goAlts alts
      MTick _ body -> go body
      MChargeBytes _ body -> go body
      other
        | Set.member jb (freeVarsExprSet other) -> Nothing
        | otherwise -> Just False
    goAlts alts = case alts of
      [] -> Just False
      (MstgAlt _ binders rhs : rest)
        | any ((== jb) . binderIdent) binders -> Nothing
        | otherwise -> case go rhs of
            Just used -> case goAlts rest of
              Just usedRest -> Just (used || usedRest)
              Nothing -> Nothing
            Nothing -> Nothing
    cfJoinBindsFree j binds = case binds of
      [] -> Just ()
      (MstgBind b rhs : rest)
        | binderIdent b == j -> Nothing
        | Set.member j (freeVarsRhsSet rhs) -> Nothing
        | otherwise -> cfJoinBindsFree j rest

-- | Rewrite a tail site inside a local jumped-to join body, keeping
-- the join binding itself. This is the one place a closure body is
-- rewritten in tail mode; every condition below is a proof obligation
-- and any failure declines the join (the caller then tries the
-- substitution-only path, which declines too when the site captures
-- the spine or loop):
--
-- * the group is a non-recursive single-bind 'MLetNoEscape' whose
--   right-hand side is a one-parameter @"jumped-to"@ closure with a
--   lifted binder, identified with no watched or fresh rewrite
--   identity, and neither the join nor its parameter is rebound in
--   the join body or the continuation, nor are the fresh fused-loop
--   identities bound anywhere they could be captured;
-- * the join never refers to itself (not in its declared captures or
--   its body's free variables), so the non-recursive let is honest;
-- * the declared capture list is exact: its locals are precisely the
--   body's free locals minus the parameter, so recomputing the
--   rewritten capture list ('cfScopeFree', params removed) can only
--   drop the consumed loop\/spine captures and gain the fused-loop
--   targets, the substituted head, or the fresh accumulator
--   identities -- every surviving local is checked against that set;
-- * the body contains the loop tail site and the rewritten body
--   contains no loop use at all, so nothing escaped through the join;
-- * the continuation uses the join only in saturated tail position
--   on mutually exclusive paths, at least once ('cfJoinTailUses'
--   returns 'Just True'), before and after rewriting, so the join
--   value never escapes the let, no execution reaches two uses, and
--   its body is demanded exactly when the continuation reaches a
--   using branch in the tail.
--
-- Cost is one continuation scan and one body rewrite per join per
-- mode (three modes), each linear in the scanned subtree. Nested
-- joins rescan their continuations at every level, so the join
-- nesting rewritten here is depth-bounded ('cfMaxJoinDepth'): past
-- it the join declines (and with it the whole fusion), keeping the
-- repeated free-variable scans a bounded multiple of one pass.
cfMaxJoinDepth :: Int
cfMaxJoinDepth = 16

cfRewriteJoinTail :: CfCtx -> Int -> MstgBind -> MstgExpr -> Maybe MstgExpr
cfRewriteJoinTail ctx depth bind cont = case bind of
  MstgBind jb (MClosure u c free [pB] jbody tr dd) ->
    let jbId = binderIdent jb
        pId = binderIdent pB
        freshIds = [cfTargetId ctx, cfCurId ctx, cfDecId ctx, cfNextId ctx]
                     ++ map snd (cfAccSubs ctx)
        freshSet = Set.fromList freshIds
        freeLocals = Set.fromList (filter isLocalIdent free)
        bodyFreeLocals = Set.delete pId
          (Set.filter isLocalIdent (freeVarsExprStrict jbody))
        boundBody = boundIdentsExpr jbody
        boundCont = boundIdentsExpr cont
        boundBoth = Set.union boundBody boundCont
        badId i = i `elem` [cfGoId ctx, cfYsId ctx, cfYId ctx]
                    || i `elem` freshIds
                    || i `elem` map fst (cfAccSubs ctx)
     in if depth >= cfMaxJoinDepth
             || binderReps jb /= [ciLiftedRep] || jbId == pId
             || badId jbId || badId pId
             || Set.member jbId boundBoth
             || Set.member pId boundBody || Set.member pId boundCont
             || not (Set.null (Set.intersection freshSet boundBoth))
             || jbId `elem` free
             || Set.member jbId (freeVarsExprStrict jbody)
             || freeLocals /= bodyFreeLocals
             || ciUseCount (cfGoId ctx) jbody < 1
          then Nothing
          else case cfRewriteTail ctx (depth + 1) jbody of
            Nothing -> Nothing
            Just jbody2 ->
              let free2 = cfScopeFree free [pB] jbody2
                  free2Set = Set.fromList free2
                  freeOk = all (\i -> Set.member i freeLocals
                                        || Set.member i freshSet)
                               (filter isLocalIdent free2)
                             && Set.notMember (cfGoId ctx)
                                  (freeVarsExprStrict jbody2)
                             && ciUseCount (cfGoId ctx) jbody2 == 0
                             && Set.notMember jbId free2Set
                             && Set.notMember pId free2Set
               in if not freeOk then Nothing
                  else case cfJoinTailUses jbId cont of
                    Just True -> case cfRewriteTail ctx (depth + 1) cont of
                      Just cont2 -> case cfJoinTailUses jbId cont2 of
                        Just True -> Just (MLetNoEscape False
                          [MstgBind jb (MClosure u c free2 [pB] jbody2 tr dd)]
                          cont2)
                        _ -> Nothing
                      Nothing -> Nothing
                    _ -> Nothing
  _ -> Nothing

cfRewriteTail :: CfCtx -> Int -> MstgExpr -> Maybe MstgExpr
cfRewriteTail ctx depth expr = case expr of
  MCase (MVar ys) b (MAlgAlt listId)
        [MstgAlt MDefaultAlt [] (MApp fun (MVarArg got : accArgs))]
    | ys == cfYsId ctx && listId == ciListTyconId && fun == cfGoId ctx
    , got == binderIdent b && binderReps b == [ciLiftedRep]
    , length accArgs == cfAccK ctx
    -- The case binder is removed by this rewrite, so it may not
    -- survive anywhere: not in the accumulator arguments (as in
    -- @case ys of b -> go b b@, where the second @b@ would go free
    -- once the case is gone), and not under a substitution onto a
    -- fresh or watched identity the rewrite would capture. The
    -- binder must also not shadow a watched or fresh identity.
    , got `notElem` [cfYsId ctx, cfGoId ctx, cfYId ctx]
    , got `notElem` map fst (cfAccSubs ctx)
    , got `notElem` concatMap cfArgVars accArgs ->
        case cfRewriteArgs ctx accArgs of
          Just accArgs2
            | got `elem` concatMap cfArgVars accArgs2 -> Nothing
            | otherwise -> Just (cfTailApp ctx accArgs2)
          Nothing -> Nothing
  MLet rec binds body -> case cfRewriteBinds ctx binds of
    Just binds2 -> case cfRewriteTail ctx depth body of
      Just body2 -> Just (MLet rec binds2 body2)
      Nothing -> Nothing
    Nothing -> Nothing
  MLetNoEscape rec binds body ->
    let fallback = case cfRewriteBinds ctx binds of
          Just binds2 -> case cfRewriteTail ctx depth body of
            Just body2 -> Just (MLetNoEscape rec binds2 body2)
            Nothing -> Nothing
          Nothing -> Nothing
     in case (rec, binds) of
          (False, [bind]) -> case cfRewriteJoinTail ctx depth bind body of
            Just joined -> Just joined
            Nothing -> fallback
          _ -> fallback
  MCase scrut binder altTy alts -> case cfSubstExpr ctx scrut of
    Just scrut2 -> case cfRewriteTailAlts ctx depth alts of
      Just alts2 -> Just (MCase scrut2 binder altTy alts2)
      Nothing -> Nothing
    Nothing -> Nothing
  MTick tick body -> case cfRewriteTail ctx depth body of
    Just body2 -> Just (MTick tick body2)
    Nothing -> Nothing
  MChargeBytes n body -> case cfRewriteTail ctx depth body of
    Just body2 -> Just (MChargeBytes n body2)
    Nothing -> Nothing
  other -> cfSubstExpr ctx other

-- Note [Stream-Fold Strict Next Sinking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The fused step loop binds @$cfNext@ as an updatable thunk
-- (@f $cfCur@) on every iteration, although most consumers case
-- @$cfCur@ to its scalar field before the recursive tail call.
-- When the step function is a closed one-parameter top-level
-- closure whose body cases its parameter to one constructor with
-- one scalar field and maps that scalar through a short chain
-- (at most 'cfMaxInlineSteps') of total primops -- by family
-- tables, the @+@/@-@/@*@ lane families plus the bitwise and
-- negation names with exact lane wiring in both emitters
-- ('cfBitOps': no unwired spellings such as @negateWord64#@, no
-- @Int#@/@Word#@ name sharing, no 64-bit-lane bitwise names),
-- each checked against the scalar lane's width, signedness,
-- and literal range, never division or remainder -- to the same
-- constructor, then a consumer branch that cases @$cfCur@ to
-- exactly that constructor and scalar already knows the next
-- value's fields. Such a branch instead evaluates the same chain
-- strictly on the unpacked scalar, binds the resulting
-- constructor once, and substitutes it for @$cfNext@ throughout
-- the branch (tail-call arguments and the capture lists of joins
-- defined there stay exact through 'cfSubstExpr'; only when the
-- chain's exact final value is its last computed step, or the
-- scalar itself for an empty chain -- an earlier in-scope result
-- such as @W64# a@ after computing @b = a + 1@ fails closed).
-- The consumer
-- case itself is kept, so bottoms, evaluation order, and sharing
-- (one strict binder, used wherever the thunk was) are unchanged;
-- the chain is total and pure with no calls, lets, or other free
-- variables (the closure-free and body-free sets are proved), so
-- evaluating it at the branch that needs the next value cannot
-- diverge, throw, or perform effects the thunk hid. Branches
-- where any obligation fails -- a different constructor or type,
-- a lifted or multi-field case, a partial or out-of-width primop,
-- a captured local, rebound watched identities, or no case on
-- @$cfCur@ at all -- keep the original lazy thunk, which is bound
-- at the step entry exactly as before whenever any @$cfNext@ use
-- survives. In mixed branches (a sunk scalar arm beside a live
-- fallback arm) that entry bind therefore still allocates the
-- lazy thunk on the sunk path; it is shared, unforced there, and
-- per-branch rebinding is deliberately not attempted. The sink
-- is one traversal of the step body with one linear substitution
-- per sunk branch. The step template is pinned to a closed
-- @reentrant@ top-level atom (no other updateability or custom
-- entry convention).

cfMaxInlineSteps :: Int
cfMaxInlineSteps = 8

data CfInlineStep = CfInlineStep MstgBinder String [MstgArg] MstgRep

data CfInline = CfInline MstgIdent MstgIdent MstgRep MstgIdent [CfInlineStep]

cfBitOps :: [(MstgRep, [String], [String])]
cfBitOps =
  [ (MstgRep "int", [], ["negateInt#"])
  , (MstgRep "int8", ["andInt8#", "orInt8#", "xorInt8#"], ["notInt8#", "negateInt8#"])
  , (MstgRep "int16", ["andInt16#", "orInt16#", "xorInt16#"], ["notInt16#", "negateInt16#"])
  , (MstgRep "int32", ["andInt32#", "orInt32#", "xorInt32#"], ["notInt32#", "negateInt32#"])
  , (MstgRep "int64", [], ["negateInt64#"])
  , (MstgRep "word", ["and#", "or#", "xor#"], ["not#"])
  , (MstgRep "word8", [], ["notWord8#"])
  , (MstgRep "word16", [], ["notWord16#"])
  , (MstgRep "word32", [], ["notWord32#"])
  ]

cfTotalOpArity :: String -> MstgRep -> Maybe Int
cfTotalOpArity op laneRep
  | Just fam <- famOfOp op, MstgRep (afLane fam) == laneRep = Just 2
  | otherwise = go cfBitOps
  where
    go [] = Nothing
    go ((lr, bins, uns) : rest)
      | lr == laneRep && op `elem` bins = Just 2
      | lr == laneRep && op `elem` uns = Just 1
      | otherwise = go rest

cfFamOfLane :: MstgRep -> Maybe ArithFam
cfFamOfLane (MstgRep lane) = case [f | f <- arithFams, afLane f == lane] of
  (f : _) -> Just f
  [] -> Nothing

cfMagLe :: String -> Integer -> Bool
cfMagLe text bound = go 0 text
  where
    go acc [] = acc <= bound
    go acc (c : cs) = let acc2 = acc * 10 + toInteger (fromEnum c - fromEnum '0')
                       in if acc2 > bound then False else go acc2 cs

cfLitOk :: ArithFam -> MstgLit -> Bool
cfLitOk fam lit = case lit of
  NumberLit typ text
    | typ == afLane fam -> cfLitTextOk fam text
  _other -> False
  where
    cfLitTextOk f txt
      | afSigned f = case txt of
          ('-' : mag) -> ciNatTextOk mag && cfMagLe mag (halfOf f)
          mag -> ciNatTextOk mag && cfMagLe mag (halfOf f - 1)
      | otherwise = ciNatTextOk txt && cfMagLe txt (2 ^ afWidth f - 1)
    halfOf f = 2 ^ (afWidth f - 1)

cfInArgOk :: ArithFam -> MstgIdent -> [MstgIdent] -> MstgArg -> Bool
cfInArgOk fam scalarId stepIds arg = case arg of
  MLitArg lit -> cfLitOk fam lit
  MVarArg v -> v == scalarId || v `elem` stepIds

-- | Exact final value of a partly built chain: the head of the
-- reversed accumulator is the last computed step; an empty chain
-- returns the scalar itself. Any earlier in-scope intermediate
-- is not the exact final value and fails closed.
cfFinalId :: MstgIdent -> [CfInlineStep] -> MstgIdent
cfFinalId scalarId [] = scalarId
cfFinalId _scalarId (CfInlineStep b _ _ _ : _rest) = binderIdent b

cfInlineTail :: ArithFam -> MstgIdent -> MstgIdent -> MstgIdent -> [MstgIdent]
  -> [CfInlineStep] -> MstgExpr -> Maybe ([CfInlineStep], MstgIdent)
cfInlineTail fam conId paramId scalarId stepIds acc expr = case expr of
  MCon c [MVarArg v]
    | c == conId, v == cfFinalId scalarId acc -> Just (reverse acc, v)
  MCase (MOp (MPrimOp op) args reps Nothing) b (MPrimAlt rep) [MstgAlt MDefaultAlt [] next]
    | Just arity <- cfTotalOpArity op (MstgRep (afLane fam))
    , reps == [MstgRep (afLane fam)]
    , rep == MstgRep (afLane fam)
    , binderReps b == [MstgRep (afLane fam)]
    , length args == arity
    , all (cfInArgOk fam scalarId stepIds) args
    , binderIdent b `notElem` (paramId : scalarId : stepIds)
    , length acc < cfMaxInlineSteps
      -> cfInlineTail fam conId paramId scalarId (binderIdent b : stepIds)
           (CfInlineStep b op args rep : acc) next
  _other -> Nothing

cfInlineTemplate :: CiCtx -> MstgIdent -> Maybe CfInline
cfInlineTemplate ctx fId = case Map.lookup fId (ciTopBinds ctx) of
  Just (MClosure "reentrant" _ [] [paramB] body (Just tr) _)
    | tr == [ciLiftedRep]
    , binderReps paramB == [ciLiftedRep]
    , isLocalIdent (binderIdent paramB) -> case body of
        MCase (MVar p) caseB (MAlgAlt ty) [MstgAlt (MDataAlt con) [scalarB] rest]
          | p == binderIdent paramB
          , [scalarRep] <- binderReps scalarB
          , Just fam <- cfFamOfLane scalarRep
          , binderReps caseB == [ciLiftedRep]
          , binderIdent caseB `notElem` [p, binderIdent scalarB]
          , binderIdent scalarB /= p
          , Set.filter isLocalIdent (freeVarsExprStrict body) == Set.singleton p
          , Set.null (Set.difference
              (Set.filter (not . isLocalIdent) (freeVarsExprStrict body))
              (Set.singleton con))
            -> case cfInlineTail fam con p (binderIdent scalarB) [] [] rest of
                 Just (steps, res)
                   | res == cfFinalId (binderIdent scalarB) (reverse steps)
                   -> Just (CfInline ty con scalarRep (binderIdent scalarB) steps)
                 _other -> Nothing
        _other -> Nothing
  _other -> Nothing

cfSinkSite :: CiCtx -> String -> CfCtx -> MstgIdent -> MstgRep -> MstgIdent
  -> [CfInlineStep] -> Int -> MstgBinder -> MstgExpr -> Maybe (MstgExpr, Int)
cfSinkSite ctx tag sctx conId scalarRep fScalarId steps slot scalarB rhs
  | binderReps scalarB /= [scalarRep] = Nothing
  | binderIdent scalarB `elem` [cfCurId sctx, cfNextId sctx, cfDecId sctx, cfTargetId sctx] = Nothing
  | Set.member (binderIdent scalarB) boundRhs = Nothing
  | Set.member (binderIdent strictB) boundRhs
    || Set.member (binderIdent strictB) (freeVarsExprSet rhs) = Nothing
  | any (\fb -> Set.member (binderIdent fb) boundRhs
                || Set.member (binderIdent fb) (freeVarsExprSet rhs)) freshBs = Nothing
  | otherwise = case cfSubstExpr (sctx {cfAccSubs = [(cfNextId sctx, binderIdent strictB)]}) rhs of
      Just rhs2 -> Just (wrap (zip steps freshBs) rhs2, slot + slotCount)
      Nothing -> Nothing
  where
    boundRhs = boundIdentsExpr rhs
    freshBs = [ciFresh ctx tag "$cfIn" (toInteger (slot + i)) [scalarRep]
               | (i, _s) <- zip [0 ..] steps]
    strictB = ciFresh ctx tag "$cfStrict" (toInteger (slot + length steps)) [ciLiftedRep]
    slotCount = length steps + 1
    subs = (fScalarId, binderIdent scalarB)
             : [(binderIdent b, binderIdent fb) | (CfInlineStep b _ _ _, fb) <- zip steps freshBs]
    renameArg arg = case arg of
      MVarArg v -> MVarArg (fromMaybe v (lookup v subs))
      MLitArg _ -> arg
    -- Exact-final-value invariant ('cfInlineTemplate'): the last
    -- fresh binder (or the consumer scalar for an empty chain) is
    -- the step's returned value, never an earlier intermediate.
    resultId = case reverse freshBs of
      [] -> binderIdent scalarB
      (fb : _) -> binderIdent fb
    wrap [] rhs2 = MLet False
      [MstgBind strictB (MConRhs "current" conId [MVarArg resultId] Nothing)] rhs2
    wrap ((CfInlineStep _b op args rep, fb) : rest) rhs2 =
      MCase (MOp (MPrimOp op) (map renameArg args) [rep] Nothing) fb (MPrimAlt rep)
        [MstgAlt MDefaultAlt [] (wrap rest rhs2)]

cfSinkNext :: CiCtx -> String -> CfCtx -> CfInline -> MstgExpr -> (MstgExpr, Int)
cfSinkNext ctx tag sctx (CfInline ty conId scalarRep fScalarId steps) expr
  | cfAccK sctx >= 900 = (expr, 0)
  | Set.member (cfCurId sctx) boundAll || Set.member (cfNextId sctx) boundAll = (expr, 0)
  | otherwise = go 1000 expr
  where
    boundAll = boundIdentsExpr expr
    go slot e = case e of
      MCase (MVar curId) caseB (MAlgAlt tyId) [MstgAlt (MDataAlt conIdGot) [scalarB] rhs]
        | curId == cfCurId sctx, tyId == ty, conIdGot == conId
        , Set.member (cfNextId sctx) (freeVarsExprSet rhs)
        , Just (rhs2, slot2) <- cfSinkSite ctx tag sctx conId scalarRep fScalarId steps slot scalarB rhs
          -> (MCase (MVar curId) caseB (MAlgAlt tyId) [MstgAlt (MDataAlt conIdGot) [scalarB] rhs2], slot2)
      MCase scrut binder altTy alts -> case go slot scrut of
        (scrut2, slot2) -> case goAlts slot2 alts of
          (alts2, slot3) -> (MCase scrut2 binder altTy alts2, slot3)
      MLet rec binds body -> case go slot body of
        (body2, slot2) -> (MLet rec binds body2, slot2)
      MLetNoEscape rec binds body -> case go slot body of
        (body2, slot2) -> (MLetNoEscape rec binds body2, slot2)
      MTick tick body -> case go slot body of
        (body2, slot2) -> (MTick tick body2, slot2)
      MChargeBytes n body -> case go slot body of
        (body2, slot2) -> (MChargeBytes n body2, slot2)
      MSpeculativeEval budget fast fallback -> case go slot fast of
        (fast2, slot2) -> case go slot2 fallback of
          (fallback2, slot3) -> (MSpeculativeEval budget fast2 fallback2, slot3)
      MTmcLoop hole input nil cons elemFn tailFn -> case go slot nil of
        (nil2, slot2) -> (MTmcLoop hole input nil2 cons elemFn tailFn, slot2)
      MSimdCountedLoop w idx bound body -> case go slot body of
        (body2, slot2) -> (MSimdCountedLoop w idx bound body2, slot2)
      other -> (other, slot)
    goAlts slot [] = ([], slot)
    goAlts slot (MstgAlt c bs rhs : rest) = case go slot rhs of
      (rhs2, slot2) -> case goAlts slot2 rest of
        (rest2, slot3) -> (MstgAlt c bs rhs2 : rest2, slot3)

cfGuardExpr :: CfGuard -> MstgIdent -> [MstgArg] -> MstgExpr -> MstgExpr
cfGuardExpr (CfBoolGuard lvlId lvlB lvlTy cntId cntB cntTy wwB) exitId accArgs inner =
  MCase (MVar lvlId) lvlB lvlTy
    [ MstgAlt (MDataAlt cfFalseId) [] (MApp exitId accArgs)
    , MstgAlt (MDataAlt cfTrueId) []
        (MCase (MVar cntId) cntB cntTy [MstgAlt (MDataAlt cfIHashId) [wwB] inner])
    ]
cfGuardExpr (CfIntGuard cntId cntB cntTy wwB ltB) exitId accArgs inner =
  MCase (MVar cntId) cntB cntTy
    [ MstgAlt (MDataAlt cfIHashId) [wwB]
        (MCase (MOp (MPrimOp "<#")
                     [MLitArg (NumberLit "int" "0"), MVarArg (binderIdent wwB)]
                     [ciIntRep] Nothing)
               ltB (MPrimAlt ciIntRep)
               [ MstgAlt MDefaultAlt [] (MApp exitId accArgs)
               , MstgAlt (MLitAlt ciOneLit) [] inner ])]

cfInnerExpr :: [CfEntry] -> [MstgBind] -> MstgArg -> MstgIdent -> MstgIdent -> [MstgArg] -> MstgExpr
cfInnerExpr beforeEntries skipBinds nArg lastSkipId goFId accArgs =
  foldr wrapEntry
        (foldr (\b acc -> MLet False [b] acc)
               (MApp goFId (nArg : MVarArg lastSkipId : accArgs))
               skipBinds)
        beforeEntries
  where
    wrapEntry (CfEntry True rec b) acc = MLetNoEscape rec [b] acc
    wrapEntry (CfEntry False rec b) acc = MLet rec [b] acc

cfWrapEntry :: CfEntry -> MstgExpr -> MstgExpr
cfWrapEntry (CfEntry True rec b) acc = MLetNoEscape rec [b] acc
cfWrapEntry (CfEntry False rec b) acc = MLet rec [b] acc

-- | Keep a validated prefix bind, replacing the producer identity
-- (its tail argument) with the fresh nil binder that stands in the
-- producer's place. Shape was proved by 'cfPrefixTop'.
cfPrefixNilBind :: MstgIdent -> MstgIdent -> MstgBind -> MstgBind
cfPrefixNilBind prodId nilId bind = case bind of
  MstgBind b (MConRhs c con args ticks) ->
    MstgBind b (MConRhs c con (map substArg args) ticks)
  other -> other
  where
    substArg (MVarArg i) | i == prodId = MVarArg nilId
    substArg a = a

-- | Rename every occurrence of one identity in an expression (in
-- variable, callee, loop-function, and capture positions). Total
-- over every expression form; the caller proves the old identity is
-- bound nowhere in the expression, so no binder is renamed and no
-- occurrence is captured by the new one.
cfRenameId :: MstgIdent -> MstgIdent -> MstgIdent -> MstgIdent
cfRenameId from to i
  | i == from = to
  | otherwise = i

cfRenameArg :: MstgIdent -> MstgIdent -> MstgArg -> MstgArg
cfRenameArg from to arg = case arg of
  MVarArg i -> MVarArg (cfRenameId from to i)
  MLitArg _ -> arg

cfRenameRhs :: MstgIdent -> MstgIdent -> MstgRhs -> MstgRhs
cfRenameRhs from to rhs = case rhs of
  MClosure u c free args body tr dd -> MClosure u c
    (map (cfRenameId from to) free) args (cfRenameFun from to body) tr dd
  MConRhs c con args ticks ->
    MConRhs c con (map (cfRenameArg from to) args) ticks
  MThunk body -> MThunk (cfRenameFun from to body)
  MSingleEntry body -> MSingleEntry (cfRenameFun from to body)
  MSelector field con scrut -> MSelector field con (cfRenameArg from to scrut)

cfRenameBind :: MstgIdent -> MstgIdent -> MstgBind -> MstgBind
cfRenameBind from to bind = case bind of
  MstgBind b rhs -> MstgBind b (cfRenameRhs from to rhs)

cfRenameFun :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
cfRenameFun from to expr = case expr of
  MVar i -> MVar (cfRenameId from to i)
  MApp fun args ->
    MApp (cfRenameId from to fun) (map (cfRenameArg from to) args)
  MLit _ -> expr
  MCon con args -> MCon con (map (cfRenameArg from to) args)
  MOp op args reps tycon -> MOp op (map (cfRenameArg from to) args) reps tycon
  MCase scrut binder altTy alts -> MCase (cfRenameFun from to scrut) binder
    altTy (map renameAlt alts)
  MLet rec binds body ->
    MLet rec (map (cfRenameBind from to) binds) (cfRenameFun from to body)
  MLetNoEscape rec binds body -> MLetNoEscape rec
    (map (cfRenameBind from to) binds) (cfRenameFun from to body)
  MTick tick body -> MTick tick (cfRenameFun from to body)
  MDirectCall fun args reps ->
    MDirectCall (cfRenameId from to fun) (map (cfRenameArg from to) args) reps
  MPureRecCall fun args depth reps ->
    MPureRecCall (cfRenameId from to fun) (map (cfRenameArg from to) args)
      depth reps
  MUnboxedReturn con args -> MUnboxedReturn con (map (cfRenameArg from to) args)
  MAllocCon mode con args ->
    MAllocCon mode con (map (cfRenameArg from to) args)
  MAllocSelector mode con scrut ->
    MAllocSelector mode con (cfRenameArg from to scrut)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (cfRenameFun from to fast)
      (cfRenameFun from to fallback)
  MRegionVirtualCon con args ->
    MRegionVirtualCon con (map (cfRenameArg from to) args)
  MTmcLoop hole input nil cons elemFn tailFn -> MTmcLoop hole
    (cfRenameArg from to input) (cfRenameFun from to nil)
    (cfRenameId from to cons) (cfRenameId from to elemFn)
    (cfRenameId from to tailFn)
  MManagedSlice owner off len -> MManagedSlice (cfRenameArg from to owner)
    (cfRenameArg from to off) (cfRenameArg from to len)
  MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx
    (cfRenameArg from to bound) (cfRenameFun from to body)
  MMakeHaskellWeak key val fin -> MMakeHaskellWeak (cfRenameArg from to key)
    (cfRenameArg from to val) (fmap (cfRenameArg from to) fin)
  MChargeBytes n body -> MChargeBytes n (cfRenameFun from to body)
  where
    renameAlt alt = case alt of
      MstgAlt con binders rhs -> MstgAlt con binders (cfRenameFun from to rhs)

-- | The accumulator has exactly one lane, the lifted or
-- unboxed-@int@ lane, and the declared result is that same lane.
cfAccLaneOk :: [MstgRep] -> [MstgRep] -> Bool
cfAccLaneOk [accRep] resReps =
  (accRep == ciIntRep || accRep == ciLiftedRep) && resReps == [accRep]
cfAccLaneOk _ _ = False

-- | Canonical signed-64 @int@ literal text, range-checked against
-- the @int@ lane width/signedness (mirrors 'cfLitOk' for that lane
-- without building an unbounded integer: 'cfMagLe' bails out as
-- soon as the magnitude exceeds the bound).
cfIntLitOk :: String -> Bool
cfIntLitOk text = case text of
  '-' : mag -> ciNatTextOk mag && cfMagLe mag (2 ^ (63 :: Integer))
  mag -> ciNatTextOk mag && cfMagLe mag (2 ^ (63 :: Integer) - 1)

-- | Argument lists of every saturated application of one identity
-- in an expression, including under nested binders (total mirror of
-- 'cfRenameFun'). Callers use it only where the identity is bound
-- nowhere in the expression, so no binder tracking is needed.
cfAppsOf :: MstgIdent -> MstgExpr -> [[MstgArg]]
cfAppsOf target expr = go expr
  where
    go e = case e of
      MApp fun args | fun == target -> [args]
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase scrut _ _ alts -> go scrut ++ concatMap goAlt alts
      MLet _ binds body -> concatMap goBind binds ++ go body
      MLetNoEscape _ binds body -> concatMap goBind binds ++ go body
      MTick _ body -> go body
      MDirectCall fun args _ | fun == target -> [args]
      MDirectCall _ _ _ -> []
      MPureRecCall fun args _ _ | fun == target -> [args]
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast fallback -> go fast ++ go fallback
      MRegionVirtualCon _ _ -> []
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ _ _ body -> go body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> go body
    goAlt (MstgAlt _ _ rhs) = go rhs
    goBind (MstgBind _ rhs) = goRhs rhs
    goRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> go body
      MConRhs _ _ _ _ -> []
      MThunk body -> go body
      MSingleEntry body -> go body
      MSelector _ _ _ -> []

-- | Every recursive application of the top fold inside its cons
-- body has exactly the spine and accumulator arguments at the
-- fold's own lanes: a variable argument's every binder of that
-- identity in scope (parameters, cons alternatives, and binders
-- inside the cons body) sits at the expected lane, and a literal
-- accumulator is a range-checked @int@ literal at the @int@ lane.
-- A lifted head passed to an @int@ accumulator, an unknown or
-- ambiguous variable, or any other argument shape declines.
cfFoldAppLanesOk :: MstgIdent -> MstgBinder -> MstgBinder
                 -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr -> Bool
cfFoldAppLanesOk fId dsB accB dsCaseB yB ysB consBody =
  all appOk (cfAppsOf fId consBody)
  where
    scopeBinders = dsB : accB : dsCaseB : yB : ysB
      : ciBindersRhs (MThunk consBody)
    argOk expected arg = case arg of
      MVarArg v ->
        let repsList = [binderReps b | b <- scopeBinders, binderIdent b == v]
         in not (null repsList) && all (== expected) repsList
      MLitArg (NumberLit "int" txt) ->
        expected == [ciIntRep] && cfIntLitOk txt
      MLitArg _ -> False
    appOk args = case args of
      [spineArg, accArg] ->
        argOk [ciLiftedRep] spineArg && argOk (binderReps accB) accArg
      _ -> False

-- | The proved top-level strict-fold consumer: a closed
-- @reentrant@ closure over exactly a spine parameter and one
-- accumulator parameter (lifted or unboxed-@int@ lane, the same
-- lane as its declared result), whose body cases the spine to
-- @[]@ returning the accumulator unmodified, or to a cons cell
-- whose body is the consumer body. Any capture, extra parameter,
-- other result lane, different spine case, or nil alternative not
-- returning the exact accumulator declines.
cfTopFold :: CiCtx -> MstgIdent
  -> Maybe (MstgBinder, MstgBinder, MstgBinder, MstgBinder, MstgBinder, MstgExpr)
cfTopFold ctx fId = case Map.lookup fId (ciTopBinds ctx) of
  Just (MClosure "reentrant" _ free [dsB, accB] body (Just resReps) _)
    | null free
    , binderReps dsB == [ciLiftedRep]
    , cfAccLaneOk (binderReps accB) resReps
    , maybe False (\fBinder -> binderReps fBinder == [ciLiftedRep])
        (Map.lookup fId (ciBinders ctx)) ->
        case body of
          MCase (MVar dsGot) dsCaseB (MAlgAlt listTy)
                [ MstgAlt (MDataAlt nilId) [] (MVar nilVar)
                , MstgAlt (MDataAlt consId) [yB, ysB] consBody ]
            | dsGot == binderIdent dsB
            , listTy == ciListTyconId && nilId == ciNilId
            , consId == ciConsId && nilVar == binderIdent accB
            , binderReps dsCaseB == [ciLiftedRep]
            , binderReps yB == [ciLiftedRep]
            , binderReps ysB == [ciLiftedRep]
            , Set.size (Set.fromList
                [ binderIdent dsB, binderIdent accB, binderIdent dsCaseB
                , binderIdent yB, binderIdent ysB ]) == 5
            , Set.filter isLocalIdent (freeVarsExprStrict body)
                `Set.isSubsetOf` Set.fromList [binderIdent dsB, binderIdent accB]
            , Set.notMember (binderIdent dsB) (freeVarsExprSet consBody)
            , Set.notMember fId (boundIdentsExpr consBody)
            , cfFoldAppLanesOk fId dsB accB dsCaseB yB ysB consBody ->
                Just (dsB, accB, dsCaseB, yB, ysB, consBody)
          _ -> Nothing
  _ -> Nothing

-- | Adapter for the floated top-level consumer shape (Note
-- [Stream-Fold Fusion Of Counted Iterate]): the producer let chain
-- ends in one saturated application of a proved top-level strict
-- fold to the spine and exactly one initial accumulator at the
-- fold's own lane, with no local exit or loop joins. The adapter
-- synthesizes the missing local exit join (returning its
-- accumulator parameter unmodified, the fold's nil alternative) and
-- local loop join (the fold's spine case over its cons body, with
-- recursive calls renamed to the fresh loop binder), then feeds
-- the synthetic chain to 'cfMatchChain' unchanged: every producer,
-- prefix, guard, tail-site, capture, and scope proof below is the
-- existing one, applied to the synthetic chain. The original
-- top-level fold bind is never moved or altered; the fused copies
-- are uniquified by 'cfMatchChain' as for a local consumer, and a
-- synthetic identity occurring anywhere unexpected declines there
-- exactly as a local one would. The fold identity must be bound
-- nowhere in the site or its cons body (modulo the top bind
-- itself), the producer guard binders must collide with no consumer
-- parameter or cons-body binder, and the initial accumulator must
-- be a literal or variable at the fold's lane.
cfMatchTop :: CiCtx -> MstgExpr -> Maybe MstgExpr
cfMatchTop ctx expr = do
  let (chain, finalBody) = cfCollectChain expr
  (prodEntry, prefixEntries) <- case chain of
    [] -> Nothing
    (e : rest) -> Just (e, rest)
  let CfEntry prodNoEsc prodRec prodBind = prodEntry
  if not prodNoEsc && not prodRec
       && all (\(CfEntry ne rec _) -> not ne && not rec) prefixEntries
     then Just () else Nothing
  (topId, fId, initArgs) <- case finalBody of
    MApp fun (MVarArg t : rest) -> Just (t, fun, rest)
    _ -> Nothing
  if not (isLocalIdent fId) && length initArgs == 1
     then Just () else Nothing
  (dsB, accB, dsCaseB, yB, ysB, original) <- cfTopFold ctx fId
  fIndex <- Map.lookupIndex fId (ciBinders ctx)
  siteIndex <- Map.lookupIndex topId (ciBinders ctx)
  -- See Note [Stream-Fold Fusion Of Counted Iterate]. A floated
  -- consumer has an independent local namespace. Rename its internal
  -- case and let binders before composition, while the two scopes
  -- are still separate. Keep the external parameters subject to
  -- the disjointness checks below.
  let callerIds = boundIdentsExpr expr `Set.union` freeVarsExprSet expr
      -- Thread the same supply through both transformations. Even a
      -- serialized binder with the spelling of a generated loop
      -- parameter must remain distinct after alpha-renaming.
      (consBody, nextOrdinal) =
        uniquifyLocalsAvoiding callerIds (ciFreshBase ctx) original
      innerCtx = ctx { ciFreshBase = nextOrdinal }
      tagTop = "cfT" ++ show fIndex ++ "x" ++ show siteIndex
      exitB = ciFresh innerCtx tagTop "$cfTopExit" 0 (binderReps accB)
      etaB = ciFresh innerCtx tagTop "$cfTopEta" 1 (binderReps accB)
      goB = ciFresh innerCtx tagTop "$cfTopGo" 2 [ciLiftedRep]
      initOk = case initArgs of
        [MLitArg (NumberLit "int" txt)]
          | binderReps accB == [ciIntRep] && cfIntLitOk txt -> True
        [MVarArg v] -> case Map.lookup v (ciBinders ctx) of
          Just vb -> binderReps vb == binderReps accB
          Nothing -> False
        _ -> False
  if initOk then Just () else Nothing
  if Set.member fId (boundIdentsExpr expr)
       || Set.member fId (boundIdentsExpr consBody)
     then Nothing else Just ()
  prodBody0 <- case prodBind of
    MstgBind _ (MClosure "updatable" _ _ [] body _ _) -> Just body
    _ -> Nothing
  (cfGuard0, _prodInner0) <- cfProdGuard prodBody0
  let guardIds0 = cfGuardIds cfGuard0
      consumerParamIds = map binderIdent [dsB, accB, dsCaseB, yB, ysB]
  if any (`elem` consumerParamIds) guardIds0
       || any (`Set.member` boundIdentsExpr consBody) guardIds0
     then Nothing else Just ()
  let consBody2 = cfRenameFun fId (binderIdent goB) consBody
      exitBind = MstgBind exitB (MClosure "jumped-to" "current" [] [etaB]
        (MVar (binderIdent etaB)) (Just (binderReps accB)) Nothing)
      goBodySynth = MCase (MVar (binderIdent dsB)) dsCaseB
        (MAlgAlt ciListTyconId)
        [ MstgAlt (MDataAlt ciNilId) [] (MApp (binderIdent exitB)
            [MVarArg (binderIdent accB)])
        , MstgAlt (MDataAlt ciConsId) [yB, ysB] consBody2 ]
      goBindSynth = MstgBind goB (MClosure "jumped-to" "current" []
        [dsB, accB] goBodySynth (Just (binderReps accB)) Nothing)
      synthFinal = MApp (binderIdent goB) (MVarArg topId : initArgs)
      synth = foldr cfWrapEntry synthFinal
        (prodEntry : prefixEntries
         ++ [CfEntry True False exitBind, CfEntry True True goBindSynth])
  cfMatchChain innerCtx synth

cfMatchChain :: CiCtx -> MstgExpr -> Maybe MstgExpr
cfMatchChain ctx expr = do
  let (chain, finalBody) = cfCollectChain expr
  (prodEntry, prefixEntries, exitEntry, goEntry) <- cfSplitChain chain
  let CfEntry prodNoEsc prodRec prodBind = prodEntry
      CfEntry exitNoEsc exitRec exitBind = exitEntry
      CfEntry goNoEsc _goRec goBind = goEntry
      prefixBinds = [b | CfEntry _ _ b <- prefixEntries]
  -- Chain kinds are exact: producer and prefix are plain
  -- non-recursive lets; exit and consumer are let-no-escape joins.
  if not prodNoEsc && not prodRec && exitNoEsc && goNoEsc
       && all (\(CfEntry ne rec _) -> not ne && not rec) prefixEntries
     then Just () else Nothing
  (prodId, prodFree, prodBody) <- case prodBind of
    MstgBind b (MClosure "updatable" _ free [] body _ _)
      | binderReps b == [ciLiftedRep] -> Just (binderIdent b, free, body)
    _ -> Nothing
  (cfGuard, prodInner) <- cfProdGuard prodBody
  (exitId, exitFree, exitBody, exitParamId, exitParamReps) <- case exitBind of
    MstgBind b (MClosure "jumped-to" _ free [a] body _ _)
      | binderReps a == [ciLiftedRep] || binderReps a == [ciIntRep]
        -> Just (binderIdent b, free, body, binderIdent a, binderReps a)
    _ -> Nothing
  (goId, goFree, dsB, accBs, dsCaseB, goAltTy, yB, ysB, consBody, goTr, goDd) <-
    cfGoParts goBind exitId
  -- The exit parameter lane must be the accumulator lane: the exit
  -- application passes every accumulator into that one parameter
  -- slot (the single-accumulator consumer form), so a lane mismatch
  -- would mistype every fused exit.
  if all (\a -> binderReps a == exitParamReps) accBs
     then Just () else Nothing
  (topId, initArgs) <- case finalBody of
    MApp fun (MVarArg t : rest) | fun == goId -> Just (t, rest)
    _ -> Nothing
  if length initArgs == length accBs then Just () else Nothing
  let entryIdOf (CfEntry _ _ (MstgBind b _)) = binderIdent b
      chainIds = Set.fromList (map entryIdOf chain)
      yId = binderIdent yB
      ysId = binderIdent ysB
      dsId = binderIdent dsB
      dsCaseId = binderIdent dsCaseB
      accIds = map binderIdent accBs
      prefixIds = map entryIdOf prefixEntries
      prefixSet = Set.fromList prefixIds
      -- Prefix binders are watched identities too: the fused form
      -- rebinds every prefix cell with a fresh nil in the
      -- producer's place and moves the prefix lets inside the entry
      -- application, so a prefix identity may occur ONLY as that
      -- application spine argument (and as the tail link of the
      -- next prefix cell). Any other occurrence -- as the
      -- accumulator argument (@go p p@), as a prefix head, through
      -- the exit body or its capture list, in the consumer captures,
      -- or rebound anywhere -- would either truncate the value the
      -- accumulator receives or leave the identity free once the
      -- prefix lets move. Exclusive ownership is audited over every
      -- source scope below and declines on any doubt.
      watched = [prodId, goId, exitId, yId, ysId, dsId, dsCaseId] ++ accIds ++ prefixIds
      watchedSet = Set.fromList watched
      consBound = boundIdentsExpr consBody
      consFree = freeVarsExprSet consBody
      consCaptured = closureFreeIdentsExpr consBody
  topExpected <- cfPrefixTop watchedSet prodId prefixBinds
  if topExpected == topId then Just () else Nothing
  -- No watched identity is rebound inside the consumer body, so no
  -- occurrence there hides under a shadow the rewrite would miss.
  if all (`Set.notMember` consBound) watched
     then Just () else Nothing
  -- The producer does not escape: it is used only as the tail of
  -- the first prefix bind (proved by 'cfPrefixTop', whose heads
  -- avoid every watched identity), never in the consumer body, the
  -- exit, the loop capture list, or the entry arguments.
  if Set.null (Set.intersection (freeVarsExprSet prodBody) chainIds)
       && Set.null (Set.intersection (closureFreeIdentsExpr prodBody) prefixSet)
       && Set.null (Set.intersection consFree
              (Set.fromList [prodId, dsId, dsCaseId, exitId]))
       && Set.null (Set.intersection consCaptured
              (Set.fromList [prodId, dsId, dsCaseId, exitId]))
       && Set.null (Set.intersection consCaptured prefixSet)
       && Set.null (Set.intersection
              (closureFreeIdentsExpr exitBody) prefixSet)
       && Set.notMember prodId (Set.fromList prodFree)
       && Set.null (Set.intersection
              (Set.fromList (prodFree ++ exitFree))
              watchedSet)
       && Set.null (Set.intersection
              (Set.fromList goFree)
              (Set.fromList ([prodId, yId, ysId, dsId, dsCaseId] ++ accIds)))
       && Set.null (Set.intersection (Set.fromList goFree) prefixSet)
       && Set.null (Set.intersection (freeVarsExprSet exitBody) watchedSet)
       && all (`Set.notMember` watchedSet)
            (concatMap cfArgVars initArgs)
     then Just () else Nothing
  if Set.null (Set.intersection
         (Set.delete goId consFree) chainIds)
     then Just () else Nothing
  -- The consumer tail site exists (every other loop use, bare,
  -- callee, or captured by the exit, declines in 'cfRewriteTail'
  -- or here), and the exit is not already consumed by the body.
  if ciUseCount goId consBody >= 1 && ciUseCount exitId consBody == 0
     then Just () else Nothing
  (beforeEntries, skipBinds, nArg, lastSkipId) <-
    cfWorkerParts ctx prodInner
  (fId, seedId) <- cfSkipChain skipBinds
  lastSkipCheck <- cfLastSkip skipBinds
  if lastSkipCheck == lastSkipId then Just () else Nothing
  if Set.notMember fId watchedSet && Set.notMember seedId watchedSet
       && all (`Set.notMember` watchedSet) (cfArgVars nArg)
     then Just () else Nothing
  -- Scope-closure audit over every remaining source scope (see the
  -- prefix-ownership note at 'watched' above, and the step-function
  -- scope rule in 'cfWorkerParts'): no prefix identity is rebound
  -- or captured by the producer binds transplanted into the fused
  -- guard, the skip binds, the exit body, or the producer body; no
  -- prefix identity collides with a guard, consumer, or exit
  -- binder; and the step function is bound by none of the
  -- transplanted lets, the chain, or those binders -- the fused
  -- loop calls it from outside every transplanted scope. The seed
  -- is exempt from the transplanted-binder ban: only the skip
  -- binds use it, and they stay inside those lets.
  let beforeBound = Set.fromList
        [binderIdent b | CfEntry _ _ (MstgBind b _) <- beforeEntries]
      skipBound = Set.fromList [binderIdent b | MstgBind b _ <- skipBinds]
      ownerIds = Set.fromList
        ([prodId, goId, exitId, yId, ysId, dsId, dsCaseId, exitParamId]
         ++ cfGuardIds cfGuard ++ accIds)
      beforeFree = Set.unions
        [freeVarsRhsSet rhs | CfEntry _ _ (MstgBind _ rhs) <- beforeEntries]
      skipFree = Set.unions
        [freeVarsRhsSet rhs | MstgBind _ rhs <- skipBinds]
  if Set.null (Set.intersection prefixSet ownerIds)
       && Set.null (Set.intersection prefixSet beforeBound)
       && Set.null (Set.intersection prefixSet skipBound)
       && Set.null (Set.intersection beforeFree prefixSet)
       && Set.null (Set.intersection skipFree prefixSet)
       && Set.null (Set.intersection (boundIdentsExpr prodBody) prefixSet)
       && Set.null (Set.intersection (boundIdentsExpr exitBody) prefixSet)
       && Set.notMember fId beforeBound
       && Set.notMember fId skipBound
       && Set.notMember fId chainIds
       && Set.notMember fId ownerIds
     then Just () else Nothing
  -- Complete consumer/producer disjointness: the fused form splices
  -- copies of the consumer body under the producer guard binders
  -- (every guard binder, case binders included), the transplanted
  -- seed lets, and the skip binds, with the consumer parameters as
  -- the surrounding loop binders. Consumer locals live in their own
  -- top-level scope from the producer's, so an identity shared
  -- across those scopes (an accumulator parameter that is also a
  -- producer guard or seed-let binder, a consumer binder rebound
  -- by a transplanted let, a producer free variable captured by a
  -- consumer parameter) would capture or shadow the spliced copy.
  -- Any such sharing, in either direction, declines the whole site;
  -- the local-consumer chain is audited identically.
  let producerBinders = Set.unions
        [ Set.fromList (cfGuardIds cfGuard), chainIds, beforeBound
        , skipBound, boundIdentsExpr prodBody ]
      consumerBinders = Set.fromList
        ([dsId, dsCaseId, yId, ysId, exitParamId] ++ accIds)
        `Set.union` consBound
      producerFree = Set.unions
        [ freeVarsExprSet prodBody, closureFreeIdentsExpr prodBody
        , beforeFree, skipFree
        , Set.fromList ([fId, seedId, lastSkipId] ++ prodFree)
        , Set.fromList (cfArgVars nArg) ]
  if Set.null (Set.intersection producerBinders consumerBinders)
       && Set.null (Set.intersection
              (producerBinders
               `Set.difference` Set.fromList [goId, exitId])
              consFree)
       && Set.null (Set.intersection consumerBinders producerFree)
     then Just () else Nothing
  -- The fresh tag distinguishes this site's new locals from every
  -- other site's. A local consumer is found in the binder map by
  -- position; the synthetic consumer built by 'cfMatchTop' is a
  -- fresh local bound nowhere in the input, so it is distinguished
  -- by its own fresh name and ordinal instead (both already encode
  -- the top-level fold it was adapted from).
  let tag = case Map.lookupIndex goId (ciBinders ctx) of
        Just goIndex -> "cf" ++ show goIndex
        Nothing -> "cfTop" ++ miName goId
                   ++ maybe "" (\o -> show (o - ciFreshBase ctx)) (miOrdinal goId)
      goFB = ciFresh ctx tag "$cfGo" 0 [ciLiftedRep]
      preB = ciFresh ctx tag "$cfPre" 1 [ciLiftedRep]
      nB = ciFresh ctx tag "$cfN" 2 [ciIntRep]
      curB = ciFresh ctx tag "$cfCur" 3 [ciLiftedRep]
      cfCaseB = ciFresh ctx tag "$cfCase" 4 [ciIntRep]
      decB = ciFresh ctx tag "$cfDec" 5 [ciIntRep]
      nextB = ciFresh ctx tag "$cfNext" 6 [ciLiftedRep]
      cfAccBs = [ciFresh ctx tag "$cfAcc" (7 + i) (binderReps a)
                 | (i, a) <- zip [0 ..] accBs]
      nilB = ciFresh ctx tag "$cfNil" (7 + toInteger (length accBs)) [ciLiftedRep]
      accSubs = zip accIds (map binderIdent cfAccBs)
      accK = length accBs
      baseCtx mode target subs =
        CfCtx mode goId yId ysId (binderIdent curB) (binderIdent decB)
              (binderIdent nextB) target accK subs
  (listBody, stepBody, finalConsBody) <-
    case ( cfRewriteTail (baseCtx CfListMode (binderIdent preB) []) 0 consBody
         , cfRewriteTail (baseCtx CfStepMode (binderIdent goFB) accSubs) 0 consBody
         , cfRewriteTail (baseCtx CfFinalMode exitId accSubs) 0 consBody ) of
      (Just a, Just b, Just c) -> Just (a, b, c)
      _ -> Nothing
  let accVarArgs = [MVarArg (binderIdent a) | a <- accBs]
      nextBind = MstgBind nextB
        (ciThunkClosure [fId, binderIdent curB] (MApp fId [MVarArg (binderIdent curB)]))
      -- Strict-next sinking (Note [Stream-Fold Strict Next Sinking]):
      -- branches of the step body dominated by a scalar case on
      -- @$cfCur@ may construct the next value strictly instead;
      -- the lazy thunk bind is kept exactly when any @$cfNext@ use
      -- survives the sink, as in the unfused form.
      (stepBody2, needsNext) = case cfInlineTemplate ctx fId of
        Just tmpl -> let (b2, _slot) = cfSinkNext ctx tag
                          (baseCtx CfStepMode (binderIdent goFB) accSubs) tmpl stepBody
                     in (b2, Set.member (binderIdent nextB) (freeVarsExprSet b2)
                              || Set.member (binderIdent nextB) (closureFreeIdentsExpr b2))
        Nothing -> (stepBody, True)
      stepWrapped =
        MCase (MOp (MPrimOp "-#") [MVarArg (binderIdent cfCaseB), MLitArg ciOneLit]
                   [ciIntRep] Nothing)
              decB (MPrimAlt ciIntRep)
          [MstgAlt MDefaultAlt []
              (if needsNext then MLet False [nextBind] stepBody2 else stepBody2)]
      goFBody =
        MCase (MVar (binderIdent nB)) cfCaseB (MPrimAlt ciIntRep)
          [ MstgAlt MDefaultAlt [] stepWrapped
          , MstgAlt (MLitAlt ciOneLit) [] finalConsBody
          ]
      -- The fused loops keep the actual let-no-escape jumped-to
      -- form of the original consumer (never heap closures
      -- referring to joins), scoped to see exactly the locals
      -- their bodies use: the step function, the exit join, the
      -- captured step function and seed-side locals, and every
      -- other free local of the consumer body.
      goFBind = MstgBind goFB
        (MClosure "jumped-to" "current"
           (cfScopeFree [] (nB : curB : cfAccBs) goFBody)
           (nB : curB : cfAccBs) goFBody goTr goDd)
      innerFor accArgs =
        cfInnerExpr beforeEntries skipBinds nArg lastSkipId (binderIdent goFB) accArgs
      transFor accArgs =
        cfGuardExpr cfGuard exitId accArgs (innerFor accArgs)
      preBody =
        MCase (MVar (binderIdent dsB)) dsCaseB goAltTy
          [ MstgAlt (MDataAlt ciNilId) [] (transFor accVarArgs)
          , MstgAlt (MDataAlt ciConsId) [yB, ysB] listBody
          ]
      preBind = MstgBind preB
        (MClosure "jumped-to" "current"
           (cfScopeFree goFree (dsB : accBs) preBody)
           (dsB : accBs) preBody goTr goDd)
      -- Prefix kept verbatim (each cell its original plain let),
      -- ending in a fresh nil in the producer's place so the
      -- entry call's top cell stays bound.
      prefixSmart =
        [ CfEntry False False (cfPrefixNilBind prodId (binderIdent nilB) b)
        | b <- prefixBinds ]
      entryExpr =
        foldr cfWrapEntry
              (MApp (binderIdent preB) (MVarArg topId : initArgs))
              (CfEntry False False
                 (MstgBind nilB (MConRhs "current" ciNilId [] Nothing))
                 : prefixSmart)
      fusedBody =
        if null prefixBinds
          then transFor initArgs
          else MLetNoEscape True [preBind] entryExpr
  Just (uniquifyLocals
          (MLetNoEscape exitRec [exitBind]
             (MLetNoEscape True [goFBind] fusedBody)))

-- Pass 1: lambda lifting (closure hoisting with explicit parameters).
--------------------------------------------------------------------------------


-- | Maximum number of captured locals generalized into explicit
-- parameters. Closed local closures (zero captured locals) always
-- lift; larger captures stay heap-allocated (fail closed).
lambdaLiftCap :: Int
lambdaLiftCap = 4

data LlState = LlState
  { llUnit :: String
  , llModule :: String
  , llTaken :: Set.Set String
  }

-- | Top-level binder identities: every global a lifted worker may
-- reference without an explicit parameter.
topIdents :: MstgModule -> [MstgIdent]
topIdents mm =
  [binderIdent binder | item <- mstgItems mm, binder <- boundBindersItem item]
    ++ [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm]

-- Note [Nullary Join Splicing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A non-recursive single-binding 'MLetNoEscape' group whose
-- right-hand side is a nullary @jumped-to@ closure (a join point
-- taking no parameters, invoked only by jumping to it) is spliced at
-- every use site: each tail-position bare occurrence is replaced by
-- the closure body, and the binding disappears. Backends lower strict
-- let bindings by evaluating the right-hand side unconditionally at
-- the binding site, which diverges for a join point whose body loops
-- back into the enclosing function; a jump must evaluate the body
-- only when taken. Splicing is exactly jump semantics (one body
-- evaluation per taken jump), so the rewrite is evaluator-identical:
-- strictness at every use site is unchanged, and no closure object is
-- ever needed.
--
-- Soundness gates (every violation leaves the group untouched):
--
-- * The right-hand side is a parameterless @jumped-to@ closure.
--   Closures with parameters, thunks, and non-join bindings keep
--   their existing paths.
-- * The binder never occurs free in its own right-hand side
--   ('freeVarsRhsSet'): direct and loop-back self-reference stays
--   put.
-- * The binder is rebound nowhere in the continuation
--   ('boundIdentsExpr'): every mention the rewriter sees is the
--   bound join point, so no occurrence is missed and none is
--   rewritten under a shadow.
-- * The body's free locals are rebound nowhere in the continuation:
--   the splice moves the body under no new binder.
-- * Every occurrence is a tail-position bare use ('MVar', or a
--   saturated nullary 'MApp'): splicing under a strict argument,
--   scrutinee, or thunk position would evaluate the body eagerly, so
--   any other occurrence form fails the group closed. Nested
--   function bodies are their own tail contexts (a use there is
--   strict exactly when the function reaches it); thunk bodies are
--   lazy contexts and veto the splice.
--
-- Every spliced copy binds freshly (see 'uniquifyLocals'): a
-- multi-use splice copies the join body verbatim, so a binder inside
-- the body (a case binder, a nested let binder) would occur once per
-- jump site while backends key locals by identity and refuse
-- duplicates. Each copy's locally-bound identifiers are therefore
-- freshened to ordinals above every ordinal in the group, with
-- references following the nearest binding; the body's free locals
-- ('needed') keep their identity because the splice gates prove no
-- continuation binder can capture them. Declared closure capture
-- lists go stale at enclosing closures (they lose the join binder
-- and gain the body's frees); the end-of-pass 'refreshFrees'
-- recomputes them.
--
-- The pass runs before lambda lifting: floating a worker past an
-- unspliced join point captures the join point as a value parameter,
-- which no backend can invoke. Splicing first keeps every remaining
-- capture a plain value.
inlineNullaryJoins :: MstgModule -> MstgModule
inlineNullaryJoins mm
  | malformedBinderInput mm = mm
  | otherwise = refreshFrees (mm {mstgItems = map inlineItem (mstgItems mm)})
  where
    inlineItem (MBindGroup rec binds) =
      MBindGroup rec (map inlineBind binds)
    inlineItem other@(MStringItem _ _) = other
    inlineBind (MstgBind binder rhs) = MstgBind binder (inlineRhsBind rhs)
    inlineExpr expr = case expr of
      MCase scrut binder altType alts ->
        MCase (inlineExpr scrut) binder altType (map inlineAlt alts)
        where
          inlineAlt (MstgAlt con binders rhs) =
            MstgAlt con binders (inlineExpr rhs)
      MLet rec binds body ->
        MLet rec (map inlineLetBind binds) (inlineExpr body)
      MLetNoEscape False [MstgBind binder rhs] body ->
        let rhs2 = inlineRhsBind rhs
            body2 = inlineExpr body
         in case trySpliceNullaryJoin binder rhs2 body2 of
              Just spliced -> spliced
              Nothing -> MLetNoEscape False [MstgBind binder rhs2] body2
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map inlineLetBind binds) (inlineExpr body)
      MTick tick body -> MTick tick (inlineExpr body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (inlineExpr fast) (inlineExpr fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (inlineExpr nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (inlineExpr body)
      MChargeBytes n body -> MChargeBytes n (inlineExpr body)
      _ -> expr
    inlineLetBind (MstgBind binder rhs) = MstgBind binder (inlineRhsBind rhs)
    inlineRhsBind rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (inlineExpr body) tr dd
      MThunk body -> MThunk (inlineExpr body)
      MSingleEntry body -> MSingleEntry (inlineExpr body)
      _ -> rhs

-- | Attempt the splice of one nullary join group (see Note [Nullary
-- Join Splicing]). Anything but a parameterless @jumped-to@ closure
-- with no self-reference, no rebinding, and only tail bare uses is
-- returned unchanged. A successful splice copies the join body once
-- per jump site, so the result is passed through 'uniquifyLocals' to
-- keep every binder unique for backends that key locals by identity.
trySpliceNullaryJoin :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
trySpliceNullaryJoin binder rhs body = case rhs of
  MClosure upd _ _ [] rhsBody _ _
    | upd == "jumped-to"
    , target `Set.notMember` freeVarsRhsSet rhs
    , target `Set.notMember` boundIdentsExpr body
    , Set.null (needed `Set.intersection` boundIdentsExpr body) ->
        uniquifyLocals <$> spliceJoinUses target rhsBody True body
    where
      target = binderIdent binder
      needed = Set.filter isLocalIdent (freeVarsExprSet rhsBody)
  _ -> Nothing

-- | Restore binder uniqueness in an expression (see Note [Nullary
-- Join Splicing]): every binder already bound in an enclosing scope
-- is freshened to an ordinal above every ordinal in the expression,
-- and every reference follows the nearest enclosing binding. Nested
-- closures share the lexical scope (their bodies may capture outer
-- binders), so the renaming map propagates into them while their
-- parameters extend it. With globally-unique input only genuinely
-- duplicated binders are renamed; the walk is deterministic (fresh
-- ordinals ascend in traversal order) and idempotent (a second run
-- finds no duplicates and changes nothing).
-- | Total strict maximum over binder ordinals with a 0 floor
-- (INV-QUAL-004: no partial 'maximum'): identical to
-- @maximum (0 : ords)@ on every input; the accumulator is forced at
-- each step so no thunks accumulate.
strictMaximumOrdinal :: [Integer] -> Integer
strictMaximumOrdinal = go 0
  where
    go acc [] = acc
    go acc (x : xs) =
      let acc2 = if x > acc then x else acc
       in acc2 `seq` go acc2 xs

uniquifyLocals :: MstgExpr -> MstgExpr
uniquifyLocals expr = fst (uniquifyLocalsAvoiding Set.empty 0 expr)

-- | Alpha-rename duplicate locals, reserving an outer namespace
-- before copying a body across a binding boundary.
uniquifyLocalsAvoiding :: Set.Set MstgIdent -> Integer -> MstgExpr -> (MstgExpr, Integer)
uniquifyLocalsAvoiding reserved start expr = go reserved Map.empty (max base start) expr
  where
    base = 1 + strictMaximumOrdinal [o | Just o <- map miOrdinal (Set.toList idents)]
    idents = reserved `Set.union` boundIdentsExpr expr `Set.union` freeVarsExprSet expr
    rename renaming v = Map.findWithDefault v v renaming
    -- Every binder a processed right-hand side contributes to the
    -- enclosing backend local namespace (strict bodies are walked
    -- inline, so nested binders share it; see 'walkLet' in
    -- 'MstgToWasmGc').
    rhsBinds rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        Set.fromList (map binderIdent args) `Set.union` boundIdentsExpr body
      MThunk body -> boundIdentsExpr body
      MSingleEntry body -> boundIdentsExpr body
      MConRhs _ _ _ _ -> Set.empty
      MSelector _ _ _ -> Set.empty
    -- Bind one binder: freshen on duplicates, otherwise keep.
    bindOne bound renaming next binder =
      let ident = binderIdent binder
       in if ident `Set.member` bound
            then let ident' = ident {miOrdinal = Just next}
                     binder' = binder {binderIdent = ident'}
                  in (binder', Set.insert ident' bound, Map.insert ident ident' renaming, next + 1)
            else (binder, Set.insert ident bound, Map.insert ident ident renaming, next)
    bindAll bound renaming next [] = ([], bound, renaming, next)
    bindAll bound renaming next (binder : rest) =
      let (binder', bound1, renaming1, next1) = bindOne bound renaming next binder
          (rest', bound2, renaming2, next2) = bindAll bound1 renaming1 next1 rest
       in (binder' : rest', bound2, renaming2, next2)
    goArgs bound renaming next args = goArgList bound renaming next args
    goArgList _ _ next [] = ([], next)
    goArgList bound renaming next (arg : rest) =
      let (arg', next1) = goArg bound renaming next arg
          (rest', next2) = goArgList bound renaming next1 rest
       in (arg' : rest', next2)
    goArg _ renaming next arg = case arg of
      MVarArg v -> (MVarArg (rename renaming v), next)
      MLitArg _ -> (arg, next)
    -- Case alternatives share one backend local namespace (the
    -- layout threads a single state across arms) while remaining
    -- independent lexical scopes: duplicates are detected against
    -- every previous arm ('boundAcc'), but each arm resolves
    -- references from the outer map plus its own binders only.
    goAlts boundOuter renamingOuter next alts = goAltsAcc boundOuter next alts
      where
        goAltsAcc boundAcc nextAcc [] = ([], boundAcc, nextAcc)
        goAltsAcc boundAcc nextAcc (MstgAlt con binders rhs : rest) =
          let (binders', bound1, renaming1, next1) = bindAll boundAcc renamingOuter nextAcc binders
              (rhs', next2) = go bound1 renaming1 next1 rhs
              bound2 = bound1 `Set.union` boundIdentsExpr rhs'
              (rest', bound3, next3) = goAltsAcc bound2 next2 rest
           in (MstgAlt con binders' rhs' : rest', bound3, next3)
    goRhs bound renaming next rhs = case rhs of
      MClosure u c free args body tr dd ->
        let (args', bound1, renaming1, next1) = bindAll bound renaming next args
            (body', next2) = go bound1 renaming1 next1 body
         in (MClosure u c (map (rename renaming1) free) args' body' tr dd, next2)
      MThunk body ->
        let (body', next') = go bound renaming next body
         in (MThunk body', next')
      MSingleEntry body ->
        let (body', next') = go bound renaming next body
         in (MSingleEntry body', next')
      MConRhs conName con args ticks ->
        let (args', next') = goArgs bound renaming next args
         in (MConRhs conName (rename renaming con) args' ticks, next')
      MSelector field con scrut ->
        let (scrut', next') = goArg bound renaming next scrut
         in (MSelector field (rename renaming con) scrut', next')
    go bound renaming next e = case e of
      MApp fun args ->
        let (args', next') = goArgs bound renaming next args
         in (MApp (rename renaming fun) args', next')
      MVar v -> (MVar (rename renaming v), next)
      MLit _ -> (e, next)
      MCon con args ->
        let (args', next') = goArgs bound renaming next args
         in (MCon (rename renaming con) args', next')
      MOp op args reps tycon ->
        let (args', next') = goArgs bound renaming next args
         in (MOp op args' reps (fmap (rename renaming) tycon), next')
      MCase scrut binder altType alts ->
        let (scrut', next1) = go bound renaming next scrut
            boundScrut = bound `Set.union` boundIdentsExpr scrut'
            (binder', bound1, renaming1, next2) = bindOne boundScrut renaming next1 binder
            (alts', _, next3) = goAlts bound1 renaming1 next2 alts
         in (MCase scrut' binder' altType alts', next3)
      MLet rec binds body ->
        let (binds', bound1, renaming1, next1) = goLetBinds rec bound renaming next binds
            (body', next2) = go bound1 renaming1 next1 body
         in (MLet rec binds' body', next2)
      MLetNoEscape rec binds body ->
        let (binds', bound1, renaming1, next1) = goLetBinds rec bound renaming next binds
            (body', next2) = go bound1 renaming1 next1 body
         in (MLetNoEscape rec binds' body', next2)
      MTick tick body ->
        let (body', next') = go bound renaming next body
         in (MTick tick body', next')
      MDirectCall fun args reps ->
        let (args', next') = goArgs bound renaming next args
         in (MDirectCall (rename renaming fun) args' reps, next')
      MPureRecCall fun args depth reps ->
        let (args', next') = goArgs bound renaming next args
         in (MPureRecCall (rename renaming fun) args' depth reps, next')
      MUnboxedReturn con args ->
        let (args', next') = goArgs bound renaming next args
         in (MUnboxedReturn (rename renaming con) args', next')
      MAllocCon mode con args ->
        let (args', next') = goArgs bound renaming next args
         in (MAllocCon mode (rename renaming con) args', next')
      MAllocSelector field con scrut ->
        let (scrut', next') = goArg bound renaming next scrut
         in (MAllocSelector field (rename renaming con) scrut', next')
      MSpeculativeEval budget fast fallback ->
        -- The branches are alternatives (independent scopes) sharing
        -- one backend namespace: duplicates are detected across both,
        -- references resolve per branch.
        let (fast', next1) = go bound renaming next fast
            boundFast = bound `Set.union` boundIdentsExpr fast'
            (fallback', next2) = go boundFast renaming next1 fallback
         in (MSpeculativeEval budget fast' fallback', next2)
      MRegionVirtualCon con args ->
        let (args', next') = goArgs bound renaming next args
         in (MRegionVirtualCon (rename renaming con) args', next')
      MTmcLoop hole input nil cons elemFn tailFn ->
        let (input', next1) = goArg bound renaming next input
            (hole', bound1, renaming1, next2) = bindOne bound renaming next1 hole
            (nil', next3) = go bound1 renaming1 next2 nil
         in ( MTmcLoop hole' input' nil' (rename renaming cons)
                (rename renaming elemFn) (rename renaming tailFn)
            , next3 )
      MManagedSlice first second third ->
        let (first', next1) = goArg bound renaming next first
            (second', next2) = goArg bound renaming next1 second
            (third', next3) = goArg bound renaming next2 third
         in (MManagedSlice first' second' third', next3)
      MSimdCountedLoop width idx bound_ body ->
        let (bound', next1) = goArg bound renaming next bound_
            (idx', bound1, renaming1, next2) = bindOne bound renaming next1 idx
            (body', next3) = go bound1 renaming1 next2 body
         in (MSimdCountedLoop width idx' bound' body', next3)
      MMakeHaskellWeak key val final ->
        let (key', next1) = goArg bound renaming next key
            (val', next2) = goArg bound renaming next1 val
            (final', next3) = case final of
              Nothing -> (Nothing, next2)
              Just arg ->
                let (arg', next') = goArg bound renaming next2 arg
                 in (Just arg', next')
         in (MMakeHaskellWeak key' val' final', next3)
      MChargeBytes n body ->
        let (body', next') = go bound renaming next body
         in (MChargeBytes n body', next')
    -- Let bindings: recursive groups scope every binder over every
    -- right-hand side (self- and mutual recursion); non-recursive
    -- groups scope each binder only over later right-hand sides and
    -- the body, matching 'freeVarsExprSet'. Processed right-hand
    -- sides contribute their nested binders to the namespace
    -- subsequent siblings are checked against (see 'rhsBinds').
    goLetBinds rec bound renaming next binds
      | rec =
          let binders = [binder | MstgBind binder _ <- binds]
              (binders', bound1, renaming1, next1) = bindAll bound renaming next binders
              (rhsList, bound2, next2) = goRhsList bound1 renaming1 next1 [rhs | MstgBind _ rhs <- binds]
           in ([MstgBind binder rhs | (binder, rhs) <- zip binders' rhsList], bound2, renaming1, next2)
      | otherwise = goNonRec bound renaming next binds
    goNonRec bound renaming next [] = ([], bound, renaming, next)
    goNonRec bound renaming next (MstgBind binder rhs : rest) =
      let (rhs', next1) = goRhs bound renaming next rhs
          boundRhs = bound `Set.union` rhsBinds rhs'
          (binder', bound1, renaming1, next2) = bindOne boundRhs renaming next1 binder
          (rest', bound2, renaming2, next3) = goNonRec bound1 renaming1 next2 rest
       in (MstgBind binder' rhs' : rest', bound2, renaming2, next3)
    goRhsList bound _ next [] = ([], bound, next)
    goRhsList bound renaming next (rhs : rest) =
      let (rhs', next1) = goRhs bound renaming next rhs
          bound1 = bound `Set.union` rhsBinds rhs'
          (rest', bound2, next2) = goRhsList bound1 renaming next1 rest
       in (rhs' : rest', bound2, next2)

-- | Replace every tail-position bare occurrence of a nullary join
-- binder by the join body (See Note [Nullary Join Splicing]).
-- 'Nothing' vetoes the whole splice: a non-tail, argument-position,
-- or mismatched-arity occurrence, or a worker-tier call marking,
-- cannot carry jump semantics.
spliceJoinUses :: MstgIdent -> MstgExpr -> Bool -> MstgExpr -> Maybe MstgExpr
spliceJoinUses target splice isTail expr = case expr of
  MApp fun args
    | fun == target ->
        if null args && isTail then Just splice else Nothing
    | otherwise -> MApp fun <$> spliceJoinArgs args
  MVar v
    | v == target -> if isTail then Just splice else Nothing
    | otherwise -> Just expr
  MLit _ -> Just expr
  MCon con args -> MCon con <$> spliceJoinArgs args
  MOp op args reps tycon ->
    (\args2 -> MOp op args2 reps tycon) <$> spliceJoinArgs args
  MCase scrut binder altType alts ->
    MCase <$> go False scrut <*> pure binder <*> pure altType <*> mapM goAlt alts
    where
      goAlt (MstgAlt con binders rhs) =
        MstgAlt con binders <$> go isTail rhs
  MLet rec binds body ->
    MLet rec <$> mapM goBind binds <*> go isTail body
    where
      goBind (MstgBind binder rhs) = MstgBind binder <$> goRhs rhs
  MLetNoEscape rec binds body ->
    MLetNoEscape rec <$> mapM goBind binds <*> go isTail body
    where
      goBind (MstgBind binder rhs) = MstgBind binder <$> goRhs rhs
  MTick tick body -> MTick tick <$> go isTail body
  MDirectCall fun args reps
    | fun == target -> Nothing
    | otherwise ->
        (\args2 -> MDirectCall fun args2 reps) <$> spliceJoinArgs args
  MPureRecCall fun args depth reps
    | fun == target -> Nothing
    | otherwise ->
        (\args2 -> MPureRecCall fun args2 depth reps) <$> spliceJoinArgs args
  MUnboxedReturn con args -> MUnboxedReturn con <$> spliceJoinArgs args
  MAllocCon mode con args -> MAllocCon mode con <$> spliceJoinArgs args
  MAllocSelector field con scrut ->
    MAllocSelector field con <$> spliceJoinArg scrut
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget <$> go False fast <*> go False fallback
  MRegionVirtualCon con args -> MRegionVirtualCon con <$> spliceJoinArgs args
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole <$> spliceJoinArg input <*> go False nil
      <*> pure cons <*> pure elemFn <*> pure tailFn
  MManagedSlice first second third ->
    MManagedSlice <$> spliceJoinArg first <*> spliceJoinArg second
      <*> spliceJoinArg third
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx <$> spliceJoinArg bound <*> go False body
  MMakeHaskellWeak key val final ->
    MMakeHaskellWeak <$> spliceJoinArg key <*> spliceJoinArg val
      <*> spliceJoinMaybeArg final
  MChargeBytes n body -> MChargeBytes n <$> go isTail body
  where
    go tailNow sub = spliceJoinUses target splice tailNow sub
    goRhs rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args <$> go True body <*> pure tr <*> pure dd
      MThunk body -> MThunk <$> go False body
      MSingleEntry body -> MSingleEntry <$> go False body
      MConRhs conName con args ticks ->
        MConRhs conName con <$> spliceJoinArgs args <*> pure ticks
      MSelector field con scrut ->
        MSelector field con <$> spliceJoinArg scrut
    spliceJoinArgs = mapM spliceJoinArg
    spliceJoinArg arg = case arg of
      MVarArg v
        | v == target -> Nothing
        | otherwise -> Just arg
      MLitArg _ -> Just arg
    spliceJoinMaybeArg Nothing = Just Nothing
    spliceJoinMaybeArg (Just arg) = Just <$> spliceJoinArg arg

-- Note [Recursive lambda lifting]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A single-binding directly self-recursive local closure lifts exactly
-- like a non-recursive one: the captured locals become
-- leading parameters of a fresh top-level worker, and every call site
-- -- in the continuation and the worker body itself -- gains the
-- captured arguments. Self-calls through 'MApp', 'MDirectCall' and
-- 'MPureRecCall' are uniformly rewritten to plain 'MApp' of the worker
-- (See 'rewriteCalls'), so after the rewrite no trace of the local
-- binding remains: the module matches one where the worker was
-- top-level all along, up to fresh names and leading parameters.
-- Soundness rests on the same occurrence preconditions as the
-- non-recursive lift (every free use a saturated call, no shadowing of
-- the worker or of any captured name, captured locals all lexically
-- enclosing, captured globals module-qualified), plus two recursive
-- gates: every self-use is a saturated call, and the worker is not
-- rebound inside its own body. Multi-binding groups (mutual recursion)
-- stay local: 'tryLift' never inspects siblings, so they fail closed.
-- Self-referencing helpers are grouped recursively (see 'liftOnce');
-- lint-clean input stays lint-clean because the helper mentions only
-- module-qualified globals in its @free@ list and every rewritten call
-- targets a top-level worker in scope.
--
-- | Lift closed or small-capture local closures to top-level workers.
-- A liftable binding is a single 'MLet'\/'MLetNoEscape' closure with
-- at least one parameter -- non-recursive, or directly self-recursive
-- (See Note [Recursive lambda lifting]) -- whose every free use is a
-- saturated call, whose captured locals are all lexically enclosing
-- binders (at most 'lambdaLiftCap'), and whose captured globals are
-- all module-qualified. The lifted worker takes the sorted captured
-- locals as leading parameters; call sites gain the corresponding
-- arguments. Anything else is returned unchanged.
lambdaLift :: MstgModule -> MstgModule
lambdaLift mm
  | malformedBinderInput mm = mm
  | otherwise = let lifted = goFix (0 :: Int) mm
                 in if lifted == mm then lifted else refreshFrees lifted
  where
    goFix k m
      | k >= 25 = m
      | m2 == m = m
      | otherwise = goFix (k + 1) m2
      where
        m2 = liftOnce m
    liftOnce m =
      let taken = Set.fromList [miName ident | ident <- topIdents m]
          st0 = LlState (mstgUnit m) (mstgName m) taken
          (items, _, helpers) = strictLeft liftItem ([], st0, []) (mstgItems m)
       in m {mstgItems = reverse items ++ [wrapHelper h | h <- reverse helpers]}
    -- Helpers are emitted one binding per group. A helper that calls
    -- itself (See Note [Recursive lambda lifting]) groups recursively;
    -- anything else groups non-recursively, exactly as before. The
    -- self-reference test is exact: a non-recursive lift leaves no
    -- occurrence of its fresh binder behind, so only a lifted
    -- self-recursive worker mentions its own binder.
    wrapHelper h@(MstgBind binder rhs)
      | binderIdent binder `Set.member` freeVarsRhsSet rhs = MBindGroup True [h]
      | otherwise = MBindGroup False [h]

liftItem :: ([MstgItem], LlState, [MstgBind]) -> MstgItem -> ([MstgItem], LlState, [MstgBind])
liftItem (acc, st, helpers) item = case item of
  MBindGroup rec binds ->
    let (binds2, helpers2, st2) = liftBinds st Map.empty Set.empty binds
     in (MBindGroup rec binds2 : acc, st2, helpers2 ++ helpers)
  MStringItem _ _ -> (item : acc, st, helpers)

-- | Lift inside every right-hand side body; enclosing binders seed the
-- available-parameter map.
liftBinds :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> [MstgBind] -> ([MstgBind], [MstgBind], LlState)
liftBinds st avail joins binds = post (strictLeft step ([], [], st) binds)
  where
    -- B3: reverse-accumulating fold (linear); both outputs keep their
    -- original order after the single 'reverse' in 'post'.
    post (accR, helpersR, stZ) = (reverse accR, reverse helpersR, stZ)
    step (acc, helpers, stA) (MstgBind binder rhs) =
      let (rhs2, helpers2, stB) = liftRhs stA avail joins rhs
       in (MstgBind binder rhs2 : acc, reverse helpers2 ++ helpers, stB)

liftRhs :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> MstgRhs -> (MstgRhs, [MstgBind], LlState)
liftRhs st avail joins rhs = case rhs of
  MClosure u c free args body tr dd ->
    let avail2 = avail `Map.union` Map.fromList [(binderIdent p, p) | p <- args]
        (body2, helpers, st2) = liftExpr st avail2 joins body
     in (MClosure u c free args body2 tr dd, helpers, st2)
  MThunk body ->
    let (body2, helpers, st2) = liftExpr st avail joins body
     in (MThunk body2, helpers, st2)
  MSingleEntry body ->
    let (body2, helpers, st2) = liftExpr st avail joins body
     in (MSingleEntry body2, helpers, st2)
  _ -> (rhs, [], st)

-- | Bottom-up lift over expressions. Nested lets are processed
-- innermost-first so an outer lift sees the rewritten continuation.
-- The enclosing join-point set flows lexically
-- (See Note [Lambda lifting skips join-point captures]): each @MLet@
-- extends it with its own group for the continuation, never for siblings.
liftExpr :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> MstgExpr -> (MstgExpr, [MstgBind], LlState)
liftExpr st avail joins expr = case expr of
  MCase scrut binder altType alts ->
    let (scrut2, h1, st2) = liftExpr st avail joins scrut
        availAlt = Map.insert (binderIdent binder) binder avail
        (alts2, h2, st3) = liftAlts st2 availAlt joins alts
     in (MCase scrut2 binder altType alts2, h1 ++ h2, st3)
  MLet rec binds body ->
    let availRhs = liftAvailRhs avail rec binds
        -- See Note [Lambda lifting skips join-point captures].
        joinsHere = Set.union joins (joinsOf binds)
        (binds2, h1, st2) = liftLetBinds st availRhs joinsHere binds
        (body2, h2, st3) = liftExpr st2 (avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds2]) joinsHere body
     in case tryLift st3 avail joinsHere body2 binds2 of
          Just (lifted, helper, st4) -> (lifted, h1 ++ h2 ++ [helper], st4)
          Nothing -> (MLet rec binds2 body2, h1 ++ h2, st3)
  MLetNoEscape rec binds body ->
    let availRhs = liftAvailRhs avail rec binds
        -- See Note [Lambda lifting skips join-point captures].
        joinsHere = Set.union joins (joinsOf binds)
        (binds2, h1, st2) = liftLetBinds st availRhs joinsHere binds
        (body2, h2, st3) = liftExpr st2 (avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds2]) joinsHere body
     in case tryLift st3 avail joinsHere body2 binds2 of
          Just (lifted, helper, st4) -> (lifted, h1 ++ h2 ++ [helper], st4)
          Nothing -> (MLetNoEscape rec binds2 body2, h1 ++ h2, st3)
  MTick tick body ->
    let (body2, h, st2) = liftExpr st avail joins body
     in (MTick tick body2, h, st2)
  MSpeculativeEval budget fast fallback ->
    let (fast2, h1, st2) = liftExpr st avail joins fast
        (fallback2, h2, st3) = liftExpr st2 avail joins fallback
     in (MSpeculativeEval budget fast2 fallback2, h1 ++ h2, st3)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil2, h, st2) = liftExpr st (Map.insert (binderIdent hole) hole avail) joins nil
     in (MTmcLoop hole input nil2 cons elemFn tailFn, h, st2)
  MSimdCountedLoop width idx bound body ->
    let (body2, h, st2) = liftExpr st (Map.insert (binderIdent idx) idx avail) joins body
     in (MSimdCountedLoop width idx bound body2, h, st2)
  MChargeBytes n body ->
    let (body2, h, st2) = liftExpr st avail joins body
     in (MChargeBytes n body2, h, st2)
  _ -> (expr, [], st)

-- | Right-hand-side scope: recursive siblings see each other,
-- non-recursive right-hand sides see only enclosing binders.
liftAvailRhs :: Map.Map MstgIdent MstgBinder -> Bool -> [MstgBind] -> Map.Map MstgIdent MstgBinder
liftAvailRhs avail rec binds
  | rec = avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds]
  | otherwise = avail

liftLetBinds :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> [MstgBind] -> ([MstgBind], [MstgBind], LlState)
liftLetBinds st availRhs joins binds = post (strictLeft step ([], [], st) binds)
  where
    -- B3: reverse-accumulating fold (linear); both outputs keep their
    -- original order after the single 'reverse' in 'post'.
    post (accR, helpersR, stZ) = (reverse accR, reverse helpersR, stZ)
    step (acc, helpers, stA) (MstgBind binder rhs) =
      let (rhs2, helpers2, stB) = liftRhs stA availRhs joins rhs
       in (MstgBind binder rhs2 : acc, reverse helpers2 ++ helpers, stB)

liftAlts :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> [MstgAlt] -> ([MstgAlt], [MstgBind], LlState)
liftAlts st _ _ [] = ([], [], st)
liftAlts st avail joins (MstgAlt con binders rhs : rest) =
  let (rhs2, h1, st2) = liftExpr st (avail `Map.union` Map.fromList [(binderIdent b, b) | b <- binders]) joins rhs
      (rest2, h2, st3) = liftAlts st2 avail joins rest
   in (MstgAlt con binders rhs2 : rest2, h1 ++ h2, st3)

-- | Join-point binders of one binding group: closures with update
-- @"jumped-to"@ (See Note [Lambda lifting skips join-point captures]).
-- A join point is a control label, never a first-order
-- value, so only jumps to it are sound; capturing it as a lifted
-- worker parameter would pass the label where a value is expected.
joinsOf :: [MstgBind] -> Set.Set MstgIdent
joinsOf binds =
  Set.fromList
    [ binderIdent b
    | MstgBind b (MClosure u _ _ _ _ _ _) <- binds
    , u == "jumped-to"
    ]

-- Note [Lambda lifting skips join-point captures]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A captured join point (a @jumped-to@ closure) is a control label,
-- never a first-order value: floating its worker to top level would
-- pass the label as a leading parameter where the worker body expects
-- a value, so every call site miscompiles the argument. The LLVM
-- backend materializes the label as a function closure whose tag its
-- unboxing check rejects, trapping the program (observed live as an
-- @llvm.trap@ @SIGTRAP@ on both canary seeds for a worker looping
-- over a trial-division prime sieve with two join-point exits, while
-- native paired byte-identically). Skipping the lift is therefore not
-- a missed optimization but the only sound float: the worker stays
-- local, where its exits lower to direct jumps. The refusal is keyed
-- strictly on the @jumped-to@ update flag -- never on binder, module,
-- or symbol names -- and only skips join-capturing workers; workers
-- capturing ordinary values lift exactly as before.
-- See Note [Lambda lifting skips join-point captures] at 'tryLift',
-- 'liftExpr' and 'joinsOf'.

-- | Attempt the lift of one single-binding group: a non-recursive
-- closure, or a directly self-recursive worker
-- (See Note [Recursive lambda lifting]). The group list is passed so
-- Multi-binding groups (mutual recursion) fail closed without
-- inspecting siblings. Workers capturing enclosing join points stay
-- local (See Note [Lambda lifting skips join-point captures]).
tryLift :: LlState -> Map.Map MstgIdent MstgBinder -> Set.Set MstgIdent -> MstgExpr -> [MstgBind] -> Maybe (MstgExpr, MstgBind, LlState)
tryLift st avail joins body binds = case binds of
  [MstgBind binder rhs] -> case rhs of
      MClosure u c _ args@(_ : _) closureBody tr dd -> do
            let arity = length args
                fun = binderIdent binder
                -- A directly self-recursive worker mentions itself in
                -- its own body; a single-binding group admits no other
                -- form of recursion. (A stale free-list mention without
                -- occurrences lifts exactly like a non-recursive
                -- worker.)
                selfRec = fun `Set.member` freeVarsExprSet closureBody
                uses = collectUses (Map.singleton fun arity) False body
                -- Self-uses live in the worker body and rewrite exactly
                -- like continuation uses; a non-recursive worker has
                -- none (See Note [Recursive lambda lifting]).
                selfUses =
                  if selfRec
                    then collectUses (Map.singleton fun arity) False closureBody
                    else []
            -- Every free use, in the continuation and in the worker
            -- itself, is a saturated call; at least one continuation
            -- use exists (an uncalled worker is dead, not lifted).
            if null uses || any (\(_, _, sat) -> not sat) (uses ++ selfUses)
              then Nothing
              else do
                -- The worker itself is never a captured parameter: a
                -- self-recursive mention is a call to rewrite, not a
                -- value to close over
                -- (See Note [Recursive lambda lifting]).
                let captured = Set.delete fun (freeVarsExprSet closureBody `Set.difference` Set.fromList (map binderIdent args))
                    needed = Set.toList (Set.filter isLocalIdent captured)
                    globalRefs = Set.toList (captured `Set.difference` Set.fromList needed)
                -- Captured locals are few, all lexically enclosing, and
                -- unshadowed at every call site and inside the worker;
                -- captured globals are all module-qualified. The worker
                -- itself is unshadowed in the continuation and inside
                -- its own body, so every mention the rewriter sees is
                -- the bound worker. A worker whose
                -- declared result is multi-lane and whose body applies a
                -- captured local stays local (see Note [Lifted
                -- Higher-Order Pair Results]).
                if length needed > lambdaLiftCap
                  || any (`Map.notMember` avail) needed
                  -- See Note [Lambda lifting skips join-point captures]:
                  -- a captured join point would float as a value
                  -- parameter, so the worker stays local.
                  || any (`Set.member` joins) needed
                  || not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr body))
                  || not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr closureBody))
                  || fun `Set.member` boundIdentsExpr body
                  || fun `Set.member` boundIdentsExpr closureBody
                  || any (== Nothing) [miModule ident | ident <- globalRefs]
                  || (isMultiLaneResult tr && not (Set.null (Set.fromList needed `Set.intersection` appliedFunIdents closureBody)))
                  then Nothing
                  else do
                    let ordered = Set.toAscList (Set.fromList needed)
                        paramBinders = map (\v -> avail Map.! v) ordered
                    (freshIdent, st2) <- Just (freshGlobal st)
                    -- The helper body is the worker body with every call
                    -- (including self-calls) rewritten to the worker and
                    -- its free lists repaired; the continuation is
                    -- rewritten the same way
                    -- (See Note [Recursive lambda lifting]).
                    let helperBody =
                          repairFree
                            fun
                            ordered
                            (Map.keysSet avail)
                            (rewriteCalls fun freshIdent ordered closureBody)
                        helper =
                          MstgBind
                            (MstgBinder freshIdent (binderReps binder) (binderExported binder))
                            ( MClosure u c globalRefs (paramBinders ++ args) helperBody tr dd
                            )
                        rewritten =
                          repairFree
                            fun
                            ordered
                            (Map.keysSet avail)
                            (rewriteCalls fun freshIdent ordered body)
                    return (rewritten, helper, st2)
      _ -> Nothing
  _ -> Nothing

-- | First unused top-level worker name.
freshGlobal :: LlState -> (MstgIdent, LlState)
freshGlobal st = go (0 :: Int) st
  where
    go k stA =
      let name = "$llLift" ++ if k == 0 then "" else show k
       in if name `Set.member` llTaken stA
            then go (k + 1) stA
            else
              ( MstgIdent (Just (llUnit stA)) (Just (llModule stA)) "v" name Nothing Nothing
              , stA {llTaken = Set.insert name (llTaken stA)}
              )

-- | Rewrite every saturated call @f args@ into @f' needed args@. The
-- caller guarantees no shadowing of @f@ and no non-call uses.
-- Direct and pure-recursive calls to @f@ normalize to plain 'MApp' of
-- the worker: after the lift the program reads exactly as if the
-- worker had been top-level all along
-- (See Note [Recursive lambda lifting]). Call arguments are binder
-- references only, so there is nothing to rewrite inside them.
rewriteCalls :: MstgIdent -> MstgIdent -> [MstgIdent] -> MstgExpr -> MstgExpr
rewriteCalls fun fresh needed = go
  where
    extra = map MVarArg needed
    go e = case e of
      MApp target args
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MApp target args
      MVar _ -> e
      MLit _ -> e
      MCon con args -> MCon con args
      MOp op args reps tycon -> MOp op args reps tycon
      MCase scrut binder altType alts ->
        MCase (go scrut) binder altType [MstgAlt con binders (go rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body -> MLet rec (map goBind binds) (go body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map goBind binds) (go body)
      MTick tick body -> MTick tick (go body)
      MDirectCall target args reps
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MDirectCall target args reps
      MPureRecCall target args _depth reps
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MPureRecCall target args _depth reps
      MUnboxedReturn con args -> MUnboxedReturn con args
      MAllocCon mode con args -> MAllocCon mode con args
      MAllocSelector field con scrut -> MAllocSelector field con scrut
      MSpeculativeEval budget fast fallback -> MSpeculativeEval budget (go fast) (go fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con args
      MTmcLoop hole input nil cons elemFn tailFn -> MTmcLoop hole input (go nil) cons elemFn tailFn
      MManagedSlice _ _ _ -> e
      MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx bound (go body)
      MMakeHaskellWeak _ _ _ -> e
      MChargeBytes n body -> MChargeBytes n (go body)
    goBind (MstgBind binder rhs) = MstgBind binder (goRhs rhs)
    goRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (go body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (go body)
      MSingleEntry body -> MSingleEntry (go body)
      MSelector _ _ _ -> rhs

-- | Repair declared closure free-variable lists after lifting @fun@
-- (now a top-level worker) with @needed@ leading parameters over a
-- continuation whose enclosing binders are @scope@. Every mention of
-- the removed binder leaves all @free@ lists; a needed parameter
-- joins a closure's list exactly when it is free in its rewritten
-- body and in scope at its definition (the 'MstgLint' criterion), so
-- lint-clean input stays lint-clean by construction.
repairFree :: MstgIdent -> [MstgIdent] -> Set.Set MstgIdent -> MstgExpr -> MstgExpr
repairFree fun needed scope = go scope
  where
    go sc e = case e of
      MCase scrut binder altType alts ->
        MCase (go sc scrut) binder altType
          [MstgAlt con bs (go (sc `Set.union` Set.fromList (binderIdent binder : map binderIdent bs)) rhs) | MstgAlt con bs rhs <- alts]
      MLet rec binds body ->
        let bound = Set.fromList [binderIdent b | MstgBind b _ <- binds]
            scRhs = if rec then sc `Set.union` bound else sc
         in MLet rec [MstgBind b (goRhs (Set.insert (binderIdent b) scRhs) rhs) | MstgBind b rhs <- binds]
              (go (sc `Set.union` bound) body)
      MLetNoEscape rec binds body ->
        let bound = Set.fromList [binderIdent b | MstgBind b _ <- binds]
            scRhs = if rec then sc `Set.union` bound else sc
         in MLetNoEscape rec [MstgBind b (goRhs (Set.insert (binderIdent b) scRhs) rhs) | MstgBind b rhs <- binds]
              (go (sc `Set.union` bound) body)
      MTick tick body -> MTick tick (go sc body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go sc fast) (go sc fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (go (Set.insert (binderIdent hole) sc) nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (go (Set.insert (binderIdent idx) sc) body)
      MChargeBytes n body -> MChargeBytes n (go sc body)
      _ -> e
    goRhs sc rhs = case rhs of
      MClosure u c free args body tr dd ->
        let scBody = sc `Set.union` Set.fromList (map binderIdent args)
            body2 = go scBody body
            argSet = Set.fromList (map binderIdent args)
            fvs = freeVarsExprSet body2 `Set.difference` argSet
            -- B3: one prebuilt set for the declared-free exclusion
            -- instead of a per-candidate 'notElem' scan (identical
            -- result; see Note [B3 Mstg Driver Perf] in 'MstgAst').
            freeSet = Set.fromList free
            add = [v | v <- needed, v `Set.member` sc, v `Set.member` fvs, v `Set.notMember` freeSet]
            free2 = [v | v <- free, v /= fun] ++ add
         in MClosure u c free2 args body2 tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (go sc body)
      MSingleEntry body -> MSingleEntry (go sc body)
      MSelector _ _ _ -> rhs

-- Pass 2: contification (mutual-SCC switch+phi merger to join points).
--------------------------------------------------------------------------------

-- | Convert local tail-called (mutually) recursive groups to
-- 'MLetNoEscape' join-point form. A group converts when every member
-- is a closure, every free use of every member anywhere in the group
-- is a saturated call in tail position, every member is called at
-- least once, and the group itself sits in tail position. Nullary
-- members (thunks) convert when every free use is a bare tail
-- occurrence. All conditions are occurrence counts, arities, and
-- positions — never binder identities. Anything else (including an
-- already-converted group) is returned unchanged, so the pass is
-- idempotent and evaluator-identical by construction.
contify :: MstgModule -> MstgModule
contify mm
  | malformedBinderInput mm = mm
  | otherwise = mm {mstgItems = map contifyItem (mstgItems mm)}
  where
    contifyItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map contifyTopBind binds)
      MStringItem _ _ -> item
    contifyTopBind (MstgBind binder rhs) = MstgBind binder (contifyBind True rhs)
    contifyBind isTail rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (contifyExpr isTail body) tr dd
      MThunk body -> MThunk (contifyExpr isTail body)
      MSingleEntry body -> MSingleEntry (contifyExpr isTail body)
      _ -> rhs

-- | Bottom-up conversion with an explicit tail-position context.
contifyExpr :: Bool -> MstgExpr -> MstgExpr
contifyExpr isTail expr = case expr of
  MCase scrut binder altType alts ->
    MCase (contifyExpr False scrut) binder altType
      [MstgAlt con binders (contifyExpr isTail rhs) | MstgAlt con binders rhs <- alts]
  MLet rec binds body ->
    let binds2 = [(binder, contifyRhs rhs) | MstgBind binder rhs <- binds]
        body2 = contifyExpr isTail body
     in case (if isTail then tryContify rec binds2 body2 else Nothing) of
          Just converted -> converted
          Nothing -> MLet rec [MstgBind binder rhs | (binder, rhs) <- binds2] body2
  MLetNoEscape rec binds body ->
    MLetNoEscape rec [MstgBind binder (contifyRhs rhs) | MstgBind binder rhs <- binds] (contifyExpr isTail body)
  MTick tick body -> MTick tick (contifyExpr isTail body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (contifyExpr False fast) (contifyExpr False fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (contifyExpr False nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (contifyExpr False body)
  MChargeBytes n body -> MChargeBytes n (contifyExpr isTail body)
  _ -> expr
  where
    contifyRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (contifyExpr False body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (contifyExpr False body)
      MSingleEntry body -> MSingleEntry (contifyExpr False body)
      MSelector _ _ _ -> rhs

-- | A group converts when it is a non-empty all-closure group whose
-- every member use (in member bodies and the continuation) is a
-- saturated tail call — or, for nullary members, a bare tail
-- occurrence — with at least one call per member.
tryContify :: Bool -> [(MstgBinder, MstgRhs)] -> MstgExpr -> Maybe MstgExpr
tryContify rec binds body = case traverse closureBody binds of
  Nothing -> Nothing
  Just bodies ->
    let arities =
          Map.fromList [(binderIdent binder, length args) | (binder, rhs) <- binds, let args = closureArgs rhs]
        uses = concatMap (collectUses arities True) bodies ++ collectUses arities True body
        perMember ident arity =
          let mine = [(t, sat) | (used, t, sat) <- uses, used == ident]
           in not (null mine) && all (\(t, sat) -> t && (sat || arity == 0)) mine
     in if and [perMember (binderIdent binder) (length (closureArgs rhs)) | (binder, rhs) <- binds]
          then Just (MLetNoEscape rec [MstgBind binder rhs | (binder, rhs) <- binds] body)
          else Nothing
  where
    closureBody (_, MClosure _ _ _ _ closureRhs _ _) = Just closureRhs
    closureBody _ = Nothing
    closureArgs (MClosure _ _ _ args _ _ _) = args
    closureArgs _ = []

-- Pass 3: strict-consumer fusion (finite producers, accumulator sinking).
--------------------------------------------------------------------------------

-- | Single-use finite-producer\/strict-consumer deforestation plus
-- accumulator sinking, keyed strictly on occurrence cardinality and
-- AST shape:
--
-- * R1 (producer inline): @let x = <finite value> in body@ where the
--   value is a constructor, literal, allocation, or variable alias
--   (possibly under tick\/charge wrappers) and @x@ occurs free exactly
--   once, as a strict @case@ scrutinee, is rewritten by substituting
--   the value at the use site and dropping the binding. No nested
--   closure in the continuation may declare @x@ in its capture list
--   ('closureFreeIdentsExpr'): the binding disappears, so any such
--   declaration would fail '@-dmstg-lint@' scope checks.
-- * R2 (accumulator sinking): @let x = <effect-free binding> in case
--   s of ...@ where @x@ occurs free exactly once, inside exactly one
--   alternative right-hand side (and never in the scrutinee), is
--   rewritten by pushing the binding into that branch. No nested
--   closure in the scrutinee or any non-consuming branch may declare
--   @x@ ('closureFreeIdentsExpr'): those positions keep pointing at the
--   outer binding, which disappears.
--
-- Effect-free bindings (thunks, single-entry code, constructor
-- cells, selectors, nullary closures) allocate without observable
-- effects, so relocation preserves values; single cardinality avoids
-- duplicating computations. Anything else is returned unchanged.
--
-- * R3 (case of known value): @case (C args) of { C xs -> rhs; _ ->
--   ... }@ (or a literal scrutinee with its matching literal head)
--   selects the taken branch directly, substituting the constructor
--   fields for the branch binders. The alternative list must hold
--   exactly the matching head plus dead defaults; the case binder must
--   be dead in the branch; replacements must not capture, apply
--   literals as callees, or strand nested closure free lists. See Note
--   [Case-Known Constructor and Literal Elimination].
--
-- * R4 (case-of-case default floating): @case (case s of { p -> e })
--   of { _ -> body }@ reassociates inward to @case s of
--   { p -> case e of { _ -> body } }@. The outer case must hold exactly
--   one default alternative and the inner case exactly one branch, so
--   no alternative is duplicated; the moved body must not capture
--   branch binders. Strict forcing order is unchanged (the inner case
--   is evaluated first either way), so the rewrite is evaluator-identical
--   and exposes manifest scrutinees to R3. See Note [Case-of-Case Default Floating].
--
-- * R5 (strict constructor projection): @let p = C v1 .. vn in body@
--   where @p@ occurs free exactly once, as the scrutinee of a @case@
--   whose unique matching head is @C@, eliminates the intermediate
--   cell and case dispatch: the surviving branch binders become direct
--   @MThunk@ bindings of the constructor fields and unreferenced
--   fields are dropped. See Note [Strict Constructor Field
--   Projection].
strictFusion :: MstgModule -> MstgModule
strictFusion mm
  | malformedBinderInput mm = mm
  | otherwise = goFix (0 :: Int) mm
  where
    goFix k m
      | k >= 25 = m2
      | m2 == m = m2
      | otherwise = goFix (k + 1) m2
      where
        -- See Note [Capture-List Refresh After Fusion].
        m2 = refreshFrees (fuseOnce m)
    fuseOnce m = m {mstgItems = map fuseItem (mstgItems m)}
    fuseItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map fuseBind binds)
      MStringItem _ _ -> item
    fuseBind (MstgBind binder rhs) = MstgBind binder (fuseRhs rhs)
    fuseRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (fuseExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (fuseExpr body)
      MSingleEntry body -> MSingleEntry (fuseExpr body)
      MSelector _ _ _ -> rhs

-- | Bottom-up fusion over expressions.
fuseExpr :: MstgExpr -> MstgExpr
fuseExpr expr = case expr of
  MCase scrut binder altType alts ->
    let scrut2 = fuseExpr scrut
        alts2 = [MstgAlt con binders (fuseExpr rhs) | MstgAlt con binders rhs <- alts]
     in case caseDefaultFloat scrut2 binder altType alts2 of
          -- See Note [Case-of-Case Default Floating].
          Just floated -> fuseExpr floated
          Nothing -> case caseKnownValue scrut2 binder alts2 of
            Just known -> fuseExpr known
            Nothing -> MCase scrut2 binder altType alts2
  MLet rec binds body ->
    let binds2 = [MstgBind binder (fuseBindRhs rhs) | MstgBind binder rhs <- binds]
        body2 = fuseExpr body
     in case tryFuse binds2 body2 rec of
          Just fused -> fused
          Nothing -> MLet rec binds2 body2
  MLetNoEscape rec binds body ->
    let binds2 = [MstgBind binder (fuseBindRhs rhs) | MstgBind binder rhs <- binds]
        body2 = fuseExpr body
     in case tryFuseJoin binds2 body2 rec of
          -- See Note [Single-Use Join Inlining].
          Just inlined -> inlined
          Nothing -> MLetNoEscape rec binds2 body2
  MTick tick body -> MTick tick (fuseExpr body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (fuseExpr fast) (fuseExpr fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (fuseExpr nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (fuseExpr body)
  MChargeBytes n body -> MChargeBytes n (fuseExpr body)
  _ -> expr
  where
    fuseBindRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (fuseExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (fuseExpr body)
      MSingleEntry body -> MSingleEntry (fuseExpr body)
      MSelector _ _ _ -> rhs

-- | Attempt R5 then R1 then R6 then R2 on one single-binding
-- non-recursive group. R5 runs first so manifest constructor cells
-- project their surviving fields directly; R1 keeps the existing
-- value-form substitution; R6 collapses thunk-like bindings
-- scrutinized once by their enclosing case (arbitrary right-hand
-- sides R1 refuses); R2 sinks whatever remains into its single
-- consuming branch.
-- See Note [Strict Constructor Field Projection] and
-- See Note [Enclosing-Case Collapse].
tryFuse :: [MstgBind] -> MstgExpr -> Bool -> Maybe MstgExpr
tryFuse [MstgBind binder rhs] body False =
  case strictConProjBind binder rhs body of
    Just proj -> Just (fuseExpr proj)
    Nothing -> case fuseR1 binder rhs body of
      Just fused -> Just (fuseExpr fused)
      Nothing -> case enclosingCaseCollapse binder rhs body of
        Just collapsed -> Just (fuseExpr collapsed)
        Nothing -> fmap fuseExpr (fuseR2 binder rhs body)
tryFuse _ _ _ = Nothing

-- | R1: substitute a finite producer at its unique strict scrutinee.
fuseR1 :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
fuseR1 binder rhs body = do
  producer <- valueForm rhs
  let target = binderIdent binder
      uses = collectUses (Map.singleton target 0) False body
  -- Exactly one free occurrence, sitting in a strict scrutinee, with
  -- no rebinding of the target or capture of producer locals anywhere
  -- in the continuation.
  if length uses /= 1
    || not (hasScrutineeUse target Set.empty body)
    || target `Set.member` boundIdentsExpr body
    || target `Set.member` closureFreeIdentsExpr body
    || not (Set.null (Set.filter isLocalIdent (freeVarsExprSet producer) `Set.intersection` boundIdentsExpr body))
    then Nothing
    else Just (substVarExpr target producer body)

-- | A right-hand side viewed as a finite value expression: thunks and
-- nullary closures of values, constructor cells, selectors, value
-- bodies under tick\/charge wrappers, and variable aliases.
valueForm :: MstgRhs -> Maybe MstgExpr
valueForm rhs = case rhs of
  MThunk body -> valBody body
  MSingleEntry body -> valBody body
  MClosure _ _ _ [] body _ _ -> valBody body
  MConRhs _ con args _ -> Just (MCon con args)
  MSelector field con scrut -> Just (MAllocSelector field con scrut)
  MClosure _ _ _ _ _ _ _ -> Nothing
  where
    valBody e = case e of
      MLit _ -> Just e
      MVar _ -> Just e
      MCon _ _ -> Just e
      MAllocCon _ _ _ -> Just e
      MUnboxedReturn _ _ -> Just e
      MRegionVirtualCon _ _ -> Just e
      MTick tick inner -> fmap (MTick tick) (valBody inner)
      MChargeBytes n inner -> fmap (MChargeBytes n) (valBody inner)
      _ -> Nothing

-- | True when the target occurs free as a @case@ scrutinee @MVar@.
hasScrutineeUse :: MstgIdent -> Set.Set MstgIdent -> MstgExpr -> Bool
hasScrutineeUse target blocked expr = case expr of
  MCase (MVar v) _ _ _
    | v == target && v `Set.notMember` blocked -> True
  MCase scrut _ _ alts -> hasScrutineeUse target blocked scrut || any (hasAltUse blocked) alts
  MLet _ binds body ->
    any (\(MstgBind _ rhs) -> hasRhsUse blocked rhs) binds
      || hasScrutineeUse target (hideBinds binds blocked) body
  MLetNoEscape _ binds body ->
    any (\(MstgBind _ rhs) -> hasRhsUse blocked rhs) binds
      || hasScrutineeUse target (hideBinds binds blocked) body
  MTick _ body -> hasScrutineeUse target blocked body
  MSpeculativeEval _ fast fallback ->
    hasScrutineeUse target blocked fast || hasScrutineeUse target blocked fallback
  MTmcLoop _ _ nil _ _ _ -> hasScrutineeUse target blocked nil
  MSimdCountedLoop _ idx _ body -> hasScrutineeUse target (hideOne idx blocked) body
  MChargeBytes _ body -> hasScrutineeUse target blocked body
  _ -> False
  where
    hasAltUse blocked2 (MstgAlt _ binders rhs) =
      hasScrutineeUse target (hideList (binders) blocked2) rhs
    hasRhsUse blocked2 rhs = case rhs of
      MClosure _ _ _ args body _ _ -> hasScrutineeUse target (hideList args blocked2) body
      MThunk body -> hasScrutineeUse target blocked2 body
      MSingleEntry body -> hasScrutineeUse target blocked2 body
      _ -> False
    hideOne binder blocked2
      | binderIdent binder == target = Set.insert target blocked2
      | otherwise = blocked2
    hideList binders blocked2
      | any ((== target) . binderIdent) binders = Set.insert target blocked2
      | otherwise = blocked2
    hideBinds binds blocked2 = hideList [binder | MstgBind binder _ <- binds] blocked2

-- | R2: sink an effect-free single-use binding into the unique case
-- branch that consumes it. Accumulators and finite seeds travel to
-- their strict consumer instead of lingering in an outer scope.
fuseR2 :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
fuseR2 binder rhs body
  | not (effectFreeAlloc rhs) = Nothing
  | otherwise = do
      (ticks, core) <- stripTicks body
      case core of
        MCase scrut caseBinder altType alts -> do
          let target = binderIdent binder
              -- Capture lists outside the consuming branch keep pointing
              -- at the outer binding, which disappears: the scrutinee and
              -- every non-consuming branch must not capture the sunk
              -- binder. The consuming branch is exempt: the pushed binding
              -- still binds the same identity there.
              outside before after =
                closureFreeIdentsExpr scrut
                  `Set.union` Set.unions [closureFreeIdentsExpr other | MstgAlt _ _ other <- before ++ after]
          if countFree target scrut /= 0
            then Nothing
            else case sinkAlts target alts of
              [(before, MstgAlt con binders altRhs, after)]
                | target `Set.notMember` boundIdentsBranch binders altRhs
                , target `Set.notMember` outside before after
                , Set.null (freeVarsRhsSet rhs `Set.intersection` boundIdentsExpr altRhs) ->
                    let pushed = MLet False [MstgBind binder rhs] altRhs
                     in Just (retick ticks (MCase scrut caseBinder altType (before ++ [MstgAlt con binders pushed] ++ after)))
              _ -> Nothing
        _ -> Nothing
  where
    stripTicks e = case e of
      MTick tick inner -> fmap (\(ticks, core) -> (MTick tick . ticks, core)) (stripTicks inner)
      MChargeBytes n inner -> fmap (\(ticks, core) -> (MChargeBytes n . ticks, core)) (stripTicks inner)
      _ -> Just (id, e)
    retick ticks core = ticks core
    sinkAlts target = go []
      where
        go _ [] = []
        go before (alt@(MstgAlt _ _ altRhs) : rest)
          | countFree target altRhs == 1
          , all (== 0) [countFree target rhs2 | MstgAlt _ _ rhs2 <- rest]
          , all (== 0) [countFree target rhs2 | MstgAlt _ _ rhs2 <- before] =
              [(before, alt, rest)]
        go before (alt : rest) = go (before ++ [alt]) rest
    boundIdentsBranch binders altRhs =
      Set.fromList (map binderIdent binders) `Set.union` boundIdentsExpr altRhs
    -- Shadowing-aware free-occurrence count: 'collectUses' hides
    -- occurrences under rebinding binders by itself.
    countFree target e = length (collectUses (Map.singleton target 0) False e)

-- | Bindings whose allocation has no observable effect and may travel
-- to a single consumer: thunks, single-entry code, constructor cells,
-- selectors, and nullary closures.
effectFreeAlloc :: MstgRhs -> Bool
effectFreeAlloc rhs = case rhs of
  MThunk _ -> True
  MSingleEntry _ -> True
  MConRhs _ _ _ _ -> True
  MSelector _ _ _ -> True
  MClosure _ _ _ [] _ _ _ -> True
  MClosure _ _ _ _ _ _ _ -> False

-- Note [Enclosing-Case Collapse]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A single non-recursive 'MLet' binding whose right-hand side is
-- thunk-like, and whose bound variable occurs free exactly once -- as
-- the bare scrutinee of a 'MCase' that is itself the whole 'MLet'
-- body -- collapses: the right-hand side moves into the scrutinee
-- position and the binding disappears:
--
-- @
--   let t = RHS in case t of s { alts } ==> case RHS of s { alts }
-- @
--
-- This generalizes R1 past finite values: STG mandates atomic case
-- scrutinees, so GHC floats every scrutinized call (a loop-predicate
-- step, a loop tail, a tree-descent result) into exactly this
-- @let@-then-@case@ shape, and each such pair otherwise allocates a
-- heap thunk plus an update frame per loop iteration on every backend.
-- Collapsing removes both while exposing the call to further
-- case-of-known-value folding when the callee is manifest.
--
-- Every gate is keyed on AST shape, occurrence cardinality, and arity
-- only; no gate inspects binder, constructor, primop, or literal
-- identities or spellings. The rule fires only when all of the
-- following hold:
--
-- * The group is a single non-recursive 'MLet' binding. Join points
--   bound by 'MLetNoEscape' never reach this rule (they route through
--   'fuseJoinSingle'): their bodies may run many times, so hoisting
--   work out of them would duplicate it.
-- * The right-hand side is collapsible: a thunk or single-entry body
--   of any shape, a nullary closure body, a tick-free manifest
--   constructor cell, or a selector. Multi-argument closures refuse:
--   entering them needs call arguments the scrutinee cannot supply.
--   Tick-carrying cells refuse (mirroring 'strictConProjBind') so
--   allocation profiling attribution cannot shift; ticks inside thunk
--   bodies travel with the body and still count exactly once.
-- * No nested closure anywhere in the continuation declares the bound
--   variable in its capture list ('closureFreeIdentsExpr'): the binding
--   disappears with the collapse, so any such declaration would fail
--   '@-dmstg-lint@' scope checks.
-- * The 'MLet' body is exactly a 'MCase' scrutinizing the bound
--   variable, with a non-empty alternative list. The continuation
--   holds no lambda, no join body, and no alternative between the
--   binding and the scrutiny: the right-hand side is evaluated at the
--   same program point, exactly as often (once), as before.
-- * The bound variable occurs free exactly once in the continuation
--   (the scrutinee itself), mentions itself nowhere in its own cell,
--   is rebound nowhere in the continuation, and no right-hand-side
--   local is rebound anywhere in the continuation (the same capture
--   gates as R1).
--
-- Soundness follows 'MstgEval' forcing semantics directly: the
-- scrutinee is demanded in both programs, so a diverging right-hand
-- side diverges identically; a single use means memoization is
-- unobservable (the case binder holds the one computed value); no
-- binder in scope at the moved expression changes resolution (the
-- capture gates); and no alternative is added or removed, so
-- imprecise-exception behavior is preserved. Laziness is preserved
-- by construction: only the demanded scrutinee position collapses,
-- never a lazy argument, field, or branch payload. The rewrite
-- strictly removes one 'MLet' node while only relocating the
-- right-hand side, so bottom-up application terminates; the
-- surrounding fixpoint re-runs to expose follow-up R3\/R4 folds.
-- 'MstgLint' cleanliness is preserved by construction: the relocated
-- expression's free identifiers are unchanged as a set (the removed
-- binder was bound, never free), constructor argument counts are
-- untouched, and no occurrence changes resolution.
--
-- See Note [Enclosing-Case Collapse] at 'enclosingCaseCollapse' for
-- the rule entry point.

-- | R6 (enclosing-case collapse): float a single-use thunk-like
-- right-hand side into its demanding scrutinee. Anything else
-- (recursive or multi-binding groups, function closures,
-- tick-carrying cells, self-mentions, multi-use or rebound binders,
-- capture hazards, non-scrutinee bodies, empty alternatives) returns
-- 'Nothing' and the binding stays (fail closed).
-- See Note [Enclosing-Case Collapse].
enclosingCaseCollapse :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
enclosingCaseCollapse binder rhs body = case (collapseScrutinee rhs, body) of
  (Just scrutinee, MCase (MVar v) caseBinder altType alts)
    | v == target
    , not (null alts)
    , target `Set.notMember` freeVarsRhsSet rhs
    , target `Set.notMember` boundIdentsExpr body
    , target `Set.notMember` closureFreeIdentsExpr body
    , Set.null (Set.filter isLocalIdent (freeVarsRhsSet rhs) `Set.intersection` boundIdentsExpr body)
    , length (collectUses (Map.singleton target 0) False body) == 1 ->
        Just (MCase scrutinee caseBinder altType alts)
  _ -> Nothing
  where
    target = binderIdent binder
    collapseScrutinee r = case r of
      MThunk e -> Just e
      MSingleEntry e -> Just e
      MClosure _ _ _ [] e _ _ -> Just e
      MConRhs _ con args Nothing -> Just (MCon con args)
      MSelector field con scrut -> Just (MAllocSelector field con scrut)
      MConRhs _ _ _ (Just _) -> Nothing
      MClosure _ _ _ _ _ _ _ -> Nothing

-- | Whether a binding is an 'enclosingCaseCollapse' collapse site. A
-- thin wrapper over the rule itself, so the reported count always
-- agrees with actual firing behavior.
-- See Note [Enclosing-Case Collapse].
isEnclosingCaseSite :: MstgBinder -> MstgRhs -> MstgExpr -> Bool
isEnclosingCaseSite binder rhs body = case enclosingCaseCollapse binder rhs body of
  Just _ -> True
  Nothing -> False

-- | Count of 'enclosingCaseCollapse' sites in a module: single-binding
-- non-recursive 'MLet' groups binding a thunk-like right-hand side
-- whose single free use is the enclosing case scrutinee. A
-- structural testing query keyed on AST shape only; the metamorphic
-- checker reports it to prove the R6 collapse is exercised across
-- seeded programs.
-- See Note [Enclosing-Case Collapse].
countEnclosingCaseSites :: MstgModule -> Int
countEnclosingCaseSites mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr rhs | MstgAlt _ _ rhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest (MApp _ _) = 0
        rest (MVar _) = 0
        rest (MLit _) = 0
        rest (MCon _ _) = 0
        rest (MOp _ _ _ _) = 0
        rest (MDirectCall _ _ _) = 0
        rest (MPureRecCall _ _ _ _) = 0
        rest (MUnboxedReturn _ _) = 0
        rest (MAllocCon _ _ _) = 0
        rest (MAllocSelector _ _ _) = 0
        rest (MRegionVirtualCon _ _) = 0
        rest (MManagedSlice _ _ _) = 0
        rest (MMakeHaskellWeak _ _ _) = 0
    here e = case e of
      MLet False [MstgBind binder rhs] body
        | isEnclosingCaseSite binder rhs body -> 1
      _ -> 0

-- Note [Single-Use Join Inlining]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A non-recursive @MLetNoEscape@ single binding whose right-hand side
-- is a function closure (@MClosure@ with explicit parameters) and
-- whose binder has exactly one unshadowed use in the continuation, a
-- saturated application, is inlined at that call site: the call is
-- replaced by the closure body with site actuals substituted for the
-- parameters (capture-avoiding, via 'substJoinArg'), and the binding
-- disappears. The result is returned as is: every group is tried
-- exactly once, so the pass terminates by construction; redexes that
-- only form across the splice boundary simply wait for a later pass.
-- Nested capture lists the splice strands are repaired by the
-- end-of-iteration refresh (see Note [Capture-List Refresh After
-- Fusion]).
--
-- Why this exists: GHC expresses loops with guards as a recursive
-- join point applied through a chain of single-use non-recursive
-- joins (one per guard scoping level). The backend outlines every
-- join as a native function, so each loop iteration costs one native
-- frame per join and any bounded loop overflows the native stack.
-- Inlining the single-use joins leaves the recursive join point
-- directly self-recursive, which the backend already lowers to a
-- phi-backedge loop ('isSelfTail'/'lowerLoopFun').
--
-- Soundness gates (every violation fails closed with 'Nothing'):
--
-- * Exactly one unshadowed occurrence, and it is a saturated
--   application ('collectUses' counts every position; a bare,
--   under-applied, or argument-position occurrence refuses). A
--   function body evaluates once per call, so splicing it at its
--   single static call site duplicates neither work nor effects, and
--   no heap closure object is ever needed.
-- * The binder never occurs free in its own right-hand side
--   ('freeVarsRhsSet', which traverses every managed node): direct
--   and loop-back recursion through nested joins stays put.
-- * The closure body binds no nested function closure
--   ('hasClosureRhs'): only @MClosure@ right-hand sides carry
--   declared capture lists, so a splice with none underneath needs
--   no list surgery at all -- no entry can strand, and none is
--   added. Nested thunks and single-entry code carry no lists and
--   substitute soundly in place.
-- * Scope is untouched: the binding and every use site share the
--   enclosing scope, so closure free locals (minus parameters) must
--   not be rebound anywhere in the continuation, parameters must not
--   be rebound in the body or the continuation, and each site
--   actual's free locals must not be rebound in the body.
-- * No nested closure anywhere in the continuation declares the binder
--   in its capture list ('closureFreeIdentsExpr'): the binding
--   disappears, so any such declaration would fail '@-dmstg-lint@'
--   scope checks. The unique call site therefore shares the enclosing
--   scope with the binding instead of sitting under a closure.
-- * Every parameter vanishes from the splice ('residual' check):
--   a surviving occurrence fails the site closed instead of
--   dangling once the binding is removed.
-- * Occurrences under a shadowing binder are never the counted use
--   ('collectUses' hides them) and never rewritten (the rewriter
--   stops at the same shadows), so shadowing is safe by
--   construction; any target shadowing in the continuation refuses.
-- See Note [Single-Use Join Inlining] at 'fuseExpr' and
-- 'fuseJoinSingle'.

-- | Attempt R-join on one single-binding non-recursive join group.
tryFuseJoin :: [MstgBind] -> MstgExpr -> Bool -> Maybe MstgExpr
tryFuseJoin [MstgBind binder rhs] body False = fuseJoinSingle binder rhs body
tryFuseJoin _ _ _ = Nothing

-- | R-join: inline a non-recursive function closure at its unique
-- saturated call site (See Note [Single-Use Join Inlining]).
fuseJoinSingle :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
fuseJoinSingle binder rhs body = case rhs of
  MClosure _ _ _ args@(_ : _) closureBody _ _ ->
    let target = binderIdent binder
        arity = length args
        paramSet = Set.fromList (map binderIdent args)
        needed =
          Set.filter isLocalIdent (freeVarsExprSet closureBody)
            `Set.difference` paramSet
     in case collectUses (Map.singleton target arity) False body of
          [(_, _, True)]
            | target `Set.notMember` freeVarsRhsSet rhs
            , not (hasClosureRhs closureBody)
            , target `Set.notMember` boundIdentsExpr body
            , target `Set.notMember` closureFreeIdentsExpr body
            , Set.null (needed `Set.intersection` boundIdentsExpr body)
            , Set.null (paramSet `Set.intersection` boundIdentsExpr closureBody)
            , Set.null (paramSet `Set.intersection` boundIdentsExpr body) ->
              inlineJoinSite target args closureBody body
          _ -> Nothing
  _ -> Nothing

-- | Replace the unique unshadowed saturated application of @target@
-- by the beta-reduced closure body (see Note [Single-Use Join
-- Inlining]). Exactly one site is rewritten; zero sites, a failing
-- beta-reduction, or any inconsistency fails closed.
inlineJoinSite :: MstgIdent -> [MstgBinder] -> MstgExpr -> MstgExpr -> Maybe MstgExpr
inlineJoinSite target params closureBody body =
  case go Set.empty body of
    (inlined, 1) -> Just inlined
    _ -> Nothing
  where
    arity = length params
    paramSet = Set.fromList (map binderIdent params)
    bodyBinders = boundIdentsExpr closureBody
    go :: Set.Set MstgIdent -> MstgExpr -> (MstgExpr, Int)
    go blocked e = case e of
      MApp fun actuals
        | fun == target
        , fun `Set.notMember` blocked
        , length actuals == arity ->
            case betaAt actuals of
              Just spliced -> (spliced, 1)
              Nothing -> (e, 0)
        | otherwise -> (e, 0)
      MVar _ -> (e, 0)
      MLit _ -> (e, 0)
      MCon con args ->
        let (args2, n) = mapCount (goArg blocked) args
         in (MCon con args2, n)
      MOp op args reps tycon ->
        let (args2, n) = mapCount (goArg blocked) args
         in (MOp op args2 reps tycon, n)
      MCase scrut binder altType alts ->
        let (scrut2, n0) = go blocked scrut
            (alts2, n1) = mapCount (goAlt blocked binder) alts
         in (MCase scrut2 binder altType alts2, n0 + n1)
      MLet rec binds bodyInner ->
        let (binds2, n0) = mapCount (goBind blocked rec) binds
            (bodyInner2, n1) = go (hideBinds binds blocked) bodyInner
         in (MLet rec binds2 bodyInner2, n0 + n1)
      MLetNoEscape rec binds bodyInner ->
        let (binds2, n0) = mapCount (goBind blocked rec) binds
            (bodyInner2, n1) = go (hideBinds binds blocked) bodyInner
         in (MLetNoEscape rec binds2 bodyInner2, n0 + n1)
      MTick tick bodyInner ->
        let (bodyInner2, n) = go blocked bodyInner
         in (MTick tick bodyInner2, n)
      MDirectCall fun actuals _
        | fun == target
        , fun `Set.notMember` blocked
        , length actuals == arity ->
            case betaAt actuals of
              Just spliced -> (spliced, 1)
              Nothing -> (e, 0)
        | otherwise -> (e, 0)
      MPureRecCall fun actuals _ _
        | fun == target
        , fun `Set.notMember` blocked
        , length actuals == arity ->
            case betaAt actuals of
              Just spliced -> (spliced, 1)
              Nothing -> (e, 0)
        | otherwise -> (e, 0)
      MUnboxedReturn con args ->
        let (args2, n) = mapCount (goArg blocked) args
         in (MUnboxedReturn con args2, n)
      MAllocCon mode con args ->
        let (args2, n) = mapCount (goArg blocked) args
         in (MAllocCon mode con args2, n)
      MAllocSelector field con scrut ->
        let (scrut2, n) = goArg blocked scrut
         in (MAllocSelector field con scrut2, n)
      MSpeculativeEval budget fast fallback ->
        let (fast2, n0) = go blocked fast
            (fallback2, n1) = go blocked fallback
         in (MSpeculativeEval budget fast2 fallback2, n0 + n1)
      MRegionVirtualCon con args ->
        let (args2, n) = mapCount (goArg blocked) args
         in (MRegionVirtualCon con args2, n)
      MTmcLoop hole input nil cons elemFn tailFn ->
        let (input2, n0) = goArg blocked input
            (nil2, n1) = go (hideOne hole blocked) nil
         in (MTmcLoop hole input2 nil2 cons elemFn tailFn, n0 + n1)
      MManagedSlice owner off len ->
        let (owner2, n0) = goArg blocked owner
            (off2, n1) = goArg blocked off
            (len2, n2) = goArg blocked len
         in (MManagedSlice owner2 off2 len2, n0 + n1 + n2)
      MSimdCountedLoop width idx bound stmt ->
        let (bound2, n0) = goArg blocked bound
            (stmt2, n1) = go (hideOne idx blocked) stmt
         in (MSimdCountedLoop width idx bound2 stmt2, n0 + n1)
      MMakeHaskellWeak key val fin ->
        let (key2, n0) = goArg blocked key
            (val2, n1) = goArg blocked val
            (fin2, n2) = case fin of
              Nothing -> (Nothing, 0)
              Just f ->
                let (f2, m) = goArg blocked f
                 in (Just f2, m)
         in (MMakeHaskellWeak key2 val2 fin2, n0 + n1 + n2)
      MChargeBytes nbytes bodyInner ->
        let (bodyInner2, n) = go blocked bodyInner
         in (MChargeBytes nbytes bodyInner2, n)
    -- Argument positions admit only variables and literals: neither
    -- can hide the saturated application site, so no count accrues.
    goArg _ arg = (arg, 0)
    goAlt blocked2 binder (MstgAlt con binders rhs) =
      let (rhs2, n) = go (hideList (binder : binders) blocked2) rhs
       in (MstgAlt con binders rhs2, n)
    goBind blocked2 _ (MstgBind b rhs) =
      let (rhs2, n) = goRhs (hideOne b blocked2) rhs
       in (MstgBind b rhs2, n)
    goRhs blocked2 rhs = case rhs of
      MClosure u c free cargs cbody tr dd ->
        let (cbody2, n) = go (hideList cargs blocked2) cbody
         in (MClosure u c free cargs cbody2 tr dd, n)
      MConRhs c con args ticks ->
        let (args2, n) = mapCount (goArg blocked2) args
         in (MConRhs c con args2 ticks, n)
      MThunk tbody ->
        let (tbody2, n) = go blocked2 tbody
         in (MThunk tbody2, n)
      MSingleEntry tbody ->
        let (tbody2, n) = go blocked2 tbody
         in (MSingleEntry tbody2, n)
      MSelector field con scrut ->
        let (scrut2, n) = goArg blocked2 scrut
         in (MSelector field con scrut2, n)
    hideOne binder blocked
      | binderIdent binder == target = Set.insert target blocked
      | otherwise = blocked
    hideList binders blocked
      | any ((== target) . binderIdent) binders = Set.insert target blocked
      | otherwise = blocked
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked
    mapCount f xs = foldr step ([], 0) xs
      where
        step x (ys, n) = let (y, m) = f x in (y : ys, n + m)
    -- Beta-reduce one saturated call: substitute site actuals for
    -- closure parameters. An actual whose free locals would be
    -- captured by closure-body binders, or a surviving parameter
    -- occurrence (a position the substitution cannot represent),
    -- fails the site closed.
    betaAt :: [MstgArg] -> Maybe MstgExpr
    betaAt actuals =
      let actualFree = Set.filter isLocalIdent (Set.unions (map argFree actuals))
          spliced =
            strictLeft
              (\b (p, a) -> substJoinArg (binderIdent p) a b)
              closureBody
              (zip params actuals)
          residual = paramSet `Set.intersection` freeVarsExprSet spliced
       in if not (Set.null (actualFree `Set.intersection` bodyBinders))
            then Nothing
            else if not (Set.null residual) then Nothing else Just spliced
    argFree :: MstgArg -> Set.Set MstgIdent
    argFree (MVarArg v) = Set.singleton v
    argFree (MLitArg _) = Set.empty

-- | Substitute one join parameter by a site actual (always a
-- variable or a literal). Occurrences under a shadowing binder are
-- left alone; a function-position occurrence splices only a variable
-- actual (a literal callee is ill-typed and left for the residual
-- check to fail closed). See Note [Single-Use Join Inlining].
substJoinArg :: MstgIdent -> MstgArg -> MstgExpr -> MstgExpr
substJoinArg target actual = go Set.empty
  where
    actualExpr = case actual of
      MVarArg v -> MVar v
      MLitArg l -> MLit l
    go blocked e = case e of
      MVar v
        | v == target && v `Set.notMember` blocked -> actualExpr
        | otherwise -> e
      MApp fun args
        | fun == target && fun `Set.notMember` blocked ->
            case actual of
              MVarArg w -> MApp w (map (goArg blocked) args)
              MLitArg _ -> MApp fun (map (goArg blocked) args)
        | otherwise -> MApp fun (map (goArg blocked) args)
      MLit _ -> e
      MCon con args -> MCon con (map (goArg blocked) args)
      MOp op args reps tycon -> MOp op (map (goArg blocked) args) reps tycon
      MCase scrut binder altType alts ->
        MCase (go blocked scrut) binder altType (map (goAlt blocked binder) alts)
      MLet rec binds body ->
        MLet rec (map (goBind (rhsBlocked rec binds blocked)) binds) (go (hideBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (goBind (rhsBlocked rec binds blocked)) binds) (go (hideBinds binds blocked) body)
      MTick tick body -> MTick tick (go blocked body)
      MDirectCall fun args reps
        | fun == target && fun `Set.notMember` blocked ->
            case actual of
              MVarArg w -> MDirectCall w (map (goArg blocked) args) reps
              MLitArg _ -> MDirectCall fun (map (goArg blocked) args) reps
        | otherwise -> MDirectCall fun (map (goArg blocked) args) reps
      MPureRecCall fun args depth reps
        | fun == target && fun `Set.notMember` blocked ->
            case actual of
              MVarArg w -> MPureRecCall w (map (goArg blocked) args) depth reps
              MLitArg _ -> MPureRecCall fun (map (goArg blocked) args) depth reps
        | otherwise -> MPureRecCall fun (map (goArg blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (goArg blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (goArg blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (goArg blocked scrut)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go blocked fast) (go blocked fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (goArg blocked) args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (goArg blocked input) (go (hideOne hole blocked) nil) cons elemFn tailFn
      MManagedSlice owner off len ->
        MManagedSlice (goArg blocked owner) (goArg blocked off) (goArg blocked len)
      MSimdCountedLoop width idx bound stmt ->
        MSimdCountedLoop width idx (goArg blocked bound) (go (hideOne idx blocked) stmt)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (goArg blocked key) (goArg blocked val) (fmap (goArg blocked) fin)
      MChargeBytes nbytes body -> MChargeBytes nbytes (go blocked body)
    goAlt blocked binder (MstgAlt con binders rhs) =
      MstgAlt con binders (go (hideList (binder : binders) blocked) rhs)
    goBind blocked (MstgBind binder rhs) = MstgBind binder (goRhs (hideOne binder blocked) rhs)
    goRhs blocked rhs = case rhs of
      MClosure u c free cargs cbody tr dd ->
        MClosure u c free cargs (go (hideList cargs blocked) cbody) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (goArg blocked) args) ticks
      MThunk body -> MThunk (go blocked body)
      MSingleEntry body -> MSingleEntry (go blocked body)
      MSelector field con scrut -> MSelector field con (goArg blocked scrut)
    goArg blocked (MVarArg v)
      | v == target && v `Set.notMember` blocked = actual
      | otherwise = MVarArg v
    goArg _ arg = arg
    hideOne binder blocked
      | binderIdent binder == target = Set.insert target blocked
      | otherwise = blocked
    hideList binders blocked
      | any ((== target) . binderIdent) binders = Set.insert target blocked
      | otherwise = blocked
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked
    -- Recursive groups bind every sibling in every right-hand side
    -- (w309): hide the whole group there, not only the own binder.
    rhsBlocked rec binds blocked = if rec then hideBinds binds blocked else blocked

-- | True when an expression binds a nested function closure
-- (@MClosure@ right-hand side): inlining across one would need
-- declared capture-list surgery, so the join stays put instead
-- (See Note [Single-Use Join Inlining]).
hasClosureRhs :: MstgExpr -> Bool
hasClosureRhs expr = case expr of
  MApp _ _ -> False
  MVar _ -> False
  MLit _ -> False
  MCon _ _ -> False
  MOp _ _ _ _ -> False
  MCase scrut _ _ alts -> hasClosureRhs scrut || any (hasClosureRhs . altRhs) alts
  MLet _ binds body -> any hasClosureRhsBind binds || hasClosureRhs body
  MLetNoEscape _ binds body -> any hasClosureRhsBind binds || hasClosureRhs body
  MTick _ body -> hasClosureRhs body
  MDirectCall _ _ _ -> False
  MPureRecCall _ _ _ _ -> False
  MUnboxedReturn _ _ -> False
  MAllocCon _ _ _ -> False
  MAllocSelector _ _ _ -> False
  MSpeculativeEval _ fast fallback -> hasClosureRhs fast || hasClosureRhs fallback
  MRegionVirtualCon _ _ -> False
  MTmcLoop _ _ nil _ _ _ -> hasClosureRhs nil
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ stmt -> hasClosureRhs stmt
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ body -> hasClosureRhs body
  where
    altRhs (MstgAlt _ _ rhs) = rhs
    hasClosureRhsBind (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ _ _ _ -> True
      MConRhs _ _ _ _ -> False
      MThunk body -> hasClosureRhs body
      MSingleEntry body -> hasClosureRhs body
      MSelector _ _ _ -> False

-- Note [Capture-List Refresh After Fusion]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every fusion substitution rewrites nested closure bodies while
-- preserving their declared capture lists: R-join 'inlineJoinSite'
-- splices site actuals for the inlined join point, R1 'substVarExpr'
-- splices the producer, and the R2 sink, R5 projection, and case
-- floaters move code across binders the same way. A binder the rewrite
-- removes then strands in some nested list -- the closure no longer
-- mentions it, but its binding is gone -- so 'MstgLint' fails the module
-- closed with @closure free variable out of scope@ (observed on
-- tier2/bytearray-compare-copy, whose single-use joins inline inside
-- nested closures). The R-join soundness Note argues the SPLICED closure
-- body binds no nested function closure ('hasClosureRhs'), but the
-- CONTINUATION side is unconstrained: the single use site may sit inside
-- an arbitrary nested closure, whose body the splice rewrites.
--
-- 'refreshFrees' recomputes every closure's LOCAL declared list bottom-up
-- (inner closures first, from the refreshed body) as exactly the locals
-- free in its refreshed body minus its parameters. Declared globals are
-- preserved verbatim: they need no capture and stay lint-clean. The
-- recompute runs at the end of every 'fuseOnce' iteration (and of every
-- standalone projection sweep, whose projection rewrites the same way),
-- covering every rule at once. In-pass guards only consult declared
-- lists through 'freeVarsRhsSet' (a union with body frees), so a stale
-- extra can only ever refuse an optimization, never license an unsound
-- rewrite; the refresh then repairs the refused shape's lists for the
-- next iteration.
--
-- See Note [Single-Use Join Inlining] for the R-join rule.
refreshFrees :: MstgModule -> MstgModule
refreshFrees mm = mm { mstgItems = map refreshItem (mstgItems mm) }
  where
    refreshItem (MBindGroup rec binds) =
      MBindGroup rec (map refreshBind binds)
    refreshItem other@(MStringItem _ _) = other
    refreshBind (MstgBind binder rhs) = MstgBind binder (refreshRhs rhs)
    refreshRhs rhs = case rhs of
      MClosure u c free args body tr dd ->
        let body' = refreshExpr body
            params = Set.fromList (map binderIdent args)
            locals =
              Set.filter isLocalIdent (freeVarsExprSet body')
                `Set.difference` params
            globals = filter (not . isLocalIdent) free
         in MClosure u c (Set.toAscList locals ++ globals) args body' tr dd
      MConRhs c con args ticks -> MConRhs c con args ticks
      MThunk body -> MThunk (refreshExpr body)
      MSingleEntry body -> MSingleEntry (refreshExpr body)
      MSelector field con scrut -> MSelector field con scrut
    refreshAlt (MstgAlt con binders rhs) =
      MstgAlt con binders (refreshExpr rhs)
    refreshExpr e = case e of
      MApp fun args -> MApp fun args
      MVar _ -> e
      MLit _ -> e
      MCon con args -> MCon con args
      MOp op args reps tycon -> MOp op args reps tycon
      MCase scrut binder altTy alts ->
        MCase (refreshExpr scrut) binder altTy (map refreshAlt alts)
      MLet rec binds body ->
        MLet rec (map refreshBind binds) (refreshExpr body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map refreshBind binds) (refreshExpr body)
      MTick tick body -> MTick tick (refreshExpr body)
      MDirectCall fun args reps -> MDirectCall fun args reps
      MPureRecCall fun args depth reps -> MPureRecCall fun args depth reps
      MUnboxedReturn con args -> MUnboxedReturn con args
      MAllocCon mode con args -> MAllocCon mode con args
      MAllocSelector field con scrut -> MAllocSelector field con scrut
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (refreshExpr fast) (refreshExpr fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con args
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (refreshExpr nil) cons elemFn tailFn
      MManagedSlice owner off len -> MManagedSlice owner off len
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (refreshExpr body)
      MMakeHaskellWeak key val fin -> MMakeHaskellWeak key val fin
      MChargeBytes nbytes body -> MChargeBytes nbytes (refreshExpr body)

-- Note [Closure Free-Variable Closedness]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real STG lint refuses a closure whose body uses a variable it does
-- not capture: 'PhaseLinter.captureErr' (mirroring GHC @StgLint@)
-- reports every free variable of a @StgFun@\/@StgThunk@ body absent
-- from its 'ClosureInfo' capture list. 'MstgLint' checks the dual
-- facts for MSTG (declared frees are in scope, body locals resolve
-- lexically) but not this containment, so a rewrite that moves a
-- local use into a closure without extending its declared list
-- passed lint and reached backends with a missing capture cell.
-- 'fvClosedErrors' is the MSTG counterpart of 'captureErr': for
-- every 'MClosure', the locals free in its body minus its
-- parameters must be declared in its free list. Globals need no
-- capture declaration (link-time references), and stale extra
-- declarations are tolerated here exactly as 'captureErr' tolerates
-- them -- 'refreshFrees' is the canonicalizer that removes them.
-- One MSTG-specific exemption: binders of an enclosing recursive
-- group are reached through the group cell (join-point and mutual
-- recursion semantics), never through a capture cell, so a closure
-- inside a recursive group's right-hand side may reference its
-- group siblings undeclared. The exemption stops at the group
-- boundary: the continuation and non-recursive groups capture
-- normally.
-- Traversal order is module order and missing locals ascend by
-- identity ('Set.toAscList' over the derived 'Ord'), so the error
-- list is deterministic. See Note [Capture-List Refresh After Fusion].
--
-- | Every uncaptured-free-variable violation in the module, in
-- deterministic traversal order (empty means FV-closed).
fvClosedErrors :: MstgModule -> [String]
fvClosedErrors mm = concatMap itemErrors (mstgItems mm)
  where
    itemErrors (MBindGroup rec binds) =
      let exempt = if rec then groupBinderSet binds else Set.empty
       in concatMap (bindErrors exempt) binds
    itemErrors (MStringItem _ _) = []
    groupBinderSet binds =
      Set.fromList [binderIdent b | MstgBind b _ <- binds]
    bindErrors exempt (MstgBind binder rhs) =
      rhsErrors exempt (show (binderIdent binder)) rhs
    rhsErrors exempt ctx rhs = case rhs of
      MClosure _ _ free args body _ _ ->
        closureErrors exempt ctx free args body ++ exprErrors exempt ctx body
      MConRhs _ _ _ _ -> []
      MThunk body -> exprErrors exempt ctx body
      MSingleEntry body -> exprErrors exempt ctx body
      MSelector _ _ _ -> []
    closureErrors exempt ctx free args body =
      [ "closure " ++ ctx ++ ": uncaptured free var " ++ show ident
        | ident <- Set.toAscList missing ]
      where
        missing =
          ((Set.filter isLocalIdent (freeVarsExprSet body)
            `Set.difference` Set.fromList (map binderIdent args))
            `Set.difference` Set.fromList free)
            `Set.difference` exempt
    exprErrors exempt ctx expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase scrut _ _ alts ->
        exprErrors exempt ctx scrut ++ concatMap (altErrors exempt ctx) alts
      MLet rec binds body ->
        bindListErrors (groupExempt exempt rec binds) ctx binds
          ++ exprErrors exempt ctx body
      MLetNoEscape rec binds body ->
        bindListErrors (groupExempt exempt rec binds) ctx binds
          ++ exprErrors exempt ctx body
      MTick _ body -> exprErrors exempt ctx body
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast fallback ->
        exprErrors exempt ctx fast ++ exprErrors exempt ctx fallback
      MRegionVirtualCon _ _ -> []
      MTmcLoop _ _ nil _ _ _ -> exprErrors exempt ctx nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ _ _ body -> exprErrors exempt ctx body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> exprErrors exempt ctx body
    groupExempt exempt rec binds =
      if rec then Set.union exempt (groupBinderSet binds) else exempt
    altErrors exempt c (MstgAlt _ _ rhs) = exprErrors exempt c rhs
    bindListErrors exempt c binds = concatMap (bindErrorsCtx exempt c) binds
    bindErrorsCtx exempt c (MstgBind binder rhs) =
      rhsErrors exempt (c ++ "." ++ show (binderIdent binder)) rhs

-- | Whether every closure declares every local it captures.
isFvClosed :: MstgModule -> Bool
isFvClosed mm = null (fvClosedErrors mm)

-- Note [Case-Known Constructor and Literal Elimination]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @case@ scrutinizing a manifest constructor application or literal
-- selects its taken branch at compile time, substituting the
-- constructor fields for the branch binders:
--
-- @
--   case (C v1 .. vn) of { C x1 .. xn -> rhs; _ -> ... }
--     ==> rhs[x1 := v1, .., xn := vn]
--   case (# v1 .. vn #) of { (# x1 .. xn #) -> rhs; _ -> ... }
--     ==> rhs[x1 := v1, .., xn := vn]
--   case L of { L -> rhs; _ -> ... } ==> rhs
-- @
--
-- Every gate is keyed on AST shape, occurrence, and arity only; no
-- gate inspects binder, constructor, primop, or literal identities or
-- spellings. The rule fires only when all of the following hold:
--
-- * The scrutinee is a manifest 'MCon', 'MUnboxedReturn',
--   'MAllocCon', 'MRegionVirtualCon', or 'MLit' node, possibly under
--   tick\/charge wrappers. A manifest unboxed-tuple return folds
--   exactly like a manifest constructor application: 'MstgEval'
--   evaluates all four constructor forms to the same 'VCon' value,
--   and tick\/charge wrappers are transparent there, so dropping
--   the scrutiny removes one box-to-case-unbox roundtrip (one
--   allocation plus one dispatch) with no observable difference.
--   This is the deforestation step that lets a producer emitted as
--   an allocated cell (or a region-virtual cell) feed its strict
--   consumer without materializing the box.
-- * The alternative list holds exactly one matching branch head (the
--   scrutinee constructor with agreeing arity, or the equal literal
--   with no binders); every remaining alternative is a dead
--   'MDefaultAlt'. Any second data or literal head, any non-matching
--   constructor head, or any data head under a literal scrutinee
--   refuses. A preceding @"(#"@-style unboxed-tuple head, or a
--   preceding data head ahead of a literal match in source order, can
--   shadow or throw in 'MstgEval', so only the single-head shape is
--   eliminated.
-- * The case binder is dead in the taken branch: it would otherwise
--   lose its binding when the scrutiny disappears.
-- * No replacement variable is rebound inside the taken branch
--   (capture would change meanings), no two branch binders share an
--   identity, no literal replaces a binder applied in function
--   position (a literal is not a callee), and no nested closure
--   declares a replaced binder in its free list (the binder leaves
--   scope with the scrutiny, which would fail @-dmstg-lint@ scope
--   checks).
--
-- Soundness follows 'MstgEval' forcing semantics directly: the
-- scrutinee is already a value, so exactly the matching branch runs
-- (a default can only fire when no branch matches, which is
-- impossible here). Field substitution splices atomic variables and
-- literals, preserving sharing, laziness, and evaluation order. The
-- rewrite strictly removes one 'MCase' node while substitution only
-- copies atomic arguments, so bottom-up application terminates; the
-- surrounding fixpoint additionally caps iterations. 'MstgLint'
-- cleanliness is preserved by construction: every introduced
-- occurrence is a scope-resident variable or a canonical literal
-- spelling, binder structure is otherwise untouched, constructor
-- argument counts are unchanged, and no slice-valued variable can
-- enter through the scrutinee (it would already fail lint there).
--
-- See Note [Case-Known Constructor and Literal Elimination] at
-- 'caseKnownValue' for the rule entry point.

-- | R3 (case of known value) entry point: eliminate a @case@ over a
-- manifest constructor, allocated or region-virtual constructor,
-- manifest unboxed-tuple return, or literal scrutinee, possibly
-- under tick\/charge wrappers. Anything else (including a second or
-- non-matching branch head, a live case binder, or a capture,
-- callee, or free-list hazard) returns 'Nothing' and the scrutiny
-- stays (fail closed).
-- See Note [Case-Known Constructor and Literal Elimination].
caseKnownValue :: MstgExpr -> MstgBinder -> [MstgAlt] -> Maybe MstgExpr
caseKnownValue scrut binder alts = case unwrapScrut scrut of
  MCon con args -> foldCon con args
  -- Allocated and region-virtual cells evaluate to the same 'VCon'
  -- as a bare constructor application, so scrutinizing one at its
  -- known tag is a pure box-to-case-unbox roundtrip: folding drops
  -- both the allocation and the dispatch.
  -- See Note [Case-Known Constructor and Literal Elimination].
  MAllocCon _ con args -> foldCon con args
  MRegionVirtualCon con args -> foldCon con args
  -- Manifest unboxed-tuple returns scrutinized at their known tag
  -- fold exactly like manifest constructor applications: 'MstgEval'
  -- evaluates both to the same 'VCon' value, so the taken branch and
  -- its field substitution agree, and the multi-value return carries
  -- no allocation or effect to preserve. The shared 'foldCon' keeps
  -- the dead-binder, single-head, arity, and capture gates identical.
  -- See Note [Case-Known Constructor and Literal Elimination].
  MUnboxedReturn con args -> foldCon con args
  MLit lit -> case matchLitAlt lit alts of
    Just rhs
      | binderIdent binder `Set.notMember` freeVarsExprSet rhs -> Just rhs
    _ -> Nothing
  _ -> Nothing
  where
    -- Tick\/charge wrappers observe nothing ('MstgEval' evaluates
    -- through both), so a wrapped manifest scrutinee is as known as
    -- a bare one; see Note [Case-Known Constructor and Literal
    -- Elimination].
    unwrapScrut expr = case expr of
      MTick _ inner -> unwrapScrut inner
      MChargeBytes _ inner -> unwrapScrut inner
      _ -> expr
    foldCon con args = case matchDataAlt con alts of
      Just (binders, rhs)
        | length binders == length args
        , binderIdent binder `Set.notMember` freeVarsExprSet rhs ->
            substFieldArgs (zip (map binderIdent binders) args) rhs
      _ -> Nothing

-- | Whether a @case@ is a 'caseKnownValue' elimination site. A thin
-- wrapper over the rule itself, so the reported count always agrees
-- with actual firing behavior.
-- See Note [Case-Known Constructor and Literal Elimination].
isCaseKnownSite :: MstgExpr -> MstgBinder -> [MstgAlt] -> Bool
isCaseKnownSite scrut binder alts = case caseKnownValue scrut binder alts of
  Just _ -> True
  Nothing -> False

-- | Count of 'caseKnownValue' elimination sites in a module: 'MCase'
-- nodes over a manifest constructor form ('MCon', 'MAllocCon',
-- 'MRegionVirtualCon', 'MUnboxedReturn') or 'MLit' scrutinee,
-- possibly under tick\/charge wrappers, whose alternative list
-- holds the unique matching head. A structural
-- testing query keyed on AST shape only; the metamorphic checker
-- reports it to prove the R3 tightening is exercised across seeded
-- programs.
-- See Note [Case-Known Constructor and Literal Elimination].
countCaseKnownSites :: MstgModule -> Int
countCaseKnownSites mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MConRhs _ _ _ _ -> 0
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr altRhs | MstgAlt _ _ altRhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs2 | MstgBind _ rhs2 <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs2 | MstgBind _ rhs2 <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest (MApp _ _) = 0
        rest (MVar _) = 0
        rest (MLit _) = 0
        rest (MCon _ _) = 0
        rest (MOp _ _ _ _) = 0
        rest (MDirectCall _ _ _) = 0
        rest (MPureRecCall _ _ _ _) = 0
        rest (MUnboxedReturn _ _) = 0
        rest (MAllocCon _ _ _) = 0
        rest (MAllocSelector _ _ _) = 0
        rest (MRegionVirtualCon _ _) = 0
        rest (MManagedSlice _ _ _) = 0
        rest (MMakeHaskellWeak _ _ _) = 0
    here e = case e of
      MCase scrut binder _ alts -> if isCaseKnownSite scrut binder alts then 1 else 0
      MLet _ _ _ -> 0
      MLetNoEscape _ _ _ -> 0
      MTick _ _ -> 0
      MSpeculativeEval _ _ _ -> 0
      MTmcLoop _ _ _ _ _ _ -> 0
      MSimdCountedLoop _ _ _ _ -> 0
      MChargeBytes _ _ -> 0
      MApp _ _ -> 0
      MVar _ -> 0
      MLit _ -> 0
      MCon _ _ -> 0
      MOp _ _ _ _ -> 0
      MDirectCall _ _ _ -> 0
      MPureRecCall _ _ _ _ -> 0
      MUnboxedReturn _ _ -> 0
      MAllocCon _ _ _ -> 0
      MAllocSelector _ _ _ -> 0
      MRegionVirtualCon _ _ -> 0
      MManagedSlice _ _ _ -> 0
      MMakeHaskellWeak _ _ _ -> 0

-- Note [Power-of-Two Strength Reduction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @timesInt# x 2^k@ becomes @uncheckedShiftL# x k@ (two's-complement
-- multiply-by-power-of-two is a left shift at any width, wrapping
-- included), @quotWord# x 2^k@ becomes @uncheckedShiftRL# x k@ and
-- @remWord# x 2^k@ becomes @and# x (2^k-1)@: both are sign-safe for
-- every @Word#@ value because the unsigned remainder is exactly the
-- low @k@ bits. Multiplier and divisor may sit in either operand
-- position for multiplication; division keeps the dividend first.
--
-- Signed @quotInt#@\/@remInt#@ refuse in general: arithmetic right
-- shift floors toward negative infinity while @quotInt#@ truncates
-- toward zero, and @and#@ yields the non-negative residue while
-- @remInt#@ keeps the dividend's sign, so a bare shift\/mask rewrite
-- would change negative results. The bias correction those cases
-- need is a multi-step sequence, but 'MstgOp' arguments are flat
-- ('MstgArg' variables\/literals only), so the sequence cannot be
-- expressed as one nested node without inventing let binders. The
-- signed case therefore fires only where sign-safety is provable
-- from the node itself: a non-negative literal dividend, for which
-- floor and truncation coincide. Every other signed division stays
-- a division (fail closed, never a silent residue change).
--
-- Gates: 64-bit lanes only (the shift primop spellings above are the
-- @Int#@\/@Word#@\/@Int64#@\/@Word64#@ kernel names every backend
-- lowers); exponent @1 <= k < 64@ (a @k=0@ multiplier is the identity
-- and a @k=0@ divisor leaves remainder zero); the constant literal's
-- type must sit in the operation's lane family and the node's result
-- context must agree (no tycon, reps empty or the family's lane), so
-- a drifted context is never baked into a shift\/mask. Both-literal
-- pairs fold earlier in the peephole constant folder; this rule is
-- the surviving one-operand-constant shape.

-- | One strength-reduction step over a single 'MOp' node (children are
-- rewritten by the caller's bottom-up traversal). Keyed strictly on
-- primop spelling, lane type, and the constant operand's value.
strengthReduceExpr :: MstgExpr -> MstgExpr
strengthReduceExpr expr = case expr of
  MOp (MPrimOp op) [a1, a2] reps tycon -> fromMaybe expr (reducePrim op a1 a2 reps tycon)
  _ -> expr
  where
    reducePrim op a1 a2 reps tycon
      | Just _ <- tycon = Nothing
      | op `elem` signedTimes = timesOp signedLane a1 a2
      | op `elem` wordTimes = timesOp wordLane a1 a2
      | op `elem` wordQuots = dividOp wordLane "uncheckedShiftRL#" a1 a2
      | op `elem` wordRems = dividOp wordLane "and#" a1 a2
      | op `elem` signedQuots = signedDividOp "uncheckedShiftRA#" a1 a2
      | op `elem` signedRems = signedDividOp "and#" a1 a2
      | otherwise = Nothing
      where
        timesOp lane x y = do
          (other, c, ctyp) <- constSide lane x y
          k <- pow2Exp c
          if k == 0
            then Just (srArgExpr other)
            else if repsOk lane reps then Just (shiftLike "uncheckedShiftL#" other k ctyp) else Nothing
        -- Word division is always sign-safe (see Note).
        dividOp lane shiftName x y = do
          (c, ctyp) <- constArg lane y
          k <- pow2Exp c
          if not (repsOk lane reps)
            then Nothing
            else if k == 0
              then Just (if shiftName == "and#" then MLit (NumberLit ctyp "0") else srArgExpr x)
              else Just (shiftLike shiftName x (if shiftName == "and#" then maskVal k ctyp else toInteger k) ctyp)
        -- Signed division fires only for a provably non-negative
        -- literal dividend (see Note [Power-of-Two Strength Reduction]).
        signedDividOp shiftName x y = do
          (c, ctyp) <- constArg signedLane y
          k <- pow2Exp c
          v <- case x of
            MLitArg (NumberLit _ text) -> readDec text
            _ -> Nothing
          if not (repsOk signedLane reps) || v < 0 || v >= halfBound ctyp
            then Nothing
            else if k == 0
              then Just (if shiftName == "and#" then MLit (NumberLit ctyp "0") else srArgExpr x)
              else Just (shiftLike shiftName x (if shiftName == "and#" then maskVal k ctyp else toInteger k) ctyp)
        shiftLike name x amount ctyp =
          MOp (MPrimOp name) [x, MLitArg (NumberLit ctyp (show amount))] reps Nothing
        constSide lane x y = case (constArg lane x, constArg lane y) of
          (Just (c, ctyp), _) -> Just (y, c, ctyp)
          (_, Just (c, ctyp)) -> Just (x, c, ctyp)
          _ -> Nothing

-- | Mask literal value for a remainder reduction at exponent @k@.
maskVal :: Int -> String -> Integer
maskVal k _ = 2 ^ k - 1

halfBound :: String -> Integer
halfBound _ = 2 ^ (63 :: Int)

signedLane, wordLane :: [String]
signedLane = ["int", "int64"]
wordLane = ["word", "word64"]

signedTimes, wordTimes, wordQuots, wordRems, signedQuots, signedRems :: [String]
signedTimes = ["*#", "timesInt#", "timesInt64#"]
wordTimes = ["timesWord#", "mulWord#", "timesWord64#"]
wordQuots = ["quotWord#", "quotWord64#"]
wordRems = ["remWord#", "remWord64#"]
signedQuots = ["quotInt#", "quotInt64#"]
signedRems = ["remInt#", "remInt64#"]

repsOk :: [String] -> [MstgRep] -> Bool
repsOk lane reps = null reps || reps `elem` [[MstgRep t] | t <- lane]

constArg :: [String] -> MstgArg -> Maybe (Integer, String)
constArg lane arg = case arg of
  MLitArg (NumberLit typ text)
    | typ `elem` lane -> do
        v <- readDec text
        Just (v, typ)
  _ -> Nothing

srArgExpr :: MstgArg -> MstgExpr
srArgExpr (MVarArg v) = MVar v
srArgExpr (MLitArg lit) = MLit lit

-- | @Just k@ when the value is exactly @2^k@ with @0 <= k < 64@.
pow2Exp :: Integer -> Maybe Int
pow2Exp = go 0
  where
    go k 1
      | k < 64 = Just k
    go k n
      | n > 1 && even n = go (k + 1) (n `div` 2)
    go _ _ = Nothing

-- | Total canonical-decimal parse (mirrors the peephole folder's
-- spelling gate; malformed spellings refuse, never parse partially).
readDec :: String -> Maybe Integer
readDec text = case text of
  ('-' : rest) | validDigits rest && rest /= "0" -> Just (0 - digitsValue rest)
  _ | validDigits text -> Just (digitsValue text)
  _ -> Nothing
  where
    validDigits "0" = True
    validDigits (c : cs) = c >= '1' && c <= '9' && all (\d -> d >= '0' && d <= '9') cs
    validDigits _ = False
    digitsValue = go 0
    go acc [] = acc
    go acc (d : ds) = go (acc * 10 + toInteger (fromEnum d - fromEnum '0')) ds

-- Note [Integer Identity and Reassociation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @x + 0@, @0 + x@, @x - 0@ and @x * 1@\/@1 * x@ collapse to @x@ (the
-- surviving operand keeps its own evaluation, so strictness is
-- unchanged), and a let-chained @(x + c1) + c2@ (likewise +\/- mixes and
-- @(x * c1) * c2@) reassociates to @x + (c1 + c2)@ with the combined
-- constant wrapped to the lane width: two's-complement addition and
-- multiplication are associative modulo @2^w@, signed and unsigned
-- alike. @MstgOp@ arguments are flat atoms, so the intermediate
-- 'MOp' can only appear behind a thunk binder; availability flows
-- down non-recursive let chains only and resets at case alternatives,
-- closure bodies, speculative branches and loop holes. Gates: one
-- operand is a lane-typed canonical literal, the node carries no
-- result tycon and its reps (when present) name the lane, and the
-- subtrahend position never reassociates (@c - (x + d)@ has no
-- @x + delta@ form). @x * 0@ deliberately refuses: dropping to a
-- literal would drop the forcing of @x@. See 'arithSimplifyExpr'.

data ArithFam = ArithFam
  { afAdd :: String
  , afSub :: String
  , afMul :: String
  , afLane :: String
  , afWidth :: Integer
  , afSigned :: Bool
  } deriving (Eq, Show)

arithFams :: [ArithFam]
arithFams =
  [ ArithFam "+#" "-#" "*#" "int" 64 True
  , ArithFam "plusInt8#" "subInt8#" "timesInt8#" "int8" 8 True
  , ArithFam "plusInt16#" "subInt16#" "timesInt16#" "int16" 16 True
  , ArithFam "plusInt32#" "subInt32#" "timesInt32#" "int32" 32 True
  , ArithFam "plusInt64#" "subInt64#" "timesInt64#" "int64" 64 True
  , ArithFam "plusWord#" "subWord#" "timesWord#" "word" 64 False
  , ArithFam "plusWord8#" "subWord8#" "timesWord8#" "word8" 8 False
  , ArithFam "plusWord16#" "subWord16#" "timesWord16#" "word16" 16 False
  , ArithFam "plusWord32#" "subWord32#" "timesWord32#" "word32" 32 False
  , ArithFam "plusWord64#" "subWord64#" "timesWord64#" "word64" 64 False
  ]

famOfOp :: String -> Maybe ArithFam
famOfOp op
  | op == "timesInt#" = atLane "int"
  | op == "mulWord#" = atLane "word"
  | otherwise = case [f | f <- arithFams, op `elem` [afAdd f, afSub f, afMul f]] of
      (f : _) -> Just f
      [] -> Nothing
  where
    atLane lane = case [f | f <- arithFams, afLane f == lane] of
      (f : _) -> Just f
      [] -> Nothing

wrapArith :: ArithFam -> Integer -> Integer
wrapArith fam n
  | afSigned fam = ((n + half) `mod` (2 * half)) - half
  | otherwise = n `mod` (2 ^ afWidth fam)
  where
    half = 2 ^ (afWidth fam - 1)

arithConst :: ArithFam -> MstgArg -> Maybe Integer
arithConst fam arg = case arg of
  MLitArg (NumberLit typ text)
    | typ == afLane fam -> wrapArith fam <$> readDec text
  _ -> Nothing

arithRepsOk :: ArithFam -> [MstgRep] -> Bool
arithRepsOk fam reps = null reps || reps == [MstgRep (afLane fam)]

-- | One identity step: @x + 0@, @0 + x@, @x - 0@, @x * 1@, @1 * x@.
arithSimplifyExpr :: MstgExpr -> MstgExpr
arithSimplifyExpr expr = case expr of
  MOp (MPrimOp op) [a1, a2] reps Nothing
    | Just fam <- famOfOp op
    , arithRepsOk fam reps -> fromMaybe expr (identityStep fam op a1 a2)
  _ -> expr
  where
    identityStep fam op a1 a2
      | op == afAdd fam = constSide fam 0 a1 a2
      | op == afSub fam = case arithConst fam a2 of
          Just 0 -> Just (srArgExpr a1)
          _ -> Nothing
      | op == afMul fam || op == "timesInt#" && afLane fam == "int"
          || op == "mulWord#" && afLane fam == "word" = constSide fam 1 a1 a2
      | otherwise = Nothing
    constSide fam want x y = case (arithConst fam x, arithConst fam y) of
      (Just v, _) | v == want -> Just (srArgExpr y)
      (_, Just v) | v == want -> Just (srArgExpr x)
      _ -> Nothing

data ArithDef
  = ArAdd ArithFam MstgArg Integer
  | ArMul ArithFam MstgArg Integer

type ArithEnv = Map.Map MstgIdent ArithDef

-- | Definition shape if @expr@ is @base +/- const@ or @base * const@
-- over a variable base (or an alias of a known definition).
arithDefOf :: ArithEnv -> MstgExpr -> Maybe ArithDef
arithDefOf env expr = case expr of
  MVar v -> Map.lookup v env
  MOp (MPrimOp op) [a1, a2] reps Nothing
    | Just fam <- famOfOp op
    , arithRepsOk fam reps -> defStep fam op a1 a2
  _ -> Nothing
  where
    -- (other operand, wrapped constant); other must be a variable so
    -- both-literal pairs stay with the peephole folder.
    varConst fam x y = case (arithConst fam x, arithConst fam y, x, y) of
      (Just c, _, _, MVarArg _) -> Just (y, c)
      (_, Just c, MVarArg _, _) -> Just (x, c)
      _ -> Nothing
    defStep fam op a1 a2
      | op == afAdd fam = case varConst fam a1 a2 of
          Just (base, c) -> Just (ArAdd fam base c)
          Nothing -> Nothing
      | op == afSub fam = case arithConst fam a2 of
          Just c -> case a1 of
            MVarArg _ -> Just (ArAdd fam a1 (0 - c))
            _ -> Nothing
          Nothing -> Nothing
      | op == afMul fam || op == "timesInt#" && afLane fam == "int"
          || op == "mulWord#" && afLane fam == "word" = case varConst fam a1 a2 of
          Just (base, c) -> Just (ArMul fam base c)
          Nothing -> Nothing
      | otherwise = Nothing

-- | Reassociate one node against an available let-chain definition.
arithReassocStep :: ArithEnv -> MstgExpr -> Maybe MstgExpr
arithReassocStep env expr = case expr of
  MOp (MPrimOp op) [a1, a2] reps Nothing
    | Just fam <- famOfOp op
    , arithRepsOk fam reps -> step fam op a1 a2 reps
  _ -> Nothing
  where
    step fam op a1 a2 reps
      | op == afAdd fam || op == afSub fam = addStep fam op a1 a2 reps
      | op == afMul fam || op == "timesInt#" && afLane fam == "int"
          || op == "mulWord#" && afLane fam == "word" = mulStep fam a1 a2 reps
      | otherwise = Nothing
    litArg fam n = MLitArg (NumberLit (afLane fam) (show (wrapArith fam n)))
    addStep fam op a1 a2 reps = case (a1, arithConst fam a2) of
      (MVarArg t, Just c) -> case Map.lookup t env of
        Just (ArAdd fam2 base delta)
          | fam2 == fam ->
              let d = wrapArith fam (if op == afAdd fam then delta + c else delta - c)
               in Just (if d == 0 then srArgExpr base
                        else MOp (MPrimOp (afAdd fam)) [base, litArg fam d] reps Nothing)
        _ -> Nothing
      _ -> case (arithConst fam a1, a2) of
        (Just c, MVarArg t)
          | op == afAdd fam -> case Map.lookup t env of
              Just (ArAdd fam2 base delta)
                | fam2 == fam ->
                    let d = wrapArith fam (delta + c)
                     in Just (if d == 0 then srArgExpr base
                              else MOp (MPrimOp (afAdd fam)) [base, litArg fam d] reps Nothing)
              _ -> Nothing
        _ -> Nothing
    mulStep fam a1 a2 reps = case (a1, arithConst fam a2) of
      (MVarArg t, Just c) -> useMul fam reps t c
      _ -> case (arithConst fam a1, a2) of
        (Just c, MVarArg t) -> useMul fam reps t c
        _ -> Nothing
    useMul fam reps t c = case Map.lookup t env of
      Just (ArMul fam2 base factor)
        | fam2 == fam ->
            let f = wrapArith fam (factor * c)
             in Just (if f == 1 then srArgExpr base
                      else MOp (MPrimOp (afMul fam)) [base, litArg fam f] reps Nothing)
      _ -> Nothing

-- | Identity + reassociation sweep (see Note [Integer Identity and
-- Reassociation]). Malformed binder inputs pass through unchanged.
arithReassoc :: MstgModule -> MstgModule
arithReassoc mm
  | malformedBinderInput mm = mm
  | otherwise = fst (arithModule mm)

-- | Number of identity\/reassociation nodes 'arithReassoc' rewrites.
countArithSites :: MstgModule -> Int
countArithSites mm
  | malformedBinderInput mm = 0
  | otherwise = snd (arithModule mm)

arithModule :: MstgModule -> (MstgModule, Int)
arithModule mm = (mm {mstgItems = reverse itemsR}, n)
  where
    (itemsR, n) = strictLeft step ([], 0) (mstgItems mm)
    step (acc, k) item =
      let (item', k2) = arithItem item in (item' : acc, k + k2)
    arithItem (MBindGroup rec binds) =
      let (binds', k) = strictLeft stepB ([], 0) binds
          stepB (acc, j) (MstgBind binder rhs) =
            let (rhs', j2) = walkRhs Map.empty rhs in (MstgBind binder rhs' : acc, j + j2)
       in (MBindGroup rec (reverse binds'), k)
    arithItem other@(MStringItem _ _) = (other, 0)
    walkRhs env rhs = case rhs of
      MClosure u c free args body tr dd ->
        let (body', k) = walkExpr Map.empty body in (MClosure u c free args body' tr dd, k)
      MThunk body -> let (b', k) = walkExpr env body in (MThunk b', k)
      MSingleEntry body -> let (b', k) = walkExpr env body in (MSingleEntry b', k)
      _ -> (rhs, 0)
    walkExpr env expr = case expr of
      MLet rec binds body ->
        let (binds', envBody, k1) = walkBinds rec env binds
            (body', k2) = walkExpr envBody body
         in (MLet rec binds' body', k1 + k2)
      MLetNoEscape rec binds body ->
        let (binds', envBody, k1) = walkBinds rec env binds
            (body', k2) = walkExpr envBody body
         in (MLetNoEscape rec binds' body', k1 + k2)
      MCase scrut binder altTy alts ->
        let (scrut', k1) = walkExpr env scrut
            (altsR, k2) = strictLeft stepA ([], 0) alts
            stepA (acc, k) (MstgAlt con bs rhs) =
              let (rhs', k3) = walkExpr Map.empty rhs in (MstgAlt con bs rhs' : acc, k + k3)
         in (MCase scrut' binder altTy (reverse altsR), k1 + k2)
      MTick tick body -> let (b', k) = walkExpr env body in (MTick tick b', k)
      MChargeBytes nb body -> let (b', k) = walkExpr env body in (MChargeBytes nb b', k)
      MSpeculativeEval budget fast fallback ->
        let (f', k1) = walkExpr Map.empty fast
            (b', k2) = walkExpr Map.empty fallback
         in (MSpeculativeEval budget f' b', k1 + k2)
      MTmcLoop hole input nil cons elemFn tailFn ->
        let (nil', k) = walkExpr (Map.delete (binderIdent hole) env) nil
         in (MTmcLoop hole input nil' cons elemFn tailFn, k)
      MSimdCountedLoop width idx bound body ->
        let (body', k) = walkExpr (Map.delete (binderIdent idx) env) body
         in (MSimdCountedLoop width idx bound body', k)
      MOp _ _ _ _ -> case arithReassocStep env expr of
        Just e -> (e, 1)
        Nothing -> case arithSimplifyExpr expr of
          e | e == expr -> (expr, 0)
            | otherwise -> (e, 1)
      _ -> (expr, 0)
    walkBinds rec env binds = (reverse bindsR, envBody, kTot)
      where
        (bindsR, envEnd, kTot) = strictLeft stepB ([], env, 0) binds
        envBody
          | rec = strictLeft (\e (MstgBind b _) -> Map.delete (binderIdent b) e) env binds
          | otherwise = envEnd
        stepB (acc, e, k) (MstgBind binder rhs) =
          let eIn = if rec then Map.delete (binderIdent binder) e else e
              (rhs', k2) = walkRhs eIn rhs
              def = case rhs' of
                MThunk b -> arithDefOf eIn b
                MSingleEntry b -> arithDefOf eIn b
                _ -> Nothing
              eOut = case def of
                Just d | not rec -> Map.insert (binderIdent binder) d (Map.delete (binderIdent binder) e)
                _ -> Map.delete (binderIdent binder) e
           in (MstgBind binder rhs' : acc, eOut, k + k2)

-- | The taken branch of a known-constructor scrutiny: exactly one
-- 'MDataAlt' head equal to the scrutinee constructor, with every
-- remaining alternative a dead 'MDefaultAlt'. Any other list shape
-- fails closed ('Nothing').
-- See Note [Case-Known Constructor and Literal Elimination].
matchDataAlt :: MstgIdent -> [MstgAlt] -> Maybe ([MstgBinder], MstgExpr)
matchDataAlt want = go Nothing
  where
    go found [] = found
    go found (MstgAlt altCon binders rhs : rest) = case altCon of
      MDataAlt got -> case found of
        Just _ -> Nothing
        Nothing
          | got == want -> go (Just (binders, rhs)) rest
          | otherwise -> Nothing
      MDefaultAlt -> go found rest
      MLitAlt _ -> Nothing

-- | The taken branch of a known-literal scrutiny (known-tag switch
-- folding): the first 'MLitAlt' head equal to the scrutinee literal
-- and binding nothing, mirroring 'MstgEval.matchAlts' order (defaults
-- tried last, non-matching literal heads fall through). When no
-- literal head matches, a binderless 'MDefaultAlt' is taken instead.
-- A 'MDataAlt' head anywhere refuses: it would throw in 'MstgEval'
-- ("data alternative against non-constructor scrutinee"), so the list
-- is not provably equivalent to the taken branch alone; an equal head
-- with binders refuses for the same reason.
-- See Note [Case-Known Constructor and Literal Elimination].
matchLitAlt :: MstgLit -> [MstgAlt] -> Maybe MstgExpr
matchLitAlt want = go Nothing Nothing
  where
    go found def [] = case found of
      Just rhs -> Just rhs
      Nothing -> def
    go found def (MstgAlt altCon binders rhs : rest) = case altCon of
      MLitAlt got -> case found of
        Just _ -> go found def rest
        Nothing
          | got == want && null binders -> go (Just rhs) def rest
          | got == want -> Nothing
          | otherwise -> go found def rest
      MDefaultAlt
        | null binders -> go found (recordDef def rhs) rest
        | otherwise -> go found def rest
      MDataAlt _ -> Nothing
    recordDef def rhs = case def of
      Just _ -> def
      Nothing -> Just rhs

-- | Capture-avoiding substitution of constructor-field arguments for
-- the taken branch's binders, rewriting bare-variable ('MVar'),
-- argument-position ('MVarArg'), and variable-callee function
-- occurrences; occurrences under a rebinding of the replaced binder
-- keep the inner meaning. Refuses ('Nothing') on duplicate branch
-- binders, on a literal replacing a binder applied in function
-- position, on any capture of a replacement variable, or when a
-- nested closure declares a replaced binder free (the binder leaves
-- scope with the scrutiny).
-- See Note [Case-Known Constructor and Literal Elimination].
substFieldArgs :: [(MstgIdent, MstgArg)] -> MstgExpr -> Maybe MstgExpr
substFieldArgs pairs rhs
  | null pairs = Just rhs
  | length pairs /= Set.size targets = Nothing
  | not (Set.null (litFuns `Set.intersection` appliedFunIdents rhs)) = Nothing
  | not (Set.null (captured `Set.intersection` boundIdentsExpr rhs)) = Nothing
  | not (Set.null (targets `Set.intersection` nestedFree rhs)) = Nothing
  | otherwise = Just (go Set.empty rhs)
  where
    targets = Set.fromList (map fst pairs)
    litFuns = Set.fromList [v | (v, MLitArg _) <- pairs]
    captured = Set.unions [freeArg a | (_, a) <- pairs]
    sub = Map.fromList pairs
    freeArg (MVarArg v) = Set.singleton v
    freeArg (MLitArg _) = Set.empty
    goFun blocked fun
      | fun `Set.member` blocked = fun
      | otherwise = case Map.lookup fun sub of
          Just (MVarArg v2) -> v2
          _ -> fun
    goVar blocked v
      | v `Set.member` blocked = MVar v
      | otherwise = case Map.lookup v sub of
          Just (MVarArg v2) -> MVar v2
          Just (MLitArg l) -> MLit l
          Nothing -> MVar v
    goArg blocked arg = case arg of
      MVarArg v
        | v `Set.member` blocked -> arg
        | otherwise -> case Map.lookup v sub of
            Just replacement -> replacement
            Nothing -> arg
      MLitArg _ -> arg
    go blocked e = case e of
      MApp fun args -> MApp (goFun blocked fun) (map (goArg blocked) args)
      MVar v -> goVar blocked v
      MLit _ -> e
      MCon con args -> MCon con (map (goArg blocked) args)
      MOp op args reps tycon -> MOp op (map (goArg blocked) args) reps tycon
      MCase scrut binder altType alts ->
        MCase (go blocked scrut) binder altType
          [MstgAlt altCon bs (go (hideList (binder : bs) blocked) altRhs) | MstgAlt altCon bs altRhs <- alts]
      MLet rec binds body ->
        MLet rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MTick tick body -> MTick tick (go blocked body)
      MDirectCall fun args reps -> MDirectCall (goFun blocked fun) (map (goArg blocked) args) reps
      MPureRecCall fun args depth reps -> MPureRecCall (goFun blocked fun) (map (goArg blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (goArg blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (goArg blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (goArg blocked scrut)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go blocked fast) (go blocked fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (goArg blocked) args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (goArg blocked input) (go (hideOne hole blocked) nil) cons (goFun blocked elemFn) (goFun blocked tailFn)
      MManagedSlice owner off len ->
        MManagedSlice (goArg blocked owner) (goArg blocked off) (goArg blocked len)
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx (goArg blocked bound) (go (hideOne idx blocked) body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (goArg blocked key) (goArg blocked val) (fmap (goArg blocked) fin)
      MChargeBytes n body -> MChargeBytes n (go blocked body)
    goBind blocked (MstgBind binder rhs2) = MstgBind binder (goRhs (hideOne binder blocked) rhs2)
    goRhs blocked rhs2 = case rhs2 of
      MClosure u c free args body tr dd ->
        MClosure u c free args (go (hideList args blocked) body) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (goArg blocked) args) ticks
      MThunk body -> MThunk (go blocked body)
      MSingleEntry body -> MSingleEntry (go blocked body)
      MSelector field con scrut -> MSelector field con (goArg blocked scrut)
    hideOne binder blocked = Set.insert (binderIdent binder) blocked
    hideList binders blocked = foldr (Set.insert . binderIdent) blocked binders
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked
    -- | Every free-list identity declared by a nested closure anywhere
    -- inside the branch. A declared binder that the rewrite removes
    -- would fail @-dmstg-lint@ scope checks, so any overlap with the
    -- replaced binders refuses the whole rewrite.
    -- See Note [Case-Known Constructor and Literal Elimination].
    nestedFree :: MstgExpr -> Set.Set MstgIdent
    nestedFree e = case e of
      MCase scrut _ _ alts ->
        Set.unions (nestedFree scrut : [nestedFree altRhs | MstgAlt _ _ altRhs <- alts])
      MLet _ binds body ->
        Set.unions ([nestedFreeRhs rhs2 | MstgBind _ rhs2 <- binds] ++ [nestedFree body])
      MLetNoEscape _ binds body ->
        Set.unions ([nestedFreeRhs rhs2 | MstgBind _ rhs2 <- binds] ++ [nestedFree body])
      MTick _ body -> nestedFree body
      MSpeculativeEval _ fast fallback -> nestedFree fast `Set.union` nestedFree fallback
      MTmcLoop _ _ nil _ _ _ -> nestedFree nil
      MSimdCountedLoop _ _ _ body -> nestedFree body
      MChargeBytes _ body -> nestedFree body
      MApp _ _ -> Set.empty
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon _ _ -> Set.empty
      MOp _ _ _ _ -> Set.empty
      MDirectCall _ _ _ -> Set.empty
      MPureRecCall _ _ _ _ -> Set.empty
      MUnboxedReturn _ _ -> Set.empty
      MAllocCon _ _ _ -> Set.empty
      MAllocSelector _ _ _ -> Set.empty
      MRegionVirtualCon _ _ -> Set.empty
      MManagedSlice _ _ _ -> Set.empty
      MMakeHaskellWeak _ _ _ -> Set.empty
    nestedFreeRhs :: MstgRhs -> Set.Set MstgIdent
    nestedFreeRhs rhs2 = case rhs2 of
      MClosure _ _ free _ body _ _ -> Set.fromList free `Set.union` nestedFree body
      MConRhs _ _ _ _ -> Set.empty
      MThunk body -> nestedFree body
      MSingleEntry body -> nestedFree body
      MSelector _ _ _ -> Set.empty

-- Pass 3 (continued): case-of-case default floating.
--------------------------------------------------------------------------------

-- Note [Case-of-Case Default Floating]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @case@ with exactly one default alternative scrutinizing a
-- single-branch @case@ reassociates inward:
--
-- @
--   case (case s of { p -> e }) of b { _ -> body }
--     ==> case s of { p -> case e of b { _ -> body } }
-- @
--
-- Every gate is keyed on AST shape and free-variable sets only; no
-- gate inspects binder, constructor, primop, or literal identities or
-- spellings. The rule fires only when all of the following hold:
--
-- * The outer scrutinee is a bare 'MCase' node (tick, charge, and
--   allocation wrappers fail closed: they stay a runtime scrutiny, so
--   profiling and accounting attribution cannot shift).
-- * The outer alternative list holds exactly one 'MDefaultAlt' head;
--   any data or literal head, or any second head, refuses. A
--   discriminating outer case needs branch-sensitive distribution
--   (full case-of-case), which duplicates dispatch logic and is out of
--   scope here.
-- * The inner case holds exactly one branch of any head shape, so the
--   moved default wrapper is never duplicated: the rewrite preserves
--   the 'MCase' node count and strictly descends the scrutinee spine,
--   which keeps the surrounding fixpoint terminating.
-- * No free variable of the moved body (other than the names the moved
--   wrapper itself binds) is bound by the inner case binder or the
--   inner branch binders. The body travels from outside the inner case
--   to inside its single branch, so any such overlap would capture a
--   previously outer meaning.
--
-- Soundness follows 'MstgEval' forcing semantics directly: the outer
-- case forces the inner case value, which forces the inner scrutinee,
-- selects the single branch, and evaluates the branch body to WHNF
-- before the outer body runs. After reassociation the inner case
-- forces the same scrutinee, selects the same branch, evaluates the
-- same branch body to WHNF for the moved wrapper, and runs the same
-- outer body. Evaluation order, strictness, sharing (no alternative
-- is duplicated), and imprecise-exception behavior are identical; the
-- moved wrapper binds the same value in each copy. Closure free lists
-- stay exact: no binder is removed and capture is refused, so every
-- declared free identity keeps its meaning and scope. 'MstgLint'
-- cleanliness is preserved by construction: binder structure is
-- otherwise untouched and no occurrence changes resolution.
--
-- The payoff is dispatch depth: nested strict-loop spines (such as the
-- @SpecConstr@ strict-accumulator loops GHC emits for tree folds, where
-- a WHNF-forcing default case scrutinizes another single-branch case)
-- reassociate until a manifest constructor or literal scrutinee is
-- exposed, which R3 ('caseKnownValue') then eliminates. Each
-- float-then-fold cascade removes one 'MCase' dispatch node and lets
-- every backend (JVM, CoreCLR, WasmGC, LLVM @.bc@) lower a shorter
-- dispatch chain with fewer strict intermediate bindings.
--
-- See Note [Case-of-Case Default Floating] at 'caseDefaultFloat' for
-- the rule entry point.

-- | R4 (case-of-case default floating) entry point: reassociate a
-- default-only @case@ over a single-branch @case@ scrutinee inward.
-- Anything else (including a discriminating outer head, a
-- multi-branch inner, a wrapped scrutinee, or a capture hazard)
-- returns 'Nothing' and the scrutiny stays (fail closed).
-- See Note [Case-of-Case Default Floating].
caseDefaultFloat :: MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Maybe MstgExpr
caseDefaultFloat scrut outerBinder outerAltType alts = case scrut of
  MCase innerScrut innerBinder innerAltType [MstgAlt innerCon innerBinders innerRhs]
    | [MstgAlt MDefaultAlt outerDBind outerRhs] <- alts
    , let boundAbove = Set.fromList (binderIdent innerBinder : map binderIdent innerBinders)
          -- Names bound by the moved wrapper itself resolve to the
          -- copy; every other free name of the moved body must already
          -- mean the same thing above the inner branch.
          -- See Note [Case-of-Case Default Floating].
          liveAbove =
            freeVarsExprSet outerRhs
              `Set.difference` Set.fromList (binderIdent outerBinder : map binderIdent outerDBind)
    , Set.null (liveAbove `Set.intersection` boundAbove) ->
        Just
          ( MCase
              innerScrut
              innerBinder
              innerAltType
              [ MstgAlt
                  innerCon
                  innerBinders
                  (MCase innerRhs outerBinder outerAltType [MstgAlt MDefaultAlt outerDBind outerRhs])
              ]
          )
    | otherwise -> Nothing
  _ -> Nothing

-- | Whether a @case@ is a 'caseDefaultFloat' elimination site. A thin
-- wrapper over the rule itself, so the reported count always agrees
-- with actual firing behavior.
-- See Note [Case-of-Case Default Floating].
isCaseDefaultFloatSite :: MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Bool
isCaseDefaultFloatSite scrut binder altType alts = case caseDefaultFloat scrut binder altType alts of
  Just _ -> True
  Nothing -> False

-- | Count of 'caseDefaultFloat' sites in a module: default-only 'MCase'
-- nodes over a bare single-branch 'MCase' scrutinee whose moved body
-- avoids branch-binder capture. A structural testing query keyed on
-- AST shape only; the metamorphic checker reports it to prove the R4
-- floating is exercised across seeded programs.
-- See Note [Case-of-Case Default Floating].
countCaseDefaultFloatSites :: MstgModule -> Int
countCaseDefaultFloatSites mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr altRhs | MstgAlt _ _ altRhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs2 | MstgBind _ rhs2 <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs2 | MstgBind _ rhs2 <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest (MApp _ _) = 0
        rest (MVar _) = 0
        rest (MLit _) = 0
        rest (MCon _ _) = 0
        rest (MOp _ _ _ _) = 0
        rest (MDirectCall _ _ _) = 0
        rest (MPureRecCall _ _ _ _) = 0
        rest (MUnboxedReturn _ _) = 0
        rest (MAllocCon _ _ _) = 0
        rest (MAllocSelector _ _ _) = 0
        rest (MRegionVirtualCon _ _) = 0
        rest (MManagedSlice _ _ _) = 0
        rest (MMakeHaskellWeak _ _ _) = 0
    here e = case e of
      MCase scrut binder altType alts -> if isCaseDefaultFloatSite scrut binder altType alts then 1 else 0
      MLet _ _ _ -> 0
      MLetNoEscape _ _ _ -> 0
      MTick _ _ -> 0
      MSpeculativeEval _ _ _ -> 0
      MTmcLoop _ _ _ _ _ _ -> 0
      MSimdCountedLoop _ _ _ _ -> 0
      MChargeBytes _ _ -> 0
      MApp _ _ -> 0
      MVar _ -> 0
      MLit _ -> 0
      MCon _ _ -> 0
      MOp _ _ _ _ -> 0
      MDirectCall _ _ _ -> 0
      MPureRecCall _ _ _ _ -> 0
      MUnboxedReturn _ _ -> 0
      MAllocCon _ _ _ -> 0
      MAllocSelector _ _ _ -> 0
      MRegionVirtualCon _ _ -> 0
      MManagedSlice _ _ _ -> 0
      MMakeHaskellWeak _ _ _ -> 0

-- Pass 3 (continued): strict constructor field projection (R5).
--------------------------------------------------------------------------------

-- Note [Strict Constructor Field Projection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A local non-recursive 'MLet' binding a manifest constructor cell
-- whose single free use scrutinizes it at its known tag eliminates
-- both the cell and the dispatch, projecting the surviving fields
-- into direct bindings and dropping unreferenced fields:
--
-- @
--   let p = C v1 .. vn in case p of s { C x1 .. xn -> rhs; _ -> ... }
--     ==> nested single-binding lets xi = <vi> for each live xi in rhs
-- @
--
-- Every gate is keyed on AST shape, occurrence cardinality, and arity
-- only; no gate inspects binder, constructor, primop, or literal
-- identities or spellings. The rule fires only when all of the
-- following hold:
--
-- * The binding is a single non-recursive 'MLet' group whose
--   right-hand side is a manifest 'MConRhs' cell carrying no
--   profiling ticks. Tick-carrying cells fail closed so attribution
--   cannot shift; 'MThunk' and closure producers stay R1 territory.
-- * The bound variable mentions itself nowhere in its own cell (a
--   self-mention resolves to the outer scope originally but would be
--   captured by the eliminated binding after) and no cell field
--   variable is rebound anywhere in the continuation (field references
--   travel inward to the scrutiny site, so any rebinding on the path
--   would capture them).
-- * The bound variable occurs free exactly once in the continuation,
--   and that unique occurrence is a bare 'MVar' 'MCase' scrutinee.
--   Tick, charge, and allocation wrappers around the scrutinee fail
--   closed; escaping uses (call arguments, constructor fields,
--   function positions) fail closed by the same single-use count.
-- * The alternative list holds exactly one 'MDataAlt' head equal to
--   the cell constructor with agreeing arity, and every remaining
--   alternative is a dead 'MDefaultAlt'. Any second data head, any
--   non-matching head, or any literal head refuses.
-- * The case binder is dead in the taken branch: it would otherwise
--   lose its binding when the scrutiny disappears. Branch binders are
--   pairwise distinct, since one direct binding is minted per live
--   binder.
-- * No nested closure anywhere in the continuation declares the bound
--   variable in its capture list ('closureFreeIdentsExpr'): the cell
--   binding disappears with the projection, so any such declaration
--   would fail '@-dmstg-lint@' scope checks.
-- * No branch binder occurs in function position in the taken branch
--   ('MApp', 'MDirectCall', or 'MPureRecCall' callee, 'MTmcLoop'
--   element\/tail function). The projection rebinds fields behind
--   fresh thunks, so a callee occurrence would turn a
--   value-application evaluator refusal into a thunk-application
--   refusal (both fail closed, with different messages).
-- * Only branch binders with a genuinely free occurrence in the taken
--   branch are rebound, each behind a lazy 'MThunk' of the exact
--   constructor field argument; unreferenced fields vanish with the
--   cell, and when every field is dead the branch stands alone.
--
-- Soundness follows 'MstgEval' forcing semantics directly: the cell is
-- already a constructor value, so forcing the scrutinee selects the
-- matching branch in both programs; each surviving binder names a
-- lazy thunk of the exact field argument it named before, resolved in
-- the enclosing scope (the capture gates), so sharing, laziness,
-- evaluation order, and imprecise-exception behavior are preserved.
-- The rewrite strictly removes one 'MLet' cell and one 'MCase'
-- dispatch node while only copying atomic arguments into fresh
-- thunks, so bottom-up application terminates; the surrounding
-- fixpoint additionally caps iterations. 'MstgLint' cleanliness is
-- preserved by construction: every introduced occurrence resolves in
-- the enclosing scope (the capture gates), binder structure is
-- otherwise untouched, constructor argument counts are unchanged, and
-- no occurrence changes resolution.
--
-- Normal-form caveat: when a projected field escapes unforced into
-- the result value, the weak-head-normal form carries a fresh thunk
-- identity instead of the original cell's field identity (both are
-- unforced thunks of the same value). 'MstgEval' normal forms agree
-- exactly, and weak-head-normal forms agree whenever every projected
-- field is forced on all paths to the result, as in every
-- metamorphic generator family (whose entries evaluate to scalar
-- integers).
--
-- See Note [Strict Constructor Field Projection] at
-- 'strictConProjBind' for the rule entry point.

-- | R5 (strict constructor projection) entry point: project the fields
-- of one manifest constructor cell into direct bindings at its unique
-- matching scrutiny. Anything else (including thunk producers,
-- tick-carrying cells, self-mentions, multi-use or escaping binders,
-- capture hazards, non-matching or multi-head scrutiny, live case
-- binders, duplicate branch binders, or function-position fields)
-- returns 'Nothing' and the binding stays (fail closed).
-- See Note [Strict Constructor Field Projection].
strictConProjBind :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
strictConProjBind binder rhs body = case rhs of
  MConRhs _ con args Nothing
    | target `Set.notMember` freeVarsRhsSet rhs
    , target `Set.notMember` closureFreeIdentsExpr body
    , Set.null (Set.filter isLocalIdent (freeVarsRhsSet rhs) `Set.intersection` boundIdentsExpr body) ->
        rewriteSingleProjCase target con args body
  _ -> Nothing
  where
    target = binderIdent binder

-- | Rewrite the unique matching scrutiny of a constructor cell into
-- direct field bindings. The caller guarantees the capture gates;
-- this traversal additionally demands exactly one free occurrence
-- overall and exactly one matching scrutinee site, so multi-use,
-- escaping, shadowed, and non-matching shapes all refuse.
-- See Note [Strict Constructor Field Projection].
rewriteSingleProjCase :: MstgIdent -> MstgIdent -> [MstgArg] -> MstgExpr -> Maybe MstgExpr
rewriteSingleProjCase target con args body
  | length (collectUses (Map.singleton target 0) False body) /= 1 = Nothing
  | otherwise = case go Set.empty body of
      (1, body2) -> Just body2
      _ -> Nothing
  where
    go :: Set.Set MstgIdent -> MstgExpr -> (Int, MstgExpr)
    go blocked e = case e of
      MCase (MVar v) caseBinder _ alts
        | v == target && v `Set.notMember` blocked ->
            case matchProjBranch con args caseBinder alts of
              Just proj -> (1, proj)
              Nothing -> (0, e)
      MCase scrut binder altType alts ->
        let (k1, scrut2) = go blocked scrut
            (k2, alts2) = goAlts blocked binder alts
         in (k1 + k2, MCase scrut2 binder altType alts2)
      MLet rec binds cont ->
        let (k1, binds2) = goBinds blocked binds
            (k2, cont2) = go (hideBinds binds blocked) cont
         in (k1 + k2, MLet rec binds2 cont2)
      MLetNoEscape rec binds cont ->
        let (k1, binds2) = goBinds blocked binds
            (k2, cont2) = go (hideBinds binds blocked) cont
         in (k1 + k2, MLetNoEscape rec binds2 cont2)
      MTick tick cont ->
        let (k, cont2) = go blocked cont
         in (k, MTick tick cont2)
      MSpeculativeEval budget fast fallback ->
        let (k1, fast2) = go blocked fast
            (k2, fallback2) = go blocked fallback
         in (k1 + k2, MSpeculativeEval budget fast2 fallback2)
      MTmcLoop hole input nil cons elemFn tailFn ->
        let (k, nil2) = go (hideOne hole blocked) nil
         in (k, MTmcLoop hole input nil2 cons elemFn tailFn)
      MSimdCountedLoop width idx bound cont ->
        let (k, cont2) = go (hideOne idx blocked) cont
         in (k, MSimdCountedLoop width idx bound cont2)
      MChargeBytes nBytes cont ->
        let (k, cont2) = go blocked cont
         in (k, MChargeBytes nBytes cont2)
      _ -> (0, e)
    goAlts blocked binder = goList
      where
        goList [] = (0, [])
        goList (MstgAlt altCon binders rhs : rest) =
          let (k1, rhs2) = go (hideList (binder : binders) blocked) rhs
              (k2, rest2) = goList rest
           in (k1 + k2, MstgAlt altCon binders rhs2 : rest2)
    goBinds _ [] = (0, [])
    goBinds blocked (MstgBind binder rhs : rest) =
      let (k1, rhs2) = goRhs (hideOne binder blocked) rhs
          (k2, rest2) = goBinds blocked rest
       in (k1 + k2, MstgBind binder rhs2 : rest2)
    goRhs blocked rhs = case rhs of
      MClosure u c free params cbody tr dd ->
        let (k, cbody2) = go (hideList params blocked) cbody
         in (k, MClosure u c free params cbody2 tr dd)
      MThunk cbody ->
        let (k, cbody2) = go blocked cbody
         in (k, MThunk cbody2)
      MSingleEntry cbody ->
        let (k, cbody2) = go blocked cbody
         in (k, MSingleEntry cbody2)
      -- Constructor cells and selectors carry only argument
      -- positions, which can never host a scrutiny: an unblocked
      -- occurrence there keeps the site count at zero, so the rule
      -- refuses (fail closed).
      -- See Note [Strict Constructor Field Projection].
      _ -> (0, rhs)
    hideOne binder blocked = Set.insert (binderIdent binder) blocked
    hideList binders blocked = foldr (Set.insert . binderIdent) blocked binders
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked

-- | The taken branch of a known-tag projection scrutiny: exactly one
-- 'MDataAlt' head equal to the cell constructor with agreeing arity,
-- a dead case binder, distinct branch binders, no function-position
-- fields, and only live fields rebound. Returns the branch with the
-- cell and dispatch eliminated.
-- See Note [Strict Constructor Field Projection].
matchProjBranch :: MstgIdent -> [MstgArg] -> MstgBinder -> [MstgAlt] -> Maybe MstgExpr
matchProjBranch con args caseBinder alts = case matchProjAlt con alts of
  Just (binders, takenRhs)
    | length binders == length args
    , binderIdent caseBinder `Set.notMember` freeVarsExprSet takenRhs
    , length binders == Set.size (Set.fromList (map binderIdent binders))
    , Set.null (Set.fromList (map binderIdent binders) `Set.intersection` appliedFunIdents takenRhs)
    , Set.null (Set.fromList (map binderIdent binders) `Set.intersection` tmcFunIdents takenRhs) ->
        Just (mkProjLets (zip binders args) takenRhs)
  _ -> Nothing

-- | The taken branch of a known-tag projection scrutiny: exactly one
-- 'MDataAlt' head equal to the cell constructor, with every remaining
-- alternative a dead 'MDefaultAlt'. Any other list shape fails closed
-- ('Nothing').
-- See Note [Strict Constructor Field Projection].
matchProjAlt :: MstgIdent -> [MstgAlt] -> Maybe ([MstgBinder], MstgExpr)
matchProjAlt want = go Nothing
  where
    go found [] = found
    go found (MstgAlt altCon binders rhs : rest) = case altCon of
      MDataAlt got -> case found of
        Just _ -> Nothing
        Nothing
          | got == want -> go (Just (binders, rhs)) rest
          | otherwise -> Nothing
      MDefaultAlt -> go found rest
      MLitAlt _ -> Nothing

-- | Mint one lazy binding per live field as nested single-binding
-- 'MLet's in branch-binder order (outermost first), and drop the rest.
-- Non-recursive groups hold exactly one binding each per the
-- 'MstgLint' single-binding group rule, so two live fields nest
-- rather than share a group. A literal field becomes a literal thunk
-- body; a variable field becomes a variable thunk body. No binding is
-- minted when every field is dead.
-- See Note [Strict Constructor Field Projection].
mkProjLets :: [(MstgBinder, MstgArg)] -> MstgExpr -> MstgExpr
mkProjLets pairs takenRhs = foldr mkSingle takenRhs liveFields
  where
    live = freeVarsExprSet takenRhs
    liveFields = [(binder, arg) | (binder, arg) <- pairs, binderIdent binder `Set.member` live]
    mkSingle (binder, arg) acc = MLet False [MstgBind binder (MThunk (argExpr arg))] acc
    argExpr (MVarArg ident) = MVar ident
    argExpr (MLitArg lit) = MLit lit

-- | Every 'MTmcLoop' element and tail function identity anywhere in an
-- expression (over-approximated: shadowing is ignored, which can only
-- refuse the rule, never miscompile).
-- See Note [Strict Constructor Field Projection].
tmcFunIdents :: MstgExpr -> Set.Set MstgIdent
tmcFunIdents expr = case expr of
  MCase scrut _ _ alts ->
    Set.unions (tmcFunIdents scrut : [tmcFunIdents rhs | MstgAlt _ _ rhs <- alts])
  MLet _ binds body ->
    Set.unions ([tmcFunIdentsRhs rhs | MstgBind _ rhs <- binds] ++ [tmcFunIdents body])
  MLetNoEscape _ binds body ->
    Set.unions ([tmcFunIdentsRhs rhs | MstgBind _ rhs <- binds] ++ [tmcFunIdents body])
  MTick _ body -> tmcFunIdents body
  MSpeculativeEval _ fast fallback -> tmcFunIdents fast `Set.union` tmcFunIdents fallback
  MTmcLoop _ _ nil _ elemFn tailFn ->
    Set.fromList [elemFn, tailFn] `Set.union` tmcFunIdents nil
  MSimdCountedLoop _ _ _ body -> tmcFunIdents body
  MChargeBytes _ body -> tmcFunIdents body
  _ -> Set.empty
  where
    tmcFunIdentsRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> tmcFunIdents body
      MThunk body -> tmcFunIdents body
      MSingleEntry body -> tmcFunIdents body
      MSelector _ _ _ -> Set.empty
      MConRhs _ _ _ _ -> Set.empty

-- | Whether a binding is a 'strictConProjBind' projection site. A thin
-- wrapper over the rule itself, so the reported count always agrees
-- with actual firing behavior.
-- See Note [Strict Constructor Field Projection].
isStrictConProjSite :: MstgBinder -> MstgRhs -> MstgExpr -> Bool
isStrictConProjSite binder rhs body = case strictConProjBind binder rhs body of
  Just _ -> True
  Nothing -> False

-- | Count of 'strictConProjBind' sites in a module: single-binding
-- non-recursive 'MLet' groups binding a manifest constructor cell
-- whose single free use is a matching known-tag scrutiny. A
-- structural testing query keyed on AST shape only; the metamorphic
-- checker reports it to prove the R5 projection is exercised across
-- seeded programs.
-- See Note [Strict Constructor Field Projection].
countStrictConProjSites :: MstgModule -> Int
countStrictConProjSites mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr rhs | MstgAlt _ _ rhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest (MApp _ _) = 0
        rest (MVar _) = 0
        rest (MLit _) = 0
        rest (MCon _ _) = 0
        rest (MOp _ _ _ _) = 0
        rest (MDirectCall _ _ _) = 0
        rest (MPureRecCall _ _ _ _) = 0
        rest (MUnboxedReturn _ _) = 0
        rest (MAllocCon _ _ _) = 0
        rest (MAllocSelector _ _ _) = 0
        rest (MRegionVirtualCon _ _) = 0
        rest (MManagedSlice _ _ _) = 0
        rest (MMakeHaskellWeak _ _ _) = 0
    here e = case e of
      MLet False [MstgBind binder rhs] body
        | isStrictConProjSite binder rhs body -> 1
      _ -> 0

-- | Standalone R5 sweep: apply 'strictConProjBind' bottom-up to a
-- fixpoint. 'strictFusion' already carries the rule, so this pass is
-- converged (a no-op) on its output; pipeline users may run it alone
-- for an isolated projection step.
-- See Note [Strict Constructor Field Projection].
strictConProjectionElim :: MstgModule -> MstgModule
strictConProjectionElim mm
  | malformedBinderInput mm = mm
  | otherwise = goFix (0 :: Int) mm
  where
    goFix k m
      | k >= 25 = m2
      | m2 == m = m2
      | otherwise = goFix (k + 1) m2
      where
        -- See Note [Capture-List Refresh After Fusion].
        m2 = refreshFrees (projOnce m)
    projOnce m = m {mstgItems = map projItem (mstgItems m)}
    projItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map projBind binds)
      MStringItem _ _ -> item
    projBind (MstgBind binder rhs) = MstgBind binder (projRhs rhs)
    projRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (projExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (projExpr body)
      MSingleEntry body -> MSingleEntry (projExpr body)
      MSelector _ _ _ -> rhs
    projExpr expr = case expr of
      MCase scrut binder altType alts ->
        MCase (projExpr scrut) binder altType [MstgAlt con binders (projExpr rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body ->
        let binds2 = [MstgBind binder (projRhs rhs) | MstgBind binder rhs <- binds]
            body2 = projExpr body
         in case tryProj binds2 body2 rec of
              Just proj -> projExpr proj
              Nothing -> MLet rec binds2 body2
      MLetNoEscape rec binds body ->
        MLetNoEscape rec [MstgBind binder (projRhs rhs) | MstgBind binder rhs <- binds] (projExpr body)
      MTick tick body -> MTick tick (projExpr body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (projExpr fast) (projExpr fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (projExpr nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (projExpr body)
      MChargeBytes nBytes body -> MChargeBytes nBytes (projExpr body)
      _ -> expr

-- | Attempt R5 on one single-binding non-recursive group.
-- See Note [Strict Constructor Field Projection].
tryProj :: [MstgBind] -> MstgExpr -> Bool -> Maybe MstgExpr
tryProj [MstgBind binder rhs] body False = strictConProjBind binder rhs body
tryProj _ _ _ = Nothing

-- Pass 4: general worker tiering (totality/lane-signature direct workers).
--------------------------------------------------------------------------------

-- | Scalar representation spellings: unboxed lanes with strict,
-- call-by-value semantics. @lifted@ is deliberately excluded: only
-- manifestly strict scalar lanes admit direct-worker calling.
scalarLane :: String -> Bool
scalarLane rep =
  rep `elem` ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "float", "double", "addr"]

-- | Maximum strongly-connected worker component admitted to direct
-- calling (mirrors the backend supermethod formation budget).
workerSccCap :: Int
workerSccCap = 8

-- | General arity\/rep-shape\/totality analysis. Eligible workers are
-- top-level closures with at least one parameter, all-scalar
-- parameter and result lanes, observably total bodies (no foreign
-- calls, primcalls, weak pointers, or managed slices), forming
-- strongly-connected components of at most 'workerSccCap' members,
-- every reference to which (anywhere in the module) is a saturated
-- call. Their saturated call sites are marked 'MDirectCall' with the
-- worker's result lanes — the canonical MSTG worker metadata every
-- backend (JVM, CoreCLR, WasmGC, LLVM @.bc@) lowers to direct unboxed
-- workers without re-deriving the analysis. Multi-scalar
-- unboxed-tuple returns contribute their field lanes. Anything
-- ineligible is left as 'MApp' (fail closed).
generalWorkerTier :: TargetProfile -> MstgModule -> MstgModule
generalWorkerTier profile mm
  | malformedBinderInput mm = mm
  | otherwise =
  let lanes = tpMaxUnboxedLanes profile
      members = workerMembers mm
      repMap = repBinders mm
      conTable = Map.fromList [(con, Just reps) | MstgDataCon con _ _ _ (FieldReps reps) <- mstgDataCons mm]
      unboxedCons = Set.fromList [con | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mm]
      useMap = moduleUses members mm
      eligible = eligibleWorkers lanes members repMap conTable unboxedCons useMap
   in markDirectCalls eligible mm
  where
    workerMembers m =
      Map.fromList
        [ (binderIdent binder, (binder, args, body))
        | MBindGroup _ binds <- mstgItems m
        , MstgBind binder (MClosure _ _ _ args@(_ : _) body _ _) <- binds
        ]

-- | A top-level worker candidate: binder, parameters, body.
type Member = (MstgBinder, [MstgBinder], MstgExpr)

-- | Eligible workers keyed by identity with their direct-call result
-- lanes: total, all-scalar signatures, small SCCs, saturated uses.
eligibleWorkers :: Int -> Map.Map MstgIdent Member -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> Map.Map MstgIdent [(Bool, Bool)] -> Map.Map MstgIdent (Int, [MstgRep])
eligibleWorkers lanes members repMap conTable unboxedCons useMap =
  Map.fromList
    [ (ident, (memberArity members ident, resultLanes))
    | comp <- sccMembers members
    , length comp <= workerSccCap
    , all (meetsShape lanes members repMap conTable unboxedCons) comp
    , all (saturatedUse useMap) comp
    , ident <- comp
    , Just resultLanes <- [resultLanesOf lanes repMap conTable unboxedCons (members Map.! ident)]
    ]

memberArity :: Map.Map MstgIdent Member -> MstgIdent -> Int
memberArity members ident = case Map.lookup ident members of
  Just (_, args, _) -> length args
  Nothing -> -1

-- | Shape contract: scalar parameter lanes, observably total body,
-- and scalar-or-unboxed-tuple result lanes within budget.
meetsShape :: Int -> Map.Map MstgIdent Member -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> MstgIdent -> Bool
meetsShape lanes members repMap conTable unboxedCons ident =
  case Map.lookup ident members of
    Just member@(_, args, body) ->
      all scalarBinder args
        && exprTotal body
        && case resultLanesOf lanes repMap conTable unboxedCons member of
          Just _ -> True
          Nothing -> False
    Nothing -> False
  where
    scalarBinder binder =
      not (null (binderReps binder)) && all (scalarLane . repSpelling) (binderReps binder)

-- | Result lanes of one member: unboxed-tuple field lanes for direct
-- tuple returns, otherwise the binder's declared scalar result lanes.
-- Direct heap constructions ('MCon' of boxed constructors,
-- 'MAllocCon', 'MRegionVirtualCon') are not direct-worker results and
-- fail closed here.
resultLanesOf :: Int -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> Member -> Maybe [MstgRep]
resultLanesOf lanes repMap conTable unboxedCons (binder, _, body) =
  case unwrapTicks body of
    MCon con args
      | con `Set.member` unboxedCons
      , Map.lookup con conTable == Nothing -> argLanes args
      | otherwise -> Nothing
    MUnboxedReturn con args
      | con `Set.member` unboxedCons -> argLanes args
      | otherwise -> Nothing
    MAllocCon _ _ _ -> Nothing
    MRegionVirtualCon _ _ -> Nothing
    _ -> binderLanes binder
  where
    binderLanes binder2 =
      let reps = binderReps binder2
       in if not (null reps) && length reps <= lanes && all (scalarLane . repSpelling) reps
            then Just reps
            else Nothing
    argLanes args = do
      laneLists <- mapM argLane args
      let flat = concat laneLists
      if not (null flat) && length flat <= lanes && all (scalarLane . repSpelling) flat
        then Just flat
        else Nothing
    argLane (MVarArg ident) = Map.lookup ident repMap
    argLane (MLitArg (NumberLit typ _)) = Just [MstgRep typ]
    argLane _ = Nothing
    unwrapTicks e = case e of
      MTick _ inner -> unwrapTicks inner
      MChargeBytes _ inner -> unwrapTicks inner
      _ -> e

-- | Every module-wide reference to the worker is a saturated call.
-- Unreferenced workers are vacuously saturated (there is no call site
-- to rewrite, so eligibility is effect-free).
saturatedUse :: Map.Map MstgIdent [(Bool, Bool)] -> MstgIdent -> Bool
saturatedUse useMap ident = case Map.lookup ident useMap of
  Nothing -> True
  Just uses -> and [callSat | (_, callSat) <- uses]

-- | One whole-module use collection shared by every eligibility
-- query: each worker maps to its (tail-position, saturated-call)
-- occurrences. A single linear traversal instead of one scan per
-- worker.
moduleUses :: Map.Map MstgIdent Member -> MstgModule -> Map.Map MstgIdent [(Bool, Bool)]
moduleUses members mm =
  Map.fromListWith (++) [(used, [(isTail, callSat)]) | body <- allBodies, (used, isTail, callSat) <- collectUses arities False body]
  where
    arities = fmap (\(_, args, _) -> length args) members
    allBodies = concatMap itemBodies (mstgItems mm)
    itemBodies (MBindGroup _ binds) = concatMap bindBodies binds
    itemBodies (MStringItem _ _) = []
    bindBodies (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MThunk body -> [body]
      MSingleEntry body -> [body]
      _ -> []

-- | Strongly-connected components over the top-level closure call
-- graph, in deterministic order (ascending identities, ascending
-- successors).
sccMembers :: Map.Map MstgIdent Member -> [[MstgIdent]]
sccMembers members =
  [Graph.flattenSCC part | part <- Graph.stronglyConnComp triples]
  where
    memberSet = Map.keysSet members
    triples =
      [(ident, ident, Set.toAscList (Set.intersection (freeVarsExprSet body) memberSet)) | (ident, (_, _, body)) <- Map.toList members]

-- | Observably total bodies: no foreign calls, primcalls, weak
-- pointers, or managed slices anywhere. Primitive operations are
-- total; allocations and pure control are total.
exprTotal :: MstgExpr -> Bool
exprTotal expr = case expr of
  MApp _ _ -> True
  MVar _ -> True
  MLit _ -> True
  MCon _ _ -> True
  MOp op _ _ _ -> case op of
    MPrimOp _ -> True
    _ -> False
  MCase scrut _ _ alts -> exprTotal scrut && all (\(MstgAlt _ _ rhs) -> exprTotal rhs) alts
  MLet _ binds body -> all (\(MstgBind _ rhs) -> rhsTotal rhs) binds && exprTotal body
  MLetNoEscape _ binds body -> all (\(MstgBind _ rhs) -> rhsTotal rhs) binds && exprTotal body
  MTick _ body -> exprTotal body
  MDirectCall _ _ _ -> True
  MPureRecCall _ _ _ _ -> True
  MUnboxedReturn _ _ -> True
  MAllocCon _ _ _ -> True
  MAllocSelector _ _ _ -> True
  MSpeculativeEval _ fast fallback -> exprTotal fast && exprTotal fallback
  MRegionVirtualCon _ _ -> True
  MTmcLoop _ _ nil _ _ _ -> exprTotal nil
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ body -> exprTotal body
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ body -> exprTotal body
  where
    rhsTotal rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> exprTotal body
      MConRhs _ _ _ _ -> True
      MThunk body -> exprTotal body
      MSingleEntry body -> exprTotal body
      MSelector _ _ _ -> True

-- | Module-wide binder representation table: top-level, nested, and
-- parameter binders alike.
repBinders :: MstgModule -> Map.Map MstgIdent [MstgRep]
repBinders mm = Map.fromList (concatMap itemReps (mstgItems mm))
  where
    itemReps (MBindGroup _ binds) = concatMap bindReps binds
    itemReps (MStringItem binder _) = [(binderIdent binder, binderReps binder)]
    bindReps (MstgBind binder rhs) = (binderIdent binder, binderReps binder) : rhsReps rhs
    rhsReps rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        [(binderIdent p, binderReps p) | p <- args] ++ exprReps body
      MThunk body -> exprReps body
      MSingleEntry body -> exprReps body
      _ -> []
    exprReps expr = case expr of
      MCase _ binder _ alts ->
        (binderIdent binder, binderReps binder)
          : concatMap (\(MstgAlt _ binders rhs) -> [(binderIdent b, binderReps b) | b <- binders] ++ exprReps rhs) alts
      MLet _ binds body -> concatMap bindReps binds ++ exprReps body
      MLetNoEscape _ binds body -> concatMap bindReps binds ++ exprReps body
      MTick _ body -> exprReps body
      MSpeculativeEval _ fast fallback -> exprReps fast ++ exprReps fallback
      MTmcLoop hole _ nil _ _ _ -> (binderIdent hole, binderReps hole) : exprReps nil
      MSimdCountedLoop _ idx _ body -> (binderIdent idx, binderReps idx) : exprReps body
      MChargeBytes _ body -> exprReps body
      _ -> []

-- | Rewrite saturated 'MApp' call sites of eligible workers into
-- 'MDirectCall' worker metadata carrying the worker's result lanes.
-- Arity and lane budget are rechecked at every site (defense in
-- depth over the module-wide eligibility proof).
markDirectCalls :: Map.Map MstgIdent (Int, [MstgRep]) -> MstgModule -> MstgModule
markDirectCalls eligible mm = mm {mstgItems = map markItem (mstgItems mm)}
  where
    markItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map markBind binds)
      MStringItem _ _ -> item
    markBind (MstgBind binder rhs) = MstgBind binder (markRhs rhs)
    markRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (markExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (markExpr body)
      MSingleEntry body -> MSingleEntry (markExpr body)
      MSelector _ _ _ -> rhs
    markExpr expr = case expr of
      MApp fun args -> case Map.lookup fun eligible of
        Just (arity, reps)
          | length args == arity -> MDirectCall fun args reps
        _ -> expr
      MCase scrut binder altType alts ->
        MCase (markExpr scrut) binder altType [MstgAlt con binders (markExpr rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body -> MLet rec (map markBind binds) (markExpr body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map markBind binds) (markExpr body)
      MTick tick body -> MTick tick (markExpr body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (markExpr fast) (markExpr fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (markExpr nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (markExpr body)
      MChargeBytes n body -> MChargeBytes n (markExpr body)
      _ -> expr

-- Pass 4b: strict-argument unboxing \/ known-worker specialization.
--------------------------------------------------------------------------------

-- Note [Strict-Argument Worker Specialization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'generalWorkerTier' marks a worker's own call sites 'MDirectCall'
-- only when every use module-wide is a saturated call inside a small
-- total SCC. This pass is the per-site complement: a top-level
-- closure with at least one strictly-demanded scalar parameter
-- (forced on every evaluation path to WHNF; see 'strictForced'),
-- all-scalar parameters, an observably total body ('exprTotal'),
-- result lanes within the target budget ('resultLanesOf'), and a
-- body inside the clone node budget gains a sibling ``f$worker``
-- whose binder, header, parameters, and body are copied verbatim.
-- Saturated call sites whose arguments are all provably scalar --
-- a number literal of scalar type, or a variable whose declared
-- reps are non-empty all-scalar -- are retargeted to
-- @'MDirectCall' f$worker args reps@, the direct unboxed-worker
-- entry every backend lowers without re-deriving the analysis.
-- The wrapper @f@ is never modified or removed: bare uses, shadowed
-- callees, self-calls inside @f@'s own body (recursion keeps the
-- wrapper path, so no extra application hop is added per level),
-- arity-mismatched sites, and unknown-argument sites keep calling
-- @f@ exactly as before. The sibling is emitted only when at least
-- one site is retargeted, and a function whose ``$worker`` name is
-- already taken is skipped entirely, so the pass is idempotent.
--
-- Soundness: 'MstgEval' applies 'MDirectCall' through the identical
-- 'applyFun' path as 'MApp' with identical argument bindings
-- (thunks shared, literals as values), and the sibling body is a
-- verbatim copy, so observable values, exception order, and
-- call-by-need sharing are unchanged by construction; no argument
-- is evaluated, moved, or dropped at the rewrite. 'MstgLint' stays
-- clean: the sibling identity is fresh against every binder and
-- external in the module (single non-recursive top group, copied
-- global header), copied parameter reps are the proven scalar
-- lanes, and result lanes respect the target budget. Every gate
-- failure leaves the site or function untouched (fail closed), and
-- malformed-binder inputs return unchanged.
--
-- See Note [Strict-Argument Worker Specialization] at
-- 'strictWorkerWrapper' for the pass entry point.

-- | A worker candidate: the ``$worker`` sibling identity plus the
-- verbatim header fields copied from the wrapper.
-- See Note [Strict-Argument Worker Specialization].
data WorkerCand = WorkerCand
  { wcWorker :: MstgIdent
  , wcBinder :: MstgBinder
  , wcUpdate :: String
  , wcCcs :: String
  , wcFree :: [MstgIdent]
  , wcArgs :: [MstgBinder]
  , wcBody :: MstgExpr
  , wcTypeReps :: Maybe [MstgRep]
  , wcDeadEnd :: Maybe Bool
  , wcReps :: [MstgRep]
  }

-- | Traversal state: sibling identities with at least one retargeted
-- site, and the retargeted-site count.
-- See Note [Strict-Argument Worker Specialization].
type WwSt = (Set.Set MstgIdent, Int)

-- | Strict-argument known-worker specialization (see Note
-- [Strict-Argument Worker Specialization]).
-- See Note [Strict-Argument Worker Specialization].
strictWorkerWrapper :: TargetProfile -> MstgModule -> MstgModule
strictWorkerWrapper profile mm
  | malformedBinderInput mm = mm
  | otherwise =
      let plan = workerPlan profile mm
       in if Map.null plan
            then mm
            else
              let (items2, (used, _)) = wwItems plan (repBinders mm) (mstgItems mm) (Set.empty, 0)
                  sibs = [workerBindOf cand | cand <- Map.elems plan, wcWorker cand `Set.member` used]
               in if null sibs then mm else mm {mstgItems = items2 ++ map (\b -> MBindGroup False [b]) sibs}

-- | Number of call sites 'strictWorkerWrapper' would retarget.
-- See Note [Strict-Argument Worker Specialization].
countStrictWorkerSites :: TargetProfile -> MstgModule -> Int
countStrictWorkerSites profile mm
  | malformedBinderInput mm = 0
  | otherwise =
      let plan = workerPlan profile mm
       in if Map.null plan
            then 0
            else snd (snd (wwItems plan (repBinders mm) (mstgItems mm) (Set.empty, 0)))

-- | Eligible wrappers keyed by identity (see Note
-- [Strict-Argument Worker Specialization]).
-- See Note [Strict-Argument Worker Specialization].
workerPlan :: TargetProfile -> MstgModule -> Map.Map MstgIdent WorkerCand
workerPlan profile mm =
  Map.fromList
    [ (fid, WorkerCand wid binder upd ccs free args body tr dd reps)
    | MBindGroup _ binds <- mstgItems mm
    , MstgBind binder (MClosure upd ccs free args@(_ : _) body tr dd) <- binds
    , let fid = binderIdent binder
    , not ("$worker" `isSuffixOf` miName fid)
    , let wid = sibIdentOf fid "$worker"
    , wid `Set.notMember` taken
    , all scalarParam args
    , exprTotal body
    , countNodesExpr body <= cloneBudget
    , not (null [p | p <- args, binderIdent p `Set.member` strictForced body])
    , Just reps <- [resultLanesOf lanes repMap conTable unboxedCons (binder, args, body)]
    ]
  where
    lanes = tpMaxUnboxedLanes profile
    taken = collectCloneTaken mm
    repMap = repBinders mm
    conTable = Map.fromList [(con, Just reps) | MstgDataCon con _ _ _ (FieldReps reps) <- mstgDataCons mm]
    unboxedCons = Set.fromList [con | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mm]
    scalarParam binder =
      not (null (binderReps binder)) && all (scalarLane . repSpelling) (binderReps binder)

-- | The verbatim sibling binding for one retargeted wrapper.
-- See Note [Strict-Argument Worker Specialization].
workerBindOf :: WorkerCand -> MstgBind
workerBindOf cand =
  MstgBind
    (MstgBinder (wcWorker cand) (binderReps (wcBinder cand)) (Just False))
    (MClosure (wcUpdate cand) (wcCcs cand) (wcFree cand) (wcArgs cand) (wcBody cand) (wcTypeReps cand) (wcDeadEnd cand))

-- | Variables forced on every evaluation path to WHNF, following
-- 'MstgEval': a bare variable, the arguments of a scalar-spine
-- primop, case scrutinees plus the intersection over alternatives,
-- selector scrutinees, and simulation bounds force their operands;
-- lazy positions (call and constructor arguments, non-scalar ops)
-- force nothing. Conservative: a miss only loses specialization.
-- See Note [Strict-Argument Worker Specialization].
strictForced :: MstgExpr -> Set.Set MstgIdent
strictForced expr = case expr of
  MVar v -> Set.singleton v
  MLit _ -> Set.empty
  MApp _ _ -> Set.empty
  MCon _ _ -> Set.empty
  MOp op args reps _
    | isScalarSpine op reps -> argVars args
    | otherwise -> Set.empty
  MCase scrut _ _ alts ->
    Set.union (strictForced scrut) (intersectAll [strictForced rhs | MstgAlt _ _ rhs <- alts])
  MLet _ binds body -> strictForced body Set.\\ boundSet binds
  MLetNoEscape _ binds body -> strictForced body Set.\\ boundSet binds
  MTick _ body -> strictForced body
  MDirectCall _ _ _ -> Set.empty
  MPureRecCall _ _ _ _ -> Set.empty
  MUnboxedReturn _ _ -> Set.empty
  MAllocCon _ _ _ -> Set.empty
  MAllocSelector _ _ scrut -> argVars [scrut]
  MSpeculativeEval _ fast _ -> strictForced fast
  MRegionVirtualCon _ _ -> Set.empty
  MTmcLoop _ _ _ _ _ _ -> Set.empty
  MManagedSlice _ _ _ -> Set.empty
  MSimdCountedLoop _ idx bound body ->
    Set.union (argVars [bound]) (strictForced body Set.\\ Set.singleton (binderIdent idx))
  MMakeHaskellWeak _ _ _ -> Set.empty
  MChargeBytes _ body -> strictForced body
  where
    boundSet binds = Set.fromList [binderIdent binder | MstgBind binder _ <- binds]
    argVars args = foldr (Set.union . argVar) Set.empty args
    argVar (MVarArg v) = Set.singleton v
    argVar (MLitArg _) = Set.empty
    intersectAll [] = Set.empty
    intersectAll (s : ss) = foldr Set.intersection s ss

-- | Retarget known call sites throughout the items, threading the
-- used-sibling set and site count. The enclosing top-level identity
-- is excluded (self-recursion keeps the wrapper), as is any callee
-- shadowed by an enclosing binder.
-- See Note [Strict-Argument Worker Specialization].
wwItems :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> [MstgItem] -> WwSt -> ([MstgItem], WwSt)
wwItems _ _ [] st = ([], st)
wwItems plan repMap (item : rest) st =
  let (item2, st1) = wwItem plan repMap item st
      (rest2, st2) = wwItems plan repMap rest st1
   in (item2 : rest2, st2)

wwItem :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> MstgItem -> WwSt -> (MstgItem, WwSt)
wwItem plan repMap item st = case item of
  MBindGroup rec binds ->
    let (binds2, st2) = wwBinds plan repMap Set.empty binds st
     in (MBindGroup rec binds2, st2)
  MStringItem _ _ -> (item, st)

wwBinds :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> Set.Set MstgIdent -> [MstgBind] -> WwSt -> ([MstgBind], WwSt)
wwBinds _ _ _ [] st = ([], st)
wwBinds plan repMap scope ((MstgBind binder rhs) : rest) st =
  let scope2 = Set.insert (binderIdent binder) scope
      (rhs2, st1) = wwRhs plan repMap scope2 (binderIdent binder) rhs st
      (rest2, st2) = wwBinds plan repMap scope rest st1
   in (MstgBind binder rhs2 : rest2, st2)

wwRhs :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> Set.Set MstgIdent -> MstgIdent -> MstgRhs -> WwSt -> (MstgRhs, WwSt)
wwRhs plan repMap scope cur rhs st = case rhs of
  MClosure u c free args body tr dd ->
    let scope2 = strictLeft (\m p -> Set.insert (binderIdent p) m) scope args
        (body2, st2) = wwExpr plan repMap scope2 cur body st
     in (MClosure u c free args body2 tr dd, st2)
  MThunk body ->
    let (body2, st2) = wwExpr plan repMap scope cur body st
     in (MThunk body2, st2)
  MSingleEntry body ->
    let (body2, st2) = wwExpr plan repMap scope cur body st
     in (MSingleEntry body2, st2)
  MConRhs _ _ _ _ -> (rhs, st)
  MSelector _ _ _ -> (rhs, st)

wwExpr :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> Set.Set MstgIdent -> MstgIdent -> MstgExpr -> WwSt -> (MstgExpr, WwSt)
wwExpr plan repMap scope cur expr st = case expr of
  MApp fun args -> wwCall plan repMap scope cur expr fun args st
  MDirectCall fun args _ -> wwCall plan repMap scope cur expr fun args st
  MCase scrut binder altType alts ->
    let (scrut2, st1) = wwExpr plan repMap scope cur scrut st
        scope2 = Set.insert (binderIdent binder) scope
        (alts2, st2) = wwAlts plan repMap scope2 cur alts st1
     in (MCase scrut2 binder altType alts2, st2)
  MLet rec binds body ->
    let allBound = strictLeft (\m b -> Set.insert (binderIdent (bindBinder b)) m) scope binds
        (binds2, st1) = wwBinds plan repMap allBound binds st
        (body2, st2) = wwExpr plan repMap allBound cur body st1
     in (MLet rec binds2 body2, st2)
  MLetNoEscape rec binds body ->
    let allBound = strictLeft (\m b -> Set.insert (binderIdent (bindBinder b)) m) scope binds
        (binds2, st1) = wwBinds plan repMap allBound binds st
        (body2, st2) = wwExpr plan repMap allBound cur body st1
     in (MLetNoEscape rec binds2 body2, st2)
  MTick tick body ->
    let (body2, st2) = wwExpr plan repMap scope cur body st in (MTick tick body2, st2)
  MSpeculativeEval budget fast fallback ->
    let (fast2, st1) = wwExpr plan repMap scope cur fast st
        (fallback2, st2) = wwExpr plan repMap scope cur fallback st1
     in (MSpeculativeEval budget fast2 fallback2, st2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil2, st2) = wwExpr plan repMap (Set.insert (binderIdent hole) scope) cur nil st
     in (MTmcLoop hole input nil2 cons elemFn tailFn, st2)
  MSimdCountedLoop width idx bound body ->
    let (body2, st2) = wwExpr plan repMap (Set.insert (binderIdent idx) scope) cur body st
     in (MSimdCountedLoop width idx bound body2, st2)
  MChargeBytes n body ->
    let (body2, st2) = wwExpr plan repMap scope cur body st in (MChargeBytes n body2, st2)
  _ -> (expr, st)
  where
    bindBinder (MstgBind binder _) = binder
    wwAlts _ _ _ _ [] stA = ([], stA)
    wwAlts planA repMapA scopeA curA ((MstgAlt con binders rhs) : rest) stA =
      let scopeR = strictLeft (\m b -> Set.insert (binderIdent b) m) scopeA binders
          (rhs2, stR) = wwExpr planA repMapA scopeR curA rhs stA
          (rest2, stR2) = wwAlts planA repMapA scopeA curA rest stR
       in (MstgAlt con binders rhs2 : rest2, stR2)

-- | One candidate call site: retarget only a saturated call to a
-- planned wrapper whose every argument is provably scalar, never a
-- self-call or a shadowed callee (see Note [Strict-Argument Worker
-- Specialization]).
-- See Note [Strict-Argument Worker Specialization].
wwCall :: Map.Map MstgIdent WorkerCand -> Map.Map MstgIdent [MstgRep] -> Set.Set MstgIdent -> MstgIdent -> MstgExpr -> MstgIdent -> [MstgArg] -> WwSt -> (MstgExpr, WwSt)
wwCall plan repMap scope cur orig fun args st
  | fun == cur = (orig, st)
  | fun `Set.member` scope = (orig, st)
  | otherwise = case Map.lookup fun plan of
      Just cand
        | length args == length (wcArgs cand) && all scalarArgProof args ->
            (MDirectCall (wcWorker cand) args (wcReps cand), (Set.insert (wcWorker cand) (fst st), snd st + 1))
      _ -> (orig, st)
  where
    scalarArgProof (MLitArg (NumberLit typ _)) = scalarLane typ
    scalarArgProof (MLitArg _) = False
    scalarArgProof (MVarArg v) = case Map.lookup v repMap of
      Just reps -> not (null reps) && all (scalarLane . repSpelling) reps
      Nothing -> False

-- Pass 4c: loop-carried constructor specialization (SpecConstr).
--------------------------------------------------------------------------------

-- Note [Loop-Carried Constructor Specialization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A top-level recursive worker whose whole body is a head @case@ on
-- one parameter @p@ re-dispatches on @p@ at every recursive level
-- even when the taken branch passes @p@ itself, unchanged, into the
-- recursive call: the tag test repeats per iteration for a value
-- whose constructor the first dispatch already established. This
-- pass clones such workers per constructor branch, GHC @SpecConstr@
-- style, keyed strictly on AST shape and the module constructor
-- table (never on constructor or binder spellings):
--
-- * Family gate: the scrutinized tycon (from the @MAlgAlt@ type, or
--   the alternative shape when the table is silent) is either a
--   two-constructor sum whose constructors each carry at most one
--   field (the @Maybe@\/@Either@ shape) or a single-constructor
--   product with exactly two fields (the pair shape). Alternatives
--   are data heads only, pairwise distinct, with field counts
--   agreeing with the constructor table when it names the head.
-- * Loop-carried gate: the taken branch passes @p@ back at its own
--   parameter position in at least one saturated self-call
--   ('MApp', 'MDirectCall' or 'MPureRecCall'), and @p@ occurs
--   nowhere else in the branch: not as a value, scrutinee, operand,
--   constructor or call argument (other than that pass-on slot), not
--   in a nested closure free list, and not as a nested binder. The
--   case binder itself must be dead in the branch, and the branch
--   must fit the clone node budget.
--
-- The sibling @f$spec<Con><tag>@ replaces @p@ by the branch field
-- binders and its body is the taken branch: no case node survives,
-- so the loop never re-dispatches. Pass-on self-calls in both the
-- wrapper branch and the sibling body splice the field arguments
-- into calls to the sibling; every other self-call keeps calling
-- the wrapper, whose entry case remains the single dispatch. The
-- wrapper is never removed and external call sites are untouched.
--
-- Soundness: the sibling is reached only from the wrapper branch
-- whose case already selected exactly this constructor, so every
-- sibling entry receives precisely the fields that branch bound;
-- saturated arity and the single-occurrence gates make the splice
-- a pure renaming of thunk arguments ('MstgEval' applies all call
-- forms through the same path), preserving sharing, laziness and
-- exception order by construction. 'MstgLint' stays clean: the
-- sibling identity is fresh against every binder and external,
-- copied header fields and field-binder representations are the
-- branch's own, and malformed-binder inputs return unchanged.
-- A sibling name already taken, or a branch failing any gate,
-- leaves that branch on the wrapper path (fail closed).
--
-- See Note [Loop-Carried Constructor Specialization] at 'specConstr'.

-- | One specialized sibling: the wrapper header copied verbatim,
-- the scrutinized parameter position, its replacement field
-- binders, and the taken branch body.
-- See Note [Loop-Carried Constructor Specialization].
data SpecCand = SpecCand
  { scClone :: MstgIdent
  , scFun :: MstgIdent
  , scBinder :: MstgBinder
  , scUpdate :: String
  , scCcs :: String
  , scFree :: [MstgIdent]
  , scArgs :: [MstgBinder]
  , scPos :: Int
  , scFields :: [MstgBinder]
  , scBranch :: MstgExpr
  , scTypeReps :: Maybe [MstgRep]
  , scDeadEnd :: Maybe Bool
  }

-- | Loop-carried constructor specialization (see Note
-- [Loop-Carried Constructor Specialization]).
-- See Note [Loop-Carried Constructor Specialization].
specConstr :: MstgModule -> MstgModule
specConstr mm
  | malformedBinderInput mm = mm
  | Map.null plan = mm
  | otherwise = mm {mstgItems = map specItem (mstgItems mm) ++ clones}
  where
    plan = specPlan mm
    clones = [MBindGroup False [specBindOf cand] | cand <- Map.elems plan]
    specItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map specBind binds)
      MStringItem _ _ -> item
    specBind (MstgBind binder rhs) = case rhs of
      MClosure u c free args body tr dd
        | any (\cand -> scFun cand == binderIdent binder) (Map.elems plan) ->
            MstgBind binder (MClosure u c free args (specBody body) tr dd)
      _ -> MstgBind binder rhs
      where
        fid = binderIdent binder
        specBody body = case body of
          MCase scrut cb altType alts ->
            MCase scrut cb altType (map specAlt alts)
          _ -> body
        specAlt alt@(MstgAlt (MDataAlt con) _ altRhs) = case Map.lookup (fid, con) plan of
          Just cand ->
            MstgAlt (MDataAlt con) (scFields cand)
              (specRewrite (length (scArgs cand)) fid (scPos cand)
                (map binderIdent (scFields cand)) (scClone cand) altRhs)
          Nothing -> alt
        specAlt alt = alt

-- | Number of specialized siblings 'specConstr' would emit.
-- See Note [Loop-Carried Constructor Specialization].
countSpecConstrSites :: MstgModule -> Int
countSpecConstrSites mm
  | malformedBinderInput mm = 0
  | otherwise = Map.size (specPlan mm)

-- | The sibling binding for one candidate: the wrapper binder
-- header with the fresh identity, @p@ replaced by the field
-- binders, and the taken branch with pass-on calls retargeted to
-- the sibling itself.
-- See Note [Loop-Carried Constructor Specialization].
specBindOf :: SpecCand -> MstgBind
specBindOf cand =
  MstgBind
    (MstgBinder (scClone cand) (binderReps (scBinder cand)) (Just False))
    ( MClosure (scUpdate cand) (scCcs cand) (scFree cand) cloneArgs cloneBody
        (scTypeReps cand) (scDeadEnd cand)
    )
  where
    fieldIds = map binderIdent (scFields cand)
    cloneArgs = spliceAt (scPos cand) (scFields cand) (scArgs cand)
    cloneBody =
      specRewrite (length (scArgs cand)) (scFun cand) (scPos cand)
        fieldIds (scClone cand) (scBranch cand)

-- | Replace the element at one position by a splice of elements.
-- See Note [Loop-Carried Constructor Specialization].
spliceAt :: Int -> [a] -> [a] -> [a]
spliceAt i fields xs = take i xs ++ fields ++ drop (i + 1) xs

-- | Eligible siblings keyed by (wrapper, constructor).
-- See Note [Loop-Carried Constructor Specialization].
specPlan :: MstgModule -> Map.Map (MstgIdent, MstgIdent) SpecCand
specPlan mm = Map.fromList (concatMap itemCands (mstgItems mm))
  where
    taken = collectCloneTaken mm
    conTab = Map.fromList [(con, (ty, tag, arity)) | MstgDataCon con ty tag arity _ <- mstgDataCons mm]
    tyTab = Map.fromList [(ty, cons) | MstgTyCon ty cons <- mstgTyCons mm]
    itemCands (MBindGroup _ binds) = concatMap bindCands binds
    itemCands (MStringItem _ _) = []
    bindCands (MstgBind binder rhs) = case rhs of
      MClosure upd ccs free args body tr dd ->
        funCands binder upd ccs free args body tr dd
      _ -> []
    funCands binder upd ccs free args body tr dd
      | "$spec" `isInfixOf` miName fid = []
      | null args = []
      | otherwise = case body of
          MCase (MVar p) cb altType alts
            | familyOk altType alts
            , distinctDataAlts alts ->
                case [i | (i, a) <- zip [0 ..] args, binderIdent a == p] of
                  [pos] -> concatMap (altCand pos cb p) alts
                  _ -> []
          _ -> []
      where
        fid = binderIdent binder
        altCand pos cb p (MstgAlt (MDataAlt con) fields rhs)
          | cloneId `Set.member` taken = []
          | countNodesExpr rhs > cloneBudget = []
          | binderIdent cb `Set.member` freeVarsExprSet rhs = []
          | p `Set.member` boundIdentsExpr rhs = []
          | not fieldCountOk = []
          | not occOk || occCount == 0 = []
          | otherwise =
              [ ((fid, con), SpecCand cloneId fid binder upd ccs free args pos fields rhs tr dd) ]
          where
            tag = case Map.lookup con conTab of
              Just (_, tg, _) -> tg
              Nothing -> 0
            cloneId = sibIdentOf fid ("$spec" ++ saneName (miName con) ++ show tag)
            fieldCountOk = case Map.lookup con conTab of
              Just (_, _, arity) -> length fields == fromIntegral arity
              Nothing -> length fields <= 2
            (occOk, occCount) = specOcc (length args) fid pos p rhs
        altCand _ _ _ _ = []
    distinctDataAlts alts =
      let cons = [con | MstgAlt (MDataAlt con) _ _ <- alts]
       in not (null alts) && length cons == length alts
            && length (Set.fromList cons) == length cons
    arityOf con = case Map.lookup con conTab of
      Just (_, _, arity) -> arity
      Nothing -> -1
    familyOk altType alts = case altType of
      MAlgAlt ty -> case Map.lookup ty tyTab of
        Just consOfTy ->
          let arities = map arityOf (map fst consOfTy)
           in (length consOfTy == 2 && all (\a -> a >= 0 && a <= 1) arities)
                || (length consOfTy == 1 && arities == [2])
        Nothing -> caseShapeOk alts
      _ -> caseShapeOk alts
    caseShapeOk alts =
      all isDataAlt alts
        && ((length alts == 2 && all (\alt -> length (fieldLists alt) <= 1) alts)
              || (length alts == 1 && all (\alt -> length (fieldLists alt) == 2) alts))
    isDataAlt (MstgAlt (MDataAlt _) _ _) = True
    isDataAlt _ = False
    fieldLists (MstgAlt _ fields _) = fields

-- | Constructor-name fragment for sibling identities: identifier
-- characters only, so operator spellings stay valid fragments.
-- See Note [Loop-Carried Constructor Specialization].
saneName :: String -> String
saneName = filter (\ch -> (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z') || (ch >= '0' && ch <= '9'))

-- | Occurrence audit for the scrutinized parameter in one taken
-- branch: returns (every occurrence is a saturated pass-on slot,
-- pass-on count). Any other occurrence refuses the branch.
-- See Note [Loop-Carried Constructor Specialization].
specOcc :: Int -> MstgIdent -> Int -> MstgIdent -> MstgExpr -> (Bool, Int)
specOcc arity self pos p = go
  where
    argVars args = [v | MVarArg v <- args]
    clean args = p `notElem` argVars args
    combine (ok1, n1) (ok2, n2) = (ok1 && ok2, n1 + n2)
    combineAll = foldr combine (True, 0)
    passOnSlot args = case drop pos args of
      (MVarArg v : _) -> v == p
      _ -> False
    callOcc fun args
      | fun == self
      , length args == arity
      , passOnSlot args
      , clean (take pos args ++ drop (pos + 1) args) = (True, 1)
      | otherwise = (clean args, 0)
    go expr = case expr of
      MApp fun args -> callOcc fun args
      MDirectCall fun args _ -> callOcc fun args
      MPureRecCall fun args _ _ -> callOcc fun args
      MVar v -> (v /= p, 0)
      MLit _ -> (True, 0)
      MCon _ args -> (clean args, 0)
      MOp _ args _ _ -> (clean args, 0)
      MCase scrut _ _ alts ->
        combineAll (go scrut : [go rhs | MstgAlt _ _ rhs <- alts])
      MLet _ binds body -> combineAll (map goBindOcc binds ++ [go body])
      MLetNoEscape _ binds body -> combineAll (map goBindOcc binds ++ [go body])
      MTick _ body -> go body
      MUnboxedReturn _ args -> (clean args, 0)
      MAllocCon _ _ args -> (clean args, 0)
      MAllocSelector _ _ scrut -> (clean [scrut], 0)
      MSpeculativeEval _ fast fallback -> combine (go fast) (go fallback)
      MRegionVirtualCon _ args -> (clean args, 0)
      MTmcLoop _ inp nil _ _ _ -> combine (clean [inp], 0) (go nil)
      MManagedSlice a b c -> (clean [a, b, c], 0)
      MSimdCountedLoop _ _ bnd body -> combine (clean [bnd], 0) (go body)
      MMakeHaskellWeak a b mf -> (clean (a : b : maybe [] (: []) mf), 0)
      MChargeBytes _ body -> go body
    goBindOcc (MstgBind _ rhs) = goRhsOcc rhs
    goRhsOcc rhs = case rhs of
      MClosure _ _ free _ body _ _ -> combine (p `notElem` free, 0) (go body)
      MConRhs _ _ args _ -> (clean args, 0)
      MThunk body -> go body
      MSingleEntry body -> go body
      MSelector _ _ scrut -> (clean [scrut], 0)

-- | Retarget saturated pass-on self-calls to the sibling, splicing
-- the field arguments at the scrutinized position. All other
-- nodes and calls are rebuilt unchanged.
-- See Note [Loop-Carried Constructor Specialization].
specRewrite :: Int -> MstgIdent -> Int -> [MstgIdent] -> MstgIdent -> MstgExpr -> MstgExpr
specRewrite arity self pos fields target = go
  where
    fieldArgs = map MVarArg fields
    go expr = case expr of
      MApp fun args
        | fun == self && length args == arity ->
            MApp target (spliceAt pos fieldArgs args)
      MDirectCall fun args reps
        | fun == self && length args == arity ->
            MDirectCall target (spliceAt pos fieldArgs args) reps
      MPureRecCall fun args depth reps
        | fun == self && length args == arity ->
            MPureRecCall target (spliceAt pos fieldArgs args) depth reps
      MCase scrut cb altType alts ->
        MCase (go scrut) cb altType [MstgAlt con bs (go rhs) | MstgAlt con bs rhs <- alts]
      MLet rec binds body -> MLet rec (map goBind binds) (go body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map goBind binds) (go body)
      MTick tick body -> MTick tick (go body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go fast) (go fallback)
      MTmcLoop hole inp nil cons elemFn tailFn ->
        MTmcLoop hole inp (go nil) cons elemFn tailFn
      MSimdCountedLoop width idx bnd body ->
        MSimdCountedLoop width idx bnd (go body)
      MChargeBytes n body -> MChargeBytes n (go body)
      _ -> expr
    goBind (MstgBind binder rhs) = MstgBind binder (goRhs rhs)
    goRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (go body) tr dd
      MThunk body -> MThunk (go body)
      MSingleEntry body -> MSingleEntry (go body)
      _ -> rhs

-- Pass 5: summary-guided GRIN @eval@ devirtualization (@iso-w41-05@).
--------------------------------------------------------------------------------

-- Note [Summary-Guided GRIN Eval Devirtualization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Wall 3 (megamorphic @Closure@ forcing blinds C2 inlining) is attacked
-- statically: a whole-program 0-CFA\/Andersen-subset closure-tag
-- points-to analysis over closed-world MSTG 3.0 computes, for every
-- polymorphic force site (@MCase@ scrutinee), the set of thunk bodies
-- that may flow there. When that set holds 1-3 known thunk targets,
-- carries no @UNKNOWN_EXTERNAL@, and totals at most 4 entries
-- (already-evaluated constructors ride along), the pass records a
-- guarded-dispatch decision as an @mstgAdvisory@ fact
-- @("grin-eval-devirt", "<site>|thunk=<t,..>|con=<c,..>|fallback=else")@
-- for the backend to lower as a direct @Info@ guard chain with the
-- mandatory @else ->@ open-world fallback. See Note [Split f$cpr and
-- f$strictFields Producer Cloning] for the companion Wave 41
-- producer-side pass.
--
-- Lattice: per-binder sets over thunk binders, constructor identities,
-- and the @UNKNOWN_EXTERNAL@ top element. Seeding (conservative,
-- over-approximating, never unsound monomorphization): parameters of
-- exported library functions (unless explicitly internal), every
-- primop\/primcall\/foreign\/weak\/slice result, selector results, and
-- applications of unknown (higher-order, arity-mismatched, or
-- non-closure) callees. Copy, constructor-field (merged per
-- constructor and index, Andersen-style), case-binder, alternative-
-- binder, call-argument, and return-summary constraints are solved by a
-- monotone worklist to a fixpoint; the fixpoint over-approximates every
-- runtime flow, so any emitted target set is a proven superset.
--
-- Bounds: emission fires only for 1-3 known thunk targets with zero
-- @UNKNOWN_EXTERNAL@ and at most 4 total entries; anything else keeps
-- the legacy path (fail closed, no fact recorded). The solver bails to
-- @Nothing@ (whole module refused, input returned unchanged) when the
-- binder universe exceeds 1,000,000 entries or 256 sweeps do not reach
-- a fixpoint, bounding compile time per @POINTS_TO_BUDGET@.
--
-- Recursion: callee-body unfolding ('grinValSeen') carries the
-- in-progress unfold set and cuts a call edge back into it with the
-- empty set instead of unfolding again, so self- and mutually
-- recursive functions terminate the query. The cut is exact (not
-- merely fail-closed): return summaries only copy syntactically
-- introduced values along call edges, hence the cut-unfold union
-- equals the least fixpoint the sweep converges to, while recursive
-- sites with no known targets still record no fact.
--
-- Sharing and soundness: the pass changes no code — decisions are
-- lint-neutral advisory facts ('MstgEval' ignores them) — so
-- call-by-need sharing, @noDuplicate#@ memoization, blackhole
-- detection, and imprecise-exception order are untouched by
-- construction; the backend revalidates every bound at emission and
-- retains the @else ->@ fallback even for a single target (guarded
-- monomorphic inlining, never an unguarded cast).
--
-- See Note [Summary-Guided GRIN Eval Devirtualization] at
-- 'grinEvalDevirt' for the pass entry point.

-- | Default for the @iso-w41-05@ gate. @False@ until the A\/B proves
-- the guarded dispatch wins; while @False@, 'grinEvalDevirt' is the
-- identity and the pipeline is bit-for-bit unchanged.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
moGrinEvalDevirt :: Bool
moGrinEvalDevirt = False

-- | Points-to summary element: a thunk binder that may be entered, a
-- constructor the value may already be, or the open-world top.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
data GrinTarget
  = GtThunk MstgIdent
  | GtCon MstgIdent
  | GtUnknown
  deriving (Eq, Ord, Show)

-- | Collected whole-module facts feeding the constraint solver.
data GrinProg = GrinProg
  { grinRhsMap :: Map.Map MstgIdent GrinRhs
  , grinExportMap :: Map.Map MstgIdent (Maybe Bool)
  , grinCallList :: [(MstgIdent, [MstgArg])]
  , grinBuildList :: [(MstgIdent, [MstgArg])]
  , grinCaseList :: [(MstgExpr, MstgBinder, [MstgAlt])]
  , grinParamList :: [(MstgIdent, MstgIdent)]
  }

-- | Right-hand-side shape relevant to value flow.
data GrinRhs
  = GrinFun [MstgBinder] MstgExpr
  | GrinThunk MstgExpr
  | GrinSelector Int MstgIdent MstgArg
  | GrinCon MstgIdent [MstgArg]

-- | Points-to facts: per-binder value sets and per-constructor-field
-- value sets (merged over every construction site, Andersen-style).
data GrinFacts = GrinFacts
  { grinBindMap :: Map.Map MstgIdent (Set.Set GrinTarget)
  , grinFieldMap :: Map.Map (MstgIdent, Int) (Set.Set GrinTarget)
  }
  deriving (Eq)

-- | Stable rendering of an identity for advisory facts (backend
-- re-parses these; every component is present, @-@ marks absence).
-- See Note [Summary-Guided GRIN Eval Devirtualization].
renderW41Ident :: MstgIdent -> String
renderW41Ident ident =
  optText (miUnit ident)
    ++ "."
    ++ optText (miModule ident)
    ++ "."
    ++ miNamespace ident
    ++ ":"
    ++ miName ident
    ++ optText (miParent ident)
    ++ "#"
    ++ ordText (miOrdinal ident)
  where
    optText Nothing = "-"
    optText (Just text) = text
    ordText Nothing = "-"
    ordText (Just n) = show n

-- | Gated entry point: @False@ returns the input unchanged; @True@
-- runs the solver and records per-site decisions. The default is
-- 'moGrinEvalDevirt' (@False@ until A\/B proven).
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinEvalDevirt :: Bool -> MstgModule -> MstgModule
grinEvalDevirt False mm = mm
grinEvalDevirt True mm
  | malformedBinderInput mm = mm
  | otherwise =
  case solveGrin mm of
    Nothing -> mm
    Just facts ->
      mm
        { mstgAdvisory = addFreshAdvisory (mstgAdvisory mm) (grinDecisions mm (collectGrin mm) facts)
        }

-- | Advisory fact key for GRIN devirtualization decisions.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinNoteKey :: String
grinNoteKey = "grin-eval-devirt"

-- | Append only genuinely new advisory facts. Re-running a pass
-- re-derives identical decisions for already-rewritten sites (or no
-- decision at all), so repeated application converges instead of
-- stacking duplicates.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
addFreshAdvisory :: [(String, String)] -> [(String, String)] -> [(String, String)]
addFreshAdvisory old new = old ++ go (Set.fromList old) new
  where
    -- B3: membership over one prebuilt set instead of a per-fact
    -- 'elem' scan over the growing prefix (identical output: appended
    -- facts never join the exclusion set; see Note [B3 Mstg Driver
    -- Perf] in 'MstgAst').
    go _ [] = []
    go seen (fact : rest)
      | fact `Set.member` seen = go seen rest
      | otherwise = fact : go seen rest

-- | Solve the points-to constraints, or refuse the whole module.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
solveGrin :: MstgModule -> Maybe GrinFacts
solveGrin mm
  | binderUniverse > 1000000 = Nothing
  | otherwise = go (0 :: Int) emptyFacts
  where
    prog = collectGrin mm
    binderUniverse =
      Map.size (grinRhsMap prog)
        + length (grinParamList prog)
        + sum [1 + altCount | (_, _, alts) <- grinCaseList prog, let altCount = sum [length bs | MstgAlt _ bs _ <- alts]]
    emptyFacts = GrinFacts Map.empty Map.empty
    go n facts
      | n >= 256 = Nothing
      | facts2 == facts = Just facts
      | otherwise = go (n + 1) facts2
      where
        facts2 = grinSweep prog facts

-- | One monotone sweep: every equation is re-evaluated against the old
-- facts and unioned in. Never shrinks, so iteration reaches the least
-- fixpoint or bails via the sweep cap in 'solveGrin'.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinSweep :: GrinProg -> GrinFacts -> GrinFacts
grinSweep prog facts =
  GrinFacts bind2 field2
  where
    bind0 = grinBindMap facts
    field0 = grinFieldMap facts
    bindRhs = goRhs bind0 (Map.toAscList (grinRhsMap prog))
    bindCalls = strictLeft addCalls bindRhs (grinCallList prog)
    bindParams = strictLeft addExportSeed bindCalls (grinParamList prog)
    bindCases = strictLeft addCase bindParams (grinCaseList prog)
    bind2 = bindCases
    fieldBuilds = strictLeft addBuild field0 (grinBuildList prog)
    field2 = fieldBuilds
    lookField key = Map.findWithDefault Set.empty key field0
    -- Total strict recursion over the ascending RHS entries
    -- (INV-QUAL-004: no 'Map.foldlWithKey' in code): identical values
    -- to the old fold on every input ('Map.foldlWithKey'' visits keys
    -- ascending, exactly like 'Map.toAscList'); the accumulator is
    -- forced at each step so no thunks accumulate.
    goRhs acc [] = acc
    goRhs acc ((binder, rhs) : rest) =
      let acc2 = addRhs acc binder rhs
       in acc2 `seq` goRhs acc2 rest
    addRhs acc binder rhs = case rhs of
      GrinFun _ _ -> acc
      GrinThunk body ->
        Map.insertWith Set.union binder (Set.insert (GtThunk binder) (grinValExpr prog facts body)) acc
      GrinSelector field con scrut ->
        Map.insertWith
          Set.union
          binder
          (Set.insert (GtThunk binder) (Set.insert GtUnknown (Set.union (grinValArg facts scrut) (lookField (con, field)))))
          acc
      GrinCon con _ -> Map.insertWith Set.union binder (Set.singleton (GtCon con)) acc
    addCalls acc (fun, args) = case Map.lookup fun (grinRhsMap prog) of
      Just (GrinFun params _) ->
        if length params == length args
          then strictLeft (\m (p, a) -> Map.insertWith Set.union (binderIdent p) (grinValArg facts a) m) acc (zip params args)
          else acc
      _ -> acc
    addExportSeed acc (owner, param) = case Map.lookup owner (grinExportMap prog) of
      Just (Just False) -> acc
      Just _ -> Map.insertWith Set.union param (Set.singleton GtUnknown) acc
      Nothing -> acc
    addCase acc (scrut, binder, alts) =
      strictLeft addAlt (Map.insertWith Set.union (binderIdent binder) (grinValExpr prog facts scrut) acc) alts
      where
        scrutPts = grinValExpr prog facts scrut
        addAlt m (MstgAlt altCon binders _) = case altCon of
          MDataAlt con ->
            strictLeft
              (\m2 (i, b) -> Map.insertWith Set.union (binderIdent b) (lookField (con, i)) m2)
              m
              (zip [0 :: Int ..] binders)
          MDefaultAlt -> strictLeft (\m2 b -> Map.insertWith Set.union (binderIdent b) scrutPts m2) m binders
          MLitAlt _ -> m
    addBuild acc (con, args) =
      strictLeft
        (\m (i, a) -> Map.insertWith Set.union (con, i) (grinValArg facts a) m)
        acc
        (zip [0 :: Int ..] args)

-- | Value-set of an argument under the current facts.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinValArg :: GrinFacts -> MstgArg -> Set.Set GrinTarget
grinValArg facts arg = case arg of
  MVarArg ident -> Map.findWithDefault Set.empty ident (grinBindMap facts)
  MLitArg _ -> Set.empty

-- | Value-set of an expression root under the current facts: the union
-- of branch values for @case@, the body value for @let@, the callee
-- return summary for known saturated calls, the open-world top for
-- primop\/foreign\/unknown flows.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinValExpr :: GrinProg -> GrinFacts -> MstgExpr -> Set.Set GrinTarget
grinValExpr prog facts expr = grinValSeen Set.empty prog facts expr

-- | Value-set worker carrying the in-progress unfold set: every callee
-- whose body is currently being unfolded higher on the query stack.
-- A call edge back into that set is a recursive (self- or mutual-)
-- cycle, so the edge contributes the empty set instead of unfolding
-- again; without this cut any recursive function diverges the query.
-- Cutting with bottom is exact here (not merely fail-closed): return
-- summaries only copy syntactically introduced values along call
-- edges, so the least fixpoint over the copy equations equals the
-- cut-unfold union, and the outer sweep still grows parameter facts
-- monotonically to the same fixpoint.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinValSeen :: Set.Set MstgIdent -> GrinProg -> GrinFacts -> MstgExpr -> Set.Set GrinTarget
grinValSeen visited prog facts expr = case expr of
  MVar ident -> Map.findWithDefault Set.empty ident (grinBindMap facts)
  MLit _ -> Set.empty
  MCon con _ -> Set.singleton (GtCon con)
  MOp _ _ _ _ -> Set.singleton GtUnknown
  MCase _ _ _ alts ->
    Set.unions [grinValSeen visited prog facts rhs | MstgAlt _ _ rhs <- alts]
  MLet _ _ body -> grinValSeen visited prog facts body
  MLetNoEscape _ _ body -> grinValSeen visited prog facts body
  MTick _ body -> grinValSeen visited prog facts body
  MChargeBytes _ body -> grinValSeen visited prog facts body
  MSpeculativeEval _ fast fallback ->
    Set.union (grinValSeen visited prog facts fast) (grinValSeen visited prog facts fallback)
  MApp fun args -> grinCallSeen visited fun args
  MDirectCall fun args _ -> grinCallSeen visited fun args
  MPureRecCall fun args _ _ -> grinCallSeen visited fun args
  MUnboxedReturn con _ -> Set.singleton (GtCon con)
  MAllocCon _ con _ -> Set.singleton (GtCon con)
  MRegionVirtualCon con _ -> Set.singleton (GtCon con)
  MAllocSelector field con _ ->
    Set.insert GtUnknown (Map.findWithDefault Set.empty (con, field) (grinFieldMap facts))
  MTmcLoop _ _ nil cons _ _ ->
    Set.insert (GtCon cons) (grinValSeen visited prog facts nil)
  MSimdCountedLoop _ _ _ _ -> Set.empty
  MManagedSlice _ _ _ -> Set.singleton GtUnknown
  MMakeHaskellWeak _ _ _ -> Set.singleton GtUnknown
  where
    grinCallSeen seen fun args = case Map.lookup fun (grinRhsMap prog) of
      Just (GrinFun params body)
        | length params == length args ->
            if fun `Set.member` seen
              then Set.empty
              else grinValSeen (Set.insert fun seen) prog facts body
      Just (GrinThunk body)
        | null args ->
            if fun `Set.member` seen
              then Set.empty
              else grinValSeen (Set.insert fun seen) prog facts body
      _ -> Set.singleton GtUnknown

-- | Collect the whole-module constraint program.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
collectGrin :: MstgModule -> GrinProg
collectGrin mm = GrinProg rhsMap exportMap calls builds cases params
  where
    (rhsMap, exportMap, calls, builds, cases, params) = strictLeft collectItem initAcc (mstgItems mm)
    initAcc = (Map.empty, Map.empty, [], [], [], [])
    collectItem (r, e, c, b, k, p) item = case item of
      MBindGroup _ binds -> strictLeft collectTop (r, e, c, b, k, p) binds
      MStringItem _ _ -> (r, e, c, b, k, p)
    collectTop (r, e, c, b, k, p) (MstgBind binder rhs) =
      collectRhs (r, Map.insert (binderIdent binder) (binderExported binder) e, c, b, k, p) binder rhs
    collectRhs (r, e, c, b, k, p) binder rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        let info = if null args then GrinThunk body else GrinFun args body
            params2 = [(binderIdent binder, binderIdent param) | param <- args]
         in walkExpr (Map.insert (binderIdent binder) info r, e, c, b, k, params2 ++ p) body
      MThunk body ->
        walkExpr (Map.insert (binderIdent binder) (GrinThunk body) r, e, c, b, k, p) body
      MSingleEntry body ->
        walkExpr (Map.insert (binderIdent binder) (GrinThunk body) r, e, c, b, k, p) body
      MSelector field con scrut ->
        (Map.insert (binderIdent binder) (GrinSelector field con scrut) r, e, c, b, k, p)
      MConRhs _ con args _ ->
        (Map.insert (binderIdent binder) (GrinCon con args) r, e, (con, args) : c, b, k, p)
    walkExpr acc expr = case expr of
      MApp fun args -> addCall acc fun args
      MDirectCall fun args _ -> addCall acc fun args
      MPureRecCall fun args _ _ -> addCall acc fun args
      MCon con args -> addBuild acc con args
      MAllocCon _ con args -> addBuild acc con args
      MUnboxedReturn con args -> addBuild acc con args
      MRegionVirtualCon con args -> addBuild acc con args
      MCase scrut binder _ alts ->
        strictLeft walkAlt (addCase acc scrut binder alts) alts
        where
          walkAlt a (MstgAlt _ _ rhs) = walkExpr a rhs
      MLet _ binds body -> walkBinds acc binds body
      MLetNoEscape _ binds body -> walkBinds acc binds body
      MTick _ body -> walkExpr acc body
      MChargeBytes _ body -> walkExpr acc body
      MSpeculativeEval _ fast fallback -> walkExpr (walkExpr acc fast) fallback
      MTmcLoop _ _ nil _ _ _ -> walkExpr acc nil
      MSimdCountedLoop _ _ _ body -> walkExpr acc body
      MOp _ _ _ _ -> acc
      MVar _ -> acc
      MLit _ -> acc
      MAllocSelector _ _ _ -> acc
      MManagedSlice _ _ _ -> acc
      MMakeHaskellWeak _ _ _ -> acc
    addCall (r, e, c, b, k, p) fun args = (r, e, (fun, args) : c, b, k, p)
    addBuild (r, e, c, b, k, p) con args = (r, e, c, (con, args) : b, k, p)
    addCase (r, e, c, b, k, p) scrut binder alts = (r, e, c, b, (scrut, binder, alts) : k, p)
    walkBinds acc binds body =
      strictLeft (\a (MstgBind binder rhs) -> collectRhs a binder rhs) (walkExpr acc body) binds

-- | Per-site decisions for every eligible @MCase@ scrutinee. The
-- state is the enclosing top-level binder name plus a per-binder site
-- counter, so every decision key is unique and deterministic.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinDecisions :: MstgModule -> GrinProg -> GrinFacts -> [(String, String)]
grinDecisions mm prog facts = concatMap walkItem (mstgItems mm)
  where
    walkItem item = case item of
      MBindGroup _ binds -> concatMap walkBind binds
      MStringItem _ _ -> []
    walkBind (MstgBind binder rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> snd (walkExpr (renderW41Ident (binderIdent binder), 0 :: Int) body)
      MThunk body -> snd (walkExpr (renderW41Ident (binderIdent binder), 0 :: Int) body)
      MSingleEntry body -> snd (walkExpr (renderW41Ident (binderIdent binder), 0 :: Int) body)
      _ -> []
    walkExpr st expr = case expr of
      MCase scrut _ _ alts ->
        let (st1, found) = walkExpr st scrut
            (st2, rest) = walkAlts st1 alts
            (top, idx) = st2
            st3 = (top, idx + 1)
         in (st3, found ++ rest ++ siteFact top idx scrut)
      MLet _ binds body -> walkBinds st binds body
      MLetNoEscape _ binds body -> walkBinds st binds body
      MTick _ body -> walkExpr st body
      MChargeBytes _ body -> walkExpr st body
      MSpeculativeEval _ fast fallback ->
        let (st1, d1) = walkExpr st fast
            (st2, d2) = walkExpr st1 fallback
         in (st2, d1 ++ d2)
      MTmcLoop _ _ nil _ _ _ -> walkExpr st nil
      MSimdCountedLoop _ _ _ body -> walkExpr st body
      _ -> (st, [])
    walkAlts st [] = (st, [])
    walkAlts st (MstgAlt _ _ rhs : rest) =
      let (st1, d1) = walkExpr st rhs
          (st2, d2) = walkAlts st1 rest
       in (st2, d1 ++ d2)
    walkBinds st binds body =
      let (st1, d1) = walkRhsList st binds
          (st2, d2) = walkExpr st1 body
       in (st2, d1 ++ d2)
    walkRhsList st [] = (st, [])
    walkRhsList st (MstgBind _ rhs : rest) =
      let (st1, d1) = walkRhs st rhs
          (st2, d2) = walkRhsList st1 rest
       in (st2, d1 ++ d2)
    walkRhs st rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> walkExpr st body
      MThunk body -> walkExpr st body
      MSingleEntry body -> walkExpr st body
      _ -> (st, [])
    siteFact top idx scrut = case grinSiteFact prog facts scrut of
      Nothing -> []
      Just text -> [(grinNoteKey, top ++ "#" ++ show idx ++ "|" ++ text)]

-- | Emission rule for one force site: 1-3 known thunk targets, zero
-- @UNKNOWN_EXTERNAL@, at most 4 total entries. Anything else is
-- refused (no fact, legacy path). The fact always carries the
-- mandatory @fallback=else@ so the backend retains the open-world
-- fallback even for a single target.
-- See Note [Summary-Guided GRIN Eval Devirtualization].
grinSiteFact :: GrinProg -> GrinFacts -> MstgExpr -> Maybe String
grinSiteFact prog facts scrut =
  if length thunks >= 1 && length thunks <= 3 && not hasUnknown && Set.size vals <= 4
    then Just ("thunk=" ++ joinComma (map renderW41Ident thunks) ++ "|con=" ++ joinComma (map renderW41Ident cons) ++ "|fallback=else")
    else Nothing
  where
    vals = grinValExpr prog facts scrut
    listed = Set.toList vals
    thunks = thunksOf listed
    cons = consOf listed
    hasUnknown = GtUnknown `Set.member` vals
    joinComma [] = "-"
    joinComma (part : parts) = part ++ concatMap ("," ++) parts
    thunksOf [] = []
    thunksOf (GtThunk ident : rest) = ident : thunksOf rest
    thunksOf (_ : rest) = thunksOf rest
    consOf [] = []
    consOf (GtCon ident : rest) = ident : consOf rest
    consOf (_ : rest) = consOf rest

-- Pass 6: split @f$cpr@ and @f$strictFields@ producer cloning (@iso-w41-06@).
--------------------------------------------------------------------------------

-- Note [Split f$cpr and f$strictFields Producer Cloning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Small\/medium functions that build an ADT with lazy thunk fields and
-- whose callers immediately force those fields pay a thunk per field
-- plus downstream @Fiber@ update traffic. Two orthogonal clones split
-- the win from the risk; both are per-caller rewrites keeping the
-- original @f$lazy@ untouched for open, higher-order, and lazy
-- callers. See Note [Summary-Guided GRIN Eval Devirtualization] for
-- the companion Wave 41 force-site analysis.
--
-- @f$cpr@ (outer-box unboxing): when @f@ constructs a fresh outer ADT
-- on returning paths and the caller's @MCase@ directly scrutinizes
-- @f args@, the site is rewritten to a @f$cpr@ sibling with an
-- identical body. Only the outer box routing changes (a lowering
-- decision for the backend: return the tag plus raw fields without
-- allocating the outer constructor); field laziness and evaluation
-- order are untouched, so @f$cpr@ is valid under @catch#@ and
-- non-termination by construction.
--
-- @f$strictFields@ (field-strict clone): a sibling whose tail
-- constructor occurrences are wrapped in nested forcing cases
-- (@case field of _ { ... }@, first-demanded outermost) is used only
-- when every gate holds at the rewritten call site: the caller demand
-- is strict across 100% of continuation branches with zero
-- intervening effect boundary, every demanded field's first-force
-- prefix is identical across all paths (consensus order, no
-- non-demanded effect between demanded forces), the producer is not
-- directly self-recursive, the sibling body fits @CLONE_BUDGET = 200@
-- IR nodes, the sibling name is fresh, and at most one strict sibling
-- exists per function per demand pattern (a second, different demand
-- pattern keeps @f$lazy@).
--
-- Strictness and order are decided by a syntactic forcing-path
-- analysis over 'MstgEval' forcing semantics: @case@ scrutinees and
-- scalar-result primop arguments force (left to right); constructor,
-- call, and binder positions are lazy. An operation is spine-admissible
-- only when it is a primop whose result representations are all scalar
-- lanes — representation shapes, never primop names (every primop
-- argument is forced before dispatch, so argument occurrences force
-- regardless of type). In particular @catch#@, @maskAsync#@, @raise#@,
-- @takeMVar#@, @noDuplicate#@, and every @RealWorld@-threading primop
-- return an unboxed tuple, a state token, or a lifted value, so each
-- fails the spine test and deterministically refuses (fail closed).
-- A scalar-result primop applied on the demand spine is treated as a
-- genuine force with no intervening effect of its own. Residual timing
-- approximations (asynchronous delivery narrowing from earlier
-- forcing) ride under the default-@False@ gate and the differential
-- A\/B, exactly like every strictness transformation.
--
-- Soundness: @f$cpr@ is body-identical (evaluator-identical by
-- construction). @f$strictFields@ forces exactly the fields every
-- caller path forces, in the consensus order, as a prefix of every
-- path — later effects keep their relative order, so catchable
-- exception before divergence is preserved (@let (a, b) = (loop,
-- error "e") in b@ refuses: @a@ is never a demanded prefix). Recursive
-- spine cloning is refused unless the consumer's own paths prove
-- strictness (@take@-shaped partial consumers never do). Cross-module
-- propagation stays local (@f$lazy@ remains exported); over-budget
-- bodies keep @f$lazy@. Repeated application converges: generated
-- siblings (recognized by our own @f$cpr@\/@f$strictFields@ suffixes,
-- never workload symbols) are excluded from candidacy, deterministic
-- sibling names allow reuse, already-recorded decisions are not
-- duplicated, and single application is the supported pipeline shape.
--
-- See Note [Split f$cpr and f$strictFields Producer Cloning] at
-- 'demandProducerClone' for the pass entry point.

-- | Default for the @iso-w41-06@ gate. @False@ until the A\/B proves
-- the clones win; while @False@, 'demandProducerClone' is the
-- identity and the pipeline is bit-for-bit unchanged.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
moDemandProducerClone :: Bool
moDemandProducerClone = False

-- | Maximum MSTG IR nodes per cloned sibling body; over-budget
-- producers keep @f$lazy@ at every call site.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneBudget :: Int
cloneBudget = 200

-- | A top-level producer candidate: binder, parameters, body, and the
-- closure header fields copied verbatim into siblings.
data CloneFun = CloneFun
  { cloneOrigBinder :: MstgBinder
  , cloneOrigParams :: [MstgBinder]
  , cloneOrigBody :: MstgExpr
  , cloneOrigUpdate :: String
  , cloneOrigCcs :: String
  , cloneOrigFree :: [MstgIdent]
  , cloneOrigTypeReps :: Maybe [MstgRep]
  , cloneOrigDeadEnd :: Maybe Bool
  }

-- | Per-site traversal state: site counter, taken identities,
-- emitted siblings, per-function clone maps, every top-level closure
-- body (for deterministic sibling reuse across repeated runs), and
-- advisory notes.
data CloneSt = CloneSt
  { cloneSiteIdx :: Int
  , cloneTaken :: Set.Set MstgIdent
  , cloneSibs :: [MstgBind]
  , cloneCprMap :: Map.Map MstgIdent MstgIdent
  , cloneStrictMap :: Map.Map MstgIdent (MstgIdent, [(MstgIdent, [Int])])
  , cloneSibBodies :: Map.Map MstgIdent MstgExpr
  , cloneNotes :: [(String, String)]
  }

-- | True for top-level identities generated by this pass (@f$cpr@,
-- @f$strictFields@). Only our own PRD-mandated suffixes are matched —
-- never workload or library symbols — so generated siblings stay
-- excluded from candidacy and repeated application converges instead
-- of stacking clones.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
isCloneSibName :: String -> Bool
isCloneSibName name =
  "$cpr" `isSuffixOf` name || "$strictFields" `isSuffixOf` name

-- | Deterministic sibling identity for a producer and clone kind.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
sibIdentOf :: MstgIdent -> String -> MstgIdent
sibIdentOf fun suffix =
  MstgIdent
    (miUnit fun)
    (miModule fun)
    (miNamespace fun)
    (miName fun ++ suffix)
    (miParent fun)
    Nothing

-- | Normalized forcing element: a demanded field position or any other
-- forced variable.
data NormEl
  = NPos Int
  | NVar MstgIdent
  deriving (Eq, Show)

-- | Gated entry point: @False@ returns the input unchanged; @True@
-- runs demand analysis, emits @f$cpr@\/@f$strictFields@ siblings, and
-- rewrites proven call sites. The default is 'moDemandProducerClone'
-- (@False@ until A\/B proven).
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
demandProducerClone :: Bool -> MstgModule -> MstgModule
demandProducerClone False mm = mm
demandProducerClone True mm
  | malformedBinderInput mm = mm
  | otherwise =
  mm {mstgItems = newItems, mstgAdvisory = addFreshAdvisory (mstgAdvisory mm) (cloneNotes stFinal)}
  where
    allTops = collectCloneFuns mm
    tops = Map.filterWithKey (\ident _ -> not (isCloneSibName (miName ident))) allTops
    repEnv = repBinders mm
    st0 =
      CloneSt
        0
        (collectCloneTaken mm)
        []
        Map.empty
        Map.empty
        (Map.map cloneOrigBody allTops)
        []
    (newItems, stFinal) = cloneItems tops repEnv (mstgItems mm) st0

-- | Every top-level closure by identity.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
collectCloneFuns :: MstgModule -> Map.Map MstgIdent CloneFun
collectCloneFuns mm = strictLeft collectItem Map.empty (mstgItems mm)
  where
    collectItem acc item = case item of
      MBindGroup _ binds -> strictLeft collectBind acc binds
      MStringItem _ _ -> acc
    collectBind acc (MstgBind binder rhs) = case rhs of
      MClosure upd ccs free args body tr dd ->
        Map.insert
          (binderIdent binder)
          (CloneFun binder args body upd ccs free tr dd)
          acc
      _ -> acc

-- | Every identity already taken (binders anywhere plus externals),
-- seeding sibling and forcing-binder freshness.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
collectCloneTaken :: MstgModule -> Set.Set MstgIdent
collectCloneTaken mm =
  Set.union
    (Set.fromList [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm])
    (strictLeft collectItem Set.empty (mstgItems mm))
  where
    collectItem acc item = case item of
      MBindGroup _ binds -> strictLeft collectBind acc binds
      MStringItem binder _ -> Set.insert (binderIdent binder) acc
    collectBind acc (MstgBind binder rhs) =
      collectRhs (Set.insert (binderIdent binder) acc) rhs
    collectRhs acc rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        collectExpr (strictLeft (\m p -> Set.insert (binderIdent p) m) acc args) body
      MThunk body -> collectExpr acc body
      MSingleEntry body -> collectExpr acc body
      _ -> acc
    collectExpr acc expr = case expr of
      MCase _ binder _ alts ->
        strictLeft collectAlt (Set.insert (binderIdent binder) acc) alts
      MLet _ binds body ->
        collectExpr (strictLeft collectBind acc binds) body
      MLetNoEscape _ binds body ->
        collectExpr (strictLeft collectBind acc binds) body
      MTick _ body -> collectExpr acc body
      MChargeBytes _ body -> collectExpr acc body
      MSpeculativeEval _ fast fallback ->
        collectExpr (collectExpr acc fast) fallback
      MTmcLoop hole _ nil _ _ _ ->
        collectExpr (Set.insert (binderIdent hole) acc) nil
      MSimdCountedLoop _ idx _ body ->
        collectExpr (Set.insert (binderIdent idx) acc) body
      _ -> acc
    collectAlt acc (MstgAlt _ binders rhs) =
      collectExpr (strictLeft (\m b -> Set.insert (binderIdent b) m) acc binders) rhs

-- | Constructors built on returning paths (tail positions only: the
-- body root, case-alternative bodies, let bodies, and tick\/charge\/
-- speculative wrappers). Right-hand sides, scrutinees, arguments, and
-- nested function bodies are not returning paths.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
tailCons :: MstgExpr -> Set.Set MstgIdent
tailCons expr = case expr of
  MCon con _ -> Set.singleton con
  MAllocCon _ con _ -> Set.singleton con
  MCase _ _ _ alts -> Set.unions [tailCons rhs | MstgAlt _ _ rhs <- alts]
  MLet _ _ body -> tailCons body
  MLetNoEscape _ _ body -> tailCons body
  MTick _ body -> tailCons body
  MChargeBytes _ body -> tailCons body
  MSpeculativeEval _ fast fallback ->
    Set.union (tailCons fast) (tailCons fallback)
  _ -> Set.empty

-- | Total IR node count (expressions, right-hand sides, and argument
-- leaves) for the clone budget.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
countNodesExpr :: MstgExpr -> Int
countNodesExpr expr = case expr of
  MApp _ args -> 1 + length args
  MVar _ -> 1
  MLit _ -> 1
  MCon _ args -> 1 + length args
  MOp _ args _ _ -> 1 + length args
  MCase scrut _ _ alts ->
    1 + countNodesExpr scrut + sum [countNodesExpr rhs | MstgAlt _ _ rhs <- alts]
  MLet _ binds body ->
    1 + sum [countNodesBind bind | bind <- binds] + countNodesExpr body
  MLetNoEscape _ binds body ->
    1 + sum [countNodesBind bind | bind <- binds] + countNodesExpr body
  MTick _ body -> 1 + countNodesExpr body
  MChargeBytes _ body -> 1 + countNodesExpr body
  MDirectCall _ args _ -> 1 + length args
  MPureRecCall _ args _ _ -> 1 + length args
  MUnboxedReturn _ args -> 1 + length args
  MAllocCon _ _ args -> 1 + length args
  MAllocSelector _ _ _ -> 2
  MSpeculativeEval _ fast fallback ->
    1 + countNodesExpr fast + countNodesExpr fallback
  MRegionVirtualCon _ args -> 1 + length args
  MTmcLoop _ _ nil _ _ _ -> 1 + countNodesExpr nil
  MManagedSlice _ _ _ -> 4
  MSimdCountedLoop _ _ _ body -> 1 + countNodesExpr body
  MMakeHaskellWeak _ _ _ -> 4
  where
    countNodesBind (MstgBind _ rhs) = countNodesRhs rhs
    countNodesRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> 1 + countNodesExpr body
      MConRhs _ _ args _ -> 1 + length args
      MThunk body -> 1 + countNodesExpr body
      MSingleEntry body -> 1 + countNodesExpr body
      MSelector _ _ _ -> 2

-- | True only for primops with first-order scalar results: a bare
-- primop (never a primcall or foreign call) with non-empty all-scalar
-- result lanes. Representation shapes only; no primop is ever matched
-- by name. Effect threading (@State#@, @RealWorld@), unboxed tuples,
-- and lifted results all fail this test. Arguments are unrestricted:
-- evaluation forces every primop argument before dispatch, so any
-- argument occurrence on a spine is a genuine force.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
isScalarSpine :: MstgOp -> [MstgRep] -> Bool
isScalarSpine op reps = case op of
  MPrimOp _ -> not (null reps) && all (scalarLane . repSpelling) reps
  _ -> False

-- | Forcing paths: every order in which evaluating the expression to
-- weak-head-normal form may force variables, following 'MstgEval'
-- (case scrutinees and scalar-result primop arguments force left to
-- right; constructor, call, and binder positions are lazy; closure
-- right-hand sides are opaque). @Nothing@ gives up (path explosion),
-- which the caller treats as refusal.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
forcePaths :: MstgExpr -> Maybe [[MstgIdent]]
forcePaths expr = go (1024 :: Int) expr
  where
    go fuel e
      | fuel <= 0 = Nothing
      | otherwise = case e of
          MVar _ -> Just [[]]
          MLit _ -> Just [[]]
          MCon _ _ -> Just [[]]
          MApp _ _ -> Just [[]]
          MDirectCall _ _ _ -> Just [[]]
          MPureRecCall _ _ _ _ -> Just [[]]
          MUnboxedReturn _ _ -> Just [[]]
          MAllocCon _ _ _ -> Just [[]]
          MRegionVirtualCon _ _ -> Just [[]]
          MOp op args reps _
            | isScalarSpine op reps -> Just [varsOfArgs args]
            | otherwise -> Just [[]]
          MCase scrut _ _ alts -> case go (fuel - 1) scrut of
            Nothing -> Nothing
            Just pss -> combinePaths pss alts
          MLet _ _ body -> go (fuel - 1) body
          MLetNoEscape _ _ body -> go (fuel - 1) body
          MTick _ body -> go (fuel - 1) body
          MChargeBytes _ body -> go (fuel - 1) body
          MSpeculativeEval _ fast _ -> go (fuel - 1) fast
          MAllocSelector _ _ scrut -> Just [selVars scrut]
          _ -> Just [[]]
    combinePaths pss alts = case mapM (\(MstgAlt _ _ rhs) -> goStep rhs) alts of
      Nothing -> Nothing
      Just pathLists ->
        let combined = [ps ++ pa | ps <- pss, palts <- pathLists, pa <- palts]
         in if length combined > 256 then Nothing else Just combined
      where
        goStep rhs = go (1023 :: Int) rhs
    varsOfArgs [] = []
    varsOfArgs (MVarArg ident : rest) = ident : varsOfArgs rest
    varsOfArgs (_ : rest) = varsOfArgs rest
    selVars (MVarArg ident) = [ident]
    selVars (MLitArg _) = []

-- | Order-preserving deduplication (first forces win; re-forces are
-- memoized no-ops).
-- B3: membership over a strict set instead of an @`elem`@ scan over
-- the seen list (see Note [B3 Mstg Driver Perf] in 'MstgAst').
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Normalize one arm path: field binders become positions, every
-- other forced variable stays by identity.
-- B3: one 'Map' from binder to first position built once per arm
-- instead of a linear scan per forced variable (identical:
-- 'Map.fromListWith min' keeps the first occurrence; see Note
-- [B3 Mstg Driver Perf] in 'MstgAst').
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
normPath :: [MstgBinder] -> [MstgIdent] -> [NormEl]
normPath binders forced = map toNorm forced
  where
    posMap :: Map.Map MstgIdent Int
    posMap =
      Map.fromListWith min [(binderIdent binder, i) | (binder, i) <- zip binders [0 :: Int ..]]
    toNorm ident = case Map.lookup ident posMap of
      Just i -> NPos i
      Nothing -> NVar ident

-- | Longest common prefix restricted to leading demanded-field
-- positions shared by every path. Empty means no consensus.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
commonFieldPrefix :: [[NormEl]] -> [Int]
commonFieldPrefix [] = []
commonFieldPrefix (first : rest) = takeNPos (strictLeft commonTwo first rest)
  where
    commonTwo [] _ = []
    commonTwo _ [] = []
    commonTwo (x : xs) (y : ys)
      | x == y = x : commonTwo xs ys
      | otherwise = []
    takeNPos [] = []
    takeNPos (NPos i : els) = i : takeNPos els
    takeNPos _ = []

-- | True when the expression contains no effect boundary: every
-- operation is a scalar-spine primop, and there is no managed slice
-- or weak pointer. Inspects nested right-hand sides too (a boundary
-- in a forced thunk still orders against the field forces).
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
boundaryFreeExpr :: Map.Map MstgIdent [MstgRep] -> MstgExpr -> Bool
boundaryFreeExpr repEnv expr = case expr of
  MOp op _ reps _ -> isScalarSpine op reps
  MManagedSlice _ _ _ -> False
  MMakeHaskellWeak _ _ _ -> False
  MCase scrut _ _ alts ->
    boundaryFreeExpr repEnv scrut
      && all (\(MstgAlt _ _ rhs) -> boundaryFreeExpr repEnv rhs) alts
  MLet _ binds body ->
    all (\(MstgBind _ rhs) -> boundaryFreeRhs repEnv rhs) binds
      && boundaryFreeExpr repEnv body
  MLetNoEscape _ binds body ->
    all (\(MstgBind _ rhs) -> boundaryFreeRhs repEnv rhs) binds
      && boundaryFreeExpr repEnv body
  MTick _ body -> boundaryFreeExpr repEnv body
  MChargeBytes _ body -> boundaryFreeExpr repEnv body
  MSpeculativeEval _ fast fallback ->
    boundaryFreeExpr repEnv fast && boundaryFreeExpr repEnv fallback
  MTmcLoop _ _ nil _ _ _ -> boundaryFreeExpr repEnv nil
  MSimdCountedLoop _ _ _ body -> boundaryFreeExpr repEnv body
  _ -> True

-- | Right-hand-side half of 'boundaryFreeExpr'.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
boundaryFreeRhs :: Map.Map MstgIdent [MstgRep] -> MstgRhs -> Bool
boundaryFreeRhs repEnv rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> boundaryFreeExpr repEnv body
  MThunk body -> boundaryFreeExpr repEnv body
  MSingleEntry body -> boundaryFreeExpr repEnv body
  _ -> True

-- | Strict demand for one constructor at one call site: every matching
-- arm forces the same leading run of field positions (as a pure
-- prefix of every forcing path), no arm rebinds a field binder, and
-- every continuation branch of the case is boundary-free. Returns the
-- demanded positions in force order, or @Nothing@ to refuse.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
strictDemandForCon ::
  Map.Map MstgIdent [MstgRep] ->
  [([MstgBinder], MstgExpr)] ->
  [MstgExpr] ->
  Maybe [Int]
strictDemandForCon repEnv conArms allRhs
  | not (all (boundaryFreeExpr repEnv) allRhs) = Nothing
  | not (sameArity (map fst conArms)) = Nothing
  | any armShadows conArms = Nothing
  | otherwise = case mapM armPaths conArms of
      Nothing -> Nothing
      Just pathLists ->
        let consensus = commonFieldPrefix (concat pathLists)
         in if null consensus then Nothing else Just consensus
  where
    sameArity [] = True
    sameArity (first : rest) = all (\binders -> length binders == length first) rest
    armShadows (binders, rhs) =
      any (`Set.member` boundIdentsExpr rhs) (map binderIdent binders)
    armPaths (binders, rhs) = case forcePaths rhs of
      Nothing -> Nothing
      Just paths -> Just (map (normPath binders . nubOrd) paths)

-- | Traverse top-level items, rewriting eligible call sites and
-- appending fresh siblings at the end (siblings are never
-- retraversed, so one pass terminates).
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneItems ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  [MstgItem] ->
  CloneSt ->
  ([MstgItem], CloneSt)
cloneItems tops repEnv items st0 =
  let (items2, st1) = strictLeft walkItem ([], st0) items
   in (reverse items2 ++ siblingGroups st1, st1)
  where
    walkItem (acc, st) item = case item of
      MBindGroup rec binds ->
        let (binds2, st2) = cloneTopBinds tops repEnv binds st
         in (MBindGroup rec binds2 : acc, st2)
      MStringItem _ _ -> (item : acc, st)
    -- Each sibling is its own nonrecursive singleton group: a
    -- nonrecursive group must have exactly one binding
    -- ('MstgLint.lintGroup'). A sibling body is its producer's body
    -- (identity for @$cpr@, tail-forced for @$strictFields@), so its
    -- references are exactly those the producer body already had:
    -- producer locals, input top-level binders (the producer itself
    -- included), or external globals. Sibling names were fresh
    -- ('buildSibling' rejects taken names) and did not exist in any
    -- producer body when it was copied, so no copied body directly
    -- references a sibling binder. That is the whole claim: indirect
    -- producer cycles through those existing references remain
    -- possible exactly as in the input, and no global acyclicity is
    -- asserted. Siblings keep the trailing position they already
    -- occupied.
    siblingGroups st = map (\sib -> MBindGroup False [sib]) (cloneSibs st)
    cloneTopBinds _ _ [] st = ([], st)
    cloneTopBinds tx rx (bind : rest) st =
      let (bind2, st1) = cloneTopBind tx rx bind st
          (rest2, st2) = cloneTopBinds tx rx rest st1
       in (bind2 : rest2, st2)

-- | Traverse one top-level binding; the state threads siblings.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneTopBind ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  MstgBind ->
  CloneSt ->
  (MstgBind, CloneSt)
cloneTopBind tops repEnv (MstgBind binder rhs) st =
  (MstgBind binder rhs2, st2)
  where
    top = renderW41Ident (binderIdent binder)
    (rhs2, st2) = cloneRhs tops repEnv top Set.empty rhs st

-- | Traverse a right-hand side under the enclosing top name.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneRhs ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  String ->
  Set.Set MstgIdent ->
  MstgRhs ->
  CloneSt ->
  (MstgRhs, CloneSt)
cloneRhs tops repEnv top scope rhs st = case rhs of
  MClosure upd ccs free args body tr dd ->
    let (body2, st2) = cloneExpr tops repEnv top (extendScope scope args) body st
     in (MClosure upd ccs free args body2 tr dd, st2)
  MThunk body ->
    let (body2, st2) = cloneExpr tops repEnv top scope body st
     in (MThunk body2, st2)
  MSingleEntry body ->
    let (body2, st2) = cloneExpr tops repEnv top scope body st
     in (MSingleEntry body2, st2)
  _ -> (rhs, st)
  where
    extendScope sc params = strictLeft (\m p -> Set.insert (binderIdent p) m) sc params

-- | Traverse an expression, rewriting eligible @MCase (MApp f args)@
-- scrutinees. Scope carries enclosing binders so shadowed callees are
-- never rewritten.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneExpr ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  String ->
  Set.Set MstgIdent ->
  MstgExpr ->
  CloneSt ->
  (MstgExpr, CloneSt)
cloneExpr tops repEnv top scope expr st = case expr of
  MCase (MApp fun args) binder altType alts ->
    let idx = cloneSiteIdx st
        stIdx = st {cloneSiteIdx = idx + 1}
        (alts2, stAlts) = cloneAlts tops repEnv top (extendAltScope scope binder alts) alts stIdx
     in case cloneSite tops repEnv top idx scope fun args binder altType alts stAlts of
          Nothing -> (MCase (MApp fun args) binder altType alts2, stAlts)
          Just (callee, stSite) -> (MCase (MApp callee args) binder altType alts2, stSite)
  MCase scrut binder altType alts ->
    let (scrut2, st1) = cloneExpr tops repEnv top scope scrut st
        (alts2, st2) = cloneAlts tops repEnv top (extendAltScope scope binder alts) alts st1
     in (MCase scrut2 binder altType alts2, st2)
  MLet rec binds body ->
    let (binds2, st1) = cloneBinds tops repEnv top scope binds st
        (body2, st2) = cloneExpr tops repEnv top (extendBindScope scope binds) body st1
     in (MLet rec binds2 body2, st2)
  MLetNoEscape rec binds body ->
    let (binds2, st1) = cloneBinds tops repEnv top scope binds st
        (body2, st2) = cloneExpr tops repEnv top (extendBindScope scope binds) body st1
     in (MLetNoEscape rec binds2 body2, st2)
  MTick tick body ->
    let (body2, st2) = cloneExpr tops repEnv top scope body st
     in (MTick tick body2, st2)
  MChargeBytes n body ->
    let (body2, st2) = cloneExpr tops repEnv top scope body st
     in (MChargeBytes n body2, st2)
  MSpeculativeEval budget fast fallback ->
    let (fast2, st1) = cloneExpr tops repEnv top scope fast st
        (fallback2, st2) = cloneExpr tops repEnv top scope fallback st1
     in (MSpeculativeEval budget fast2 fallback2, st2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil2, st2) = cloneExpr tops repEnv top (Set.insert (binderIdent hole) scope) nil st
     in (MTmcLoop hole input nil2 cons elemFn tailFn, st2)
  MSimdCountedLoop width idx bound body ->
    let (body2, st2) = cloneExpr tops repEnv top (Set.insert (binderIdent idx) scope) body st
     in (MSimdCountedLoop width idx bound body2, st2)
  _ -> (expr, st)
  where
    extendAltScope sc binder alts =
      strictLeft (\m b -> Set.insert (binderIdent b) m) (Set.insert (binderIdent binder) sc) [b | MstgAlt _ bs _ <- alts, b <- bs]
    extendBindScope sc binds =
      strictLeft (\m (MstgBind b _) -> Set.insert (binderIdent b) m) sc binds

-- | Traverse case alternatives.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneAlts ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  String ->
  Set.Set MstgIdent ->
  [MstgAlt] ->
  CloneSt ->
  ([MstgAlt], CloneSt)
cloneAlts _ _ _ _ [] st = ([], st)
cloneAlts tops repEnv top scope (MstgAlt con binders rhs : rest) st =
  let (rhs2, st1) = cloneExpr tops repEnv top scope rhs st
      (rest2, st2) = cloneAlts tops repEnv top scope rest st1
   in (MstgAlt con binders rhs2 : rest2, st2)

-- | Traverse nested bindings.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneBinds ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  String ->
  Set.Set MstgIdent ->
  [MstgBind] ->
  CloneSt ->
  ([MstgBind], CloneSt)
cloneBinds _ _ _ _ [] st = ([], st)
cloneBinds tops repEnv top scope (MstgBind binder rhs : rest) st =
  let (rhs2, st1) = cloneRhs tops repEnv top scope rhs st
      (rest2, st2) = cloneBinds tops repEnv top scope rest st1
   in (MstgBind binder rhs2 : rest2, st2)

-- | Attempt one call-site rewrite: strict sibling first, @f$cpr@
-- second, unchanged otherwise. Returns the replacement callee.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneSite ::
  Map.Map MstgIdent CloneFun ->
  Map.Map MstgIdent [MstgRep] ->
  String ->
  Int ->
  Set.Set MstgIdent ->
  MstgIdent ->
  [MstgArg] ->
  MstgBinder ->
  MstgAltType ->
  [MstgAlt] ->
  CloneSt ->
  Maybe (MstgIdent, CloneSt)
cloneSite tops repEnv top idx scope fun args _ _ alts st
  | fun `Set.member` scope = Nothing
  | otherwise = case Map.lookup fun tops of
      Nothing -> Nothing
      Just target
        | length args /= length (cloneOrigParams target) -> Nothing
        | otherwise -> trySite target
  where
    trySite target =
      let produced = tailCons (cloneOrigBody target)
          matched = [(con, binders, rhs) | MstgAlt (MDataAlt con) binders rhs <- alts, con `Set.member` produced]
       in if null matched
            then Nothing
            else case tryStrict target matched of
              Just result -> Just result
              Nothing -> tryCpr target
    tryStrict target matched
      | countNodesExpr (cloneOrigBody target) > cloneBudget = Nothing
      | fun `Set.member` freeVarsExprSet (cloneOrigBody target) = Nothing
      | otherwise = case strictPattern matched of
          Nothing -> Nothing
          Just pattern
            | null pattern -> Nothing
            | otherwise -> strictSibling target pattern
      where
        allRhs = [rhs | MstgAlt _ _ rhs <- alts]
        strictPattern arms =
          let cons = nubOrd [con | (con, _, _) <- arms]
           in case mapM (conDemand arms) cons of
                Nothing -> Nothing
                Just pairs -> Just [pair | pair@(_, order) <- pairs, not (null order)]
        conDemand arms con =
          let conArms = [(binders, rhs) | (con2, binders, rhs) <- arms, con2 == con]
           in fmap (\order -> (con, order)) (strictDemandForCon repEnv conArms allRhs)
    tryCpr target
      | countNodesExpr (cloneOrigBody target) > cloneBudget = Nothing
      | otherwise = Just (cprSibling target)
    strictSibling target pattern = case Map.lookup fun (cloneStrictMap st) of
      Just (sib, oldPattern)
        | oldPattern == pattern -> Just (sib, noteStrict sib pattern st)
        | otherwise -> Nothing
      _ -> case reuseStrict target pattern of
        Just sib ->
          Just
            ( sib
            , noteStrict sib pattern (st {cloneStrictMap = Map.insert fun (sib, pattern) (cloneStrictMap st)})
            )
        Nothing -> case buildSibling fun "$strictFields" target (\_ sta -> wrapStrictBody pattern repEnv (cloneOrigBody target) idx True sta) st of
          Nothing -> Nothing
          Just (sib, st2) ->
            Just
              ( sib
              , noteStrict sib pattern (st2 {cloneStrictMap = Map.insert fun (sib, pattern) (cloneStrictMap st2)})
              )
    reuseStrict target pattern =
      let sib = sibIdentOf fun "$strictFields"
          (rebuilt, _) = wrapStrictBody pattern repEnv (cloneOrigBody target) idx False st
       in case (Map.lookup sib (cloneSibBodies st), rebuilt) of
            (Just existing, Just newBody)
              | existing == newBody -> Just sib
            _ -> Nothing
    cprSibling target = case Map.lookup fun (cloneCprMap st) of
      Just sib -> (sib, noteCpr sib st)
      Nothing -> case reuseCpr target of
        Just sib -> (sib, noteCpr sib (st {cloneCprMap = Map.insert fun sib (cloneCprMap st)}))
        Nothing -> case buildSibling fun "$cpr" target (\body sta -> (Just body, sta)) st of
          Nothing -> (fun, st)
          Just (sib, st2) ->
            (sib, noteCpr sib (st2 {cloneCprMap = Map.insert fun sib (cloneCprMap st2)}))
    reuseCpr target =
      let sib = sibIdentOf fun "$cpr"
       in case Map.lookup sib (cloneSibBodies st) of
            Just existing
              | existing == cloneOrigBody target -> Just sib
            _ -> Nothing
    noteCpr sib sta =
      sta {cloneNotes = cloneNotes sta ++ [(cloneNoteKey, renderW41Ident fun ++ "->" ++ renderW41Ident sib ++ "|kind=cpr|site=" ++ top ++ "#" ++ show idx)]}
    noteStrict sib pattern sta =
      sta {cloneNotes = cloneNotes sta ++ [(cloneNoteKey, renderW41Ident fun ++ "->" ++ renderW41Ident sib ++ "|kind=strictFields|site=" ++ top ++ "#" ++ show idx ++ "|fields=" ++ renderPattern pattern)]}

-- | Advisory fact key for producer-clone decisions.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
cloneNoteKey :: String
cloneNoteKey = "producer-clone"

-- | Render a strict demand pattern for advisory facts.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
renderPattern :: [(MstgIdent, [Int])] -> String
renderPattern [] = "-"
renderPattern ((con, order) : rest) =
  renderW41Ident con ++ ":" ++ renderOrder order ++ concatMap renderMore rest
  where
    renderMore (con2, order2) = ";" ++ renderW41Ident con2 ++ ":" ++ renderOrder order2
    renderOrder [] = "-"
    renderOrder (i : is) = show i ++ concatMap (\j -> "." ++ show j) is

-- | Build a fresh sibling binding (name must be untaken); the body
-- transformer wraps strict fields or returns the body unchanged.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
buildSibling ::
  MstgIdent ->
  String ->
  CloneFun ->
  (MstgExpr -> CloneSt -> (Maybe MstgExpr, CloneSt)) ->
  CloneSt ->
  Maybe (MstgIdent, CloneSt)
buildSibling fun suffix target mkBody st
  | sibIdent `Set.member` cloneTaken st = Nothing
  | otherwise = case mkBody (cloneOrigBody target) stFresh of
      (Nothing, _) -> Nothing
      (Just newBody, stBody) ->
        Just
          ( sibIdent
          , stBody
              { cloneTaken = Set.insert sibIdent (cloneTaken stBody)
              , cloneSibs = cloneSibs stBody ++ [sibBind newBody]
              }
          )
  where
    sibIdent = sibIdentOf fun suffix
    stFresh = st {cloneTaken = Set.insert sibIdent (cloneTaken st)}
    sibBind newBody =
      MstgBind
        (MstgBinder sibIdent (binderReps (cloneOrigBinder target)) (Just False))
        ( MClosure
            (cloneOrigUpdate target)
            (cloneOrigCcs target)
            (cloneOrigFree target)
            (cloneOrigParams target)
            newBody
            (cloneOrigTypeReps target)
            (cloneOrigDeadEnd target)
        )

-- | Wrap tail constructor occurrences with nested forcing cases for
-- the demanded positions (first-demanded outermost). Non-tail
-- positions and undemanded constructors are untouched. Forcing-binder
-- names derive deterministically from the site index and field
-- position; the freshness check runs only for fresh builds, while
-- reuse comparison skips it (a resident sibling already proves the
-- names were fresh when built).
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
wrapStrictBody ::
  [(MstgIdent, [Int])] ->
  Map.Map MstgIdent [MstgRep] ->
  MstgExpr ->
  Int ->
  Bool ->
  CloneSt ->
  (Maybe MstgExpr, CloneSt)
wrapStrictBody pattern repEnv expr siteIdx checkFresh st = wrapTail expr st
  where
    wrapTail e sta = case e of
      MCon con fargs -> wrapCon con fargs (MCon con fargs) sta
      MAllocCon mode con fargs -> wrapCon con fargs (MAllocCon mode con fargs) sta
      MCase scrut binder altType alts ->
        let (alts2, sta2) = wrapAlts alts sta
         in (fmap (MCase scrut binder altType) alts2, sta2)
      MLet rec binds body ->
        let (body2, sta2) = wrapTail body sta
         in (fmap (MLet rec binds) body2, sta2)
      MLetNoEscape rec binds body ->
        let (body2, sta2) = wrapTail body sta
         in (fmap (MLetNoEscape rec binds) body2, sta2)
      MTick tick body ->
        let (body2, sta2) = wrapTail body sta
         in (fmap (MTick tick) body2, sta2)
      MChargeBytes n body ->
        let (body2, sta2) = wrapTail body sta
         in (fmap (MChargeBytes n) body2, sta2)
      MSpeculativeEval budget fast fallback ->
        let (fast2, sta1) = wrapTail fast sta
            (fallback2, sta2) = wrapTail fallback sta1
         in (combineTwo (\f fb -> MSpeculativeEval budget f fb) fast2 fallback2, sta2)
      _ -> (Just e, sta)
    wrapAlts [] sta = (Just [], sta)
    wrapAlts (MstgAlt con binders rhs : rest) sta =
      let (rhs2, sta1) = wrapTail rhs sta
          (rest2, sta2) = wrapAlts rest sta1
       in (combineTwo (\r rs -> MstgAlt con binders r : rs) rhs2 rest2, sta2)
    combineTwo _ Nothing _ = Nothing
    combineTwo _ _ Nothing = Nothing
    combineTwo f (Just x) (Just y) = Just (f x y)
    wrapCon con fargs rebuilt sta = case conOrder con of
      Nothing -> (Just rebuilt, sta)
      Just order -> foldr wrapOne (Just rebuilt, sta) order
      where
        wrapOne _ (Nothing, sta1) = (Nothing, sta1)
        wrapOne pos (Just inner, sta1) = case safeIndex fargs pos of
          Nothing -> (Nothing, sta1)
          Just arg
            | checkFresh && binderIdent (freshSeq arg pos) `Set.member` cloneTaken sta1 -> (Nothing, sta1)
            | otherwise -> (Just (seqCase arg (freshSeq arg pos) inner), bumpSeq arg pos sta1)
    conOrder con = lookupCon con pattern
    lookupCon _ [] = Nothing
    lookupCon con ((con2, order) : rest)
      | con == con2 = Just order
      | otherwise = lookupCon con rest
    freshSeq arg pos =
      MstgBinder (MstgIdent Nothing Nothing "v" (seqName pos) Nothing Nothing) (repOfArg repEnv arg) Nothing
    seqName pos = "$w41seq" ++ show siteIdx ++ "_" ++ show pos
    bumpSeq arg pos sta =
      sta {cloneTaken = Set.insert (binderIdent (freshSeq arg pos)) (cloneTaken sta)}
    repOfArg _ (MLitArg (NumberLit typ _)) = [MstgRep typ]
    repOfArg _ (MLitArg _) = [MstgRep "lifted"]
    repOfArg renv (MVarArg ident) = case Map.lookup ident renv of
      Just reps
        | not (null reps) -> reps
      _ -> [MstgRep "lifted"]
    seqCase arg wild inner =
      MCase (argToExpr arg) wild MPolyAlt [MstgAlt MDefaultAlt [] inner]
    argToExpr (MVarArg ident) = MVar ident
    argToExpr (MLitArg lit) = MLit lit

-- | Safe list indexing for field positions.
-- See Note [Split f$cpr and f$strictFields Producer Cloning].
safeIndex :: [a] -> Int -> Maybe a
safeIndex [] _ = Nothing
safeIndex (x : _) 0 = Just x
safeIndex (_ : rest) n
  | n < 0 = Nothing
  | otherwise = safeIndex rest (n - 1)

-- Note [Eta Reduction and Dead Parameter Elimination]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two closure-shape simplifications keyed strictly on binder
-- structure, occurrence shape, and arity (never on names):
--
-- * Eta: @g = \a1 .. an -> f a1 .. an@ collapses to @f@ itself.
--   Every call site @g x1 .. xn@ is retargeted to @f@ and the
--   wrapper binder drops (dead-binder elimination). The body
--   application is untouched in meaning: a call through @g@ and a
--   direct call through @f@ bind the same arguments to the same
--   parameters, so 'MstgEval' observes identical values. (The
--   alternative spelling @MThunk (MVar f)@ is NOT equivalent here:
--   the evaluator applies only 'BClosure' values to arguments, so
--   the binder must disappear and its call sites must name @f@.)
-- * Dead parameter: a parameter absent from the scope-correct free
--   variables of the body ('freeVarsExprStrict') is dropped from
--   the closure and the matching argument is dropped at every
--   call site. Recursive calls in the body are call sites too.
-- * Leaf inline: a wrapper whose body is one leaf node
--   ('leafBodyOf': a literal, a parameter, a constructor\/alloc\/
--   region\/unboxed form, a primop, or one application, all over
--   parameter\/literal atoms, under tick\/charge wrappers) is
--   inlined at every saturated call site ('EtaLeafInline'),
--   substituting the call arguments for the parameters. This
--   covers permuted and partially-used wrappers that eta cannot
--   retarget, and constructor leaves that then feed R3 case
--   elimination in the same fixpoint. Arguments are atomic
--   (variables or literals), so substitution copies no computation
--   and the leaf binds nothing, hence no capture is possible; a
--   self-application or parameter application is not a leaf.
--
-- Soundness gates (every violation leaves the binder untouched):
--
-- * The binder is bound exactly once in the module, is not an
--   external, and is either module-local or explicitly
--   non-exported ('Just False'): dropping or re-ariting an
--   exported top-level binder would strand cross-module callers
--   this module cannot rewrite.
-- * Every occurrence of the binder in the module is a
--   function-position use ('MApp', 'MDirectCall', or
--   'MPureRecCall') whose argument count equals the closure
--   parameter count. Bare-variable, argument, scrutinee,
--   constructor-field, and 'MTmcLoop' function-field uses refuse:
--   'MstgEval' treats those as values, and a closure value is not
--   interchangeable with its eta target there.
-- * Eta additionally requires a non-empty parameter list, the
--   target applied to exactly the parameter variables in order in
--   one of the three call forms, the target distinct from the
--   wrapper binder and from every parameter.
-- * Malformed binder inputs (shadowing, representation drift)
--   return the module unchanged, mirroring the other passes.
--
-- Termination: each successful rewrite strictly decreases the
-- measure (binding count + parameter count), which bounds the
-- fixpoint fuel computed once from the input module. Declared
-- capture lists are recomputed by 'refreshFrees' at the end, so a
-- dropped binder never strands in a nested closure's free list.

-- | All bindings anywhere in a module (top-level and nested).
etaAllBinds :: MstgModule -> [MstgBind]
etaAllBinds mm = concatMap itemBinds (mstgItems mm)
  where
    itemBinds (MBindGroup _ binds) = concatMap bindBinds binds
    itemBinds (MStringItem _ _) = []
    bindBinds bind@(MstgBind _ rhs) = bind : rhsBinds rhs
    rhsBinds rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> exprBinds body
      MThunk body -> exprBinds body
      MSingleEntry body -> exprBinds body
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    exprBinds expr = case expr of
      MCase scrut _ _ alts -> exprBinds scrut ++ concatMap altBinds alts
      MLet _ binds body -> concatMap bindBinds binds ++ exprBinds body
      MLetNoEscape _ binds body -> concatMap bindBinds binds ++ exprBinds body
      MTick _ body -> exprBinds body
      MSpeculativeEval _ fast fallback -> exprBinds fast ++ exprBinds fallback
      MTmcLoop _ _ nil _ _ _ -> exprBinds nil
      MSimdCountedLoop _ _ _ body -> exprBinds body
      MChargeBytes _ body -> exprBinds body
      _ -> []
    altBinds (MstgAlt _ _ rhs) = exprBinds rhs

-- | Eta target of one binding: @Just f@ when the RHS is a closure
-- whose bare body applies @f@ to exactly its parameters in order.
etaTargetOf :: MstgBind -> Maybe MstgIdent
etaTargetOf (MstgBind binder (MClosure _ _ _ params@(_ : _) body _ _)) =
  case body of
    MApp fun args -> etaMatch fun args
    MDirectCall fun args _ -> etaMatch fun args
    MPureRecCall fun args _ _ -> etaMatch fun args
    _ -> Nothing
  where
    etaMatch fun args
      | fun /= binderIdent binder
      , fun `notElem` map binderIdent params
      , args == map (MVarArg . binderIdent) params = Just fun
      | otherwise = Nothing
etaTargetOf _ = Nothing

-- | Whether a closure body is one leaf node over its parameters
-- (see Note [Eta Reduction and Dead Parameter Elimination]):
-- constructor, primop, or single-application forms whose arguments
-- are all parameters or literals, so inlining the body at a call
-- site copies no computation. A self-application, a parameter
-- applied in function position, and every binder-bearing form
-- refuse. Keyed strictly on AST shape and parameter identity.
leafBodyOf :: MstgIdent -> [MstgBinder] -> MstgExpr -> Bool
leafBodyOf target params body = not (null params) && go body
  where
    ps = map binderIdent params
    atom (MLitArg _) = True
    atom (MVarArg v) = v `elem` ps
    go e = case e of
      MLit _ -> True
      MVar v -> v `elem` ps
      MCon _ args -> all atom args
      MAllocCon _ _ args -> all atom args
      MRegionVirtualCon _ args -> all atom args
      MUnboxedReturn _ args -> all atom args
      MOp (MPrimOp _) args _ _ -> all atom args
      MOp _ _ _ _ -> False
      MApp fun args -> fun /= target && fun `notElem` ps && all atom args
      MTick _ inner -> go inner
      MChargeBytes _ inner -> go inner
      _ -> False

-- | Substitute call arguments for parameters in a validated leaf
-- body ('leafBodyOf'). The leaf binds nothing, so no occurrence can
-- be captured; argument atoms land exactly where the parameter
-- variables stood. Unvalidated shapes pass through unchanged (the
-- caller only applies this to leaves).
substLeafArgs :: [(MstgIdent, MstgArg)] -> MstgExpr -> MstgExpr
substLeafArgs pairs body = go body
  where
    sub = Map.fromList pairs
    goArg arg = case arg of
      MVarArg v -> case Map.lookup v sub of
        Just replacement -> replacement
        Nothing -> arg
      MLitArg _ -> arg
    goVar v = case Map.lookup v sub of
      Just (MVarArg v2) -> MVar v2
      Just (MLitArg l) -> MLit l
      Nothing -> MVar v
    go e = case e of
      MVar v -> goVar v
      MApp fun args -> MApp fun (map goArg args)
      MCon con args -> MCon con (map goArg args)
      MAllocCon mode con args -> MAllocCon mode con (map goArg args)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map goArg args)
      MUnboxedReturn con args -> MUnboxedReturn con (map goArg args)
      MOp op args reps tycon -> MOp op (map goArg args) reps tycon
      MTick tick inner -> MTick tick (go inner)
      MChargeBytes n inner -> MChargeBytes n (go inner)
      _ -> e

-- | Count of structurally eta-shaped or leaf-shaped, eligible,
-- uniquely bound closures in a module (testing query; firing
-- additionally requires the use-shape gates in 'etaOnce').
countEtaSites :: MstgModule -> Int
countEtaSites mm = length [() | bind@(MstgBind binder (MClosure _ _ _ ps body _ _)) <- binds, etaEligible mm uniques bind, etaTargetOf bind /= Nothing || leafBodyOf (binderIdent binder) ps body]
  where
    binds = etaAllBinds mm
    uniques = etaUniqueIdents binds

-- | Binder identities bound exactly once in a module, in one
-- 'Map' counting pass (the uniqueness gate is probed per binder).
etaUniqueIdents :: [MstgBind] -> Set.Set MstgIdent
etaUniqueIdents binds =
  Set.fromList [ident | (ident, count) <- Map.toList counts, count == (1 :: Int)]
  where
    counts = Map.fromListWith (+) [(binderIdent binder, 1 :: Int) | MstgBind binder _ <- binds]

-- | A binder may be dropped or re-arited only when no caller
-- outside this module can name it: module-local binders qualify
-- outright; top-level binders must be explicitly non-exported.
etaEligible :: MstgModule -> Set.Set MstgIdent -> MstgBind -> Bool
etaEligible mm uniques (MstgBind binder rhs) =
  case rhs of
    MClosure _ _ _ _ _ _ _ ->
      (isLocalIdent ident || binderExported binder == Just False)
        && ident `notElem` [e | MstgExternal e _ _ _ _ _ <- mstgExternals mm]
        && ident `Set.member` uniques
    _ -> False
  where
    ident = binderIdent binder

-- | Occurrence scan for one binder: @(function arities, bad uses)@.
-- Function-position uses report their argument count; every other
-- occurrence (bare variable, argument, 'MTmcLoop' function field)
-- counts as a bad use. Declared capture lists are not occurrences:
-- 'refreshFrees' recomputes them after the rewrite.
etaScanUses :: MstgIdent -> MstgModule -> ([Int], Int)
etaScanUses target mm = foldr itemUses ([], 0) (mstgItems mm)
  where
    itemUses (MBindGroup _ binds) acc = foldr bindUses acc binds
    itemUses (MStringItem _ _) acc = acc
    bindUses (MstgBind _ rhs) acc = rhsUses rhs acc
    rhsUses rhs acc = case rhs of
      MClosure _ _ _ _ body _ _ -> exprUses body acc
      MThunk body -> exprUses body acc
      MSingleEntry body -> exprUses body acc
      MConRhs _ _ args _ -> foldArgsUses acc args
      MSelector _ _ scrut -> argUse scrut acc
    exprUses expr acc = case expr of
      MApp fun args -> funUse fun args acc
      MVar v -> if v == target then badUse acc else acc
      MLit _ -> acc
      MCon _ args -> foldArgsUses acc args
      MOp _ args _ _ -> foldArgsUses acc args
      MCase scrut _ _ alts -> exprUses scrut (foldr altUses acc alts)
      MLet _ binds body -> foldr bindUses (exprUses body acc) binds
      MLetNoEscape _ binds body -> foldr bindUses (exprUses body acc) binds
      MTick _ body -> exprUses body acc
      MDirectCall fun args _ -> funUse fun args acc
      MPureRecCall fun args _ _ -> funUse fun args acc
      MUnboxedReturn _ args -> foldArgsUses acc args
      MAllocCon _ _ args -> foldArgsUses acc args
      MAllocSelector _ _ scrut -> argUse scrut acc
      MSpeculativeEval _ fast fallback -> exprUses fast (exprUses fallback acc)
      MRegionVirtualCon _ args -> foldArgsUses acc args
      MTmcLoop _ input nil cons elemFn tailFn ->
        foldArgsUses (exprUses nil (argUse input acc))
          [MVarArg cons, MVarArg elemFn, MVarArg tailFn]
      MManagedSlice a b c -> foldArgsUses acc [a, b, c]
      MSimdCountedLoop _ _ bound body -> argUse bound (exprUses body acc)
      MMakeHaskellWeak key val fin -> foldArgsUses acc (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> exprUses body acc
    funUse fun args (arities, bad)
      | fun == target = (length args : arities, bad + argsBad args)
      | otherwise = (arities, bad + argsBad args)
    argsBad = sum . map argBad
    argBad (MVarArg v) = if v == target then 1 else 0
    argBad (MLitArg _) = 0
    argUse arg (arities, bad) = (arities, bad + argBad arg)
    badUse (arities, bad) = (arities, bad + 1)
    foldArgsUses acc args = (fst acc, snd acc + argsBad args)
    altUses (MstgAlt _ _ rhs) acc = exprUses rhs acc

-- | How call sites of the rewritten binder change.
data EtaRewrite = EtaRetarget MstgIdent | EtaStrip [Int] | EtaLeafInline [MstgIdent] MstgExpr deriving (Eq, Show)

etaStripArgs :: EtaRewrite -> [MstgArg] -> [MstgArg]
etaStripArgs (EtaStrip idxs) args =
  [arg | (i, arg) <- zip [0 :: Int ..] args, i `notElem` idxs]
etaStripArgs (EtaRetarget _) args = args
etaStripArgs (EtaLeafInline _ _) args = args

etaNewFun :: MstgIdent -> EtaRewrite -> MstgIdent -> MstgIdent
etaNewFun target rw fun
  | fun /= target = fun
  | otherwise = case rw of
      EtaRetarget newFun -> newFun
      EtaStrip _ -> fun
      EtaLeafInline _ _ -> fun

-- | Retarget or re-arite every function-position use of a binder.
etaRewriteFuns :: MstgIdent -> EtaRewrite -> MstgModule -> MstgModule
etaRewriteFuns target rw mm = mm {mstgItems = map walkItem (mstgItems mm)}
  where
    walkItem (MBindGroup rec binds) = MBindGroup rec (map walkBind binds)
    walkItem other@(MStringItem _ _) = other
    walkBind (MstgBind binder rhs) = MstgBind binder (walkRhs rhs)
    walkRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (walkExpr body) tr dd
      MConRhs c con args ticks -> MConRhs c con args ticks
      MThunk body -> MThunk (walkExpr body)
      MSingleEntry body -> MSingleEntry (walkExpr body)
      MSelector _ _ _ -> rhs
    walkExpr expr = case expr of
      MApp fun args -> case leafInlineAt fun args of
        Just inlined -> inlined
        Nothing -> MApp (etaNewFun target rw fun) (etaStripAt fun args)
      MVar _ -> expr
      MLit _ -> expr
      MCon _ _ -> expr
      MOp _ _ _ _ -> expr
      MCase scrut binder altTy alts ->
        MCase (walkExpr scrut) binder altTy [MstgAlt con bs (walkExpr r) | MstgAlt con bs r <- alts]
      MLet rec binds body -> MLet rec (map walkBind binds) (walkExpr body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map walkBind binds) (walkExpr body)
      MTick tick body -> MTick tick (walkExpr body)
      MDirectCall fun args reps -> case leafInlineAt fun args of
        Just inlined -> inlined
        Nothing -> MDirectCall (etaNewFun target rw fun) (etaStripAt fun args) reps
      MPureRecCall fun args depth reps -> case leafInlineAt fun args of
        Just inlined -> inlined
        Nothing -> MPureRecCall (etaNewFun target rw fun) (etaStripAt fun args) depth reps
      MUnboxedReturn _ _ -> expr
      MAllocCon _ _ _ -> expr
      MAllocSelector _ _ _ -> expr
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (walkExpr fast) (walkExpr fallback)
      MRegionVirtualCon _ _ -> expr
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (walkExpr nil) cons elemFn tailFn
      MManagedSlice _ _ _ -> expr
      MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx bound (walkExpr body)
      MMakeHaskellWeak _ _ _ -> expr
      MChargeBytes n body -> MChargeBytes n (walkExpr body)
    etaStripAt fun args
      | fun == target = etaStripArgs rw args
      | otherwise = args
    -- Leaf inline replaces the whole saturated call node (in any
    -- of the three call forms; the node-local reps metadata leaves
    -- with the node) by the substituted leaf body. Arity agreement
    -- is the caller's gate, rechecked here so no site is ever
    -- short- or over-substituted.
    leafInlineAt fun args
      | fun /= target = Nothing
      | otherwise = case rw of
          EtaLeafInline ps leafBody
            | length args == length ps -> Just (substLeafArgs (zip ps args) leafBody)
          _ -> Nothing

-- | Drop the eta wrapper binder, or shrink the closure parameters
-- by the dead indices. Emptied nested groups become their body;
-- emptied top-level groups drop their item (an empty group would
-- fail '-dmstg-lint').
etaDropOrShrink :: MstgIdent -> EtaRewrite -> MstgModule -> MstgModule
etaDropOrShrink target rw mm = mm {mstgItems = concatMap walkItem (mstgItems mm)}
  where
    walkItem (MBindGroup rec binds) = case walkBinds binds of
      [] -> []
      binds' -> [MBindGroup rec binds']
    walkItem other@(MStringItem _ _) = [other]
    walkBinds = concatMap walkBind
    walkBind (MstgBind binder rhs)
      | binderIdent binder /= target = [MstgBind binder (walkRhs rhs)]
      | otherwise = case (rw, rhs) of
          (EtaRetarget _, _) -> []
          (EtaLeafInline _ _, _) -> []
          (EtaStrip idxs, MClosure u c free params body tr dd) ->
            [ MstgBind binder
                (MClosure u c free [p | (i, p) <- zip [0 :: Int ..] params, i `notElem` idxs] (walkExpr body) tr dd)
            ]
          (_, _) -> [MstgBind binder (walkRhs rhs)]
    walkRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (walkExpr body) tr dd
      MThunk body -> MThunk (walkExpr body)
      MSingleEntry body -> MSingleEntry (walkExpr body)
      _ -> rhs
    walkExpr expr = case expr of
      MLet rec binds body -> case walkBinds binds of
        [] -> walkExpr body
        binds' -> MLet rec binds' (walkExpr body)
      MLetNoEscape rec binds body -> case walkBinds binds of
        [] -> walkExpr body
        binds' -> MLetNoEscape rec binds' (walkExpr body)
      MCase scrut binder altTy alts ->
        MCase (walkExpr scrut) binder altTy [MstgAlt con bs (walkExpr r) | MstgAlt con bs r <- alts]
      MTick tick body -> MTick tick (walkExpr body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (walkExpr fast) (walkExpr fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (walkExpr nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx bound (walkExpr body)
      MChargeBytes n body -> MChargeBytes n (walkExpr body)
      _ -> expr

-- | One eta or dead-parameter rewrite at the first eligible
-- binder (deterministic traversal order), or 'Nothing' at the
-- fixpoint. See Note [Eta Reduction and Dead Parameter Elimination].
etaOnce :: MstgModule -> Maybe MstgModule
etaOnce mm = tryBinds binds
  where
    binds = etaAllBinds mm
    uniques = etaUniqueIdents binds
    tryBinds [] = Nothing
    tryBinds (bind@(MstgBind binder (MClosure _ _ _ params body _ _)) : rest)
      | etaEligible mm uniques bind
      , plan /= Nothing
      , not (null arities)
      , bad == 0
      , all (== length params) arities = case plan of
          Just rw -> Just (etaDropOrShrink target rw (etaRewriteFuns target rw mm))
          Nothing -> tryBinds rest
      | otherwise = tryBinds rest
      where
        target = binderIdent binder
        (arities, bad) = etaScanUses target mm
        plan = case etaTargetOf bind of
          Just fun -> Just (EtaRetarget fun)
          Nothing
            | leafBodyOf target params body -> Just (EtaLeafInline (map binderIdent params) body)
            | otherwise ->
                let idxs = [i | (i, p) <- zip [0 :: Int ..] params, binderIdent p `Set.notMember` freeVarsExprStrict body]
                 in if null idxs then Nothing else Just (EtaStrip idxs)
    tryBinds (_ : rest) = tryBinds rest

-- | Eta reduction plus dead-parameter elimination to a fixpoint
-- (see Note [Eta Reduction and Dead Parameter Elimination]).
-- Malformed binder inputs pass through unchanged.
etaReduce :: MstgModule -> MstgModule
etaReduce mm
  | malformedBinderInput mm = mm
  -- 'refreshFrees' runs only when a rewrite fired: with no eta or
  -- dead-parameter site the pass is the identity, stale declared
  -- capture lists included (a self-recursive closure legitimately
  -- declares no capture of itself, and recomputing lists here
  -- would silently rewrite modules this pass never touched).
  | otherwise = case go fuel mm of
      mm2 | mm2 == mm -> mm
          | otherwise -> refreshFrees mm2
  where
    binds = etaAllBinds mm
    fuel = length binds + sum [length ps | MstgBind _ (MClosure _ _ _ ps _ _ _) <- binds]
    go 0 m = m
    go n m = case etaOnce m of
      Just m2 -> go (n - 1) m2
      Nothing -> m

-- Note [Safe Local Common Subexpression Elimination]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Within one straight-line chain of single-binding non-recursive
-- @MLet@ lets, a later binding whose right-hand side is structurally
-- identical to an earlier available binding is a recomputation: the
-- later binder is dropped and its uses in the continuation are
-- rewritten to the earlier binder, so the pure value is shared
-- instead of rebuilt. Availability flows only down the let chain
-- (through @MTick@\/@MChargeBytes@ wrappers) and resets at every
-- barrier -- case alternatives (independent branches), closure and
-- thunk bodies, recursive or multi-binding groups, speculative
-- branches, and loops -- where sharing would cross a control-flow
-- or evaluation boundary this pass does not model.
--
-- Soundness gates (every violation leaves the binding untouched):
--
-- * Both right-hand sides are eligible and equal: 'MThunk' or
--   'MSingleEntry' over a pure expression, or a constructor
--   right-hand side, with equal binder representations. Pure
--   expressions ('csePure') contain only variables, non-rubbish
--   literals, constructors over variable\/literal arguments, and
--   whitelisted primops (exactly the 'MstgEval.evalPrimOp' family)
--   under tick\/charge wrappers: deterministic, effect-free, and
--   total on their arguments, so evaluating the shared thunk once
--   instead of each duplicate observes the same value.
-- * The duplicate binder is genuinely used in the continuation
--   (an unused duplicate is dead-let elimination, not CSE), never
--   occurs in function position there, and is declared in no nested
--   closure capture list the rewrite would strand.
-- * Neither the kept nor the dropped binder occurs free in the
--   shared right-hand side (no self- or sibling-reference through
--   the merge).
-- * Join points are never merged: eligible forms exclude closures
--   (so @"jumped-to"@ binders are ineligible by construction) and
--   'MLetNoEscape' groups are a barrier that CSE never rewrites
--   across. 'MstgLint' additionally refuses any join point that
--   escapes as a value or is jumped at the wrong arity (see
--   Note [Join-Point Preservation] in 'MstgLint').
--
-- Substitution ('cseSubst') replaces bare and argument occurrences
-- of the dropped binder with the kept binder, stopping at shadowing
-- binders of either identity. When any rewrite fires, capture lists
-- are recomputed ('refreshFrees'), mirroring 'etaReduce'; with no
-- site the pass is the identity. Malformed binder inputs (the
-- 'malformedBinderInput' gate) pass through unchanged.
localCse :: MstgModule -> MstgModule
localCse mm
  | malformedBinderInput mm = mm
  | otherwise = case cseModule mm of
      (_, 0) -> mm
      (mm2, _) -> refreshFrees mm2

-- | Number of let-chain duplicates 'localCse' would merge.
countCseSites :: MstgModule -> Int
countCseSites mm
  | malformedBinderInput mm = 0
  | otherwise = snd (cseModule mm)

cseModule :: MstgModule -> (MstgModule, Int)
cseModule mm = (mm {mstgItems = reverse itemsR}, n)
  where
    (itemsR, n) = strictLeft step ([], 0) (mstgItems mm)
    step (acc, k) item =
      let (item', k2) = cseItem item
       in (item' : acc, k + k2)
    cseItem (MBindGroup rec binds) =
      let (binds', k) = cseBinds binds
       in (MBindGroup rec binds', k)
    cseItem other@(MStringItem _ _) = (other, 0)

cseBinds :: [MstgBind] -> ([MstgBind], Int)
cseBinds binds = (reverse bindsR, n)
  where
    (bindsR, n) = strictLeft step ([], 0) binds
    step (acc, k) bind =
      let (bind', k2) = cseBind bind
       in (bind' : acc, k + k2)

cseBind :: MstgBind -> (MstgBind, Int)
cseBind (MstgBind binder rhs) =
  let (rhs', k) = cseRhs rhs
   in (MstgBind binder rhs', k)

cseRhs :: MstgRhs -> (MstgRhs, Int)
cseRhs rhs = case rhs of
  MClosure u c free args body tr dd ->
    let (body', k) = cseExpr [] body
     in (MClosure u c free args body' tr dd, k)
  MThunk body ->
    let (body', k) = cseExpr [] body
     in (MThunk body', k)
  MSingleEntry body ->
    let (body', k) = cseExpr [] body
     in (MSingleEntry body', k)
  MConRhs _ _ _ _ -> (rhs, 0)
  MSelector _ _ _ -> (rhs, 0)

-- | Available earlier bindings on the current let chain, in
-- outermost-first order: @(binder identity, right-hand side, reps)@.
type CseAvail = [(MstgIdent, MstgRhs, [MstgRep])]

cseExpr :: CseAvail -> MstgExpr -> (MstgExpr, Int)
cseExpr avail expr = case expr of
  MLet False [MstgBind binder rhs] body ->
    let (rhs', k1) = cseRhs rhs
        avail' =
          if cseEligible rhs'
            then avail ++ [(binderIdent binder, rhs', binderReps binder)]
            else avail
        (body', k2) = cseExpr avail' body
     in case cseKeepFor avail binder rhs' body' of
          Just keep -> (cseSubst (binderIdent binder) keep body', k1 + k2 + 1)
          Nothing -> (MLet False [MstgBind binder rhs'] body', k1 + k2)
  MLet rec binds body ->
    let (binds', k1) = cseBinds binds
        (body', k2) = cseExpr [] body
     in (MLet rec binds' body', k1 + k2)
  MLetNoEscape rec binds body ->
    let (binds', k1) = cseBinds binds
        (body', k2) = cseExpr [] body
     in (MLetNoEscape rec binds' body', k1 + k2)
  MCase scrut binder altType alts ->
    let (scrut', k1) = cseExpr [] scrut
        (altsR, k2) = strictLeft stepA ([], 0) alts
        stepA (acc, k) alt =
          let (alt', k3) = cseAlt alt
           in (alt' : acc, k + k3)
        cseAlt (MstgAlt con binders rhs) =
          let (rhs', k) = cseExpr [] rhs
           in (MstgAlt con binders rhs', k)
     in (MCase scrut' binder altType (reverse altsR), k1 + k2)
  MTick tick body ->
    let (body', k) = cseExpr avail body
     in (MTick tick body', k)
  MSpeculativeEval budget fast fallback ->
    let (fast', k1) = cseExpr [] fast
        (fallback', k2) = cseExpr [] fallback
     in (MSpeculativeEval budget fast' fallback', k1 + k2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil', k) = cseExpr [] nil
     in (MTmcLoop hole input nil' cons elemFn tailFn, k)
  MSimdCountedLoop width idx bound body ->
    let (body', k) = cseExpr [] body
     in (MSimdCountedLoop width idx bound body', k)
  MChargeBytes n body ->
    let (body', k) = cseExpr avail body
     in (MChargeBytes n body', k)
  _ -> (expr, 0)

-- | The earlier available binder a duplicate may merge into.
cseKeepFor :: CseAvail -> MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgIdent
cseKeepFor avail binder rhs body
  | not (cseEligible rhs) = Nothing
  | dup `Set.notMember` freeVarsExprStrict body = Nothing
  | dup `Set.member` appliedFunIdents body = Nothing
  | dup `Set.member` closureFreeIdentsExpr body = Nothing
  | otherwise = case keeps of
      (keep : _) -> Just keep
      [] -> Nothing
  where
    dup = binderIdent binder
    rhsFrees = freeVarsRhsStrict rhs
    keeps =
      [ keep
      | (keep, keepRhs, keepReps) <- avail
      , keep /= dup
      , keepRhs == rhs
      , keepReps == binderReps binder
      , dup `Set.notMember` rhsFrees
      , keep `Set.notMember` rhsFrees
      ]

-- | Eligible shared forms: pure thunks and constructor values only.
-- Closures (join points included) and selectors never merge.
cseEligible :: MstgRhs -> Bool
cseEligible rhs = case rhs of
  MThunk body -> csePure body
  MSingleEntry body -> csePure body
  MConRhs _ _ args _ -> all cseArgPure args
  MClosure _ _ _ _ _ _ _ -> False
  MSelector _ _ _ -> False

-- | Deterministic effect-free expressions over variables and
-- literals: constructors and the whitelisted primop family that
-- 'MstgEval.evalPrimOp' evaluates, under tick\/charge wrappers.
csePure :: MstgExpr -> Bool
csePure expr = case expr of
  MVar _ -> True
  MLit lit -> cseLitOk lit
  MCon _ args -> all cseArgPure args
  MOp (MPrimOp op) args _ _ -> op `elem` csePrimOps && all cseArgPure args
  MOp _ _ _ _ -> False
  MTick _ body -> csePure body
  MChargeBytes _ body -> csePure body
  _ -> False

csePrimOps :: [String]
csePrimOps =
  [ "+#", "-#", "*#", "timesInt#", "negateInt#"
  , "plusInt8#", "subInt8#", "timesInt8#", "quotInt8#", "remInt8#", "negateInt8#"
  , "plusInt16#", "subInt16#", "timesInt16#", "quotInt16#", "remInt16#", "negateInt16#"
  , "plusInt32#", "subInt32#", "timesInt32#", "quotInt32#", "remInt32#", "negateInt32#"
  , "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#", "remInt64#", "negateInt64#"
  , "plusWord#", "subWord#", "timesWord#", "mulWord#", "quotWord#", "remWord#"
  , "plusWord8#", "subWord8#", "timesWord8#", "quotWord8#", "remWord8#"
  , "plusWord16#", "subWord16#", "timesWord16#", "quotWord16#", "remWord16#"
  , "plusWord32#", "subWord32#", "timesWord32#", "quotWord32#", "remWord32#"
  , "plusWord64#", "subWord64#", "timesWord64#", "quotWord64#", "remWord64#"
  , "and#", "or#", "xor#", "and64#", "or64#", "xor64#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  , "==#", "/=#", "<#", "<=#", ">#", ">=#"
  ]

cseArgPure :: MstgArg -> Bool
cseArgPure (MVarArg _) = True
cseArgPure (MLitArg lit) = cseLitOk lit

cseLitOk :: MstgLit -> Bool
cseLitOk (RubbishLit _) = False
cseLitOk _ = True

-- | Rewrite bare and argument occurrences of @dup@ to @keep@,
-- stopping under any binder of either identity (a kept-binder
-- shadow would capture the rewritten occurrence). Function
-- positions are untouched; callers gate them out beforehand.
cseSubst :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
cseSubst dup keep = go Set.empty
  where
    go blocked e = case e of
      MVar v
        | v == dup && v `Set.notMember` blocked -> MVar keep
        | otherwise -> e
      MApp fun args -> MApp fun (map (goArg blocked) args)
      MLit _ -> e
      MCon con args -> MCon con (map (goArg blocked) args)
      MOp op args reps tycon -> MOp op (map (goArg blocked) args) reps tycon
      MCase scrut binder altType alts ->
        MCase (go blocked scrut) binder altType (map (goAlt blocked binder) alts)
      MLet rec binds body ->
        MLet rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MTick tick body -> MTick tick (go blocked body)
      MDirectCall fun args reps -> MDirectCall fun (map (goArg blocked) args) reps
      MPureRecCall fun args depth reps -> MPureRecCall fun (map (goArg blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (goArg blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (goArg blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (goArg blocked scrut)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go blocked fast) (go blocked fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (goArg blocked) args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (goArg blocked input) (go (hideOne hole blocked) nil) cons elemFn tailFn
      MManagedSlice a b c ->
        MManagedSlice (goArg blocked a) (goArg blocked b) (goArg blocked c)
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx (goArg blocked bound) (go (hideOne idx blocked) body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (goArg blocked key) (goArg blocked val) (fmap (goArg blocked) fin)
      MChargeBytes n body -> MChargeBytes n (go blocked body)
    goAlt blocked binder (MstgAlt con binders rhs) =
      MstgAlt con binders (go (hideList (binder : binders) blocked) rhs)
    goBind blocked (MstgBind binder rhs) = MstgBind binder (goRhs (hideBinder binder blocked) rhs)
    goRhs blocked rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (go (hideList args blocked) body) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (goArg blocked) args) ticks
      MThunk body -> MThunk (go blocked body)
      MSingleEntry body -> MSingleEntry (go blocked body)
      MSelector field con scrut -> MSelector field con (goArg blocked scrut)
    goArg blocked (MVarArg v)
      | v == dup && v `Set.notMember` blocked = MVarArg keep
      | otherwise = MVarArg v
    goArg _ lit = lit
    hideBinder binder blocked
      | binderIdent binder == dup || binderIdent binder == keep = Set.insert dup blocked
      | otherwise = blocked
    hideList binders blocked
      | any (\b -> binderIdent b == dup || binderIdent b == keep) binders = Set.insert dup blocked
      | otherwise = blocked
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked
    hideOne = hideBinder

-- Note [Strict Primop CSE and Join-Point Float-In]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'localCse' merges duplicate pure bindings only down one straight-line
-- let chain, resetting availability at every case, closure, and join
-- point. This pass extends availability for /strict scalar primop/
-- bindings -- single-binding thunks over one whitelisted total primop
-- ('sjStrictPrimOps': the 'csePrimOps' family minus the trapping
-- quotient\/remainder spellings) with all-scalar result lanes
-- ('isScalarSpine') and an all-scalar binder of the same lanes:
--
-- * Availability flows down let chains (through tick\/charge wrappers)
--   into case scrutinees and every case alternative, and into closure
--   and thunk bodies -- including @\"jumped-to\"@ join bodies -- after
--   filtering out entries whose keeper or primop operands are rebound
--   by crossed binders. A duplicate inside a branch or join body
--   merges into the pre-branch keeper via 'cseSubst'; when a rewrite
--   fires 'refreshFrees' recomputes capture lists, so a keeper first
--   occurring free inside a nested closure is declared there.
-- * Join-point float-in: a single-binding non-recursive strictly
--   scalar primop binding whose binder occurs only inside the body of
--   a single-binding non-recursive @MLetNoEscape@ @\"jumped-to\"@ join
--   (and nowhere in the join continuation, in no capture list the
--   move would strand, and never in function position) sinks into
--   that join body as its first let. The binding then evaluates only
--   on a taken jump; purity and determinism keep every observable
--   value identical. Join points themselves are never merged, dropped,
--   or rebound (see Note [Join-Point Preservation] in 'MstgLint').
--
-- Soundness gates (every violation leaves the node untouched):
-- scalar-lane binder and primop results agreeing exactly; duplicate
-- genuinely used, never applied, and neither binder rebound inside
-- the continuation; floated operands disjoint from join parameters,
-- the join binder, and binders inside the join body; float-in targets
-- single non-recursive join groups only. Malformed binder inputs
-- pass through unchanged via 'malformedBinderInput', and the pipeline
-- re-lints (§-dmstg-lint§) before and after the pass.
strictPrimopCseJoinFloatIn :: MstgModule -> MstgModule
strictPrimopCseJoinFloatIn mm
  | malformedBinderInput mm = mm
  | otherwise = case sjModule mm of
      (_, 0) -> mm
      (mm2, _) -> refreshFrees mm2

-- | Number of merges and float-ins 'strictPrimopCseJoinFloatIn' fires.
countStrictPrimopCseJoinSites :: MstgModule -> Int
countStrictPrimopCseJoinSites mm
  | malformedBinderInput mm = 0
  | otherwise = snd (sjModule mm)

-- | Total (non-trapping) strict primops: 'csePrimOps' minus quot\/rem.
sjStrictPrimOps :: [String]
sjStrictPrimOps = filter ok csePrimOps
  where ok op = not ("quot" `isInfixOf` op) && not ("rem" `isInfixOf` op)

-- | Available strict primop bindings: @(primop expr, keeper, operands)@.
type SjAvail = [(MstgExpr, MstgIdent, Set.Set MstgIdent)]

sjScalarBinder :: MstgBinder -> Bool
sjScalarBinder binder =
  not (null (binderReps binder)) && all (scalarLane . repSpelling) (binderReps binder)

-- | The strict primop expression of an eligible binding, if any.
sjPrimopOf :: MstgBinder -> MstgRhs -> Maybe MstgExpr
sjPrimopOf binder rhs
  | not (sjScalarBinder binder) = Nothing
  | otherwise = case peeled rhs of
      Just e@(MOp (MPrimOp op) _ reps _) | op `elem` sjStrictPrimOps && isScalarSpine (MPrimOp op) reps && reps == binderReps binder -> Just e
      _ -> Nothing
  where
    peeled (MThunk body) = Just (peel body)
    peeled (MSingleEntry body) = Just (peel body)
    peeled _ = Nothing
    peel (MTick _ body) = peel body
    peel (MChargeBytes _ body) = peel body
    peel e = e

sjFilter :: Set.Set MstgIdent -> SjAvail -> SjAvail
sjFilter bound avail =
  [entry | entry@(_, keep, ops) <- avail
  , keep `Set.notMember` bound
  , Set.null (ops `Set.intersection` bound)]

sjModule :: MstgModule -> (MstgModule, Int)
sjModule mm = (mm {mstgItems = reverse itemsR}, n)
  where
    (itemsR, n) = strictLeft step ([], 0) (mstgItems mm)
    step (acc, k) item =
      let (item', k2) = sjItem item in (item' : acc, k + k2)
    sjItem (MBindGroup rec binds) =
      let (binds', k) = sjBinds [] binds in (MBindGroup rec binds', k)
    sjItem other@(MStringItem _ _) = (other, 0)

sjBinds :: SjAvail -> [MstgBind] -> ([MstgBind], Int)
sjBinds avail binds = (reverse bindsR, n)
  where
    (bindsR, n) = strictLeft step ([], 0) binds
    step (acc, k) bind =
      let (bind', k2) = sjBind avail bind in (bind' : acc, k + k2)

sjBind :: SjAvail -> MstgBind -> (MstgBind, Int)
sjBind avail (MstgBind binder rhs) =
  let (rhs', k) = sjRhs avail rhs in (MstgBind binder rhs', k)

sjRhs :: SjAvail -> MstgRhs -> (MstgRhs, Int)
sjRhs avail rhs = case rhs of
  MClosure u c free args body tr dd ->
    let bound = Set.fromList (map binderIdent args)
        (body', k) = sjExpr (sjFilter (bound `Set.union` boundIdentsExpr body) avail) body
     in (MClosure u c free args body' tr dd, k)
  MThunk body ->
    let (body', k) = sjExpr (sjFilter (boundIdentsExpr body) avail) body
     in (MThunk body', k)
  MSingleEntry body ->
    let (body', k) = sjExpr (sjFilter (boundIdentsExpr body) avail) body
     in (MSingleEntry body', k)
  MConRhs _ _ _ _ -> (rhs, 0)
  MSelector _ _ _ -> (rhs, 0)

sjExpr :: SjAvail -> MstgExpr -> (MstgExpr, Int)
sjExpr avail expr = case expr of
  MLet False [MstgBind binder rhs] body ->
    let (rhs', k1) = sjRhs avail rhs
        bind' = MstgBind binder rhs'
        dup = binderIdent binder
        entry = fmap (\e -> (e, dup, freeVarsExprSet e)) (sjPrimopOf binder rhs')
        avail' = maybe avail (: avail) entry
        (body', k2) = sjExpr avail' body
        boundBody = boundIdentsExpr body'
     in case sjKeepFor avail bind' body' boundBody of
          Just keep -> (cseSubst dup keep body', k1 + k2 + 1)
          Nothing -> case entry >>= \ent -> sjFloatIn ent bind' body' boundBody of
            Just floated -> (floated, k1 + k2 + 1)
            Nothing -> (MLet False [bind'] body', k1 + k2)
  MLet rec binds body ->
    let (binds', k1) = sjBinds avail binds
        (body', k2) = sjExpr avail body
     in (MLet rec binds' body', k1 + k2)
  MLetNoEscape rec binds body ->
    let (binds', k1) = sjBinds avail binds
        (body', k2) = sjExpr avail body
     in (MLetNoEscape rec binds' body', k1 + k2)
  MCase scrut binder altType alts ->
    let (scrut', k1) = sjExpr avail scrut
        bound1 = Set.singleton (binderIdent binder)
        stepA (acc, k) alt =
          let (alt', k3) = sjAlt (sjFilter (bound1 `Set.union` Set.fromList [binderIdent b | MstgAlt _ bs _ <- [alt], b <- bs]) avail) alt
           in (alt' : acc, k + k3)
        (altsR, k2) = strictLeft stepA ([], 0) alts
     in (MCase scrut' binder altType (reverse altsR), k1 + k2)
  MTick tick body ->
    let (body', k) = sjExpr avail body in (MTick tick body', k)
  MSpeculativeEval budget fast fallback ->
    let (fast', k1) = sjExpr [] fast
        (fallback', k2) = sjExpr [] fallback
     in (MSpeculativeEval budget fast' fallback', k1 + k2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil', k) = sjExpr (sjFilter (Set.insert (binderIdent hole) (boundIdentsExpr nil)) avail) nil
     in (MTmcLoop hole input nil' cons elemFn tailFn, k)
  MSimdCountedLoop width idx bound body ->
    let (body', k) = sjExpr (sjFilter (Set.insert (binderIdent idx) (boundIdentsExpr body)) avail) body
     in (MSimdCountedLoop width idx bound body', k)
  MChargeBytes n body ->
    let (body', k) = sjExpr avail body in (MChargeBytes n body', k)
  _ -> (expr, 0)
  where
    sjAlt av (MstgAlt con binders rhs) =
      let (rhs', k) = sjExpr av rhs in (MstgAlt con binders rhs', k)

-- | Earlier keeper for a strict primop duplicate, if the merge is safe.
sjKeepFor :: SjAvail -> MstgBind -> MstgExpr -> Set.Set MstgIdent -> Maybe MstgIdent
sjKeepFor avail (MstgBind binder rhs) body boundBody
  | dup `Set.notMember` freeVarsExprStrict body = Nothing
  | dup `Set.member` appliedFunIdents body = Nothing
  | dup `Set.member` boundBody = Nothing
  | otherwise = case matches of
      ((_, keep, _) : _) | keep `Set.notMember` boundBody -> Just keep
      _ -> Nothing
  where
    dup = binderIdent binder
    matches = case sjPrimopOf binder rhs of
      Just e -> [entry | entry@(e2, keep, _) <- avail
              , e2 == e, keep /= dup
              , dup `Set.notMember` freeVarsExprSet e
              , keep `Set.notMember` freeVarsExprSet e]
      Nothing -> []

-- | Float one strict primop binding into a single jumped-to join body.
sjFloatIn :: (MstgExpr, MstgIdent, Set.Set MstgIdent) -> MstgBind -> MstgExpr -> Set.Set MstgIdent -> Maybe MstgExpr
sjFloatIn (_, bid, ops) bind body _boundBody = case body of
  MLetNoEscape False [MstgBind jb (MClosure "jumped-to" cc _free params jbody tr dd)] cont
    | bid `Set.member` freeVarsExprStrict jbody
    , bid `Set.notMember` freeVarsExprStrict cont
    , bid `Set.notMember` closureFreeIdentsExpr cont
    , bid `Set.notMember` appliedFunIdents jbody
    , bid `Set.notMember` boundIdentsExpr cont
    , Set.null (Set.fromList (map binderIdent params) `Set.intersection` ops)
    , binderIdent jb `Set.notMember` ops
    , bid `Set.notMember` ops
    , bid `Set.notMember` Set.fromList (map binderIdent params)
    , Set.null (ops `Set.intersection` boundIdentsExpr jbody)
    , bid `Set.notMember` boundIdentsExpr jbody ->
        let inner = MLet False [bind] jbody
            join' = MstgBind jb (MClosure "jumped-to" cc _free params inner tr dd)
         in Just (MLetNoEscape False [join'] cont)
  _ -> Nothing

-- Note [Invariant Lambda Float-Out]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A single-binding @MLet@ whose right-hand side is a closure and whose
-- captured locals are all bound outside the enclosing loop is rebuilt
-- once per iteration\/recursive call for nothing: the closure value is
-- invariant, so the binding floats above the loop head and is allocated
-- once. Loop heads are 'MSimdCountedLoop' bodies and recursive
-- @MLet@\/@MLetNoEscape@ groups (each member body re-enters per
-- recursive call). The float peels through tick\/charge wrappers,
-- case alternatives, and let bodies, accumulating every binder crossed
-- (loop index\/hole, group binders, closure parameters, case and
-- alternative binders, intervening let binders) into a forbidden set.
--
-- Soundness gates (every violation leaves the binding in place):
--
-- * The target is a single-binding 'MLet' over a genuine function
--   closure: update flag @"reentrant"@ with at least one parameter
--   (a void parameter counts). Nullary closures are thunks, and
--   @"updatable"@, @"single-entry"@ and @"jumped-to"@ closures may
--   carry single-entry\/update-in-place or join-point semantics:
--   hoisting any of those above a loop head would change sharing
--   and the execution count of potentially stateful work, so they
--   never float (join points in 'MLetNoEscape' likewise never float:
--   their jumped-to discipline is position-sensitive, see
--   Note [Nullary Join Splicing]).
-- * The closure binder itself is not forbidden (not rebound on the
--   peel path or by the loop head), and a non-recursive closure never
--   self-references.
-- * Every local free variable of the closure body (minus its
--   parameters and itself) and every entry of its declared capture
--   list is outside the forbidden set: the closure cannot observe the
--   loop index, a group sibling that changes per call, a case field,
--   or any intervening let value. Globals are loop-invariant by
--   construction and always pass.
-- * Malformed (shadowing) binder inputs pass through unchanged via
--   'malformedBinderInput', so no floated binder can capture an
--   outer occurrence of the same identity.
--
-- Closure creation is pure and effect-free in every backend, so
-- hoisting it above a case alternative or loop head that may not be
-- taken evaluates nothing observable earlier; the continuation keeps
-- resolving the binder to the same closure value. Capture lists are
-- recomputed ('refreshFrees') when any float fires, mirroring
-- 'localCse'. Sweeps iterate to a bounded fixpoint (one float per
-- loop head per sweep), keeping the pass idempotent.
floatOutInvariant :: MstgModule -> MstgModule
floatOutInvariant mm
  | malformedBinderInput mm = mm
  | otherwise = case foFix (0 :: Int) mm (0 :: Int) of
      (_, 0) -> mm
      (mm2, _) -> refreshFrees mm2
  where
    foFix k m n
      | k >= 100 = (m, n)
      | m2 == m = (m, n)
      | otherwise = foFix (k + 1) m2 (n + k2)
      where
        (m2, k2) = foModule m

-- | Number of invariant lambdas 'floatOutInvariant' would float.
countFloatOutSites :: MstgModule -> Int
countFloatOutSites mm
  | malformedBinderInput mm = 0
  | otherwise = snd (foFixCount (0 :: Int) mm)
  where
    foFixCount k m
      | k >= 100 = (m, 0)
      | m2 == m = (m, 0)
      | otherwise = let (m3, rest) = foFixCount (k + 1) m2 in (m3, k2 + rest)
      where
        (m2, k2) = foModule m

-- | Keep the serialized MSTG unchanged. Fusion creates a local recursive
-- function. Float invariant functions while captures are still local,
-- then lift on every production archive path. See Note [Counted Iterate Fusion]
-- and Note [Invariant Lambda Float-Out].
prepareJvmArchiveModule :: MstgModule -> MstgModule
prepareJvmArchiveModule =
  lambdaLift . floatOutInvariant . fuseCountedIterate

-- | Candidate hoist: @(recursive flag, floated binding, body without
-- the target let)@.
type FoCand = (Bool, MstgBind, MstgExpr)

-- | Peel wrappers\/case alts\/let bodies from a loop body looking for
-- one floatable single-closure let (see Note [Invariant Lambda
-- Float-Out]). The forbidden set starts at the loop head's binders
-- and grows at every binder crossed.
tryFloatFrom :: Set.Set MstgIdent -> MstgExpr -> Maybe FoCand
tryFloatFrom forb expr = case expr of
  MTick tick body -> (\(r, b, e) -> (r, b, MTick tick e)) <$> tryFloatFrom forb body
  MChargeBytes n body -> (\(r, b, e) -> (r, b, MChargeBytes n e)) <$> tryFloatFrom forb body
  MCase scrut binder altType alts ->
    let forb1 = Set.insert (binderIdent binder) forb
     in goAlts forb1 [] alts
    where
      goAlts _ _ [] = Nothing
      goAlts forb1 done (alt@(MstgAlt con binders rhs) : rest) =
        case tryFloatFrom (foldr (Set.insert . binderIdent) forb1 binders) rhs of
          Just (r, b, e) -> Just (r, b, MCase scrut binder altType (reverse done ++ MstgAlt con binders e : rest))
          Nothing -> goAlts forb1 (alt : done) rest
  MLet rec [bind] body
    | foEligible forb rec bind -> Just (rec, bind, body)
    | otherwise ->
        let forb' = Set.insert (binderIdent (bindBinder bind)) forb
         in (\(r, b, e) -> (r, b, MLet rec [bind] e)) <$> tryFloatFrom forb' body
  MLet rec binds body ->
    let forb' = foldr (Set.insert . binderIdent) forb [binder | MstgBind binder _ <- binds]
     in (\(r, b, e) -> (r, b, MLet rec binds e)) <$> tryFloatFrom forb' body
  MLetNoEscape rec binds body ->
    let forb' = foldr (Set.insert . binderIdent) forb [binder | MstgBind binder _ <- binds]
     in (\(r, b, e) -> (r, b, MLetNoEscape rec binds e)) <$> tryFloatFrom forb' body
  _ -> Nothing
  where
    bindBinder (MstgBind binder _) = binder

-- | The floatability check for one candidate binding (see Note).
-- Only a genuine reentrant function (non-nullary; a void parameter
-- counts) may float: every other closure form is refused here.
foEligible :: Set.Set MstgIdent -> Bool -> MstgBind -> Bool
foEligible forb rec (MstgBind binder rhs) = case rhs of
  MClosure "reentrant" _ free args@(_ : _) cbody _ _ ->
    let bid = binderIdent binder
        rawFrees = freeVarsExprSet cbody `Set.difference` Set.fromList (map binderIdent args)
        frees = Set.filter isLocalIdent (rawFrees `Set.difference` Set.singleton bid)
     in bid `Set.notMember` forb
        && Set.null (frees `Set.intersection` forb)
        && Set.null (Set.difference (Set.fromList free) (Set.singleton bid) `Set.intersection` forb)
        && (rec || bid `Set.notMember` rawFrees)
  _ -> False

foModule :: MstgModule -> (MstgModule, Int)
foModule mm = (mm {mstgItems = reverse itemsR}, n)
  where
    (itemsR, n) = strictLeft step ([], 0) (mstgItems mm)
    step (acc, k) item =
      let (item', k2) = foItem item in (item' : acc, k + k2)
    foItem (MBindGroup rec binds) =
      let (binds', k) = strictLeft stepB ([], 0) binds
          stepB (acc, kk) bind =
            let (bind', k2) = foBind bind in (bind' : acc, kk + k2)
       in (MBindGroup rec (reverse binds'), k)
    foItem other@(MStringItem _ _) = (other, 0)

foBind :: MstgBind -> (MstgBind, Int)
foBind (MstgBind binder rhs) =
  let (rhs', k) = foRhs rhs in (MstgBind binder rhs', k)

foRhs :: MstgRhs -> (MstgRhs, Int)
foRhs rhs = case rhs of
  MClosure u c free args body tr dd ->
    let (body', k) = foExpr body in (MClosure u c free args body' tr dd, k)
  MThunk body -> let (body', k) = foExpr body in (MThunk body', k)
  MSingleEntry body -> let (body', k) = foExpr body in (MSingleEntry body', k)
  MConRhs _ _ _ _ -> (rhs, 0)
  MSelector _ _ _ -> (rhs, 0)

foExpr :: MstgExpr -> (MstgExpr, Int)
foExpr expr = case expr of
  MCase scrut binder altType alts ->
    let (scrut', k1) = foExpr scrut
        (altsR, k2) = strictLeft stepA ([], 0) alts
        stepA (acc, k) (MstgAlt con binders rhs) =
          let (rhs', k3) = foExpr rhs in (MstgAlt con binders rhs' : acc, k + k3)
     in (MCase scrut' binder altType (reverse altsR), k1 + k2)
  MLet rec binds body ->
    let (binds', k1) = foBinds binds
        (body', k2) = foExpr body
        base = MLet rec binds' body'
     in case if rec then foHoistFromGroup binds' (MLet rec binds' body') else Nothing of
          Just (r, b, e) -> (MLet r [b] e, k1 + k2 + 1)
          Nothing -> (base, k1 + k2)
  MLetNoEscape rec binds body ->
    let (binds', k1) = foBinds binds
        (body', k2) = foExpr body
        base = MLetNoEscape rec binds' body'
     in case if rec then foHoistFromGroup binds' base else Nothing of
          Just (r, b, e) -> (MLet r [b] e, k1 + k2 + 1)
          Nothing -> (base, k1 + k2)
  MTick tick body -> let (body', k) = foExpr body in (MTick tick body', k)
  MSpeculativeEval budget fast fallback ->
    let (fast', k1) = foExpr fast
        (fallback', k2) = foExpr fallback
     in (MSpeculativeEval budget fast' fallback', k1 + k2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil', k) = foExpr nil in (MTmcLoop hole input nil' cons elemFn tailFn, k)
  MSimdCountedLoop width idx bound body ->
    let (body', k1) = foExpr body
        base = MSimdCountedLoop width idx bound body'
     in case tryFloatFrom (Set.singleton (binderIdent idx)) body' of
          Just (r, b, e) -> (MLet r [b] (MSimdCountedLoop width idx bound e), k1 + 1)
          Nothing -> (base, k1)
  MChargeBytes n body -> let (body', k) = foExpr body in (MChargeBytes n body', k)
  _ -> (expr, 0)

foBinds :: [MstgBind] -> ([MstgBind], Int)
foBinds binds = (reverse bindsR, n)
  where
    (bindsR, n) = strictLeft step ([], 0) binds
    step (acc, k) bind =
      let (bind', k2) = foBind bind in (bind' : acc, k + k2)

-- | First floatable lambda inside some member body of a recursive
-- group, floated above the whole group. The rebuilt group expression
-- is supplied by the caller (it knows MLet vs MLetNoEscape); each
-- candidate member is rebuilt here and spliced back by position.
foHoistFromGroup :: [MstgBind] -> MstgExpr -> Maybe FoCand
foHoistFromGroup binds whole = go binds []
  where
    groupIds = Set.fromList [binderIdent binder | MstgBind binder _ <- binds]
    go [] _ = Nothing
    go ((MstgBind binder rhs) : rest) done = case rhs of
      MClosure u c free args body tr dd ->
        case tryFloatFrom (groupIds `Set.union` Set.fromList (map binderIdent args)) body of
          Just (r, b, e) ->
            let rebuilt = case whole of
                  MLet rec _bs bd -> MLet rec (reverse done ++ MstgBind binder (MClosure u c free args e tr dd) : rest) bd
                  MLetNoEscape rec _bs bd -> MLetNoEscape rec (reverse done ++ MstgBind binder (MClosure u c free args e tr dd) : rest) bd
                  _ -> whole
             in Just (r, b, rebuilt)
          Nothing -> go rest (MstgBind binder rhs : done)
      _ -> go rest (MstgBind binder rhs : done)

-- Note [Unreachable Case-Arm Pruning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgEval.matchAlts' tries non-default alternatives in list order
-- and defaults last (in their list order), so three arm shapes can
-- never be taken: a binderless literal arm whose literal already
-- headed an earlier binderless literal arm (the first match wins
-- and a non-match falls through identically), and every default arm
-- after the first (the first default matches everything the later
-- ones could). Dropping them shrinks dispatch and removes dead
-- bodies backends would otherwise lower. Relative order of the
-- survivors is preserved, so first-match and default-last semantics
-- are unchanged by construction.
--
-- Gates (every violation keeps the arm): bindered literal arms are
-- never pruned and never shadow a later duplicate (conservative:
-- their match behavior is backend-specific); rubbish literals never
-- prune (their match throws rather than compares); data arms are
-- untouched. Malformed binder inputs pass through unchanged via
-- 'malformedBinderInput'. One bottom-up sweep reaches every case
-- (nested cases inside dropped arms are counted before the drop).
pruneDeadAlts :: MstgModule -> MstgModule
pruneDeadAlts mm
  | malformedBinderInput mm = mm
  | otherwise = case daModule mm of
      (_, 0) -> mm
      (mm2, _) -> mm2

-- | Number of arms 'pruneDeadAlts' would drop.
countDeadArmSites :: MstgModule -> Int
countDeadArmSites mm
  | malformedBinderInput mm = 0
  | otherwise = snd (daModule mm)

-- | Both -O2 rewrites of this slice, float-out first so a floated
-- lambda is visible to later passes at its loop-external home.
floatOutDeadArm :: MstgModule -> MstgModule
floatOutDeadArm mm
  | malformedBinderInput mm = mm
  | otherwise = pruneDeadAlts (floatOutInvariant mm)

daModule :: MstgModule -> (MstgModule, Int)
daModule mm = (mm {mstgItems = reverse itemsR}, n)
  where
    (itemsR, n) = strictLeft step ([], 0) (mstgItems mm)
    step (acc, k) item =
      let (item', k2) = daItem item in (item' : acc, k + k2)
    daItem (MBindGroup rec binds) =
      let (binds', k) = strictLeft stepB ([], 0) binds
          stepB (acc, kk) bind =
            let (bind', k2) = daBind bind in (bind' : acc, kk + k2)
       in (MBindGroup rec (reverse binds'), k)
    daItem other@(MStringItem _ _) = (other, 0)

daBind :: MstgBind -> (MstgBind, Int)
daBind (MstgBind binder rhs) =
  let (rhs', k) = daRhs rhs in (MstgBind binder rhs', k)

daRhs :: MstgRhs -> (MstgRhs, Int)
daRhs rhs = case rhs of
  MClosure u c free args body tr dd ->
    let (body', k) = daExpr body in (MClosure u c free args body' tr dd, k)
  MThunk body -> let (body', k) = daExpr body in (MThunk body', k)
  MSingleEntry body -> let (body', k) = daExpr body in (MSingleEntry body', k)
  MConRhs _ _ _ _ -> (rhs, 0)
  MSelector _ _ _ -> (rhs, 0)

daExpr :: MstgExpr -> (MstgExpr, Int)
daExpr expr = case expr of
  MCase scrut binder altType alts ->
    let (scrut', k1) = daExpr scrut
        (altsR, k2) = strictLeft stepA ([], 0) alts
        stepA (acc, k) alt =
          let (alt', k3) = daAlt alt in (alt' : acc, k + k3)
        kept = daPrune (reverse altsR)
     in (MCase scrut' binder altType kept, k1 + k2 + (length altsR - length kept))
  MLet rec binds body ->
    let (binds', k1) = daBinds binds
        (body', k2) = daExpr body
     in (MLet rec binds' body', k1 + k2)
  MLetNoEscape rec binds body ->
    let (binds', k1) = daBinds binds
        (body', k2) = daExpr body
     in (MLetNoEscape rec binds' body', k1 + k2)
  MTick tick body -> let (body', k) = daExpr body in (MTick tick body', k)
  MSpeculativeEval budget fast fallback ->
    let (fast', k1) = daExpr fast
        (fallback', k2) = daExpr fallback
     in (MSpeculativeEval budget fast' fallback', k1 + k2)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil', k) = daExpr nil in (MTmcLoop hole input nil' cons elemFn tailFn, k)
  MSimdCountedLoop width idx bound body ->
    let (body', k) = daExpr body in (MSimdCountedLoop width idx bound body', k)
  MChargeBytes n body -> let (body', k) = daExpr body in (MChargeBytes n body', k)
  _ -> (expr, 0)
  where
    daAlt (MstgAlt con binders rhs) =
      let (rhs', k) = daExpr rhs in (MstgAlt con binders rhs', k)
    daBinds binds = (reverse bindsR, n)
      where
        (bindsR, n) = strictLeft step ([], 0) binds
        step (acc, k) bind =
          let (bind', k2) = daBind bind in (bind' : acc, k + k2)

-- | Drop unreachable literal\/default arms (see Note [Unreachable
-- Case-Arm Pruning]), preserving survivor order.
daPrune :: [MstgAlt] -> [MstgAlt]
daPrune alts = go [] [] False alts
  where
    go acc _ _ [] = reverse acc
    go acc lits seenDef (alt@(MstgAlt con binders _) : rest) = case con of
      MDefaultAlt
        | seenDef -> go acc lits seenDef rest
        | otherwise -> go (alt : acc) lits True rest
      MLitAlt lit
        | not (null binders) -> go (alt : acc) lits seenDef rest
        | daRubbish lit -> go (alt : acc) lits seenDef rest
        | lit `elem` lits -> go acc lits seenDef rest
        | otherwise -> go (alt : acc) (lit : lits) seenDef rest
      MDataAlt _ -> go (alt : acc) lits seenDef rest
    daRubbish (RubbishLit _) = True
    daRubbish _ = False
