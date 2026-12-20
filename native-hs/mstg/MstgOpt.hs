-- SPDX-License-Identifier: Apache-2.0
-- | Composable @Mstg2Mstg@ (@MstgModule -> MstgModule@) endomorphic
-- optimizer: @[MstgToDo]@ pass pipelines with an @installMstgToDos@
-- plugin hook and pre\/post-pass @-dmstg-lint@ verification.
--
-- Twelve semantics-preserving pass steps: @peephole@ (unboxed constant folding,
-- case-of-known-constructor, dead pure @Let@ elimination, eta reduction,
-- small leaf-wrapper inlining and dead-parameter elimination via
-- 'MstgOptGeneral.etaReduce' -- also
-- exposed standalone as @eta-reduce@),
-- @single-entry-selector@ ('AllocSingleEntry' promotion and
-- 'AllocSelector' shortening), @virtual-con@ (non-escaping local
-- allocations marked 'RegionVirtualCon' within the target field budget),
-- @lambda-lift@ (closed\/small-capture local closures, non-recursive
-- and directly self-recursive, hoisted to top-level workers with
-- explicit parameters), @contify@ (tail-called
-- local SCCs into 'MLetNoEscape' join points), @strict-fusion@
-- (single-use finite-producer\/strict-consumer deforestation,
-- accumulator sinking, case-of-known-value elimination, case-of-case
-- default floating, and strict constructor projection),
-- @strict-con-projection@ (the projection rule alone as a standalone
-- converged sweep), @tmc@ (right-recursive constructor builders
-- into destination-passing 'MTmcLoop'), @worker-tier@
-- (self-recursive scalar calls into 'PureRecCall', unboxed
-- constructors into 'UnboxedReturn', heap constructors tagged with
-- the target publication mode), @general-worker-tier@ (total
-- scalar\/multi-scalar-unboxed SCCs marked 'MDirectCall'), and
-- @strict-worker-wrapper@ (known scalar sites retargeted to
-- @f$worker@ siblings), @spec-constr@ (@-O2@ only via
-- 'defaultPipeline': loop-carried @Maybe@\/@Either@\/pair
-- constructors on recursive workers specialised into
-- @f$spec<Con><tag>@ siblings), @charge-coalesce@ (recomputed per-RHS
-- 'ChargeBytes' accounting), @strength-reduce@ (@-O2@ only via
-- 'defaultPipeline': power-of-two multiply\/divide\/remainder become
-- shifts\/masks where sign-safe; see Note [Power-of-Two Strength
-- Reduction] in 'MstgOptGeneral'), and @float-out-dead-arm@ (@-O2@
-- only via 'defaultPipeline': loop-invariant lambdas float above
-- loop heads and unreachable duplicate literal\/default case arms
-- are pruned; see Notes [Invariant Lambda Float-Out] and
-- [Unreachable Case-Arm Pruning] in 'MstgOptGeneral').
module MstgOpt
  ( MstgToDo (..)
  , MstgOptEnv (..)
  , defaultOptEnv
  , passName
  , installMstgToDos
  , runMstgPipeline
  , defaultPipeline
  , passPeephole
  , passLocalCse
  , passStrictPrimopCseJoinFloatIn
  , passEtaReduce
  , passSingleEntrySelector
  , passVirtualCon
  , passNullaryJoinInline
  , passLambdaLift
  , passContify
  , passStrictFusion
  , passStrictConProjection
  , passTmc
  , passWorkerTier
  , passGeneralWorkerTier
  , passStrictWorkerWrapper
  , passSpecConstr
  , passChargeCoalesce
  , passStrengthReduce
  , passFloatOutDeadArm
  , passArithReassoc
  , fvClosedErrors
  ) where

import Data.Bits ((.&.), (.|.), xor)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import MstgAst
import MstgLint (LintError (..), lintErrors, malformedBinderInput)
import MstgOptGeneral
  ( arithReassoc
  , contify
  , floatOutDeadArm
  , fvClosedErrors
  , etaReduce
  , generalWorkerTier
  , inlineNullaryJoins
  , lambdaLift
  , localCse
  , specConstr
  , strictPrimopCseJoinFloatIn
  , strengthReduceExpr
  , strictConProjectionElim
  , strictFusion
  , strictWorkerWrapper
  )

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- | Boundary cleanliness under the active lint regime, mirroring
-- 'runMstgPipeline': malformed binders (shadowing or representation
-- drift) are always dirty; full lint and FV-closedness are dirty only
-- when 'envLint' is on.
passBoundaryClean :: MstgOptEnv -> MstgModule -> Bool
passBoundaryClean env mm
  | malformedBinderInput mm = False
  | envLint env = null (lintErrors mm) && null (fvClosedErrors mm)
  | otherwise = True

-- | Note [W297 Pass Output Guard]: wrap a pass so it can never turn a
-- boundary-clean module into a lint-dirty one. The wrapped pass runs
-- unchanged; when its output is boundary-dirty (new binder shadowing,
-- binder rep drift, primop literal operand disagreement, broken local
-- free variables, or a lane-budget violation) while its input was
-- clean, the pass degrades to the identity for that module instead of
-- poisoning every later pass and the whole 'compileBootArchiveToJarOpt'
-- archive. Skipping an optimization is always semantics-preserving:
-- the unoptimized module is the input the pipeline already accepted.
-- Malformed inputs pass through unchanged (fail closed, as every pass
-- body already does), and inputs that were already dirty keep the old
-- behaviour bit-for-bit, so 'runMstgPipeline' still refuses them at
-- its input boundary. See Note [W297 Pass Output Guard].
guardedPass :: MstgToDo -> MstgToDo
guardedPass (MstgPass name f) = MstgPass name run
  where
    run env mm
      | malformedBinderInput mm = mm
      | otherwise =
          let out = f env mm
           in if passBoundaryClean env out || not (passBoundaryClean env mm)
                then out
                else mm

-- General semantic passes (bodies in 'MstgOptGeneral', keyed strictly
-- on STG\/MSTG shapes, never on symbol names).

-- | 'MstgOptGeneral.localCse' as a pipeline step: merge duplicate
-- pure bindings down a non-recursive let chain into the first
-- binder (see Note [Safe Local Common Subexpression Elimination]
-- in 'MstgOptGeneral'). Join points are never merged.
passLocalCse :: MstgToDo
passLocalCse = guardedPass (MstgPass "local-cse" (\_ -> localCse))

-- | 'MstgOptGeneral.strictPrimopCseJoinFloatIn' as a pipeline step:
-- strict scalar primop duplicates merge into pre-case\/pre-join keepers
-- and single-use scalar bindings float into their sole jumped-to join
-- body (see Note [Strict Primop CSE and Join-Point Float-In] in
-- 'MstgOptGeneral'). Runs in every tier, after 'passLocalCse'.
passStrictPrimopCseJoinFloatIn :: MstgToDo
passStrictPrimopCseJoinFloatIn = guardedPass (MstgPass "strict-primop-cse-join-float-in" run)
  where
    run _ mm
      | malformedBinderInput mm = mm
      | otherwise = strictPrimopCseJoinFloatIn mm

-- | 'MstgOptGeneral.inlineNullaryJoins' as a pipeline step: splice
-- nullary join points at their jump sites before lambda lifting can
-- capture them as value parameters.
passNullaryJoinInline :: MstgToDo
passNullaryJoinInline = guardedPass (MstgPass "nullary-join-inline" (\_ -> inlineNullaryJoins))

-- | 'MstgOptGeneral.lambdaLift' as a pipeline step.
passLambdaLift :: MstgToDo
passLambdaLift = guardedPass (MstgPass "lambda-lift" (\_ -> lambdaLift))

-- | 'MstgOptGeneral.contify' as a pipeline step.
passContify :: MstgToDo
passContify = guardedPass (MstgPass "contify" (\_ -> contify))

-- | 'MstgOptGeneral.strictFusion' as a pipeline step.
passStrictFusion :: MstgToDo
passStrictFusion = guardedPass (MstgPass "strict-fusion" (\_ -> strictFusion))

-- | 'MstgOptGeneral.strictConProjectionElim' as a standalone pipeline
-- step. Not in 'defaultPipeline': 'strictFusion' already applies the
-- R5 rule to a joint fixpoint, so this step is converged (a no-op)
-- there; plugin users may 'installMstgToDos' it to run the projection
-- in isolation.
passStrictConProjection :: MstgToDo
passStrictConProjection = guardedPass (MstgPass "strict-con-projection" (\_ -> strictConProjectionElim))

-- | 'MstgOptGeneral.generalWorkerTier' as a pipeline step.
passGeneralWorkerTier :: MstgToDo
passGeneralWorkerTier = guardedPass (MstgPass "general-worker-tier" (\env -> generalWorkerTier (envProfile env)))

-- | 'MstgOptGeneral.strictWorkerWrapper' as a pipeline step: emit
-- @f$worker@ siblings for strict scalar workers and retarget known
-- scalar saturated sites to them (see Note [Strict-Argument Worker
-- Specialization] in 'MstgOptGeneral').
passStrictWorkerWrapper :: MstgToDo
passStrictWorkerWrapper = guardedPass (MstgPass "strict-worker-wrapper" (\env -> strictWorkerWrapper (envProfile env)))

-- | 'MstgOptGeneral.specConstr' as a pipeline step: loop-carried
-- @Maybe@\/@Either@\/pair constructor specialization on recursive
-- workers (see Note [Loop-Carried Constructor Specialization] in
-- 'MstgOptGeneral'). Only in 'defaultPipeline' (the @-O2@ tier):
-- it emits new top-level siblings, so the conservative tiers keep
-- the single generic worker.
passSpecConstr :: MstgToDo
passSpecConstr = guardedPass (MstgPass "spec-constr" (\_ -> specConstr))

-- | 'MstgOptGeneral.etaReduce' as a standalone pipeline step: eta
-- wrappers (\a .. -> f a ..) lose their binder, small leaf wrappers
-- (one primop\/constructor\/application node over parameter atoms)
-- inline at saturated call sites, and dead closure
-- parameters drop with their call-site arguments. Not a separate
-- 'defaultPipeline' entry: the peephole step already closes
-- 'etaReduce' to a fixpoint (see 'passPeephole'), so -O1/-O2 tiers
-- get the rewrite without a second whole-module sweep; plugin
-- users may 'installMstgToDos' this step to run it in isolation.
passEtaReduce :: MstgToDo
passEtaReduce = guardedPass (MstgPass "eta-reduce" (\_ -> etaReduce))

-- | 'MstgOptGeneral.strengthReduceExpr' as a pipeline step. Only in
-- 'defaultPipeline' (the @-O2@ tier), never in the @-O1@ subset: the
-- rewrites trade canonical division\/multiply primops for shift\/mask
-- primops, which every backend must lower, so the conservative tier
-- keeps the original spellings. See Note [Power-of-Two Strength
-- Reduction] in 'MstgOptGeneral' for the sign-safety gates.
passStrengthReduce :: MstgToDo
passStrengthReduce = guardedPass (MstgPass "strength-reduce" run)
  where
    run _ mm
      | malformedBinderInput mm = mm
      | otherwise = mapModuleExpr strengthReduceExpr mm

-- | 'MstgOptGeneral.floatOutDeadArm' as a pipeline step: float
-- loop-invariant local lambdas above 'MSimdCountedLoop' heads and
-- recursive let groups, and prune unreachable duplicate
-- literal\/default case arms. Only in 'defaultPipeline' (the @-O2@
-- tier): both rewrites change allocation\/dispatch structure beyond
-- the conservative tiers, so @-O1@ keeps the original shapes. See
-- Note [Invariant Lambda Float-Out] and Note [Unreachable Case-Arm
-- Pruning] in 'MstgOptGeneral'.
passFloatOutDeadArm :: MstgToDo
passFloatOutDeadArm = guardedPass (MstgPass "float-out-dead-arm" run)
  where
    run _ mm
      | malformedBinderInput mm = mm
      | otherwise = floatOutDeadArm mm

-- | 'MstgOptGeneral.arithReassoc' as a pipeline step: integer identity
-- (@x + 0@, @x * 1@) and let-chain reassociation (@(x + c1) + c2@).
-- Runs in every tier of 'defaultPipeline' (value-identical at -O0);
-- see Note [Integer Identity and Reassociation] in 'MstgOptGeneral'.
passArithReassoc :: MstgToDo
passArithReassoc = guardedPass (MstgPass "arith-reassoc" run)
  where
    run _ mm
      | malformedBinderInput mm = mm
      | otherwise = arithReassoc mm


-- Pipeline plumbing.

-- | Optimizer environment: target profile, per-boundary lint switch, and
-- installed pass-list modifiers.
data MstgOptEnv = MstgOptEnv
  { envProfile :: TargetProfile
  , envLint :: Bool
  , envModify :: [MstgToDo] -> [MstgToDo]
  }

-- | Default environment: lint every boundary, no modifiers.
defaultOptEnv :: TargetProfile -> MstgOptEnv
defaultOptEnv profile = MstgOptEnv profile True id

-- | One composable @MstgModule -> MstgModule@ rewrite step.
data MstgToDo = MstgPass String (MstgOptEnv -> MstgModule -> MstgModule)

-- | Pass display name.
passName :: MstgToDo -> String
passName (MstgPass name _) = name

-- | In-memory plugin hook (mirrors @installCoreToDos@): compose an extra
-- pass-list modifier into the environment.
installMstgToDos :: ([MstgToDo] -> [MstgToDo]) -> MstgOptEnv -> MstgOptEnv
installMstgToDos modifier env = env {envModify = modifier . envModify env}

-- | Run a pipeline with a lint gate at every boundary, mirroring
-- GHC's @StgLint@ hooks around the STG pass sequence: the input is
-- checked once before pass 0 (the pre-pass hook) and every pass
-- output is checked before the next pass runs (the post-pass hook,
-- which is the next pass's pre-pass hook). One shared
-- 'boundaryErrors' gate implements both, in deterministic order
-- (pass list order, then 'lintErrors' traversal order, then
-- FV-closedness traversal order). Any violation fails closed with
-- the boundary name prefixed onto the scope.
--
-- Malformed binder inputs (shadowing or representation drift) are
-- refused at every boundary even when 'envLint' is off: they are
-- pass preconditions (every pass body refuses them), so no pass
-- ever observes an ambiguous binder or an undefined lane
-- assignment. When 'envLint' is on, the malformed facts ride the
-- 'lintErrors' report instead of a duplicate dedicated error.
-- FV-closedness ('fvClosedErrors', the MSTG counterpart of
-- @PhaseLinter.captureErr@) runs with the lint regime, like GHC's
-- @-dlint@-gated @StgLint@.
runMstgPipeline :: MstgOptEnv -> [MstgToDo] -> MstgModule -> Either [LintError] MstgModule
runMstgPipeline env passes mm =
  case boundaryErrors "input" mm of
    errs@(_ : _) -> Left errs
    [] -> go (envModify env passes) mm
  where
    go [] m = Right m
    go ((MstgPass name f) : rest) m =
      let m2 = f env m
       in case boundaryErrors name m2 of
            [] -> go rest m2
            errs -> Left errs
    boundaryErrors name m =
      lintPart ++ malformedPart ++ fvPart
      where
        lintPart =
          if envLint env then map (prefix name) (lintErrors m) else []
        malformedPart =
          if not (envLint env) && malformedBinderInput m
            then [LintError name "malformed binder input refused at pipeline boundary (shadowing or representation drift)"]
            else []
        fvPart =
          [ LintError (name ++ ":fv-closed") msg
            | envLint env, msg <- fvClosedErrors m ]
    prefix name err = err {lintScope = name ++ ":" ++ lintScope err}

-- | Default Phase-0 pipeline order (later passes unlock on earlier ones;
-- accounting is recomputed last so it stays stable).
defaultPipeline :: [MstgToDo]
defaultPipeline =
  [ passPeephole
  , passArithReassoc
  , passStrengthReduce
  , passFloatOutDeadArm
  , passLocalCse
  , passStrictPrimopCseJoinFloatIn
  , passSingleEntrySelector
  , passVirtualCon
  , passNullaryJoinInline
  , passLambdaLift
  , passContify
  , passStrictFusion
  , passTmc
  , passWorkerTier
  , passGeneralWorkerTier
  , passStrictWorkerWrapper
  , passSpecConstr
  -- Cleanup sweep: strict-fusion (and worker classification) expose
  -- fresh case-of-known-constructor and dead-let opportunities; folding
  -- them before accounting keeps the pipeline at a joint fixpoint
  -- (without it, a second pipeline run would observe new folds and
  -- break idempotence).
  , passPeephole
  , passArithReassoc
  , passPeephole
  , passChargeCoalesce
  ]

-- Generic bottom-up traversal.

mapModuleBinds :: (MstgBind -> MstgBind) -> MstgModule -> MstgModule
mapModuleBinds f mm = mm {mstgItems = map (mapItem f) (mstgItems mm)}
  where
    mapItem g (MBindGroup rec binds) = MBindGroup rec (map (mapBindDeep g) binds)
    mapItem _ item@(MStringItem _ _) = item
    mapBindDeep g (MstgBind binder rhs) = g (MstgBind binder (mapRhsDeep g rhs))
    mapRhsDeep g rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (mapExprBinds g body) tr dd
      MConRhs c con args ticks -> MConRhs c con args ticks
      MThunk body -> MThunk (mapExprBinds g body)
      MSingleEntry body -> MSingleEntry (mapExprBinds g body)
      MSelector _ _ _ -> rhs

mapExprBinds :: (MstgBind -> MstgBind) -> MstgExpr -> MstgExpr
mapExprBinds g expr = case expr of
  MCase scrut binder altType alts ->
    MCase (mapExprBinds g scrut) binder altType (map (mapAlt g) alts)
  MLet rec binds body -> MLet rec (map (mapBindDeep g) binds) (mapExprBinds g body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (mapBindDeep g) binds) (mapExprBinds g body)
  MTick tick body -> MTick tick (mapExprBinds g body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (mapExprBinds g fast) (mapExprBinds g fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (mapExprBinds g nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (mapExprBinds g body)
  MChargeBytes n body -> MChargeBytes n (mapExprBinds g body)
  _ -> expr
  where
    mapAlt g2 (MstgAlt con binders rhs) = MstgAlt con binders (mapExprBinds g2 rhs)
    mapBindDeep g2 (MstgBind binder rhs) = g2 (MstgBind binder (mapRhsDeep g2 rhs))
    mapRhsDeep g2 rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (mapExprBinds g2 body) tr dd
      MConRhs c con args ticks -> MConRhs c con args ticks
      MThunk body -> MThunk (mapExprBinds g2 body)
      MSingleEntry body -> MSingleEntry (mapExprBinds g2 body)
      MSelector _ _ _ -> rhs

-- | Bottom-up expression rewrite: @rewriteExpr rule@ applies @rule@ to
-- every node after its children.
rewriteExpr :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
rewriteExpr rule = go
  where
    go expr = rule (descend go expr)
    descend f e = case e of
      MCase scrut binder altType alts ->
        MCase (f scrut) binder altType [MstgAlt con binders (f rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body -> MLet rec (map (descBind f) binds) (f body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map (descBind f) binds) (f body)
      MTick tick body -> MTick tick (f body)
      MSpeculativeEval budget fast fallback -> MSpeculativeEval budget (f fast) (f fallback)
      MTmcLoop hole input nil cons elemFn tailFn -> MTmcLoop hole input (f nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx bound (f body)
      MChargeBytes n body -> MChargeBytes n (f body)
      _ -> e
    descBind f (MstgBind binder rhs) = MstgBind binder (descRhs f rhs)
    descRhs f rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (f body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (f body)
      MSingleEntry body -> MSingleEntry (f body)
      MSelector _ _ _ -> rhs

mapModuleExpr :: (MstgExpr -> MstgExpr) -> MstgModule -> MstgModule
mapModuleExpr rule = mapModuleBinds (\(MstgBind b rhs) -> MstgBind b (mapRhs rule rhs))
  where
    mapRhs f rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (rewriteExpr f body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (rewriteExpr f body)
      MSingleEntry body -> MSingleEntry (rewriteExpr f body)
      MSelector _ _ _ -> rhs

-- Capture-avoiding argument substitution (for case-of-known-constructor).
-- Returns 'Nothing' when a replacement variable would be captured by a
-- binder at an occurrence site (the replacement's free variable is
-- rebound between the case and the occurrence): the caller abandons the
-- fold and leaves the case unfolded. Occurrences of a replaced variable
-- under a shadowing binder of that same variable keep the inner meaning
-- and are left alone; literal replacements never capture.
substArgs :: [(MstgIdent, MstgArg)] -> MstgExpr -> Maybe MstgExpr
substArgs pairs = go Set.empty
  where
    pairMap = Map.fromList pairs
    dangerous = Set.fromList [v | (_, MVarArg v) <- pairs]
    targets = Set.fromList (map fst pairs)
    go blocked expr = case expr of
      MVar v
        | v `Set.member` blocked -> Just expr
        | otherwise -> case Map.lookup v pairMap of
            Just (MVarArg v2)
              | v2 `Set.member` blocked -> Nothing
              | otherwise -> Just (MVar v2)
            Just (MLitArg lit) -> Just (MLit lit)
            Nothing -> Just expr
      MLit _ -> Just expr
      MApp fun args -> MApp <$> substFun blocked fun <*> mapM (substA blocked) args
      MCon con args -> MCon con <$> mapM (substA blocked) args
      MOp op args reps tycon ->
        MOp op <$> mapM (substA blocked) args <*> pure reps <*> pure tycon
      MCase scrut binder altType alts ->
        MCase
          <$> go blocked scrut
          <*> pure binder
          <*> pure altType
          <*> mapM (substAlt (extend binder blocked)) alts
      MLet rec binds body ->
        -- Recursive groups bind every sibling inside every right-hand
        -- side (w309): block the whole group there, not only the
        -- binding's own binder, or a sibling shadowing a target or a
        -- replacement variable would capture a substituted occurrence.
        MLet rec <$> mapM (substBind (if rec then extendBinds binds blocked else blocked)) binds <*> go (extendBinds binds blocked) body
      MLetNoEscape rec binds body ->
        MLetNoEscape rec <$> mapM (substBind (if rec then extendBinds binds blocked else blocked)) binds <*> go (extendBinds binds blocked) body
      MTick tick body -> MTick tick <$> go blocked body
      MDirectCall fun args reps ->
        MDirectCall <$> substFun blocked fun <*> mapM (substA blocked) args <*> pure reps
      MPureRecCall fun args depth reps ->
        MPureRecCall
          <$> substFun blocked fun
          <*> mapM (substA blocked) args
          <*> pure depth
          <*> pure reps
      MUnboxedReturn con args -> MUnboxedReturn con <$> mapM (substA blocked) args
      MAllocCon mode con args -> MAllocCon mode con <$> mapM (substA blocked) args
      MAllocSelector field con scrut -> MAllocSelector field con <$> substA blocked scrut
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget <$> go blocked fast <*> go blocked fallback
      MRegionVirtualCon con args -> MRegionVirtualCon con <$> mapM (substA blocked) args
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole
          <$> substA blocked input
          <*> go (extend hole blocked) nil
          <*> pure cons
          <*> substFun blocked elemFn
          <*> substFun blocked tailFn
      MManagedSlice owner off len ->
        MManagedSlice <$> substA blocked owner <*> substA blocked off <*> substA blocked len
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx <$> substA blocked bound <*> go (extend idx blocked) body
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak
          <$> substA blocked key
          <*> substA blocked val
          <*> traverse (substA blocked) fin
      MChargeBytes n body -> MChargeBytes n <$> go blocked body
    substFun blocked2 fun
      | fun `Set.member` blocked2 = Just fun
      | otherwise = case Map.lookup fun pairMap of
          Just (MVarArg v2)
            | v2 `Set.member` blocked2 -> Nothing
            | otherwise -> Just v2
          _ -> Just fun
    substA blocked2 (MVarArg v)
      | v `Set.member` blocked2 = Just (MVarArg v)
      | otherwise = case Map.lookup v pairMap of
          Just (MVarArg v2)
            | v2 `Set.member` blocked2 -> Nothing
            | otherwise -> Just (MVarArg v2)
          Just lit@(MLitArg _) -> Just lit
          Nothing -> Just (MVarArg v)
    substA _ lit = Just lit
    extend binder blocked2 =
      if binderIdent binder `Set.member` dangerous || binderIdent binder `Set.member` targets
        then Set.insert (binderIdent binder) blocked2
        else blocked2
    extendBinds binds blocked2 = foldr extend blocked2 [binder | MstgBind binder _ <- binds]
    substAlt blocked2 (MstgAlt con binders rhs) =
      MstgAlt con binders <$> go (foldr extend blocked2 binders) rhs
    substBind blocked2 (MstgBind binder rhs) =
      MstgBind binder <$> substRhs (extend binder blocked2) rhs
    substRhs blocked2 rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c
          <$> mapM (substFree blocked2) free
          <*> pure args
          <*> go (foldr extend blocked2 args) body
          <*> pure tr
          <*> pure dd
      MConRhs c con args ticks ->
        MConRhs c con <$> mapM (substA blocked2) args <*> pure ticks
      MThunk body -> MThunk <$> go blocked2 body
      MSingleEntry body -> MSingleEntry <$> go blocked2 body
      MSelector field con scrut -> MSelector field con <$> substA blocked2 scrut
    substFree blocked2 v
      | v `Set.member` blocked2 = Just v
      | otherwise = case Map.lookup v pairMap of
          Just (MVarArg v2)
            | v2 `Set.member` blocked2 -> Nothing
            | otherwise -> Just v2
          _ -> Just v

-- Pass 1: peephole.

-- | Unboxed constant folding, case-of-known-constructor, and dead lazy
-- @Let@ elimination. Thunk and constructor bindings are lazy, so dropping
-- an unreferenced binding preserves every observable value.
-- Known-constructor folding rebinds a live case binder to the scrutinee
-- value with a lazy @Let@ instead of dropping it.
passPeephole :: MstgToDo
passPeephole = guardedPass (MstgPass "peephole" run)
  where
    -- Malformed binder inputs (shadowing or representation drift) are
    -- returned unchanged: no pass rewrites under an ambiguous binder or
    -- an undefined lane assignment (mirrors the 'MstgOptGeneral' entry
    -- guards, so direct pass use fails closed like the linted pipeline).
    run _ mm
      | malformedBinderInput mm = mm
      -- Eta reduction / dead-parameter elimination closes over the
      -- whole module between local sweeps: retargeted call sites and
      -- dropped wrapper binders can expose fresh local folds (and a
      -- folded case can expose an eta shape), so the sequence is
      -- peep, eta, peep. Each stage is a fixpoint, hence so is the
      -- composition; 'etaReduce' re-checks malformed inputs itself.
      | otherwise = peepFix (etaReduce (peepFix mm))
    -- Bounded fixpoint: one bottom-up sweep can expose new folds (a folded
    -- case reveals a constant primop), so iterate to stability. The bound
    -- keeps adversarial inputs terminating; converged pipelines are
    -- idempotent by construction.
    peepFix mm = go (0 :: Int) mm
      where
        go k m
          | k >= 100 = m
          | m2 == m = m
          | otherwise = go (k + 1) m2
          where
            m2 = mapModuleExpr peep m
    peep expr = case expr of
      MOp (MPrimOp op) [MLitArg (NumberLit t a)] reps tycon
        | op `elem` negateOps && t `elem` intTypes && negContextOk t reps tycon ->
            case readDecimalLit a of
              Just x -> MLit (NumberLit t (show (wrap t (0 - x))))
              Nothing -> expr
      MOp (MPrimOp op) [MLitArg (NumberLit t a), MLitArg (NumberLit t2 b)] reps tycon
        | t == t2 && t `elem` intTypes && foldContextOk op t reps tycon ->
            case foldPrim op t a b of
              Just lit -> MLit lit
              Nothing -> expr
      MCase scrut binder (MAlgAlt _) alts -> case knownConScrut scrut of
        Just (con, args) -> foldKnown binder scrut con args alts expr
        Nothing -> expr
      -- Known-tag switch over a manifest literal (transparent through
      -- tick\/charge wrappers, exactly as for constructors): the
      -- taken branch is the first equal binderless literal head in
      -- 'MstgEval.matchAlts' order (defaults last, non-matching
      -- literal heads fall through), or the binderless default when
      -- no literal head matches. A data head anywhere refuses: it
      -- could throw before the literal test in 'MstgEval'. A live
      -- case binder is rebound by 'foldRhs' as for constructors.
      MCase scrut binder _ alts -> case knownLit scrut of
        Just lit -> foldLitCase binder scrut lit alts expr
        Nothing -> expr
      -- B3: dead pure-let elimination over whole binding groups
      -- ('MLet' and 'MLetNoEscape', recursive or not). Every 'MstgRhs'
      -- form is an effect-free value ('lazyRhs' holds vacuously), so a
      -- binding whose binder is unreachable from the body drops without
      -- changing any observable value; reachability closes over retained
      -- sibling right-hand sides to a fixpoint, so mutually recursive
      -- groups keep exactly their live slice. Keyed strictly on binding
      -- structure and free variables, shared by every backend.
      MLet rec binds body -> case pruneDeadBinds body binds of
        Nothing -> expr
        Just [] -> body
        Just pruned -> MLet rec pruned body
      MLetNoEscape rec binds body -> case pruneDeadBinds body binds of
        Nothing -> expr
        Just [] -> body
        Just pruned -> MLetNoEscape rec pruned body
      _ -> expr
    -- Manifest constructor scrutinee, transparent through tick and
    -- charge wrappers: ticks and charges observe nothing (profiling
    -- and accounting only), so a wrapped constructor is as known as
    -- a bare one; 'MstgEval' evaluates through both wrappers to the
    -- same 'VCon'. Worker-tier 'MUnboxedReturn' cells are manifest
    -- constructor values like 'MCon'. Keyed strictly on AST shape,
    -- shared by every backend. See Note [Case binders in the peephole pass]
    -- for the additional guard on a live case binder.
    knownConScrut scrut = case scrut of
      MTick _ inner -> knownConScrut inner
      MChargeBytes _ inner -> knownConScrut inner
      MCon con args -> Just (con, args)
      MAllocCon _ con args -> Just (con, args)
      MRegionVirtualCon con args -> Just (con, args)
      MUnboxedReturn con args -> Just (con, args)
      _ -> Nothing
    knownLit scrut = case scrut of
      MTick _ inner -> knownLit inner
      MChargeBytes _ inner -> knownLit inner
      MLit lit -> Just lit
      _ -> Nothing
    foldLitCase binder scrut lit alts fallback = go alts
      where
        go [] = case [rhs | MstgAlt MDefaultAlt [] rhs <- alts] of
          (rhs : _) -> fromMaybe fallback (foldRhs binder scrut rhs)
          [] -> fallback
        go (MstgAlt (MLitAlt got) [] rhs : _)
          | got == lit = fromMaybe fallback (foldRhs binder scrut rhs)
        go (MstgAlt (MLitAlt got) _ _ : rest)
          | got /= lit = go rest
        go (MstgAlt MDefaultAlt _ _ : rest) = go rest
        go (_ : _) = fallback
    foldKnown binder scrut con args alts fallback =
      case [(binders, rhs) | MstgAlt (MDataAlt c) binders rhs <- alts, c == con, length binders == length args] of
        ((binders, rhs) : _) -> case substArgs (zip (map binderIdent binders) args) rhs of
          -- Capture risk (a replacement variable is rebound at an
          -- occurrence site): abandon the fold and keep the case.
          Nothing -> fallback
          Just rhs2 -> fromMaybe fallback (foldRhs binder scrut rhs2)
        [] -> case [rhs | MstgAlt MDefaultAlt [] rhs <- alts] of
          (rhs : _) -> fromMaybe fallback (foldRhs binder scrut rhs)
          [] -> fallback
    -- The case binder names the evaluated scrutinee, so a fold that drops
    -- the case must rebind it whenever the chosen right-hand side still
    -- mentions it; otherwise the surviving occurrence dangles. The
    -- scrutinee is a constructor value, so a lazy let shares the original
    -- arguments exactly like the eliminated case did. When the binder is
    -- dead the binding is omitted. If the binder already occurs free in
    -- the scrutinee itself (pathological shadowing no real producer
    -- emits), the fold is skipped to avoid self-capture.
    --
    -- See Note [Case binders in the peephole pass].
    foldRhs binder scrutinee body
      | binderIdent binder `Set.member` bodyFVs
      , binderIdent binder `Set.member` freeVarsExprSet scrutinee = Nothing
      | binderIdent binder `Set.member` bodyFVs
      , not (rebindThunkInferable scrutinee) = Nothing
      | binderIdent binder `Set.member` bodyFVs =
          Just (MLet False [MstgBind binder (MThunk scrutinee)] body)
      | otherwise = Just body
      where
        bodyFVs = freeVarsExprSet body
    lazyRhs (MThunk _) = True
    lazyRhs (MSingleEntry _) = True
    lazyRhs (MClosure _ _ _ _ _ _ _) = True
    lazyRhs (MConRhs _ _ _ _) = True
    lazyRhs (MSelector _ _ _) = True
    -- B3: fixpoint dead-binding elimination for one group.
    -- 'Nothing' means no binding dropped (the caller keeps the original
    -- node, keeping the fixpoint '==' cheap); 'Just' carries the live
    -- slice in source order ('Just []' lets the caller drop the group).
    -- Liveness seeds from the body and closes over retained sibling
    -- right-hand sides; the set only grows, so the fixpoint terminates.
    -- A binding drops only when its binder stays outside the live set
    -- and its RHS is lazy (every current 'MstgRhs' form is an
    -- effect-free value, so dropping an unreachable binding preserves
    -- every observable value, recursive groups included; a dead
    -- non-lazy binding is conservatively kept).
    pruneDeadBinds :: MstgExpr -> [MstgBind] -> Maybe [MstgBind]
    pruneDeadBinds body binds
      | length kept == length binds = Nothing
      | otherwise = Just kept
      where
        live = closeLive (freeVarsExprSet body)
        closeLive seed =
          let seed2 = Set.unions (seed : [freeVarsRhsSet rhs | MstgBind binder rhs <- binds, binderIdent binder `Set.member` seed])
           in if Set.size seed2 == Set.size seed then seed else closeLive seed2
        kept = [bind | bind@(MstgBind binder rhs) <- binds, binderIdent binder `Set.member` live || not (lazyRhs rhs)]

intTypes :: [String]
intTypes = ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64"]

-- Note [Case binders in the peephole pass]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A live binder makes the scrutinee an MThunk with no declared result
-- reps. The JVM planner infers those reps for ordinary constructors and
-- integer literals. An Addr# string literal or a managed allocation can
-- lower in a case but not as a thunk. Also keep the case for wrapped
-- values. A deferred word load cannot reproduce the tick or charge.
rebindThunkInferable :: MstgExpr -> Bool
rebindThunkInferable expr = case expr of
  MCon {} -> True
  MLit (NumberLit typ _) -> typ `elem` intTypes
  MLit {} -> False
  MTick {} -> False
  MChargeBytes {} -> False
  MVar {} -> False
  MApp {} -> False
  MOp {} -> False
  MCase {} -> False
  MLet {} -> False
  MLetNoEscape {} -> False
  MDirectCall {} -> False
  MPureRecCall {} -> False
  MUnboxedReturn {} -> False
  MAllocCon {} -> False
  MAllocSelector {} -> False
  MSpeculativeEval {} -> False
  MRegionVirtualCon {} -> False
  MTmcLoop {} -> False
  MManagedSlice {} -> False
  MSimdCountedLoop {} -> False
  MMakeHaskellWeak {} -> False

-- | Fold context gate: the peephole folds an unboxed primop only when the
-- node's declared result context agrees with the folded literal. A
-- non-empty @reps@ list must spell exactly the produced lane and no
-- result tycon may be present (the nine folded primops produce unboxed
-- lanes, never a lifted result); otherwise the node is left unfolded so
-- a drifted context is never baked into a literal. Malformed spellings
-- never reach this gate: 'readDecimalLit' already refuses them.
negateOps :: [String]
negateOps = ["negateInt#", "negateInt8#", "negateInt16#", "negateInt32#", "negateInt64#"]

-- | Unary-fold context gate: same lane agreement as binary folds.
negContextOk :: String -> [MstgRep] -> Maybe MstgIdent -> Bool
negContextOk typ reps tycon = case tycon of
  Just _ -> False
  Nothing -> null reps || reps == [MstgRep typ]

foldContextOk :: String -> String -> [MstgRep] -> Maybe MstgIdent -> Bool
foldContextOk op typ reps tycon = case tycon of
  Just _ -> False
  Nothing
    | op `elem` sameLaneFoldOps -> repsOk typ
    | op `elem` ["==#", "/=#", "<#", "<=#", ">#", ">=#"] -> repsOk "int"
    | otherwise -> False
  where
    repsOk want = null reps || reps == [MstgRep want]

-- | Same-lane unboxed integer primops the literal folder evaluates:
-- arithmetic (signed and word, base and sized spellings), division,
-- bitwise, and shifts. Keyed strictly on spelling; operand values are
-- computed per-op in 'foldPrim'.
sameLaneFoldOps :: [String]
sameLaneFoldOps =
  [ "+#", "-#", "*#"
  , "timesInt#", "quotInt#", "remInt#"
  , "plusInt8#", "subInt8#", "timesInt8#", "quotInt8#", "remInt8#"
  , "plusInt16#", "subInt16#", "timesInt16#", "quotInt16#", "remInt16#"
  , "plusInt32#", "subInt32#", "timesInt32#", "quotInt32#", "remInt32#"
  , "plusWord#", "subWord#", "timesWord#", "mulWord#", "quotWord#", "remWord#"
  , "plusWord8#", "subWord8#", "timesWord8#", "quotWord8#", "remWord8#"
  , "plusWord16#", "subWord16#", "timesWord16#", "quotWord16#", "remWord16#"
  , "plusWord32#", "subWord32#", "timesWord32#", "quotWord32#", "remWord32#"
  , "plusWord64#", "subWord64#", "timesWord64#", "quotWord64#", "remWord64#"
  , "and#", "or#", "xor#", "and64#", "or64#", "xor64#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  ]

signedAddOps, signedSubOps, signedMulOps, signedQuotOps, signedRemOps :: [String]
signedAddOps = ["+#", "plusInt8#", "plusInt16#", "plusInt32#"]
signedSubOps = ["-#", "subInt8#", "subInt16#", "subInt32#"]
signedMulOps = ["*#", "timesInt#", "timesInt64#", "timesInt8#", "timesInt16#", "timesInt32#"]
signedQuotOps = ["quotInt#", "quotInt64#", "quotInt8#", "quotInt16#", "quotInt32#"]
signedRemOps = ["remInt#", "remInt64#", "remInt8#", "remInt16#", "remInt32#"]

wordAddOps, wordSubOps, wordMulOps, wordQuotOps, wordRemOps :: [String]
wordAddOps = ["plusWord#", "plusWord8#", "plusWord16#", "plusWord32#", "plusWord64#"]
wordSubOps = ["subWord#", "subWord8#", "subWord16#", "subWord32#", "subWord64#"]
wordMulOps = ["timesWord#", "mulWord#", "timesWord8#", "timesWord16#", "timesWord32#", "timesWord64#"]
wordQuotOps = ["quotWord#", "quotWord8#", "quotWord16#", "quotWord32#", "quotWord64#"]
wordRemOps = ["remWord#", "remWord8#", "remWord16#", "remWord32#", "remWord64#"]

-- | Lane width in bits for every folded integer type.
widthOf :: String -> Integer
widthOf typ = case typ of
  "int8" -> 8
  "int16" -> 16
  "int32" -> 32
  "word8" -> 8
  "word16" -> 16
  "word32" -> 32
  _ -> 64

-- | Literal-only unboxed integer folding. Signed operands wrap to the
-- lane width first, then compute; word operands wrap unsigned.
-- Division refuses a zero divisor and the overflowing
-- @minBound \`quot\` (-1)@ (undefined in the primop contract, so the
-- node stays unfolded rather than inventing a value); shifts refuse
-- amounts outside @0 <= k < width@. Comparisons keep the established
-- unbounded-literal rule. See Note [Power-of-Two Strength Reduction]
-- in 'MstgOptGeneral' for the companion one-operand-constant rule.
foldPrim :: String -> String -> String -> String -> Maybe MstgLit
foldPrim op typ a b = do
  x0 <- readDecimalLit a
  y0 <- readDecimalLit b
  let w = widthOf typ
      sx = wrapSigned w x0
      sy = wrapSigned w y0
      ux = wrapUnsigned w x0
      uy = wrapUnsigned w y0
      sres r = Just (NumberLit typ (show (wrapSigned w r)))
      ures r = Just (NumberLit typ (show (wrapUnsigned w r)))
      wres r = Just (NumberLit typ (show (wrap typ r)))
      minBoundV = 0 - 2 ^ (w - 1)
      inRange k = k >= 0 && k < w
  case op of
    _ | op `elem` signedAddOps -> sres (sx + sy)
    _ | op `elem` signedSubOps -> sres (sx - sy)
    _ | op `elem` signedMulOps -> sres (sx * sy)
    _ | op `elem` signedQuotOps ->
        if sy == 0 || (sx == minBoundV && sy == 0 - 1) then Nothing else sres (sx `quot` sy)
    _ | op `elem` signedRemOps ->
        if sy == 0 then Nothing else sres (sx `rem` sy)
    _ | op `elem` wordAddOps -> ures (ux + uy)
    _ | op `elem` wordSubOps -> ures (ux - uy)
    _ | op `elem` wordMulOps -> ures (ux * uy)
    _ | op `elem` wordQuotOps ->
        if uy == 0 then Nothing else ures (ux `quot` uy)
    _ | op `elem` wordRemOps ->
        if uy == 0 then Nothing else ures (ux `rem` uy)
    "and#" -> wres (x0 .&. y0)
    "or#" -> wres (x0 .|. y0)
    "xor#" -> wres (xor x0 y0)
    "and64#" -> wres (x0 .&. y0)
    "or64#" -> wres (x0 .|. y0)
    "xor64#" -> wres (xor x0 y0)
    "uncheckedShiftL#"
      | inRange y0 -> wres ((wrap typ x0) * 2 ^ y0)
    "uncheckedShiftRA#"
      | inRange y0 -> sres (sx `div` 2 ^ y0)
    "uncheckedShiftRL#"
      | inRange y0 -> wres (ux `div` 2 ^ y0)
    -- B3: the full ordered-comparison family folds by the same
    -- literal-only rule as '==#'/'<#'. Keyed strictly on the primop
    -- spelling and two decimal literals (mirroring 'MstgEval', which
    -- compares unbounded integers); no value, width, or program-shape
    -- special-casing. Shared by every backend: each lowers comparisons
    -- from the same folded literal.
    "==#" -> Just (NumberLit "int" (if x0 == y0 then "1" else "0"))
    "/=#" -> Just (NumberLit "int" (if x0 /= y0 then "1" else "0"))
    "<#" -> Just (NumberLit "int" (if x0 < y0 then "1" else "0"))
    "<=#" -> Just (NumberLit "int" (if x0 <= y0 then "1" else "0"))
    ">#" -> Just (NumberLit "int" (if x0 > y0 then "1" else "0"))
    ">=#" -> Just (NumberLit "int" (if x0 >= y0 then "1" else "0"))
    _ -> Nothing

readDecimalLit :: String -> Maybe Integer
readDecimalLit text = case text of
  -- A negated literal needs a non-zero magnitude: "-0" is a noncanonical
  -- spelling (refused by 'MstgLint.isDecimal' and the JSTG validators),
  -- so it never folds here either.
  ('-' : rest) | nonZeroDigits rest -> Just (0 - digitsValue rest)
  _ | validDigits text -> Just (digitsValue text)
  _ -> Nothing
  where
    validDigits "0" = True
    validDigits (c : cs) = c >= '1' && c <= '9' && all (\d -> d >= '0' && d <= '9') cs
    validDigits _ = False
    nonZeroDigits (c : cs) = c >= '1' && c <= '9' && all (\d -> d >= '0' && d <= '9') cs
    nonZeroDigits _ = False
    -- Total decimal parse over 'validDigits'-checked input: each
    -- character is provably '0'..'9', so 'fromEnum' arithmetic cannot
    -- fail. 'read' is banned (INV-QUAL-004 partial Prelude).
    digitsValue = go 0
    go acc [] = acc
    go acc (d : ds) = go (acc * 10 + toInteger (fromEnum d - fromEnum '0')) ds

wrap :: String -> Integer -> Integer
wrap typ n = case typ of
  "int" -> wrapSigned 64 n
  "int64" -> wrapSigned 64 n
  "int32" -> wrapSigned 32 n
  "int16" -> wrapSigned 16 n
  "int8" -> wrapSigned 8 n
  "word" -> wrapUnsigned 64 n
  "word64" -> wrapUnsigned 64 n
  "word32" -> wrapUnsigned 32 n
  "word16" -> wrapUnsigned 16 n
  "word8" -> wrapUnsigned 8 n
  _ -> n

wrapSigned :: Integer -> Integer -> Integer
wrapSigned width n = ((n + half) `mod` (2 * half)) - half
  where
    half = 2 ^ (width - 1)

wrapUnsigned :: Integer -> Integer -> Integer
wrapUnsigned width n = n `mod` (2 ^ width)

-- Pass 2: single-entry and selector promotion.

-- | Promote @single-entry@ one-shot thunks to 'MSingleEntry' and
-- single-field projection thunks to 'MAllocSelector'. The @one_shot@
-- advisory fact (when a 2.3 producer stashes binder names) additionally
-- marks thunks single-entry.
passSingleEntrySelector :: MstgToDo
passSingleEntrySelector = guardedPass (MstgPass "single-entry-selector" promote)
  where
    -- Fail closed on malformed binder inputs (see 'passPeephole').
    promote _ mm
      | malformedBinderInput mm = mm
      | otherwise = mapModuleBinds (promoteBind fields (oneShotNames (mstgAdvisory mm))) mm
      where
        -- Known heap constructor field counts (See Note [W297 Pass
        -- Output Guard]): only a selector over a module-known
        -- 'FieldReps' constructor with the field in range may be
        -- minted, so promotion can never introduce a selector over
        -- an unboxed layout or past the last field.
        fields = Map.fromList [(con, reps) | MstgDataCon con _ _ _ (FieldReps reps) <- mstgDataCons mm]
    oneShotNames advisory =
      [ name
      | ("one_shot", text) <- advisory
      , name <- words (map (\c -> if c `elem` ",;:" then ' ' else c) text)
      ]
    promoteBind fields names (MstgBind binder rhs)
      | miName (binderIdent binder) `elem` names = MstgBind binder (forceSingle rhs)
      | otherwise = MstgBind binder (promoteRhs rhs)
      where
        forceSingle rhs2 = case rhs2 of
          MClosure _ _ _ [] body _ _ -> selectOrSingle body
          MThunk body -> selectOrSingle body
          _ -> rhs2
        promoteRhs rhs2 = case rhs2 of
          MClosure "single-entry" _ _ [] body _ _ -> selectOrSingle body
          MClosure _ _ _ [] body _ _ -> selectOnly body rhs2
          MThunk body -> selectOnly body rhs2
          MSingleEntry body -> selectOnly body (MSingleEntry body)
          MSelector _ _ _ -> rhs2
          _ -> rhs2
        selectOrSingle body = case validSelector body of
          Just (field, con, scrut) -> MSelector field con scrut
          Nothing -> MSingleEntry body
        selectOnly body fallback = case validSelector body of
          Just (field, con, scrut) -> MSelector field con scrut
          Nothing -> fallback
        validSelector body = case matchSelector body of
          Just sel@(field, con, _) -> case Map.lookup con fields of
            Just reps
              | field >= 0 && field < length reps -> Just sel
            _ -> Nothing
          Nothing -> Nothing

-- | Match a settled-WHNF projection: @case s of Con bs -> f@ with @f@
-- one of the field binders.
matchSelector :: MstgExpr -> Maybe (Int, MstgIdent, MstgArg)
matchSelector expr = case unwrap expr of
  MCase (MVar s) _ (MAlgAlt _) [MstgAlt (MDataAlt con) binders (MVar f)] ->
    case lookup f (zip (map binderIdent binders) [0 :: Int ..]) of
      Just field -> Just (field, con, MVarArg s)
      Nothing -> Nothing
  _ -> Nothing
  where
    unwrap (MTick _ body) = unwrap body
    unwrap (MChargeBytes _ body) = unwrap body
    unwrap body = body

-- Pass 3: region virtual constructor marking.

-- | Scalarize non-escaping local allocations: a thunk whose value is built
-- by one 'MCon' and used only as a @case@ scrutinee is marked
-- 'MRegionVirtualCon' (the backends keep its fields in registers instead
-- of heap-allocating), provided its field count fits the target
-- 'tpVirtualConBudget'.
passVirtualCon :: MstgToDo
passVirtualCon = guardedPass (MstgPass "virtual-con" virtualize)
  where
    -- Fail closed on malformed binder inputs (see 'passPeephole').
    virtualize env mm
      | malformedBinderInput mm = mm
      | otherwise =
      let budget = tpVirtualConBudget (envProfile env)
          binds = allBinds mm
          bindCounts =
            Map.fromListWith (+) [(binderIdent binder, 1 :: Int) | MstgBind binder _ <- binds]
          useMap =
            Map.fromListWith (++) [(target, [use]) | (target, use) <- allUses mm]
          unique ident = Map.findWithDefault 0 ident bindCounts == 1
          scrutineeOnly ident = maybe True (all (== Scrutinee)) (Map.lookup ident useMap)
          candidates =
            Set.fromList
              [ binderIdent binder
              | MstgBind binder rhs <- binds
              , Just (_, args) <- [allocOf rhs]
              , length args <= budget
              , unique (binderIdent binder)
              , scrutineeOnly (binderIdent binder)
              ]
       in mapModuleBinds (markVirtual candidates) mm
    allocOf rhs = case rhs of
      MThunk (MCon con args) -> Just (con, args)
      MClosure _ _ _ [] (MCon con args) _ _ -> Just (con, args)
      MThunk (MTick _ body) -> allocBody body
      MClosure _ _ _ [] (MTick _ body) _ _ -> allocBody body
      _ -> Nothing
    allocBody (MCon con args) = Just (con, args)
    allocBody _ = Nothing
    markVirtual candidates (MstgBind binder rhs)
      | binderIdent binder `Set.member` candidates = MstgBind binder (toVirtual rhs)
      | otherwise = MstgBind binder rhs
    toVirtual rhs = case rhs of
      MThunk (MCon con args) -> MThunk (MRegionVirtualCon con args)
      MClosure u c free [] (MCon con args) tr dd ->
        MClosure u c free [] (MRegionVirtualCon con args) tr dd
      MThunk (MTick tick body) -> case allocBody body of
        Just (con, args) -> MThunk (MTick tick (MRegionVirtualCon con args))
        Nothing -> rhs
      MClosure u c free [] (MTick tick body) tr dd -> case allocBody body of
        Just (con, args) -> MClosure u c free [] (MTick tick (MRegionVirtualCon con args)) tr dd
        Nothing -> rhs
      _ -> rhs

data Use = Scrutinee | Other
  deriving (Eq, Show)

-- | Every value occurrence paired with whether it merely scrutinizes.
-- B3: difference-list accumulation instead of @concatMap ... ++
-- ...@ per level (identical order; see Note [B3 Mstg Driver Perf] in
-- 'MstgAst').
allUses :: MstgModule -> [(MstgIdent, Use)]
allUses mm = foldr itemUses [] (mstgItems mm)
  where
    itemUses (MBindGroup _ binds) acc = foldr bindUses acc binds
    itemUses (MStringItem _ _) acc = acc
    bindUses (MstgBind _ rhs) acc = rhsUses rhs acc
    rhsUses rhs acc = case rhs of
      MClosure _ _ _ _ body _ _ -> exprUses body acc
      MThunk body -> exprUses body acc
      MSingleEntry body -> exprUses body acc
      MConRhs _ _ args _ -> varUses args acc
      MSelector _ _ scrut -> varUses [scrut] acc
    exprUses expr acc = case expr of
      MVar v -> (v, Other) : acc
      MApp fun args -> (fun, Other) : varUses args acc
      MLit _ -> acc
      MCon _ args -> varUses args acc
      MOp _ args _ _ -> varUses args acc
      MCase scrut _ _ alts ->
        scrutUse scrut (foldr altUses acc alts)
      MLet _ binds body -> foldr bindUses (exprUses body acc) binds
      MLetNoEscape _ binds body -> foldr bindUses (exprUses body acc) binds
      MTick _ body -> exprUses body acc
      MDirectCall fun args _ -> (fun, Other) : varUses args acc
      MPureRecCall fun args _ _ -> (fun, Other) : varUses args acc
      MUnboxedReturn _ args -> varUses args acc
      MAllocCon _ _ args -> varUses args acc
      MAllocSelector _ _ scrut -> varUses [scrut] acc
      MSpeculativeEval _ fast fallback -> exprUses fast (exprUses fallback acc)
      MRegionVirtualCon _ args -> varUses args acc
      MTmcLoop _ input nil _ elemFn tailFn ->
        varUses [input] (exprUses nil ((elemFn, Other) : (tailFn, Other) : acc))
      MManagedSlice owner off len -> varUses [owner, off, len] acc
      MSimdCountedLoop _ _ bound body -> varUses [bound] (exprUses body acc)
      MMakeHaskellWeak key val fin ->
        varUses (key : val : maybe [] (: []) fin) acc
      MChargeBytes _ body -> exprUses body acc
    varUses args acc = foldr varUse acc args
    varUse (MVarArg v) acc = (v, Other) : acc
    varUse (MLitArg _) acc = acc
    scrutUse (MVar v) acc = (v, Scrutinee) : acc
    scrutUse scrut acc = exprUses scrut acc
    altUses (MstgAlt _ _ rhs) acc = exprUses rhs acc

-- B3: difference-list accumulation instead of @concatMap ... ++
-- ...@ per level (identical order; see Note [B3 Mstg Driver Perf] in
-- 'MstgAst').
allBinds :: MstgModule -> [MstgBind]
allBinds mm = foldr itemBinds [] (mstgItems mm)
  where
    itemBinds (MBindGroup _ binds) acc = foldr bindBinds acc binds
    itemBinds (MStringItem _ _) acc = acc
    bindBinds bind@(MstgBind _ rhs) acc = bind : rhsBinds rhs acc
    rhsBinds rhs acc = case rhs of
      MClosure _ _ _ _ body _ _ -> exprBinds body acc
      MThunk body -> exprBinds body acc
      MSingleEntry body -> exprBinds body acc
      MConRhs _ _ _ _ -> acc
      MSelector _ _ _ -> acc
    exprBinds expr acc = case expr of
      MCase scrut _ _ alts -> exprBinds scrut (foldr altBinds acc alts)
      MLet _ binds body -> foldr bindBinds (exprBinds body acc) binds
      MLetNoEscape _ binds body -> foldr bindBinds (exprBinds body acc) binds
      MTick _ body -> exprBinds body acc
      MSpeculativeEval _ fast fallback -> exprBinds fast (exprBinds fallback acc)
      MTmcLoop _ _ nil _ _ _ -> exprBinds nil acc
      MSimdCountedLoop _ _ _ body -> exprBinds body acc
      MChargeBytes _ body -> exprBinds body acc
      _ -> acc
    altBinds (MstgAlt _ _ rhs) acc = exprBinds rhs acc

-- Pass 4: tail-modulo-cons loop rewriting.

-- | Detect right-recursive constructor builders (@f xs = case xs of [] ->
-- nil; (y:ys) -> C elem (f ys)@) and rewrite the worker body into a
-- destination-passing 'MTmcLoop' over a dedicated hole cell. The element
-- mapping is lifted into a fresh @$tmcElem@ helper so the loop only names
-- closed functions.
passTmc :: MstgToDo
passTmc = guardedPass (MstgPass "tmc" rewrite)
  where
    -- Fail closed on malformed binder inputs (see 'passPeephole').
    rewrite _ mm
      | malformedBinderInput mm = mm
      | otherwise =
      let table = Map.fromList [(con, (tycon, reps)) | MstgDataCon con tycon _ _ (FieldReps reps) <- mstgDataCons mm]
          names0 = Set.fromList [miName (binderIdent binder) | item <- mstgItems mm, binder <- boundBindersItem item]
          globals = Set.fromList (topIdents mm ++ [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm])
          supply = maxOrd mm + 1
          st0 = TmcState table globals (mstgUnit mm) (mstgName mm) names0 supply
          (items, _) = strictLeft (rewriteItem True) ([], st0) (mstgItems mm)
       in mm {mstgItems = reverse items}
    rewriteItem isTop (acc, st) item = case item of
      MBindGroup rec binds ->
        let (binds2, helpers, st2) = rewriteGroup isTop st binds
         in (MBindGroup (rec || not (null helpers)) (binds2 ++ helpers) : acc, st2)
      MStringItem _ _ -> (item : acc, st)

data TmcState = TmcState
  { tmcTable :: Map.Map MstgIdent (MstgIdent, [MstgRep])
  , tmcGlobals :: Set.Set MstgIdent
  , tmcUnit :: String
  , tmcModule :: String
  , tmcNames :: Set.Set String
  , tmcOrd :: Integer
  }

-- | Process one binding group; nested groups splice helpers into their
-- own group, top-level groups return them for the item.
rewriteGroup :: Bool -> TmcState -> [MstgBind] -> ([MstgBind], [MstgBind], TmcState)
rewriteGroup isTop st binds =
  -- B3: reverse-accumulating fold (linear); order of both outputs is
  -- unchanged from the old @acc ++ [x]@ version.
  let (bindsR, helpersR, st2) = strictLeft (rewriteBind isTop) ([], [], st) binds
      binds2 = reverse bindsR
      helpers2 = reverse helpersR
   in if isTop
        then (binds2, helpers2, st2)
        else (binds2 ++ helpers2, [], st2)

-- | Rewrite one binding; the rewritten bind plus any fresh helpers, with
-- the name\/ord supply threaded through nested expressions.
rewriteBind :: Bool -> ([MstgBind], [MstgBind], TmcState) -> MstgBind -> ([MstgBind], [MstgBind], TmcState)
rewriteBind isTop (acc, helpers, st) (MstgBind binder rhs) =
  case rhs of
    MClosure u c free [param] body tr dd ->
      case matchTmc (tmcTable st) (tmcGlobals st) (binderIdent binder) param body of
        Just match ->
          let (helperIdent, st2) = freshHelper isTop st
              (helper, hole, st3) = buildHelper match helperIdent st2
              body2 = rewrap body (MTmcLoop hole (MVarArg (binderIdent param)) (tmNil match) (tmCons match) helperIdent (binderIdent binder))
              self = MstgBind binder (MClosure u c free [param] body2 tr dd)
              st4 = st3 {tmcNames = Set.insert (miName helperIdent) (tmcNames st3)}
           in (self : acc, helper : helpers, st4)
        Nothing ->
          let (rhs2, st2) = nestedRhs st rhs
           in (MstgBind binder rhs2 : acc, helpers, st2)

    _ ->
      let (rhs2, st2) = nestedRhs st rhs
       in (MstgBind binder rhs2 : acc, helpers, st2)
  where
    nestedRhs stA rhs2 = case rhs2 of
      MClosure u c free args body tr dd ->
        let (body2, _, stB) = nestedExpr stA body
         in (MClosure u c free args body2 tr dd, stB)
      MThunk body ->
        let (body2, _, stB) = nestedExpr stA body
         in (MThunk body2, stB)
      MSingleEntry body ->
        let (body2, _, stB) = nestedExpr stA body
         in (MSingleEntry body2, stB)
      _ -> (rhs2, stA)

-- | Rewrite nested expressions; returns rewritten expr, absorbed helpers
-- (already spliced into their groups), and the threaded state.
nestedExpr :: TmcState -> MstgExpr -> (MstgExpr, [MstgBind], TmcState)
nestedExpr st expr = case expr of
  MCase scrut binder altType alts ->
    let (scrut2, h1, st2) = nestedExpr st scrut
        (alts2, h2, st3) = nestedAlts st2 alts
     in (MCase scrut2 binder altType alts2, h1 ++ h2, st3)
  MLet rec binds body ->
    let (binds2, helpers, st2) = rewriteGroup False st binds
        (body2, h2, st3) = nestedExpr st2 body
        rec2 = rec || not (null helpers)
     in (MLet rec2 (binds2 ++ helpers) body2, h2, st3)
  MLetNoEscape rec binds body ->
    let (binds2, helpers, st2) = rewriteGroup False st binds
        (body2, h2, st3) = nestedExpr st2 body
        rec2 = rec || not (null helpers)
     in (MLetNoEscape rec2 (binds2 ++ helpers) body2, h2, st3)
  MTick tick body ->
    let (body2, h, st2) = nestedExpr st body
     in (MTick tick body2, h, st2)
  MSpeculativeEval budget fast fallback ->
    let (fast2, h1, st2) = nestedExpr st fast
        (fallback2, h2, st3) = nestedExpr st2 fallback
     in (MSpeculativeEval budget fast2 fallback2, h1 ++ h2, st3)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil2, h, st2) = nestedExpr st nil
     in (MTmcLoop hole input nil2 cons elemFn tailFn, h, st2)
  MSimdCountedLoop width idx bound body ->
    let (body2, h, st2) = nestedExpr st body
     in (MSimdCountedLoop width idx bound body2, h, st2)
  MChargeBytes n body ->
    let (body2, h, st2) = nestedExpr st body
     in (MChargeBytes n body2, h, st2)
  _ -> (expr, [], st)

nestedAlts :: TmcState -> [MstgAlt] -> ([MstgAlt], [MstgBind], TmcState)
nestedAlts st [] = ([], [], st)
nestedAlts st (MstgAlt con binders rhs : rest) =
  let (rhs2, h1, st2) = nestedExpr st rhs
      (rest2, h2, st3) = nestedAlts st2 rest
   in (MstgAlt con binders rhs2 : rest2, h1 ++ h2, st3)

topIdents :: MstgModule -> [MstgIdent]
topIdents mm = [binderIdent binder | item <- mstgItems mm, binder <- boundBindersItem item]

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

maxOrd :: MstgModule -> Integer
maxOrd mm = strictMaximumOrdinal [ord | MstgBind binder _ <- allBinds mm, Just ord <- [miOrdinal (binderIdent binder)]]

-- | First unused @$tmcElem@ name by numeric suffix.
firstFresh :: Set.Set String -> Int -> String
firstFresh names k =
  let cand = "$tmcElem" ++ if k == 0 then "" else show k
   in if cand `Set.member` names then firstFresh names (k + 1) else cand

-- | Fresh helper identity: a module global at top level, a fresh local
-- inside @let@ groups (top-level @let@ binders are global by the JSTG
-- scope contract).
freshHelper :: Bool -> TmcState -> (MstgIdent, TmcState)
freshHelper isTop st =
  let base = firstFresh (tmcNames st) 0
   in if isTop
        then (MstgIdent (Just (tmcUnit st)) (Just (tmcModule st)) "v" base Nothing Nothing, st)
        else (localIdent base (tmcOrd st), st {tmcOrd = tmcOrd st + 1})

data TmcMatch = TmcMatch
  { tmNil :: MstgExpr
  , tmCons :: MstgIdent
  , tmElemRhs :: MstgExpr
  , tmElemParam :: MstgBinder
  }

-- | Match the tail-recursive builder shape, returning the nil branch, the
-- cons constructor, and the lifted element expression.
matchTmc :: Map.Map MstgIdent (MstgIdent, [MstgRep]) -> Set.Set MstgIdent -> MstgIdent -> MstgBinder -> MstgExpr -> Maybe TmcMatch
matchTmc table globals self param body = case unwrap body of
  MCase (MVar xs) _ (MAlgAlt _) [alt1, alt2]
    | xs == binderIdent param -> matchAlts (alt1, alt2)
  _ -> Nothing
  where
    matchAlts (MstgAlt (MDataAlt nilC) [] nilE, MstgAlt (MDataAlt consC) [yB, ysB] consE)
      | nilC /= consC = checkTables nilC consC (matchCons yB ysB nilE consC consE)
    matchAlts (MstgAlt (MDataAlt consC) [yB, ysB] consE, MstgAlt (MDataAlt nilC) [] nilE)
      | nilC /= consC = checkTables nilC consC (matchCons yB ysB nilE consC consE)
    matchAlts _ = Nothing
    checkTables nilC consC inner = do
      (_, nilReps) <- Map.lookup nilC table
      (_, consReps) <- Map.lookup consC table
      if not (null nilReps) || length consReps /= 2 then Nothing else inner
    matchCons yB ysB nilE consC consE = case unwrapLets (unwrap consE) of
      (binds, MCon consC2 [MVarArg eV, MVarArg tV])
        | consC2 == consC && length binds == 2 -> do
            elemRhs <- rhsToExpr =<< lookupBind eV binds
            _ <- matchTail ysB tV binds
            if allClosed yB elemRhs then Just (TmcMatch nilE consC elemRhs yB) else Nothing
      _ -> Nothing
    matchTail ysB tV binds = case rhsToExpr =<< lookupBind tV binds of
      Just call | isSelfCall ysB call -> Just ()
      _ -> Nothing
    isSelfCall ysB call = case unwrap call of
      MApp fun [MVarArg ys] -> fun == self && ys == binderIdent ysB
      MPureRecCall fun [MVarArg ys] _ _ -> fun == self && ys == binderIdent ysB
      MDirectCall fun [MVarArg ys] _ -> fun == self && ys == binderIdent ysB
      _ -> False
    lookupBind v binds = case [rhs | MstgBind b rhs <- binds, binderIdent b == v] of
      (rhs : _) -> Just rhs
      [] -> Nothing
    allClosed yB expr =
      freeVarsExprSet expr `Set.isSubsetOf` Set.insert (binderIdent yB) globals
    unwrap expr = case expr of
      MTick _ inner -> unwrap inner
      MChargeBytes _ inner -> unwrap inner
      _ -> expr
    unwrapLets expr = case expr of
      MLet _ binds inner -> (binds, inner)
      MLetNoEscape _ binds inner -> (binds, inner)
      _ -> ([], expr)

-- | Wrapping ticks and charges preserved around a rewritten body.
rewrap :: MstgExpr -> MstgExpr -> MstgExpr
rewrap orig new = case orig of
  MTick tick inner -> MTick tick (rewrap inner new)
  MChargeBytes n inner -> MChargeBytes n (rewrap inner new)
  _ -> new

-- | Bindings (other than function closures) viewed as expressions.
rhsToExpr :: MstgRhs -> Maybe MstgExpr
rhsToExpr rhs = case rhs of
  MThunk body -> Just body
  MSingleEntry body -> Just body
  MClosure _ _ _ [] body _ _ -> Just body
  MConRhs _ con args _ -> Just (MCon con args)
  MSelector field con scrut -> Just (MAllocSelector field con scrut)
  MClosure _ _ _ _ _ _ _ -> Nothing

-- | Build the lifted element helper and a fresh hole binder. The helper
-- takes the original head binder as its parameter, so the lifted body
-- resolves unchanged; remaining free variables were checked global.
buildHelper :: TmcMatch -> MstgIdent -> TmcState -> (MstgBind, MstgBinder, TmcState)
buildHelper match helperIdent st =
  ( MstgBind (MstgBinder helperIdent [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "current" free [tmElemParam match] (tmElemRhs match) Nothing Nothing)
  , MstgBinder (localIdent "tmcHole" (tmcOrd st)) [MstgRep "lifted"] Nothing
  , st {tmcOrd = tmcOrd st + 1}
  )
  where
    free = filter (/= binderIdent (tmElemParam match)) (freeVarsExpr (tmElemRhs match))

-- Pass 5: worker-tier classification.

scalarReps :: [String]
scalarReps = ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "float", "double", "addr"]

-- | Classify self-recursive scalar calls into 'MPureRecCall', unboxed
-- constructors into 'MUnboxedReturn', and heap constructors with the
-- target publication mode. Conserved data constructors (multi-field heap
-- cells such as @(:)@) keep their shape; only their publication barrier
-- reflects the target memory model. Unboxed constructors wider than the
-- target lane budget keep their base 'MCon' form (the target cannot
-- return that many lanes in registers).
passWorkerTier :: MstgToDo
passWorkerTier = guardedPass (MstgPass "worker-tier" classify)
  where
    -- Fail closed on malformed binder inputs (see 'passPeephole').
    classify env mm
      | malformedBinderInput mm = mm
      | otherwise =
      let barrier = tpNeedsPublishBarrier (envProfile env)
          lanes = tpMaxUnboxedLanes (envProfile env)
          repMap = Map.fromList [(binderIdent binder, binderReps binder) | MstgBind binder _ <- allBinds mm]
          conKinds = Set.fromList [con | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mm]
       in mapModuleWorker barrier lanes repMap conKinds mm
    mapModuleWorker barrier lanes repMap conKinds mm =
      mm {mstgItems = map (workerItem barrier lanes repMap conKinds) (mstgItems mm)}
    workerItem barrier lanes repMap conKinds item = case item of
      MBindGroup rec binds -> MBindGroup rec (map (workerBind barrier lanes repMap conKinds) binds)
      MStringItem _ _ -> item
    workerBind barrier lanes repMap conKinds (MstgBind binder rhs) =
      MstgBind binder (workerRhs barrier lanes repMap conKinds (Just (binderIdent binder)) rhs)
    workerRhs barrier lanes repMap conKinds cur rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (workerExpr barrier lanes repMap conKinds cur body) tr dd
      MThunk body -> MThunk (workerExpr barrier lanes repMap conKinds cur body)
      MSingleEntry body -> MSingleEntry (workerExpr barrier lanes repMap conKinds cur body)
      _ -> rhs
    workerExpr barrier2 lanes2 repMap2 conKinds2 cur2 expr = case expr of
      MApp fun args
        | Just fun == cur2 && all (scalarArg repMap2) args ->
            case Map.lookup fun repMap2 of
              -- Saturated tail-call hardening (See Note [W297 Pass
              -- Output Guard]): 'MPureRecCall' carries the callee
              -- result lanes in its reps, and 'MstgLint' refuses
              -- result lanes beyond 'tpMaxUnboxedLanes'. A wide
              -- self-recursive worker (more result lanes than the
              -- target budget) keeps its saturated 'MApp' shape
              -- instead of minting a lint-invalid direct call.
              Just reps
                | length reps <= lanes2 -> MPureRecCall fun args maxPureRecDepth reps
              _ -> expr
      MCon con args
        | con `Set.member` conKinds2 && length args <= lanes2 -> MUnboxedReturn con args
        | con `Set.member` conKinds2 -> MCon con args
        | otherwise -> MAllocCon (if barrier2 then PublishConRef else InitPlain) con args
      MCase scrut binder altType alts ->
        MCase (recur scrut) binder altType
          [MstgAlt con binders (recur rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body ->
        MLet rec (map (workerBind barrier2 lanes2 repMap2 conKinds2) binds) (recur body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (workerBind barrier2 lanes2 repMap2 conKinds2) binds) (recur body)
      MTick tick body -> MTick tick (recur body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (recur fast) (recur fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (recur nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (recur body)
      MChargeBytes n body -> MChargeBytes n (recur body)
      _ -> expr
      where
        recur = workerExpr barrier2 lanes2 repMap2 conKinds2 cur2
    scalarArg _ (MLitArg (NumberLit typ _)) = typ `elem` scalarReps
    scalarArg repMap2 (MVarArg v) = case Map.lookup v repMap2 of
      Just reps -> not (null reps) && all ((`elem` scalarReps) . repSpelling) reps
      Nothing -> False
    scalarArg _ (MLitArg _) = False

-- Pass 6: charge coalescing.

-- | Recompute basic-block heap accounting from scratch: strip every
-- existing 'MChargeBytes', then wrap each closure\/thunk RHS body in a
-- single 'MChargeBytes' covering the allocations directly in its block
-- (constructor cells plus two words per nested binding; nested RHS bodies
-- carry their own charges). Strip-then-recompute is idempotent by
-- construction, so repeated pipelines reach a fixed point.
passChargeCoalesce :: MstgToDo
passChargeCoalesce = guardedPass (MstgPass "charge-coalesce" coalesce)
  where
    -- Fail closed on malformed binder inputs (see 'passPeephole').
    coalesce _ mm
      | malformedBinderInput mm = mm
      | otherwise = mapModuleBinds chargeBind (stripModule mm)
    stripModule = mapModuleExpr stripCharge
    chargeBind (MstgBind binder rhs) = MstgBind binder (chargeRhs rhs)
    chargeRhs rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (chargeBlock body) tr dd
      MThunk body -> MThunk (chargeBlock body)
      MSingleEntry body -> MSingleEntry (chargeBlock body)
      _ -> rhs
    chargeBlock body =
      let w = blockWeight body
       in if w > 0 then MChargeBytes w body else body
    blockWeight expr = case expr of
      MApp _ _ -> 0
      MVar _ -> 0
      MLit _ -> 0
      MCon _ args -> 1 + fromIntegral (length args)
      MOp _ _ _ _ -> 0
      MCase scrut _ _ alts -> blockWeight scrut + sum (map altWeight alts)
      MLet _ binds body -> sum (map bindWeight binds) + blockWeight body
      MLetNoEscape _ binds body -> sum (map bindWeight binds) + blockWeight body
      MTick _ body -> blockWeight body
      MDirectCall _ _ _ -> 0
      MPureRecCall _ _ _ _ -> 0
      MUnboxedReturn _ _ -> 0
      MAllocCon _ _ args -> 1 + fromIntegral (length args)
      MAllocSelector _ _ _ -> 0
      MSpeculativeEval _ fast fallback -> blockWeight fast + blockWeight fallback
      MRegionVirtualCon _ args -> 1 + fromIntegral (length args)
      MTmcLoop _ _ nil _ _ _ -> blockWeight nil + 2
      MManagedSlice _ _ _ -> 0
      MSimdCountedLoop _ _ _ body -> blockWeight body
      MMakeHaskellWeak _ _ _ -> 2
      MChargeBytes _ _ -> 0
    altWeight (MstgAlt _ _ rhs) = blockWeight rhs
    bindWeight (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ _ _ _ -> 2
      MConRhs _ _ args _ -> 1 + fromIntegral (length args)
      MThunk _ -> 2
      MSingleEntry _ -> 2
      MSelector _ _ _ -> 2
    stripCharge expr = case expr of
      MChargeBytes _ body -> body
      _ -> expr

{-
Note [W297 Pass Output Guard]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every 'MstgToDo' in this module is built through 'guardedPass', so no
pass in 'defaultPipeline' (the @--opt-mstg@ \/ @-O1@ \/ @-O2@ tiers) can
turn a boundary-clean module into a lint-dirty one: a pass whose output
fails the same boundary 'runMstgPipeline' enforces (binder shadowing,
binder rep drift, primop literal operand disagreement, broken local
free variables via 'fvClosedErrors', or a lane-budget violation)
degrades to the identity for that module. Skipping an optimization is
semantics-preserving, so the guarded pipeline stays lint-clean over
the whole 207-module boot corpus and 'compileBootArchiveToJarOpt'
never refuses a clean archive because of a later pass.

Two minting sites needed shape gates of their own, because the guard
alone would silently drop otherwise-good rewrites module-wide.
'SaturatedTailCall' hardening: 'passWorkerTier' only mints an
'MPureRecCall' when the callee result lanes fit 'tpMaxUnboxedLanes'
(a wide self-recursive worker keeps its saturated 'MApp'). Selector
promotion only mints an 'MSelector' for a module-known 'FieldReps'
constructor with the field in range (never over an unboxed layout or
an unknown constructor). Inputs that arrive dirty (producer rep
drift in disjoint local scopes, for example) keep the fail-closed
boundary refusal unchanged: the guard never launders them.
See Note [W297 Pass Output Guard] at 'guardedPass'.
-}
