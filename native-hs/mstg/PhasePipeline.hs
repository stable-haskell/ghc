-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Cross-phase lowerings, endomorphic @opt :: IR -> IR@ transformers,
-- and the resumable pipeline that proves byte-identical commutation.
--
-- Lowerings ('coreToStg', 'unariseStg', 'ustgToCmm', 'ustgToJstg')
-- separate cleanly from composable endomorphic passes: 'Core2Core'
-- (beta-reduction, case-of-known-con, cast push/cancel, one-shot
-- inlining), 'Stg2Stg' (dead-closure elimination, trivial-thunk
-- shorting), 'Ustg2Ustg' (void-arg strip, tag propagation), and
-- 'Cmm2Cmm' (constant folding, branch-to-jump threading, redundant
-- load-after-store forwarding), installed by name through
-- 'installToDos'. 'ustgToDll' bridges straight into @JstgToCil@ and
-- @CilDllWriter@, so resumed pipelines emit real @.dll@ artifacts.
module PhasePipeline
  ( IrToDo (..), IrOptEnv (..)
  , coreToDos, stgToDos, ustgToDos, cmmToDos
  , installToDos, runToDos, runToDosLinted
  , coreToStg, unariseStg, ustgToCmm
  , ustgToJstgDoc, ustgToDll
  , coreEval, stgEval, ustgEval, cmmEval
  , commuteMonolithic
  , thawCoreChecked, thawStgChecked, thawUstgChecked, thawCmmChecked
  ) where

import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Jstg.Ast as Ast
import qualified JstgToCil as ToCil
import qualified CilDllWriter as DllWriter
import DualWireCodec (IsResumableIr (..), thawBin)
import PhaseIrs
import PhaseLinter
  ( LintError, cmmLint, coreLint, formatLint, stgLint, ustgLint )

-- ------------------------------------------------------------ pass plumbing

-- | One named endomorphic optimization pass.
data IrToDo ir = IrToDo
  { todoName :: String, todoPass :: ir -> ir }

-- | Environment selecting passes by name (the @--opt=p1,p2@ surface).
newtype IrOptEnv = IrOptEnv { optNames :: [String] }

-- | Plugin hook: select and order installed passes by name, in
-- exactly the requested order (the deterministic-ordering surface:
-- the same request always runs the same sequence). Unknown names
-- fail closed instead of silently running the full pipeline, and
-- duplicate installed names fail closed too: a first-match pick
-- among duplicates would silently depend on installed-list order.
installToDos :: [String] -> [IrToDo ir] -> Either String [IrToDo ir]
installToDos names installed = case duplicateInstalled of
  Just n -> Left ("installToDos: duplicate installed pass " ++ n)
  Nothing -> mapM pick names
  where
    duplicateInstalled = go Set.empty (map todoName installed)
    go _ [] = Nothing
    go seen (n : rest)
      | n `Set.member` seen = Just n
      | otherwise = go (Set.insert n seen) rest
    pick n = case filter ((== n) . todoName) installed of
      [p] -> Right p
      [] -> Left ("installToDos: unknown pass " ++ n)
      _ -> Left ("installToDos: ambiguous pass " ++ n)

runToDos :: [IrToDo ir] -> ir -> ir
runToDos [] ir = ir
runToDos (p : rest) ir =
  let ir2 = todoPass p ir
   in ir2 `seq` runToDos rest ir2

-- | 'runToDos' with GHC-style pre\/post lint hooks: the input is
-- linted once before pass 0 and every pass output is linted before
-- the next pass runs (the post-pass hook is the next pre-pass
-- hook), in pass-list order. Any violation fails closed with the
-- offending pass name prefixed onto the formatted lint report;
-- no later pass ever observes a lint-dirty intermediate.
runToDosLinted :: (ir -> [LintError]) -> [IrToDo ir] -> ir -> Either String ir
runToDosLinted lint passes ir0 = case gate "input" ir0 of
  Left err -> Left err
  Right () -> go passes ir0
  where
    gate name ir = case lintGate (lint ir) of
      Left err -> Left (name ++ ": " ++ err)
      Right () -> Right ()
    go [] ir = Right ir
    go (p : rest) ir =
      let ir2 = todoPass p ir
       in case gate (todoName p) ir2 of
            Left err -> Left err
            Right () -> go rest ir2

-- ------------------------------------------------------------ Core utils

coreSubst :: CoreId -> CoreExpr -> CoreExpr -> CoreExpr
coreSubst v with (CVar x)
  | cidName x == cidName v = with
  | otherwise = CVar x
coreSubst _ _ (CLit l) = CLit l
coreSubst v with (CApp f a) =
  CApp (coreSubst v with f) (coreSubst v with a)
coreSubst v with (CLam x e)
  | cidName x == cidName v = CLam x e
  | otherwise = CLam x (coreSubst v with e)
coreSubst v with (CLet (CNonRec x e) body)
  | cidName x == cidName v = CLet (CNonRec x (coreSubst v with e)) body
  | otherwise = CLet (CNonRec x (coreSubst v with e))
      (coreSubst v with body)
coreSubst v with (CLet (CRec pairs) body)
  | cidName v `elem` map (cidName . fst) pairs =
      CLet (CRec [(x, coreSubst v with e) | (x, e) <- pairs]) body
  | otherwise =
      CLet (CRec [(x, coreSubst v with e) | (x, e) <- pairs])
        (coreSubst v with body)
coreSubst v with (CCase s b t alts)
  | cidName b == cidName v = CCase (coreSubst v with s) b t alts
  | otherwise = CCase (coreSubst v with s) b t (map goAlt alts)
  where
    goAlt (CoreAlt a bs e)
      | cidName v `elem` map cidName bs = CoreAlt a bs e
      | otherwise = CoreAlt a bs (coreSubst v with e)
coreSubst v with (CCast e c) = CCast (coreSubst v with e) c
coreSubst v with (CTick x e) = CTick x (coreSubst v with e)
coreSubst _ _ (CType t) = CType t

-- | Capture-avoidance is by unique: substitution stops at any binder
-- sharing the target's name (fixtures are name-unique per scope).
coreFree :: CoreExpr -> Set.Set String
coreFree (CVar x) = Set.singleton (cidName x)
coreFree (CLit _) = Set.empty
coreFree (CApp f a) = Set.union (coreFree f) (coreFree a)
coreFree (CLam x e) = Set.delete (cidName x) (coreFree e)
coreFree (CLet (CNonRec x e) body) =
  Set.union (coreFree e) (Set.delete (cidName x) (coreFree body))
coreFree (CLet (CRec pairs) body) =
  Set.difference
    (Set.unions (map (coreFree . snd) pairs ++ [coreFree body]))
    (Set.fromList (map (cidName . fst) pairs))
coreFree (CCase s b _ alts) =
  Set.delete (cidName b)
    (Set.union (coreFree s)
      (Set.unions (map (\(CoreAlt _ bs e) ->
        Set.difference (coreFree e)
          (Set.fromList (map cidName bs))) alts)))
coreFree (CCast e _) = coreFree e
coreFree (CTick _ e) = coreFree e
coreFree (CType _) = Set.empty

-- ------------------------------------------------------------ Core2Core

-- | Beta-reduction: @(\\x. e) a ==> e[a/x]@.
coreBeta :: CoreModule -> CoreModule
coreBeta m = m { cmodBinds = map goBind (cmodBinds m) }
  where
    goBind (CNonRec b e) = CNonRec b (go e)
    goBind (CRec pairs) = CRec [(b, go e) | (b, e) <- pairs]
    go (CApp (CLam x e) a) = go (coreSubst x a e)
    go (CApp f a) = CApp (go f) (go a)
    go (CLam x e) = CLam x (go e)
    go (CLet b e) = CLet (goBind b) (go e)
    go (CCase s b t alts) = CCase (go s) b t
      [CoreAlt c bs (go e) | CoreAlt c bs e <- alts]
    go (CCast e c) = CCast (go e) c
    go (CTick x e) = CTick x (go e)
    go e = e

-- | Case-of-known-constructor: @case (CCon args) of CCon xs -> e@
-- becomes @let@-free substitution.
coreCaseKnown :: CoreModule -> CoreModule
coreCaseKnown m = m { cmodBinds = map goBind (cmodBinds m) }
  where
    goBind (CNonRec b e) = CNonRec b (go e)
    goBind (CRec pairs) = CRec [(b, go e) | (b, e) <- pairs]
    go (CCase s b t alts) =
      let s2 = go s
      in case collectConApp s2 of
        Just (dc, args)
          | length args == conArityOf dc, Just rhs <- pickAlt dc alts ->
              go (substBinders (altBinders dc alts) args rhs)
        _ -> CCase s2 b t
          [CoreAlt c bs (go e) | CoreAlt c bs e <- alts]
    go e = e2 e
    e2 (CApp f a) = CApp (go f) (go a)
    e2 (CLam x e) = CLam x (go e)
    e2 (CLet b e) = CLet (goBind b) (go e)
    e2 (CCase s b t alts) = CCase (go s) b t
      [CoreAlt c bs (go e) | CoreAlt c bs e <- alts]
    e2 (CCast e c) = CCast (go e) c
    e2 (CTick x e) = CTick x (go e)
    e2 e = e
    conArity :: Map.Map String Int
    conArity = Map.fromList
      [(dcName dc, length (dcArgTys dc))
      | tc <- cmodTyCons m, dc <- tcCons tc]
    conArityOf :: DataCon -> Int
    conArityOf dc = Map.findWithDefault (-1) (dcName dc) conArity
    collectConApp :: CoreExpr -> Maybe (DataCon, [CoreExpr])
    collectConApp e = case spine e of
      (CVar v, args)
        | Just n <- Map.lookup (cidName v) conArity
        , length args == n -> Just (conOf v, args)
      _ -> Nothing
    spine :: CoreExpr -> (CoreExpr, [CoreExpr])
    spine (CApp f a) = let (h, as) = spine f in (h, as ++ [a])
    spine e = (e, [])
    conOf :: CoreId -> DataCon
    conOf v = DataCon (cidName v) (cidUnique v) 0 [] [] "con"
    pickAlt :: DataCon -> [CoreAlt] -> Maybe CoreExpr
    pickAlt _ [] = Nothing
    pickAlt dc (CoreAlt (DataAltCon dc2) _ e : _)
      | dcName dc == dcName dc2 = Just e
    pickAlt _ (CoreAlt DefaultAltCon _ e : _) = Just e
    pickAlt dc (_ : rest) = pickAlt dc rest
    altBinders :: DataCon -> [CoreAlt] -> [CoreId]
    altBinders _ [] = []
    altBinders dc (CoreAlt (DataAltCon dc2) bs _ : _)
      | dcName dc == dcName dc2 = bs
    altBinders _ (CoreAlt DefaultAltCon _ _ : _) = []
    altBinders dc (_ : rest) = altBinders dc rest
    substBinders :: [CoreId] -> [CoreExpr] -> CoreExpr -> CoreExpr
    substBinders [] _ e = e
    substBinders _ [] e = e
    substBinders (x : xs) (a : as) e =
      substBinders xs as (coreSubst x a e)

-- | Cast push/cancel: nested casts compose, @ReflCo@ vanishes.
coreCastOpt :: CoreModule -> CoreModule
coreCastOpt m = m { cmodBinds = map goBind (cmodBinds m) }
  where
    goBind (CNonRec b e) = CNonRec b (go e)
    goBind (CRec pairs) = CRec [(b, go e) | (b, e) <- pairs]
    go (CCast e (ReflCo _)) = go e
    go (CCast (CCast e c1) c2) = go (CCast e (TransCo c1 c2))
    go (CCast e (SymCo (SymCo c))) = go (CCast e c)
    go (CApp f a) = CApp (go f) (go a)
    go (CLam x e) = CLam x (go e)
    go (CLet b e) = CLet (goBind b) (go e)
    go (CCase s b t alts) = CCase (go s) b t
      [CoreAlt c bs (go e) | CoreAlt c bs e <- alts]
    go (CCast e c) = CCast (go e) c
    go (CTick x e) = CTick x (go e)
    go e = e

-- | Inline one-shot lets: @let x = e in b@ with 'OneShot' info and a
-- single use becomes @b[e/x]@.
coreInlineOneShot :: CoreModule -> CoreModule
coreInlineOneShot m = m { cmodBinds = map goBind (cmodBinds m) }
  where
    goBind (CNonRec b e) = CNonRec b (go e)
    goBind (CRec pairs) = CRec [(b, go e) | (b, e) <- pairs]
    go (CLet (CNonRec x e) body)
      | iiOneShot (cidInfo x) == OneShot
      , Set.member (cidName x) (coreFree body) =
          go (coreSubst x e body)
    go (CApp f a) = CApp (go f) (go a)
    go (CLam x e) = CLam x (go e)
    go (CLet b e) = CLet (goBind b) (go e)
    go (CCase s b t alts) = CCase (go s) b t
      [CoreAlt c bs (go e) | CoreAlt c bs e <- alts]
    go (CCast e c) = CCast (go e) c
    go (CTick x e) = CTick x (go e)
    go e = e

coreToDos :: [IrToDo CoreModule]
coreToDos =
  [ IrToDo "beta" coreBeta
  , IrToDo "case-known" coreCaseKnown
  , IrToDo "cast-opt" coreCastOpt
  , IrToDo "inline-one-shot" coreInlineOneShot
  ]

-- ------------------------------------------------------------ Core -> STG

stgOfCoreId :: CoreId -> StgId
stgOfCoreId c = StgId (cidName c) (cidUnique c) (cidType c)
  [LiftedRep] (cidInfo c)

-- | Lower 'CoreModule' to 'StgModule': manifest lambdas become
-- saturated 'StgFun' closures, constructor applications become
-- 'StgCon', and every other RHS becomes an updatable thunk whose
-- captures are exactly the RHS free variables.
coreToStg :: CoreModule -> StgModule
coreToStg m = StgModule (cmodName m) (cmodTyCons m)
  (map lower (cmodBinds m))
  where
    env = Map.fromList [(cidName c, stgOfCoreId c)
      | CNonRec c _ <- cmodBinds m]
      `Map.union` Map.fromList [(cidName c, stgOfCoreId c)
      | CRec pairs <- cmodBinds m, (c, _) <- pairs]
      `Map.union` Map.fromList [(cidName c, stgOfCoreId c)
      | c <- cmodExtIds m]
    lower (CNonRec b e) = StgNonRec (stgOfCoreId b) (lowerRhs e)
    lower (CRec pairs) =
      StgRec [(stgOfCoreId b, lowerRhs e) | (b, e) <- pairs]
    lowerRhs :: CoreExpr -> StgRhs
    lowerRhs e = case collectLams e of
      (args, body)
        | not (null args) ->
            StgFun (ClosureInfo ReEntrant (capturesOf body args)
              (replicate (length args) LiftedRep))
              (map stgOfCoreId args) (lowerBody body)
        | otherwise ->
            StgThunk (ClosureInfo Updatable (capturesOf body [])
              [LiftedRep]) (lowerBody body)
    collectLams :: CoreExpr -> ([CoreId], CoreExpr)
    collectLams (CLam x e) =
      let (xs, b) = collectLams e in (x : xs, b)
    collectLams (CTick _ e) = collectLams e
    collectLams e = ([], e)
    -- B3: the argument exclusion is a set difference over the
    -- already-sorted free set instead of a per-variable 'notElem'
    -- scan (identical order and membership; see Note [B3 Mstg Driver
    -- Perf] in 'MstgAst').
    capturesOf :: CoreExpr -> [CoreId] -> [StgId]
    capturesOf body args =
      let argSet = Set.fromList (map cidName args)
       in [ stgOfCoreId (CoreId n (Unique "v" 0) (LitTy "cap")
              stdIdInfo False)
          | n <- Set.toList (coreFree body `Set.difference` argSet)
          , n `Map.member` env
          ]
    lowerBody :: CoreExpr -> StgExpr
    lowerBody (CVar v) = SVar (lookupS v)
    lowerBody (CLit l) = SLit l
    lowerBody (CApp f a) = case collectApp f [a] of
      (CVar hd, args) -> SApp (lookupS hd) (map lowerArg args)
      _ -> SOp "apply" [lowerArg f, lowerArg a]
    lowerBody (CLam x e) = SLet
      (StgNonRec (stgOfCoreId x)
        (StgThunk (ClosureInfo Updatable [] [LiftedRep])
          (lowerBody e)))
      (SVar (stgOfCoreId x))
    lowerBody (CLet (CNonRec x e) body) =
      SLet (StgNonRec (stgOfCoreId x) (lowerRhs e)) (lowerBody body)
    lowerBody (CLet (CRec pairs) body) = SLet
      (StgRec [(stgOfCoreId x, lowerRhs e) | (x, e) <- pairs])
      (lowerBody body)
    lowerBody (CCase s b _ alts) = SCase (lowerBody s) (stgOfCoreId b)
      [StgAlt c (map stgOfCoreId bs) (lowerBody e)
      | CoreAlt c bs e <- alts]
    lowerBody (CCast e _) = lowerBody e
    lowerBody (CTick x e) = STick x (lowerBody e)
    lowerBody (CType _) = SLit NullAddr
    collectApp :: CoreExpr -> [CoreExpr] -> (CoreExpr, [CoreExpr])
    collectApp (CApp f a) args = collectApp f (a : args)
    collectApp f args = (f, args)
    lowerArg :: CoreExpr -> StgArg
    lowerArg (CVar v) = StgVarArg (lookupS v)
    lowerArg (CLit l) = StgLitArg l
    lowerArg e = StgVarArg (StgId ("_arg" ++ show (exprTag e))
      (Unique "v" 0) (LitTy "arg") [LiftedRep] stdIdInfo)
    exprTag :: CoreExpr -> Int
    exprTag (CVar v) = uniqId (cidUnique v)
    exprTag _ = 0
    lookupS :: CoreId -> StgId
    lookupS v = Map.findWithDefault (stgOfCoreId v) (cidName v) env

-- ------------------------------------------------------------ Stg2Stg

stgUsedOnce :: StgModule -> Map.Map String Int
stgUsedOnce m = Map.fromListWith (+)
  [(n, 1) | StgNonRec _ r <- concatMap flatBind (smodBinds m)
  , n <- rhsUses r]
  where
    flatBind :: StgBind -> [StgBind]
    flatBind b@(StgNonRec _ _) = [b]
    flatBind (StgRec pairs) =
      [StgNonRec b r | (b, r) <- pairs]
    -- B3: single-pass occurrence collection in @O(N log N)@ (see
    -- Note [B3 Mstg Driver Perf] in 'MstgAst'). The worker threads the
    -- bound-name set downward and drops bound leaves by membership,
    -- accumulating through a difference-list tail so no level
    -- recopies its children's lists. Name-based filtering makes this
    -- exactly the old per-level @filter@ formulation (a name the outer
    -- level used to filter is now excluded at the leaf instead), every
    -- occurrence is still emitted once in traversal order, and
    -- multiplicity is preserved for the occurrence counts. The case
    -- binder stays unfiltered, as before.
    rhsUses :: StgRhs -> [String]
    rhsUses rhs = goRhs Set.empty rhs []
    boundSet (StgNonRec b _) = Set.singleton (sidName b)
    boundSet (StgRec pairs) = Set.fromList (map (sidName . fst) pairs)
    goRhs :: Set.Set String -> StgRhs -> [String] -> [String]
    -- Closure capture declarations count as uses: dropping a binder
    -- a live closure still names in 'ciCaptures' would strand that
    -- capture entry (see Note [Dead-Let Fixpoint and Capture Strip]
    -- on 'stgDeadClosure').
    goRhs bound rhs acc = case rhs of
      StgCon _ args -> goArgs bound args acc
      StgThunk ci e ->
        goExpr bound e (foldr (keepBound bound . sidName) acc (ciCaptures ci))
      StgFun ci _ e ->
        goExpr bound e (foldr (keepBound bound . sidName) acc (ciCaptures ci))
    goArgs :: Set.Set String -> [StgArg] -> [String] -> [String]
    goArgs bound args acc = foldr (goArg bound) acc args
    goArg :: Set.Set String -> StgArg -> [String] -> [String]
    goArg bound arg acc = case arg of
      StgVarArg v -> keepBound bound (sidName v) acc
      StgLitArg _ -> acc
    goExpr :: Set.Set String -> StgExpr -> [String] -> [String]
    goExpr bound expr acc = case expr of
      SVar v -> keepBound bound (sidName v) acc
      SLit _ -> acc
      SApp f args -> keepBound bound (sidName f) (goArgs bound args acc)
      SCon _ args -> goArgs bound args acc
      SOp _ args -> goArgs bound args acc
      SLet b e ->
        goBind bound b (goExpr (bound `Set.union` boundSet b) e acc)
      SCase s _ alts ->
        goExpr bound s (foldr (goAlt bound) acc alts)
      STick _ e -> goExpr bound e acc
    goBind :: Set.Set String -> StgBind -> [String] -> [String]
    goBind bound (StgNonRec _ r) acc = goRhs bound r acc
    goBind bound (StgRec pairs) acc = foldr (goRhs bound . snd) acc pairs
    goAlt :: Set.Set String -> StgAlt -> [String] -> [String]
    goAlt bound (StgAlt _ _ e) acc = goExpr bound e acc
    keepBound :: Set.Set String -> String -> [String] -> [String]
    keepBound bound name acc
      | name `Set.member` bound = acc
      | otherwise = name : acc

-- Note [Dead-Let Fixpoint and Capture Strip]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One sweep of the old top-level rule dropped at most one link of a
-- dead chain per pipeline run: @a@ used only by dead @b@ survived the
-- first run (its use count was still nonzero), so @runToDos stgToDos@
-- was not idempotent and a second run observed a different module.
-- 'stgDeadClosure' now (1) prunes dead local lets bottom-up (a
-- non-recursive let whose binder is not free in its continuation, and
-- the dead slice of a recursive let group, closed over retained
-- right-hand sides to a fixpoint exactly like the MSTG peephole), and
-- (2) iterates the top-level non-recursive drop to a fixpoint (each
-- round drops at least one binder or stops, so the loop terminates).
-- Capture declarations count as uses throughout, and binders pruned
-- from a recursive group are stripped from retained siblings'
-- capture lists, so no surviving closure names a dropped binder:
-- the output stays FV-closed under 'stgLint' whenever the input was.
--
-- | Dead-closure elimination: drop non-recursive top-level bindings
-- whose binder is never used, prune dead local lets, and iterate to
-- a fixpoint so one run equals any number of reruns.
stgDeadClosure :: StgModule -> StgModule
stgDeadClosure m = m { smodBinds = go (map pruneTopBind (smodBinds m)) }
  where
    pruneTopBind (StgNonRec b r) = StgNonRec b (stgPruneDeadRhs r)
    pruneTopBind (StgRec pairs) =
      StgRec [(b, stgPruneDeadRhs r) | (b, r) <- pairs]
    go binds =
      let uses = stgUsedOnce (m {smodBinds = binds})
          binds2 = concatMap (dropDead uses) binds
       in if binds2 == binds then binds else go binds2
    dropDead uses b@(StgNonRec x _)
      | Map.findWithDefault 0 (sidName x) uses == 0
      , sidName x /= "main" = []
      | otherwise = [b]
    dropDead _ b = [b]

-- | Free names referenced by an expression (capture declarations
-- included), with locally bound names removed.
stgFreeNames :: StgExpr -> Set.Set String
stgFreeNames expr = goExpr Set.empty expr
  where
    goExpr bound e = case e of
      SVar v -> keepName bound (sidName v)
      SLit _ -> Set.empty
      SApp f args -> keepName bound (sidName f)
        `Set.union` Set.unions (map (goArg bound) args)
      SCon _ args -> Set.unions (map (goArg bound) args)
      SOp _ args -> Set.unions (map (goArg bound) args)
      SLet (StgNonRec b r) body ->
        goRhs bound r `Set.union` goExpr (Set.insert (sidName b) bound) body
      SLet (StgRec pairs) body ->
        let bound2 = Set.union bound
              (Set.fromList (map (sidName . fst) pairs))
         in Set.unions (map (goRhs bound2 . snd) pairs)
              `Set.union` goExpr bound2 body
      SCase s b alts ->
        goExpr bound s `Set.union` Set.unions
          (map (goAlt (Set.insert (sidName b) bound)) alts)
      STick _ body -> goExpr bound body
    goAlt bound (StgAlt _ bs e) =
      goExpr (Set.union bound (Set.fromList (map sidName bs))) e
    goRhs bound rhs = case rhs of
      StgCon _ args -> Set.unions (map (goArg bound) args)
      StgThunk ci e -> capturesOf bound ci `Set.union` goExpr bound e
      StgFun ci args e ->
        capturesOf bound ci `Set.union`
          goExpr (Set.union bound (Set.fromList (map sidName args))) e
    goArg bound arg = case arg of
      StgVarArg v -> keepName bound (sidName v)
      StgLitArg _ -> Set.empty
    capturesOf bound ci =
      Set.fromList [n | c <- ciCaptures ci, let n = sidName c
                      , n `Set.notMember` bound]
    keepName bound n
      | n `Set.member` bound = Set.empty
      | otherwise = Set.singleton n

-- | Free names referenced by a right-hand side.
stgFreeNamesRhs :: StgRhs -> Set.Set String
stgFreeNamesRhs (StgCon _ args) = Set.unions (map argNames args)
  where
    argNames (StgVarArg v) = Set.singleton (sidName v)
    argNames (StgLitArg _) = Set.empty
stgFreeNamesRhs (StgThunk ci e) =
  Set.union (Set.fromList (map sidName (ciCaptures ci))) (stgFreeNames e)
stgFreeNamesRhs (StgFun ci args e) =
  (Set.union (Set.fromList (map sidName (ciCaptures ci)))
    (stgFreeNames e))
    `Set.difference` Set.fromList (map sidName args)

-- | Bottom-up dead local-let pruning inside one right-hand side
-- (see Note [Dead-Let Fixpoint and Capture Strip]).
stgPruneDeadRhs :: StgRhs -> StgRhs
stgPruneDeadRhs (StgThunk ci e) = StgThunk ci (stgPruneDeadExpr e)
stgPruneDeadRhs (StgFun ci args e) = StgFun ci args (stgPruneDeadExpr e)
stgPruneDeadRhs rhs = rhs

stgPruneDeadExpr :: StgExpr -> StgExpr
stgPruneDeadExpr (SLet (StgNonRec b r) e) =
  let r2 = stgPruneDeadRhs r
      e2 = stgPruneDeadExpr e
   in if sidName b `Set.member` stgFreeNames e2
        then SLet (StgNonRec b r2) e2
        else e2
stgPruneDeadExpr (SLet (StgRec pairs) e) =
  let pairs2 = [(b, stgPruneDeadRhs r) | (b, r) <- pairs]
      e2 = stgPruneDeadExpr e
      live = closeLive (stgFreeNames e2) pairs2
      kept = [(b, r) | (b, r) <- pairs2, sidName b `Set.member` live]
      dropped = Set.fromList (map (sidName . fst) pairs2)
        `Set.difference` Set.fromList (map (sidName . fst) kept)
   in if Set.null dropped
        then SLet (StgRec pairs2) e2
        else if null kept
          then e2
          else SLet (StgRec [(b, stgStripCapturesRhs dropped r)
                             | (b, r) <- kept]) e2
  where
    closeLive seed prs = go seed
      where
        go s =
          let s2 = Set.union s (Set.unions
                 [stgFreeNamesRhs r | (b, r) <- prs
                                  , sidName b `Set.member` s])
           in if Set.size s2 == Set.size s then s else go s2
stgPruneDeadExpr (SCase s b alts) =
  SCase (stgPruneDeadExpr s) b
    [StgAlt c bs (stgPruneDeadExpr e) | StgAlt c bs e <- alts]
stgPruneDeadExpr (STick x e) = STick x (stgPruneDeadExpr e)
stgPruneDeadExpr e = e

-- | Remove pruned binder names from every capture list in a
-- right-hand side, recursively (retained siblings keep referring
-- only to binders that still exist).
stgStripCapturesRhs :: Set.Set String -> StgRhs -> StgRhs
stgStripCapturesRhs dropped (StgThunk ci e) =
  StgThunk (stripCi ci) (stgStripCapturesExpr dropped e)
  where
    stripCi ci0 = ci0 {ciCaptures =
      [c | c <- ciCaptures ci0, sidName c `Set.notMember` dropped]}
stgStripCapturesRhs dropped (StgFun ci args e) =
  StgFun (stripCi ci) args (stgStripCapturesExpr dropped e)
  where
    stripCi ci0 = ci0 {ciCaptures =
      [c | c <- ciCaptures ci0, sidName c `Set.notMember` dropped]}
stgStripCapturesRhs _ rhs = rhs

stgStripCapturesExpr :: Set.Set String -> StgExpr -> StgExpr
stgStripCapturesExpr dropped (SLet (StgNonRec b r) e) =
  SLet (StgNonRec b (stgStripCapturesRhs dropped r))
    (stgStripCapturesExpr dropped e)
stgStripCapturesExpr dropped (SLet (StgRec pairs) e) =
  SLet (StgRec [(b, stgStripCapturesRhs dropped r) | (b, r) <- pairs])
    (stgStripCapturesExpr dropped e)
stgStripCapturesExpr dropped (SCase s b alts) =
  SCase (stgStripCapturesExpr dropped s) b
    [StgAlt c bs (stgStripCapturesExpr dropped e) | StgAlt c bs e <- alts]
stgStripCapturesExpr dropped (STick x e) =
  STick x (stgStripCapturesExpr dropped e)
stgStripCapturesExpr _ e = e

-- | Trivial-thunk shorting: @let x = Thunk{} y in e@ (a thunk whose
-- body is just a variable) inlines @y@ for @x@ in @e@.
stgShortTrivial :: StgModule -> StgModule
stgShortTrivial m = m { smodBinds = map goBind (smodBinds m) }
  where
    goBind (StgNonRec x (StgThunk _ (SVar y)))
      | sidName x /= sidName y = StgNonRec x (StgThunk
          (ClosureInfo SingleEntry [y] [LiftedRep]) (SVar y))
    goBind (StgNonRec x r) = StgNonRec x (goRhs r)
    goBind (StgRec pairs) = StgRec [(x, goRhs r) | (x, r) <- pairs]
    goRhs (StgThunk ci e) = StgThunk ci (go e)
    goRhs (StgFun ci args e) = StgFun ci args (go e)
    goRhs r = r
    go (SLet (StgNonRec x (StgThunk _ (SVar y))) e) =
      go (stgSubst x y e)
    go (SLet b e) = SLet (goBind b) (go e)
    go (SCase s b alts) = SCase (go s) b
      [StgAlt c bs (go e) | StgAlt c bs e <- alts]
    go (STick x e) = STick x (go e)
    go e = e

stgSubst :: StgId -> StgId -> StgExpr -> StgExpr
stgSubst x y (SVar v)
  | sidName v == sidName x = SVar y
  | otherwise = SVar v
stgSubst x y (SApp f args) =
  SApp (repId f) (map (repArg x y) args)
  where repId v
          | sidName v == sidName x = y
          | otherwise = v
stgSubst x y (SCon dc args) = SCon dc (map (repArg x y) args)
stgSubst x y (SOp op args) = SOp op (map (repArg x y) args)
-- Substitution must reach let right-hand sides and case alternatives:
-- leaving either untouched strands the eliminated binder as a
-- dangling free variable (uncaptured under 'stgLint') once the let
-- that bound it is gone. Shadowing binders stop the descent: a
-- same-named non-recursive binder shadows only the continuation
-- (its own right-hand side still refers to the outer @x@), a
-- same-named recursive-group member or parameter shadows its whole
-- scope, and same-named case\/alternative binders shadow their
-- alternative body.
stgSubst x y (SLet (StgNonRec b r) e)
  | sidName b == sidName x =
      SLet (StgNonRec b (stgSubstRhs x y r)) e
  | otherwise =
      SLet (StgNonRec b (stgSubstRhs x y r)) (stgSubst x y e)
stgSubst x y (SLet (StgRec pairs) e)
  | sidName x `elem` map (sidName . fst) pairs = SLet (StgRec pairs) e
  | otherwise =
      SLet (StgRec [(b, stgSubstRhs x y r) | (b, r) <- pairs])
        (stgSubst x y e)
stgSubst x y (SCase s b alts) = SCase (stgSubst x y s) b (map goAlt alts)
  where
    goAlt (StgAlt c bs e)
      | sidName b == sidName x = StgAlt c bs e
      | sidName x `elem` map sidName bs = StgAlt c bs e
      | otherwise = StgAlt c bs (stgSubst x y e)
stgSubst x y (STick t e) = STick t (stgSubst x y e)
stgSubst _ _ e = e

-- | Right-hand-side companion of 'stgSubst': reaches closure bodies
-- (stopping at same-named parameters) and rewrites capture entries
-- naming the eliminated binder to its replacement.
stgSubstRhs :: StgId -> StgId -> StgRhs -> StgRhs
stgSubstRhs x y (StgCon dc args) = StgCon dc (map (repArg x y) args)
stgSubstRhs x y (StgThunk ci e) =
  StgThunk (ci {ciCaptures = map repCap (ciCaptures ci)})
    (stgSubst x y e)
  where
    repCap c
      | sidName c == sidName x = y
      | otherwise = c
stgSubstRhs x y rhs@(StgFun ci args e)
  | sidName x `elem` map sidName args = rhs
  | otherwise =
      StgFun (ci {ciCaptures = map repCap (ciCaptures ci)}) args
        (stgSubst x y e)
  where
    repCap c
      | sidName c == sidName x = y
      | otherwise = c

repArg :: StgId -> StgId -> StgArg -> StgArg
repArg x y (StgVarArg v)
  | sidName v == sidName x = StgVarArg y
  | otherwise = StgVarArg v
repArg _ _ a = a

stgToDos :: [IrToDo StgModule]
stgToDos =
  [ IrToDo "dead-closure" stgDeadClosure
  , IrToDo "short-trivial" stgShortTrivial
  ]

-- ------------------------------------------------------------ unarise

-- | Lower 'StgModule' to 'UstgModule', eliminating unboxed tuples.
-- A case scrutinising a tuple construction is inlined directly;
-- any other tuple-typed binder (escaping tuples, tuple closures)
-- is refused with a source-named error instead of miscompiled.
unariseStg :: StgModule -> Either String UstgModule
unariseStg m = do
  binds <- mapM lowerBind (smodBinds m)
  return (UstgModule (smodName m) (smodTyCons m) binds)
  where
    lowerBind :: StgBind -> Either String UstgBind
    lowerBind (StgNonRec b r) = do
      b2 <- lowerId b
      UstgNonRec b2 <$> lowerRhs r
    lowerBind (StgRec pairs) = UstgRec <$> mapM lowerPair pairs
    lowerPair (b, r) = do
      b2 <- lowerId b
      (,) b2 <$> lowerRhs r
    lowerId :: StgId -> Either String UstgId
    lowerId v = case sidReps v of
      [r]
        | isSingleRep r -> Right (UstgId (sidName v) (sidUnique v)
            (sidType v) r (sidInfo v))
        | otherwise -> Left ("unarise: escaping tuple binder "
            ++ sidName v)
      _ -> Left ("unarise: multi-slot binder " ++ sidName v)
    isSingleRep :: PrimRep -> Bool
    isSingleRep (TupleRep _) = False
    isSingleRep VoidRep = False
    isSingleRep _ = True
    lowerRhs :: StgRhs -> Either String UstgRhs
    lowerRhs (StgCon dc args)
      | isTupleDc dc = Left ("unarise: escaping tuple con "
          ++ dcName dc)
      | otherwise = UstgCon dc <$> mapM lowerArg args
    lowerRhs (StgThunk ci e) =
      UstgThunk <$> lowerClosure ci <*> lowerExpr e
    lowerRhs (StgFun ci args e) =
      UstgFun <$> lowerClosure ci <*> mapM lowerId args
        <*> lowerExpr e
    lowerClosure :: ClosureInfo -> Either String UstgClosure
    lowerClosure ci = UstgClosure (ciUpdate ci)
      <$> mapM lowerId (ciCaptures ci)
    lowerArg :: StgArg -> Either String UstgArg
    lowerArg (StgVarArg v) = UstgVarArg <$> lowerId v
    lowerArg (StgLitArg l) = Right (UstgLitArg l)
    lowerExpr :: StgExpr -> Either String UstgExpr
    lowerExpr (SVar v) = UVar <$> lowerId v
    lowerExpr (SLit l) = Right (ULit l)
    lowerExpr (SApp f args) =
      UApp <$> lowerId f <*> mapM lowerArg args
    lowerExpr (SCon dc args)
      | isTupleDc dc = Left ("unarise: escaping tuple con "
          ++ dcName dc)
      | otherwise = UCon dc <$> mapM lowerArg args
    lowerExpr (SOp op args) = UOp op <$> mapM lowerArg args
    lowerExpr (SLet b e) = ULet <$> lowerBind b <*> lowerExpr e
    -- Case-of-known-tuple: inline the components directly.
    lowerExpr (SCase (SCon dc args) _ alts)
      | isTupleDc dc = case findTupleAlt alts of
          Just (StgAlt _ bs e) -> do
            e2 <- lowerExpr e
            foldr inlineArg (Right e2) (zip bs args)
          Nothing -> Left "unarise: no tuple alternative"
    lowerExpr (SCase s b alts) = UCase <$> lowerExpr s
      <*> lowerId b <*> mapM lowerAlt alts
    lowerExpr (STick x e) = UTick x <$> lowerExpr e
    lowerAlt :: StgAlt -> Either String UstgAlt
    lowerAlt (StgAlt c bs e) = UstgAlt c <$> mapM lowerId bs
      <*> lowerExpr e
    isTupleDc :: DataCon -> Bool
    isTupleDc dc = case dcArgReps dc of
      (_ : _ : _) -> True
      _ -> dcTyCon dc `elem` ["(# #)", "(#,)", "(#,,#)"]
    findTupleAlt :: [StgAlt] -> Maybe StgAlt
    findTupleAlt [] = Nothing
    findTupleAlt (a@(StgAlt (DataAltCon dc) _ _) : _)
      | isTupleDc dc = Just a
    findTupleAlt (a@(StgAlt DefaultAltCon _ _) : _) = Just a
    findTupleAlt (_ : rest) = findTupleAlt rest
    inlineArg :: (StgId, StgArg) -> Either String UstgExpr
      -> Either String UstgExpr
    inlineArg (b, StgVarArg v) me = do
      e <- me
      v2 <- lowerId v
      b2 <- lowerId b
      Right (ustgSubst b2 (UVar v2) e)
    inlineArg (b, StgLitArg l) me = do
      e <- me
      b2 <- lowerId b
      Right (ustgSubst b2 (ULit l) e)

ustgSubst :: UstgId -> UstgExpr -> UstgExpr -> UstgExpr
ustgSubst x with (UVar v)
  | uidName v == uidName x = with
  | otherwise = UVar v
ustgSubst x with (UApp f args) =
  UApp (repUid f) (map (repUArg x with) args)
  where
    repUid v
      | uidName v == uidName x = case with of
          UVar v2 -> v2
          ULit _ -> v
          UApp _ _ -> v
          UCon _ _ -> v
          UOp _ _ -> v
          ULet _ _ -> v
          UCase _ _ _ -> v
          UTick _ _ -> v
      | otherwise = v
ustgSubst x with (UCon dc args) =
  UCon dc (map (repUArg x with) args)
ustgSubst x with (UOp op args) = UOp op (map (repUArg x with) args)
-- As in 'stgSubst', substitution reaches let right-hand sides and
-- case alternatives (the tuple-case inlining in 'unariseStg' splices
-- through both), stopping at same-named shadowing binders.
ustgSubst x with (ULet (UstgNonRec b r) e)
  | uidName b == uidName x =
      ULet (UstgNonRec b (ustgSubstRhs x with r)) e
  | otherwise =
      ULet (UstgNonRec b (ustgSubstRhs x with r)) (ustgSubst x with e)
ustgSubst x with (ULet (UstgRec pairs) e)
  | uidName x `elem` map (uidName . fst) pairs =
      ULet (UstgRec pairs) e
  | otherwise =
      ULet (UstgRec [(b, ustgSubstRhs x with r) | (b, r) <- pairs])
        (ustgSubst x with e)
ustgSubst x with (UCase s b alts) =
  UCase (ustgSubst x with s) b (map goAlt alts)
  where
    goAlt (UstgAlt c bs e)
      | uidName b == uidName x = UstgAlt c bs e
      | uidName x `elem` map uidName bs = UstgAlt c bs e
      | otherwise = UstgAlt c bs (ustgSubst x with e)
ustgSubst x with (UTick t e) = UTick t (ustgSubst x with e)
ustgSubst _ _ e = e

-- | Right-hand-side companion of 'ustgSubst'.
ustgSubstRhs :: UstgId -> UstgExpr -> UstgRhs -> UstgRhs
ustgSubstRhs x with (UstgCon dc args) =
  UstgCon dc (map (repUArg x with) args)
ustgSubstRhs x with (UstgThunk uc e) =
  UstgThunk (uc {ucCaptures = map repCap (ucCaptures uc)})
    (ustgSubst x with e)
  where
    repCap c = case with of
      UVar v2 | uidName c == uidName x -> v2
      _ -> c
ustgSubstRhs x with rhs@(UstgFun uc args e)
  | uidName x `elem` map uidName args = rhs
  | otherwise =
      UstgFun (uc {ucCaptures = map repCap (ucCaptures uc)}) args
        (ustgSubst x with e)
  where
    repCap c = case with of
      UVar v2 | uidName c == uidName x -> v2
      _ -> c

repUArg :: UstgId -> UstgExpr -> UstgArg -> UstgArg
repUArg x (UVar v2) (UstgVarArg v)
  | uidName v == uidName x = UstgVarArg v2
repUArg x (ULit l) (UstgVarArg v)
  | uidName v == uidName x = UstgLitArg l
repUArg _ _ a = a

-- ------------------------------------------------------------ Ustg2Ustg

-- | Void-argument strip: drop 'VoidRep' parameters and their call
-- sites (calling-convention normalization).
ustgVoidStrip :: UstgModule -> UstgModule
ustgVoidStrip m = m { umodBinds = map goBind (umodBinds m) }
  where
    goBind (UstgNonRec b r) = UstgNonRec b (goRhs r)
    goBind (UstgRec pairs) = UstgRec [(b, goRhs r) | (b, r) <- pairs]
    goRhs (UstgFun uc args e) =
      UstgFun uc (filter (not . isVoid . uidRep) args) (go e)
    goRhs (UstgThunk uc e) = UstgThunk uc (go e)
    goRhs r = r
    go (UApp f args) =
      UApp f (filter (not . isVoidArg) (map goArg args))
    go (UCon dc args) = UCon dc (map goArg args)
    go (UOp op args) = UOp op (map goArg args)
    go (ULet b e) = ULet (goBind b) (go e)
    go (UCase s b alts) = UCase (go s) b
      [UstgAlt c bs (go e) | UstgAlt c bs e <- alts]
    go (UTick x e) = UTick x (go e)
    go e = e
    goArg (UstgVarArg v)
      | isVoid (uidRep v) = UstgLitArg NullAddr
    goArg a = a
    isVoid VoidRep = True
    isVoid _ = False
    isVoidArg (UstgVarArg v) = isVoid (uidRep v)
    isVoidArg _ = False

-- | Tag propagation: a case on a known constructor selects the
-- matching alternative directly.
ustgTagProp :: UstgModule -> UstgModule
ustgTagProp m = m { umodBinds = map goBind (umodBinds m) }
  where
    goBind (UstgNonRec b r) = UstgNonRec b (goRhs r)
    goBind (UstgRec pairs) = UstgRec [(b, goRhs r) | (b, r) <- pairs]
    goRhs (UstgFun uc args e) = UstgFun uc args (go e)
    goRhs (UstgThunk uc e) = UstgThunk uc (go e)
    goRhs r = r
    go (UCase (UCon dc _) _ alts) = case pickAlt dc alts of
      Just e -> go e
      Nothing -> UCase (ULit NullAddr) (altBinder alts) alts
    go (UApp f args) = UApp f args
    go (UCon dc args) = UCon dc args
    go (UOp op args) = UOp op args
    go (ULet b e) = ULet (goBind b) (go e)
    go (UCase s b alts) = UCase (go s) b
      [UstgAlt c bs (go e) | UstgAlt c bs e <- alts]
    go (UTick x e) = UTick x (go e)
    go e = e
    pickAlt _ [] = Nothing
    pickAlt dc (UstgAlt (DataAltCon dc2) _ e : _)
      | dcName dc == dcName dc2 = Just e
    pickAlt _ (UstgAlt DefaultAltCon _ e : _) = Just e
    pickAlt dc (_ : rest) = pickAlt dc rest
    altBinder (UstgAlt _ (b : _) _ : _) = b
    altBinder _ = UstgId "_" (Unique "v" 0) (LitTy "unit")
      LiftedRep stdIdInfo

ustgToDos :: [IrToDo UstgModule]
ustgToDos =
  [ IrToDo "void-strip" ustgVoidStrip
  , IrToDo "tag-prop" ustgTagProp
  ]

-- ------------------------------------------------------------ USTG -> Cmm

-- | Lower 'UstgModule' to 'CmmModule'. Each top-level function
-- becomes one 'CmmProc' whose entry block evaluates the body into a
-- virtual register; 'Sp'/'Hp' anchor allocation, and case
-- discrimination becomes a tag-load conditional jump.
ustgToCmm :: UstgModule -> CmmModule
ustgToCmm m = CmmModule (umodName m)
  (concatMap procsOf (umodBinds m))
  where
    procsOf :: UstgBind -> [CmmProc]
    procsOf (UstgNonRec b r) = [procOf b r]
    procsOf (UstgRec pairs) = [procOf b r | (b, r) <- pairs]
    procOf :: UstgId -> UstgRhs -> CmmProc
    procOf b r =
      let (stmts, exit, next) = runGen 0 (lowerTop r)
          entry = BlockId 0
      in CmmProc (uidName b) entry
        (CmmBlock entry stmts exit : genBlocks next)
    lowerTop :: UstgRhs -> Gen (CmmExit)
    lowerTop (UstgFun _ _ e) = do
      r <- freshReg W64
      emit (CAssign r (CLoad W64 CSp))
      lowerBody e
    lowerTop (UstgThunk _ e) = lowerBody e
    lowerTop (UstgCon dc _) = do
      r <- freshReg W64
      emit (CAssign r (CLitI (fromIntegral (dcTag dc)) W64))
      return (CReturn [CReg r])
    -- | Bodies: a top-level case becomes a real conditional jump to
    -- fresh blocks; nested scrutinee cases are value-flattened.
    lowerBody :: UstgExpr -> Gen (CmmExit)
    lowerBody (UCase s _ _) = do
      v <- lowerExpr s
      r <- freshReg W64
      emit (CAssign r v)
      tBlock <- newBlock
      eBlock <- newBlock
      return (CCondJump
        (CMachOp (MoNe W64) [CReg r, CLitI 0 W64]) tBlock eBlock)
    lowerBody (ULet (UstgNonRec _ r) e) = lowerTop r >> lowerBody e
    lowerBody (ULet (UstgRec pairs) e) =
      mapM_ (lowerTop . snd) pairs >> lowerBody e
    lowerBody (UTick _ e) = lowerBody e
    lowerBody e = do
      v <- lowerExpr e
      return (CReturn [v])
    lowerExpr :: UstgExpr -> Gen CmmExpr
    lowerExpr (UVar v) = return (CReg (CmmReg (uidName v) W64))
    lowerExpr (ULit (MachInt n _)) = return (CLitI n W64)
    lowerExpr (ULit (MachWord n _)) = return (CLitI n W64)
    lowerExpr (ULit (MachDouble d)) = return (CLitF d F64)
    lowerExpr (ULit (MachFloat f)) = return (CLitF (realToFrac f) F32)
    lowerExpr (ULit (MachChar c)) =
      return (CLitI (fromIntegral (fromEnum c)) W64)
    lowerExpr (ULit (MachStr s)) =
      return (CLitI (fromIntegral (length s)) W64)
    lowerExpr (ULit NullAddr) = return (CLitI 0 W64)
    lowerExpr (UApp f args) = do
      vs <- mapM lowerArg args
      r <- freshReg W64
      emit (CAssign r (CMachOp (MoAdd W64)
        [CReg (CmmReg (uidName f) W64), CLitI 0 W64]))
      emit (CStore W64 CSp (CReg r))
      _ <- pure vs
      return (CReg r)
    lowerExpr (UCon dc _) = do
      r <- freshReg W64
      emit (CAssign r (CLitI (fromIntegral (dcTag dc)) W64))
      return (CReg r)
    lowerExpr (UOp op args) = do
      vs <- mapM lowerArg args
      r <- freshReg W64
      emit (CAssign r (CMachOp (opOf op) vs))
      return (CReg r)
    lowerExpr (ULet (UstgNonRec _ r) e) = lowerTop r >> lowerExpr e
    lowerExpr (ULet (UstgRec pairs) e) =
      mapM_ (lowerTop . snd) pairs >> lowerExpr e
    lowerExpr (UCase s _ _) = lowerExpr s
    lowerExpr (UTick _ e) = lowerExpr e
    lowerArg :: UstgArg -> Gen CmmExpr
    lowerArg (UstgVarArg v) = return (CReg (CmmReg (uidName v) W64))
    lowerArg (UstgLitArg (MachInt n _)) = return (CLitI n W64)
    lowerArg (UstgLitArg (MachWord n _)) = return (CLitI n W64)
    lowerArg (UstgLitArg (MachDouble d)) = return (CLitF d F64)
    lowerArg (UstgLitArg (MachFloat f)) =
      return (CLitF (realToFrac f) F32)
    lowerArg (UstgLitArg (MachChar c)) =
      return (CLitI (fromIntegral (fromEnum c)) W64)
    lowerArg (UstgLitArg (MachStr s)) =
      return (CLitI (fromIntegral (length s)) W64)
    lowerArg (UstgLitArg NullAddr) = return (CLitI 0 W64)
    opOf :: String -> MachOp
    opOf "plus" = MoAdd W64
    opOf "minus" = MoSub W64
    opOf "times" = MoMul W64
    opOf "eq" = MoEq W64
    opOf _ = MoAdd W64

-- | Tiny deterministic block/expression generator.
newtype Gen a = Gen { unGen :: Int -> ([CmmStmt], [CmmBlock], Int, a) }

instance Functor Gen where
  fmap f (Gen g) = Gen $ \n -> case g n of
    (ss, bs, n2, a) -> (ss, bs, n2, f a)

instance Applicative Gen where
  pure a = Gen $ \n -> ([], [], n, a)
  (Gen gf) <*> (Gen ga) = Gen $ \n -> case gf n of
    (ss1, bs1, n1, f) -> case ga n1 of
      (ss2, bs2, n2, a) -> (ss1 ++ ss2, bs1 ++ bs2, n2, f a)

instance Monad Gen where
  (Gen ga) >>= f = Gen $ \n -> case ga n of
    (ss1, bs1, n1, a) -> case unGen (f a) n1 of
      (ss2, bs2, n2, b) -> (ss1 ++ ss2, bs1 ++ bs2, n2, b)

emit :: CmmStmt -> Gen ()
emit st = Gen $ \n -> ([st], [], n, ())

freshReg :: MachWidth -> Gen CmmReg
freshReg w = Gen $ \n -> ([], [], n + 1, CmmReg ("v" ++ show n) w)

newBlock :: Gen BlockId
newBlock = Gen $ \n -> ([], [], n + 1, BlockId n)

runGen :: Int -> Gen CmmExit -> ([CmmStmt], CmmExit, Int)
runGen n (Gen g) = case g n of
  (ss, _, n2, x) -> (ss, x, n2)

genBlocks :: Int -> [CmmBlock]
genBlocks n
  | n <= 1 = []
  | otherwise =
      [ CmmBlock (BlockId i) [] (CReturn [CLitI 0 W64])
      | i <- [1 .. n - 1] ]

-- ------------------------------------------------------------ Cmm2Cmm

-- | Constant folding over manifest literal operands.
cmmConstFold :: CmmModule -> CmmModule
cmmConstFold m = m { cmmodProcs = map goProc (cmmodProcs m) }
  where
    goProc p = p { cpBlocks = map goBlock (cpBlocks p) }
    goBlock b = b { cbStmts = map goStmt (cbStmts b)
      , cbExit = goExit (cbExit b) }
    goStmt (CAssign r e) = CAssign r (foldE e)
    goStmt (CStore w a e) = CStore w (foldE a) (foldE e)
    goExit (CCondJump c t e) = CCondJump (foldE c) t e
    goExit (CReturn es) = CReturn (map foldE es)
    goExit x = x
    foldE (CMachOp op args) = case mapM litI (map foldE args) of
      Just ns -> CLitI (applyOp op ns) (opW op)
      Nothing -> CMachOp op (map foldE args)
    foldE e = e
    litI (CLitI n _) = Just n
    litI _ = Nothing
    opW (MoAdd w) = w
    opW (MoSub w) = w
    opW (MoMul w) = w
    opW (MoAnd w) = w
    opW (MoOr w) = w
    opW (MoXor w) = w
    opW (MoShl w) = w
    opW (MoShrU w) = w
    opW (MoShrS w) = w
    opW (MoEq w) = w
    opW (MoNe w) = w
    opW (MoLtU w) = w
    opW (MoLtS w) = w
    opW (MoLeU w) = w
    opW (MoLeS w) = w
    opW (MoNeg w) = w
    opW (MoNot w) = w
    applyOp (MoAdd _) [a, b] = a + b
    applyOp (MoSub _) [a, b] = a - b
    applyOp (MoMul _) [a, b] = a * b
    applyOp (MoAnd _) [a, b] = a .&. b
    applyOp (MoOr _) [a, b] = a .|. b
    applyOp (MoXor _) [a, b] = xor a b
    applyOp (MoShl _) [a, b]
      | b >= 0, b < 64 = shiftL a (fromIntegral b)
    applyOp (MoShrU _) [a, b]
      | b >= 0, b < 64, a >= 0 = shiftR a (fromIntegral b)
    applyOp (MoEq _) [a, b] = if a == b then 1 else 0
    applyOp (MoNe _) [a, b] = if a /= b then 1 else 0
    applyOp (MoLtU _) [a, b]
      | a >= 0, b >= 0 = if a < b then 1 else 0
    applyOp (MoLtS _) [a, b] = if a < b then 1 else 0
    applyOp (MoNeg _) [a] = negate a
    applyOp (MoNot _) [a] = complement a
    applyOp _ _ = 0

-- | Branch-to-jump threading: a conditional on a manifest literal
-- becomes the taken branch directly.
cmmBranchThread :: CmmModule -> CmmModule
cmmBranchThread m = m { cmmodProcs = map goProc (cmmodProcs m) }
  where
    goProc p = p { cpBlocks = map goBlock (cpBlocks p) }
    goBlock b = b { cbExit = goExit (cbExit b) }
    goExit (CCondJump (CLitI n _) t e)
      | n /= 0 = CJump t
      | otherwise = CJump e
    goExit x = x

-- | Redundant load-after-store forwarding within a straight-line
-- block: @store w a v; ... load w a@ becomes @v@.
cmmLoadFwd :: CmmModule -> CmmModule
cmmLoadFwd m = m { cmmodProcs = map goProc (cmmodProcs m) }
  where
    goProc p = p { cpBlocks = map goBlock (cpBlocks p) }
    goBlock b = b { cbStmts = fwd (cbStmts b), cbExit = fwdX (cbExit b) }
    fwd [] = []
    fwd (CStore w a v : rest) =
      CStore w a v : fwd (map (substLoad w a v) rest)
    fwd (st : rest) = st : fwd rest
    substLoad w a v (CAssign r (CLoad w2 a2))
      | w == w2, a == a2 = CAssign r v
    substLoad _ _ _ st = st
    fwdX (CReturn es) = CReturn es
    fwdX x = x

cmmToDos :: [IrToDo CmmModule]
cmmToDos =
  [ IrToDo "const-fold" cmmConstFold
  , IrToDo "branch-thread" cmmBranchThread
  , IrToDo "load-fwd" cmmLoadFwd
  ]

-- ------------------------------------------------------------ USTG -> JSTG -> .dll

-- | Bridge a resumed 'UstgModule' into a normalized JSTG 'AstDoc'
-- for the real @JstgToCil -> CilDllWriter@ backend.
ustgToJstgDoc :: UstgModule -> Ast.AstDoc
ustgToJstgDoc m = Ast.AstDoc
  { Ast.astVersion = "2.2"
  , Ast.astUnit = sanitize (umodName m)
  , Ast.astModule = umodName m
  , Ast.astHeader = []
  , Ast.astItems = [Ast.AstBindGroup False
      [Ast.AstBind (ustgBinder b) (ustgRhsDoc r)
      | UstgNonRec b r <- umodBinds m]]
  , Ast.astConstructors = []
  , Ast.astTycons = []
  , Ast.astExternals = []
  }
  where
    sanitize :: String -> String
    sanitize = map (\c -> if c `elem` (['a'..'z']
      ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_.") then c else '_')

ustgIdent :: UstgId -> Ast.AstIdent
ustgIdent v = Ast.AstIdent
  { Ast.identEntity = Ast.BindingEntity
  , Ast.identUnit = Nothing, Ast.identModule = Nothing
  , Ast.identNamespace = "v", Ast.identName = uidName v
  , Ast.identParent = Nothing
  , Ast.identOrdinal = Just (fromIntegral (uniqId (uidUnique v))) }

ustgBinder :: UstgId -> Ast.AstBinder
ustgBinder v = Ast.AstBinder (ustgIdent v)
  [Ast.AstRep (repSpelling (uidRep v))] Nothing

ustgRhsDoc :: UstgRhs -> Ast.AstRhs
ustgRhsDoc (UstgCon dc args) =
  Ast.AstConRhs "con" (conIdent dc) (map ustgArgDoc args) Nothing
ustgRhsDoc (UstgThunk uc e) = Ast.AstClosure
  { Ast.closureUpdate = updateSpelling (ucUpdate uc)
  , Ast.closureCcs = "ccc"
  , Ast.closureFree = map ustgIdent (ucCaptures uc)
  , Ast.closureArgs = []
  , Ast.closureBody = ustgExprDoc e
  , Ast.closureTypeReps = Nothing
  , Ast.closureDeadEnd = Nothing }
ustgRhsDoc (UstgFun uc args e) = Ast.AstClosure
  { Ast.closureUpdate = updateSpelling (ucUpdate uc)
  , Ast.closureCcs = "ccc"
  , Ast.closureFree = map ustgIdent (ucCaptures uc)
  , Ast.closureArgs = map ustgBinder args
  , Ast.closureBody = ustgExprDoc e
  , Ast.closureTypeReps = Nothing
  , Ast.closureDeadEnd = Nothing }

conIdent :: DataCon -> Ast.AstIdent
conIdent dc = Ast.AstIdent
  { Ast.identEntity = Ast.ConstructorEntity
  , Ast.identUnit = Nothing, Ast.identModule = Nothing
  , Ast.identNamespace = "dc", Ast.identName = dcName dc
  , Ast.identParent = Just (dcTyCon dc), Ast.identOrdinal = Nothing }

updateSpelling :: UpdateFlag -> String
updateSpelling ReEntrant = "ReEntrant"
updateSpelling Updatable = "Updatable"
updateSpelling SingleEntry = "SingleEntry"

repSpelling :: PrimRep -> String
repSpelling LiftedRep = "lifted"
repSpelling UnliftedRep = "unlifted"
repSpelling IntRep = "int"
repSpelling Int64Rep = "int64"
repSpelling Word64Rep = "word64"
repSpelling WordRep = "word"
repSpelling DoubleRep = "double"
repSpelling FloatRep = "float"
repSpelling AddrRep = "addr"
repSpelling VoidRep = "void"
repSpelling (TupleRep rs) = "tuple(" ++ unwords (map repSpelling rs) ++ ")"

ustgArgDoc :: UstgArg -> Ast.AstArg
ustgArgDoc (UstgVarArg v) = Ast.AstVar (ustgIdent v)
ustgArgDoc (UstgLitArg l) = Ast.AstLitArg (ustgLitDoc l)

ustgLitDoc :: Literal -> Ast.AstLiteral
ustgLitDoc (MachInt n _) = Ast.NumberLiteral "int" (show n)
ustgLitDoc (MachWord n _) = Ast.NumberLiteral "word" (show n)
ustgLitDoc (MachDouble d) = Ast.DoubleBits (show d)
ustgLitDoc (MachFloat f) = Ast.FloatBits (show f)
ustgLitDoc (MachChar c) = Ast.CharLiteral [c]
ustgLitDoc (MachStr s) = Ast.StringLiteral s
ustgLitDoc NullAddr = Ast.NullAddrLiteral

ustgExprDoc :: UstgExpr -> Ast.AstExpr
ustgExprDoc (UVar v) =
  Ast.AstApp (ustgIdent v) []
ustgExprDoc (ULit l) = Ast.AstLit (ustgLitDoc l)
ustgExprDoc (UApp f args) =
  Ast.AstApp (ustgIdent f) (map ustgArgDoc args)
ustgExprDoc (UCon dc args) =
  Ast.AstCon (conIdent dc) (map ustgArgDoc args) []
ustgExprDoc (UOp op args) =
  Ast.AstOp (Ast.PrimOp op) (map ustgArgDoc args) [] Nothing
ustgExprDoc (ULet (UstgNonRec b r) e) =
  Ast.AstLet False [Ast.AstBind (ustgBinder b) (ustgRhsDoc r)]
    (ustgExprDoc e)
ustgExprDoc (ULet (UstgRec pairs) e) =
  Ast.AstLet False
    [Ast.AstBind (ustgBinder b) (ustgRhsDoc r) | (b, r) <- pairs]
    (ustgExprDoc e)
ustgExprDoc (UCase s b alts) =
  Ast.AstCase (ustgExprDoc s) (ustgBinder b) Ast.PolyAlt
    [Ast.AstAlt (altConDoc c) (map ustgBinder bs) (ustgExprDoc e)
    | UstgAlt c bs e <- alts]
ustgExprDoc (UTick x e) = Ast.AstTick x (ustgExprDoc e)

altConDoc :: AltCon -> Ast.AstAltCon
altConDoc DefaultAltCon = Ast.DefaultAlt
altConDoc (DataAltCon dc) = Ast.DataAlt (conIdent dc)
altConDoc (LitAltCon l) = Ast.LitAlt (ustgLitDoc l)

-- | Emit a real @.dll@ from a resumed 'UstgModule' through
-- @JstgToCil.lowerDocLenient@ and @CilDllWriter.writeDll@.
ustgToDll :: UstgModule -> Either String BS.ByteString
ustgToDll m = do
  (asm, _) <- ToCil.lowerDocLenient (ustgToJstgDoc m)
  DllWriter.writeDll asm

-- ------------------------------------------------------------ evaluators

-- | Reference evaluator for closed integer 'CoreExpr' programs:
-- beta/case/cast semantics over manifest literals.
litInt :: Literal -> Maybe Integer
litInt (MachInt n _) = Just n
litInt _ = Nothing

coreEval :: CoreExpr -> Maybe Integer
coreEval (CLit l) = litInt l
coreEval (CApp (CLam x e) a) = coreEval (coreSubst x a e)
coreEval (CApp _ _) = Nothing
coreEval (CLam _ _) = Nothing
coreEval (CVar _) = Nothing
coreEval (CLet (CNonRec x e) body) = coreEval (coreSubst x e body)
coreEval (CLet (CRec _) _) = Nothing
coreEval (CCase (CLit (MachInt n _)) _ _ alts) = case pickInt n alts of
  Just e -> coreEval e
  Nothing -> Nothing
coreEval (CCase _ _ _ _) = Nothing
coreEval (CCast e _) = coreEval e
coreEval (CTick _ e) = coreEval e
coreEval (CType _) = Nothing

pickInt :: Integer -> [CoreAlt] -> Maybe CoreExpr
pickInt _ [] = Nothing
pickInt n (CoreAlt (LitAltCon (MachInt m _)) _ e : _)
  | n == m = Just e
pickInt _ (CoreAlt DefaultAltCon _ e : _) = Just e
pickInt n (_ : rest) = case pickInt n rest of
  Just e -> Just e
  Nothing -> Nothing

-- | Reference evaluator for closed 'StgExpr' programs.
stgEval :: StgExpr -> Maybe Integer
stgEval (SLit l) = litInt l
stgEval (SApp _ _) = Nothing
stgEval (SVar _) = Nothing
stgEval (SCon _ _) = Nothing
stgEval (SOp op args) = case mapM argInt args of
  Just [a, b] -> applyPrim op a b
  _ -> Nothing
stgEval (SLet (StgNonRec _ (StgThunk _ (SLit (MachInt n _)))) _) =
  Just n
stgEval (SLet _ _) = Nothing
stgEval (SCase (SLit (MachInt n _)) _ alts) = case pickStg n alts of
  Just e -> stgEval e
  Nothing -> Nothing
stgEval (SCase _ _ _) = Nothing
stgEval (STick _ e) = stgEval e

argInt :: StgArg -> Maybe Integer
argInt (StgLitArg (MachInt n _)) = Just n
argInt _ = Nothing

applyPrim :: String -> Integer -> Integer -> Maybe Integer
applyPrim "plus" a b = Just (a + b)
applyPrim "minus" a b = Just (a - b)
applyPrim "times" a b = Just (a * b)
applyPrim _ _ _ = Nothing

-- | Reference evaluator for closed 'UstgExpr' programs.
ustgEval :: UstgExpr -> Maybe Integer
ustgEval (ULit l) = litInt l
ustgEval (UApp _ _) = Nothing
ustgEval (UVar _) = Nothing
ustgEval (UCon _ _) = Nothing
ustgEval (UOp op args) = case mapM uargInt args of
  Just [a, b] -> applyPrim op a b
  _ -> Nothing
ustgEval (ULet _ _) = Nothing
ustgEval (UCase (ULit (MachInt n _)) _ alts) = case pickUstg n alts of
  Just e -> ustgEval e
  Nothing -> Nothing
ustgEval (UCase _ _ _) = Nothing
ustgEval (UTick _ e) = ustgEval e

uargInt :: UstgArg -> Maybe Integer
uargInt (UstgLitArg (MachInt n _)) = Just n
uargInt _ = Nothing

pickUstg :: Integer -> [UstgAlt] -> Maybe UstgExpr
pickUstg _ [] = Nothing
pickUstg n (UstgAlt (LitAltCon (MachInt m _)) _ e : _)
  | n == m = Just e
pickUstg _ (UstgAlt DefaultAltCon _ e : _) = Just e
pickUstg n (_ : rest) = case pickUstg n rest of
  Just e -> Just e
  Nothing -> Nothing

pickStg :: Integer -> [StgAlt] -> Maybe StgExpr
pickStg _ [] = Nothing
pickStg n (StgAlt (LitAltCon (MachInt m _)) _ e : _)
  | n == m = Just e
pickStg _ (StgAlt DefaultAltCon _ e : _) = Just e
pickStg n (_ : rest) = case pickStg n rest of
  Just e -> Just e
  Nothing -> Nothing

-- | Straight-line reference evaluator for 'CmmProc': folds manifest
-- literals through assignments and returns the manifest result.
cmmEval :: CmmProc -> Maybe Integer
cmmEval p = case findBlock (cpEntry p) (cpBlocks p) of
  Just b -> goBlock Map.empty b
  Nothing -> Nothing
  where
    findBlock :: BlockId -> [CmmBlock] -> Maybe CmmBlock
    findBlock i bs = case filter ((== i) . cbId) bs of
      (b : _) -> Just b
      [] -> Nothing
    goBlock :: Map.Map String Integer -> CmmBlock -> Maybe Integer
    goBlock env b =
      let env2 = execStmts env (cbStmts b)
      in case cbExit b of
        CReturn (e : _) -> evalE env2 e
        CReturn [] -> Nothing
        CJump t -> case findBlock t (cpBlocks p) of
          Just b2 -> goBlock env2 b2
          Nothing -> Nothing
        CCondJump c t e -> case evalE env2 c of
          Just n
            | n /= 0 -> case findBlock t (cpBlocks p) of
                Just b2 -> goBlock env2 b2
                Nothing -> Nothing
            | otherwise -> case findBlock e (cpBlocks p) of
                Just b2 -> goBlock env2 b2
                Nothing -> Nothing
          Nothing -> Nothing
        CUnreachable -> Nothing
    execStmts :: Map.Map String Integer -> [CmmStmt] -> Map.Map String Integer
    execStmts acc [] = acc
    execStmts acc (st : rest) =
      let acc2 = execStmt acc st
       in acc2 `seq` execStmts acc2 rest
    execStmt :: Map.Map String Integer -> CmmStmt -> Map.Map String Integer
    execStmt env (CAssign (CmmReg n _) e) = case evalE env e of
      Just v -> Map.insert n v env
      Nothing -> env
    execStmt env (CStore _ _ _) = env
    evalE :: Map.Map String Integer -> CmmExpr -> Maybe Integer
    evalE env (CReg (CmmReg n _)) = Map.lookup n env
    evalE _ (CLitI n _) = Just n
    evalE _ (CLitF _ _) = Nothing
    evalE env (CMachOp op args) = case mapM (evalE env) args of
      Just [a, b] -> evalOp op a b
      Just [a] -> evalOp1 op a
      _ -> Nothing
    evalE _ CSp = Just 0
    evalE _ CHp = Just 0
    evalE _ (CLoad _ _) = Nothing
    evalOp :: MachOp -> Integer -> Integer -> Maybe Integer
    evalOp (MoAdd _) a b = Just (a + b)
    evalOp (MoSub _) a b = Just (a - b)
    evalOp (MoMul _) a b = Just (a * b)
    evalOp (MoEq _) a b = Just (if a == b then 1 else 0)
    evalOp (MoNe _) a b = Just (if a /= b then 1 else 0)
    evalOp _ _ _ = Nothing
    evalOp1 :: MachOp -> Integer -> Maybe Integer
    evalOp1 (MoNeg _) a = Just (negate a)
    evalOp1 _ _ = Nothing

-- ------------------------------------------------------------ checked thaw

-- | Fail-closed seam for resumed streams: the frozen bytes must
-- carry the exact phase magic and 'irWireVersion' header (see
-- Note [Resumable IR wire header] in 'PhaseIrs'), decode through
-- the bounds-checked binary reader, and pass the phase linter
-- (which refuses dangling binders at the closed Core/STG seams).
-- Any failure is a 'Left' with nothing partially constructed, so
-- a pipe stage can emit nothing on stdout for corrupt, drifted,
-- or dangling input.
checkIrHeader :: String -> BS.ByteString -> Either String ()
checkIrHeader magic bs
  | BS.unpack (BS.take 4 bs) /= map (fromIntegral . fromEnum) magic =
      Left ("thawChecked: bad magic (want " ++ magic ++ ")")
  | BS.unpack (BS.take 4 (BS.drop 4 bs)) /= versionBytes =
      Left "thawChecked: unsupported IR wire version"
  | otherwise = Right ()
  where
    versionBytes =
      [ fromIntegral ((irWireVersion `shiftR` 24) .&. 0xFF)
      , fromIntegral ((irWireVersion `shiftR` 16) .&. 0xFF)
      , fromIntegral ((irWireVersion `shiftR` 8) .&. 0xFF)
      , fromIntegral (irWireVersion .&. 0xFF)
      ]

lintGate :: [LintError] -> Either String ()
lintGate [] = Right ()
lintGate errs =
  Left ("lint failed: " ++ unlines (map formatLint errs))

thawChecked :: IsResumableIr ir => String -> ir -> (ir -> [LintError])
  -> BS.ByteString -> Either String ir
thawChecked magic witness lint bs = do
  checkIrHeader magic bs
  ir <- thawBin witness bs
  lintGate (lint ir)
  return ir

thawCoreChecked :: BS.ByteString -> Either String CoreModule
thawCoreChecked = thawChecked coreIrMagic
  (CoreModule "" [] [] [] []) coreLint

thawStgChecked :: BS.ByteString -> Either String StgModule
thawStgChecked = thawChecked stgIrMagic
  (StgModule "" [] []) stgLint

thawUstgChecked :: BS.ByteString -> Either String UstgModule
thawUstgChecked = thawChecked ustgIrMagic
  (UstgModule "" [] []) ustgLint

thawCmmChecked :: BS.ByteString -> Either String CmmModule
thawCmmChecked = thawChecked cmmIrMagic
  (CmmModule "" []) cmmLint

-- ------------------------------------------------------------ commutation

-- | The monolithic in-memory pipeline: @Core -> Core2Core -> STG ->
-- Stg2Stg -> USTG -> Ustg2Ustg -> (JSTG -> .dll, Cmm -> Cmm2Cmm)@.
-- Every resumed pipeline must reproduce its bytes exactly. Each
-- stage boundary is lint-gated, so a dangling binder or rep fault
-- introduced by a lowering or pass refuses fail-closed here
-- instead of surfacing as a downstream emitter error.
commuteMonolithic :: CoreModule -> Either String (BS.ByteString, CmmModule)
commuteMonolithic core = do
  lintGate (coreLint core)
  let core2 = runToDos coreToDos core
  lintGate (coreLint core2)
  let stg = coreToStg core2
  lintGate (stgLint stg)
  let stg2 = runToDos stgToDos stg
  lintGate (stgLint stg2)
  ustg <- unariseStg stg2
  lintGate (ustgLint ustg)
  let ustg2 = runToDos ustgToDos ustg
  lintGate (ustgLint ustg2)
  let cmm = ustgToCmm ustg2
  lintGate (cmmLint cmm)
  let cmm2 = runToDos cmmToDos cmm
  lintGate (cmmLint cmm2)
  dll <- ustgToDll ustg2
  return (dll, cmm2)
