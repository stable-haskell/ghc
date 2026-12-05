-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived MVar-sequencing spine family for compiled Haskell
-- scheduling (MVar-gated @putStrLn@\/@forkIO@\/@takeMVar@\/@putMVar@).
--
-- A sequencing spine is a reentrant lifted closure whose body is a
-- linear nest of single-alternative cases over the observed scheduling
-- vocabulary only:
--
-- * an external lifted call (the @hPutStr2@ shape: external @function@
--   declaration, result cased on @MultiAlt 1@\/@MkSolo#@),
-- * an MVar enter (a local lifted application cased on the source
--   @MVar@ tycon with one @MVar@ alternative binding one unlifted
--   @MVar#@),
-- * one of the admitted primops (@newMVar#@, @takeMVar#@, @putMVar#@,
--   @fork#@) with exact argument and result contracts,
-- * exactly one non-recursive @let@ binding a single-use fork action
--   (a reentrant @VOID@-formal closure capturing only in-scope locals,
--   whose own body is a sub-spine closed by the source @catch#@
--   terminal),
--
-- closed by a tail external\/sibling call, a @MkSolo# ()@ constructor,
-- or the source @catch#@ terminal. Ticks, foreign operations, primcalls,
-- multi-alternative cases, unproven callees and unproven constructor
-- layouts refuse. Every identity (callee, tycon, constructor, sat
-- binder) is proven from the same source document: externals table,
-- constructor\/tycon tables, sibling bindings and lexical scope. No
-- stdout literal, binding name or arity is hardcoded.
module ModuleSchedSeq
  ( SchedScrut (..)
  , SchedSite (..)
  , SchedTail (..)
  , SchedSat (..)
  , schedSeqShape
  , schedSeqSites
  , schedSeqTail
  , schedSeqLayout
  , schedSeqRefs
  , schedSeqValidate
  , schedSeqFormals
  , unitTupleCon
  , walkSites
  , schedSiteFrees
  , schedTailFrees
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. The spine walk in this module threads 'SchedScope' (the
-- bound list plus its prebuilt key set) instead of rescanning the
-- scope per node; continuation frees flow bottom-up (no per-level
-- 'concatMap' re-walk); document externals ride one prebuilt
-- 'SchedDocIndex'; duplicate and fork-action checks are 'Set' probes.
-- 'AstIdent' carries no 'Ord' instance, so all keys ride the exact
-- 'AstIdentKey' tuple.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | Order-preserving dedup over source identities: @O(N log N)@,
-- exact 'nub' output (See Note [B3 Plan Fp Mod Perf]).
ordNubIdent :: [AstIdent] -> [AstIdent]
ordNubIdent = ordNubOn astIdentKey

-- | Scope bundle: bound binders in order plus their prebuilt key set,
-- so membership probes are @O(log N)@ while order is preserved
-- (See Note [B3 Plan Fp Mod Perf]).
data SchedScope = SchedScope
  { scopeBound :: [AstIdent]
  , scopeSet :: Set.Set AstIdentKey
  } deriving (Eq, Show)

-- | Build the scope bundle in one linear pass
-- (See Note [B3 Plan Fp Mod Perf]).
scopeFrom :: [AstIdent] -> SchedScope
scopeFrom bound = SchedScope bound (Set.fromList (map astIdentKey bound))

-- | Extend the bundle by one binder: @O(log N)@
-- (See Note [B3 Plan Fp Mod Perf]).
extendScope :: SchedScope -> AstIdent -> SchedScope
extendScope scope ident =
  SchedScope (ident : scopeBound scope) (Set.insert (astIdentKey ident) (scopeSet scope))

-- | Extend the bundle by several binders in order
-- (See Note [B3 Plan Fp Mod Perf]).
extendScopeList :: SchedScope -> [AstIdent] -> SchedScope
extendScopeList scope idents =
  SchedScope (idents ++ scopeBound scope)
    (Set.union (scopeSet scope) (Set.fromList (map astIdentKey idents)))

-- | Key set of the closure formals (arity-bounded): membership probes
-- are @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
formalSet :: [AstBinder] -> Set.Set AstIdentKey
formalSet formals = Set.fromList (map (astIdentKey . binderIdent) formals)

-- | One document-externals row for the spine vocabulary.
data SchedExtRow = SchedExtRow
  { serArity :: Integer
  , serLf :: String
  , serReps :: Maybe [AstRep]
  , serDead :: Maybe Bool
  } deriving (Eq, Show)

-- | Prebuilt document-externals index: one linear pass over
-- 'astExternals'; per-node declaration checks are @O(log N)@ probes
-- instead of per-node list rebuilds plus linear scans
-- (See Note [B3 Plan Fp Mod Perf]).
newtype SchedDocIndex = SchedDocIndex
  { sdiRows :: Map.Map AstIdentKey [SchedExtRow]
  } deriving (Eq, Show)

-- | Build the externals index in one linear pass
-- (See Note [B3 Plan Fp Mod Perf]).
schedDocIndexOf :: AstDoc -> SchedDocIndex
schedDocIndexOf doc = SchedDocIndex
  (Map.fromListWith (++) [(astIdentKey target, [SchedExtRow arity lf reps dead]) | AstExternal target arity lf _ reps dead <- astExternals doc])

-- | The void state token is never a reachability edge and is admitted
-- in no table; it is filtered wherever references are collected.
voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

-- | Full binding identity: global names only. Locals (no unit\/module)
-- never classify, so a local can never masquerade as a callee.
schedKey :: AstIdent -> Maybe LM.Identity
schedKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
schedKey _ = Nothing

-- | The unit VALUE is a lifted binding-entity worker (a nullary
-- static), proven by its unique arity-0 external @constructor@
-- declaration, never a bare constructor entity. The frontend
-- materializes @()@\/@True@ actuals as such workers.
mvarTycon, mvarCon, soloCon, unitCon, unitTupleCon :: AstIdent
mvarTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.MVar")
  "t" "MVar" Nothing Nothing
mvarCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.MVar")
  "d" "MVar" Nothing Nothing
soloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
unitTupleCon = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

-- | A nullary lifted worker used as a value actual: full binding
-- identity plus the unique arity-0 external @constructor@ row. The
-- declaration check rides the prebuilt externals index (@O(log N)@;
-- See Note [B3 Plan Fp Mod Perf]).
unitWorker :: SchedDocIndex -> AstIdent -> Either String ()
unitWorker sdi unit = do
  unless (schedKey unit /= Nothing) (Left "scheduling unit actual lacks a full source identity")
  unless (case [extRow | extRow@(SchedExtRow _ _ (Just [AstRep "lifted"]) dead) <- Map.findWithDefault [] (astIdentKey unit) (sdiRows sdi),
      dead /= Just True] of
      [SchedExtRow 0 lf _ _] -> lf == "constructor" || lf == "con-worker"
      _ -> False)
    (Left "scheduling unit actual lacks a unique lifted nullary constructor declaration")
-- | Solo# tycon proving the unboxed-product case binder contract.
soloTycon :: AstIdent
soloTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Solo#" Nothing Nothing
unitTycon :: AstIdent
unitTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Unit#" Nothing Nothing

-- | One classified spine suspension: the source case, its binder, the
-- alternative contract it proved, the classified scrutinee, the locals
-- saved across its suspension, and its incoming REF lane count (0 for
-- @VOID@ primops, 1 otherwise; this family carries no INT words).
data SchedSite = SchedSite
  { schedCase :: AstExpr
  , schedBinder :: AstBinder
  , schedScrut :: SchedScrut
  , schedSaved :: [AstIdent]
  , schedIncomingR :: Int
  } deriving (Eq, Show)

-- | The admitted scrutinee vocabulary. External calls name their
-- source callee; MVar enters name the entered local; primops name the
-- exact primop with its source arguments; sat lets name the bound
-- action closure with its validated body sites.
data SchedScrut
  = ScrutExtCall AstIdent [AstArg]
  | ScrutMVarEnter AstIdent
  | ScrutPrimop String [AstArg] [AstRep]
  | ScrutLetSat SchedSat [SchedSite] SchedTail
  deriving (Eq, Show)

-- | Spine terminals: a tail call (external or sibling application), a
-- void unboxed return, or the source @catch#@ terminal closing a fork
-- action (action local, handler global, void token).
data SchedTail
  = TailCall AstIdent [AstArg]
  | TailCon
  | TailCatch AstIdent AstIdent
  deriving (Eq, Show)

-- | Broad gate: a unique reentrant lifted closure over VOID\/lifted
-- formals whose body validates as a sequencing spine.
schedSeqShape :: AstDoc -> LM.Identity -> Bool
schedSeqShape doc ident =
  either (const False) (const True) (schedSeqSites doc ident)

-- | Full site derivation: source lookup, closure contract, spine walk,
-- liveness. Saved lanes are free variables of each site's continuation
-- (later sites, sat sub-spines, terminal) bound before the site. Depth
-- bounds sat nesting: the top spine (0) and a sat body (1) may bind one
-- sat action; deeper nesting refuses.
schedSeqSites :: AstDoc -> LM.Identity -> Either String [SchedSite]
schedSeqSites doc ident = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  schedSeqValidate doc rhs
  (sites, _) <- walkSites doc 0 (map binderIdent (spineArgs rhs)) (spineArgs rhs) (spineBody rhs)
  checkForkActions sites
  pure sites

-- | The validated closure formals of a spine binding: the in-scope
-- roots the parent supplies alongside site binders when resolving
-- sat capture environments.
schedSeqFormals :: AstDoc -> LM.Identity -> Either String [AstBinder]
schedSeqFormals doc ident = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  schedSeqValidate doc rhs
  pure (spineArgs rhs)

-- | Shared spine walker: single-alternative cases, at most one sat let
-- per level (depth < 2), terminals. The @catch#@ terminal closes only a
-- sat body (depth >= 1); the top spine closes by call or void return.
-- The scope bundle and document-externals index are built once per
-- entry; continuation frees flow bottom-up, so no level re-walks its
-- continuation (See Note [B3 Plan Fp Mod Perf]).
walkSites :: AstDoc -> Int -> [AstIdent] -> [AstBinder] -> AstExpr
  -> Either String ([SchedSite], SchedTail)
walkSites doc depth bound formals expr = do
  (sites, tailV, _) <- walkSitesIn doc depth (scopeFrom bound) (schedDocIndexOf doc) formals expr
  pure (sites, tailV)

-- | Internal walker: like 'walkSites', but threads the scope bundle
-- and document index and additionally returns the frees of the
-- walked sites plus terminal, so each parent reads its continuation
-- frees in @O(1)@ instead of re-walking the continuation spine.
walkSitesIn :: AstDoc -> Int -> SchedScope -> SchedDocIndex -> [AstBinder] -> AstExpr
  -> Either String ([SchedSite], SchedTail, [AstIdent])
walkSitesIn doc depth scope sdi formals expr = case expr of
  AstCase scrut binder typ [alt@(AstAlt _ _ rhs)] -> do
    scrutinee <- classifyScrutinee doc scope sdi formals scrut binder typ alt
    checkAltContract doc scrutinee binder typ alt
    let scope' = extendScopeList scope (binderIdent binder : altBindersOf alt)
    (rest, tailV, contFrees) <- walkContIn doc depth scope' sdi formals rhs
    let contSet = Set.fromList (map astIdentKey contFrees)
        keep = [v | v <- scopeBound scope, Set.member (astIdentKey v) contSet]
        -- An entered local whose case binder stays live must itself be
        -- saved: the resume aliases the case binder from its slot after
        -- the pops, which is only valid for a restored saved ref.
        saved = case scrutinee of
          ScrutMVarEnter v
            | Set.member (astIdentKey (binderIdent binder)) contSet
            , Set.member (astIdentKey v) (scopeSet scope) -> ordNubIdent (v : keep)
          _ -> ordNubIdent keep
        mySite = SchedSite expr binder scrutinee saved (incomingOf scrutinee)
    pure (mySite : rest, tailV, schedSiteFrees mySite ++ contFrees)
  AstLet False [bind] body -> do
    unless (depth < 2) (Left "scheduling sat action nests beyond one sat let")
    (sat, sub, tailV) <- classifySat doc (depth + 1) scope sdi bind
    let scope' = extendScope scope (schedSatBinder sat)
    (rest, tailV', contFrees) <- walkContIn doc depth scope' sdi formals body
    let contSet = Set.fromList (map astIdentKey contFrees)
        saved = ordNubIdent [v | v <- scopeBound scope, Set.member (astIdentKey v) contSet]
        mySite = SchedSite expr (satBinderOf bind) (ScrutLetSat sat sub tailV) saved 1
    pure (mySite : rest, tailV', schedSiteFrees mySite ++ contFrees)
  _ -> Left "scheduling spine allows only single-alternative cases and one sat let"

-- | A case or sat-let continuation is usually a further spine, but a
-- sat-let body may close its sub-spine directly with the source
-- terminal (the production capture ends the nested fork action on a
-- bare @catch#@ application). The top-level closure body stays
-- strict: only cases and lets open a spine there.
walkContIn :: AstDoc -> Int -> SchedScope -> SchedDocIndex -> [AstBinder] -> AstExpr
  -> Either String ([SchedSite], SchedTail, [AstIdent])
walkContIn doc depth scope sdi formals expr = case expr of
  AstCase{} -> walkSitesIn doc depth scope sdi formals expr
  AstLet{} -> walkSitesIn doc depth scope sdi formals expr
  _ -> do
    t <- classifyTail depth scope sdi formals expr
    pure ([], t, schedTailFrees t)

-- | Free variables of a site subtree: saved lanes plus scrutinee
-- frees (whole subtree for sat lets). Lowering uses these to bind
-- only live result lanes.
schedSiteFrees :: SchedSite -> [AstIdent]
schedSiteFrees site = schedSaved site ++ schedScrutFrees (schedScrut site)

schedScrutFrees :: SchedScrut -> [AstIdent]
schedScrutFrees (ScrutExtCall _ args) = schedArgFrees args
schedScrutFrees (ScrutMVarEnter v) = [v]
schedScrutFrees (ScrutPrimop _ args _) = schedArgFrees args
schedScrutFrees (ScrutLetSat sat sub tailV) =
  schedSatBinder sat : concatMap schedSiteFrees sub ++ schedTailFrees tailV

schedTailFrees :: SchedTail -> [AstIdent]
schedTailFrees (TailCall _ args) = schedArgFrees args
schedTailFrees TailCon = []
schedTailFrees (TailCatch action handler) = [action, handler]

schedArgFrees :: [AstArg] -> [AstIdent]
schedArgFrees args = [v | AstVar v <- args, v /= voidIdent]

-- | The spine terminal after the last site.
schedSeqTail :: AstDoc -> LM.Identity -> Either String SchedTail
schedSeqTail doc ident = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  schedSeqValidate doc rhs
  (sites, tailV) <- walkSites doc 0 (map binderIdent (spineArgs rhs)) (spineArgs rhs) (spineBody rhs)
  checkForkActions sites
  pure tailV

-- | Every @fork#@ action must be a sat binder of the same spine
-- (parent or nested sub-spine): the action value is born in this
-- spine, never invented or imported.
checkForkActions :: [SchedSite] -> Either String ()
checkForkActions sites = mapM_ check (concatMap forkActions sites)
  where
    forkActions site = case schedScrut site of
      ScrutPrimop "fork#" [AstVar action, _] _ -> [action]
      ScrutLetSat _ sub _ -> concatMap forkActions sub
      _ -> []
    sats site = case schedScrut site of
      ScrutLetSat sat sub _ -> schedSatBinder sat : concatMap sats sub
      _ -> []
    boundSet = Set.fromList (map astIdentKey (concatMap sats sites))
    check action = unless (Set.member (astIdentKey action) boundSet)
      (Left "scheduling fork# action is not a sat binder of this spine")

-- | Dense physical layout: one triple per site in spine order (parent
-- sites first, sat sub-spine sites appended in encounter order), then
-- every sat sub-spine layout in the same order.
schedSeqLayout :: AstDoc -> LM.Identity -> Either String [(Int, Int, Int)]
schedSeqLayout doc ident = do
  sites <- schedSeqSites doc ident
  pure (concatMap flatten sites)
  where
    flatten site = case schedScrut site of
      ScrutLetSat _ sub _ ->
        (schedIncomingR site, length (schedSaved site), 0)
          : concatMap flatten sub
      _ -> [(schedIncomingR site, length (schedSaved site), 0)]

-- | Global references: external\/sibling callees, constructor values
-- and primop operands across spine, sat sub-spines and terminal. The
-- void token is filtered; locals never classify.
schedSeqRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
schedSeqRefs doc ident = do
  sites <- schedSeqSites doc ident
  tailV <- schedSeqTail doc ident
  pure (ordNubOn LM.identityKey (concatMap siteRefs sites ++ tailRefs tailV))
  where
    siteRefs site = case schedScrut site of
      ScrutExtCall fun args -> funRef fun ++ concatMap argRef args
      ScrutMVarEnter _ -> []
      ScrutPrimop _ args _ -> concatMap argRef args
      ScrutLetSat _ sub subTail ->
        ordNubOn LM.identityKey (concatMap siteRefs sub ++ tailRefs subTail)
    tailRefs (TailCall fun args) = funRef fun ++ concatMap argRef args
    tailRefs TailCon = maybe [] (: []) (schedKey unitTupleCon)
    tailRefs (TailCatch _ handler) = funRef handler
    funRef fun = maybe [] (: []) (schedKey fun)
    argRef (AstVar v) | v == voidIdent = []
    argRef (AstVar v) = maybe [] (: []) (schedKey v)
    argRef (AstLitArg _) = []

-- | Closure-level contract plus full spine validation: formal and
-- result representations, then the structural walk.
schedSeqValidate :: AstDoc -> AstRhs -> Either String ()
schedSeqValidate doc rhs = case rhs of
  AstClosure update _ _ args body reps _ -> do
    unless (update == "reentrant") (Left "scheduling spine entry is not reentrant")
    unless (all (\b -> binderReps b == [] || binderReps b == [AstRep "lifted"]) args)
      (Left "scheduling spine formals are outside the VOID/lifted contract")
    unless (reps == Just [AstRep "lifted"])
      (Left "scheduling spine result is not one lifted reference")
    (sites, _) <- walkSites doc 0 (map binderIdent args) args body
    checkForkActions sites
  _ -> Left "scheduling spine entry is not a closure"

incomingOf :: SchedScrut -> Int
incomingOf (ScrutPrimop name _ _) | name == "putMVar#" = 0
incomingOf (ScrutLetSat _ _ _) = 1
incomingOf _ = 1

altBindersOf :: AstAlt -> [AstIdent]
altBindersOf (AstAlt _ bs _) = map binderIdent bs

satBinderOf :: AstBind -> AstBinder
satBinderOf (AstBind b _) = b

-- | The fork-action closure named by a sat let, with its validated
-- sub-spine sites and terminal. The free list and the single VOID
-- formal travel with the binder so capture planning (Pap environment
-- vectors, private FUNCTION Info rows) never re-derives scope: the
-- incoming physical lanes are the free environment plus the erased
-- VOID formal, while the source formal arity stays one.
data SchedSat = SchedSat
  { schedSatBinder :: AstIdent
  , schedSatFree :: [AstIdent]
  , schedSatFormal :: AstBinder
  } deriving (Eq, Show)

-- | One sat let: exactly one non-recursive binding of a reentrant
-- single-@VOID@-formal closure capturing only in-scope locals, whose
-- body is a sub-spine walked at the next depth (so the sub-spine may
-- itself bind one sat action, and its terminal may be the source
-- @catch#@ naming the inner action).
classifySat :: AstDoc -> Int -> SchedScope -> SchedDocIndex -> AstBind
  -> Either String (SchedSat, [SchedSite], SchedTail)
classifySat doc depth scope sdi (AstBind binder rhs) = do
  unless (binderReps binder == [AstRep "lifted"] && validLocal (binderIdent binder))
    (Left "scheduling sat binder is not a lifted source local")
  case rhs of
    AstClosure update _ free args body reps _ -> do
      unless (update == "reentrant") (Left "scheduling sat closure is not reentrant")
      formal <- case args of
        [one] | binderReps one == [], isSatFormal (binderIdent one) -> pure one
        _ -> Left "scheduling sat closure takes exactly one VOID formal"
      unless (reps == Just [AstRep "lifted"])
        (Left "scheduling sat closure result is not one lifted reference")
      unless (all (`Set.member` scopeSet scope) (map astIdentKey free))
        (Left "scheduling sat closure captures outside the spine scope")
      let scope' = extendScopeList scope [binderIdent formal, binderIdent binder]
      (sub, tailV, _) <- walkSitesIn doc depth scope' sdi [formal] body
      pure (SchedSat (binderIdent binder) free formal, sub, tailV)
    _ -> Left "scheduling sat binding is not a closure"

-- | Scrutinee classification against the admitted vocabulary.
classifyScrutinee :: AstDoc -> SchedScope -> SchedDocIndex -> [AstBinder] -> AstExpr -> AstBinder -> AstAltType -> AstAlt
  -> Either String SchedScrut
classifyScrutinee doc scope sdi formals scrut binder typ alt = case scrut of
  AstApp fun args
    | null args, schedKey fun == Nothing -> do
        unless (Set.member (astIdentKey fun) (scopeSet scope) || Set.member (astIdentKey fun) (formalSet formals))
          (Left "scheduling MVar enter names nothing in scope")
        unless (binderReps binder == [AstRep "lifted"])
          (Left "scheduling MVar enter binder is not lifted")
        case typ of
          AlgAlt tycon | tycon == mvarTycon -> case alt of
            AstAlt (DataAlt con) [field] _
              | con == mvarCon, binderReps field == [AstRep "unlifted"]
              , validLocal (binderIdent field) -> do
                validateMVarLayout doc
                pure (ScrutMVarEnter fun)
            _ -> Left "scheduling MVar alternative does not bind one MVar# field"
          _ -> Left "scheduling MVar enter is not over the source MVar tycon"
    | otherwise -> do
        unless (schedKey fun /= Nothing)
          (Left "scheduling call target lacks a full source identity")
        unless (all argOk args) (Left "scheduling call argument is outside the lifted/global/void contract")
        case [row | row <- Map.findWithDefault [] (astIdentKey fun) (sdiRows sdi)] of
          [SchedExtRow arity lf (Just [AstRep "lifted"]) _]
            | lf == "function", arity == toInteger (length args) ->
                pure (ScrutExtCall fun args)
          _ -> Left "scheduling call target lacks a unique lifted external function declaration"
  AstOp (PrimOp name) args reps _ -> classifyPrimop sdi name args reps
  AstOp _ _ _ _ -> Left "scheduling primcall and foreign operations are outside the spine"
  _ -> Left "scheduling scrutinee is outside the admitted vocabulary"
  where
    formalKeys = formalSet formals
    argOk (AstVar v) | v == voidIdent = True
    argOk (AstVar v) = Set.member (astIdentKey v) (scopeSet scope)
      || Set.member (astIdentKey v) formalKeys
      || schedKey v /= Nothing
    argOk (AstLitArg _) = False

-- | Exact primop contracts: names, arities, operand shapes, result
-- representations. @fork#@ additionally requires its action operand to
-- be a sat binder of this spine (checked at the spine level: the
-- operand must be bound in scope and no global may masquerade as it).
-- The @putMVar#@ unit actual is the source @()@ worker, proven by its
-- external nullary declaration as well as its identity.
classifyPrimop :: SchedDocIndex -> String -> [AstArg] -> [AstRep] -> Either String SchedScrut
classifyPrimop sdi name args reps = case name of
  "newMVar#" -> do
    unless (args == [AstVar voidIdent] && reps == [AstRep "unlifted"])
      (Left "newMVar# takes only the void token and returns one MVar#")
    pure (ScrutPrimop name args reps)
  "takeMVar#" -> case args of
    [AstVar mvar, AstVar tok]
      | tok == voidIdent, validLocal mvar ->
        unless (reps == [AstRep "lifted"])
          (Left "takeMVar# returns one lifted reference")
          >> pure (ScrutPrimop name args reps)
    _ -> Left "takeMVar# takes one MVar# and the void token"
  "putMVar#" -> case args of
    [AstVar mvar, AstVar unit, AstVar tok]
      | validLocal mvar, unit == unitTupleCon, tok == voidIdent -> do
          unitWorker sdi unit
          unless (null reps)
            (Left "putMVar# returns VOID")
          pure (ScrutPrimop name args reps)
    _ -> Left "putMVar# takes one MVar#, the unit worker and the void token"
  "fork#" -> case args of
    [AstVar action, AstVar tok]
      | tok == voidIdent, validLocal action ->
        unless (reps == [AstRep "unlifted"])
          (Left "fork# returns one ThreadId#")
          >> pure (ScrutPrimop name args reps)
    _ -> Left "fork# takes one action closure and the void token"
  _ -> Left "scheduling primop is outside the admitted set"

-- | Alternative contract per scrutinee kind: unboxed @MkSolo#@\/
-- @(##)@ products with exact binder shapes, or the proven @MVar@
-- field pattern.
checkAltContract :: AstDoc -> SchedScrut -> AstBinder -> AstAltType -> AstAlt
  -> Either String ()
checkAltContract doc scrutinee binder typ alt = case scrutinee of
  ScrutMVarEnter _ -> pure ()
  ScrutLetSat _ _ _ -> case (typ, alt) of
    (MultiAlt 1, AstAlt (DataAlt con) [field] _)
      | con == soloCon, binderReps field == [AstRep "lifted"]
      , validLocal (binderIdent field) -> validateSoloLayout doc
    _ -> Left "scheduling sat result needs one lifted MkSolo# alternative"
  ScrutPrimop name _ _ -> case name of
    "putMVar#" -> case (typ, alt) of
      (MultiAlt 0, AstAlt (DataAlt con) [] _)
        | con == unitCon -> validateUnitLayout doc binder
      _ -> Left "scheduling putMVar# needs the void (##) alternative"
    "newMVar#" -> checkUnboxedAlt binder typ alt "newMVar#"
    "takeMVar#" -> checkLiftedAlt binder typ alt "takeMVar#"
    "fork#" -> checkUnboxedAlt binder typ alt "fork#"
    _ -> Left "scheduling primop is outside the admitted set"
  ScrutExtCall _ _ -> checkLiftedAlt binder typ alt "external call"
  where
    checkLiftedAlt b t a label = case (t, a) of
      (MultiAlt 1, AstAlt (DataAlt con) [field] _)
        | con == soloCon, binderReps b == [AstRep "lifted"]
        , binderReps field == [AstRep "lifted"]
        , validLocal (binderIdent b), validLocal (binderIdent field) ->
            validateSoloLayout doc
      _ -> Left ("scheduling " ++ label ++ " needs one lifted MkSolo# alternative")

checkUnboxedAlt :: AstBinder -> AstAltType -> AstAlt -> String -> Either String ()
checkUnboxedAlt binder typ alt label = case (typ, alt) of
  (MultiAlt 1, AstAlt (DataAlt con) [field] _)
    | con == soloCon, binderReps binder == [AstRep "unlifted"]
    , binderReps field == [AstRep "unlifted"]
    , validLocal (binderIdent binder), validLocal (binderIdent field) ->
        Right ()
  _ -> Left ("scheduling " ++ label ++ " needs one unlifted MkSolo# alternative")

-- | Terminal classification: a full external\/sibling call, the void
-- unboxed return, or the source @catch#@ terminal. The @catch#@
-- terminal closes only a sat body (depth >= 1); the top spine closes
-- by call or void return. Its handler must be a unique lifted external
-- function declaration; its action must be bound in scope.
classifyTail :: Int -> SchedScope -> SchedDocIndex -> [AstBinder] -> AstExpr
  -> Either String SchedTail
classifyTail depth scope sdi formals expr = case expr of
  AstApp fun args -> do
    unless (all argOk args) (Left "scheduling tail argument is outside the lifted/global/void contract")
    case schedKey fun of
      Just _ -> do
        -- A declared external tail callee must agree in arity, so the
        -- Apply staging below frames exactly its actuals.
        unless (case [serArity row | row <- Map.findWithDefault [] (astIdentKey fun) (sdiRows sdi)] of
            [arity] -> arity == toInteger (length args)
            _ -> True)
          (Left "scheduling tail call arity disagrees with its unique external declaration")
        pure (TailCall fun args)
      Nothing -> unless (Set.member (astIdentKey fun) (scopeSet scope)
          || Set.member (astIdentKey fun) (formalSet formals))
        (Left "scheduling tail callee names nothing in scope")
        >> pure (TailCall fun args)
  AstCon con [AstVar unit] _
    | con == soloCon, unit == unitTupleCon -> unitWorker sdi unit >> pure TailCon
  AstOp (PrimOp "catch#") [AstVar action, AstVar handler, AstVar tok] [AstRep "lifted"] _
    | depth >= 1, tok == voidIdent, Set.member (astIdentKey action) (scopeSet scope) -> do
        case [row | row@(SchedExtRow _ lf (Just [AstRep "lifted"]) _) <- Map.findWithDefault [] (astIdentKey handler) (sdiRows sdi), lf == "function"] of
          [_] -> pure (TailCatch action handler)
          _ -> Left "scheduling catch# handler lacks a unique lifted external function declaration"
  _ -> Left "scheduling tail is outside the call/return/catch vocabulary"
  where
    formalKeys = formalSet formals
    argOk (AstVar v) | v == voidIdent = True
    argOk (AstVar v) = Set.member (astIdentKey v) (scopeSet scope)
      || Set.member (astIdentKey v) formalKeys
      || schedKey v /= Nothing
    argOk (AstLitArg _) = False

-- | Source layout proofs: the @MVar@\/@Solo#@\/@Unit#@ constructors
-- each have exactly one declaration with the exact field contract,
-- and the tycon agrees on the tag.
validateMVarLayout :: AstDoc -> Either String ()
validateMVarLayout doc = do
  unless ([c | AstConstructor c _ _ _ (FieldReps [AstRep "unlifted"]) <- astConstructors doc, c == mvarCon] == [mvarCon])
    (Left "scheduling MVar lacks a unique single-MVar# source layout")
  unless ([(c, tag) | AstTycon t tags <- astTycons doc, t == mvarTycon, (c, tag) <- tags] == [(mvarCon, 1)])
    (Left "scheduling MVar tag disagrees with the unique source MVar tycon")

validateSoloLayout :: AstDoc -> Either String ()
validateSoloLayout doc = do
  unless (case [row | row@(AstConstructor c _ _ _ _) <- astConstructors doc, c == soloCon] of
      [AstConstructor _ tc tag arity (UnboxedLayout "tuple")]
        | tc == soloTycon, tag == 1, arity == 1 -> True
      _ -> False)
    (Left "scheduling MkSolo# lacks a unique source unboxed layout")
  unless ([(c, tag) | AstTycon t tags <- astTycons doc, t == soloTycon, (c, tag) <- tags] == [(soloCon, 1)])
    (Left "scheduling MkSolo# tag disagrees with the unique source Solo# tycon")

validateUnitLayout :: AstDoc -> AstBinder -> Either String ()
validateUnitLayout doc binder = do
  unless (binderReps binder == []) (Left "scheduling putMVar# binder is not VOID")
  unless (case [row | row@(AstConstructor c _ _ _ _) <- astConstructors doc, c == unitCon] of
      [AstConstructor _ tc tag arity (UnboxedLayout "tuple")]
        | tc == unitTycon, tag == 1, arity == 0 -> True
      _ -> False)
    (Left "scheduling (##) lacks a unique source unboxed declaration")
  unless ([(c, tag) | AstTycon t tags <- astTycons doc, t == unitTycon, (c, tag) <- tags] == [(unitCon, 1)])
    (Left "scheduling (##) tag disagrees with the unique source Unit# tycon")

-- | Top-level source lookup: exactly one binding group with the wanted
-- identity, mirroring the REF source contract.
source :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
source doc ident = case [(length binds, b, r) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds,
                                    schedKey (binderIdent b) == Just ident] of
  [(1, b, r)] -> Just (b, r)
  _ -> Nothing

spineArgs :: AstRhs -> [AstBinder]
spineArgs AstClosure{closureArgs = bs} = bs
spineArgs _ = []

spineBody :: AstRhs -> AstExpr
spineBody AstClosure{closureBody = e} = e
spineBody _ = AstLit NullAddrLiteral

-- | Source locals carry no unit\/module, a name and a bounded ordinal.
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
validLocal _ = False

-- | The single VOID formal of a sat closure: the frontend state token
-- (@void@ in the value namespace, VOID reps, source-local). Captured
-- inputs assign whatever ordinal they assign (the production capture
-- uses 1 for the outer action and 2 for the nested one), so only the
-- name, namespace, locality and VOID reps are proven, never a guessed
-- ordinal. The ordinal must still be present and bounded so the binder
-- stays a genuine source local.
isSatFormal :: AstIdent -> Bool
isSatFormal (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just ordinal)) =
  ordinal >= 0 && ordinal <= 2147483647
isSatFormal _ = False
