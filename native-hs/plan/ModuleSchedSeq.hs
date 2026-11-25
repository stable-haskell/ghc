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
import Data.List (nub)
import qualified LinkMetadata as LM
import Jstg.Ast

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
-- identity plus the unique arity-0 external @constructor@ row.
unitWorker :: AstDoc -> AstIdent -> Either String ()
unitWorker doc unit = do
  unless (schedKey unit /= Nothing) (Left "scheduling unit actual lacks a full source identity")
  unless (case [(arity, lf) | AstExternal i arity lf _ (Just [AstRep "lifted"]) dead <- astExternals doc,
      i == unit, dead /= Just True] of
      [(0, lf)] -> lf `elem` ["constructor", "con-worker"]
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
walkSites :: AstDoc -> Int -> [AstIdent] -> [AstBinder] -> AstExpr
  -> Either String ([SchedSite], SchedTail)
walkSites doc depth bound formals expr = case expr of
  AstCase scrut binder typ [alt@(AstAlt _ _ rhs)] -> do
    scrutinee <- classifyScrutinee doc bound formals scrut binder typ alt
    checkAltContract doc scrutinee binder typ alt
    let bound' = binderIdent binder : altBindersOf alt ++ bound
    (rest, tailV) <- walkCont doc depth bound' formals rhs
    let cont = concatMap schedSiteFrees rest ++ schedTailFrees tailV
        keep = [v | v <- bound, v `elem` cont]
        -- An entered local whose case binder stays live must itself be
        -- saved: the resume aliases the case binder from its slot after
        -- the pops, which is only valid for a restored saved ref.
        saved = case scrutinee of
          ScrutMVarEnter v
            | binderIdent binder `elem` cont, v `elem` bound -> nub (v : keep)
          _ -> nub keep
    pure (SchedSite expr binder scrutinee saved (incomingOf scrutinee) : rest, tailV)
  AstLet False [bind] body -> do
    unless (depth < 2) (Left "scheduling sat action nests beyond one sat let")
    (sat, sub, tailV) <- classifySat doc (depth + 1) bound bind
    let bound' = schedSatBinder sat : bound
    (rest, tailV') <- walkCont doc depth bound' formals body
    let cont = concatMap schedSiteFrees rest ++ schedTailFrees tailV'
        saved = nub [v | v <- bound, v `elem` cont]
    pure (SchedSite expr (satBinderOf bind) (ScrutLetSat sat sub tailV) saved 1 : rest, tailV')
  _ -> Left "scheduling spine allows only single-alternative cases and one sat let"

-- | A case or sat-let continuation is usually a further spine, but a
-- sat-let body may close its sub-spine directly with the source
-- terminal (the production capture ends the nested fork action on a
-- bare @catch#@ application). The top-level closure body stays
-- strict: only cases and lets open a spine there.
walkCont :: AstDoc -> Int -> [AstIdent] -> [AstBinder] -> AstExpr
  -> Either String ([SchedSite], SchedTail)
walkCont doc depth bound formals expr = case expr of
  AstCase{} -> walkSites doc depth bound formals expr
  AstLet{} -> walkSites doc depth bound formals expr
  _ -> do
    t <- classifyTail doc depth bound formals expr
    pure ([], t)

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
    bound = concatMap sats sites
    check action = unless (action `elem` bound)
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
  pure (nub (concatMap siteRefs sites ++ tailRefs tailV))
  where
    siteRefs site = case schedScrut site of
      ScrutExtCall fun args -> funRef fun ++ concatMap argRef args
      ScrutMVarEnter _ -> []
      ScrutPrimop _ args _ -> concatMap argRef args
      ScrutLetSat _ sub subTail ->
        nub (concatMap siteRefs sub ++ tailRefs subTail)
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
classifySat :: AstDoc -> Int -> [AstIdent] -> AstBind
  -> Either String (SchedSat, [SchedSite], SchedTail)
classifySat doc depth bound (AstBind binder rhs) = do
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
      unless (all (`elem` bound) free)
        (Left "scheduling sat closure captures outside the spine scope")
      let scope = binderIdent formal : binderIdent binder : bound
      (sub, tailV) <- walkSites doc depth scope [formal] body
      pure (SchedSat (binderIdent binder) free formal, sub, tailV)
    _ -> Left "scheduling sat binding is not a closure"

-- | Scrutinee classification against the admitted vocabulary.
classifyScrutinee :: AstDoc -> [AstIdent] -> [AstBinder] -> AstExpr -> AstBinder -> AstAltType -> AstAlt
  -> Either String SchedScrut
classifyScrutinee doc bound formals scrut binder typ alt = case scrut of
  AstApp fun args
    | null args, schedKey fun == Nothing -> do
        unless (fun `elem` bound || fun `elem` map binderIdent formals)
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
        case [(arity, lf, r) | AstExternal i arity lf _ r _ <- astExternals doc, i == fun] of
          [(arity, lf, Just [AstRep "lifted"])]
            | lf == "function", arity == toInteger (length args) ->
                pure (ScrutExtCall fun args)
          _ -> Left "scheduling call target lacks a unique lifted external function declaration"
  AstOp (PrimOp name) args reps _ -> classifyPrimop doc name args reps
  AstOp _ _ _ _ -> Left "scheduling primcall and foreign operations are outside the spine"
  _ -> Left "scheduling scrutinee is outside the admitted vocabulary"
  where
    argOk (AstVar v) | v == voidIdent = True
    argOk (AstVar v) = v `elem` bound || v `elem` map binderIdent formals
      || schedKey v /= Nothing
    argOk (AstLitArg _) = False

-- | Exact primop contracts: names, arities, operand shapes, result
-- representations. @fork#@ additionally requires its action operand to
-- be a sat binder of this spine (checked at the spine level: the
-- operand must be bound in scope and no global may masquerade as it).
-- The @putMVar#@ unit actual is the source @()@ worker, proven by its
-- external nullary declaration as well as its identity.
classifyPrimop :: AstDoc -> String -> [AstArg] -> [AstRep] -> Either String SchedScrut
classifyPrimop doc name args reps = case name of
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
          unitWorker doc unit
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
classifyTail :: AstDoc -> Int -> [AstIdent] -> [AstBinder] -> AstExpr
  -> Either String SchedTail
classifyTail doc depth bound formals expr = case expr of
  AstApp fun args -> do
    unless (all argOk args) (Left "scheduling tail argument is outside the lifted/global/void contract")
    case schedKey fun of
      Just _ -> do
        -- A declared external tail callee must agree in arity, so the
        -- Apply staging below frames exactly its actuals.
        unless (case [arity | AstExternal i arity _ _ _ _ <- astExternals doc, i == fun] of
            [arity] -> arity == toInteger (length args)
            _ -> True)
          (Left "scheduling tail call arity disagrees with its unique external declaration")
        pure (TailCall fun args)
      Nothing -> unless (fun `elem` bound || fun `elem` map binderIdent formals)
        (Left "scheduling tail callee names nothing in scope")
        >> pure (TailCall fun args)
  AstCon con [AstVar unit] _
    | con == soloCon, unit == unitTupleCon -> unitWorker doc unit >> pure TailCon
  AstOp (PrimOp "catch#") [AstVar action, AstVar handler, AstVar tok] [AstRep "lifted"] _
    | depth >= 1, tok == voidIdent, action `elem` bound -> do
        case [() | AstExternal i _ lf _ (Just [AstRep "lifted"]) _ <- astExternals doc, i == handler, lf == "function"] of
          [_] -> pure (TailCatch action handler)
          _ -> Left "scheduling catch# handler lacks a unique lifted external function declaration"
  _ -> Left "scheduling tail is outside the call/return/catch vocabulary"
  where
    argOk (AstVar v) | v == voidIdent = True
    argOk (AstVar v) = v `elem` bound || v `elem` map binderIdent formals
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
