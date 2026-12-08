-- SPDX-License-Identifier: Apache-2.0
-- | Sound Hindley-Milner inference plus checking over 'DeclSCC's.
--
-- The checker runs per 'ValueDeclSCC' in topological wave order (see
-- 'WorkStealingDriver'): every dependency of the __typecheck
-- cut-point graph__ is already solved, and every explicit signature in
-- the unit is published up front in the sealed signature environment,
-- so a caller of an explicitly-typed @f@ checks concurrently with
-- @f@'s right-hand side.
--
-- Method references never reach this module as overloads: the resolver
-- selects the unit's unique instance implementation (zero or several
-- instances fail loudly there), and instance bodies are checked here
-- against their class method signature with the head type substituted
-- ('checkInstanceMethods').
--
-- Deliberate subset limits (loud, never silent): integer literals are
-- @Int@ (no @Num@ overloading), comparison operators are monomorphic
-- @Int -> Int -> Bool@, and class constraints never generalize — a use
-- whose instance cannot be selected while checking fails instead of
-- becoming an ambiguous qualified type.
module HindleyMilnerTc
  ( TcError (..)
  , TVar
  , MonoTy (..)
  , Scheme (..)
  , TcEnv (..)
  , buildTcEnv
  , surfaceToScheme
  , tcValueScc
  , checkInstanceMethods
  , schemeFreeVars
  , zonkScheme
  ) where

import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import SurfaceSyntax
import UnitSymbolResolver

-- | Order-preserving single-pass dedup (first occurrence wins,
-- exactly like 'nub') in O(N log N).
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Filter a list against a bound-variable set in O(N log N).
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
withoutBound :: Ord a => [a] -> Set a -> [a]
withoutBound xs bound = filter (`Set.notMember` bound) xs

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- | Type error with the offending declaration named.
data TcError = TcError
  { tcDecl :: QName
  , tcMsg :: String
  } deriving (Eq, Show)

-- | Unification variable.
type TVar = Int

-- | Monomorphic types. 'MList' is @[a]@; every other application is
-- 'MApp'. Constructor result types use 'MCon'\/'MApp' over declared
-- type names (synonyms expanded at environment build time).
data MonoTy
  = MVar TVar
  | MCon String
  | MApp MonoTy MonoTy
  | MFun MonoTy MonoTy
  | MList MonoTy
  deriving (Eq, Show)

-- | Quantified type scheme.
data Scheme = Forall [TVar] MonoTy
  deriving (Eq, Show)

-- | Closed checking environment for one unit.
data TcEnv = TcEnv
  { teCons :: Map Name ([TVar], [MonoTy], MonoTy)
    -- ^ Constructor -> (parameters, argument types, result type).
  , teGlobalSigs :: Map QName Scheme
    -- ^ Every explicit top-level signature, sealed before checking
    -- (synonyms expanded).
  , tePrimOps :: Map Name Scheme
    -- ^ Primitive operators.
  , teClasses :: Map QName ResClass
  , teInstances :: [ResInst]
  , teMethods :: Map QName (QName, Ty)
  , teSynonyms :: Map QName ([Name], Ty)
    -- ^ Type synonym bodies for head expansion.
  } deriving (Show)

schemeFreeVars :: Scheme -> [TVar]
schemeFreeVars (Forall qs t) = withoutBound (monoFreeVars t) (Set.fromList qs)

monoFreeVars :: MonoTy -> [TVar]
monoFreeVars t = case t of
  MVar v -> [v]
  MCon _ -> []
  MApp a b -> monoFreeVars a ++ monoFreeVars b
  MFun a b -> monoFreeVars a ++ monoFreeVars b
  MList a -> monoFreeVars a

-- ------------------------------------------------------------ substitution state

-- | Minimal state monad: fresh-variable supply plus the current
-- unification substitution. (Base only: no @mtl@ in the pinned set.)
data TcSt = TcSt
  { tcNext :: TVar
  , tcSubst :: Map TVar MonoTy
  } deriving (Show)

newtype Tc a = Tc { unTc :: TcSt -> (Either TcError a, TcSt) }

instance Functor Tc where
  fmap f (Tc g) = Tc $ \st -> case g st of
    (Left e, st') -> (Left e, st')
    (Right a, st') -> (Right (f a), st')

instance Applicative Tc where
  pure a = Tc $ \st -> (Right a, st)
  Tc f <*> Tc g = Tc $ \st -> case f st of
    (Left e, st') -> (Left e, st')
    (Right h, st') -> case g st' of
      (Left e, st'') -> (Left e, st'')
      (Right a, st'') -> (Right (h a), st'')

instance Monad Tc where
  Tc g >>= k = Tc $ \st -> case g st of
    (Left e, st') -> (Left e, st')
    (Right a, st') -> unTc (k a) st'

tcError :: QName -> String -> Tc a
tcError q msg = Tc $ \st -> (Left (TcError q msg), st)

freshVar :: Tc MonoTy
freshVar = Tc $ \st -> (Right (MVar (tcNext st)), st { tcNext = tcNext st + 1 })

getSubst :: Tc (Map TVar MonoTy)
getSubst = Tc $ \st -> (Right (tcSubst st), st)

extendSubst :: TVar -> MonoTy -> Tc ()
extendSubst v t = Tc $ \st ->
  (Right (), st { tcSubst = Map.insert v t (tcSubst st) })

-- ------------------------------------------------------------ unification

applySubst :: Map TVar MonoTy -> MonoTy -> MonoTy
applySubst s t = case t of
  MVar v -> case Map.lookup v s of
    Nothing -> t
    Just t' -> applySubst s t'
  MCon _ -> t
  MApp a b -> MApp (applySubst s a) (applySubst s b)
  MFun a b -> MFun (applySubst s a) (applySubst s b)
  MList a -> MList (applySubst s a)

occursIn :: TVar -> MonoTy -> Map TVar MonoTy -> Bool
occursIn v t s = v `elem` monoFreeVars (applySubst s t)

unify :: QName -> MonoTy -> MonoTy -> Tc ()
unify q a0 b0 = do
  s <- getSubst
  let a = applySubst s a0
      b = applySubst s b0
  unifyZonked q a b

unifyZonked :: QName -> MonoTy -> MonoTy -> Tc ()
unifyZonked q a b = case (a, b) of
  (MVar v, MVar w) | v == w -> return ()
  (MVar v, _) -> bindVar q v b
  (_, MVar v) -> bindVar q v a
  (MCon x, MCon y)
    | x == y -> return ()
    | otherwise -> tcError q ("type mismatch: `" ++ x ++ "` versus `" ++ y ++ "`")
  (MApp a1 a2, MApp b1 b2) -> unify q a1 b1 >> unify q a2 b2
  (MFun a1 a2, MFun b1 b2) -> unify q a1 b1 >> unify q a2 b2
  (MList a1, MList b1) -> unify q a1 b1
  _ -> tcError q ("type mismatch: `" ++ showMono a ++ "` versus `" ++ showMono b ++ "`")

bindVar :: QName -> TVar -> MonoTy -> Tc ()
bindVar q v t = do
  s <- getSubst
  if occursIn v t s
    then tcError q ("occurs check: cannot construct infinite type for `t" ++ show v ++ "`")
    else extendSubst v (applySubst s t)

showMono :: MonoTy -> String
showMono t = case t of
  MVar v -> "t" ++ show v
  MCon c -> c
  MApp a b -> showMono a ++ " " ++ showAtom b
  MFun a b -> showAtom a ++ " -> " ++ showMono b
  MList a -> "[" ++ showMono a ++ "]"
  where
    showAtom x@(MFun _ _) = "(" ++ showMono x ++ ")"
    showAtom x = showMono x

-- ------------------------------------------------------------ schemes

instantiate :: Scheme -> Tc MonoTy
instantiate (Forall qs t) = do
  fresh <- mapM (const freshVar) qs
  let s = Map.fromList (zip qs fresh)
  return (applySubst s t)

zonkScheme :: Map TVar MonoTy -> Scheme -> Scheme
zonkScheme s (Forall qs t) = Forall qs (applySubst s t)

generalize :: [TVar] -> MonoTy -> Scheme
generalize envFvs t =
  let fvs = ordNub (monoFreeVars t)
      qs = sort (withoutBound fvs (Set.fromList envFvs))
  in Forall qs t

-- ------------------------------------------------------------ surface conversion

-- | Convert a surface type to a scheme, quantifying every free named
-- variable. Named variables map to canonical numbers in first-
-- occurrence order, so conversion is deterministic and collision-free.
-- Qualified constructors normalize to their occurrence name (the
-- resolver has already verified the qualifier).
surfaceToScheme :: Ty -> Scheme
surfaceToScheme t =
  let fvs = ordNub (orderedFree t)
      bound = ordNub (orderedBound t)
      fvsSet = Set.fromList fvs
      env = Map.fromList (zip (fvs ++ withoutBound bound fvsSet) [1000000 ..])
      mono = conv env t
      monoSet = Set.fromList (monoFreeVars mono)
  in Forall (sort (filter (`Set.member` monoSet) (Map.elems env))) mono
  where
    orderedFree ty = case ty of
      TVar v -> [v]
      TCon _ -> []
      TApp a b -> orderedFree a ++ orderedFree b
      TFun a b -> orderedFree a ++ orderedFree b
      TList a -> orderedFree a
      TForall vs b -> withoutBound (orderedFree b) (Set.fromList vs)
    orderedBound ty = case ty of
      TForall vs b -> vs ++ orderedBound b
      TApp a b -> orderedBound a ++ orderedBound b
      TFun a b -> orderedBound a ++ orderedBound b
      TList a -> orderedBound a
      _ -> []
    conv env ty = case ty of
      TVar v -> case Map.lookup v env of
        Just n -> MVar n
        Nothing -> MCon ("@skolem:" ++ v)
      TCon c -> MCon (snd (splitQualLocal c))
      TApp a b -> MApp (conv env a) (conv env b)
      TFun a b -> MFun (conv env a) (conv env b)
      TList a -> MList (conv env a)
      -- Explicit binders are pre-numbered in the environment (see
      -- 'orderedBound'), so instantiation gets flexible variables.
      TForall _ b -> conv env b

-- | Expand type synonyms (bounded: recursive synonyms fail loudly).
-- One occurrence index over the synonym table replaces the per-name
-- 'Map.toList' scan. See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
expandSyn :: Map QName ([Name], Ty) -> Ty -> Either String Ty
expandSyn syns = go (0 :: Int)
  where
    synIx :: Map Name [([Name], Ty)]
    synIx = Map.fromListWith (++) [(snd q, [s]) | (q, s) <- Map.toList syns]
    go depth t
      | depth > 64 = Left "recursive type synonym"
      | otherwise = case t of
          TApp (TCon n) arg -> expandApp depth n [arg]
          TApp f a -> TApp <$> go depth f <*> go depth a
          -- Bare constructors expand too: nullary synonyms ('type
          -- MyInt = Int') must not survive as rigid names.
          TCon n -> expandApp depth n []
          TVar _ -> Right t
          TFun a b -> TFun <$> go depth a <*> go depth b
          TList a -> TList <$> go depth a
          TForall vs b -> TForall vs <$> go depth b
    expandApp depth n args =
      let (mq, occ) = splitQualLocal n
      in case mq of
        Just _ -> Right (strictLeft TApp (TCon n) args)
        Nothing -> case Map.findWithDefault [] occ synIx of
          [(params, body)]
            | length params == length args ->
              go (depth + 1) (substTy (Map.fromList (zip params args)) body)
            | otherwise -> Right (strictLeft TApp (TCon n) args)
          _ -> Right (strictLeft TApp (TCon n) args)

substTy :: Map Name Ty -> Ty -> Ty
substTy s t = case t of
  TVar v -> case Map.lookup v s of
    Just t' -> t'
    Nothing -> t
  TCon _ -> t
  TApp a b -> TApp (substTy s a) (substTy s b)
  TFun a b -> TFun (substTy s a) (substTy s b)
  TList a -> TList (substTy s a)
  TForall vs b -> substTy (foldr Map.delete s vs) b

-- | Surface type to monotype under a named-variable assignment.
-- Qualified constructors normalize to their occurrence name.
monoOfSurface :: Map Name MonoTy -> Ty -> Either String MonoTy
monoOfSurface env t = case t of
  TVar v -> case Map.lookup v env of
    Just m -> Right m
    Nothing -> Left ("unbound type variable `" ++ v ++ "`")
  TCon c -> Right (MCon (snd (splitQualLocal c)))
  TApp a b -> MApp <$> monoOfSurface env a <*> monoOfSurface env b
  TFun a b -> MFun <$> monoOfSurface env a <*> monoOfSurface env b
  TList a -> MList <$> monoOfSurface env a
  TForall vs b -> do
    let env' = strictLeft (\e v -> Map.insert v (MCon ("@skolem:" ++ v)) e) env vs
    monoOfSurface env' b

-- ------------------------------------------------------------ environment build

-- | Build the closed checking environment. Fails loudly on recursive
-- synonyms and unknown types in constructor fields.
buildTcEnv :: ResolvedUnit -> Either TcError TcEnv
buildTcEnv ru = case mapM buildCon (Map.toList (ruTypes ru)) of
  Left e -> Left (TcError ("*unit*", "header") e)
  Right cons -> case mapM expandSig
      [ (q, t) | (q, rv) <- Map.toList (ruValues ru), Just t <- [rvSig rv] ] of
    Left (q, e) -> Left (TcError q ("in signature: " ++ e))
    Right sigs -> Right TcEnv
      { teCons = Map.fromList (concat cons ++ wiredCons)
      , teGlobalSigs = Map.fromList sigs
      , tePrimOps = primOps
      , teClasses = ruClasses ru
      , teInstances = ruInstances ru
      , teMethods = ruMethods ru
      , teSynonyms = syns
      }
  where
    expandSig (q, t) = case expandSyn syns t of
      Left e -> Left (q, e)
      Right t' -> Right (q, surfaceToScheme t')
    syns = Map.fromList
      [ (q, (rtParams rt, t))
      | (q, rt) <- Map.toList (ruTypes ru)
      , TkSynonym (Just t) <- [rtKind rt] ]
    buildCon (q, rt) = case rtKind rt of
      TkSynonym _ -> Right []
      _ ->
        let (m, occ) = q
            ps = rtParams rt
            pvs = [ 2000000 + i | i <- [0 .. length ps - 1] ]
            env = Map.fromList (zip ps (map MVar pvs))
        in mapM (buildOneCon m env pvs occ) (rtCons rt)
    buildOneCon m env pvs occ (c, argTys) = case mapM (expandSyn syns) argTys of
      Left e -> Left ("in `" ++ m ++ "." ++ occ ++ "`: " ++ e)
      Right expanded -> case mapM (monoOfSurface env) expanded of
        Left e -> Left ("in `" ++ m ++ "." ++ occ ++ "." ++ c ++ "`: " ++ e)
        Right monoArgs ->
          let result = strictLeft MApp (MCon occ) (map MVar pvs)
          in Right (c, (pvs, monoArgs, result))
    wiredCons =
      [ ("True", ([], [], MCon "Bool"))
      , ("False", ([], [], MCon "Bool"))
      , ("[]", ([1], [], MList (MVar 1)))
      , (":", ([2], [MVar 2, MList (MVar 2)], MList (MVar 2)))
      ]
    primOps = Map.unions
      [ Map.fromList
        [ (o, surfaceToScheme (TFun (TCon "Int") (TFun (TCon "Int") (TCon "Int"))))
        | o <- ["+", "-", "*"] ]
      , Map.fromList
        [ (o, surfaceToScheme (TFun (TCon "Int") (TFun (TCon "Int") (TCon "Bool"))))
        | o <- ["==", "/=", "<", ">", "<=", ">="] ]
      , Map.fromList
        [ ("&&", surfaceToScheme (TFun (TCon "Bool") (TFun (TCon "Bool") (TCon "Bool"))))
        , ("||", surfaceToScheme (TFun (TCon "Bool") (TFun (TCon "Bool") (TCon "Bool"))))
        , ("$", surfaceToScheme (TForall ["a", "b"]
            (TFun (TFun (TVar "a") (TVar "b")) (TFun (TVar "a") (TVar "b")))))
        ]
      ]

-- ------------------------------------------------------------ inference

-- | Local typing environment: term variables in scope.
type LocalEnv = Map Name MonoTy

instCon :: ([TVar], [MonoTy], MonoTy) -> Tc ([MonoTy], MonoTy)
instCon (qs, args, res) = do
  fresh <- mapM (const freshVar) qs
  let s = Map.fromList (zip qs fresh)
  return (map (applySubst s) args, applySubst s res)

-- | Infer the monotype of a resolved expression.
inferExpr :: TcEnv -> Map QName MonoTy -> LocalEnv -> QName -> RExpr -> Tc MonoTy
inferExpr env globals locals q e = case e of
  RVar tq -> case Map.lookup tq globals of
    Just t -> return t
    Nothing -> tcError q ("unsolved dependency `" ++ show tq
      ++ "` (scheduler violation: the cut-graph wave did not solve it, and"
      ++ " it carries no explicit signature)")
  RLocal n -> case Map.lookup n locals of
    Just t -> return t
    Nothing -> tcError q ("unbound local `" ++ n ++ "`")
  RCon c -> case Map.lookup c (teCons env) of
    Just scheme -> do
      (args, res) <- instCon scheme
      return (foldr MFun res args)
    Nothing -> tcError q ("unknown constructor `" ++ c ++ "`")
  RLit l -> return (case l of
    LInt _ -> MCon "Int"
    LBool _ -> MCon "Bool"
    LChar _ -> MCon "Char"
    LString _ -> MList (MCon "Char"))
  RApp f a -> do
    tf <- inferExpr env globals locals q f
    ta <- inferExpr env globals locals q a
    tr <- freshVar
    unify q tf (MFun ta tr)
    s <- getSubst
    return (applySubst s tr)
  RInfix o x y
    | o == ":" -> do
      tx <- inferExpr env globals locals q x
      ty <- inferExpr env globals locals q y
      te <- freshVar
      unify q tx te
      unify q ty (MList te)
      s <- getSubst
      return (applySubst s (MList te))
    | otherwise -> case Map.lookup o (tePrimOps env) of
        Nothing -> tcError q ("unknown operator `" ++ o ++ "`")
        Just sch -> do
          t <- instantiate sch
          tx <- inferExpr env globals locals q x
          ty <- inferExpr env globals locals q y
          tr <- freshVar
          unify q t (MFun tx (MFun ty tr))
          s <- getSubst
          return (applySubst s tr)
  RLam vs b -> do
    tvs <- mapM (const freshVar) vs
    let locals' = strictLeft (\m (v, t) -> Map.insert v t m) locals (zip vs tvs)
    tb <- inferExpr env globals locals' q b
    s <- getSubst
    let tvs' = map (applySubst s) tvs
        tb' = applySubst s tb
    return (foldr MFun tb' tvs')
  RLet bs b -> do
    locals' <- inferBinds env globals locals q (map fst bs) (map snd bs)
    inferExpr env globals locals' q b
  RCase s alts -> do
    ts <- inferExpr env globals locals q s
    tr <- freshVar
    mapM_ (inferAlt env globals locals q ts tr) alts
    s' <- getSubst
    return (applySubst s' tr)
  RIf c t f -> do
    tcnd <- inferExpr env globals locals q c
    unify q tcnd (MCon "Bool")
    tt <- inferExpr env globals locals q t
    tf <- inferExpr env globals locals q f
    unify q tt tf
    s <- getSubst
    return (applySubst s tt)
  RSplice _ -> freshVar

-- | Infer a let group: each right-hand side generalizes against the
-- other binders' (ungeneralized) goal variables, then the bodies see
-- the generalized schemes monomorphically. Non-recursive lets are the
-- common case; mutual local recursion shares goal variables.
inferBinds :: TcEnv -> Map QName MonoTy -> LocalEnv -> QName
           -> [Name] -> [RExpr] -> Tc LocalEnv
inferBinds env globals locals q vs es = do
  goals <- mapM (const freshVar) vs
  let pre = strictLeft (\m (v, g) -> Map.insert v g m) locals (zip vs goals)
  tys <- mapM (inferExpr env globals pre q) es
  s <- getSubst
  let tys' = map (applySubst s) tys
      genTys = [ generalize (envFvs s pre) t | t <- tys' ]
  monos <- mapM instantiate genTys
  return (strictLeft (\m (v, t) -> Map.insert v t m) locals (zip vs monos))
  where
    envFvs s pre = ordNub (concatMap (monoFreeVars . applySubst s) (Map.elems pre))

inferAlt :: TcEnv -> Map QName MonoTy -> LocalEnv -> QName
         -> MonoTy -> MonoTy -> (RPat, RExpr) -> Tc ()
inferAlt env globals locals q ts tr (p, b) = do
  (binds, tpat) <- inferPat env q p
  unify q ts tpat
  let locals' = strictLeft (\m (v, t) -> Map.insert v t m) locals binds
  tb <- inferExpr env globals locals' q b
  unify q tb tr

-- | Pattern types: constructor patterns unify the scrutinee with the
-- constructor's result and bind the argument types.
inferPat :: TcEnv -> QName -> RPat -> Tc ([(Name, MonoTy)], MonoTy)
inferPat env q p = case p of
  RPVar v -> do
    t <- freshVar
    return ([(v, t)], t)
  RPWild -> do
    t <- freshVar
    return ([], t)
  RPLit _ -> return ([], MCon "Int")
  RPBool _ -> return ([], MCon "Bool")
  RPAs v inner -> do
    (bs, t) <- inferPat env q inner
    return ((v, t) : bs, t)
  RPCon c ps -> case (c, ps) of
    (":", [p1, p2]) -> do
      te <- freshVar
      (b1, t1) <- inferPat env q p1
      (b2, t2) <- inferPat env q p2
      unify q t1 te
      unify q t2 (MList te)
      return (b1 ++ b2, MList te)
    _ -> case Map.lookup c (teCons env) of
        Nothing -> tcError q ("unknown constructor `" ++ c ++ "` in pattern")
        Just sch -> do
          (argTys, res) <- instCon sch
          if length argTys /= length ps
            then tcError q ("constructor `" ++ c ++ "` applied to "
              ++ show (length ps) ++ " patterns but takes "
              ++ show (length argTys) ++ " arguments")
            else do
              bindss <- mapM (inferPat env q) ps
              mapM_ (uncurry (unify q)) (zip (map snd bindss) argTys)
              return (concatMap fst bindss, res)

-- ------------------------------------------------------------ SCC checking

runTc :: Tc a -> Either TcError a
runTc (Tc f) = case f (TcSt 1 Map.empty) of
  (Left e, _) -> Left e
  (Right a, _) -> Right a

-- | Check one value 'DeclSCC'. @solved@ holds the generalized schemes
-- of already-checked cut-graph dependencies; every explicit signature
-- in the unit is additionally in scope, so callers of signed bindings
-- never wait for a right-hand side.
tcValueScc :: TcEnv -> [(QName, Maybe Ty, RExpr)] -> Map QName Scheme
           -> Either TcError (Map QName Scheme)
tcValueScc env members solved = runTc $ do
  sigMonos <- mapM instantiate (teGlobalSigs env)
  solvedMonos <- mapM instantiate solved
  goals <- mapM (const freshVar) memberQs
  let globals = Map.unions
        [ Map.fromList (zip memberQs goals)
        , solvedMonos
        , sigMonos
        ]
  tys <- mapM (inferOne globals) members
  mapM_ checkSig (zip (map (\(q, _, _) -> q) members) tys)
  s <- getSubst
  let zonked = map (applySubst s) tys
      baseExcludedSet = Set.fromList (ordNub (concatMap (monoFreeVars . applySubst s)
        (Map.elems solvedMonos ++ Map.elems sigMonos)))
      -- One free-variable set per member plus their union: member
      -- @i@ is generalized over its own variables minus the base set
      -- and every other member's set, in O(M * V) for the whole SCC
      -- instead of O(M^2 * V) 'nub'/'elem' scans. A variable shared
      -- by two unannotated mutually recursive members is therefore
      -- never quantified twice.
      -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
      ownSets = map (Set.fromList . monoFreeVars) zonked
      allFvs = Set.unions ownSets
      indexed = zip (zip members zonked) ownSets
      schemes = [ finalize q msig t own | (((q, msig, _), t), own) <- indexed ]
      finalize q msig t own = case msig of
        -- Annotated members keep the sealed (expanded) signature.
        Just _ -> case Map.lookup q (teGlobalSigs env) of
          Just sch -> (q, sch)
          Nothing -> (q, Forall [] t)
        Nothing ->
          let qs = sort (Set.toList (Set.difference (Set.fromList (monoFreeVars t))
                        (Set.union baseExcludedSet (Set.difference allFvs own))))
          in (q, zonkScheme s (Forall qs t))
  return (Map.fromList schemes)
  where
    memberQs = [ q | (q, _, _) <- members ]
    annotatedSet = Set.fromList [ q2 | (q2, Just _, _) <- members ]
    memberSig q
      | q `Set.member` annotatedSet = Map.lookup q (teGlobalSigs env)
      | otherwise = Nothing
    inferOne globals (q, _, body) = inferExpr env globals Map.empty q body
    checkSig (q, t) = case memberSig q of
      Nothing -> return ()
      Just sigSch -> do
        tSig <- instantiate sigSch
        unify q t tSig

-- | Check every instance method implementation against its class
-- method signature with the instance head substituted. The required
-- type is skolemized (rigid) while the inferred implementation is
-- instantiated with fresh metas: only a genuinely polymorphic-enough
-- body unifies, so a monomorphic body can never masquerade as an
-- instance at a variable head.
checkInstanceMethods :: TcEnv -> Map QName Scheme -> Either TcError ()
checkInstanceMethods env solved = runTc (mapM_ checkOne allMethods)
  where
    allMethods =
      [ (i, m) | i <- teInstances env, (m, _) <- riMethods i ]
    checkOne (i, m) =
      let cls = riClass i
          hc = tyHeadCon (riHead i)
          synthQ = (riMod i, instMethodName cls hc m)
      in case Map.lookup synthQ solved of
        Nothing -> tcError synthQ "instance method was never typechecked"
        Just synthSch -> case findMethod cls m of
          Nothing -> tcError synthQ ("method `" ++ m
            ++ "` does not belong to class `" ++ cls ++ "`")
          -- Single-parameter classes only: the whole head type
          -- substitutes for the class variable (@instance EqC Int@
          -- checks @eqC :: Int -> Int -> Bool@).
          Just ([param], methodTy) ->
            case (expandSyn (teSynonyms env) (riHead i)
                 , expandSyn (teSynonyms env) methodTy) of
              (Right headTy, Right methodTy') -> do
                let required = surfaceToScheme
                      (substTy (Map.fromList [(param, headTy)]) methodTy')
                tImpl <- instantiate synthSch
                tReq <- skolemize required
                unify synthQ tImpl tReq
              _ -> tcError synthQ
                ("recursive synonym in instance head or method type")
          Just _ -> tcError synthQ
            ("multi-parameter classes are outside the supported subset")
    findMethod cls m =
      case [ (rcParams rc, t)
           | ((_, m'), (cq, t)) <- Map.toList (teMethods env)
           , m' == m, snd cq == cls
           , rc <- maybe [] (: []) (Map.lookup cq (teClasses env)) ] of
        [one] -> Just one
        _ -> Nothing
    skolemize (Forall qs t) = do
      let s = Map.fromList [(q, MCon ("@skolem:" ++ show q)) | q <- qs]
      return (applySubst s t)
    tyHeadCon t = case t of
      TCon n -> snd (splitQualLocal n)
      TApp f _ -> tyHeadCon f
      TList _ -> "[]"
      _ -> "<variable>"
