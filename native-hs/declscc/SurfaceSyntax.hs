-- SPDX-License-Identifier: Apache-2.0
-- | Surface syntax AST for the module-free declaration-SCC frontend.
--
-- This is the shared vocabulary of the whole @declscc@
-- engine: the multi-file Haskell subset accepted by
-- 'ParallelUnitParser', resolved by 'UnitSymbolResolver', partitioned by
-- 'DeclSccGraph', typechecked by 'HindleyMilnerTc', and scheduled by
-- 'WorkStealingDriver'.
--
-- Supported subset (deliberately small, documented, total):
--
-- * @module M (exports) where@ headers with value, datatype
--   (@T(..)@, @T(C1, C2)@), and re-export (@module Other@) specs, or an
--   omitted export list (exports everything).
-- * @import [qualified] [{-# SOURCE #-}] M [as Alias] [(specs)]@
--   @[hiding (specs)]@ declarations. @{-# SOURCE #-}@ is accepted and
--   treated as an ordinary import: cross-file cycles need no @.hs-boot@.
-- * Top-level @data@ \/ @newtype@ \/ @type@ declarations with type
--   parameters, @class@ headers with method signatures, and @instance@
--   implementations.
-- * Explicit top-level type signatures (@f :: Ty@, with @forall@ and
--   list types), multi-clause value bindings with simple patterns, and
--   an expression language with application, infix operators, lambdas,
--   @let@, @case@, @if@, literals, and Template Haskell splice markers
--   (@$(name)@) for splice-cone fencing.
-- * Legacy @.hs-boot@ abstract @data T@ and @f :: Ty@ declarations
--   (see 'BootDecl'), used only as redundant compatibility assertions.
module SurfaceSyntax
  ( ModName
  , Name
  , Ty (..)
  , Pat (..)
  , Lit (..)
  , Expr (..)
  , ConDecl (..)
  , Decl (..)
  , ExportSpec (..)
  , ImpSpec (..)
  , ImportDecl (..)
  , Module (..)
  , BootDecl (..)
  , tyFreeVars
  , exprFreeVars
  , lowerClauses
  , lowerViewCase
  , lowerLamCase
  , Qual (..)
  , lowerListComp
  , lowerEnumFromTo
  , lowerEnumFromThenTo
  , Guard (..)
  , guardedRhs
  ) where

import qualified Data.Set as Set

-- | Module names such as @ cross-file @"Even"@.
type ModName = String

-- | Unqualified occurrence names such as @"evenN"@.
type Name = String

-- | Surface types. 'TList' is the @[a]@ spelling; 'TForall' is an
-- explicit @forall a b. t@ quantifier. Contexts (@=>@) are outside the
-- supported subset and rejected loudly by the parser.
data Ty
  = TVar Name
  | TCon Name
  | TApp Ty Ty
  | TFun Ty Ty
  | TList Ty
  | TForall [Name] Ty
  deriving (Eq, Show)

-- | Clause \/ case patterns.
data Pat
  = PVar Name
  | PWild
  | PLit Integer
  | PBool Bool
  | PCon Name [Pat]
    -- | @x\@p@: bind @x@ to the scrutinee and match @p@.
    -- See Note [As-Pattern Desugaring] in 'DeclSccToMstg'.
  | PAs Name Pat
    -- | @(f -> p)@: apply @f@ to the scrutinee and match the result
    -- against @p@. Eliminated by 'lowerClauses' and 'lowerViewCase'
    -- before the resolver; See Note [View Pattern Desugaring].
  | PView Expr Pat
  deriving (Eq, Show)

-- | Literals.
data Lit
  = LInt Integer
  | LBool Bool
  | LChar Char
  | LString String
  deriving (Eq, Show)

-- | Surface expressions. 'EVar' carries an optional explicit qualifier
-- (@Just "Odd"@ for @Odd.oddN@); constructors and methods are 'EVar's
-- until 'UnitSymbolResolver' classifies them.
data Expr
  = EVar (Maybe ModName) Name
  | ELit Lit
  | EApp Expr Expr
  | EInfix Name Expr Expr
  | ELam [Name] Expr
  | ELet [(Name, Expr)] Expr
  | ECase Expr [(Pat, Expr)]
  | EIf Expr Expr Expr
  | ESplice Name
  deriving (Eq, Show)

-- | One constructor of a @data@ \/ @newtype@ declaration.
data ConDecl = ConDecl
  { conName :: Name
  , conArgs :: [Ty]
  } deriving (Eq, Show)

-- | Top-level declarations. Value bindings carry all their clauses;
-- 'DSig' is merged into the matching 'DVal' by the resolver.
data Decl
  = DData Name [Name] [ConDecl]
  | DNewtype Name [Name] ConDecl
  | DTypeSyn Name [Name] Ty
  | DClass Name [Name] [(Name, Ty)]
  | DInst Name Ty [(Name, [([Pat], Expr)])]
  | DSig Name Ty
  | DVal Name [([Pat], Expr)]
  | DSplice Name
  deriving (Eq, Show)

-- | Export specifications.
data ExportSpec
  = XVar Name
  | XData Name (Maybe [Name])
  | XMod ModName
  deriving (Eq, Show)

-- | Import specifications.
data ImpSpec
  = IVar Name
  | IData Name (Maybe [Name])
  deriving (Eq, Show)

-- | One import declaration. 'impHiding' flips 'impSpecs' into
-- a hiding list; 'impSpecs' 'Nothing' imports everything (but a plain
-- qualified import still requires the qualifier at use sites).
data ImportDecl = ImportDecl
  { impQualified :: Bool
  , impSource :: Bool
  , impMod :: ModName
  , impAlias :: Maybe ModName
  , impHiding :: Bool
  , impSpecs :: Maybe [ImpSpec]
  } deriving (Eq, Show)

-- | One parsed source file.
data Module = Module
  { modName :: ModName
  , modExports :: Maybe [ExportSpec]
  , modImports :: [ImportDecl]
  , modDecls :: [Decl]
  } deriving (Eq, Show)

-- | Legacy @.hs-boot@ declarations: abstract types and signatures used
-- only as redundant compatibility assertions (never as input).
data BootDecl
  = BData Name
  | BNewtype Name
  | BTypeSyn Name
  | BSig Name Ty
  deriving (Eq, Show)

-- | Free type variables of a surface type (bound 'TForall' variables
-- excluded).
--
-- See Note [B3 Surface Traversal Perf].
tyFreeVars :: Ty -> [Name]
tyFreeVars t = go t []
  where
    go ty acc = case ty of
      TVar v -> v : acc
      TCon _ -> acc
      TApp a b -> go a (go b acc)
      TFun a b -> go a (go b acc)
      TList a -> go a acc
      TForall vs b -> without vs (go b []) ++ acc
    without vs = filter (`Set.notMember` Set.fromList vs)

-- Note [B3 Surface Traversal Perf]
-- Free-variable collection ('tyFreeVars', 'exprFreeVars') and the
-- fresh-binder search in 'lowerClauses' used to concatenate child
-- lists with '(++)' at every node, so a left-nested application or
-- operator spine of depth N copied O(N) names per level (O(N^2)
-- total), and every binder filter scanned its binder list linearly
-- per candidate name. The traversals below are single-pass
-- difference lists: each node conses its own names and composes the
-- child continuations, so a spine costs O(1) per level and the whole
-- traversal is O(N log B) for B binders in scope (binder filters
-- test a strict 'Set', never a linear scan). Binder filtering still
-- materializes the subtree list at each binder (exactly the names
-- the old code filtered), so outputs are byte-identical: same
-- occurrence order, same first-fresh-binder choice. Constant-size
-- membership tests (punctuation, keyword, and constructor spellings
-- in the parser) stay list-based: their lists are bounded by the
-- grammar, not the input. See Note [B3 Surface Traversal Perf] at
-- 'exprFreeVars' and 'lowerClauses'.

-- | Lower multi-clause bindings (and single clauses with patterns)
-- into nested lambdas, lets, and cases. Clauses must be non-empty and
-- must all share one arity: the resolver refuses empty and mixed-arity
-- bindings ('UnitSymbolResolver' arity gate) before calling here, and
-- this function itself fails closed on @[]@ so a degenerate binding
-- can never escape as an uncaught exception. Matching is
-- top-to-bottom: every clause but the last gains wildcard fallthrough
-- alternatives. Generated match-binder names are chosen to avoid every
-- name occurring free or bound in the clauses.
--
-- Empty clause lists fail closed: a value binding with zero clauses
-- (@DVal v []@) or an instance method with zero clauses carries no
-- right-hand side, so there is nothing to lower. 'lowerClauses' is
-- therefore total (@[] -> Left@) and both resolver call sites
-- ('UnitSymbolResolver' value bindings and instance methods) lift the
-- refusal into 'ResError' with module attribution. The inner @chain []@
-- arm is unreachable (it is only applied to the non-empty list already
-- matched by 'lowerClauses') but stays total for the same reason: no
-- partial operator remains on this path.
lowerClauses :: [([Pat], Expr)] -> Either String Expr
lowerClauses [] = Left "lowerClauses: no clauses"
lowerClauses (c0@(firstPats, _) : cs0) =
  wrap <$> runGen used (chain c0 cs0)
  where
    -- A zero-pattern binding (@f = \\x -> e@, @f = \\case ...@) lowers
    -- to its lambda directly: an empty @ELam []@ around it would read
    -- as a nested lambda and disagree with the checked arity.
    -- See Note [LambdaCase Desugaring].
    wrap b = case (arity, b) of
      (0, ELam _ _) -> b
      _ -> ELam args b
    -- See Note [B3 Surface Traversal Perf]: the used-name set is
    -- built once, so each fresh-binder candidate costs O(log U).
    arity = length firstPats
    allClauses = c0 : cs0
    used = Set.fromList (concatMap clauseNames allClauses)
    args = take arity [ "matchArg" ++ show i | i <- [1 :: Int ..]
                      , ("matchArg" ++ show i) `Set.notMember` used ]
    clauseNames (pats, body) =
      concatMap patNames pats ++ [ n | (_, n) <- exprFreeVars body ]
    chain c [] = lowerOne c
    chain c (d : ds) = do
      rest <- chain d ds
      fall c rest
    lowerOne (pats, body) = nest (zip args pats) body
    nest [] b = pure b
    nest ((a, p) : r) b = case p of
      PVar x -> ELet [(x, EVar Nothing a)] <$> nest r b
      PWild -> nest r b
      _ -> do
        inner <- nest r b
        matchTop (EVar Nothing a) p inner Nothing
    fall (pats, body) rest = go (zip args pats)
      where
        go [] = pure body
        go ((a, p) : r) = case p of
          PVar x -> ELet [(x, EVar Nothing a)] <$> go r
          PWild -> go r
          _ -> do
            inner <- go r
            matchTop (EVar Nothing a) p inner (Just rest)

-- | @case@ whose alternatives may carry view patterns, lowered to a
-- view-free 'ECase' nest. Without any view pattern this is exactly
-- @'ECase' s alts@. Both front ends build every @case@ (and
-- case-lambda) through here.
-- See Note [View Pattern Desugaring].
lowerViewCase :: Expr -> [(Pat, Expr)] -> Either String Expr
lowerViewCase s alts
  | not (any (hasView . fst) alts) = Right (ECase s alts)
  | otherwise = runGen used $ case s of
      EVar Nothing _ -> go s alts
      _ -> do
        sv <- fresh
        ELet [(sv, s)] <$> go (EVar Nothing sv) alts
  where
    used = Set.fromList
      ([ n | (_, n) <- exprFreeVars s ]
       ++ concat [ patNames p ++ [ n | (_, n) <- exprFreeVars b ]
                 | (p, b) <- alts ])
    go sv as = case break (hasView . fst) as of
      (pre, []) -> pure (ECase sv pre)
      (pre, (p, b) : rest) -> do
        restE <- if null rest then pure Nothing else Just <$> go sv rest
        viewE <- matchTop sv p b restE
        pure (if null pre then viewE else ECase sv (pre ++ [(PWild, viewE)]))

-- | @\case@ and @\cases@ alternatives, lowered to one lambda.
-- Single-pattern alternatives become @\v -> case v of ...@ through
-- 'lowerViewCase'; multi-pattern alternatives lower through
-- 'lowerClauses'. Both front ends build every case-lambda here.
-- See Note [LambdaCase Desugaring].
lowerLamCase :: [([Pat], Expr)] -> Either String Expr
lowerLamCase cls = case cls of
  [] -> Left "empty case-lambda"
  (ps0, _) : _ -> case length ps0 of
    0 -> Left "case-lambda alternatives need at least one pattern"
    n | any ((/= n) . length . fst) cls ->
          Left "case-lambda alternatives must all take the same number of patterns"
    1 -> do
      alts <- mapM single cls
      v <- runGen (usedNames cls) (freshNamed "lamArg")
      ELam [v] <$> lowerViewCase (EVar Nothing v) alts
    _ -> lowerClauses cls
  where
    single ([p], b) = Right (p, b)
    single _ = Left "case-lambda alternatives take exactly one pattern"
    usedNames cs = Set.fromList
      (concat [ concatMap patNames ps ++ [ n | (_, n) <- exprFreeVars b ]
              | (ps, b) <- cs ])

-- | Fresh-name supply with fail-closed errors: reads the names in use
-- and threads the next candidate index.
newtype Gen a = Gen (Set.Set Name -> Int -> Either String (a, Int))

runGen :: Set.Set Name -> Gen a -> Either String a
runGen used (Gen g) = fst <$> g used 0

instance Functor Gen where
  fmap f (Gen g) = Gen $ \u i -> case g u i of
    Left e -> Left e
    Right (a, j) -> Right (f a, j)

instance Applicative Gen where
  pure a = Gen $ \_ i -> Right (a, i)
  Gen gf <*> Gen ga = Gen $ \u i -> case gf u i of
    Left e -> Left e
    Right (f, j) -> case ga u j of
      Left e -> Left e
      Right (a, k) -> Right (f a, k)

instance Monad Gen where
  Gen g >>= k = Gen $ \u i -> case g u i of
    Left e -> Left e
    Right (a, j) -> let Gen h = k a in h u j

genFail :: String -> Gen a
genFail e = Gen $ \_ _ -> Left e

-- | A binder name apart from everything in use.
fresh :: Gen Name
fresh = freshNamed "viewArg"

-- | 'fresh' with a caller-chosen name stem.
freshNamed :: String -> Gen Name
freshNamed stem = Gen $ \u i0 ->
  let go k = let n = stem ++ show k
             in if n `Set.member` u then go (k + 1) else Right (n, k + 1)
  in go i0

hasView :: Pat -> Bool
hasView p = case p of
  PView _ _ -> True
  PCon _ ps -> any hasView ps
  PAs _ q -> hasView q
  PVar _ -> False
  PWild -> False
  PLit _ -> False
  PBool _ -> False

-- | Binders of a pattern plus the free names of its view expressions
-- (the names a fresh binder must avoid).
patNames :: Pat -> [Name]
patNames p = case p of
  PVar v -> [v]
  PWild -> []
  PLit _ -> []
  PBool _ -> []
  PCon _ ps -> concatMap patNames ps
  PAs v q -> v : patNames q
  PView e q -> [ n | (_, n) <- exprFreeVars e ] ++ patNames q

-- | Replace each view pattern by a fresh variable, returning the
-- placeholder, the view function and the (possibly again view-bearing)
-- inner pattern in left-to-right order.
elimPat :: Pat -> Gen (Pat, [(Name, Expr, Pat)])
elimPat p = case p of
  PView f q -> do
    v <- fresh
    pure (PVar v, [(v, f, q)])
  PCon c ps -> do
    rs <- mapM elimPat ps
    pure (PCon c (map fst rs), concatMap snd rs)
  PAs n q -> do
    (q', cs) <- elimPat q
    pure (PAs n q', cs)
  PVar _ -> pure (p, [])
  PWild -> pure (p, [])
  PLit _ -> pure (p, [])
  PBool _ -> pure (p, [])

-- | Binders of a view-free pattern, left to right.
boundVars :: Pat -> [Name]
boundVars p = case p of
  PVar v -> [v]
  PWild -> []
  PLit _ -> []
  PBool _ -> []
  PCon _ ps -> concatMap boundVars ps
  PAs v q -> v : boundVars q
  PView _ q -> boundVars q

-- | 'matchPat' with the failure continuation shared: a non-atomic
-- failure expression is let-bound once so each failing check refers to
-- it by name instead of copying it.
matchTop :: Expr -> Pat -> Expr -> Maybe Expr -> Gen Expr
matchTop s p body mfail = case mfail of
  Just fl | hasView p, not (atomic fl) -> do
    n <- fresh
    ELet [(n, fl)] <$> matchPat s p body (Just (EVar Nothing n))
  _ -> matchPat s p body mfail
  where
    atomic e = case e of
      EVar _ _ -> True
      ELit _ -> True
      _ -> False

-- | Match @s@ against @p@: run @body@ on success, @mfail@ (when given)
-- on failure. A view pattern becomes a fresh variable in the outer
-- pattern plus a nested @case f v of q -> ...@ check.
matchPat :: Expr -> Pat -> Expr -> Maybe Expr -> Gen Expr
matchPat s p body mfail = do
  (p', checks) <- elimPat p
  let order = boundVars p'
  mapM_ (scopeCheck order) checks
  inner <- foldr step (pure body) checks
  let fallback = [ (PWild, fl) | Just fl <- [mfail], not (varLike p') ]
  pure (ECase s ((p', inner) : fallback))
  where
    step (v, f, q) k = do
      b <- k
      matchPat (EApp f (EVar Nothing v)) q b mfail
    -- A view expression sees the binders to its left only. The nested
    -- case puts every binder of the outer pattern in scope, so a
    -- right-hand binder that would capture a name the view uses is
    -- refused instead of silently rebinding it.
    scopeCheck order (v, f, _) =
      let later = Set.fromList (drop 1 (dropWhile (/= v) order))
          clash = [ n | (_, n) <- exprFreeVars f, n `Set.member` later ]
      in case clash of
        [] -> pure ()
        (n : _) -> genFail ("view pattern expression uses `" ++ n
          ++ "`, which a pattern to its right rebinds")
    varLike q = case q of
      PVar _ -> True
      PWild -> True
      _ -> False

-- | One qualifier of a list comprehension.
data Qual
  = QGen Pat Expr          -- ^ @p <- e@
  | QGuard Expr            -- ^ a Boolean guard
  | QLet [(Name, Expr)]    -- ^ @let ds@
  deriving (Eq, Show)

-- | @[e | quals]@ lowered to a view-free, comprehension-free 'Expr'.
-- See Note [List Comprehension and Arithmetic Sequence Desugaring].
lowerListComp :: Expr -> [Qual] -> Either String Expr
lowerListComp e quals = runGen used (go quals nil)
  where
    used = Set.fromList
      ([ n | (_, n) <- exprFreeVars e ] ++ concatMap qualNames quals)
    qualNames q = case q of
      QGen p s -> patNames p ++ [ n | (_, n) <- exprFreeVars s ]
      QGuard b -> [ n | (_, n) <- exprFreeVars b ]
      QLet bs -> concat [ n : [ m | (_, m) <- exprFreeVars x ] | (n, x) <- bs ]
    -- @go qs l@ is @[e | qs] ++ l@; @l@ is always a variable
    -- application or @[]@, so duplicating it is free.
    go [] l = pure (EInfix ":" e l)
    go (QGuard b : qs) l = (\t -> EIf b t l) <$> go qs l
    go (QLet bs : qs) l = ELet bs <$> go qs l
    go (QGen p src : qs) l = do
      h <- freshNamed "compGo"
      arg <- freshNamed "compList"
      rest <- freshNamed "compRest"
      let skip = EApp (EVar Nothing h) (EVar Nothing rest)
      inner <- go qs skip
      (hd, step) <- case p of
        PVar _ -> pure (p, inner)
        PWild -> pure (p, inner)
        _ -> do
          u <- freshNamed "compElem"
          st <- either genFail pure
                  (lowerViewCase (EVar Nothing u) [(p, inner), (PWild, skip)])
          pure (PVar u, st)
      let body = ECase (EVar Nothing arg)
            [ (PCon "[]" [], l)
            , (PCon ":" [hd, PVar rest], step) ]
      pure (ELet [(h, ELam [arg] body)] (EApp (EVar Nothing h) src))
    nil = EVar Nothing "[]"

-- | @[a .. b]@ over 'Int'.
-- See Note [List Comprehension and Arithmetic Sequence Desugaring].
lowerEnumFromTo :: Expr -> Expr -> Either String Expr
lowerEnumFromTo a b = runGen used $ do
  lim <- freshNamed "enumLim"
  go <- freshNamed "enumGo"
  i <- freshNamed "enumIdx"
  let v = EVar Nothing
      body = EIf (EInfix ">" (v i) (v lim)) (v "[]")
               (EInfix ":" (v i) (EApp (v go) (EInfix "+" (v i) (ELit (LInt 1)))))
  pure (ELet [(lim, b)] (ELet [(go, ELam [i] body)] (EApp (v go) a)))
  where used = freeNames [a, b]

-- | @[a, b .. c]@ over 'Int': counts up for a non-negative step and
-- down otherwise, so a zero step repeats @a@ while @a <= c@.
-- See Note [List Comprehension and Arithmetic Sequence Desugaring].
lowerEnumFromThenTo :: Expr -> Expr -> Expr -> Either String Expr
lowerEnumFromThenTo a b c = runGen used $ do
  lim <- freshNamed "enumLim"
  st <- freshNamed "enumStart"
  stp <- freshNamed "enumStep"
  go <- freshNamed "enumGo"
  i <- freshNamed "enumIdx"
  let v = EVar Nothing
      next' = EInfix ":" (v i) (EApp (v go) (EInfix "+" (v i) (v stp)))
      body = EIf (EInfix ">=" (v stp) (ELit (LInt 0)))
               (EIf (EInfix ">" (v i) (v lim)) (v "[]") next')
               (EIf (EInfix "<" (v i) (v lim)) (v "[]") next')
  pure (ELet [(lim, c)] (ELet [(st, a)]
         (ELet [(stp, EInfix "-" b (v st))]
           (ELet [(go, ELam [i] body)] (EApp (v go) (v st))))))
  where used = freeNames [a, b, c]

freeNames :: [Expr] -> Set.Set Name
freeNames es = Set.fromList [ n | x <- es, (_, n) <- exprFreeVars x ]

-- | One guard qualifier of a guarded alternative.
data Guard
  = GBool Expr       -- ^ @| cond@
  | GPat Pat Expr    -- ^ @| pat <- scrutinee@
  deriving (Eq, Show)

-- | Desugar the guarded alternatives of one equation into an @if@ /
-- @case@ chain. See Note [Boolean Guard Desugaring] and
-- See Note [Pattern Guard Desugaring].
guardedRhs :: [(Guard, Expr)] -> Either String Expr
guardedRhs [] = Left "guarded equation without alternatives"
guardedRhs [(GBool g, rhs)]
  | isTrivialGuard g = Right rhs
guardedRhs [_] = Left
  "guards must end in `otherwise` (non-exhaustive guards are outside the DeclSCC subset)"
guardedRhs ((g, rhs) : rest) = do
  failure <- guardedRhs rest
  return $ case g of
    GBool c -> EIf c rhs failure
    GPat p scrut -> ECase scrut [(p, rhs), (PWild, failure)]

-- | @otherwise@ and @True@ (lexed as a variable, constructor or
-- boolean literal depending on the front end) always succeed.
isTrivialGuard :: Expr -> Bool
isTrivialGuard g = case g of
  EVar Nothing "otherwise" -> True
  EVar Nothing "True" -> True
  ELit (LBool True) -> True
  _ -> False

-- Note [Boolean Guard Desugaring]
-- An equation @f ps | g1 = r1 | g2 = r2 | otherwise = r3@ lowers to
-- @if g1 then r1 else if g2 then r2 else r3@ before it reaches the
-- resolver, so guards need no new AST node, resolver case, typechecker
-- rule or lowering: they inherit the existing 'EIf' pipeline (Bool
-- scrutinee, one shared else branch). The last guard must be
-- @otherwise@ or @True@; falling through to the next clause when every
-- guard fails would need the clause-failure thunk shared across the
-- guards, so a guard list that can fall off its end is refused loudly
-- instead of being miscompiled. Pattern guards, view patterns and
-- comma-separated guard qualifiers are likewise refused (pattern guards
-- are lowered, See Note [Pattern Guard Desugaring]). A @where@
-- clause scopes over every guard, so front ends nest it around the
-- whole chain. Both 'ParallelUnitParser' and 'GhcParserExtractor' build
-- the chain here, so the two front ends cannot disagree.

-- Note [Pattern Guard Desugaring]
-- @f ps | p <- e = r1 | rest@ lowers to
-- @case e of { p -> r1; _ -> rest }@ where @rest@ is the desugared
-- remainder of the guard chain. The failure continuation occurs exactly
-- once (the wildcard alternative), so no join point or duplication is
-- needed, and the pattern variables scope over @r1@ only, as in GHC.
-- Boolean and pattern guards mix freely in one chain; the chain must
-- still end in @otherwise@, and a multi-qualifier list
-- (@| p <- e, g@) stays refused because its failure continuation
-- would be needed twice. Both front ends build the chain here.

-- Note [MultiWayIf Desugaring]
-- @if | g1 -> e1 | p <- s -> e2 | otherwise -> e3@ is exactly the guard
-- chain of an equation, so it lowers through 'guardedRhs' to the same
-- @EIf@ \/ @ECase@ nest (See Note [Boolean Guard Desugaring] and
-- See Note [Pattern Guard Desugaring]). The chain must end in
-- @otherwise@ or @True@: GHC raises a runtime pattern-match failure
-- for a fall-through multi-way if, which the DeclSCC subset refuses
-- loudly instead, and multi-qualifier alternatives stay refused.
-- Both front ends build the chain here, so they cannot disagree.

-- Note [View Pattern Desugaring]
-- @(f -> p)@ needs no new resolver, typechecker or lowering rule: it
-- is a fresh variable @v@ in the outer pattern plus a nested
-- @case f v of { p -> body; _ -> failure }@, so it inherits the
-- existing ECase pipeline. 'lowerClauses' (clause arguments) and
-- 'lowerViewCase' (case alternatives, case-lambdas) eliminate every
-- 'PView' before the resolver sees a pattern. The failure continuation
-- (the next clause or alternative) is let-bound once and referenced by
-- name from each failing check, so it is never copied. A view
-- expression sees the binders to its left only (as in GHC): a binder to
-- its right that would capture a name it uses is refused loudly.
-- Both front ends build their cases here, so they cannot disagree.

-- Note [List Comprehension and Arithmetic Sequence Desugaring]
-- @[e | quals]@ uses the foldr translation of the Haskell Report's
-- optimal scheme, so no @(++)@ or @concatMap@ is needed (the DeclSCC
-- subset has no Prelude): @[e | q] ++ l@ is
--   * @e : l@                              for no qualifier,
--   * @if b then [e | qs] ++ l else l@     for a Boolean guard,
--   * @let ds in [e | qs] ++ l@            for a let qualifier,
--   * @let h xs = case xs of { [] -> l; (p : r) -> [e | qs] ++ h r;
--       _ -> h r } in h src@               for a generator @p <- src@.
-- The tail @l@ is @[]@ or @h r@, so duplicating it into the failing
-- branches copies nothing. A generator pattern may carry view patterns;
-- those go through 'lowerViewCase'. Helper binders get names apart from
-- every name in use. @[a .. b]@ and @[a, b .. c]@ lower to a local
-- recursive counter over 'Int' (the only enumerable type of the subset,
-- fixed by the wired-in comparison and arithmetic operators); the limit
-- and start are let-bound so each is evaluated once. Open-ended
-- sequences (@[a ..]@) and parallel or monadic comprehensions are
-- refused loudly. Both front ends build everything here, so they
-- cannot disagree.

-- Note [LambdaCase Desugaring]
-- @\case { p1 -> e1; p2 -> e2 }@ is @\v -> case v of { p1 -> e1; p2 -> e2 }@
-- and @\cases { p q -> e; ... }@ is a function with several equations,
-- so it lowers through 'lowerClauses' exactly like a top-level binding.
-- The fresh scrutinee binder is chosen apart from every name in
-- /every/ alternative (the first body alone is not enough: a free
-- @lamArg1@ in a later alternative would be captured by the lambda).
-- A zero-pattern binding whose body is such a lambda (@f = \case ...@)
-- keeps it as the binding's own lambda ('lowerClauses' adds no empty
-- @ELam []@). Alternatives must share one arity of at least one; guards follow
-- See Note [Boolean Guard Desugaring] and so end in @otherwise@. Both
-- front ends build the lambda here, so they cannot disagree.

-- | Free (unqualified or qualified) term variables of an expression.
--
-- See Note [B3 Surface Traversal Perf].
exprFreeVars :: Expr -> [(Maybe ModName, Name)]
exprFreeVars e = go e []
  where
    go ex acc = case ex of
      EVar q n -> (q, n) : acc
      ELit _ -> acc
      EApp f a -> go f (go a acc)
      EInfix _ x y -> go x (go y acc)
      ELam vs b -> without vs (go b []) ++ acc
      ELet bs b ->
        let bound = Set.fromList (map fst bs)
            inBody = withoutSet bound (go b []) ++ acc
            rhs (_, rhsBody) rest = withoutSet bound (go rhsBody []) ++ rest
        in foldr rhs inBody bs
      ECase s alts -> go s (foldr alt [] alts ++ acc)
      EIf c t f -> go c (go t (go f acc))
      ESplice n -> (Nothing, n) : acc
    alt (p, b) rest = viewFree p ++ without (patVars p) (go b []) ++ rest
    viewFree q = case q of
      PView ve q' -> go ve (viewFree q')
      PCon _ ps -> concatMap viewFree ps
      PAs _ q' -> viewFree q'
      PVar _ -> []
      PWild -> []
      PLit _ -> []
      PBool _ -> []
    without vs = filter ((`Set.notMember` Set.fromList vs) . snd')
    withoutSet bound = filter ((`Set.notMember` bound) . snd')
    snd' (_, n) = n
    patVars p = case p of
      PVar v -> [v]
      PWild -> []
      PLit _ -> []
      PBool _ -> []
      PCon _ ps -> concatMap patVars ps
      PAs v p' -> v : patVars p'
      PView _ p' -> patVars p'
