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
lowerClauses clauses@((firstPats, _) : _) =
  ELam args <$> chain clauses
  where
    -- See Note [B3 Surface Traversal Perf]: the used-name set is
    -- built once, so each fresh-binder candidate costs O(log U).
    arity = length firstPats
    used = Set.fromList (concatMap clauseNames clauses)
    args = take arity [ "matchArg" ++ show i | i <- [1 :: Int ..]
                      , ("matchArg" ++ show i) `Set.notMember` used ]
    clauseNames (pats, body) =
      concatMap patVars pats ++ [ n | (_, n) <- exprFreeVars body ]
    patVars p = case p of
      PVar v -> [v]
      PWild -> []
      PLit _ -> []
      PBool _ -> []
      PCon _ ps -> concatMap patVars ps
      PAs v p' -> v : patVars p'
    chain [c] = Right (lowerOne c)
    chain (c : cs) = fall c <$> chain cs
    chain [] = Left "lowerClauses: no clauses"
    lowerOne (pats, body) = nest (zip args pats) body
    nest [] b = b
    nest ((a, p) : r) b = case p of
      PVar x -> ELet [(x, EVar Nothing a)] (nest r b)
      PWild -> nest r b
      _ -> ECase (EVar Nothing a) [(p, nest r b)]
    fall (pats, body) rest = go (zip args pats)
      where
        go [] = body
        go ((a, p) : r) = case p of
          PVar x -> ELet [(x, EVar Nothing a)] (go r)
          PWild -> go r
          _ -> ECase (EVar Nothing a) [(p, go r), (PWild, rest)]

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
    alt (p, b) rest = without (patVars p) (go b []) ++ rest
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
