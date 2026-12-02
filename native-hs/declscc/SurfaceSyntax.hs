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
  ) where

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
tyFreeVars :: Ty -> [Name]
tyFreeVars t = case t of
  TVar v -> [v]
  TCon _ -> []
  TApp a b -> tyFreeVars a ++ tyFreeVars b
  TFun a b -> tyFreeVars a ++ tyFreeVars b
  TList a -> tyFreeVars a
  TForall vs b -> filter (`notElem` vs) (tyFreeVars b)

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
    arity = length firstPats
    used = concatMap clauseNames clauses
    args = take arity [ "matchArg" ++ show i | i <- [1 :: Int ..]
                      , ("matchArg" ++ show i) `notElem` used ]
    clauseNames (pats, body) =
      concatMap patVars pats ++ [ n | (_, n) <- exprFreeVars body ]
    patVars p = case p of
      PVar v -> [v]
      PWild -> []
      PLit _ -> []
      PBool _ -> []
      PCon _ ps -> concatMap patVars ps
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

-- | Free (unqualified or qualified) term variables of an expression.
exprFreeVars :: Expr -> [(Maybe ModName, Name)]
exprFreeVars e = case e of
  EVar q n -> [(q, n)]
  ELit _ -> []
  EApp f a -> exprFreeVars f ++ exprFreeVars a
  EInfix _ x y -> exprFreeVars x ++ exprFreeVars y
  ELam vs b -> filter ((`notElem` vs) . snd') (exprFreeVars b)
  ELet bs b ->
    let bound = map fst bs
        inBody = filter ((`notElem` bound) . snd') (exprFreeVars b)
    in concatMap (filter ((`notElem` bound) . snd') . exprFreeVars . snd) bs ++ inBody
  ECase s alts -> exprFreeVars s ++ concatMap altFvs alts
  EIf c t f -> exprFreeVars c ++ exprFreeVars t ++ exprFreeVars f
  ESplice n -> [(Nothing, n)]
  where
    snd' (_, n) = n
    altFvs (p, b) = filter ((`notElem` patVars p) . snd') (exprFreeVars b)
    patVars p = case p of
      PVar v -> [v]
      PWild -> []
      PLit _ -> []
      PBool _ -> []
      PCon _ ps -> concatMap patVars ps
