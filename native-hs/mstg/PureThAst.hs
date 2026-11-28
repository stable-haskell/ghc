-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | 'PureTH' abstract syntax: a platform-independent, 'IO'-free mirror of
-- @Language.Haskell.TH.Syntax@.
--
-- Every constructor is pure data. There is no 'Q' monad, no 'IO', and no
-- reference to the host word size, endianness, or filesystem. Splice
-- payloads are retained as structured 'Exp'/'Dec'/'Type'/'Pat' values
-- together with their source text so the impurity gate can inspect them
-- statically before any 'BCOv2' evaluation runs.
module PureThAst
  ( NameFlavor (..)
  , Name (..)
  , mkNameQ
  , mkNameU
  , mkNameS
  , nameBase'
  , Lit (..)
  , SpliceKind (..)
  , QuoteKind (..)
  , Exp (..)
  , Stmt (..)
  , Range (..)
  , Pat (..)
  , FieldPat (..)
  , Type (..)
  , TyLit (..)
  , TyVarBndr (..)
  , Role (..)
  , Cxt
  , FunDep (..)
  , Overlap (..)
  , Dec (..)
  , Foreign (..)
  , Fixity (..)
  , Clause (..)
  , Match (..)
  , Body (..)
  , Guard (..)
  , Con (..)
  , Bang (..)
  , SourceUnpackedness (..)
  , SourceStrictness (..)
  , BangType
  , VarBangType
  , DerivClause (..)
  , DerivStrategy (..)
  , Info (..)
  , Code (..)
  , QuasiQuoter (..)
  , renderName
  , renderExp
  , renderPat
  , renderType
  , renderDec
  , renderRole
  , expChildren
  , substExp
  , patNames
  ) where

-- | Deterministic name identity. 'NameQ' is a user-written (possibly
-- module-qualified) name, 'NameU' is a freshened unique bound to one
-- splice occurrence, and 'NameS' is a system/temporary name.
data NameFlavor
  = NameQ
  | NameU Integer
  | NameS
  deriving (Eq, Ord, Show)

-- | A Template Haskell style name. Equality is structural over all
-- three fields so reification environments are deterministic maps.
data Name = Name
  { nameFlavor :: NameFlavor
  , nameBase :: String
  , nameModule :: Maybe String
  } deriving (Eq, Ord, Show)

-- | User-written name, optionally module qualified.
mkNameQ :: Maybe String -> String -> Name
mkNameQ m s = Name NameQ s m

-- | Freshened unique name bound to one splice occurrence.
mkNameU :: Integer -> String -> Name
mkNameU u s = Name (NameU u) s Nothing

-- | System temporary name.
mkNameS :: String -> Name
mkNameS s = Name NameS s Nothing

-- | The printable base string of a name.
nameBase' :: Name -> String
nameBase' = nameBase

-- | Literals. Integer payloads use 'Integer' (unbounded) so rendering is
-- platform independent; prim suffixes are preserved structurally.
data Lit
  = IntegerL Integer
  | IntPrimL Integer
  | WordPrimL Integer
  | FloatPrimL Rational
  | DoublePrimL Rational
  | StringL String
  | CharL Char
  | StringPrimL String
  deriving (Eq, Ord, Show)

-- | Splice flavours: @$(...)@ versus typed @$$(...)@.
data SpliceKind
  = UntypedSplice
  | TypedSplice
  deriving (Eq, Ord, Show)

-- | Quote flavours: @[e|..|]@, @[d|..|]@, @[t|..|]@, @[p|..|]@ and
-- typed @[||..||]@.
data QuoteKind
  = QuoteExp
  | QuoteDec
  | QuoteType
  | QuotePat
  | QuoteTyped
  deriving (Eq, Ord, Show)

-- | Expressions. This mirrors the 'Exp' of @Language.Haskell.TH.Syntax@
-- constructor for constructor; 'SpliceE', 'QuoteE' and 'QuasiE' carry
-- the raw source text alongside the parsed payload so the impurity
-- gate sees exactly what the author wrote.
data Exp
  = VarE Name
  | ConE Name
  | LitE Lit
  | AppE Exp Exp
  | AppTypeE Exp Type
  | InfixE (Maybe Exp) Exp (Maybe Exp)
  | UInfixE Exp Exp Exp
  | ParensE Exp
  | LamE [Pat] Exp
  | LamCaseE [Clause]
  | TupE [Maybe Exp]
  | UnboxedTupE [Maybe Exp]
  | UnboxedSumE Exp Int Int
  | ListE [Exp]
  | SigE Exp Type
  | LetE [Dec] Exp
  | CaseE Exp [Match]
  | CondE Exp Exp Exp
  | MultiIfE [(Guard, Exp)]
  | DoE [Stmt]
  | CompE [Stmt]
  | ArithSeqE Range
  | TExpE Exp
  | SpliceE SpliceKind String Exp
  | QuoteE QuoteKind String
  | QuasiE String String
  deriving (Eq, Ord, Show)

-- | Do-notation / comprehension statements.
data Stmt
  = BindS Pat Exp
  | LetS [Dec]
  | NoBindS Exp
  | ParS [[Stmt]]
  deriving (Eq, Ord, Show)

-- | Arithmetic sequence descriptor.
data Range
  = FromR Exp
  | FromThenR Exp Exp
  | FromToR Exp Exp
  | FromThenToR Exp Exp Exp
  deriving (Eq, Ord, Show)

-- | Patterns.
data Pat
  = LitP Lit
  | VarP Name
  | WildP
  | TupP [Pat]
  | UnboxedTupP [Pat]
  | UnboxedSumP Pat Int Int
  | ConP Name [Pat]
  | InfixP Pat Name Pat
  | UInfixP Pat Name Pat
  | ParensP Pat
  | TildeP Pat
  | BangP Pat
  | AsP Name Pat
  | RecP Name [FieldPat]
  | ListP [Pat]
  | SigP Pat Type
  | ViewP Exp Pat
  | TypeP Type
  deriving (Eq, Ord, Show)

-- | Record pattern field.
data FieldPat = FieldPat Name Pat
  deriving (Eq, Ord, Show)

-- | Types.
data Type
  = ForallT [TyVarBndr] Cxt Type
  | AppT Type Type
  | SigT Type Type
  | VarT Name
  | ConT Name
  | PromotedT Name
  | TupleT Int
  | UnboxedTupleT Int
  | UnboxedSumT Int
  | ArrowT
  | EqualityT
  | ListT
  | PromotedTupleT Int
  | PromotedNilT
  | PromotedConsT
  | StarT
  | ConstraintT
  | LitT TyLit
  | WildCardT
  | InfixT Type Name Type
  | UInfixT Type Name Type
  | ParensT Type
  | AppKindT Type Type
  | ImplicitParamT String Type
  deriving (Eq, Ord, Show)

-- | Type-level literals.
data TyLit
  = NumTyLit Integer
  | StrTyLit String
  deriving (Eq, Ord, Show)

-- | Quantified type variable binders.
data TyVarBndr
  = PlainTV Name
  | KindedTV Name Type
  deriving (Eq, Ord, Show)

-- | Role annotations for 'reifyRoles'.
data Role
  = NominalR
  | RepresentationalR
  | PhantomR
  | InferR
  deriving (Eq, Ord, Show)

-- | A constraint context: a list of predicate types.
type Cxt = [Type]

-- | Class functional dependency.
data FunDep = FunDep [Name] [Name]
  deriving (Eq, Ord, Show)

-- | Instance overlap mode.
data Overlap
  = NoOverlap
  | Overlappable
  | Overlapping
  | Overlaps
  | Incoherent
  deriving (Eq, Ord, Show)

-- | Declarations.
data Dec
  = FunD Name [Clause]
  | ValD Pat Body [Dec]
  | DataD Cxt Name [TyVarBndr] (Maybe Type) [Con] [DerivClause]
  | NewtypeD Cxt Name [TyVarBndr] (Maybe Type) Con [DerivClause]
  | TySynD Name [TyVarBndr] Type
  | ClassD Cxt Name [TyVarBndr] [FunDep] [Dec]
  | InstanceD (Maybe Overlap) Cxt Type [Dec]
  | SigD Name Type
  | KiSigD Name Type
  | ForeignD Foreign
  | InfixD Fixity Int Name
  | DefaultD [Type]
  | PragmaD String
  | DataFamilyD Name [TyVarBndr] (Maybe Type)
  | OpenTypeFamilyD Type
  | ClosedTypeFamilyD Type [Type]
  | PatSynD Name Pat Pat
  | PatSynSigD Name Type
  | RoleAnnotD Name [Role]
  | StandaloneDerivD (Maybe DerivStrategy) Cxt Type
  | DefaultSigD Name Type
  | TySynEqn (Maybe Name) Type Type
  deriving (Eq, Ord, Show)

-- | Foreign imports/exports. Their mere presence inside a splice cone
-- is a fail-closed impurity ('PureThImpurityGate').
data Foreign
  = ImportF String String String Name Type
  | ExportF String String Name Type
  deriving (Eq, Ord, Show)

-- | Operator fixity.
data Fixity
  = InfixL
  | InfixR
  | InfixN
  deriving (Eq, Ord, Show)

-- | Function clauses.
data Clause = Clause [Pat] Body [Dec]
  deriving (Eq, Ord, Show)

-- | Case matches.
data Match = Match Pat Body [Dec]
  deriving (Eq, Ord, Show)

-- | Clause/match bodies.
data Body
  = NormalB Exp
  | GuardedB [(Guard, Exp)]
  deriving (Eq, Ord, Show)

-- | Guards.
data Guard
  = NormalG Exp
  | PatG Stmt
  deriving (Eq, Ord, Show)

-- | Data constructors.
data Con
  = NormalC Name [BangType]
  | RecC Name [VarBangType]
  | InfixC BangType Name BangType
  | ForallC [TyVarBndr] Cxt Con
  | GadtC [Name] [BangType] Type
  | RecGadtC [Name] [VarBangType] Type
  deriving (Eq, Ord, Show)

-- | Strictness annotation.
data Bang = Bang SourceUnpackedness SourceStrictness
  deriving (Eq, Ord, Show)

-- | Unpackedness annotation.
data SourceUnpackedness
  = NoSourceUnpackedness
  | SourceNoUnpack
  | SourceUnpack
  deriving (Eq, Ord, Show)

-- | Strictness annotation.
data SourceStrictness
  = NoSourceStrictness
  | SourceLazy
  | SourceStrict
  deriving (Eq, Ord, Show)

-- | A constructor field: strictness paired with its type.
type BangType = (Bang, Type)

-- | A named record field: name, strictness and type.
type VarBangType = (Name, Bang, Type)

-- | Deriving clauses.
data DerivClause = DerivClause (Maybe DerivStrategy) Cxt
  deriving (Eq, Ord, Show)

-- | Deriving strategies.
data DerivStrategy
  = StockStrategy
  | AnyclassStrategy
  | NewtypeStrategy
  deriving (Eq, Ord, Show)

-- | Reification results, mirroring @Language.Haskell.TH.Syntax.Info@.
data Info
  = ClassI Dec [Dec]
  | ClassOpI Name Type Name
  | TyConI Dec
  | FamilyI Dec [Dec]
  | PrimTyConI Name Int Bool
  | DataConI Name Type Name
  | VarI Name Type (Maybe Dec)
  | TyVarI Name Type
  deriving (Eq, Ord, Show)

-- | Typed quotation: @Code Q a@ with a phantom quotation context and a
-- phantom result type. The payload is an ordinary 'Exp'.
newtype Code q a = Code { unCode :: Exp }
  deriving (Eq, Ord, Show)

-- | Pure quasi-quoters: every direction is a total pure function, so a
-- quasiquote can be expanded without 'IO' and without @iserv@.
data QuasiQuoter = QuasiQuoter
  { quoteExp :: String -> Exp
  , quotePat :: String -> Pat
  , quoteType :: String -> Type
  , quoteDec :: String -> [Dec]
  }

-- | Functions have no observable rendering; the name is supplied by
-- the registry ('PureThDerive.blessedQuasiQuoters').
instance Show QuasiQuoter where
  show _ = "<quasi-quoter>"

-- ---------------------------------------------------------------------------
-- Rendering (used by @--expand@ and by round-trip regression tests)
-- ---------------------------------------------------------------------------

-- | Render a name, preserving any module qualification.
renderName :: Name -> String
renderName (Name _ b Nothing) = b
renderName (Name _ b (Just m)) = m ++ "." ++ b

-- | Render a literal.
renderLit :: Lit -> String
renderLit l = case l of
  IntegerL n -> show n
  IntPrimL n -> show n ++ "#"
  WordPrimL n -> show n ++ "##"
  FloatPrimL r -> show (fromRational r :: Double) ++ "#"
  DoublePrimL r -> show (fromRational r :: Double) ++ "##"
  StringL s -> show s
  CharL c -> show c
  StringPrimL s -> show s ++ "#"

-- | Render an expression in Template Haskell surface syntax.
renderExp :: Exp -> String
renderExp e = case e of
  VarE n -> renderName n
  ConE n -> renderName n
  LitE l -> renderLit l
  AppE f x -> "(" ++ renderExp f ++ " " ++ renderExp x ++ ")"
  AppTypeE f t -> "(" ++ renderExp f ++ " @" ++ renderType t ++ ")"
  InfixE ml o mr ->
    "(" ++ maybe "_" renderExp ml ++ " " ++ renderExp o ++ " " ++ maybe "_" renderExp mr ++ ")"
  UInfixE a o b -> "(" ++ renderExp a ++ " " ++ renderExp o ++ " " ++ renderExp b ++ ")"
  ParensE x -> "(" ++ renderExp x ++ ")"
  LamE ps b -> "(\\" ++ unwords (map renderPat ps) ++ " -> " ++ renderExp b ++ ")"
  LamCaseE cs -> "(\\case " ++ unwords (map renderClause cs) ++ ")"
  TupE xs -> "(" ++ comma (map (maybe "_" renderExp) xs) ++ ")"
  UnboxedTupE xs -> "(# " ++ comma (map (maybe "_" renderExp) xs) ++ " #)"
  UnboxedSumE x alt arity -> "(# " ++ renderExp x ++ " | " ++ show alt ++ "/" ++ show arity ++ " #)"
  ListE xs -> "[" ++ comma (map renderExp xs) ++ "]"
  SigE x t -> "(" ++ renderExp x ++ " :: " ++ renderType t ++ ")"
  LetE ds b -> "(let " ++ unwords (map renderDec ds) ++ " in " ++ renderExp b ++ ")"
  CaseE s ms -> "(case " ++ renderExp s ++ " of " ++ unwords (map renderMatch ms) ++ ")"
  CondE c t f -> "(if " ++ renderExp c ++ " then " ++ renderExp t ++ " else " ++ renderExp f ++ ")"
  MultiIfE gs -> "(if " ++ unwords (map (\(g, x) -> "| " ++ renderGuard g ++ " -> " ++ renderExp x) gs) ++ ")"
  DoE ss -> "(do " ++ unwords (map renderStmt ss) ++ ")"
  CompE ss -> "[comp " ++ unwords (map renderStmt ss) ++ "]"
  ArithSeqE r -> "[" ++ renderRange r ++ "]"
  TExpE x -> "[|| " ++ renderExp x ++ " ||]"
  SpliceE UntypedSplice _ x -> "$(" ++ renderExp x ++ ")"
  SpliceE TypedSplice _ x -> "$ $(" ++ renderExp x ++ ")"
  QuoteE k s -> case k of
    QuoteExp -> "[| " ++ s ++ " |]"
    QuoteDec -> "[d| " ++ s ++ " |]"
    QuoteType -> "[t| " ++ s ++ " |]"
    QuotePat -> "[p| " ++ s ++ " |]"
    QuoteTyped -> "[|| " ++ s ++ " ||]"
  QuasiE q s -> "[" ++ q ++ "|" ++ s ++ "|]"

-- | Render a do-statement.
renderStmt :: Stmt -> String
renderStmt s = case s of
  BindS p x -> renderPat p ++ " <- " ++ renderExp x
  LetS ds -> "let " ++ unwords (map renderDec ds)
  NoBindS x -> renderExp x
  ParS xss -> "par " ++ unwords (map (unwords . map renderStmt) xss)

-- | Render an arithmetic sequence descriptor.
renderRange :: Range -> String
renderRange r = case r of
  FromR x -> renderExp x ++ " .."
  FromThenR x y -> renderExp x ++ ", " ++ renderExp y ++ " .."
  FromToR x y -> renderExp x ++ " .. " ++ renderExp y
  FromThenToR x y z -> renderExp x ++ ", " ++ renderExp y ++ " .. " ++ renderExp z

-- | Render a pattern.
renderPat :: Pat -> String
renderPat p = case p of
  LitP l -> renderLit l
  VarP n -> renderName n
  WildP -> "_"
  TupP ps -> "(" ++ comma (map renderPat ps) ++ ")"
  UnboxedTupP ps -> "(# " ++ comma (map renderPat ps) ++ " #)"
  UnboxedSumP x alt arity -> "(# " ++ renderPat x ++ " | " ++ show alt ++ "/" ++ show arity ++ " #)"
  ConP n ps -> "(" ++ renderName n ++ " " ++ unwords (map renderPat ps) ++ ")"
  InfixP a n b -> "(" ++ renderPat a ++ " " ++ renderName n ++ " " ++ renderPat b ++ ")"
  UInfixP a n b -> "(" ++ renderPat a ++ " " ++ renderName n ++ " " ++ renderPat b ++ ")"
  ParensP x -> "(" ++ renderPat x ++ ")"
  TildeP x -> "~(" ++ renderPat x ++ ")"
  BangP x -> "!(" ++ renderPat x ++ ")"
  AsP n x -> renderName n ++ "@" ++ renderPat x
  RecP n fs -> renderName n ++ "{" ++ comma (map renderFieldPat fs) ++ "}"
  ListP ps -> "[" ++ comma (map renderPat ps) ++ "]"
  SigP x t -> "(" ++ renderPat x ++ " :: " ++ renderType t ++ ")"
  ViewP x q -> "(" ++ renderExp x ++ " -> " ++ renderPat q ++ ")"
  TypeP t -> "type(" ++ renderType t ++ ")"

-- | Render a record pattern field.
renderFieldPat :: FieldPat -> String
renderFieldPat (FieldPat n p) = renderName n ++ " = " ++ renderPat p

-- | Render a type.
renderType :: Type -> String
renderType t = case t of
  ForallT bs cx x -> "(forall " ++ unwords (map renderTvb bs) ++ ". " ++ renderCxt cx ++ renderType x ++ ")"
  AppT f x -> "(" ++ unwords (map renderType (flattenApp f ++ [x])) ++ ")"
    where
      flattenApp (AppT g y) = flattenApp g ++ [y]
      flattenApp u = [u]
  SigT x k -> "(" ++ renderType x ++ " :: " ++ renderType k ++ ")"
  VarT n -> renderName n
  ConT n -> renderName n
  PromotedT n -> "'" ++ renderName n
  TupleT n -> "(" ++ replicate (n - 1) ',' ++ ")"
  UnboxedTupleT n -> "(#" ++ replicate (n - 1) ',' ++ "#)"
  UnboxedSumT n -> "(#|" ++ replicate (n - 1) '|' ++ "#)"
  ArrowT -> "(->)"
  EqualityT -> "(~)"
  ListT -> "[]"
  PromotedTupleT n -> "'(" ++ replicate (n - 1) ',' ++ ")"
  PromotedNilT -> "'[]"
  PromotedConsT -> "(':)"
  StarT -> "*"
  ConstraintT -> "Constraint"
  LitT l -> case l of
    NumTyLit n -> show n
    StrTyLit s -> show s
  WildCardT -> "_"
  InfixT a n b -> "(" ++ renderType a ++ " " ++ renderName n ++ " " ++ renderType b ++ ")"
  UInfixT a n b -> "(" ++ renderType a ++ " " ++ renderName n ++ " " ++ renderType b ++ ")"
  ParensT x -> "(" ++ renderType x ++ ")"
  AppKindT x k -> "(" ++ renderType x ++ " @" ++ renderType k ++ ")"
  ImplicitParamT s x -> "(?" ++ s ++ " :: " ++ renderType x ++ ")"

-- | Render a quantified binder.
renderTvb :: TyVarBndr -> String
renderTvb b = case b of
  PlainTV n -> renderName n
  KindedTV n k -> "(" ++ renderName n ++ " :: " ++ renderType k ++ ")"

-- | Render a constraint context.
renderCxt :: Cxt -> String
renderCxt [] = ""
renderCxt [x] = renderType x ++ " => "
renderCxt xs = "(" ++ comma (map renderType xs) ++ ") => "

-- | Render a declaration.
renderDec :: Dec -> String
renderDec d = case d of
  FunD n cs -> renderName n ++ " " ++ unwords (map renderClause cs)
  ValD p b ds -> renderPat p ++ " = " ++ renderBody b ++ " where " ++ unwords (map renderDec ds)
  DataD cx n bs mk cons ders ->
    "data " ++ renderCxt cx ++ renderName n ++ " " ++ unwords (map renderTvb bs)
      ++ maybe "" ((" :: " ++) . renderType) mk ++ " = " ++ pipe (map renderCon cons)
      ++ " " ++ unwords (map renderDeriv ders)
  NewtypeD cx n bs mk c ders ->
    "newtype " ++ renderCxt cx ++ renderName n ++ " " ++ unwords (map renderTvb bs)
      ++ maybe "" ((" :: " ++) . renderType) mk ++ " = " ++ renderCon c
      ++ " " ++ unwords (map renderDeriv ders)
  TySynD n bs t -> "type " ++ renderName n ++ " " ++ unwords (map renderTvb bs) ++ " = " ++ renderType t
  ClassD cx n bs fds ds ->
    "class " ++ renderCxt cx ++ renderName n ++ " " ++ unwords (map renderTvb bs)
      ++ " | " ++ comma (map renderFunDep fds) ++ " where " ++ unwords (map renderDec ds)
  InstanceD mo cx t ds ->
    "instance " ++ maybe "" renderOverlap mo ++ renderCxt cx ++ renderType t
      ++ " where " ++ unwords (map renderDec ds)
  SigD n t -> renderName n ++ " :: " ++ renderType t
  KiSigD n t -> "type " ++ renderName n ++ " :: " ++ renderType t
  ForeignD f -> case f of
    ImportF c abi fn n t -> "foreign import " ++ c ++ " " ++ show abi ++ " " ++ show fn ++ " " ++ renderName n ++ " :: " ++ renderType t
    ExportF c fn n t -> "foreign export " ++ c ++ " " ++ show fn ++ " " ++ renderName n ++ " :: " ++ renderType t
  InfixD fx n op -> (case fx of { InfixL -> "infixl"; InfixR -> "infixr"; InfixN -> "infix" }) ++ " " ++ show n ++ " " ++ renderName op
  DefaultD ts -> "default (" ++ comma (map renderType ts) ++ ")"
  PragmaD s -> "{-# " ++ s ++ " #-}"
  DataFamilyD n bs mk -> "data family " ++ renderName n ++ " " ++ unwords (map renderTvb bs) ++ maybe "" ((" :: " ++) . renderType) mk
  OpenTypeFamilyD t -> "type instance " ++ renderType t
  ClosedTypeFamilyD t eqs -> "type family " ++ renderType t ++ " where " ++ unwords (map renderType eqs)
  PatSynD n p q -> "pattern " ++ renderName n ++ " = " ++ renderPat p ++ " where " ++ renderPat q
  PatSynSigD n t -> "pattern " ++ renderName n ++ " :: " ++ renderType t
  RoleAnnotD n rs -> "type role " ++ renderName n ++ " " ++ unwords (map renderRole rs)
  StandaloneDerivD ms cx t -> "deriving " ++ maybe "" renderStrategy ms ++ renderCxt cx ++ renderType t
  DefaultSigD n t -> "default " ++ renderName n ++ " :: " ++ renderType t
  TySynEqn mn l r -> "type instance " ++ maybe "" renderName mn ++ renderType l ++ " = " ++ renderType r

-- | Render a role.
renderRole :: Role -> String
renderRole r = case r of
  NominalR -> "nominal"
  RepresentationalR -> "representational"
  PhantomR -> "phantom"
  InferR -> "infer"

-- | Render a deriving strategy.
renderStrategy :: DerivStrategy -> String
renderStrategy s = case s of
  StockStrategy -> "stock "
  AnyclassStrategy -> "anyclass "
  NewtypeStrategy -> "newtype "

-- | Render a functional dependency.
renderFunDep :: FunDep -> String
renderFunDep (FunDep ls rs) = unwords (map renderName ls) ++ " -> " ++ unwords (map renderName rs)

-- | Render overlap.
renderOverlap :: Overlap -> String
renderOverlap o = case o of
  NoOverlap -> ""
  Overlappable -> "overlappable "
  Overlapping -> "overlapping "
  Overlaps -> "overlaps "
  Incoherent -> "incoherent "

-- | Render a constructor.
renderCon :: Con -> String
renderCon c = case c of
  NormalC n fs -> renderName n ++ " " ++ unwords (map (renderType . snd) fs)
  RecC n fs -> renderName n ++ "{" ++ comma (map (\(x, _, t) -> renderName x ++ " :: " ++ renderType t) fs) ++ "}"
  InfixC a n b -> renderType (snd a) ++ " " ++ renderName n ++ " " ++ renderType (snd b)
  ForallC bs cx k -> "forall " ++ unwords (map renderTvb bs) ++ ". " ++ renderCxt cx ++ renderCon k
  GadtC ns fs t -> comma (map renderName ns) ++ " :: " ++ comma (map (renderType . snd) fs) ++ " -> " ++ renderType t
  RecGadtC ns fs t -> comma (map renderName ns) ++ " :: {" ++ comma (map (\(x, _, u) -> renderName x ++ " :: " ++ renderType u) fs) ++ "} -> " ++ renderType t

-- | Render a deriving clause.
renderDeriv :: DerivClause -> String
renderDeriv (DerivClause ms cx) = "deriving " ++ maybe "" renderStrategy ms ++ renderCxt cx

-- | Render a clause.
renderClause :: Clause -> String
renderClause (Clause ps b ds) = unwords (map renderPat ps) ++ " = " ++ renderBody b ++ " where " ++ unwords (map renderDec ds)

-- | Render a case match.
renderMatch :: Match -> String
renderMatch (Match p b ds) = renderPat p ++ " -> " ++ renderBody b ++ "; " ++ unwords (map renderDec ds)

-- | Render a body. Pattern guards pair with unit and render bare.
renderBody :: Body -> String
renderBody b = case b of
  NormalB x -> renderExp x
  GuardedB gs -> unwords (map renderGuarded gs)
  where
    renderGuarded (PatG s, _) = "| " ++ renderStmt s
    renderGuarded (g, x) = "| " ++ renderGuard g ++ " = " ++ renderExp x

-- | Render a guard.
renderGuard :: Guard -> String
renderGuard g = case g of
  NormalG x -> renderExp x
  PatG s -> renderStmt s

-- | Join with commas.
comma :: [String] -> String
comma = intercalate ","

-- | Join with bars.
pipe :: [String] -> String
pipe = intercalate "|"

-- | Join with a separator.
intercalate :: String -> [String] -> String
intercalate _ [] = ""
intercalate _ [x] = x
intercalate s (x : xs) = x ++ s ++ intercalate s xs

-- | Capture-avoiding substitution of an expression for a variable.
-- Binders that shadow the substituted name stop the traversal, so
-- generated code (lenses, lookup tables, staged chains) can be
-- specialized without capture.
substExp :: Name -> Exp -> Exp -> Exp
substExp n v e = case e of
  VarE m | m == n -> v
  VarE _ -> e
  ConE _ -> e
  LitE _ -> e
  AppE f x -> AppE (substExp n v f) (substExp n v x)
  AppTypeE f t -> AppTypeE (substExp n v f) t
  InfixE ml o mr -> InfixE (fmap (substExp n v) ml) (substExp n v o) (fmap (substExp n v) mr)
  UInfixE a o b -> UInfixE (substExp n v a) (substExp n v o) (substExp n v b)
  ParensE x -> ParensE (substExp n v x)
  LamE ps b
    | n `elem` patNames ps -> e
    | otherwise -> LamE ps (substExp n v b)
  LamCaseE cs -> LamCaseE (map (substClause n v) cs)
  TupE xs -> TupE (map (fmap (substExp n v)) xs)
  UnboxedTupE xs -> UnboxedTupE (map (fmap (substExp n v)) xs)
  UnboxedSumE x alt arity -> UnboxedSumE (substExp n v x) alt arity
  ListE xs -> ListE (map (substExp n v) xs)
  SigE x t -> SigE (substExp n v x) t
  LetE ds b -> LetE ds (substExp n v b)
  CaseE s ms -> CaseE (substExp n v s) (map (substMatch n v) ms)
  CondE c t f -> CondE (substExp n v c) (substExp n v t) (substExp n v f)
  MultiIfE gs -> MultiIfE (map (\(g, x) -> (substGuard n v g, substExp n v x)) gs)
  DoE ss -> DoE (map (substStmt n v) ss)
  CompE ss -> CompE (map (substStmt n v) ss)
  ArithSeqE r -> ArithSeqE (substRange n v r)
  TExpE x -> TExpE (substExp n v x)
  SpliceE k raw x -> SpliceE k raw (substExp n v x)
  QuoteE _ _ -> e
  QuasiE _ _ -> e

-- | Names bound by patterns.
patNames :: [Pat] -> [Name]
patNames = concatMap patNames1
  where
    patNames1 p = case p of
      LitP _ -> []
      VarP m -> [m]
      WildP -> []
      TupP ps -> patNames ps
      UnboxedTupP ps -> patNames ps
      UnboxedSumP x _ _ -> patNames1 x
      ConP _ ps -> patNames ps
      InfixP a _ b -> patNames1 a ++ patNames1 b
      UInfixP a _ b -> patNames1 a ++ patNames1 b
      ParensP x -> patNames1 x
      TildeP x -> patNames1 x
      BangP x -> patNames1 x
      AsP m x -> m : patNames1 x
      RecP _ fs -> concatMap (\(FieldPat _ q) -> patNames1 q) fs
      ListP ps -> patNames ps
      SigP x _ -> patNames1 x
      ViewP _ q -> patNames1 q
      TypeP _ -> []

-- | Substitution in a clause.
substClause :: Name -> Exp -> Clause -> Clause
substClause n v (Clause ps b ds)
  | n `elem` patNames ps = Clause ps b ds
  | otherwise = Clause ps (substBody n v b) ds

-- | Substitution in a match.
substMatch :: Name -> Exp -> Match -> Match
substMatch n v (Match p b ds)
  | n `elem` patNames [p] = Match p b ds
  | otherwise = Match p (substBody n v b) ds

-- | Substitution in a body.
substBody :: Name -> Exp -> Body -> Body
substBody n v b = case b of
  NormalB x -> NormalB (substExp n v x)
  GuardedB gs -> GuardedB (map (\(g, x) -> (substGuard n v g, substExp n v x)) gs)

-- | Substitution in a guard.
substGuard :: Name -> Exp -> Guard -> Guard
substGuard n v g = case g of
  NormalG x -> NormalG (substExp n v x)
  PatG s -> PatG (substStmt n v s)

-- | Substitution in a statement.
substStmt :: Name -> Exp -> Stmt -> Stmt
substStmt n v s = case s of
  BindS p x -> BindS p (substExp n v x)
  LetS _ -> s
  NoBindS x -> NoBindS (substExp n v x)
  ParS xss -> ParS (map (map (substStmt n v)) xss)

-- | Substitution in an arithmetic sequence.
substRange :: Name -> Exp -> Range -> Range
substRange n v r = case r of
  FromR x -> FromR (substExp n v x)
  FromThenR x y -> FromThenR (substExp n v x) (substExp n v y)
  FromToR x y -> FromToR (substExp n v x) (substExp n v y)
  FromThenToR x y z -> FromThenToR (substExp n v x) (substExp n v y) (substExp n v z)

-- | Immediate child expressions of an expression (one level).
expChildren :: Exp -> [Exp]
expChildren e = case e of
  AppE f x -> [f, x]
  AppTypeE f _ -> [f]
  InfixE ml _ mr -> maybe [] (: []) ml ++ maybe [] (: []) mr
  UInfixE a _ b -> [a, b]
  ParensE x -> [x]
  LamE _ b -> [b]
  LamCaseE cs -> [x | Clause _ (NormalB x) _ <- cs] ++ [x | Clause _ (GuardedB gs) _ <- cs, (_, x) <- gs]
  TupE xs -> [x | Just x <- xs]
  UnboxedTupE xs -> [x | Just x <- xs]
  UnboxedSumE x _ _ -> [x]
  ListE xs -> xs
  SigE x _ -> [x]
  LetE _ b -> [b]
  CaseE s ms -> s : [x | Match _ (NormalB x) _ <- ms] ++ [x | Match _ (GuardedB gs) _ <- ms, (_, x) <- gs]
  CondE c t f -> [c, t, f]
  MultiIfE gs -> [x | (_, x) <- gs] ++ [x | (NormalG x, _) <- gs]
  DoE ss -> stmtExps ss
  CompE ss -> stmtExps ss
  ArithSeqE r -> rangeExps r
  TExpE x -> [x]
  SpliceE _ _ x -> [x]
  QuoteE _ _ -> []
  QuasiE _ _ -> []
  VarE _ -> []
  ConE _ -> []
  LitE _ -> []

-- | Expressions embedded in statements.
stmtExps :: [Stmt] -> [Exp]
stmtExps [] = []
stmtExps (s : ss) = case s of
  BindS _ x -> x : stmtExps ss
  LetS _ -> stmtExps ss
  NoBindS x -> x : stmtExps ss
  ParS xss -> concatMap stmtExps xss ++ stmtExps ss

-- | Expressions embedded in an arithmetic sequence.
rangeExps :: Range -> [Exp]
rangeExps r = case r of
  FromR x -> [x]
  FromThenR x y -> [x, y]
  FromToR x y -> [x, y]
  FromThenToR x y z -> [x, y, z]
