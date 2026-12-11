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
  , renderLit
  , renderStmt
  , renderRange
  , renderFieldPat
  , renderTvb
  , renderCxt
  , renderFunDep
  , renderStrategy
  , renderOverlap
  , renderCon
  , renderDeriv
  , renderClause
  , renderMatch
  , renderBody
  , renderGuard
  , comma
  , pipe
  , intercalate
  , sepShows
  , showsName
  , showsExp
  , showsPat
  , showsType
  , showsDec
  , showsRole
  , showsLit
  , showsStmt
  , showsRange
  , showsFieldPat
  , showsTvb
  , showsCxt
  , showsFunDep
  , showsStrategy
  , showsOverlap
  , showsCon
  , showsDeriv
  , showsClause
  , showsMatch
  , showsBody
  , showsGuard
  , expChildren
  , substExp
  , patNames
  , validQuasiName
  , spliceExpError
  , spliceTypeError
  , serializeExpChecked
  , serializeTypeChecked
  ) where

import Data.Char (isAlpha, isAlphaNum)
import qualified Data.Set as S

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

-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes this module to O(N log N) with single-pass
-- traversals:
--
-- * Every @render*@ function is a @ShowS@ difference list (@shows*@,
--   composed with @(.)@ and applied once at the outermost @render*@).
--   The old code nested @(++)@ left-associatively, copying the
--   growing prefix at every node (quadratic on deep expressions,
--   declarations, and types). Fragment order and output bytes are
--   unchanged: @renderX x = showsX x ""@.
-- * List separators use one left-to-right fold ('sepShows') instead
--   of @unwords . map@ over freshly allocated 'String's per node.
-- * 'flattenApp' threads an accumulator ('flattenAppD') instead of
--   @(++)@-appending spine fragments.
-- * 'patNames' threads an accumulator ('patNameD') so binder
--   collection is a single pass with O(1) cons per name.
-- * Capture-avoidance probes ('substExp', 'substClause',
--   'substMatch') test membership in a per-binder 'Set' built once
--   per binder node ('shadows') instead of a linear 'elem' scan per
--   probe.
-- * 'expChildren' collects normal\/guarded right-hand sides in one
--   traversal per clause list (old order preserved) and 'stmtExps'
--   is a single 'foldr'.
--
-- No new flags, no benchmark-specific behavior: rendering output is
-- byte-identical to the pre-B3 implementation.

-- | Render a name, preserving any module qualification.
renderName :: Name -> String
renderName n = showsName n ""

-- | 'renderName' as a 'ShowS' difference list (O(1) append).
showsName :: Name -> ShowS
showsName (Name _ b Nothing) = showString b
showsName (Name _ b (Just m)) = showString m . showChar '.' . showString b

-- | Render a literal.
renderLit :: Lit -> String
renderLit l = showsLit l ""

-- | 'renderLit' as a 'ShowS' difference list (O(1) append).
showsLit :: Lit -> ShowS
showsLit l = case l of
  IntegerL n -> shows n
  IntPrimL n -> shows n . showChar '#'
  WordPrimL n -> shows n . showString "##"
  FloatPrimL r -> shows (fromRational r :: Double) . showChar '#'
  DoublePrimL r -> shows (fromRational r :: Double) . showString "##"
  StringL s -> shows s
  CharL c -> shows c
  StringPrimL s -> shows s . showChar '#'

-- | Render an expression in Template Haskell surface syntax.
renderExp :: Exp -> String
renderExp e = showsExp e ""

-- | 'renderExp' as a 'ShowS' difference list: single-pass, O(1)
-- append per node, byte-identical output.
showsExp :: Exp -> ShowS
showsExp e = case e of
  VarE n -> showsName n
  ConE n -> showsName n
  LitE l -> showsLit l
  AppE f x -> showChar '(' . showsExp f . showChar ' ' . showsExp x . showChar ')'
  AppTypeE f t -> showChar '(' . showsExp f . showString " @" . showsType t . showChar ')'
  InfixE ml o mr ->
    showChar '(' . showsMaybe showsExp ml . showChar ' ' . showsExp o . showChar ' ' . showsMaybe showsExp mr . showChar ')'
  UInfixE a o b -> showChar '(' . showsExp a . showChar ' ' . showsExp o . showChar ' ' . showsExp b . showChar ')'
  ParensE x -> showChar '(' . showsExp x . showChar ')'
  LamE ps b -> showString "(\\" . sepShows " " showsPat ps . showString " -> " . showsExp b . showChar ')'
  LamCaseE cs -> showString "(\\case " . sepShows " " showsClause cs . showChar ')'
  TupE xs -> showChar '(' . sepShows "," (showsMaybe showsExp) xs . showChar ')'
  UnboxedTupE xs -> showString "(# " . sepShows "," (showsMaybe showsExp) xs . showString " #)"
  UnboxedSumE x alt arity -> showString "(# " . showsExp x . showString " | " . shows alt . showChar '/' . shows arity . showString " #)"
  ListE xs -> showChar '[' . sepShows "," showsExp xs . showChar ']'
  SigE x t -> showChar '(' . showsExp x . showString " :: " . showsType t . showChar ')'
  LetE ds b -> showString "(let " . sepShows " " showsDec ds . showString " in " . showsExp b . showChar ')'
  CaseE s ms -> showString "(case " . showsExp s . showString " of " . sepShows " " showsMatch ms . showChar ')'
  CondE c t f -> showString "(if " . showsExp c . showString " then " . showsExp t . showString " else " . showsExp f . showChar ')'
  MultiIfE gs -> showString "(if " . sepShows " " showsGuarded gs . showString ")"
    where showsGuarded (g, x) = showString "| " . showsGuard g . showString " -> " . showsExp x
  DoE ss -> showString "(do " . sepShows "; " showsStmt ss . showChar ')'
  CompE ss -> showString "[comp " . sepShows "; " showsStmt ss . showChar ']'
  ArithSeqE r -> showChar '[' . showsRange r . showChar ']'
  TExpE x -> showString "[|| " . showsExp x . showString " ||]"
  SpliceE UntypedSplice _ x -> showString "$(" . showsExp x . showChar ')'
  SpliceE TypedSplice _ x -> showString "$ $(" . showsExp x . showChar ')'
  QuoteE k s -> case k of
    QuoteExp -> showString "[| " . showString s . showString " |]"
    QuoteDec -> showString "[d| " . showString s . showString " |]"
    QuoteType -> showString "[t| " . showString s . showString " |]"
    QuotePat -> showString "[p| " . showString s . showString " |]"
    QuoteTyped -> showString "[|| " . showString s . showString " ||]"
  QuasiE q s -> showChar '[' . showString q . showChar '|' . showString s . showString "|]"

-- | Render an optional fragment, @_@ when absent.
showsMaybe :: (a -> ShowS) -> Maybe a -> ShowS
showsMaybe _ Nothing = showChar '_'
showsMaybe r (Just x) = r x

-- | Render a do-statement.
renderStmt :: Stmt -> String
renderStmt s = showsStmt s ""

-- | 'renderStmt' as a 'ShowS' difference list.
showsStmt :: Stmt -> ShowS
showsStmt s = case s of
  BindS p x -> showsPat p . showString " <- " . showsExp x
  LetS ds -> showString "let " . sepShows " " showsDec ds
  NoBindS x -> showsExp x
  ParS xss -> showString "par " . sepShows " " (sepShows " " showsStmt) xss

-- | Render an arithmetic sequence descriptor.
renderRange :: Range -> String
renderRange r = showsRange r ""

-- | 'renderRange' as a 'ShowS' difference list.
showsRange :: Range -> ShowS
showsRange r = case r of
  FromR x -> showsExp x . showString " .."
  FromThenR x y -> showsExp x . showString ", " . showsExp y . showString " .."
  FromToR x y -> showsExp x . showString " .. " . showsExp y
  FromThenToR x y z -> showsExp x . showString ", " . showsExp y . showString " .. " . showsExp z

-- | Render a pattern.
renderPat :: Pat -> String
renderPat p = showsPat p ""

-- | 'renderPat' as a 'ShowS' difference list.
showsPat :: Pat -> ShowS
showsPat p = case p of
  LitP l -> showsLit l
  VarP n -> showsName n
  WildP -> showChar '_'
  TupP ps -> showChar '(' . sepShows "," showsPat ps . showChar ')'
  UnboxedTupP ps -> showString "(# " . sepShows "," showsPat ps . showString " #)"
  UnboxedSumP x alt arity -> showString "(# " . showsPat x . showString " | " . shows alt . showChar '/' . shows arity . showString " #)"
  ConP n ps -> showChar '(' . showsName n . showChar ' ' . sepShows " " showsPat ps . showChar ')'
  InfixP a n b -> showChar '(' . showsPat a . showChar ' ' . showsName n . showChar ' ' . showsPat b . showChar ')'
  UInfixP a n b -> showChar '(' . showsPat a . showChar ' ' . showsName n . showChar ' ' . showsPat b . showChar ')'
  ParensP x -> showChar '(' . showsPat x . showChar ')'
  TildeP x -> showString "~(" . showsPat x . showChar ')'
  BangP x -> showString "!(" . showsPat x . showChar ')'
  AsP n x -> showsName n . showChar '@' . showsPat x
  RecP n fs -> showsName n . showChar '{' . sepShows "," showsFieldPat fs . showChar '}'
  ListP ps -> showChar '[' . sepShows "," showsPat ps . showChar ']'
  SigP x t -> showChar '(' . showsPat x . showString " :: " . showsType t . showChar ')'
  ViewP x q -> showChar '(' . showsExp x . showString " -> " . showsPat q . showChar ')'
  TypeP t -> showString "type(" . showsType t . showChar ')'

-- | Render a record pattern field.
renderFieldPat :: FieldPat -> String
renderFieldPat f = showsFieldPat f ""

-- | 'renderFieldPat' as a 'ShowS' difference list.
showsFieldPat :: FieldPat -> ShowS
showsFieldPat (FieldPat n p) = showsName n . showString " = " . showsPat p

-- | Render a type.
renderType :: Type -> String
renderType t = showsType t ""

-- | 'renderType' as a 'ShowS' difference list. The application spine
-- is flattened with an accumulator ('flattenAppD'): one pass, O(1)
-- cons per spine node, byte-identical output.
showsType :: Type -> ShowS
showsType t = case t of
  ForallT bs cx x -> showString "(forall " . sepShows " " showsTvb bs . showString ". " . showsCxt cx . showsType x . showChar ')'
  AppT f x -> showChar '(' . sepShows " " showsType (flattenAppD f [x]) . showChar ')'
  SigT x k -> showChar '(' . showsType x . showString " :: " . showsType k . showChar ')'
  VarT n -> showsName n
  ConT n -> showsName n
  PromotedT n -> showChar '\'' . showsName n
  TupleT n -> showChar '(' . showString (replicate (n - 1) ',') . showChar ')'
  UnboxedTupleT n -> showString "(#" . showString (replicate (n - 1) ',') . showString "#)"
  UnboxedSumT n -> showString "(#|" . showString (replicate (n - 1) '|') . showString "#)"
  ArrowT -> showString "(->)"
  EqualityT -> showString "(~)"
  ListT -> showString "[]"
  PromotedTupleT n -> showString "'(" . showString (replicate (n - 1) ',') . showChar ')'
  PromotedNilT -> showString "'[]"
  PromotedConsT -> showString "(':)"
  StarT -> showChar '*'
  ConstraintT -> showString "Constraint"
  LitT l -> case l of
    NumTyLit n -> shows n
    StrTyLit s -> shows s
  WildCardT -> showChar '_'
  InfixT a n b -> showChar '(' . showsType a . showChar ' ' . showsName n . showChar ' ' . showsType b . showChar ')'
  UInfixT a n b -> showChar '(' . showsType a . showChar ' ' . showsName n . showChar ' ' . showsType b . showChar ')'
  ParensT x -> showChar '(' . showsType x . showChar ')'
  AppKindT x k -> showChar '(' . showsType x . showString " @" . showsType k . showChar ')'
  ImplicitParamT s x -> showString "(?" . showString s . showString " :: " . showsType x . showChar ')'

-- | Flatten an application spine with an accumulator: one pass, O(1)
-- cons per node.
flattenAppD :: Type -> [Type] -> [Type]
flattenAppD (AppT f y) acc = flattenAppD f (y : acc)
flattenAppD u acc = u : acc

-- | Render a quantified binder.
renderTvb :: TyVarBndr -> String
renderTvb b = showsTvb b ""

-- | 'renderTvb' as a 'ShowS' difference list.
showsTvb :: TyVarBndr -> ShowS
showsTvb b = case b of
  PlainTV n -> showsName n
  KindedTV n k -> showChar '(' . showsName n . showString " :: " . showsType k . showChar ')'

-- | Render a constraint context.
renderCxt :: Cxt -> String
renderCxt cx = showsCxt cx ""

-- | 'renderCxt' as a 'ShowS' difference list.
showsCxt :: Cxt -> ShowS
showsCxt [] = id
showsCxt [x] = showsType x . showString " => "
showsCxt xs = showChar '(' . sepShows "," showsType xs . showString ") => "

-- | Render a declaration.
renderDec :: Dec -> String
renderDec d = showsDec d ""

-- | 'renderDec' as a 'ShowS' difference list.
showsDec :: Dec -> ShowS
showsDec d = case d of
  FunD n cs -> showsName n . showChar ' ' . sepShows " " showsClause cs
  ValD p b ds -> showsPat p . showString " = " . showsBody b . showString " where " . sepShows " " showsDec ds
  DataD cx n bs mk cons ders ->
    showString "data " . showsCxt cx . showsName n . showChar ' ' . sepShows " " showsTvb bs
      . showsMaybeKind mk . showString " = " . sepShows "|" showsCon cons
      . showChar ' ' . sepShows " " showsDeriv ders
  NewtypeD cx n bs mk c ders ->
    showString "newtype " . showsCxt cx . showsName n . showChar ' ' . sepShows " " showsTvb bs
      . showsMaybeKind mk . showString " = " . showsCon c
      . showChar ' ' . sepShows " " showsDeriv ders
  TySynD n bs t -> showString "type " . showsName n . showChar ' ' . sepShows " " showsTvb bs . showString " = " . showsType t
  ClassD cx n bs fds ds ->
    showString "class " . showsCxt cx . showsName n . showChar ' ' . sepShows " " showsTvb bs
      . showString " | " . sepShows "," showsFunDep fds . showString " where " . sepShows " " showsDec ds
  InstanceD mo cx t ds ->
    showString "instance " . showsMaybe showsOverlap mo . showsCxt cx . showsType t
      . showString " where " . sepShows " " showsDec ds
  SigD n t -> showsName n . showString " :: " . showsType t
  KiSigD n t -> showString "type " . showsName n . showString " :: " . showsType t
  ForeignD f -> case f of
    ImportF c abi fn n t -> showString "foreign import " . showString c . showChar ' ' . shows abi . showChar ' ' . shows fn . showChar ' ' . showsName n . showString " :: " . showsType t
    ExportF c fn n t -> showString "foreign export " . showString c . showChar ' ' . shows fn . showChar ' ' . showsName n . showString " :: " . showsType t
  InfixD fx n op -> showsFixity fx . showChar ' ' . shows n . showChar ' ' . showsName op
  DefaultD ts -> showString "default (" . sepShows "," showsType ts . showChar ')'
  PragmaD s -> showString "{-# " . showString s . showString " #-}"
  DataFamilyD n bs mk -> showString "data family " . showsName n . showChar ' ' . sepShows " " showsTvb bs . showsMaybeKind mk
  OpenTypeFamilyD t -> showString "type instance " . showsType t
  ClosedTypeFamilyD t eqs -> showString "type family " . showsType t . showString " where " . sepShows " " showsType eqs
  PatSynD n p q -> showString "pattern " . showsName n . showString " = " . showsPat p . showString " where " . showsPat q
  PatSynSigD n t -> showString "pattern " . showsName n . showString " :: " . showsType t
  RoleAnnotD n rs -> showString "type role " . showsName n . showChar ' ' . sepShows " " showsRole rs
  StandaloneDerivD ms cx t -> showString "deriving " . showsMaybe showsStrategy ms . showsCxt cx . showsType t
  DefaultSigD n t -> showString "default " . showsName n . showString " :: " . showsType t
  TySynEqn mn l r -> showString "type instance " . showsMaybe showsName mn . showsType l . showString " = " . showsType r

-- | Render an optional kind annotation (@ :: T@ when present).
showsMaybeKind :: Maybe Type -> ShowS
showsMaybeKind = showsMaybe (\t -> showString " :: " . showsType t)

-- | Render fixity keyword.
showsFixity :: Fixity -> ShowS
showsFixity fx = case fx of
  InfixL -> showString "infixl"
  InfixR -> showString "infixr"
  InfixN -> showString "infix"

-- | Render a role.
renderRole :: Role -> String
renderRole r = showsRole r ""

-- | 'renderRole' as a 'ShowS' difference list.
showsRole :: Role -> ShowS
showsRole r = case r of
  NominalR -> showString "nominal"
  RepresentationalR -> showString "representational"
  PhantomR -> showString "phantom"
  InferR -> showString "infer"

-- | Render a deriving strategy.
renderStrategy :: DerivStrategy -> String
renderStrategy s = showsStrategy s ""

-- | 'renderStrategy' as a 'ShowS' difference list.
showsStrategy :: DerivStrategy -> ShowS
showsStrategy s = case s of
  StockStrategy -> showString "stock "
  AnyclassStrategy -> showString "anyclass "
  NewtypeStrategy -> showString "newtype "

-- | Render a functional dependency.
renderFunDep :: FunDep -> String
renderFunDep fd = showsFunDep fd ""

-- | 'renderFunDep' as a 'ShowS' difference list.
showsFunDep :: FunDep -> ShowS
showsFunDep (FunDep ls rs) = sepShows " " showsName ls . showString " -> " . sepShows " " showsName rs

-- | Render overlap.
renderOverlap :: Overlap -> String
renderOverlap o = showsOverlap o ""

-- | 'renderOverlap' as a 'ShowS' difference list.
showsOverlap :: Overlap -> ShowS
showsOverlap o = case o of
  NoOverlap -> id
  Overlappable -> showString "overlappable "
  Overlapping -> showString "overlapping "
  Overlaps -> showString "overlaps "
  Incoherent -> showString "incoherent "

-- | Render a constructor.
renderCon :: Con -> String
renderCon c = showsCon c ""

-- | 'renderCon' as a 'ShowS' difference list.
showsCon :: Con -> ShowS
showsCon c = case c of
  NormalC n fs -> showsName n . showChar ' ' . sepShows " " (showsType . snd) fs
  RecC n fs -> showsName n . showChar '{' . sepShows "," showsField fs . showChar '}'
    where showsField (x, _, t) = showsName x . showString " :: " . showsType t
  InfixC a n b -> showsType (snd a) . showChar ' ' . showsName n . showChar ' ' . showsType (snd b)
  ForallC bs cx k -> showString "forall " . sepShows " " showsTvb bs . showString ". " . showsCxt cx . showsCon k
  GadtC ns fs t -> sepShows "," showsName ns . showString " :: " . sepShows "," (showsType . snd) fs . showString " -> " . showsType t
  RecGadtC ns fs t -> sepShows "," showsName ns . showString " :: {" . sepShows "," showsGField fs . showString "} -> " . showsType t
    where showsGField (x, _, u) = showsName x . showString " :: " . showsType u

-- | Render a deriving clause.
renderDeriv :: DerivClause -> String
renderDeriv dc = showsDeriv dc ""

-- | 'renderDeriv' as a 'ShowS' difference list.
showsDeriv :: DerivClause -> ShowS
showsDeriv (DerivClause ms cx) = showString "deriving " . showsMaybe showsStrategy ms . showsCxt cx

-- | Render a clause.
renderClause :: Clause -> String
renderClause cl = showsClause cl ""

-- | 'renderClause' as a 'ShowS' difference list.
showsClause :: Clause -> ShowS
showsClause (Clause ps b ds) = sepShows " " showsPat ps . showString " = " . showsBody b . showString " where " . sepShows " " showsDec ds

-- | Render a case match.
renderMatch :: Match -> String
renderMatch m = showsMatch m ""

-- | 'renderMatch' as a 'ShowS' difference list.
showsMatch :: Match -> ShowS
showsMatch (Match p b ds) = showsPat p . showString " -> " . showsBody b . showString "; " . sepShows " " showsDec ds

-- | Render a body. Pattern guards pair with unit and render bare.
renderBody :: Body -> String
renderBody b = showsBody b ""

-- | 'renderBody' as a 'ShowS' difference list.
showsBody :: Body -> ShowS
showsBody b = case b of
  NormalB x -> showsExp x
  GuardedB gs -> sepShows " " showsGuarded gs
  where
    showsGuarded (PatG s, _) = showString "| " . showsStmt s
    showsGuarded (g, x) = showString "| " . showsGuard g . showString " = " . showsExp x

-- | Render a guard.
renderGuard :: Guard -> String
renderGuard g = showsGuard g ""

-- | 'renderGuard' as a 'ShowS' difference list.
showsGuard :: Guard -> ShowS
showsGuard g = case g of
  NormalG x -> showsExp x
  PatG s -> showsStmt s

-- | Join with commas.
comma :: [String] -> String
comma = intercalate ","

-- | Join with bars.
pipe :: [String] -> String
pipe = intercalate "|"

-- | Join with a separator.
intercalate :: String -> [String] -> String
intercalate s xs = sepShows s showString xs ""

-- | Join rendered fragments with a separator in one left-to-right
-- pass (no intermediate 'String' per element, no nested '(++)').
sepShows :: String -> (a -> ShowS) -> [a] -> ShowS
sepShows _ _ [] = id
sepShows s r (x : xs) = r x . foldr (\y rest -> showString s . r y . rest) id xs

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
    | shadows n ps -> e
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

-- | Whether a name is shadowed by a binder list: membership in the
-- per-binder 'Set' built once per binder node (O(log M) per probe)
-- instead of a linear 'elem' scan per probe.
shadows :: Name -> [Pat] -> Bool
shadows n ps = S.member n (S.fromList (patNames ps))

-- | Names bound by patterns: a single pass with O(1) cons per name
-- ('patNamesD'\/'patNameD' thread the accumulator, so nested
-- patterns never allocate an intermediate list or re-copy a growing
-- prefix).
patNames :: [Pat] -> [Name]
patNames ps = patNamesD ps []

-- | Accumulator worker for 'patNames' over a pattern list.
patNamesD :: [Pat] -> [Name] -> [Name]
patNamesD [] acc = acc
patNamesD (p : qs) acc = patNameD p (patNamesD qs acc)

-- | Accumulator worker for 'patNames': @patNameD p rest@ prepends
-- exactly the names bound by @p@ (in left-to-right order) to @rest@.
patNameD :: Pat -> [Name] -> [Name]
patNameD p acc = case p of
  LitP _ -> acc
  VarP m -> m : acc
  WildP -> acc
  TupP ps -> patNamesD ps acc
  UnboxedTupP ps -> patNamesD ps acc
  UnboxedSumP x _ _ -> patNameD x acc
  ConP _ ps -> patNamesD ps acc
  InfixP a _ b -> patNameD a (patNameD b acc)
  UInfixP a _ b -> patNameD a (patNameD b acc)
  ParensP x -> patNameD x acc
  TildeP x -> patNameD x acc
  BangP x -> patNameD x acc
  AsP m x -> m : patNameD x acc
  RecP _ fs -> foldr (\(FieldPat _ q) rest -> patNameD q rest) acc fs
  ListP ps -> patNamesD ps acc
  SigP x _ -> patNameD x acc
  ViewP _ q -> patNameD q acc
  TypeP _ -> acc

-- | Substitution in a clause.
substClause :: Name -> Exp -> Clause -> Clause
substClause n v (Clause ps b ds)
  | shadows n ps = Clause ps b ds
  | otherwise = Clause ps (substBody n v b) ds

-- | Substitution in a match.
substMatch :: Name -> Exp -> Match -> Match
substMatch n v (Match p b ds)
  | shadows n [p] = Match p b ds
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
-- Clause and match lists are traversed once ('clauseRhssD',
-- 'matchRhssD'); the old normal-before-guarded order is preserved by
-- collecting into two accumulators with a single final splice.
expChildren :: Exp -> [Exp]
expChildren e = case e of
  AppE f x -> [f, x]
  AppTypeE f _ -> [f]
  InfixE ml _ mr -> case (ml, mr) of
    (Just a, Just b) -> [a, b]
    (Just a, Nothing) -> [a]
    (Nothing, Just b) -> [b]
    (Nothing, Nothing) -> []
  UInfixE a _ b -> [a, b]
  ParensE x -> [x]
  LamE _ b -> [b]
  LamCaseE cs -> clauseRhssD cs []
  TupE xs -> [x | Just x <- xs]
  UnboxedTupE xs -> [x | Just x <- xs]
  UnboxedSumE x _ _ -> [x]
  ListE xs -> xs
  SigE x _ -> [x]
  LetE _ b -> [b]
  CaseE s ms -> s : matchRhssD ms []
  CondE c t f -> [c, t, f]
  MultiIfE gs -> branchBodiesD gs []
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

-- | Right-hand sides of a clause list in the historical
-- normal-before-guarded order, collected in one traversal: normal
-- bodies accumulate in @ns@, guarded bodies in @gs@, spliced once.
clauseRhssD :: [Clause] -> [Exp] -> [Exp]
clauseRhssD cs acc = let (ns, gs) = foldr split ([], []) cs in ns ++ gs ++ acc
  where
    split (Clause _ (NormalB x) _) (ns, gs) = (x : ns, gs)
    split (Clause _ (GuardedB gbs) _) (ns, gs) =
      (ns, foldr (\(_, x) rest -> x : rest) gs gbs)

-- | Right-hand sides of a match list (same single-traversal shape as
-- 'clauseRhssD').
matchRhssD :: [Match] -> [Exp] -> [Exp]
matchRhssD ms acc = let (ns, gs) = foldr split ([], []) ms in ns ++ gs ++ acc
  where
    split (Match _ (NormalB x) _) (ns, gs) = (x : ns, gs)
    split (Match _ (GuardedB gbs) _) (ns, gs) =
      (ns, foldr (\(_, x) rest -> x : rest) gs gbs)

-- | Bodies and normal guards of a multi-way-if list in the
-- historical bodies-before-guards order, collected in one traversal.
branchBodiesD :: [(Guard, Exp)] -> [Exp] -> [Exp]
branchBodiesD gs acc = let (bs, ns) = foldr split ([], []) gs in bs ++ ns ++ acc
  where
    split ((NormalG x, y)) (bs, ns) = (y : bs, x : ns)
    split ((_, y)) (bs, ns) = (y : bs, ns)

-- | Expressions embedded in statements: a single 'foldr' (O(1) cons
-- per statement, no intermediate lists).
stmtExps :: [Stmt] -> [Exp]
stmtExps = foldr stmtCons []
  where
    stmtCons (BindS _ x) acc = x : acc
    stmtCons (LetS _) acc = acc
    stmtCons (NoBindS x) acc = x : acc
    stmtCons (ParS xss) acc = foldr stmtCons acc (concat xss)

-- | Expressions embedded in an arithmetic sequence.
rangeExps :: Range -> [Exp]
rangeExps r = case r of
  FromR x -> [x]
  FromThenR x y -> [x, y]
  FromToR x y -> [x, y]
  FromThenToR x y z -> [x, y, z]

-- ---------------------------------------------------------------------------
-- Checked serialization (malformed-slice refusal)
-- ---------------------------------------------------------------------------
--
-- Note [Splice serialization refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderExp' is total and always produces text, but not every 'Exp'
-- renders to text that reparses to the same tree: a 'QuoteE' body
-- containing the closing @|]@ breaks out of its quote, a 'QuasiE'
-- with a non-identifier quoter name renders a different opener, a
-- one-element 'TupE' renders as a parenthesized expression, and an
-- 'UnboxedSumE' index outside @[1..arity]@ is not a valid sum.
-- 'spliceExpError' refuses exactly those shapes (recursing through
-- child expressions, clause/match bodies, and declaration bodies);
-- 'serializeExpChecked' is the fail-closed boundary cross-target
-- drivers serialize through. 'spliceTypeError' does the same for
-- tuple/sum arities that render to invalid type text. Rendering
-- itself is unchanged (byte-identical to the pinned forms).

-- | Whether @needle@ occurs in @haystack@ (total substring search).
containsSub :: String -> String -> Bool
containsSub needle haystack = go haystack
  where
    go [] = null needle
    go s@(_ : rest) = startsWith needle s || go rest
    startsWith [] _ = True
    startsWith (_ : _) [] = False
    startsWith (a : as) (b : bs) = a == b && startsWith as bs

-- | A quasiquoter name the bracket syntax can carry: a nonempty
-- identifier (letter or @_@, then alphanumerics, @_@, or @'@).
validQuasiName :: String -> Bool
validQuasiName [] = False
validQuasiName (c : cs) =
  (isAlpha c || c == '_') && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs

-- | First refusal in a list of validation results.
firstSpliceError :: [Maybe String] -> Maybe String
firstSpliceError [] = Nothing
firstSpliceError (Just err : _) = Just err
firstSpliceError (Nothing : errs) = firstSpliceError errs

-- | Refusal reason for one expression node itself (children aside).
spliceNodeError :: Exp -> Maybe String
spliceNodeError e = case e of
  QuoteE _ s
    | containsSub "|]" s ->
        Just "quote body contains closing |] and would break out of its quote"
  QuasiE q s
    | not (validQuasiName q) ->
        Just ("invalid quasiquoter name: " ++ show q)
    | containsSub "|]" s ->
        Just "quasiquote body contains closing |] and would break out of its quote"
  TupE xs
    | length xs == 1 ->
        Just "one-element tuple does not round-trip (renders as a parenthesized expression)"
  UnboxedSumE _ alt arity
    | arity < 1 || alt < 1 || alt > arity ->
        Just ("unboxed-sum index out of range: " ++ show alt ++ "/" ++ show arity)
  _ -> Nothing

-- | Expressions carried by a declaration body (the constructors that
-- embed expressions; the remaining constructors carry none).
decBodyExps :: Dec -> [Exp]
decBodyExps d = case d of
  FunD _ cs -> concatMap (\(Clause _ b _) -> bodyExps b) cs
  ValD _ b ds -> bodyExps b ++ concatMap decBodyExps ds
  ClassD _ _ _ _ ds -> concatMap decBodyExps ds
  InstanceD _ _ _ ds -> concatMap decBodyExps ds
  DataD _ _ _ _ _ _ -> []
  NewtypeD _ _ _ _ _ _ -> []
  TySynD _ _ _ -> []
  SigD _ _ -> []
  KiSigD _ _ -> []
  ForeignD _ -> []
  InfixD _ _ _ -> []
  DefaultD _ -> []
  PragmaD _ -> []
  DataFamilyD _ _ _ -> []
  OpenTypeFamilyD _ -> []
  ClosedTypeFamilyD _ _ -> []
  PatSynD _ _ _ -> []
  PatSynSigD _ _ -> []
  RoleAnnotD _ _ -> []
  StandaloneDerivD _ _ _ -> []
  DefaultSigD _ _ -> []
  TySynEqn _ _ _ -> []

-- | Expressions carried by a clause or match body.
bodyExps :: Body -> [Exp]
bodyExps b = case b of
  NormalB x -> [x]
  GuardedB gs -> concatMap (\(g, x) -> guardExps g ++ [x]) gs

-- | Expressions carried by one guard.
guardExps :: Guard -> [Exp]
guardExps g = case g of
  NormalG x -> [x]
  PatG s -> stmtBodyExps s

-- | Expressions carried by one statement, including @let@ bodies.
stmtBodyExps :: Stmt -> [Exp]
stmtBodyExps s = case s of
  BindS _ x -> [x]
  LetS ds -> concatMap decBodyExps ds
  NoBindS x -> [x]
  ParS xss -> concatMap (concatMap stmtBodyExps) xss

-- | Declaration-body expressions attached directly to a node (the
-- ones 'expChildren' does not reach: @let@ groups under 'LetE' and
-- 'LetS', and @where@ groups under clauses and matches).
attachedDecExps :: Exp -> [Exp]
attachedDecExps e = case e of
  LetE ds _ -> concatMap decBodyExps ds
  LamCaseE cs -> concatMap (\(Clause _ _ ds) -> concatMap decBodyExps ds) cs
  CaseE _ ms -> concatMap (\(Match _ _ ds) -> concatMap decBodyExps ds) ms
  DoE ss -> concatMap stmtBodyExps ss
  CompE ss -> concatMap stmtBodyExps ss
  _ -> []

-- | 'Just' a refusal reason if this expression cannot be serialized
-- and reparsed cleanly; 'Nothing' if it can. Total on every input.
spliceExpError :: Exp -> Maybe String
spliceExpError e = case spliceNodeError e of
  Just err -> Just err
  Nothing -> firstSpliceError (map spliceExpError (expChildren e ++ attachedDecExps e))

-- | Tuple/sum arity refusal for one type node itself.
spliceTypeNodeError :: Type -> Maybe String
spliceTypeNodeError t = case t of
  TupleT n -> arityError "TupleT" n
  PromotedTupleT n -> arityError "PromotedTupleT" n
  UnboxedTupleT n -> arityError "UnboxedTupleT" n
  UnboxedSumT n
    | n < 1 -> Just ("UnboxedSumT arity must be at least 1: " ++ show n)
  _ -> Nothing
  where
    arityError name n
      | n < 0 || n == 1 = Just (name ++ " arity must be 0 or at least 2: " ++ show n)
      | otherwise = Nothing

-- | 'Just' a refusal reason if this type cannot be serialized and
-- reparsed cleanly; 'Nothing' if it can. Total on every input.
spliceTypeError :: Type -> Maybe String
spliceTypeError t = case spliceTypeNodeError t of
  Just err -> Just err
  Nothing -> firstSpliceError (map spliceTypeError (typeChildren t))
  where
    typeChildren u = case u of
      ForallT bs cx x -> map tvbKind bs ++ cx ++ [x]
      AppT f x -> [f, x]
      SigT x k -> [x, k]
      InfixT a _ b -> [a, b]
      UInfixT a _ b -> [a, b]
      ParensT x -> [x]
      AppKindT x k -> [x, k]
      ImplicitParamT _ x -> [x]
      _ -> []
    tvbKind b = case b of
      PlainTV _ -> WildCardT
      KindedTV _ k -> k

-- | Serialize an expression, refusing malformed splice shapes
-- fail-closed ('spliceExpError'). Valid inputs render byte-identical
-- to 'renderExp'.
serializeExpChecked :: Exp -> Either String String
serializeExpChecked e = case spliceExpError e of
  Just err -> Left err
  Nothing -> Right (renderExp e)

-- | Serialize a type, refusing invalid tuple/sum arities fail-closed
-- ('spliceTypeError'). Valid inputs render byte-identical to
-- 'renderType'.
serializeTypeChecked :: Type -> Either String String
serializeTypeChecked t = case spliceTypeError t of
  Just err -> Left err
  Nothing -> Right (renderType t)
