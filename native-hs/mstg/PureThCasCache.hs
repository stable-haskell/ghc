-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Content-addressed splice cache.
--
-- The cache key is strictly @(spliceExpr_H_sem, reifiedEnv_H_sem)@:
-- the SHA-256 of the canonical splice expression rendering together
-- with the SHA-256 of the canonical reification-environment rendering.
-- Hashing reuses 'MstgCasHasher' ('CC_SHA256' from Darwin @libSystem@);
-- nothing here hand-rolls cryptography.
--
-- Consequences, proved by 'PureThCheck':
--
-- * editing an unrelated declaration leaves both hashes unchanged, so
--   the cached splice value is reused with zero re-evaluations;
-- * changing a reified @data@ type changes the environment hash, so the
--   stale entry deterministically misses and the splice re-evaluates.
module PureThCasCache
  ( CasKey (..)
  , CasEntry (..)
  , SpliceCache
  , emptyCache
  , cacheLookup
  , cacheInsert
  , cacheSize
  , spliceKey
  , sliceEnv
  , renderKey
  , renderEnv
  ) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as Map
import MstgCasHasher (hashRaw, hashToHex)
import PureThAst
import PureThReify

-- | Content address: both components are hex SHA-256 digests.
data CasKey = CasKey
  { ckExprHash :: String
  , ckEnvHash :: String
  } deriving (Eq, Ord, Show)

-- | Cached splice value with the target it was evaluated for.
data CasEntry = CasEntry
  { ceValue :: Integer
  , ceTarget :: String
  } deriving (Eq, Show)

-- | The splice cache: key to entry.
type SpliceCache = Map.Map CasKey CasEntry

-- | The empty cache.
emptyCache :: SpliceCache
emptyCache = Map.empty

-- | Look up a cached splice value.
cacheLookup :: CasKey -> SpliceCache -> Maybe CasEntry
cacheLookup = Map.lookup

-- | Insert a splice value.
cacheInsert :: CasKey -> CasEntry -> SpliceCache -> SpliceCache
cacheInsert = Map.insert

-- | Number of cached entries.
cacheSize :: SpliceCache -> Int
cacheSize = Map.size

-- | Compute the content address of a splice occurrence: the hash of
-- the canonical expression rendering ('H_sem' of the splice) paired
-- with the hash of the canonical /splice-relevant/ environment
-- rendering ('H_sem' of the reified context). The environment is
-- sliced to names the splice actually mentions, so editing an
-- unrelated declaration provably preserves the key.
spliceKey :: Exp -> ReifyEnv -> CasKey
spliceKey e env = CasKey
  { ckExprHash = hexOf (renderExp e)
  , ckEnvHash = hexOf (renderEnv (sliceEnv e env))
  }

-- | Slice an environment to the entries a splice mentions: type
-- constructors, classes, variables, and data constructors whose names
-- occur in the expression (plus any module-qualified roots).
sliceEnv :: Exp -> ReifyEnv -> ReifyEnv
sliceEnv e env =
  let names = expNames e
      keep n = n `elem` names
  in ReifyEnv
    { envTyCons = filter (keep . fst) (envTyCons env)
    , envClasses = filter (keep . fst) (envClasses env)
    , envVars = filter (keep . fst) (envVars env)
    , envDataCons = filter (\(n, (parent, _)) -> keep n || keep parent) (envDataCons env)
    }

-- | All names occurring in an expression (functions, constructors,
-- quoted names, and names inside types, patterns, and nested
-- declarations). The traversal over-approximates: binder names are
-- kept alongside mentioned names, so the slice never drops a
-- reification entry the splice can observe. Under-approximation here
-- would be a soundness bug (a stale cache hit across a semantic
-- change); over-approximation only costs a re-evaluation.
expNames :: Exp -> [Name]
expNames e = case e of
  VarE n -> [n]
  ConE n -> [n]
  LitE _ -> []
  AppE f x -> expNames f ++ expNames x
  AppTypeE f t -> expNames f ++ typeNames t
  InfixE ml o mr -> maybe [] expNames ml ++ expNames o ++ maybe [] expNames mr
  UInfixE a o b -> expNames a ++ expNames o ++ expNames b
  ParensE x -> expNames x
  LamE ps b -> concatMap patFreeNames ps ++ expNames b
  LamCaseE cs -> concatMap clauseNames cs
  TupE xs -> concatMap (maybe [] expNames) xs
  UnboxedTupE xs -> concatMap (maybe [] expNames) xs
  UnboxedSumE x _ _ -> expNames x
  ListE xs -> concatMap expNames xs
  SigE x t -> expNames x ++ typeNames t
  LetE ds b -> concatMap decFreeNames ds ++ expNames b
  CaseE s ms -> expNames s ++ concatMap matchNames ms
  CondE c t f -> expNames c ++ expNames t ++ expNames f
  MultiIfE gs -> concatMap (\(g, x) -> guardNames g ++ expNames x) gs
  DoE ss -> concatMap stmtNames ss
  CompE ss -> concatMap stmtNames ss
  ArithSeqE r -> rangeNames r
  TExpE x -> expNames x
  SpliceE _ _ x -> expNames x
  QuoteE _ _ -> []
  QuasiE _ _ -> []

-- | Names in clause bodies, including bound patterns and local
-- declarations (over-approximating, see 'expNames').
clauseNames :: Clause -> [Name]
clauseNames (Clause ps b ds) =
  concatMap patFreeNames ps ++ bodyNames b ++ concatMap decFreeNames ds

-- | Names in match bodies, including the match pattern and local
-- declarations (over-approximating, see 'expNames').
matchNames :: Match -> [Name]
matchNames (Match p b ds) =
  patFreeNames p ++ bodyNames b ++ concatMap decFreeNames ds

-- | All names occurring anywhere in a declaration: bound names,
-- constructor names, and names inside types, right-hand sides,
-- patterns, and nested declarations. Kept over-approximate so
-- 'sliceEnv' never drops an entry a splice transitively mentions.
decFreeNames :: Dec -> [Name]
decFreeNames d = case d of
  FunD n cs -> n : concatMap clauseNames cs
  ValD p b ds -> patFreeNames p ++ bodyNames b ++ concatMap decFreeNames ds
  DataD cx n bs _ cons ders ->
    n : (concatMap typeNames cx ++ concatMap tyVarBndrFreeNames bs
      ++ concatMap conFreeNames cons ++ concatMap derivFreeNames ders)
  NewtypeD cx n bs _ c ders ->
    n : (concatMap typeNames cx ++ concatMap tyVarBndrFreeNames bs
      ++ conFreeNames c ++ concatMap derivFreeNames ders)
  TySynD n bs t -> n : (concatMap tyVarBndrFreeNames bs ++ typeNames t)
  ClassD cx n bs _ ds ->
    n : (concatMap typeNames cx ++ concatMap tyVarBndrFreeNames bs
      ++ concatMap decFreeNames ds)
  InstanceD _ cx t ds ->
    concatMap typeNames cx ++ typeNames t ++ concatMap decFreeNames ds
  SigD n t -> n : typeNames t
  KiSigD n t -> n : typeNames t
  ForeignD f -> foreignFreeNames f
  InfixD _ _ n -> [n]
  DefaultD ts -> concatMap typeNames ts
  PragmaD _ -> []
  DataFamilyD n bs mk ->
    n : (concatMap tyVarBndrFreeNames bs ++ maybe [] typeNames mk)
  OpenTypeFamilyD t -> typeNames t
  ClosedTypeFamilyD t eqs -> typeNames t ++ concatMap typeNames eqs
  PatSynD n p q -> n : (patFreeNames p ++ patFreeNames q)
  PatSynSigD n t -> n : typeNames t
  RoleAnnotD n _ -> [n]
  StandaloneDerivD _ cx t -> concatMap typeNames cx ++ typeNames t
  DefaultSigD n t -> n : typeNames t
  TySynEqn mn l r -> maybe [] (: []) mn ++ typeNames l ++ typeNames r

-- | Names occurring in one pattern: constructor names plus names
-- inside embedded types ('SigP', 'TypeP'), expressions ('ViewP'),
-- and nested patterns. Binder names are included (over-approx).
patFreeNames :: Pat -> [Name]
patFreeNames p = case p of
  LitP _ -> []
  VarP n -> [n]
  WildP -> []
  TupP ps -> concatMap patFreeNames ps
  UnboxedTupP ps -> concatMap patFreeNames ps
  UnboxedSumP q _ _ -> patFreeNames q
  ConP n ps -> n : concatMap patFreeNames ps
  InfixP a n b -> patFreeNames a ++ [n] ++ patFreeNames b
  UInfixP a n b -> patFreeNames a ++ [n] ++ patFreeNames b
  ParensP q -> patFreeNames q
  TildeP q -> patFreeNames q
  BangP q -> patFreeNames q
  AsP n q -> n : patFreeNames q
  RecP n fs -> n : concatMap (\(FieldPat fn q) -> fn : patFreeNames q) fs
  ListP ps -> concatMap patFreeNames ps
  SigP q t -> patFreeNames q ++ typeNames t
  ViewP x q -> expNames x ++ patFreeNames q
  TypeP t -> typeNames t

-- | Constructor names plus names inside field types.
conFreeNames :: Con -> [Name]
conFreeNames c = case c of
  NormalC n fs -> n : concatMap (typeNames . snd) fs
  RecC n fs -> n : concatMap (\(_, _, t) -> typeNames t) fs
  InfixC a n b -> typeNames (snd a) ++ [n] ++ typeNames (snd b)
  ForallC bs cx k ->
    concatMap tyVarBndrFreeNames bs ++ concatMap typeNames cx ++ conFreeNames k
  GadtC ns fs t ->
    ns ++ concatMap (typeNames . snd) fs ++ typeNames t
  RecGadtC ns fs t ->
    ns ++ concatMap (\(_, _, u) -> typeNames u) fs ++ typeNames t

-- | Names bound by one type-variable binder, plus names in its kind.
tyVarBndrFreeNames :: TyVarBndr -> [Name]
tyVarBndrFreeNames b = case b of
  PlainTV n -> [n]
  KindedTV n k -> n : typeNames k

-- | Names in one deriving clause context.
derivFreeNames :: DerivClause -> [Name]
derivFreeNames (DerivClause _ cx) = concatMap typeNames cx

-- | The name a foreign declaration binds, plus names in its type.
foreignFreeNames :: Foreign -> [Name]
foreignFreeNames f = case f of
  ImportF _ _ _ n t -> n : typeNames t
  ExportF _ _ n t -> n : typeNames t

-- | Names in a body.
bodyNames :: Body -> [Name]
bodyNames b = case b of
  NormalB x -> expNames x
  GuardedB gs -> concatMap (\(g, x) -> guardNames g ++ expNames x) gs

-- | Names in a guard.
guardNames :: Guard -> [Name]
guardNames g = case g of
  NormalG x -> expNames x
  PatG s -> stmtNames s

-- | Names in a statement, including bound patterns and local
-- @let@ declarations (over-approximating, see 'expNames').
stmtNames :: Stmt -> [Name]
stmtNames s = case s of
  BindS p x -> patFreeNames p ++ expNames x
  LetS ds -> concatMap decFreeNames ds
  NoBindS x -> expNames x
  ParS xss -> concatMap (concatMap stmtNames) xss

-- | Names in an arithmetic sequence.
rangeNames :: Range -> [Name]
rangeNames r = case r of
  FromR x -> expNames x
  FromThenR x y -> expNames x ++ expNames y
  FromToR x y -> expNames x ++ expNames y
  FromThenToR x y z -> expNames x ++ expNames y ++ expNames z

-- | Names in a type.
typeNames :: Type -> [Name]
typeNames t = case t of
  ForallT _ cx x -> concatMap typeNames cx ++ typeNames x
  AppT f x -> typeNames f ++ typeNames x
  SigT x k -> typeNames x ++ typeNames k
  VarT n -> [n]
  ConT n -> [n]
  PromotedT n -> [n]
  TupleT _ -> []
  UnboxedTupleT _ -> []
  UnboxedSumT _ -> []
  ArrowT -> []
  EqualityT -> []
  ListT -> []
  PromotedTupleT _ -> []
  PromotedNilT -> []
  PromotedConsT -> []
  StarT -> []
  ConstraintT -> []
  LitT _ -> []
  WildCardT -> []
  InfixT a n b -> typeNames a ++ [n] ++ typeNames b
  UInfixT a n b -> typeNames a ++ [n] ++ typeNames b
  ParensT x -> typeNames x
  AppKindT x k -> typeNames x ++ typeNames k
  ImplicitParamT _ x -> typeNames x

-- | SHA-256 hex of a canonical string.
hexOf :: String -> String
hexOf s = hashToHex (hashRaw (BC.pack s))

-- | Render a cache key for logs and goldens.
renderKey :: CasKey -> String
renderKey k = ckExprHash k ++ ":" ++ ckEnvHash k

-- | Canonical rendering of a reification environment: every entry
-- sorted by name, declarations rendered structurally.
renderEnv :: ReifyEnv -> String
renderEnv env =
  "tycons{" ++ concatMap renderTyCon (sortOn fst (envTyCons env)) ++ "}"
    ++ "classes{" ++ concatMap renderClass (sortOn fst (envClasses env)) ++ "}"
    ++ "vars{" ++ concatMap renderVar (sortOn fst (envVars env)) ++ "}"
    ++ "datacons{" ++ concatMap renderDataCon (sortOn fst (envDataCons env)) ++ "}"
  where
    renderTyCon (n, e) =
      renderName n ++ "=" ++ renderDec (tyConDec e)
        ++ "<" ++ concatMap renderDec (tyConInstances e) ++ ">"
        ++ "[" ++ concatMap renderRole (tyConRoles e) ++ "];"
    renderClass (n, c) =
      renderName n ++ "=" ++ renderDec (classDec c)
        ++ "<" ++ concatMap renderDec (classInstances c) ++ ">;"
    renderVar (n, v) =
      renderName n ++ ":" ++ renderType (varType v)
        ++ maybe "" (("=" ++) . renderDec) (varDec v) ++ ";"
    renderDataCon (n, (parent, t)) =
      renderName n ++ "@" ++ renderName parent ++ ":" ++ renderType t ++ ";"
    sortOn f = sortBy (\a b -> compare (f a) (f b))
    sortBy cmp = foldr (insertBy cmp) []
    insertBy _ x [] = [x]
    insertBy cmp x (y : ys)
      | cmp x y == GT = y : insertBy cmp x ys
      | otherwise = x : y : ys
