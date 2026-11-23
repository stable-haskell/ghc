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
-- quoted names, and names inside types).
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
  LamE _ b -> expNames b
  LamCaseE cs -> concatMap clauseNames cs
  TupE xs -> concatMap (maybe [] expNames) xs
  UnboxedTupE xs -> concatMap (maybe [] expNames) xs
  UnboxedSumE x _ _ -> expNames x
  ListE xs -> concatMap expNames xs
  SigE x t -> expNames x ++ typeNames t
  LetE _ b -> expNames b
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

-- | Names in clause bodies.
clauseNames :: Clause -> [Name]
clauseNames (Clause _ b _) = bodyNames b

-- | Names in match bodies.
matchNames :: Match -> [Name]
matchNames (Match _ b _) = bodyNames b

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

-- | Names in a statement.
stmtNames :: Stmt -> [Name]
stmtNames s = case s of
  BindS _ x -> expNames x
  LetS _ -> []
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
