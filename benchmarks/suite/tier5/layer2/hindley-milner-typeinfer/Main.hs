{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: hindley-milner-typeinfer (Layer 2).
-- A genuine let-polymorphic Hindley-Milner type inference engine over
-- deterministic seeded lambda-calculus/let/pair ASTs: every iteration
-- generates a fresh corpus of closed expressions (variables, lambdas,
-- applications, let bindings, pairs, projections, integer and boolean
-- operators, conditionals), runs Algorithm W with an occurs check and
-- explicit substitution composition, generalises let bindings to
-- principal type schemes, and folds a canonical (variable-normalised)
-- rendering of each principal type into one deterministic checksum.
-- Ill-typed terms fail closed per expression (their rendered source
-- folds in instead), so the checksum covers success and refusal paths.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark, showIntDec)
import Data.Bits (shiftR, xor)
import qualified Data.IntMap.Strict as IM
import Data.Word (Word64)
import Tier5Util (readInt)

data Expr
  = EVar !Int
  | EInt !Int
  | EBool !Bool
  | ELam !Expr
  | EApp !Expr !Expr
  | ELet !Expr !Expr
  | EPair !Expr !Expr
  | EFst !Expr
  | ESnd !Expr
  | EAdd !Expr !Expr
  | EEq !Expr !Expr
  | EIf !Expr !Expr !Expr

data Type
  = TVar !Int
  | TInt
  | TBool
  | TFun !Type !Type
  | TPair !Type !Type

data Scheme = Scheme ![Int] !Type

type Env = IM.IntMap Scheme
type Subst = IM.IntMap Type

-- | SplitMix64 finalizer: every output bit is an avalanche of every
-- input bit, so adjacent @(seed, tag, position)@ triples land on
-- effectively independent uniform draws. 'Word64' arithmetic wraps
-- mod 2^64 on every platform, so the corpus is bit-identical under
-- native GHC and the JVM backend.
splitmix :: Word64 -> Word64
splitmix z0 =
  let z1 = z0 + 0x9E3779B97F4A7C15
      z2 = (z1 `xor` (z1 `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z3 = (z2 `xor` (z2 `shiftR` 27)) * 0x94D049BB133111EB
  in z3 `xor` (z3 `shiftR` 31)

-- | Deterministic seeded draw for @(seed, tag, position)@. The seed
-- is clamped into a 31-bit state so every product below stays
-- well inside 'Word64'.
tagMix :: Int -> Int -> Int -> Word64
tagMix seed tag k =
  splitmix (fromIntegral (seed `mod` 2147483648) * 2654435761 + fromIntegral tag * 40503 + fromIntegral k * 65599 + 1)

-- | One deterministic closed expression. @depth@ is the number of
-- binders currently in scope (variables are absolute depth indices),
-- @fuel@ bounds the tree size. Generation only references live
-- binders, so every term is closed by construction.
genExpr :: Int -> Int -> Int -> Int -> Expr
genExpr seed tag depth fuel
  | fuel <= 0 = genLeaf seed tag depth
  | otherwise =
      let h = tagMix seed tag 0
          c = fromIntegral (h `mod` 12) :: Int
      in if c == 0
         then ELam (genExpr seed (tag * 13 + 3) (depth + 1) (fuel - 1))
         else if c == 1 || c == 9
         then EApp (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                   (genExpr seed (tag * 13 + 2) depth (fuel - 1))
         else if c == 2 || c == 10
         then ELet (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                   (genExpr seed (tag * 13 + 4) (depth + 1) (fuel - 1))
         else if c == 3 || c == 11
         then EPair (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                    (genExpr seed (tag * 13 + 2) depth (fuel - 1))
         else if c == 4
         then EFst (genExpr seed (tag * 13 + 1) depth (fuel - 1))
         else if c == 5
         then ESnd (genExpr seed (tag * 13 + 1) depth (fuel - 1))
         else if c == 6
         then EAdd (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                   (genExpr seed (tag * 13 + 2) depth (fuel - 1))
         else if c == 7
         then EEq (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                  (genExpr seed (tag * 13 + 2) depth (fuel - 1))
         else EIf (genExpr seed (tag * 13 + 1) depth (fuel - 1))
                  (genExpr seed (tag * 13 + 2) depth (fuel - 1))
                  (genExpr seed (tag * 13 + 5) depth (fuel - 1))

-- | Deterministic leaf: a live variable two thirds of the time (when
-- binders are in scope), otherwise a small integer or boolean literal.
genLeaf :: Int -> Int -> Int -> Expr
genLeaf seed tag depth =
  let h = tagMix seed tag 101
  in if depth > 0 && h `mod` 3 /= 0
     then EVar (fromIntegral ((h `div` 3) `mod` fromIntegral depth))
     else if h `mod` 2 == 0
          then EInt (fromIntegral ((h `div` 7) `mod` 1000))
          else EBool ((h `div` 5) `mod` 2 == 0)

-- | Apply a substitution to a type.
applyT :: Subst -> Type -> Type
applyT _ TInt = TInt
applyT _ TBool = TBool
applyT s (TVar v) =
  case IM.lookup v s of
    Nothing -> TVar v
    Just t -> t
applyT s (TFun a b) = TFun (applyT s a) (applyT s b)
applyT s (TPair a b) = TPair (applyT s a) (applyT s b)

-- | Free type variables of a type, as a key-ordered set.
ftvType :: Type -> IM.IntMap ()
ftvType TInt = IM.empty
ftvType TBool = IM.empty
ftvType (TVar v) = IM.singleton v ()
ftvType (TFun a b) = IM.union (ftvType a) (ftvType b)
ftvType (TPair a b) = IM.union (ftvType a) (ftvType b)

-- | Occurs check: a variable must not appear inside its own image.
occursIn :: Int -> Type -> Bool
occursIn _ TInt = False
occursIn _ TBool = False
occursIn v (TVar u) = v == u
occursIn v (TFun a b) = occursIn v a || occursIn v b
occursIn v (TPair a b) = occursIn v a || occursIn v b

-- | Bind one variable, failing closed on occurs-check violations.
bindVar :: Int -> Type -> Maybe Subst
bindVar v t =
  case t of
    TVar u -> if u == v then Just IM.empty else Just (IM.singleton v t)
    _ -> if occursIn v t then Nothing else Just (IM.singleton v t)

-- | Substitution composition: @composeSubst s1 s2@ applies @s2@ first.
composeSubst :: Subst -> Subst -> Subst
composeSubst s1 s2 = IM.map (applyT s1) s2 `IM.union` s1

-- | First-order unification with the occurs check.
unify :: Type -> Type -> Maybe Subst
unify TInt TInt = Just IM.empty
unify TBool TBool = Just IM.empty
unify (TVar v) t = bindVar v t
unify t (TVar v) = bindVar v t
unify (TFun a1 b1) (TFun a2 b2) = unifyPair a1 b1 a2 b2
unify (TPair a1 b1) (TPair a2 b2) = unifyPair a1 b1 a2 b2
unify _ _ = Nothing

unifyPair :: Type -> Type -> Type -> Type -> Maybe Subst
unifyPair a1 b1 a2 b2 =
  case unify a1 a2 of
    Nothing -> Nothing
    Just s1 ->
      case unify (applyT s1 b1) (applyT s1 b2) of
        Nothing -> Nothing
        Just s2 -> Just (composeSubst s2 s1)

-- | Apply a substitution under binders, deleting quantified
-- variables first so generalisation stays capture-avoiding.
applyScheme :: Subst -> Scheme -> Scheme
applyScheme s (Scheme qs t) = Scheme qs (applyT (foldr IM.delete s qs) t)

applyEnv :: Subst -> Env -> Env
applyEnv s env = IM.map (applyScheme s) env

-- | Free variables of an environment, minus each scheme's binders.
ftvEnv :: Env -> IM.IntMap ()
ftvEnv env = IM.foldl' unionFv IM.empty env
  where
    unionFv :: IM.IntMap () -> Scheme -> IM.IntMap ()
    unionFv acc (Scheme qs t) = IM.union acc (foldr IM.delete (ftvType t) qs)

-- | Generalise the variables free in a type but not in the context.
generalize :: Env -> Type -> Scheme
generalize env t =
  let envFv = ftvEnv env
      qs = [v | v <- IM.keys (ftvType t), not (IM.member v envFv)]
  in Scheme qs t

-- | Instantiate a scheme with globally fresh variables, returning
-- the extended next-variable counter.
instantiate :: Int -> [Int] -> Type -> (Type, Int)
instantiate n qs t =
  (applyT (IM.fromList (zip qs (map TVar [n ..]))) t, n + length qs)

-- | Algorithm W: @infer depth env next expr@ threads the binding
-- depth, the type environment, and the global fresh-variable counter.
-- Returns the composed substitution, the principal type, and the
-- extended counter, or 'Nothing' for ill-typed terms.
infer :: Int -> Env -> Int -> Expr -> Maybe (Subst, Type, Int)
infer depth env n expr =
  case expr of
    EVar v ->
      case IM.lookup v env of
        Nothing -> Nothing
        Just (Scheme qs t) ->
          let (tInst, nNext) = instantiate n qs t
          in Just (IM.empty, tInst, nNext)
    EInt _ -> Just (IM.empty, TInt, n)
    EBool _ -> Just (IM.empty, TBool, n)
    ELam body ->
      let varT = TVar n
          envBody = IM.insert depth (Scheme [] varT) env
      in case infer (depth + 1) envBody (n + 1) body of
           Nothing -> Nothing
           Just (s1, t1, n1) -> Just (s1, TFun (applyT s1 varT) t1, n1)
    EApp fun arg ->
      case infer depth env n fun of
        Nothing -> Nothing
        Just (s1, funT, n1) ->
          case infer depth (applyEnv s1 env) n1 arg of
            Nothing -> Nothing
            Just (s2, argT, n2) ->
              let resT = TVar n2
              in case unify (applyT s2 funT) (TFun argT resT) of
                   Nothing -> Nothing
                   Just s3 ->
                     Just (composeSubst s3 (composeSubst s2 s1), applyT s3 resT, n2 + 1)
    ELet def body ->
      case infer depth env n def of
        Nothing -> Nothing
        Just (s1, defT, n1) ->
          let env1 = applyEnv s1 env
              scheme = generalize env1 defT
              envBody = IM.insert depth scheme env1
          in case infer (depth + 1) envBody n1 body of
               Nothing -> Nothing
               Just (s2, t2, n2) -> Just (composeSubst s2 s1, t2, n2)
    EPair a b ->
      case infer depth env n a of
        Nothing -> Nothing
        Just (s1, t1, n1) ->
          case infer depth (applyEnv s1 env) n1 b of
            Nothing -> Nothing
            Just (s2, t2, n2) ->
              Just (composeSubst s2 s1, TPair (applyT s2 t1) t2, n2)
    EFst p ->
      case infer depth env n p of
        Nothing -> Nothing
        Just (s1, t1, n1) ->
          let r1 = TVar n1
              r2 = TVar (n1 + 1)
          in case unify t1 (TPair r1 r2) of
               Nothing -> Nothing
               Just s2 -> Just (composeSubst s2 s1, applyT s2 r1, n1 + 2)
    ESnd p ->
      case infer depth env n p of
        Nothing -> Nothing
        Just (s1, t1, n1) ->
          let r1 = TVar n1
              r2 = TVar (n1 + 1)
          in case unify t1 (TPair r1 r2) of
               Nothing -> Nothing
               Just s2 -> Just (composeSubst s2 s1, applyT s2 r2, n1 + 2)
    EAdd a b -> inferArith depth env n a b TInt
    EEq a b -> inferArith depth env n a b TBool
    EIf c t e ->
      case infer depth env n c of
        Nothing -> Nothing
        Just (s1, t1, n1) ->
          case unify t1 TBool of
            Nothing -> Nothing
            Just s2 ->
              let env2 = applyEnv (composeSubst s2 s1) env
              in case infer depth env2 n1 t of
                   Nothing -> Nothing
                   Just (s3, t3, n2) ->
                     case infer depth (applyEnv s3 env2) n2 e of
                       Nothing -> Nothing
                       Just (s4, t4, n3) ->
                         case unify (applyT s4 t3) t4 of
                           Nothing -> Nothing
                           Just s5 ->
                             let total = composeSubst s5 (composeSubst s4 (composeSubst s3 (composeSubst s2 s1)))
                             in Just (total, applyT s5 t4, n3)

-- | Integer-operand helper: both sides must unify with 'TInt' and the
-- result is the given closed type.
inferArith :: Int -> Env -> Int -> Expr -> Expr -> Type -> Maybe (Subst, Type, Int)
inferArith depth env n a b resT =
  case infer depth env n a of
    Nothing -> Nothing
    Just (s1, t1, n1) ->
      case infer depth (applyEnv s1 env) n1 b of
        Nothing -> Nothing
        Just (s2, t2, n2) ->
          case unify (applyT s2 t1) TInt of
            Nothing -> Nothing
            Just s3 ->
              let s32 = composeSubst s3 s2
              in case unify (applyT s32 t2) TInt of
                   Nothing -> Nothing
                   Just s4 -> Just (composeSubst s4 (composeSubst s3 (composeSubst s2 s1)), resT, n2)

-- | Canonical type rendering: free variables are renamed in order of
-- first occurrence, so alpha-equivalent types hash identically.
canonType :: Type -> String
canonType t = renderCanon (IM.fromList (zip (IM.keys (ftvType t)) [0 ..])) t

renderCanon :: IM.IntMap Int -> Type -> String
renderCanon _ TInt = "Int"
renderCanon _ TBool = "Bool"
renderCanon m (TVar v) =
  case IM.lookup v m of
    Nothing -> "z"
    Just i -> 't' : showIntDec i
renderCanon m (TFun a b) =
  "(" ++ renderCanon m a ++ "->" ++ renderCanon m b ++ ")"
renderCanon m (TPair a b) =
  "(" ++ renderCanon m a ++ "*" ++ renderCanon m b ++ ")"

-- | Source rendering for ill-typed terms (folds the refusal path
-- into the checksum instead of dropping it).
renderExpr :: Expr -> String
renderExpr (EVar v) = 'v' : showIntDec v
renderExpr (EInt k) = 'i' : showIntDec k
renderExpr (EBool b) = if b then "true" else "false"
renderExpr (ELam body) = "(\\ " ++ renderExpr body ++ ")"
renderExpr (EApp f x) = "(app " ++ renderExpr f ++ " " ++ renderExpr x ++ ")"
renderExpr (ELet d b) = "(let " ++ renderExpr d ++ " " ++ renderExpr b ++ ")"
renderExpr (EPair a b) = "(pair " ++ renderExpr a ++ " " ++ renderExpr b ++ ")"
renderExpr (EFst p) = "(fst " ++ renderExpr p ++ ")"
renderExpr (ESnd p) = "(snd " ++ renderExpr p ++ ")"
renderExpr (EAdd a b) = "(+ " ++ renderExpr a ++ " " ++ renderExpr b ++ ")"
renderExpr (EEq a b) = "(= " ++ renderExpr a ++ " " ++ renderExpr b ++ ")"
renderExpr (EIf c t e) =
  "(if " ++ renderExpr c ++ " " ++ renderExpr t ++ " " ++ renderExpr e ++ ")"

hashStr :: String -> Word64
hashStr s = foldStr 0 s
  where
    foldStr :: Word64 -> String -> Word64
    foldStr c [] = c
    foldStr c (ch : rest) = foldStr (mix c (fromEnum ch)) rest

-- | One corpus element's checksum word: the canonical principal type
-- on success, the rendered source on refusal.
exprScore :: Int -> Int -> Int -> Word64
exprScore seed ix maxDepth =
  let e = genExpr seed ix 0 maxDepth
  in case infer 0 IM.empty 0 e of
       Just (_, t, n) ->
         mix (mix 1 (fromIntegral (hashStr (canonType t) `mod` 2147483647))) n
       Nothing ->
         mix (mix 0 (fromIntegral (hashStr (renderExpr e) `mod` 2147483647))) ix

kernel :: Int -> Int -> String -> Int -> Int
kernel nExprs maxDepth variant seed
  | nExprs < 4 = error "hindley-milner-typeinfer: exprs must be >= 4"
  | nExprs > 2000 = error "hindley-milner-typeinfer: exprs must be <= 2000"
  | maxDepth < 2 = error "hindley-milner-typeinfer: depth must be >= 2"
  | maxDepth > 12 = error "hindley-milner-typeinfer: depth must be <= 12"
  | variant /= "default" = error ("hindley-milner-typeinfer: unknown variant: " ++ variant)
  | otherwise =
      let total = foldExprs 0 0
          foldExprs :: Word64 -> Int -> Word64
          foldExprs acc ix
            | ix >= nExprs = acc
            | otherwise = foldExprs (mix acc (fromIntegral (exprScore seed ix maxDepth))) (ix + 1)
      in fromIntegral (maskResult total)

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nExprs = getParam params "exprs" 400 40
      maxDepth = getParam params "depth" 8 5
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "default"
      !_ = (nExprs, maxDepth, variant)
  pure (\seed -> pure $! kernel nExprs maxDepth variant seed)

main :: IO ()
main = runBenchmark "hindley-milner-typeinfer" prepare
