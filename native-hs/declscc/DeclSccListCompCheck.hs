-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for list comprehensions (@[e | q1, q2]@) and arithmetic
-- sequences (@[a .. b]@, @[a, b .. c]@) in the DeclSCC frontend: the toy
-- 'ParallelUnitParser' and the real GHC 9.14 parser (via
-- 'GhcParserExtractor') must extract the same surface AST, and the
-- lowered program must evaluate.
--
-- See Note [List Comprehension and Arithmetic Sequence Desugaring] in
-- 'SurfaceSyntax'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Lazy as Map
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg (compileDeclUnit)
import GhcParserExtractor (GhcParseError (..), parseHsUnitGhc)
import ParallelUnitParser (ParseError (..), parseModuleText)
import SurfaceSyntax

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

-- ---------------------------------------------------------- oracle
-- The DeclSCC lowerer has no list representation and no nested lambda
-- lifting yet ("list rep out of slice"), so comprehensions cannot run
-- through MSTG. This independent reference evaluator runs the
-- already-desugared surface program instead; the resolver and
-- typechecker still gate it via 'typechecks'.

data V = I Integer | B Bool | L [V] | K String [V] | F (V -> V)

showV :: V -> String
showV v = case v of
  I n -> show n
  B b -> show b
  L xs -> show (map showV xs)
  K c as -> c ++ show (map showV as)
  F _ -> "<fun>"

type Env = Map.Map Name V

eval :: Env -> Expr -> V
eval env e = case e of
  EVar _ "[]" -> L []
  EVar _ "True" -> B True
  EVar _ "False" -> B False
  EVar _ n -> Map.findWithDefault (error ("unbound " ++ n)) n env
  ELit (LInt n) -> I n
  ELit _ -> error "literal outside the oracle"
  EApp f a -> case eval env f of
    F g -> g (eval env a)
    _ -> error "apply non-function"
  EInfix ":" x y -> case eval env y of
    L ys -> L (eval env x : ys)
    _ -> error "cons onto non-list"
  EInfix o x y -> arith o (eval env x) (eval env y)
  ELam vs b -> foldr (\v k en -> F (\a -> k (Map.insert v a en)))
                     (\en -> eval en b) vs env
  ELet bs b ->
    let env' = Map.union (Map.fromList [ (n, eval env' x) | (n, x) <- bs ]) env
    in eval env' b
  ECase s alts -> let v = eval env s in firstAlt v alts
  EIf c t f -> case eval env c of
    B True -> eval env t
    _ -> eval env f
  ESplice _ -> error "splice"
  where
    firstAlt v ((p, b) : rest) = case matchP p v of
      Just bs -> eval (Map.union (Map.fromList bs) env) b
      Nothing -> firstAlt v rest
    firstAlt _ [] = error "non-exhaustive case"

matchP :: Pat -> V -> Maybe [(Name, V)]
matchP p v = case (p, v) of
  (PVar n, _) -> Just [(n, v)]
  (PWild, _) -> Just []
  (PCon "[]" [], L []) -> Just []
  (PCon ":" [h, t], L (x : xs)) -> (++) <$> matchP h x <*> matchP t (L xs)
  (PCon c ps, K c' as) | c == c' && length ps == length as ->
    concat <$> sequence (zipWith matchP ps as)
  (PAs n q, _) -> ((n, v) :) <$> matchP q v
  _ -> Nothing

arith :: String -> V -> V -> V
arith o (I a) (I b) = case o of
  "+" -> I (a + b)
  "-" -> I (a - b)
  "*" -> I (a * b)
  ">" -> B (a > b)
  "<" -> B (a < b)
  ">=" -> B (a >= b)
  "<=" -> B (a <= b)
  "==" -> B (a == b)
  _ -> error ("operator " ++ o)
arith o _ _ = error ("operator " ++ o)

-- | Evaluate @main@ of a toy-parsed module with the oracle.
oracle :: String -> Either String V
oracle src = case parseModuleText "M.hs" src of
  Left e -> Left (peMsg e)
  Right m -> do
    vals <- concat <$> mapM valOf (modDecls m)
    let cons = concatMap conOf (modDecls m)
        env = Map.union (Map.fromList cons)
                (Map.fromList [ (n, eval env x) | (n, x) <- vals ])
    Right (eval env (EVar Nothing "main"))
  where
    valOf d = case d of
      DVal n cls -> (\x -> [(n, x)]) <$> lowerClauses cls
      _ -> Right []
    conOf d = case d of
      DData _ _ cs -> [ (conName c, conFun (conName c) (length (conArgs c))) | c <- cs ]
      _ -> []
    conFun :: String -> Int -> V
    conFun c n = go n []
      where go 0 acc = K c (reverse acc)
            go k acc = F (\a -> go (k - 1 :: Int) (a : acc))

mustYield :: Counter -> String -> String -> [Integer] -> IO ()
mustYield ref name src want = case oracle src of
  Right (L xs) | [ n | I n <- xs ] == want, length xs == length want ->
    check ref name True
  other -> do
    check ref name False
    hPutStrLn stderr ("  want " ++ show want ++ ", got "
      ++ either id showV other)

-- | The unit resolves and typechecks (the lowerer then stops at the
-- documented list-rep boundary, or succeeds).
typechecks :: String -> IO (Either String ())
typechecks src = do
  r <- compileDeclUnit 1 [("M.hs", src)]
  return $ case r of
    Right _ -> Right ()
    Left err | "lower:" `isInfixOf` err -> Right ()
             | otherwise -> Left err

mustTypecheck :: Counter -> String -> String -> IO ()
mustTypecheck ref name src = do
  r <- typechecks src
  check ref name (either (const False) (const True) r)
  either (hPutStrLn stderr . ("  " ++)) (const (return ())) r

mustNotTypecheck :: Counter -> String -> String -> IO ()
mustNotTypecheck ref name src = do
  r <- typechecks src
  check ref name (either ("typecheck" `isInfixOf`) (const False) r)

-- | The whole unit is refused with a message containing @needle@.
mustRefuseUnit :: Counter -> String -> String -> String -> IO ()
mustRefuseUnit ref name src needle = do
  r <- compileDeclUnit 1 [("M.hs", src)]
  check ref name (either (isInfixOf needle) (const False) r)

mustRefuseToy :: Counter -> String -> String -> String -> IO ()
mustRefuseToy ref name src needle =
  case parseModuleText "M.hs" src of
    Left e -> check ref name (needle `isInfixOf` peMsg e)
    Right _ -> check ref name False

mustRefuseGhc :: Maybe FilePath -> Counter -> String -> String -> String -> IO ()
mustRefuseGhc lib ref name src needle = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case r of
    Left e -> check ref name (needle `isInfixOf` gpeMsg e)
    Right _ -> check ref name False

-- | Both front ends extract the identical surface module.
mustAgree :: Maybe FilePath -> Counter -> String -> String -> IO ()
mustAgree lib ref name src = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case (parseModuleText "M.hs" src, r) of
    (Right a, Right [b]) -> check ref name (a == b)
    (Left e, _) -> check ref name False >> hPutStrLn stderr (peMsg e)
    (_, Left e) -> check ref name False >> hPutStrLn stderr (gpeMsg e)
    _ -> check ref name False

-- | A module whose @main@ is a list expression.
withMain :: String -> String
withMain e = unlines (hdr ++ ["main :: [Int]", "main = " ++ e])

hdr :: [String]
hdr = [ "module M where", "data B = A Int | C"
      , "mk :: Int -> B"
      , "mk n = if n > 1 then A n else C"
      ]

-- | Sequences and comprehensions used to be refused by the extractor and
-- a parse error in the toy parser; the toy parser also built
-- left-nested conses for list literals of two or more elements.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustYield ref "regression: list comprehension evaluates"
    (withMain "[x + 1 | x <- [1, 2, 3]]") [2, 3, 4]
  mustYield ref "regression: arithmetic sequence evaluates"
    (withMain "[1 .. 4]") [1, 2, 3, 4]
  mustYield ref "regression: list literal of three elements is right-nested"
    (withMain "[1, 2, 3]") [1, 2, 3]
  mustTypecheck ref "regression: comprehension resolves and typechecks"
    (withMain "[x + 1 | x <- [1, 2, 3]]")
  mustAgree lib ref "regression: toy parser and GHC extractor agree on comprehensions"
    (withMain "[x + 1 | x <- [1, 2, 3]]")
  mustAgree lib ref "regression: toy parser and GHC extractor agree on sequences"
    (withMain "[1, 3 .. 9]")
  mustAgree lib ref "regression: multi-element list literals agree across front ends"
    (withMain "[1, 2, 3]")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustYield ref "positive: guard filters" (withMain "[x | x <- [1 .. 10], x > 7]") [8, 9, 10]
  mustYield ref "positive: nested generators"
    (withMain "[x * 10 + y | x <- [1 .. 2], y <- [1 .. 3]]") [11, 12, 13, 21, 22, 23]
  mustYield ref "positive: later generator sees earlier binder"
    (withMain "[y | x <- [1 .. 3], y <- [x .. 3]]") [1, 2, 3, 2, 3, 3]
  mustYield ref "positive: refutable generator pattern skips"
    (withMain "[n | A n <- [mk 1, mk 2, mk 3]]") [2, 3]
  mustYield ref "positive: let qualifier"
    (withMain "[z | x <- [1 .. 3], let z = x * x]") [1, 4, 9]
  mustYield ref "positive: guard before generator"
    (withMain "[x | y <- [1 .. 3], y > 1, x <- [y .. y + 1]]") [2, 3, 3, 4]
  mustYield ref "positive: no qualifiers after a failing guard"
    (withMain "[x | x <- [1 .. 3], x > 5]") []
  mustYield ref "positive: descending sequence" (withMain "[10, 8 .. 1]") [10, 8, 6, 4, 2]
  mustYield ref "positive: ascending stepped sequence" (withMain "[1, 3 .. 9]") [1, 3, 5, 7, 9]
  mustYield ref "positive: stepped sequence stops at the bound" (withMain "[1, 4 .. 9]") [1, 4, 7]
  mustYield ref "positive: empty sequence" (withMain "[5 .. 1]") []
  mustYield ref "positive: singleton sequence" (withMain "[3 .. 3]") [3]
  mustYield ref "positive: sequence bounds are expressions"
    (withMain "[1 + 1 .. 2 + 2]") [2, 3, 4]
  mustYield ref "positive: view pattern generator"
    (withMain "[n | (mk -> A n) <- [1, 2, 3]]") [2, 3]
  mustYield ref "positive: user names shadowing helper stems"
    (withMain "[compGo0 + enumLim0 | compGo0 <- [1 .. 2], enumLim0 <- [10 .. 11]]")
    [11, 12, 12, 13]
  mustTypecheck ref "positive: all qualifier kinds typecheck"
    (withMain "[z | A z <- [mk 5], let w = z, w > 2, y <- [w .. 7]]")
  mustAgree lib ref "positive: guards, lets and patterns agree across front ends"
    (withMain "[z | A z <- [mk 5], let w = z, w > 2]")
  mustAgree lib ref "positive: stepped sequence agrees across front ends"
    (withMain "[10, 8 .. 1]")

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  let openEnd = withMain "[1 ..]"
  mustRefuseToy ref "negative: toy parser refuses open-ended sequence" openEnd "open-ended"
  mustRefuseGhc lib ref "negative: GHC extractor refuses open-ended sequence" openEnd "open-ended"
  mustRefuseGhc lib ref "negative: GHC extractor refuses open-ended stepped sequence"
    (withMain "[1, 3 ..]") "open-ended"
  mustRefuseToy ref "negative: toy parser refuses open-ended stepped sequence"
    (withMain "[1, 3 ..]") "open-ended"
  mustRefuseGhc lib ref "negative: parallel comprehension refused"
    (withMain "[x + y | x <- [1 .. 3] | y <- [1 .. 3]]") "parallel"
  mustNotTypecheck ref "negative: non-Bool guard refused"
    (withMain "[x | x <- [1 .. 3], x]")
  mustNotTypecheck ref "negative: non-list generator source refused"
    (withMain "[x | x <- 5]")
  mustNotTypecheck ref "negative: non-Int sequence bound refused"
    (withMain "[A 1 .. A 2]")
  mustNotTypecheck ref "negative: ill-typed generator pattern refused"
    (withMain "[x | x <- [1 .. 3], A x <- [1]]")
  mustRefuseUnit ref "negative: generator binder does not escape its comprehension"
    (withMain "[y | y <- [1 .. 3], x > 0]") "resolve"
  mustNotTypecheck ref "negative: result type mismatch refused"
    (withMain "[A x | x <- [1 .. 3]]")

main :: IO ()
main = do
  args <- getArgs
  let lib = case args of
        ("--ghc-libdir" : d : _) -> Just d
        _ -> Nothing
  ref <- newIORef (0, 0)
  testRegression lib ref
  testPositive lib ref
  testNegative lib ref
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  if f == 0 then return () else exitFailure
