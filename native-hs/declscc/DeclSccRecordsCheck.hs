-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for record syntax in the DeclSCC frontend: record
-- declarations, construction, patterns and updates, including
-- 'NamedFieldPuns' and 'RecordWildCards', through both the toy
-- 'ParallelUnitParser' and the real GHC 9.14 parser (via
-- 'GhcParserExtractor'). Both front ends build markers from the
-- source-order bindings and 'SurfaceRecords.lowerRecords' rewrites
-- them to positional constructor forms; the lowered program must
-- evaluate.
--
-- The toy parser has no pattern lambdas, so a top-level record-pattern
-- lambda is evaluated through the GHC front end only ('mustEvalGhc');
-- every other leg runs on both front ends. (Applied lambdas and local
-- function bindings stay out of slice downstream: 'DeclSccToMstg'
-- refuses applied-lambda heads and nested lambdas with or without
-- records, so those shapes have in-slice replacements here.)
-- Lists of records cannot lower to MSTG ("list rep out of slice", the
-- same boundary as 'DeclSccListCompCheck'), so the comprehension leg
-- evaluates through the surface oracle below.
--
-- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Lazy as Map
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg
import GhcParserExtractor (GhcParseError (..), parseHsUnitGhc)
import ParallelUnitParser (ParseError (..), parseModuleText)
import SurfaceSyntax
import qualified MstgEval as Ev

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

evalSrc :: String -> IO (Either String Integer)
evalSrc src = do
  r <- compileDeclUnit 1 [("M.hs", src)]
  return $ case r of
    Left err -> Left ("compile: " ++ err)
    Right du -> case Ev.evalModule (duModule du) (globalIdentFor "main") [] of
      Left err -> Left (show err)
      Right (Ev.VInt n) -> Right n
      Right other -> Left ("non-integer " ++ show other)

mustEval :: Counter -> String -> String -> Integer -> IO ()
mustEval ref name src want = do
  r <- evalSrc src
  case r of
    Right n | n == want -> check ref name True
    other -> do
      check ref name False
      hPutStrLn stderr ("  want " ++ show want ++ ", got " ++ show other)

-- | Evaluate through the real GHC front end: parse with GHC 9.14,
-- lower, resolve, typecheck and run. Covers shapes the toy parser
-- cannot express (pattern lambdas, function bindings in @let@).
mustEvalGhc :: Maybe FilePath -> Counter -> String -> String -> Integer -> IO ()
mustEvalGhc lib ref name src want = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case r of
    Left e -> do
      check ref name False
      hPutStrLn stderr ("  GHC parse: " ++ gpeMsg e)
    Right mods -> case compileModules mods of
      Left err -> do
        check ref name False
        hPutStrLn stderr ("  compile: " ++ err)
      Right du -> case Ev.evalModule (duModule du) (globalIdentFor "main") [] of
        Left err -> do
          check ref name False
          hPutStrLn stderr ("  eval: " ++ show err)
        Right (Ev.VInt n) | n == want -> check ref name True
        Right other -> do
          check ref name False
          hPutStrLn stderr ("  want " ++ show want ++ ", got " ++ show other)

-- | The toy parser refuses the source with a message matching the test.
mustRefuseToy :: Counter -> String -> String -> String -> IO ()
mustRefuseToy ref name src needle =
  case parseModuleText "M.hs" src of
    Left e -> check ref name (needle `isInfixOf` peMsg e)
    Right _ -> check ref name False

-- | The real GHC front end refuses the source with a matching message.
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

withMain :: [String] -> String -> String
withMain decls e = unlines (decls ++ ["main :: Int", "main = " ++ e])

hdr :: [String]
hdr = ["module M where", "data P = P {x :: Int, y :: Int}"]

getyFn :: [String]
getyFn =
  [ "gety :: P -> Int"
  , "gety (P {x = _, y = v}) = v"
  ]

mkFn :: [String]
mkFn =
  [ "mk :: Int -> Int -> P"
  , "mk a b = P {y = b, x = a}"
  ]

getFn :: [String]
getFn =
  [ "getx :: P -> Int"
  , "getx (P {x = v}) = v"
  ]

-- | Construction and patterns lower to positional forms and evaluate;
-- both front ends extract the identical module.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: record construction evaluates"
    (withMain (hdr ++ mkFn ++ getFn) "getx (mk 1 2)") 1
  mustEval ref "regression: record pattern evaluates"
    (withMain (hdr ++ getFn) "getx (P {y = 9, x = 4})") 4
  mustEval ref "regression: record update evaluates"
    (withMain (hdr ++
      [ "getx :: P -> Int"
      , "getx (P {x = v}) = v"
      , "bump :: P -> P"
      , "bump p = p {x = 3}"
      ]) "getx (bump (P {x = 1, y = 2}))") 3
  mustAgree lib ref "regression: toy parser and GHC extractor agree on records"
    (withMain (hdr ++ mkFn ++ getFn) "getx (mk 1 2)")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: out-of-order fields reorder to declaration order"
    (withMain (hdr ++ mkFn ++ getyFn) "gety (P {y = 20, x = 10})") 20
  mustAgree lib ref "positive: reordered fields agree across front ends"
    (withMain (hdr ++ mkFn ++ getyFn) "gety (P {y = 20, x = 10})")
  mustEval ref "positive: record pun construction evaluates"
    (withMain (hdr ++
      [ "getx :: P -> Int"
      , "getx (P {x = v}) = v"
      , "mkp :: Int -> Int -> P"
      , "mkp x y = P {x, y}"
      ]) "getx (mkp 5 6)") 5
  mustEval ref "positive: record pun pattern evaluates"
    (withMain (hdr ++
      [ "gety :: P -> Int"
      , "gety (P {y}) = y"
      ]) "gety (P {x = 5, y = 6})") 6
  mustEval ref "positive: record wildcard construction fills from scope"
    (withMain (hdr ++
      [ "y :: Int"
      , "y = 7"
      , "mkw :: Int -> P"
      , "mkw x = P {x, ..}"
      , "gety :: P -> Int"
      , "gety (P {x = _, y = v}) = v"
      ]) "gety (mkw 1) + y") 14
  mustEval ref "positive: record wildcard pattern binds missing fields"
    (withMain (hdr ++
      [ "sump :: P -> Int"
      , "sump P {..} = x + y"
      ]) "sump (P {y = 4, x = 3})") 7
  mustAgree lib ref "positive: wildcards agree across front ends"
    (withMain (hdr ++
      [ "sump :: P -> Int"
      , "sump P {..} = x + y"
      ]) "sump (P {y = 4, x = 3})")
  mustEval ref "positive: record update keeps other fields"
    (withMain (hdr ++ getyFn ++
      [ "bump :: P -> P"
      , "bump p = p {x = 3}"
      ]) "gety (bump (P {x = 1, y = 2}))") 2
  mustEval ref "positive: updated right-hand side sees the outer scope"
    (withMain (hdr ++
      [ "x :: Int"
      , "x = 10"
      , "getx :: P -> Int"
      , "getx (P {x = v}) = v"
      , "bump2 :: P -> P"
      , "bump2 p = p {x = x + 1}"
      ]) "getx (bump2 (P {x = 1, y = 2}))") 11
  mustEval ref "positive: grouped record declaration fields evaluate"
    (withMain
      ["module M where"
      , "data Q = Q {u, v :: Int}"
      , "mkq :: Int -> Int -> Q"
      , "mkq a b = Q {v = b, u = a}"
      , "getu :: Q -> Int"
      , "getu (Q {u = w}) = w"
      ] "getu (mkq 8 9)") 8
  mustEval ref "positive: newtype record pattern evaluates"
    (withMain
      ["module M where"
      , "newtype N = N {unN :: Int}"
      , "getn :: N -> Int"
      , "getn (N {unN = w}) = w"
      ] "getn (N {unN = 5})") 5
  mustEvalGhc lib ref "positive: record pattern in a lambda evaluates"
    (withMain (hdr ++
      [ "app :: P -> Int"
      , "app = \\P {x = v} -> v + 1"
      ]) "app (P {x = 1, y = 2})") 2
  mustEval ref "positive: record pattern in a case alternative evaluates"
    (withMain (hdr ++ getFn ++
      [ "pick :: P -> Int"
      , "pick q = case q of P {y = v} -> v + 100; _ -> 0"
      ]) "pick (P {x = 1, y = 2})") 102
  mustYield ref "positive: record pattern in a list comprehension evaluates"
    (unlines (hdr ++
      [ "mk :: Int -> Int -> P"
      , "mk a b = P {y = b, x = a}"
      , "main :: [Int]"
      , "main = [v + 10 | P {x = v} <- [mk 1 0, mk 2 0]]"
      ])) [11, 12]
  mustAgree lib ref "positive: comprehension qualifier agrees across front ends"
    (unlines (hdr ++
      [ "mk :: Int -> Int -> P"
      , "mk a b = P {y = b, x = a}"
      , "main :: [Int]"
      , "main = [v + 10 | P {x = v} <- [mk 1 0, mk 2 0]]"
      ]))
  mustEval ref "positive: record construction in a let binding evaluates"
    (withMain (hdr ++ getFn ++
      [ "use :: P -> Int"
      , "use q = let r = P {y = 9, x = 1} in getx r + getx q"
      ]) "use (P {x = 1, y = 2})") 2
  mustEval ref "positive: record pattern in a local binding evaluates"
    (withMain (hdr ++
      [ "use :: P -> Int"
      , "use q = let r = q in case r of P {x = v} -> v + 1; _ -> 0"
      ]) "use (P {x = 1, y = 2})") 2
  mustAgree lib ref "positive: local record match agrees across front ends"
    (withMain (hdr ++
      [ "use :: P -> Int"
      , "use q = let r = q in case r of P {x = v} -> v + 1; _ -> 0"
      ]) "use (P {x = 1, y = 2})")

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  let badField = withMain (hdr ++
        [ "f :: P -> Int"
        , "f (P {z = v}) = v"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses an unknown record field"
    badField "unknown field"
  mustRefuseGhc lib ref "negative: GHC extractor refuses an unknown record field"
    badField "unknown field"
  let dupField = withMain (hdr ++
        [ "mk :: Int -> P"
        , "mk a = P {x = a, x = a}"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses a duplicate record field"
    dupField "duplicate field"
  mustRefuseGhc lib ref "negative: GHC extractor refuses a duplicate record field"
    dupField "duplicate field"
  let missingField = withMain (hdr ++
        [ "mk :: Int -> P"
        , "mk a = P {x = a}"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses a missing construction field"
    missingField "is missing"
  mustRefuseGhc lib ref "negative: GHC extractor refuses a missing construction field"
    missingField "is missing"
  let emptyUpd = withMain (hdr ++
        [ "bump :: P -> P"
        , "bump p = p {}"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses an empty record update"
    emptyUpd "empty record update"
  mustRefuseGhc lib ref "negative: GHC extractor refuses an empty record update"
    emptyUpd "empty record update"
  let wildUpd = withMain (hdr ++
        [ "bump :: P -> P"
        , "bump p = p {..}"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses `..` in a record update"
    wildUpd "not allowed in a record update"
  mustRefuseGhc lib ref "negative: GHC extractor refuses `..` in a record update"
    wildUpd "GHC.Parser.parseModule failed"
  let qualCon = withMain (hdr ++
        [ "mk :: Int -> Int -> P"
        , "mk a b = M.P {x = a, y = b}"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses a qualified record constructor"
    qualCon "qualified"
  mustRefuseGhc lib ref "negative: GHC extractor refuses a qualified record constructor"
    qualCon "qualified"
  let ambiguous = withMain
        [ "module M where"
        , "data S = S1 {a :: Int} | S2 {a :: Int, b :: Int}"
        , "bump :: S -> S"
        , "bump s = s {a = 1}"
        ] "0"
  mustRefuseToy ref "negative: toy parser refuses an ambiguous record update"
    ambiguous "ambiguous"
  mustRefuseGhc lib ref "negative: GHC extractor refuses an ambiguous record update"
    ambiguous "ambiguous"
  r <- evalSrc (withMain (hdr ++
    [ "getx :: P -> Int"
    , "getx (P {x = v}) = v"
    , "mk :: P -> Int"
    , "mk q = getx q"
    ]) "mk True")
  check ref "negative: ill-typed record program refused"
    (either ("typecheck" `isInfixOf`) (const False) r)

-- ---------------------------------------------------------- oracle
-- The DeclSCC lowerer has no list representation ("list rep out of
-- slice", the same boundary as 'DeclSccListCompCheck'), so the
-- comprehension leg cannot run through MSTG. This reference evaluator
-- runs the already-desugared surface program instead; both front ends
-- still gate it through agreement above.

data V = I Integer | L [V] | K String [V] | F (V -> V)

showV :: V -> String
showV v = case v of
  I n -> show n
  L xs -> show (map showV xs)
  K c as -> c ++ show (map showV as)
  F _ -> "<fun>"

type Env = Map.Map Name V

eval :: Env -> Expr -> V
eval env e = case e of
  EVar _ "[]" -> L []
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
    I n -> if n /= (0 :: Integer) then eval env t else eval env f
    _ -> error "non-integer condition"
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
  _ -> error ("operator " ++ o)
arith _ _ _ = error "non-integer operands"

mustYield :: Counter -> String -> String -> [Integer] -> IO ()
mustYield ref name src want =
  case parseModuleText "M.hs" src of
    Left e -> do
      check ref name False
      hPutStrLn stderr ("  parse: " ++ peMsg e)
    Right m -> case oracleMain m of
      Left err -> do
        check ref name False
        hPutStrLn stderr ("  oracle: " ++ err)
      Right got
        | got == want -> check ref name True
        | otherwise -> do
            check ref name False
            hPutStrLn stderr ("  want " ++ show want ++ ", got " ++ show got)

-- | Run @main@ of an already-desugared surface module through the
-- reference evaluator, expecting a list of integers.
oracleMain :: Module -> Either String [Integer]
oracleMain m = do
  vals <- concat <$> mapM valOf (modDecls m)
  let cons = concatMap conOf (modDecls m)
      env = Map.union (Map.fromList cons)
              (Map.fromList [ (n, eval env x) | (n, x) <- vals ])
  case eval env (EVar Nothing "main") of
    L xs -> mapM valInt xs
    other -> Left ("non-list main: " ++ showV other)
  where
    valInt (I n) = Right n
    valInt v = Left ("non-integer element: " ++ showV v)
    valOf d = case d of
      DVal n cls -> (\x -> [(n, x)]) <$> lowerClauses cls
      _ -> Right []
    conOf d = case d of
      DData _ _ cs ->
        [ (conName c, conFun (conName c) (length (conArgs c))) | c <- cs ]
      _ -> []
    conFun :: String -> Int -> V
    conFun c n = go n []
      where go 0 acc = K c (reverse acc)
            go k acc = F (\a -> go (k - 1 :: Int) (a : acc))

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
