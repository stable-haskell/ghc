-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Miniature Wave-2 checking core for @ghcd --mcp@.
--
-- A tiny total expression language over 'Int' stands in for Core
-- 'DeclSCC's: signatures ('Type'), bodies ('Expr' in s-expression
-- syntax), a bidirectional checker ('checkExpr'), a step-counting
-- evaluator ('evalDecl'), and transitive content fingerprints
-- ('fingerprintDecls', the @H_sig@ / @H_sem@ firewall of PRD §3.2).
--
-- The JSON-RPC envelope, epoch DAG, and transport layers are production
-- code; this core is a faithful miniature of cone checking (exact
-- verdicts, exact expected/actual types, deterministic shrinking) that
-- lets the six MCP tools run end to end in memory.
module GhcdMcpCore
  ( Type (..)
  , parseSig
  , canonSig
  , sigTypeVars
  , Expr (..)
  , parseExpr
  , canonExpr
  , exprSize
  , exprHoles
  , substHole
  , freeFunRefs
  , TypeError (..)
  , checkExpr
  , checkDecl
  , EvalAbort (..)
  , evalDecl
  , evalSteps
  , fingerprintDecls
  , hsigOf
  , genInputs
  , shrinkInput
  , fixityTable
  , sigVarSpan
    -- * W185 fail-closed tool-parameter shapes
  , maxToolTextBytes
  , maxExprDepth
  , checkToolText
  , checkMethodText
  , checkSliceDepth
  , checkEquivCount
  ) where

import Data.Char (isAlpha, isAlphaNum, isControl, isDigit, isSpace)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import GhcdMcpEpoch (utf8ByteLength)
import GhcdMcpTypes

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'sigTypeVars' deduplicates with 'ordNub': one 'Set'-backed pass
-- (@O(n log n)@, order-preserving) instead of @nub@'s @O(n^2)@
-- pairwise scan, with identical output. See Note [B3 GHCD LSP MCP
-- Perf] in 'GhcdDapEngine'.
--
-- | Insertion-order duplicate removal via a 'Set' worklist:
-- @O(n log n)@, total. See Note [B3 GHCD LSP MCP Perf].
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

data Type = TInt | TVar String | TFun Type Type
  deriving (Eq, Show)

-- | Parse a signature: right-associative chains of "->" over "Int" and
-- bare type variables. Total: unparseable atoms become 'TVar's.
parseSig :: String -> Type
parseSig s = buildSig (splitArrow (tokenizeSig s))
  where
    buildSig [] = TVar "?"
    buildSig [t] = t
    buildSig (t : ts) = TFun t (buildSig ts)

tokenizeSig :: String -> [String]
tokenizeSig = words . replaceArrow
  where
    replaceArrow [] = []
    replaceArrow ('-' : '>' : rest) = ' ' : ' ' : replaceArrow rest
    replaceArrow (c : rest) = c : replaceArrow rest

splitArrow :: [String] -> [Type]
splitArrow toks = map atomOf (filter (/= "->") toks)
  where
    atomOf "Int" = TInt
    atomOf "" = TVar "?"
    atomOf x = TVar x

canonSig :: Type -> String
canonSig TInt = "Int"
canonSig (TVar v) = v
canonSig (TFun a b) = canonSigParen a ++ " -> " ++ canonSig b
  where
    canonSigParen t@(TFun _ _) = "(" ++ canonSig t ++ ")"
    canonSigParen t = canonSig t

sigTypeVars :: Type -> [String]
sigTypeVars = ordNub . go
  where
    go TInt = []
    go (TVar v) = [v]
    go (TFun a b) = go a ++ go b

-- ---------------------------------------------------------------------------
-- Expressions (s-expression syntax)
-- ---------------------------------------------------------------------------

data Expr
  = Lit !Integer
  | Var !String
  | Hole !(Maybe String)
  | Add !Expr !Expr
  | Sub !Expr !Expr
  | Mul !Expr !Expr
  | Neg !Expr
  | EqE !Expr !Expr
  | If0 !Expr !Expr !Expr
  | Lam !String !Expr
  | App !String ![Expr]
  deriving (Eq, Show)

canonExpr :: Expr -> String
canonExpr e = case e of
  Lit n -> show n
  Var x -> x
  Hole Nothing -> "_"
  Hole (Just h) -> "?" ++ h
  Add a b -> "(+ " ++ canonExpr a ++ " " ++ canonExpr b ++ ")"
  Sub a b -> "(- " ++ canonExpr a ++ " " ++ canonExpr b ++ ")"
  Mul a b -> "(* " ++ canonExpr a ++ " " ++ canonExpr b ++ ")"
  Neg a -> "(neg " ++ canonExpr a ++ ")"
  EqE a b -> "(== " ++ canonExpr a ++ " " ++ canonExpr b ++ ")"
  If0 c t f -> "(if0 " ++ canonExpr c ++ " " ++ canonExpr t ++ " " ++ canonExpr f ++ ")"
  Lam x b -> "(lam " ++ x ++ " " ++ canonExpr b ++ ")"
  App f as -> "(" ++ f ++ concatMap ((" " ++) . canonExpr) as ++ ")"

exprSize :: Expr -> Int
exprSize e = case e of
  Lit _n -> 1
  Var _x -> 1
  Hole _h -> 1
  Add a b -> 1 + exprSize a + exprSize b
  Sub a b -> 1 + exprSize a + exprSize b
  Mul a b -> 1 + exprSize a + exprSize b
  Neg a -> 1 + exprSize a
  EqE a b -> 1 + exprSize a + exprSize b
  If0 c t f -> 1 + exprSize c + exprSize t + exprSize f
  Lam _ b -> 1 + exprSize b
  App _ as -> 1 + sum (map exprSize as)

-- | Holes in left-to-right traversal order with their 0-based index.
exprHoles :: Expr -> [(Int, Maybe String)]
exprHoles = snd . go 0
  where
    go n e = case e of
      Hole mh -> (n + 1, [(n, mh)])
      Lit _n -> (n, [])
      Var _x -> (n, [])
      Add a b -> seq2 n a b
      Sub a b -> seq2 n a b
      Mul a b -> seq2 n a b
      Neg a -> go n a
      EqE a b -> seq2 n a b
      If0 c t f ->
        let (n1, h1) = go n c
            (n2, h2) = go n1 t
            (n3, h3) = go n2 f
        in (n3, h1 ++ h2 ++ h3)
      Lam _ b -> go n b
      App _ as -> goHoles n [] as
    goHoles m hs [] = (m, hs)
    goHoles m hs (a : rest) =
      let (m2, h2) = go m a
          hs' = hs ++ h2
      in hs' `seq` m2 `seq` goHoles m2 hs' rest
    seq2 n a b =
      let (n1, h1) = go n a
          (n2, h2) = go n1 b
      in (n2, h1 ++ h2)

-- | Substitute the hole with traversal index @k@.
substHole :: Expr -> Int -> Expr -> Expr
substHole e k sub = snd (go 0 e)
  where
    go n x = case x of
      Hole _h | n == k -> (n + 1, sub)
      Hole _h -> (n + 1, x)
      Lit _n -> (n, x)
      Var _x -> (n, x)
      Add a b -> pair n a b Add
      Sub a b -> pair n a b Sub
      Mul a b -> pair n a b Mul
      Neg a -> let (n1, a1) = go n a in (n1, Neg a1)
      EqE a b -> pair n a b EqE
      If0 c t f ->
        let (n1, c1) = go n c
            (n2, t1) = go n1 t
            (n3, f1) = go n2 f
        in (n3, If0 c1 t1 f1)
      Lam v b -> let (n1, b1) = go n b in (n1, Lam v b1)
      App f as ->
        let (n1, as1) = goArgs n [] as
        in (n1, App f as1)
    goArgs m acc [] = (m, acc)
    goArgs m acc (a : rest) =
      let (m2, a2) = go m a
          acc' = acc ++ [a2]
      in acc' `seq` m2 `seq` goArgs m2 acc' rest
    pair n a b con =
      let (n1, a1) = go n a
          (n2, b1) = go n1 b
      in (n2, con a1 b1)

-- | Top-level function references (transitive-hash callees).
freeFunRefs :: Expr -> [String]
freeFunRefs e = case e of
  App f as -> f : concatMap freeFunRefs as
  Add a b -> freeFunRefs a ++ freeFunRefs b
  Sub a b -> freeFunRefs a ++ freeFunRefs b
  Mul a b -> freeFunRefs a ++ freeFunRefs b
  Neg a -> freeFunRefs a
  EqE a b -> freeFunRefs a ++ freeFunRefs b
  If0 c t f -> freeFunRefs c ++ freeFunRefs t ++ freeFunRefs f
  Lam _v b -> freeFunRefs b
  Lit _n -> []
  Var _x -> []
  Hole _h -> []

-- | Tokenize s-expressions.
tokenize :: String -> [String]
tokenize = go . dropWhile isSpace
  where
    go [] = []
    go ('(' : rest) = "(" : go (dropWhile isSpace rest)
    go (')' : rest) = ")" : go (dropWhile isSpace rest)
    go s =
      let (tok, rest) = span (\c -> not (isSpace c) && c /= '(' && c /= ')') s
      in tok : go (dropWhile isSpace rest)

-- | Largest accepted parenthesis nesting in one expression:
-- deeper inputs refuse before the recursive-descent parser runs,
-- so a flat @(((...)))@ probe cannot grow the stack without
-- bound. See Note [W185 fail-closed tool parameters].
maxExprDepth :: Int
maxExprDepth = 256

-- | Largest accepted integer-literal digit count (sign excluded):
-- longer digit runs refuse before 'reads' builds an unbounded
-- 'Integer' from a frame-sized digit flood (W295-g02). Nineteen
-- digits covers the full signed64 literal range.
maxLitDigits :: Int
maxLitDigits = 19

-- | Deepest @(@ nesting over a token stream (a @)@ at depth 0
-- stays at 0, so unbalanced closers keep their parse refusal).
maxNesting :: [String] -> Int
maxNesting = go 0 0
  where
    go _depth best [] = best
    go depth best ("(" : rest) = go (depth + 1) (max best (depth + 1)) rest
    go depth best (")" : rest) = go (max 0 (depth - 1)) best rest
    go depth best (_tok : rest) = go depth best rest

-- | Total expression parser; 'Left' names the first offending token.
-- Nesting beyond 'maxExprDepth' refuses fail-closed first. See
-- Note [W185 fail-closed tool parameters].
parseExpr :: String -> Either String Expr
parseExpr s = case tokenize s of
  [] -> Left "empty expression"
  toks
    | maxNesting toks > maxExprDepth ->
        Left ("expression too deep (max " ++ show maxExprDepth ++ ")")
    | otherwise -> case parseOne toks of
        Just (e, []) -> Right e
        Just (_, extra) -> Left ("trailing tokens: " ++ unwords (take 3 extra))
        Nothing -> Left ("cannot parse: " ++ take 40 s)

parseOne :: [String] -> Maybe (Expr, [String])
parseOne [] = Nothing
parseOne ("(" : rest) = parseList rest
parseOne (")" : _) = Nothing
parseOne (tok : rest)
  | tok == "_" = Just (Hole Nothing, rest)
  | otherwise = case tok of
      ('?' : name) -> Just (Hole (Just name), rest)
      _ | all isNumChar tok && any isDigit tok
          && length (filter isDigit tok) <= maxLitDigits -> case reads tok of
              ([(n, "")]) -> Just (Lit n, rest)
              _rest -> Nothing
        | isIdent tok -> Just (Var tok, rest)
        | otherwise -> Nothing
  where
    isNumChar c = isDigit c || c == '-'

isIdent :: String -> Bool
isIdent [] = False
isIdent (c : cs) = (isAlpha c || c == '_') && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs

parseList :: [String] -> Maybe (Expr, [String])
parseList [] = Nothing
parseList (")" : _) = Nothing
parseList (op : rest)
  | op `elem` ["+", "-", "*", "neg", "==", "if0", "lam"] = parseSpecial op rest
  | isIdent op || op == "(" = case parseInfix (op : rest) of
      Just r -> Just r
      Nothing -> case (op : rest) of
        (f : args) | isIdent f -> parseApp f args
        _other -> Nothing
  | otherwise = Nothing

-- | Infix sugar for rendered expressions: @(x + 1)@ parses exactly
-- like @(+ x 1)@. Only the exact @(operand OP operand)@ shape
-- applies, and infix-operator tokens never parse as operands, so
-- inputs that parse as prefix applications are unaffected.
parseInfix :: [String] -> Maybe (Expr, [String])
parseInfix toks = do
  (l, r1) <- parseOne toks
  case r1 of
    (op : r2) -> do
      con <- case op of
        "+" -> Just Add
        "-" -> Just Sub
        "*" -> Just Mul
        "==" -> Just EqE
        _other -> Nothing
      (r, r3) <- parseOne r2
      case r3 of
        (")" : r4) -> Just (con l r, r4)
        _close -> Nothing
    _nonInfix -> Nothing

parseSpecial :: String -> [String] -> Maybe (Expr, [String])
parseSpecial op toks = do
  (a, r1) <- parseOne toks
  case op of
    "neg" -> close1 (Neg a) r1
    "lam" -> case a of
      Var x -> do
        (b, r2) <- parseOne r1
        close1 (Lam x b) r2
      _nonVar -> Nothing
    "+" -> parseArith Add a r1
    "-" -> parseArith Sub a r1
    "*" -> parseArith Mul a r1
    "==" -> parseArith EqE a r1
    "if0" -> do
      (b, r2) <- parseOne r1
      (c, r3) <- parseOne r2
      close1 (If0 a b c) r3
    _op -> Nothing
  where
    parseArith con x r = do
      (b, r2) <- parseOne r
      close1 (con x b) r2
    close1 e (")" : r) = Just (e, r)
    close1 _e _toks = Nothing

parseApp :: String -> [String] -> Maybe (Expr, [String])
parseApp f = go []
  where
    go acc (")" : r)
      | null acc = Nothing
      | otherwise = Just (App f (reverse acc), r)
    go acc toks = do
      (a, r1) <- parseOne toks
      go (a : acc) r1

-- ---------------------------------------------------------------------------
-- Bidirectional checker
-- ---------------------------------------------------------------------------

-- | A check failure with canonical expected/actual renders.
data TypeError = TypeError
  { teExpected :: !String
  , teActual :: !String
  , teNote :: !String
  } deriving (Eq, Show)

type TyEnv = Map String Type

checkExpr :: TyEnv -> Expr -> Type -> Either TypeError ()
checkExpr env e want = case e of
  Hole _h -> Right ()
  Lit _n -> need want "Int" TInt
  Var x -> case Map.lookup x env of
    Just t | t == want -> Right ()
    Just t -> Left (TypeError (canonSig want) (canonSig t) ("variable " ++ x))
    Nothing -> Left (TypeError (canonSig want) "?" ("unbound variable " ++ x))
  Add a b -> checkArith a b
  Sub a b -> checkArith a b
  Mul a b -> checkArith a b
  Neg a -> do
    need want "Int" TInt
    checkExpr env a TInt
  EqE a b -> do
    need want "Int" TInt
    checkExpr env a TInt
    checkExpr env b TInt
  If0 c t f -> do
    checkExpr env c TInt
    checkExpr env t want
    checkExpr env f want
  Lam x b -> case want of
    TFun dom rng -> checkExpr (Map.insert x dom env) b rng
    TInt -> Left (TypeError (canonSig want) "(function)" "lambda against non-function type")
    TVar _v -> Left (TypeError (canonSig want) "(function)" "lambda against non-function type")
  App f as -> case Map.lookup f env of
    Nothing -> Left (TypeError (canonSig want) "?" ("unbound function " ++ f))
    Just ft -> do
      rest <- applyFun ft (length as) f
      mapM_ (\(a, t) -> checkExpr env a t) (zip as (take (length as) (argTypes ft)))
      need want (canonSig rest) rest
  where
    need w expStr t
      | w == t = Right ()
      | otherwise = Left (TypeError expStr (canonSig w) "type mismatch")
    checkArith a b = do
      need want "Int" TInt
      checkExpr env a TInt
      checkExpr env b TInt
    applyFun _ n _ | n < 0 = Left (TypeError (canonSig want) "?" "negative arity")
    applyFun t 0 _ = Right t
    applyFun (TFun _ r) n f = applyFun r (n - 1) f
    applyFun t _ f = Left (TypeError "(function)" (canonSig t) ("too many arguments to " ++ f))
    argTypes (TFun a r) = a : argTypes r
    argTypes _ = []

-- | Check a whole declaration body against its signature with the given
-- parameters in scope.
checkDecl :: TyEnv -> [String] -> Expr -> Type -> Either TypeError ()
checkDecl topEnv params body sig =
  let (argTs, resT) = splitFun sig
  in if length argTs /= length params
     then Left (TypeError (canonSig sig) ("params: " ++ unwords params) "arity mismatch")
     else checkExpr (Map.union (Map.fromList (zip params argTs)) topEnv) (peelLam body (length params)) resT
  where
    splitFun (TFun a r) = let (as, res) = splitFun r in (a : as, res)
    splitFun t = ([], t)
    peelLam b 0 = b
    peelLam (Lam _v b2) n = peelLam b2 (n - 1)
    peelLam b _n = b

-- ---------------------------------------------------------------------------
-- Evaluator (step-counting; allocation proxy = steps * 8 bytes)
-- ---------------------------------------------------------------------------

data EvalAbort = FuelExhausted | EvalError String
  deriving (Eq, Show)

type DeclBodies = Map String ([String], Expr)

-- | Evaluate a declaration on concrete 'Int' arguments. Returns the value
-- and the reduction-step count (allocation proxy: one word per step).
evalDecl :: DeclBodies -> String -> [Int] -> Either EvalAbort (Int, Int)
evalDecl decls name args = case Map.lookup name decls of
  Nothing -> Left (EvalError ("unknown decl " ++ name))
  Just (params, body) ->
    let (fullParams, inner) = peelParams params body args
    in if length fullParams /= length args
       then Left (EvalError ("arity mismatch for " ++ name))
       else run decls (Map.fromList (zip fullParams args)) inner 10000 0
  where
    peelParams ps (Lam x b) as
      | length ps < length as = peelParams (ps ++ [x]) b as
    peelParams ps b _ = (ps, b)

run :: DeclBodies -> Map String Int -> Expr -> Int -> Int -> Either EvalAbort (Int, Int)
run decls env e fuel steps
  | fuel <= 0 = Left FuelExhausted
  | otherwise = case e of
      Lit n -> Right (fromInteger n, steps + 1)
      Var x -> case Map.lookup x env of
        Just v -> Right (v, steps + 1)
        Nothing -> Left (EvalError ("unbound " ++ x))
      Hole _h -> Left (EvalError "hole")
      Add a b -> arith (+) a b
      Sub a b -> arith (-) a b
      Mul a b -> arith (*) a b
      Neg a -> do
        (v, s) <- step a
        Right (negate v, s)
      EqE a b -> do
        (x, s1) <- step a
        (y, s2) <- stepWith s1 b
        Right (if x == y then 1 else 0, s2)
      If0 c t f -> do
        (v, s1) <- step c
        if v == 0 then stepWith s1 t else stepWith s1 f
      Lam _v _b -> Left (EvalError "unexpected lambda")
      App f as -> do
        vals <- mapM (\a -> fmap fst (step a)) as
        let s1 = steps + length as + 1
        case Map.lookup f decls of
          Nothing -> Left (EvalError ("unknown function " ++ f))
          Just (ps, b) ->
            let (ps2, b2) = peel ps b (length vals)
            in if length ps2 /= length vals
               then Left (EvalError ("arity mismatch for " ++ f))
               else run decls (Map.fromList (zip ps2 vals)) b2 (fuel - 1) s1
  where
    step a = run decls env a (fuel - 1) (steps + 1)
    stepWith s a = run decls env a (fuel - 1) (s + 1)
    arith op a b = do
      (x, s1) <- step a
      (y, s2) <- stepWith s1 b
      Right (x `op` y, s2)
    peel ps (Lam x b) n
      | length ps < n = peel (ps ++ [x]) b n
    peel ps b _ = (ps, b)

-- | Mean step count over sample inputs (allocation estimate input).
evalSteps :: DeclBodies -> String -> [Int] -> Int
evalSteps decls name args = case evalDecl decls name args of
  Right (_, s) -> s
  Left _abort -> 0

-- ---------------------------------------------------------------------------
-- Fingerprints (H_sig / H_sem firewall)
-- ---------------------------------------------------------------------------

-- | @H_sig@: signature + applicable fixity entries. A fixity-only edit
-- changes @H_sig@ without touching bodies, re-checking the use cone.
hsigOf :: String -> [String] -> Word64
hsigOf sig opsUsed = fnv1a64 ("sig:" ++ sig ++ "|fix:" ++ unwords (sort opsUsed))

-- | Transitive @H_sem@: canonical sig + body + sorted callee @H_sem@s,
-- iterated to fixpoint (bounded; decl sets are small).
fingerprintDecls
  :: [(String, String, String, [String])]
  -- ^ (name, canonical sig, canonical body, callee names)
  -> Map String Word64
  -- ^ previous @H_sem@ values (seed; missing = 0)
  -> Map String Word64
fingerprintDecls decls prev = go (Map.union prev seedZero) (0 :: Int)
  where
    seedZero = Map.fromList [(n, 0) | (n, _, _, _) <- decls]
    go cur i
      | i >= 20 = cur
      | otherwise =
          let next = Map.fromList
                [ (n, fnv1a64 ("sem:" ++ s ++ "|" ++ b ++ "|"
                    ++ unwords (sort [show (Map.findWithDefault 0 c cur) | c <- cs])))
                | (n, s, b, cs) <- decls
                ]
          in if next == cur then cur else go next (i + 1)

-- ---------------------------------------------------------------------------
-- Deterministic test generation (LCG) + shrinking
-- ---------------------------------------------------------------------------

-- | 'n' deterministic inputs of a given arity in [-20, 20] from
-- @seed@. A negative arity clamps to 0 (empty rows) and a
-- negative count to no rows: neither may diverge. See
-- Note [W185 fail-closed tool parameters].
genInputs :: Word64 -> Int -> Int -> [[Int]]
genInputs seed arity n = take (max 0 n) (go seed)
  where
    go s =
      let (vals, s2) = genRow s (max 0 arity)
      in vals : go s2
    genRow s k
      | k <= 0 = ([], s)
      | otherwise =
          let s1 = 6364136223846793005 * s + 1442695040888963407
              v = fromIntegral (s1 `div` 256 `mod` 41) - 20
              (rest, s2) = genRow s1 (k - 1)
          in (v : rest, s2)

-- | Greedy shrink toward zero while @stillDiverges@ holds.
shrinkInput :: ([Int] -> Bool) -> [Int] -> [Int]
shrinkInput stillDiverges = go
  where
    go xs
      | not (stillDiverges xs) = xs
      | otherwise = case improve xs 0 of
          Just xs2 -> go xs2
          Nothing -> xs
    improve xs i = case splitAt i xs of
      (pre, x : post)
        | x == 0 -> improve xs (i + 1)
        | otherwise ->
            case firstDiverging pre post [0, x `div` 2, x - signum x] of
              Just xs2 -> Just xs2
              Nothing -> improve xs (i + 1)
      (_pre, []) -> Nothing
    firstDiverging pre post cands = case cands of
      [] -> Nothing
      (c : cs) ->
        let xs2 = pre ++ [c] ++ post
        in if stillDiverges xs2 then Just xs2 else firstDiverging pre post cs

-- | Applicable fixity entries for operators used in a body.
fixityTable :: [(String, String)]
fixityTable =
  [ ("+", "infixl 6")
  , ("-", "infixl 6")
  , ("*", "infixl 7")
  , ("==", "infix 4")
  ]

-- Note [Lowering contract for Real-Haskell bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'Expr' is the lowering target for real @.hs@ declarations (see
-- Note [Real-Haskell workspace loading]): every binder body that the
-- bridge accepts becomes one of these trees, with typed holes as
-- 'Hole' nodes in left-to-right source order. Two traversal orders
-- matter and both are fixed here: 'exprHoles' enumerates holes
-- left-to-right (the @h0, h1, ...@ indices that 'GhcdMcpTools.fillHole'
-- substitutes with 'substHole'), and 'freeFunRefs' collects call edges
-- in the same order (the call graph that 'GhcdMcpTools.getDeclSlice'
-- reports). The bridge relies on both orders being stable; do not
-- reorder traversal without updating the bridge's index mapping.
--
-- Note [W185 fail-closed tool parameters]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @ghcd --mcp@ JSON-RPC dispatcher must fail closed on
-- unknown/malformed tool params before touching an epoch
-- (INV-COMP-008): empty symbols, negative slice depths and unbounded
-- test counts refuse here, so every tool validates the same shapes.
-- 'checkToolText' bounds one text param at 'maxToolTextBytes';
-- 'checkSliceDepth' pins the @get_decl_slice@ depth to @0..32@;
-- 'checkEquivCount' pins the @check_equiv@ sample count to a
-- terminating range. 'GhcdMcpTools' composes these per method.
-- The same fail-closed shape bounds the pure core: 'parseExpr'
-- refuses nesting beyond 'maxExprDepth' before descending,
-- 'genInputs' clamps negative arity/count instead of diverging,
-- and 'checkToolText' treats all-whitespace text as empty.
-- See Note [W185 fail-closed tool parameters] at 'checkToolText',
-- 'checkSliceDepth', 'checkEquivCount' and
-- 'GhcdMcpTools.validateSpeculateArgs'.
--
-- | Largest accepted tool text parameter: 1 MiB. Request frames as a
-- whole are bounded by 'GhcdMcpEpoch.maxMcpFrameBytes'. See Note
-- [W185 fail-closed tool parameters].
maxToolTextBytes :: Int
maxToolTextBytes = 1024 * 1024

-- | A text tool parameter must be non-empty and within budget. See
-- Note [W185 fail-closed tool parameters]. The budget is measured in
-- UTF-8 bytes ('GhcdMcpEpoch.utf8ByteLength'), not 'Char's: a frame
-- of multibyte text is larger on the wire than its char count, so
-- char-counting would admit up to 4x the budget. ASCII counts are
-- unchanged (1 byte per char) and the refusal format is stable.
checkToolText :: String -> String -> Either String String
checkToolText field value
  | all isSpace value = Left (field ++ ": missing or empty parameter")
  | utf8ByteLength value > maxToolTextBytes =
      Left (field ++ ": oversized parameter (" ++ show (utf8ByteLength value)
        ++ " chars, limit " ++ show maxToolTextBytes ++ ")")
  | otherwise = Right value

-- | A JSON-RPC @method@ string must be non-empty, control-free and
-- within 'maxToolTextBytes' UTF-8 bytes (the same wire budget as
-- 'checkToolText': measuring 'Char's instead would admit up to 4x the
-- budget in multibyte method names). See Note [W292-g07 strict MCP
-- framing].
checkMethodText :: String -> Either String String
checkMethodText msock
  | null msock = Left "method: missing or empty parameter"
  | any isControl msock = Left "method: control characters refused"
  | utf8ByteLength msock > maxToolTextBytes =
      Left ("method: oversized parameter (" ++ show (utf8ByteLength msock)
        ++ " bytes, limit " ++ show maxToolTextBytes ++ ")")
  | otherwise = Right msock

-- | A @get_decl_slice@ depth must lie in @0..32@: negative depths and
-- runaway fan-out refuse fail-closed. See Note [W185 fail-closed tool
-- parameters].
checkSliceDepth :: Int -> Either String Int
checkSliceDepth depth
  | depth < 0 = Left ("bad depth " ++ show depth ++ ": depth must be 0..32")
  | depth > 32 = Left ("bad depth " ++ show depth ++ ": depth must be 0..32")
  | otherwise = Right depth

-- | A @check_equiv@ sample count must lie in @1..100000@: zero or
-- negative counts answer nothing, and unbounded counts never
-- terminate. See Note [W185 fail-closed tool parameters].
checkEquivCount :: Int -> Either String Int
checkEquivCount count
  | count < 1 =
      Left ("bad num_tests " ++ show count ++ ": num_tests must be 1..100000")
  | count > 100000 =
      Left ("bad num_tests " ++ show count ++ ": num_tests must be 1..100000")
  | otherwise = Right count

-- | Origin span of a rigid type variable: where it was introduced in a
-- signature text (mirrors @inspect_holes@ skolem provenance). Shared by
-- the @.ws@ tools and the @.hs@ bridge so skolem spans agree.
sigVarSpan :: String -> Span -> String -> Span
sigVarSpan sigText sp var =
  case findIdx sigText of
    Just c -> sp { spanStartCol = c, spanEndCol = c + length var
                 , spanStartLine = spanStartLine sp, spanEndLine = spanStartLine sp }
    Nothing -> sp
  where
    findIdx = go 1
    go _ [] = Nothing
    go c s@(x : rest)
      | var `isPrefixOf` s && boundary (drop (length var) s) = Just c
      | otherwise = go (c + 1) rest
      where
        _ = x
        boundary [] = True
        boundary (y : _) = y `elem` " ->(),"
        isPrefixOf [] _ = True
        isPrefixOf _ [] = False
        isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
