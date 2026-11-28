{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: incremental-ast-transform (Layer 1).
-- Incremental byte-stream transformer over a deterministic strict
-- 'ByteString' corpus of prefix-notation arithmetic/let expressions:
-- the corpus is re-chunked into fixed 512-byte slices, reassembled
-- into lines across chunk boundaries, parsed to a persistent 'Expr'
-- AST, rewritten by the --variant pass pipeline ("const-fold" folds
-- constants; "inline-let" folds then inlines single-use lets), and
-- evaluated three ways (direct, folded, inlined) which must agree, so
-- the checksum pins real semantic preservation, not prebaked bytes.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Tier5Util (indexOf, readInt)

data Expr
  = Lit !Int
  | Var !String
  | Add !Expr !Expr
  | Mul !Expr !Expr
  | Let !String !Expr !Expr
  deriving (Eq, Show)

nextRnd :: Word64 -> Word64
nextRnd s = 6364136223846793005 * s + 1442695040888963407

globalVars :: [String]
globalVars = ["v0", "v1", "v2", "v3", "v4", "v5", "v6", "v7"]

genEnv :: Int -> Map.Map String Int
genEnv seed = Map.fromList (zip globalVars vals)
  where
    vals = [1 + ((seed * 97 + i * 31) `mod` 100) | i <- [0 .. 7]]

genLeaf :: Word64 -> [String] -> Int -> (Expr, Word64, Int)
genLeaf rng scope fresh
  | rng `mod` 2 == 0 = (Lit (fromIntegral (rng `mod` 1000)), nextRnd rng, fresh)
  | otherwise = (Var (indexOf scope (fromIntegral (rng `mod` fromIntegral (length scope)))), nextRnd rng, fresh)

genBin :: (Expr -> Expr -> Expr) -> Word64 -> Int -> [String] -> Int -> (Expr, Word64, Int)
genBin con rng depth scope fresh =
  let (a, rng1, fresh1) = genExpr rng (depth - 1) scope fresh
      (b, rng2, fresh2) = genExpr rng1 (depth - 1) scope fresh1
  in (con a b, rng2, fresh2)

genLet :: Word64 -> Int -> [String] -> Int -> (Expr, Word64, Int)
genLet rng depth scope fresh =
  let name = "b" ++ show fresh
      (rhs, rng1, fresh1) = genExpr rng (depth - 1) scope (fresh + 1)
      (body, rng2, fresh2) = genExpr rng1 (depth - 1) (name : scope) fresh1
  in (Let name rhs body, rng2, fresh2)

genExpr :: Word64 -> Int -> [String] -> Int -> (Expr, Word64, Int)
genExpr rng depth scope fresh
  | depth <= 0 = genLeaf rng scope fresh
  | otherwise =
      case rng `mod` 6 of
        0 -> genLeaf (nextRnd rng) scope fresh
        1 -> genLeaf (nextRnd rng) scope fresh
        2 -> genBin Add (nextRnd rng) depth scope fresh
        3 -> genBin Mul (nextRnd rng) depth scope fresh
        4 -> genLet (nextRnd rng) depth scope fresh
        _ -> genLeaf (nextRnd rng) scope fresh

genCorpus :: Int -> Int -> Int -> BS.ByteString
genCorpus count depth seed = BSC.pack (unlines (go count startRng 0))
  where
    startRng :: Word64
    startRng = (fromIntegral seed :: Word64) * 2654435761 + 1
    go 0 _ _ = []
    go k rng fresh =
      let (e, rng1, fresh1) = genExpr rng depth globalVars fresh
      in ser e : go (k - 1) rng1 fresh1

-- | Prefix token language: "+ <a> <b>", "* <a> <b>",
-- "let <v> <rhs> <body>", integer literals, variable names.
ser :: Expr -> String
ser expr = case expr of
  Lit x -> show x
  Var v -> v
  Add a b -> "+ " ++ ser a ++ " " ++ ser b
  Mul a b -> "* " ++ ser a ++ " " ++ ser b
  Let v rhs body -> "let " ++ v ++ " " ++ ser rhs ++ " " ++ ser body

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

isNum :: String -> Bool
isNum chars = case chars of
  ('-' : cs) -> not (null cs) && all isDigit cs
  cs -> not (null cs) && all isDigit cs

isVarChar :: Char -> Bool
isVarChar c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')

parseAtom :: String -> Expr
parseAtom tok
  | isNum tok = Lit (readInt tok)
  | not (null tok) && all isVarChar tok = Var tok
  | otherwise = error ("incremental-ast-transform: bad token: " ++ tok)

parseExpr :: [String] -> (Expr, [String])
parseExpr toks = case toks of
  ("+" : rest) ->
    let (a, rest1) = parseExpr rest
        (b, rest2) = parseExpr rest1
    in (Add a b, rest2)
  ("*" : rest) ->
    let (a, rest1) = parseExpr rest
        (b, rest2) = parseExpr rest1
    in (Mul a b, rest2)
  ("let" : v : rest) ->
    let (rhs, rest1) = parseExpr rest
        (body, rest2) = parseExpr rest1
    in (Let v rhs body, rest2)
  (tok : rest) -> (parseAtom tok, rest)
  [] -> error "incremental-ast-transform: truncated expression"

parseLine :: BS.ByteString -> Expr
parseLine bs = case parseExpr (words (BSC.unpack bs)) of
  (e, []) -> e
  _ -> error "incremental-ast-transform: trailing tokens after expression"

-- | Fixed 512-byte re-chunking of the corpus byte stream.
chunkSize :: Int
chunkSize = 512

chop :: BS.ByteString -> [BS.ByteString]
chop bs
  | BS.null bs = []
  | otherwise = let (c, r) = BS.splitAt chunkSize bs in c : chop r

-- | Reassemble newline-terminated lines across chunk boundaries,
-- carrying a partial tail forward until its newline arrives.
reassemble :: [BS.ByteString] -> [BS.ByteString]
reassemble chunks = go chunks BS.empty
  where
    go [] carry
      | BS.null carry = []
      | otherwise = [carry]
    go (c : cs) carry =
      let combined = BS.append carry c
          parts = BSC.split '\n' combined
      in case unsnoc parts of
        Nothing -> go cs combined
        Just (complete, rest) -> complete ++ go cs rest
    unsnoc :: [a] -> Maybe ([a], a)
    unsnoc [] = Nothing
    unsnoc (x : xs) = Just (splitLast x xs)
    splitLast :: a -> [a] -> ([a], a)
    splitLast cur [] = ([], cur)
    splitLast cur (y : ys) =
      let (pre, lastOne) = splitLast y ys
      in (cur : pre, lastOne)

eval :: Map.Map String Int -> Expr -> Int
eval env expr = case expr of
  Lit x -> x
  Var v -> case Map.lookup v env of
    Just x -> x
    Nothing -> error ("incremental-ast-transform: unbound variable: " ++ v)
  Add a b -> eval env a + eval env b
  Mul a b -> eval env a * eval env b
  Let v rhs body ->
    let x = eval env rhs
    in eval (Map.insert v x env) body

constFold :: Expr -> Expr
constFold expr = case expr of
  Lit x -> Lit x
  Var v -> Var v
  Add a b -> case (constFold a, constFold b) of
    (Lit x, Lit y) -> Lit (x + y)
    (a1, b1) -> Add a1 b1
  Mul a b -> case (constFold a, constFold b) of
    (Lit x, Lit y) -> Lit (x * y)
    (a1, b1) -> Mul a1 b1
  Let v rhs body -> Let v (constFold rhs) (constFold body)

countUses :: String -> Expr -> Int
countUses v expr = case expr of
  Lit _ -> 0
  Var w -> if v == w then 1 else 0
  Add a b -> countUses v a + countUses v b
  Mul a b -> countUses v a + countUses v b
  Let w rhs body
    | w == v -> countUses v rhs
    | otherwise -> countUses v rhs + countUses v body

subst :: String -> Expr -> Expr -> Expr
subst v rep expr = case expr of
  Lit x -> Lit x
  Var w -> if v == w then rep else Var w
  Add a b -> Add (subst v rep a) (subst v rep b)
  Mul a b -> Mul (subst v rep a) (subst v rep b)
  Let w rhs body
    | w == v -> Let w (subst v rep rhs) body
    | otherwise -> Let w (subst v rep rhs) (subst v rep body)

inlineLets :: Expr -> Expr
inlineLets expr = case expr of
  Lit x -> Lit x
  Var v -> Var v
  Add a b -> Add (inlineLets a) (inlineLets b)
  Mul a b -> Mul (inlineLets a) (inlineLets b)
  Let v rhs body ->
    let rhs1 = inlineLets rhs
        body1 = inlineLets body
    in if countUses v body1 == 1
      then subst v rhs1 body1
      else Let v rhs1 body1

render :: Expr -> String
render expr = case expr of
  Lit x -> show x
  Var v -> v
  Add a b -> "(" ++ render a ++ "+" ++ render b ++ ")"
  Mul a b -> "(" ++ render a ++ "*" ++ render b ++ ")"
  Let v rhs body -> "(let " ++ v ++ " " ++ render rhs ++ " " ++ render body ++ ")"

digestStr :: String -> Word64 -> Word64
digestStr chars acc = case chars of
  [] -> acc
  (c : cs) -> digestStr cs (mix acc (ord c))

foldStrs :: [String] -> Word64 -> Word64
foldStrs strs acc = case strs of
  [] -> acc
  (s : rest) -> foldStrs rest (digestStr s acc)

sumInts :: [Int] -> Int
sumInts xs = case xs of
  [] -> 0
  (y : ys) -> y + sumInts ys

agree3 :: [Int] -> [Int] -> [Int] -> Bool
agree3 xs ys zs = case (xs, ys, zs) of
  ([], [], []) -> True
  (x : xr, y : yr, z : zr) -> x == y && y == z && agree3 xr yr zr
  _ -> False

kernel :: Int -> Int -> String -> Int -> Int
kernel count depth variant seed
  | count < 1 = error "incremental-ast-transform: exprs must be >= 1"
  | depth < 1 = error "incremental-ast-transform: depth must be >= 1"
  | variant /= "const-fold" && variant /= "inline-let" =
      error ("incremental-ast-transform: unknown variant: " ++ variant)
  | otherwise =
      let corpus = genCorpus count depth seed
          exprs = map parseLine (reassemble (chop corpus))
          env = genEnv seed
          direct = map (eval env) exprs
          folded = map constFold exprs
          inlined = map (inlineLets . constFold) exprs
          foldedVals = map (eval env) folded
          inlinedVals = map (eval env) inlined
      in if length exprs /= count
        then error "incremental-ast-transform: corpus line count mismatch"
        else if not (agree3 direct foldedVals inlinedVals)
          then error "incremental-ast-transform: rewrite changed semantics"
          else
            let shown = case variant of
                  "inline-let" -> map render inlined
                  _ -> map render folded
                digest = foldStrs shown 0
            in fromIntegral (maskResult (mix (mix digest (sumInts direct)) (BS.length corpus)))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let count = getParam params "exprs" 4000 120
      depth = getParam params "depth" 10 4
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "const-fold"
      !_ = (count, depth, variant)
  pure (\seed -> pure $! kernel count depth variant seed)

main :: IO ()
main = runBenchmark "incremental-ast-transform" prepare
