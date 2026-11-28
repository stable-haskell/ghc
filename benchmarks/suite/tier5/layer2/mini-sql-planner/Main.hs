{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: mini-sql-planner (Layer 2).
-- A genuine star-schema relational query workload over deterministic
-- seeded tables: a generated @SELECT SUM\/COUNT@ query string is
-- tokenized by a hand-written splitter, parsed to a small relational
-- AST (projection, star joins, equality filter), optimized by pushing
-- the filter below the joins and ordering the independent dimension
-- joins by ascending cardinality, and executed twice -- once by a
-- nested-loop scanner and once by an 'IntMap' hash-join prober. Both
-- orders run the same optimized plan and must agree exactly, so both
-- variants share one deterministic checksum.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, parseDec, runBenchmark)
import Data.List (sort)
import qualified Data.IntMap.Strict as IM
import Data.Word (Word64)
import Tier5Util (indexOf, readInt)

-- | One fact row: employee id, per-dimension foreign keys, salary, category.
data Fact = Fact !Int ![Int] !Int !Int

-- | One dimension row: surrogate key, payload weight.
data DimRow = DimRow !Int !Int

data Agg = AggSum | AggCount

-- | Parsed relational query: aggregate over the salary column, a star
-- of dimension joins (one per fact foreign-key position), and one
-- equality filter.
data Query = Query
  { qAgg :: !Agg
  , qJoins :: !Int
  , qFilterCol :: !String
  , qFilterVal :: !Int
  }

-- | Single-space join over tokens (explicit recursion, no list worker).
joinTokens :: [String] -> String
joinTokens [] = []
joinTokens [t] = t
joinTokens (t : ts) = t ++ " " ++ joinTokens ts

-- | Hand-written blank splitter (explicit recursion over characters).
splitWords :: String -> [String]
splitWords s = goSplit (dropBlanks s)
  where
    dropBlanks :: String -> String
    dropBlanks [] = []
    dropBlanks (c : cs)
      | c == ' ' = dropBlanks cs
      | otherwise = c : cs
    takeWord :: String -> (String, String)
    takeWord [] = ([], [])
    takeWord (c : cs)
      | c == ' ' = ([], dropBlanks cs)
      | otherwise =
          let (w, rest) = takeWord cs
          in (c : w, rest)
    goSplit :: String -> [String]
    goSplit [] = []
    goSplit str =
      let (w, rest) = takeWord str
      in w : goSplit rest

-- | Non-negative decimal rendering (explicit recursion; the query text
-- only ever carries small non-negative literals).
showInt :: Int -> String
showInt n
  | n < 0 = error "mini-sql-planner: showInt of negative"
  | n < 10 = [digitChar n]
  | otherwise = showInt (n `div` 10) ++ [digitChar (n `mod` 10)]

digitChar :: Int -> Char
digitChar d = case d of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  _ -> '9'

-- | Parse the generated query text; anything off-shape fails closed.
parseQuery :: [String] -> Query
parseQuery ("SELECT" : aggTok : colTok : "FROM" : "fact" : rest) =
  let agg = case aggTok of
        "SUM" -> AggSum
        "COUNT" -> AggCount
        _ -> error ("mini-sql-planner: unknown aggregate: " ++ aggTok)
      _ = case colTok of
        "sal" -> ()
        "emp" -> ()
        _ -> error ("mini-sql-planner: unknown select column: " ++ colTok)
      (nJoins, afterJoins) = parseJoins rest 0
      filt = case afterJoins of
        ["WHERE", fcol, fval] ->
          let _ = case fcol of
                "cat" -> ()
                _ -> error ("mini-sql-planner: unknown filter column: " ++ fcol)
          in (fcol, parseDec fval)
        _ -> error "mini-sql-planner: query must end with WHERE <col> <int>"
  in Query agg nJoins (fst filt) (snd filt)
parseQuery _ = error "mini-sql-planner: query must start with SELECT <agg> <col> FROM fact"

-- | Parse the trailing @JOIN dimN ON fkN did@ star against the expected
-- position index; a misnumbered join fails closed. Returns the join
-- count and the remaining tokens.
parseJoins :: [String] -> Int -> (Int, [String])
parseJoins ("JOIN" : dim : "ON" : fk : "did" : rest) n
  | dim /= "dim" ++ showInt n = error ("mini-sql-planner: misnumbered join table: " ++ dim)
  | fk /= "fk" ++ showInt n = error ("mini-sql-planner: misnumbered join key: " ++ fk)
  | otherwise = parseJoins rest (n + 1)
parseJoins toks n = (n, toks)

-- | Deterministic fact generator: foreign key @t@ ranges over the key
-- space of dimension @t@ so every join is meaningful and seed-sensitive.
genFact :: Int -> Int -> [Int] -> Int -> Fact
genFact seed r keySpaces emp =
  let h = seed * 2654435761 + r * 40503 + 764928287
      fks = [h `mod` ks | ks <- keySpaces]
      sal = 1000 + (h `div` 64) `mod` 9000
      cat = (h `div` 262144) `mod` 5
  in Fact emp fks sal cat

-- | Deterministic dimension generator: surrogate keys cover @0..ks-1@.
genDim :: Int -> Int -> Int -> Int -> [DimRow]
genDim seed t ks nRows = [genDimRow r | r <- [0 .. nRows - 1]]
  where
    genDimRow :: Int -> DimRow
    genDimRow r =
      let h = seed * 40503 + t * 65599 + r * 104729 + 17
      in DimRow (r `mod` ks) ((h `div` ks) `mod` 100)

-- | Rows of dimension @t@: shrinking cardinalities so the optimizer's
-- ascending-cardinality ordering is a genuine reorder, not a no-op.
dimRowCount :: Int -> Int -> Int
dimRowCount base t = max 4 (base - t * (base `div` 4))

-- | Optimized plan: dimension tables ordered by ascending cardinality
-- (stable on ties, so the order is fully deterministic), each keeping
-- its original dimension index so foreign keys stay aligned.
planJoins :: [[DimRow]] -> [(Int, [DimRow])]
planJoins dims = [(idx, indexOf dims idx) | (_, idx) <- sort pairs]
  where
    pairs = [(length (indexOf dims idx), idx) | idx <- [0 .. length dims - 1]]

-- | Weight sum over an accumulator (explicit recursion).
sumAcc :: [Int] -> Int
sumAcc [] = 0
sumAcc (x : xs) = x + sumAcc xs

-- | Matched payload weights for one fact under the nested-loop order:
-- every scan follows table order, so the output order is deterministic.
nlMatch :: [([DimRow], Int)] -> [Int] -> [Int]
nlMatch [] acc = [sumAcc acc]
nlMatch ((rows, fk) : plan) acc = concatMap matchRow rows
  where
    matchRow :: DimRow -> [Int]
    matchRow (DimRow did w)
      | did == fk = nlMatch plan (w : acc)
      | otherwise = []

-- | One hash bucket per dimension: key -> rows in table order, so the
-- prober visits matches in exactly the scanner's order.
buildBuckets :: [DimRow] -> IM.IntMap [DimRow]
buildBuckets rows = foldl' insertRow IM.empty rows
  where
    insertRow :: IM.IntMap [DimRow] -> DimRow -> IM.IntMap [DimRow]
    insertRow m row@(DimRow did _) = IM.insertWith appendRow did [row] m
    appendRow :: [DimRow] -> [DimRow] -> [DimRow]
    appendRow fresh old = old ++ fresh

-- | Matched payload weights for one fact under the hash-join prober.
hjMatch :: [(IM.IntMap [DimRow], Int)] -> [Int] -> [Int]
hjMatch [] acc = [sumAcc acc]
hjMatch ((buckets, fk) : plan) acc =
  case IM.lookup fk buckets of
    Nothing -> []
    Just rows -> concatMap matchRow rows
  where
    matchRow :: DimRow -> [Int]
    matchRow (DimRow _ w) = hjMatch plan (w : acc)

-- | Fact filter (pushed below the joins by the planner).
passesFilter :: Query -> Fact -> Bool
passesFilter q (Fact _ _ _ cat)
  | qFilterCol q == "cat" = cat == qFilterVal q
  | otherwise = False

-- | Per-fact result over one executor's match list: salary plus every
-- matched dimension weight for SUM, one witness per match row for
-- COUNT. Both executors must produce the same list.
factResults :: Query -> ([Int] -> [Int]) -> Fact -> [Int]
factResults q match (Fact _ _ sal _) =
  case qAgg q of
    AggSum -> [sal + w | w <- match []]
    AggCount -> [1 | _ <- match []]

solve :: String -> Query -> [Fact] -> [(Int, [DimRow])] -> [IM.IntMap [DimRow]] -> [Int]
solve variant q facts plan buckets
  | variant == "nested-loop" =
      concatMap perNested filtered
  | variant == "hash-join" =
      concatMap perHash filtered
  | otherwise = error ("mini-sql-planner: unknown variant: " ++ variant)
  where
    filtered = [f | f <- facts, passesFilter q f]
    perNested :: Fact -> [Int]
    perNested f@(Fact _ fks _ _) =
      factResults q (nlMatch [(rows, indexOf fks idx) | (idx, rows) <- plan]) f
    perHash :: Fact -> [Int]
    perHash f@(Fact _ fks _ _) =
      factResults q (hjMatch [(indexOf buckets idx, indexOf fks idx) | (idx, _) <- plan]) f

otherVariant :: String -> String
otherVariant variant
  | variant == "nested-loop" = "hash-join"
  | otherwise = "nested-loop"

-- | Deterministic filter constant in [0..4].
genFilter :: Int -> Int
genFilter seed = (seed * 40503 + 764928287) `mod` 5

kernel :: Int -> Int -> String -> Int -> Int
kernel nTables nRows variant seed
  | nTables < 2 = error "mini-sql-planner: tables must be >= 2"
  | nTables > 6 = error "mini-sql-planner: tables must be <= 6"
  | nRows < 8 = error "mini-sql-planner: rows must be >= 8"
  | variant /= "nested-loop" && variant /= "hash-join" =
      error ("mini-sql-planner: unknown variant: " ++ variant)
  | otherwise =
      let nDims = nTables - 1
          base = max 8 (nRows `div` 20)
          keySpaces = [dimRowCount base t | t <- [0 .. nDims - 1]]
          dims = [genDim seed t (indexOf keySpaces t) (dimRowCount base t) | t <- [0 .. nDims - 1]]
          facts = [genFact seed r keySpaces r | r <- [0 .. nRows - 1]]
          aggTok = if seed `mod` 2 == 0 then "SUM" else "COUNT"
          joinToks = concatMap joinTok [0 .. nDims - 1]
          joinTok t = ["JOIN", "dim" ++ showInt t, "ON", "fk" ++ showInt t, "did"]
          text = joinTokens (["SELECT", aggTok, "sal", "FROM", "fact"] ++ joinToks ++ ["WHERE", "cat", showInt (genFilter seed)])
          q = parseQuery (splitWords text)
      in if qJoins q /= nDims
        then error "mini-sql-planner: parsed join count disagrees with tables"
        else
          let plan = planJoins dims
              buckets = map buildBuckets dims
              first = solve variant q facts plan buckets
              second = solve (otherVariant variant) q facts plan buckets
          in if first /= second
            then error "mini-sql-planner: nested-loop/hash-join disagreement"
            else
              let count = length first
                  total = foldl' (+) 0 first
                  tally = case qAgg q of
                    AggSum -> total
                    AggCount -> count
              in fromIntegral (maskResult (mix (mix (fromIntegral count :: Word64) tally) nRows))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nTables = getParam params "tables" 3 2
      nRows = getParam params "rows" 1500 150
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "nested-loop"
      !_ = (nTables, nRows, variant)
  pure (\seed -> pure $! kernel nTables nRows variant seed)

main :: IO ()
main = runBenchmark "mini-sql-planner" prepare
