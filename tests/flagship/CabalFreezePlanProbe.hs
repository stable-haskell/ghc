-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Char (isDigit, isSpace)
import Data.List (intercalate, isPrefixOf, nub, sort, sortBy)
import Data.Ord (comparing)

-- ---------------------------------------------------------------------------
-- cabal.project.freeze planner kernel (base only).
--
-- A real (if small) dependency-solver kernel in the style of cabal-install:
-- PVP-ish version ordering, conjunctive version-range intersection over
-- constraints contributed by several dependents, max-version selection, a
-- deterministic topological build/install order, and fail-closed conflict
-- and cycle diagnostics.
--
-- Supported constraint language (mirrors the live-matrix cabal-solver leg):
-- atoms "==v", "=v", ">=v", "<=v", ">v", "<v" and caret "^>=v", joined by
-- "&&" and/or ",". A package lists every constraint placed on it; a version
-- is eligible only if it satisfies ALL of them (range intersection). The
-- highest eligible version wins; no eligible version (or an unknown
-- package, or a dependency cycle) is a deterministic refusal, never a
-- silent partial plan.
--
-- Documented limits: numeric versions only, no flag/conditionals/components,
-- caret follows the matrix rule (0.0.x pins exactly, else >=base && <upper).
-- ---------------------------------------------------------------------------

type Version = [Int]

parseVerSafe :: String -> Maybe Version
parseVerSafe s = case splitOn '.' (trim s) of
  [] -> Nothing
  parts
    | all (\p -> not (null p) && all isDigit p) parts ->
        Just (map read parts)
    | otherwise -> Nothing

padTo :: Int -> Version -> Version
padTo n xs = xs ++ replicate (n - length xs) 0

cmpVer :: Version -> Version -> Ordering
cmpVer a b = compare (padTo m a) (padTo m b)
  where m = max (length a) (length b)

data Op = OpEq | OpGe | OpGt | OpLe | OpLt | OpCaret deriving (Eq, Show)

caretUpper :: Version -> Version
caretUpper [] = [1]
caretUpper (0:0:_) = [0, 0]
caretUpper (0:y:_) = [0, y + 1]
caretUpper (x:_) = [x + 1]

satisfies :: Version -> (Op, Version) -> Bool
satisfies v (OpEq, w) = cmpVer v w == EQ
satisfies v (OpGe, w) = cmpVer v w /= LT
satisfies v (OpGt, w) = cmpVer v w == GT
satisfies v (OpLe, w) = cmpVer v w /= GT
satisfies v (OpLt, w) = cmpVer v w == LT
satisfies v (OpCaret, w) = cmpVer v w /= LT && cmpVer v (caretUpper w) == LT

-- | True for 0.0.x caret pins, which demand the exact version.
isExactCaret :: Version -> Bool
isExactCaret (0:0:_) = True
isExactCaret _ = False

parseAtom :: String -> Maybe (Op, Version)
parseAtom s0 = do
  let s = trim s0
  (op, rest) <-
    if "^>=" `isPrefixOf` s then Just (OpCaret, drop 3 s)
    else if ">=" `isPrefixOf` s then Just (OpGe, drop 2 s)
    else if "<=" `isPrefixOf` s then Just (OpLe, drop 2 s)
    else if "==" `isPrefixOf` s then Just (OpEq, drop 2 s)
    else if ">" `isPrefixOf` s then Just (OpGt, drop 1 s)
    else if "<" `isPrefixOf` s then Just (OpLt, drop 1 s)
    else if "=" `isPrefixOf` s then Just (OpEq, drop 1 s)
    else Just (OpEq, s)
  v <- parseVerSafe rest
  return (op, v)

-- Note [Total splitting]: both equations produce a non-empty chunk list
-- (`[]` maps to `[""]`, every cons case prepends), so matching the tail
-- against `(h:t)` is total by construction. The spelling below makes the
-- empty case explicit (dead code) instead of relying on the irrefutable
-- pattern the linter rejects.
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = case splitOn d cs of
      [] -> [[c]]
      (h:t) -> (c:h) : t

splitOnStr :: String -> String -> [String]
splitOnStr _ [] = [""]
splitOnStr pat s@(c:cs)
  | pat `isPrefixOf` s = "" : splitOnStr pat (drop (length pat) s)
  | otherwise = case splitOnStr pat cs of
      [] -> [[c]]
      (h:t) -> (c:h) : t

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Conjunctive intersection: every atom must hold; unparseable atoms
-- fail closed (the whole conjunction is unsatisfiable).
satisfiesAll :: Version -> String -> Bool
satisfiesAll v c = all atomOk (filter (not . null . trim) atoms)
  where
    atoms = concatMap (splitOn ',') (splitOnStr "&&" c)
    atomOk a = case parseAtom a of
      Nothing -> False
      Just (op, w)
        | op == OpCaret && isExactCaret w -> cmpVer v w == EQ
        | otherwise -> satisfies v (op, w)

-- | Max eligible version under the intersection of all constraints.
solveOne :: [(String, [String])] -> (String, [String]) -> Maybe (String, String)
solveOne index (pkg, constrs) = case lookup pkg index of
  Nothing -> Nothing
  Just avail ->
    case sortBy (comparing fst)
           [(vv, v) | v <- avail
                    , Just vv <- [parseVerSafe v]
                    , all (satisfiesAll vv) constrs] of
      [] -> Nothing
      -- Note [Total maximum]: the candidates are sorted ascending, so the
      -- maximum is the final entry. `reverse` keeps this total; the empty
      -- case is dead code (`xs` is non-empty here).
      xs -> case reverse xs of
        ((_, v):_) -> Just (pkg, v)
        [] -> Nothing

-- | Deterministic topological order (dependencies first). The alphabetically
-- smallest ready package wins each step; a leftover set is reported as a
-- cycle instead of looping or emitting a partial order.
topoSort :: [String] -> [(String, String)] -> Either [String] [String]
topoSort pkgs edges = kahn [] (sort (nub pkgs))
  where
    deps p = [d | (a, d) <- edges, a == p, d `elem` pkgs]
    kahn emitted [] = Right emitted
    kahn emitted pending =
      case sort [p | p <- pending, all (`elem` emitted) (deps p)] of
        [] -> Left (sort pending)
        (p:_) -> kahn (emitted ++ [p]) (filter (/= p) pending)

-- | Seeded package index: several versions per unit.
seedIndex :: [(String, [String])]
seedIndex =
  [ ("base", ["4.18.2.1", "4.19.1.0"])
  , ("containers", ["0.6.5.1", "0.6.6", "0.7"])
  , ("mtl", ["2.2.2", "2.3.1"])
  , ("network", ["3.1.4.0", "3.2.1.0"])
  , ("text", ["2.0.2", "2.1"])
  ]

-- | Seeded constraints. Several units carry two constraints from different
-- dependents; the solver must intersect them (not just honour the first).
seedConstrs :: [(String, String)]
seedConstrs =
  [ ("base", ">=4.18 && <5")
  , ("base", ">=4.18") -- re-stated by the containers stanza
  , ("containers", "^>=0.6.5.1")
  , ("containers", ">=0.6 && <0.8")
  , ("mtl", ">=2.2 && <2.4")
  , ("mtl", ">=2.2 && <2.3") -- narrows away mtl-2.3.1
  , ("network", ">=3.1 && <3.3")
  , ("text", "==2.0.2")
  , ("text", ">=2.0 && <2.1")
  ]

-- | Seeded inter-unit dependency edges (dependent, dependency).
seedEdges :: [(String, String)]
seedEdges =
  [ ("containers", "base")
  , ("network", "mtl")
  , ("network", "text")
  ]

constrsFor :: String -> [String]
constrsFor p = [c | (q, c) <- seedConstrs, q == p]

seedPkgs :: [String]
seedPkgs = ["base", "containers", "mtl", "network", "text"]

expectedPlan :: [(String, String)]
expectedPlan =
  [ ("base", "4.19.1.0")
  , ("containers", "0.6.6")
  , ("mtl", "2.2.2")
  , ("text", "2.0.2")
  , ("network", "3.2.1.0")
  ]

expectedOrder :: [String]
expectedOrder = ["base", "containers", "mtl", "text", "network"]

pinLine :: (String, String) -> String
pinLine (p, v) = "pin: " ++ p ++ " ==" ++ v

main :: IO ()
main = do
  let negConflict = solveOne seedIndex ("text", ["==9.9.9"]) == Nothing
      negCycle = case topoSort ["a", "b"] [("a", "b"), ("b", "a")] of
        Left _ -> True
        Right _ -> False
      negUnknown = solveOne seedIndex ("no-such-pkg", [">=1"]) == Nothing
      refused = length (filter id [negConflict, negCycle, negUnknown])
  case topoSort seedPkgs seedEdges of
    Left cyc ->
      putStrLn ("cabal-freeze-plan FAIL cycle=" ++ show cyc)
    Right order ->
      case mapM (solveOne seedIndex)
                [(p, constrsFor p) | p <- order] of
        Nothing ->
          putStrLn "cabal-freeze-plan FAIL unsatisfiable"
        Just plan
          | plan == expectedPlan && order == expectedOrder && refused == 3 ->
              do
                putStrLn ("cabal-freeze-plan ok units=5 order="
                          ++ intercalate "," order
                          ++ " plan="
                          ++ intercalate "," [p ++ "-" ++ v | (p, v) <- plan]
                          ++ " refused=3")
                mapM_ (putStrLn . pinLine) plan
          | otherwise ->
              putStrLn ("cabal-freeze-plan FAIL got=" ++ show plan
                        ++ " order=" ++ show order
                        ++ " refused=" ++ show refused)
