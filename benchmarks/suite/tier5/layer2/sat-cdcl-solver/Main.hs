{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: sat-cdcl-solver (Layer 2).
-- A genuine DPLL/CDCL-style SAT solver over a deterministic seeded 3-CNF
-- corpus: every clause carries two watched literals, propagation only
-- rescans a clause when one of its watches goes false (moving the watch
-- to a non-false literal instead of rescanning satisfied clauses),
-- conflicts record a decision-negation learnt clause, and branching
-- tries the smallest unassigned variable. The SAT/UNSAT verdict, the
-- model hash, and the conflict count fold into one deterministic
-- checksum. The clause-to-variable ratio stays well under the hard
-- phase-transition band so verdicts are reached quickly at every scale.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Data.Bits (shiftR, xor)
import Data.List (sort)
import qualified Data.IntMap.Strict as IM
import Data.Word (Word64)
import Tier5Util (indexOf, readInt)

type Lit = Int
type Clause = [Lit]
type Assign = IM.IntMap Bool

-- | SplitMix64 finalizer: every output bit is an avalanche of every
-- input bit, so adjacent @(seed, clause, position)@ triples land on
-- effectively independent uniform literals instead of an arithmetic
-- progression. 'Word64' arithmetic wraps mod 2^64 on every platform,
-- so the corpus is bit-identical under native GHC and the JVM backend.
splitmix :: Word64 -> Word64
splitmix z0 =
  let z1 = z0 + 0x9E3779B97F4A7C15
      z2 = (z1 `xor` (z1 `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z3 = (z2 `xor` (z2 `shiftR` 27)) * 0x94D049BB133111EB
  in z3 `xor` (z3 `shiftR` 31)

-- | Deterministic seeded literal in [-(nVars)..-1] ++ [1..nVars].
-- The seed is clamped into a 31-bit state (Haskell 'mod' stays
-- non-negative for a positive divisor, so negative @--seed@ values
-- still land in range and every product below stays in 'Word64').
genLit :: Int -> Int -> Int -> Int -> Lit
genLit seed nVars c k =
  let s = fromIntegral (seed `mod` 2147483648) :: Word64
      z = splitmix (s * 2654435761 + fromIntegral (c * 3 + k) * 40503 + 1)
      w = fromIntegral nVars :: Word64
      v = fromIntegral (z `mod` w) + 1
  in if ((z `div` w) `mod` 2) == 0 then v else negate v

-- | One deterministic seeded 3-literal clause.
genClause :: Int -> Int -> Int -> Clause
genClause seed nVars c = [genLit seed nVars c 0, genLit seed nVars c 1, genLit seed nVars c 2]

-- | The full deterministic seeded 3-CNF corpus.
genCnf :: Int -> Int -> Int -> [Clause]
genCnf seed nVars nClauses = [genClause seed nVars c | c <- [0 .. nClauses - 1]]

-- | Literal value under a partial assignment.
evalLit :: Assign -> Lit -> Maybe Bool
evalLit asn l = case IM.lookup (abs l) asn of
  Nothing -> Nothing
  Just b -> Just (if l > 0 then b else not b)

-- | Initial watches for a clause: the first two positions.
initWatch :: Clause -> (Int, Int)
initWatch cl = (0, min 1 (length cl - 1))

data PropAction = PSatisfied | PNoUnit | PUnit !Lit | PConflict

-- | First clause position outside the watches whose literal is not false.
findReplacement :: Clause -> Int -> Int -> Assign -> Int -> Maybe Int
findReplacement cl i j asn p
  | p >= length cl = Nothing
  | p == i = findReplacement cl i j asn (p + 1)
  | p == j = findReplacement cl i j asn (p + 1)
  | evalLit asn (indexOf cl p) == Just False = findReplacement cl i j asn (p + 1)
  | otherwise = Just p

-- | Settle a clause whose watches are both non-true: move the named dead
-- watch when a replacement exists, else force the surviving watch or
-- report a genuine conflict.
replaceWatch :: Clause -> (Int, Int) -> Assign -> Int -> (PropAction, (Int, Int))
replaceWatch cl (i, j) asn w =
  case findReplacement cl i j asn 0 of
    Just k -> if w == i then (PNoUnit, (k, j)) else (PNoUnit, (i, k))
    Nothing ->
      let otherLit = if w == i then indexOf cl j else indexOf cl i
      in case evalLit asn otherLit of
        Nothing -> (PUnit otherLit, (i, j))
        _ -> (PConflict, (i, j))

-- | Examine one clause through its two watches: satisfied clauses and
-- clauses with two live watches cost no rescan beyond the watches.
examineClause :: Clause -> (Int, Int) -> Assign -> (PropAction, (Int, Int))
examineClause cl (i, j) asn =
  let vi = evalLit asn (indexOf cl i)
      vj = evalLit asn (indexOf cl j)
  in if vi == Just True || vj == Just True
    then (PSatisfied, (i, j))
    else case (vi, vj) of
      (Just False, _) -> replaceWatch cl (i, j) asn i
      (_, Just False) -> replaceWatch cl (i, j) asn j
      (Nothing, Nothing) -> (PNoUnit, (i, j))
      _ -> (PConflict, (i, j))

data Scan = ScanSat ![(Int, Int)] | ScanUnit !Lit ![(Int, Int)] | ScanConflict ![(Int, Int)]

-- | One propagation sweep: every clause is examined through its watches
-- exactly once; the first forced unit or conflict stops the sweep.
scanClauses :: [Clause] -> [(Int, Int)] -> Assign -> [(Int, Int)] -> Scan
scanClauses [] _ _ acc = ScanSat (reverse acc)
scanClauses _ [] _ acc = ScanSat (reverse acc)
scanClauses (cl : rest) (w : ws) asn acc =
  case examineClause cl w asn of
    (PSatisfied, w2) -> scanClauses rest ws asn (w2 : acc)
    (PNoUnit, w2) -> scanClauses rest ws asn (w2 : acc)
    (PUnit lit, w2) -> ScanUnit lit (reverse acc ++ (w2 : ws))
    (PConflict, w2) -> ScanConflict (reverse acc ++ (w2 : ws))

-- | Unit propagation to fixpoint. Each sweep applies exactly one unit to
-- a previously unassigned variable, so @nVars + 1@ sweeps always reach
-- the fixpoint; the fuel bound only closes the totality proof.
propagate :: [Clause] -> [(Int, Int)] -> Assign -> Int -> (Assign, [(Int, Int)], Int, Bool)
propagate clauses watches asn fuel
  | fuel <= 0 = (asn, watches, 0, True)
  | otherwise =
      case scanClauses clauses watches asn [] of
        ScanSat ws2 -> (asn, ws2, 0, True)
        ScanConflict ws2 -> (asn, ws2, 0, False)
        ScanUnit lit ws2 ->
          let (asn2, ws3, units, ok) =
                propagate clauses ws2 (IM.insert (abs lit) (lit > 0) asn) (fuel - 1)
          in (asn2, ws3, units + 1, ok)

-- | Smallest unassigned variable, or 0 when the assignment is complete.
pickVar :: Int -> Assign -> Int
pickVar nVars asn = goPick 1
  where
    goPick :: Int -> Int
    goPick v
      | v > nVars = 0
      | IM.member v asn = goPick (v + 1)
      | otherwise = v

-- | DPLL with decision-negation learnt clauses. A conflict under an empty
-- trail means the formula is genuinely UNSAT; a conflict under decisions
-- learns the negated decision conjunction (which the failed subtree
-- proves entailed) before trying the opposite branch.
dpll :: Int -> [Clause] -> [(Int, Int)] -> Assign -> [Lit] -> Int -> (Maybe Assign, Int, Int)
dpll nVars clauses watches asn trail fuel
  | fuel <= 0 = (Nothing, 1, 0)
  | otherwise =
      let (asn1, watches1, units, ok) = propagate clauses watches asn (nVars + 1)
      in if not ok
        then (Nothing, 1, units)
        else case pickVar nVars asn1 of
          0 -> (Just asn1, 0, units)
          v ->
            let (modelT, confT, propT) =
                  dpll nVars clauses watches1 (IM.insert v True asn1) (v : trail) (fuel - 1)
            in case modelT of
              Just _ -> (modelT, confT, units + propT)
              Nothing ->
                let learnt = sort (map negate (v : trail))
                    clauses2 = learnt : clauses
                    watches2 = initWatch learnt : watches1
                    (modelF, confF, propF) =
                      dpll nVars clauses2 watches2 (IM.insert v False asn1) (negate v : trail) (fuel - 1)
                in (modelF, confT + confF + 1, units + propT + propF)

-- | Deterministic model hash: variable-ordered fold over the assignment.
modelHash :: Assign -> Word64
modelHash asn = IM.foldlWithKey' step 0 asn
  where
    step :: Word64 -> Int -> Bool -> Word64
    step c var b = mix (mix c var) (if b then 1 else 0)

kernel :: Int -> Int -> String -> Int -> Int
kernel nVars nClauses variant seed
  | nVars < 4 = error "sat-cdcl-solver: vars must be >= 4"
  | nClauses < 8 = error "sat-cdcl-solver: clauses must be >= 8"
  | variant /= "default" = error ("sat-cdcl-solver: unknown variant: " ++ variant)
  | otherwise =
      let cnf = genCnf seed nVars nClauses
          watches = map initWatch cnf
          (model, conflicts, props) = dpll nVars cnf watches IM.empty [] (nVars * 2 + 8)
          satBit = case model of
            Nothing -> 0
            Just _ -> 1
          mhash = case model of
            Nothing -> 0
            Just asn -> modelHash asn
      in fromIntegral (maskResult (mix (mix (mix mhash satBit) conflicts) props))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nVars = getParam params "vars" 150 24
      nClauses = getParam params "clauses" 400 64
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "default"
      !_ = (nVars, nClauses, variant)
  pure (\seed -> pure $! kernel nVars nClauses variant seed)

main :: IO ()
main = runBenchmark "sat-cdcl-solver" prepare
