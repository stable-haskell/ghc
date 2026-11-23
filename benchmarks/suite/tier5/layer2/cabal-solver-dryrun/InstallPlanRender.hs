-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2) install-plan renderer.
-- Deterministic rendering of the solved assignment (sorted package
-- order, name-version lines plus dependency edges), summary counts,
-- and a Word64 plan digest folding the rendered bytes with mix plus
-- the solver statistics.
module InstallPlanRender
  ( renderPlan
  , planSummary
  , planDigest
  ) where

import BenchmarkHarness (mix)
import ConflictBackjumpSolver (SolverStats (..))
import Data.Char (ord)
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Distribution.Version (Version, versionNumbers)
import VersionConstraintSet (Assignment, CorpusIndex (..))

-- | Dependency edges of the solved assignment, sorted for determinism.
planEdges :: Assignment -> CorpusIndex -> [(String, String)]
planEdges assign index =
  [(n, d) | (n, v) <- sort (Map.toList assign), d <- depNames n v]
  where
    depNames n v = sort [dn | (dn, _) <- Map.findWithDefault [] (n, v) (corpusDepMap index)]

renderVersion :: Version -> String
renderVersion = intercalate "." . map show . versionNumbers

-- | Sorted "name version" lines followed by "name depends on dep" edges.
renderPlan :: Assignment -> CorpusIndex -> String
renderPlan assign index =
  unlines (pkgLines ++ edgeLines)
  where
    pairs = sort (Map.toList assign)
    pkgLines = [n ++ " " ++ renderVersion v | (n, v) <- pairs]
    edgeLines = [n ++ " depends on " ++ d | (n, d) <- planEdges assign index]

-- | Summary counts: (assigned packages, dependency edges).
planSummary :: Assignment -> CorpusIndex -> (Int, Int)
planSummary assign index = (Map.size assign, length (planEdges assign index))

-- | Word64 fold over the rendered bytes, mixed with solver statistics.
planDigest :: String -> SolverStats -> Word64
planDigest text stats =
  mix (mix (mix (mix byteFold (statConflicts stats)) (statBackjumps stats)) (statNogoods stats)) (length text)
  where
    byteFold = foldl' (\a c -> mix a (ord c)) 0 text
