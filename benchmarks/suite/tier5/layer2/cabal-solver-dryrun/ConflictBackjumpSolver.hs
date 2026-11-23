-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2) conflict-directed solver.
-- Chronological search in package order, newest versions first, with
-- forward checking (every dependency must admit at least one index or
-- environment version), learned nogoods (exact conflict-signature
-- pruning), and conflict-set backjumping: when a subtree fails, search
-- resumes at the deepest decided package named in the conflict set and
-- counts the jump. Skipped packages cannot repair the failure because
-- blame names only decided packages plus the failed candidate itself.
module ConflictBackjumpSolver
  ( SolverStats (..)
  , solve
  ) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.Types.VersionRange (VersionRange)
import Distribution.Version (Version, withinRange)
import VersionConstraintSet (Assignment, CorpusIndex (..), consistent)

-- | Outcome counters folded into the plan digest.
data SolverStats = SolverStats
  { statConflicts :: !Int
  , statBackjumps :: !Int
  , statNogoods :: !Int
  } deriving (Eq, Show)

type Nogood = (String, String, String)

type ConflictSet = Set.Set String

data SearchFail = SearchFail
  { failConflict :: !ConflictSet
  , failLearned :: ![Nogood]
  , failStats :: !SolverStats
  }

emptyStats :: SolverStats
emptyStats = SolverStats 0 0 0

bumpLearned :: SolverStats -> SolverStats
bumpLearned s = s { statConflicts = statConflicts s + 1, statNogoods = statNogoods s + 1 }

bumpJump :: SolverStats -> SolverStats
bumpJump s = s { statBackjumps = statBackjumps s + 1 }

sigOf :: String -> Version -> Assignment -> Nogood
sigOf pkg v assign = (pkg, show v, show (sort (Map.toList assign)))

-- | Deterministic conflict-directed backjumping search over the given
-- package order. Every package is assigned; every range holds on success.
solve :: [String] -> CorpusIndex -> Either String (Assignment, SolverStats)
solve order index = case go order Map.empty [] emptyStats of
  Right (assign, _, stats) -> Right (assign, stats)
  Left failure -> Left ("cabal-solver-dryrun: no version for " ++ blameHead (failConflict failure))
  where
    blameHead :: ConflictSet -> String
    blameHead conflict =
      case filter (`Set.member` conflict) order of
        (p : _) -> p
        [] ->
          case order of
            (p : _) -> p
            [] -> "unknown"

    go :: [String] -> Assignment -> [Nogood] -> SolverStats -> Either SearchFail (Assignment, [Nogood], SolverStats)
    go [] assign learned stats = Right (assign, learned, stats)
    go (pkg : rest) assign learned stats =
      tryVers (reverse (sort (Map.findWithDefault [] pkg (corpusVersions index)))) Set.empty learned stats
      where
        tryVers :: [Version] -> ConflictSet -> [Nogood] -> SolverStats -> Either SearchFail (Assignment, [Nogood], SolverStats)
        tryVers [] acc learned1 stats1 = Left (SearchFail acc learned1 stats1)
        tryVers (v : vs) acc learned1 stats1
          | sig `elem` learned1 = tryVers vs acc learned1 stats1
          | not (consistent index assign pkg v) =
              tryVers vs (Set.union acc (blame pkg v assign)) (sig : learned1) (bumpLearned stats1)
          | otherwise =
              case go rest (Map.insert pkg v assign) learned1 stats1 of
                Right ok -> Right ok
                Left failure
                  | pkg `Set.member` failConflict failure ->
                      tryVers
                        vs
                        (Set.union acc (failConflict failure))
                        (sig : failLearned failure)
                        (bumpLearned (failStats failure))
                  | otherwise -> Left (failure {failStats = bumpJump (failStats failure)})
          where
            sig = sigOf pkg v assign

    -- | Sound blame: the failed candidate plus every already-decided
    -- package whose selected version violates one of its edges.
    blame :: String -> Version -> Assignment -> ConflictSet
    blame pkg v assign =
      Set.insert pkg (Set.fromList [name | (name, range) <- deps, violator name range])
      where
        deps = Map.findWithDefault [] (pkg, v) (corpusDepMap index)
        violator :: String -> VersionRange -> Bool
        violator name _ | name == pkg = False
        violator name range =
          case Map.lookup name assign of
            Just w -> not (withinRange w range)
            Nothing -> False
