-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2) version-constraint model.
-- Owns the DependencyOf alias, the corpus index maps, the pinned
-- compiler environment for external dependencies, the withinRange-based
-- forward-checking consistency predicate, and full-assignment
-- verification.
module VersionConstraintSet
  ( DependencyOf
  , Assignment
  , CorpusIndex (..)
  , buildIndex
  , envVersion
  , consistent
  , verify
  ) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Distribution.Types.VersionRange (VersionRange)
import Distribution.Version (Version, mkVersion, withinRange)

-- | A dependency edge: package name plus required version range.
-- Owned here (the constraint model); CabalCorpusGen imports it.
type DependencyOf = (String, VersionRange)

-- | A package-name to selected-version assignment.
type Assignment = Map.Map String Version

-- | Snapshot index over the parsed package corpus.
data CorpusIndex = CorpusIndex
  { corpusEntries :: [(String, Version, [DependencyOf])]
  , corpusVersions :: Map.Map String [Version]
  , corpusDepMap :: Map.Map (String, Version) [DependencyOf]
  , corpusOrder :: [String]
  }

-- | Assemble the index maps over parsed corpus entries.
buildIndex :: [(String, Version, [DependencyOf])] -> CorpusIndex
buildIndex entries =
  CorpusIndex
    { corpusEntries = entries
    , corpusVersions = versions
    , corpusDepMap = Map.fromList [((n, v), ds) | (n, v, ds) <- entries]
    , corpusOrder = sort (Map.keys versions)
    }
  where
    versions = Map.fromListWith (++) [(n, [v]) | (n, v, _) <- entries]

-- | Pinned compiler environment for external (non-index) dependencies.
envVersion :: String -> Maybe Version
envVersion "base" = Just (mkVersion [4, 22, 0, 0])
envVersion _ = Nothing

-- | Forward-checking consistency: every dependency of the candidate must
-- admit the selected version (self or assigned), or at least one index
-- or environment version when undecided.
consistent :: CorpusIndex -> Assignment -> String -> Version -> Bool
consistent index assign pkg v =
  all depOk (Map.findWithDefault [] (pkg, v) (corpusDepMap index))
  where
    depOk (name, range)
      | name == pkg = withinRange v range
      | otherwise =
          case Map.lookup name assign of
            Just w -> withinRange w range
            Nothing ->
              case Map.lookup name (corpusVersions index) of
                Just vs -> any (`withinRange` range) vs
                Nothing ->
                  case envVersion name of
                    Just w -> withinRange w range
                    Nothing -> False

-- | Full-assignment verification: every range holds under the assignment.
verify :: CorpusIndex -> Assignment -> Bool
verify index assign =
  all okPkg (Map.toList assign)
  where
    okPkg (pkg, v) = all (okDep pkg v) (Map.findWithDefault [] (pkg, v) (corpusDepMap index))
    okDep pkg v (name, range)
      | name == pkg = withinRange v range
      | otherwise =
          case Map.lookup name assign of
            Just w -> withinRange w range
            Nothing -> maybe False (`withinRange` range) (envVersion name)
