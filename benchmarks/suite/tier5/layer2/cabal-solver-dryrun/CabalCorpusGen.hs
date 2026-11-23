-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2) corpus generator.
-- Generates the deterministic synthetic .cabal corpus (diamond
-- dependencies plus unsatisfiable trap requirements and conditional
-- sections) and parses every description with real Cabal-syntax
-- 'parseGenericPackageDescription'. Dependency collection walks every
-- conditional branch (a documented over-approximation for the dry run).
-- The DependencyOf alias is owned by VersionConstraintSet (the
-- constraint model); this module imports it.
module CabalCorpusGen
  ( nVersions
  , genCabal
  , parseOne
  , buildCorpus
  ) where

import qualified Data.ByteString.Char8 as BSC
import Data.List (sort)
import Distribution.Fields.ParseResult (ParseResult, runParseResult)
import Distribution.PackageDescription (PackageDescription (..))
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription)
import Distribution.Types.BuildInfo (targetBuildDepends)
import Distribution.Types.CondTree (CondBranch (..), CondTree (..))
import Distribution.Types.Dependency (Dependency, depPkgName, depVerRange)
import Distribution.Types.Executable (Executable (..))
import Distribution.Types.GenericPackageDescription (GenericPackageDescription (..))
import Distribution.Types.Library (Library (..))
import Distribution.Types.PackageId (pkgName, pkgVersion)
import Distribution.Types.PackageName (unPackageName)
import VersionConstraintSet (CorpusIndex, DependencyOf, buildIndex)

nVersions :: Int
nVersions = 3

genCabal :: Int -> Int -> Int -> String
genCabal nPkgs i k =
  unlines
    ( [ "cabal-version: 2.4"
      , "name: pkg-p" ++ show i
      , "version: 1.0." ++ show k
      , "library"
      , "  build-depends: " ++ libDeps
      , "  hs-source-dirs: src"
      , "  default-language: Haskell2010"
      ]
        ++ condSection
        ++ [ "executable pkg-p" ++ show i ++ "-tool"
           , "  main-is: Main.hs"
           , "  build-depends: base >= 4 && < 5, pkg-p" ++ show i ++ " == 1.0." ++ show k
           ]
    )
  where
    prevDep
      | i == 0 = []
      | otherwise = ["pkg-p" ++ show (i - 1) ++ " >= 1.0.0 && < 1.0." ++ show (k + 1)]
    fwdDep
      | i + 1 < nPkgs = ["pkg-p" ++ show (i + 1) ++ " >= 1.0.0 && < 1.0.3"]
      | otherwise = []
    -- Every 5th package at its newest version carries an unsatisfiable
    -- requirement, forcing the solver to backtrack to an older version.
    trapDep
      | k == nVersions - 1 && i `mod` 5 == 4 = ["pkg-p0 >= 1.0.3"]
      | otherwise = []
    libDeps = "base >= 4 && < 5" ++ concatMap (", " ++) (prevDep ++ fwdDep ++ trapDep)
    condSection
      | i `mod` 7 == 0 =
          [ "  if os(windows)"
          , "    build-depends: base >= 4 && < 5"
          ]
      | otherwise = []

parseOne :: String -> GenericPackageDescription
parseOne s =
  case runParseResult (parseGenericPackageDescription (BSC.pack s) :: ParseResult () GenericPackageDescription) of
    (_, Left (_, errs)) -> error ("cabal-solver-dryrun: parse failed: " ++ show errs)
    (_, Right gpd) -> gpd

toDep :: Dependency -> DependencyOf
toDep d = (unPackageName (depPkgName d), depVerRange d)

depsOfTree :: (a -> [DependencyOf]) -> CondTree v a -> [DependencyOf]
depsOfTree get (CondNode x branches) = get x ++ concatMap goBranch branches
  where
    goBranch (CondBranch _ t mf) = depsOfTree get t ++ maybe [] (depsOfTree get) mf

libDepsOf :: CondTree v Library -> [DependencyOf]
libDepsOf = depsOfTree (map toDep . targetBuildDepends . libBuildInfo)

exeDepsOf :: CondTree v Executable -> [DependencyOf]
exeDepsOf = depsOfTree (map toDep . targetBuildDepends . buildInfo)

gpdDeps :: GenericPackageDescription -> [DependencyOf]
gpdDeps gpd =
  maybe [] libDepsOf (condLibrary gpd)
    ++ concatMap (libDepsOf . snd) (condSubLibraries gpd)
    ++ concatMap (exeDepsOf . snd) (condExecutables gpd)

-- | Generate and parse the full corpus snapshot, then index it.
-- Parse failures raise the same error as the single-file driver.
buildCorpus :: Int -> CorpusIndex
buildCorpus nPkgs = buildIndex entries
  where
    majors = [0 .. nPkgs - 1]
    texts = [genCabal nPkgs i k | i <- majors, k <- [0 .. nVersions - 1]]
    parsed = [parseOne t | t <- texts]
    entries =
      [ (unPackageName (pkgName pid), pkgVersion pid, sort (gpdDeps g))
      | g <- parsed
      , let pid = package (packageDescription g)
      ]
