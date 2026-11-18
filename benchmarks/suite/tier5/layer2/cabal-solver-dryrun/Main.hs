{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2).
-- Parses generated realistic .cabal package descriptions with real
-- Cabal-syntax (parseGenericPackageDescription) and runs an offline
-- backtracking dependency solver with conflict-set learning over the
-- parsed package index snapshot. Dependency collection walks every
-- conditional branch (a documented over-approximation for the dry run).
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.ByteString.Char8 as BSC
import Data.List (sort)
import qualified Data.Map.Strict as Map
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
import Distribution.Types.VersionRange (VersionRange)
import Distribution.Version (Version, mkVersion, versionNumbers, withinRange)

nVersions :: Int
nVersions = 3

type DependencyOf = (String, VersionRange)

-- Description generation -------------------------------------------------------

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

-- Parsing with real Cabal-syntax ------------------------------------------------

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

-- Offline backtracking solver with conflict-set learning -------------------------
--
-- Chronological backtracking over packages in index order, newest versions
-- first, with forward checking (every dependency must admit at least one
-- index or environment version) and learned nogoods: each failed candidate
-- records its exact conflict signature, and exact repeats are pruned.

type Assignment = Map.Map String Version

type Nogood = (String, String, String)

-- Pinned compiler environment for external (non-index) dependencies.
envVersion :: String -> Maybe Version
envVersion "base" = Just (mkVersion [4, 22, 0, 0])
envVersion _ = Nothing

consistent :: Map.Map String [Version] -> Map.Map (String, Version) [DependencyOf] -> Assignment -> String -> Version -> Bool
consistent versions depMap assign pkg v =
  all depOk (Map.findWithDefault [] (pkg, v) depMap)
  where
    depOk (name, range)
      | name == pkg = withinRange v range
      | otherwise =
          case Map.lookup name assign of
            Just w -> withinRange w range
            Nothing ->
              case Map.lookup name versions of
                Just vs -> any (`withinRange` range) vs
                Nothing ->
                  case envVersion name of
                    Just w -> withinRange w range
                    Nothing -> False

sigOf :: String -> Version -> Assignment -> Nogood
sigOf pkg v assign = (pkg, show v, show (sort (Map.toList assign)))

solve :: [String] -> Map.Map String [Version] -> Map.Map (String, Version) [DependencyOf] -> Either String (Assignment, Int)
solve order versions depMap = go order Map.empty []
  where
    go [] assign learned = Right (assign, length learned)
    go (pkg : rest) assign learned = tryVers (reverse (sort (Map.findWithDefault [] pkg versions))) learned
      where
        tryVers [] _ = Left ("cabal-solver-dryrun: no version for " ++ pkg)
        tryVers (v : vs) learned1
          | sigOf pkg v assign `elem` learned1 = tryVers vs learned1
          | consistent versions depMap assign pkg v =
              case go rest (Map.insert pkg v assign) learned1 of
                Right ok -> Right ok
                Left _ -> tryVers vs (sigOf pkg v assign : learned1)
          | otherwise = tryVers vs (sigOf pkg v assign : learned1)

verify :: Map.Map (String, Version) [DependencyOf] -> Assignment -> Bool
verify depMap assign =
  all okPkg (Map.toList assign)
  where
    okPkg (pkg, v) = all (okDep pkg v) (Map.findWithDefault [] (pkg, v) depMap)
    okDep pkg v (name, range)
      | name == pkg = withinRange v range
      | otherwise =
          case Map.lookup name assign of
            Just w -> withinRange w range
            Nothing -> maybe False (`withinRange` range) (envVersion name)

-- Kernel -------------------------------------------------------------------------

kernel :: Int -> Int -> Int
kernel nPkgs seed =
  let majors = [0 .. nPkgs - 1]
      texts = [genCabal nPkgs i k | i <- majors, k <- [0 .. nVersions - 1]]
      parsed = [parseOne t | t <- texts]
      entries =
        [ (unPackageName (pkgName pid), pkgVersion pid, sort (gpdDeps g))
        | g <- parsed
        , let pid = package (packageDescription g)
        ]
      namesOk = sort (map (\(n, _, _) -> n) entries) == sort ["pkg-p" ++ show i | i <- majors, _ <- [0 .. nVersions - 1]]
      versions = Map.fromListWith (++) [(n, [v]) | (n, v, _) <- entries]
      depMap = Map.fromList [((n, v), ds) | (n, v, ds) <- entries]
      order = sort (Map.keys versions)
   in if not namesOk || length entries /= nPkgs * nVersions
        then error "cabal-solver-dryrun: package snapshot mismatch"
        else case solve order versions depMap of
               Left e -> error e
               Right (assign, nConf) ->
                 if Map.size assign /= nPkgs || not (verify depMap assign)
                   then error "cabal-solver-dryrun: assignment verification failed"
                   else
                     let digest = foldl' (\a (p, v) -> mix a (length p + sum (versionNumbers v))) 0 (Map.toList assign)
                         !_ = seed
                      in fromIntegral (maskResult (mix digest (fromIntegral (nConf + nPkgs))))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = getParam params "packages" 500 25
      !_ = n
  pure (\seed -> pure $! kernel n seed)

main :: IO ()
main = runBenchmark "cabal-solver-dryrun" prepare
