{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 10: ghc-api-core-lint (Layer 2) driver.
-- Generates a deterministic corpus of synthetic Haskell modules
-- (arithmetic/ADT/fold-heavy code with cross-module imports), stages
-- them to a fresh scratch directory, and drives the pinned -package ghc
-- API through parse, typecheck and desugar to Core for every module.
-- The resulting Core is folded by CoreFoldLint (binder/expression
-- counts, nesting depth) with a fail-closed structural lint, and the
-- corpus digest feeds the shared BenchmarkHarness checksum.
-- The GHC libdir resolves from --ghc-libdir, then $GHC_LIBDIR, then
-- ghc --print-libdir on PATH; without any of those the run fails with
-- a diagnostic instead of silently using a wrong top dir.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Control.Exception (SomeException, catch)
import Control.Monad (void)
import CoreFoldLint (CoreStats (..), emptyStats, foldBinds, lintStats)
import Data.Char (isSpace)
import Data.List (sort)
import Data.Word (Word64)
import GHC
import GHC.Unit.Module.ModGuts (ModGuts (..))
import SyntheticHaskellGen (fileNameFor, genModule, moduleNameFor)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.Process (readProcess)

-- | Trim ASCII whitespace from both ends (total).
trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Fallback handler: a failing `ghc --print-libdir` probe means "absent".
printLibdirFailed :: SomeException -> IO String
printLibdirFailed _ = pure ""

-- | Resolve the GHC libdir (top dir) for runGhc: explicit --ghc-libdir
-- wins, then $GHC_LIBDIR, then `ghc --print-libdir` on PATH.
resolveLibdir :: Params -> IO FilePath
resolveLibdir params =
  case lookup "ghc-libdir" (pExtra params) of
    Just d -> pure d
    Nothing -> do
      menv <- lookupEnv "GHC_LIBDIR"
      case menv of
        Just d | not (null (trim d)) -> pure (trim d)
        _ -> do
          probed <- catch (fmap trim (readProcess "ghc" ["--print-libdir"] "")) printLibdirFailed
          if null probed
            then error "ghc-api-core-lint: cannot resolve GHC libdir (pass --ghc-libdir, set GHC_LIBDIR, or put ghc on PATH)"
            else pure probed

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

-- | Run the full GHC API pipeline over the staged corpus in one fresh
-- session, returning the folded Core stats. Any parse, typecheck,
-- desugar or load failure throws and fails the iteration closed.
runPipeline :: FilePath -> FilePath -> Int -> IO CoreStats
runPipeline libdir stageDir nMods =
  runGhc (Just libdir) $ do
    d0 <- getSessionDynFlags
    let d1 =
          d0
            { ghcMode = CompManager
            , ghcLink = NoLink
            , backend = noBackend
            , importPaths = [stageDir]
            }
    void (setSessionDynFlags d1)
    tgts <- mapM (\i -> guessTarget (stageDir ++ "/" ++ fileNameFor i) Nothing Nothing) [0 .. nMods - 1]
    setTargets tgts
    flag <- load LoadAllTargets
    case flag of
      Failed -> error "ghc-api-core-lint: GHC API load failed"
      Succeeded -> pure ()
    mg <- getModuleGraph
    let ours =
          filter
            (\ms -> moduleNameString (ms_mod_name ms) `elem` wantNames)
            (mgModSummaries mg)
        wantNames = map moduleNameFor [0 .. nMods - 1]
        gotNames = sort (map (moduleNameString . ms_mod_name) ours)
    if gotNames /= sort wantNames
      then error ("ghc-api-core-lint: module graph mismatch: " ++ show gotNames)
      else pure ()
    per <- mapM processSummary ours
    pure (foldl addStats emptyStats per)
  where
    processSummary :: ModSummary -> Ghc CoreStats
    processSummary ms = do
      pm <- parseModule ms
      tm <- typecheckModule pm
      dm <- desugarModule tm
      pure (foldBinds (mg_binds (dm_core_module dm)))
    addStats :: CoreStats -> CoreStats -> CoreStats
    addStats a b =
      CoreStats
        { stBinds = stBinds a + stBinds b
        , stNodes = stNodes a + stNodes b
        , stApps = stApps a + stApps b
        , stLams = stLams a + stLams b
        , stLets = stLets a + stLets b
        , stCases = stCases a + stCases b
        , stCasts = stCasts a + stCasts b
        , stTicks = stTicks a + stTicks b
        , stAlts = stAlts a + stAlts b
        , stDepth = max (stDepth a) (stDepth b)
        }

kernel :: FilePath -> FilePath -> Int -> Int -> IO Int
kernel libdir stageDir nMods seed = do
  mapM_ (\i -> writeFile (stageDir ++ "/" ++ fileNameFor i) (genModule seed i)) [0 .. nMods - 1]
  stats <- runPipeline libdir stageDir nMods
  case lintStats stats of
    bad : _ -> error ("ghc-api-core-lint: Core lint violation: " ++ bad)
    [] -> pure ()
  let acc :: Word64
      acc =
        foldl
          mix
          0
          [ nMods
          , seed
          , stBinds stats
          , stNodes stats
          , stApps stats
          , stLams stats
          , stLets stats
          , stCases stats
          , stCasts stats
          , stTicks stats
          , stAlts stats
          , stDepth stats
          ]
  pure (fromIntegral (maskResult acc))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nMods = getParam params "modules" 40 4
  libdir <- resolveLibdir params
  tmp <- getTemporaryDirectory
  let stageDir = tmp ++ "/ghc-api-core-lint-stage-" ++ show nMods
  createDirectoryIfMissing True stageDir
  pure (kernel libdir stageDir nMods)

main :: IO ()
main = runBenchmark "ghc-api-core-lint" prepare
