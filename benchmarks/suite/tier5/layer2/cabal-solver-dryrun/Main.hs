{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 8: cabal-solver-dryrun (Layer 2) driver.
-- Thin BenchmarkHarness driver: builds the parsed corpus, runs the
-- conflict-directed backjumping solver, renders the install plan, and
-- folds the plan digest. CLI: runBenchmark "cabal-solver-dryrun" with
-- getParam "packages" (full 500 / smoke 25); --smoke/--packages/--seed
-- conventions via BenchmarkHarness with --warmup/--iterations passthrough.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import CabalCorpusGen (buildCorpus, nVersions)
import ConflictBackjumpSolver (solve)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import InstallPlanRender (planDigest, planSummary, renderPlan)
import VersionConstraintSet (CorpusIndex (..), verify)

kernel :: Int -> Int -> Int
kernel nPkgs seed =
  let index = buildCorpus nPkgs
      entries = corpusEntries index
      majors = [0 .. nPkgs - 1]
      namesOk = sort (map (\(n, _, _) -> n) entries) == sort ["pkg-p" ++ show i | i <- majors, _ <- [0 .. nVersions - 1]]
   in if not namesOk || length entries /= nPkgs * nVersions
        then error "cabal-solver-dryrun: package snapshot mismatch"
        else case solve (corpusOrder index) index of
               Left e -> error e
               Right (assign, stats) ->
                 if Map.size assign /= nPkgs || not (verify index assign)
                   then error "cabal-solver-dryrun: assignment verification failed"
                   else
                     let plan = renderPlan assign index
                         (nSolved, nEdges) = planSummary assign index
                         digest = planDigest plan stats
                         !_ = seed
                      in fromIntegral (maskResult (mix digest (nSolved + nEdges)))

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
