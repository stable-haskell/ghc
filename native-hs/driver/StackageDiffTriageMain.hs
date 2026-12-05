-- SPDX-License-Identifier: Apache-2.0
-- | @stackage-diff-triage@: Wave 4 differential @test-suite@ stanza runner.
-- Runs one @exitcode-stdio-1.0@ binary natively and one target-backend
-- binary under identical fixed seeds, compares the legs with
-- 'compareDiffTriage', and writes deterministic @diff-triage.json@,
-- @DIFF-TRIAGE.md@ (plus @reproducer.sh@ on divergence) into @--out@.
--
-- Exit status: @0@ on PASS agreement, @1@ on classified divergence (fail
-- closed with the root-cause bucket and reproducer artifact), @2@ on
-- usage errors. No network, no Python, boot libraries only.
--
-- Note [B3 Stackage Driver Perf]
--   Option parsing is already a single-pass strict 'Map' fold
--   (O(N log N), no repeated linear scans) and legs reuse the
--   'ShowS'-based JSON emitters from 'StackageDiffTriage'; this
--   module pins that shape with the shared module notes. Zero new
--   flags, byte-identical reports.
module Main (main) where

import qualified Data.Map.Strict as Map
import Data.List (isPrefixOf)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import StackageDiffTriage
  ( DiffComparison (..)
  , TriageClass (..)
  , compareDiffTriage
  , emitDiffComparisonJson
  , emitDiffTriageMarkdown
  , pruneUnsupported
  , triageLabel
  )
import StackageTestRunner (LegResult (..), TestEnv (..), defaultTestEnv, runLeg)

-- | Parse @--key value@ \/ @--flag@ arguments (same shape as the campaign
-- binaries so driver wiring stays uniform).
parseOpts :: Map.Map String String -> [String] -> Map.Map String String
parseOpts m [] = m
parseOpts m (a:rest)
  | "--" `isPrefixOf` a =
      case break (== '=') (drop 2 a) of
        (k, '=':v) -> parseOpts (Map.insert k v m) rest
        (k, _) -> case rest of
          (v:vs)
            | not ("--" `isPrefixOf` v) -> parseOpts (Map.insert k v m) vs
            | otherwise -> parseOpts (Map.insert k "1" m) rest
          [] -> Map.insert k "1" m
  | otherwise = parseOpts m rest

opt :: Map.Map String String -> String -> String -> String
opt m k def = Map.findWithDefault def k m

readInt :: String -> Int -> Int
readInt s def = case reads s of
  [(n, "")] -> n
  _ -> def

usage :: String
usage =
  unlines
    [ "stackage-diff-triage: Wave 4 seeded differential test-suite runner"
    , "  --native-bin EXE --target-bin EXE --work DIR --out DIR"
    , "  [--package PKG] [--suite SUITE] [--seed SEED] [--timeout SECS]"
    ]

main :: IO ()
main = do
  args <- getArgs
  let m = parseOpts Map.empty args
      nativeBin = opt m "native-bin" ""
      targetBin = opt m "target-bin" ""
      work = opt m "work" ""
      out = opt m "out" ""
      pkg = opt m "package" "pkg"
      suite = opt m "suite" "suite"
      seed = opt m "seed" "42"
      timeoutSecs = readInt (opt m "timeout" "60") 60
  if null nativeBin || null targetBin || null work || null out
    then do
      hPutStrLn stderr usage
      exitWith (ExitFailure 2)
    else do
      createDirectoryIfMissing True (work </> "native")
      createDirectoryIfMissing True (work </> "target")
      createDirectoryIfMissing True out
      let base = defaultTestEnv work
          envN = base { teWorkDir = work </> "native", teTimeoutSecs = timeoutSecs, teSeed = seed }
          envT = base { teWorkDir = work </> "target", teTimeoutSecs = timeoutSecs, teSeed = seed }
      nat <- runLeg envN nativeBin []
      tgt <- runLeg envT targetBin []
      let cmp = compareDiffTriage (Just nat) (Just tgt) nativeBin targetBin seed
          js = emitDiffComparisonJson pkg suite cmp
          md = emitDiffTriageMarkdown pkg suite cmp (pruneUnsupported [(suite, "exitcode-stdio-1.0")])
      writeFile (out </> "diff-triage.json") (js ++ "\n")
      writeFile (out </> "DIFF-TRIAGE.md") md
      if dcClassification cmp == TriagePass
        then do
          putStrLn
            ("diff-triage: PASS native_rc=" ++ show (lrExit nat)
              ++ " target_rc=" ++ show (lrExit tgt))
          exitWith ExitSuccess
        else do
          writeFile (out </> "reproducer.sh") (reproScript pkg suite cmp)
          putStrLn
            ("diff-triage: DIVERGED classification=" ++ triageLabel (dcClassification cmp)
              ++ " native_rc=" ++ show (lrExit nat)
              ++ " target_rc=" ++ show (lrExit tgt))
          exitWith (ExitFailure 1)

-- | Minimal reproducer script: replays both seeded legs so a diverged
-- comparison can be re-executed byte-for-byte. Each leg tolerates a
-- nonzero exit (@|| true@) so the second leg always runs.
reproScript :: String -> String -> DiffComparison -> String
reproScript pkg suite cmp =
  unlines
    [ "#!/bin/sh"
    , "# SPDX-License-Identifier: Apache-2.0"
    , "# Wave 4 minimal reproducer: " ++ pkg ++ " " ++ suite
    , "# classification: " ++ triageLabel (dcClassification cmp)
    , dcRepro cmp ++ " || true"
    ]
