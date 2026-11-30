-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native zero-Python declarative toolchain driver (alpha.1).
--
-- This command is the self-hosted counterpart of
-- @scripts\/alpha1_toolchain_plan.py@: it resolves the same fixed
-- per-target tool rows from 'PlatformToolchain' and renders the same
-- @(\"key\", \"value\")@ settings text, with no probing, no subprocess,
-- and no Python at build or run time (INV-COMP-006). Downstream native
-- consumers link the RTS-free @liblink.a@ archive with the @ar@\/@ranlib@
-- words this driver reports for their triple (see Note [Static archive
-- link path] in @native-hs\/driver\/liblink\/Makefile@).
--
-- Note [Native toolchain driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Byte parity with the Python oracle is load-bearing: the triad
-- (@tests\/foundation\/test_alpha1_toolchain_driver_triad.py@) diffs
-- this binary's @--emit-settings@ output against
-- @alpha1_toolchain_plan.py --emit-settings@ for every supported triple.
-- Keep 'emitSettings' key order sorted and the line format
-- @(\"key\", \"value\")@ exactly; unknown triples fail closed on stderr
-- with a non-zero exit, never a guessed default.
module Main (main) where

import Data.List (intercalate, sort)
import PlatformToolchain
  ( ToolchainFailure (..)
  , ToolchainPlan (..)
  , resolvePlan
  , supportedTriples
  , validatePlan
  )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Fail closed with a diagnostic on stderr and a non-zero exit.
die :: String -> IO a
die msg = hPutStrLn stderr ("alpha1-toolchain: " ++ msg) >> exitFailure

-- | Render a refusal deterministically (every constructor named).
renderFailure :: ToolchainFailure -> String
renderFailure (UnknownTriple triple) = "unknown target triple " ++ show triple
renderFailure (RefusedOverride key) = "refusing override of " ++ show key
renderFailure (InvalidPlan reason) = "invalid plan: " ++ reason

-- | Render a plan in the oracle settings-text form: @(\"key\", \"value\")@
-- lines in sorted-key order with a trailing newline (see Note [Native
-- toolchain driver]).
emitSettings :: ToolchainPlan -> String
emitSettings plan = unlines (map renderLine (sort fields))
  where
    fields :: [(String, String)]
    fields =
      [ ("ar", planAr plan)
      , ("c-compiler", planCc plan)
      , ("c-linker", planLd plan)
      , ("cxx-compiler", planCxx plan)
      , ("cxx-runtime-libs", intercalate ";" (planCxxLibs plan))
      , ("merge-objs", planMergeObjs plan)
      , ("nm", planNm plan)
      , ("ranlib", planRanlib plan)
      , ("readelf", planReadelf plan)
      , ("target-triple", planTriple plan)
      ]
    renderLine :: (String, String) -> String
    renderLine (key, value) = "(\"" ++ key ++ "\", \"" ++ value ++ "\")"

-- | Parsed command line (total pure parse; refusals are 'Left').
data Command = ListTargets | EmitSettings String

-- | Parse @argv@ without I/O, spawning, or guessing.
parseCommand :: [String] -> Either String Command
parseCommand ["--list-targets"] = Right ListTargets
parseCommand ["--emit-settings", triple] = Right (EmitSettings triple)
parseCommand [] = Left "usage: alpha1-toolchain --list-targets | --emit-settings TRIPLE"
parseCommand (first : rest) =
  Left ("unknown arguments: " ++ unwords (first : rest))

-- | Print every supported triple in canonical sorted order.
runListTargets :: IO ()
runListTargets = mapM_ putStrLn (sort supportedTriples)

-- | Resolve, validate, then emit one triple's settings text.
runEmit :: String -> IO ()
runEmit triple =
  case resolvePlan triple of
    Left failure -> die (renderFailure failure)
    Right plan ->
      case validatePlan plan of
        Left failure -> die (renderFailure failure)
        Right valid -> putStr (emitSettings valid)

main :: IO ()
main = do
  args <- getArgs
  case parseCommand args of
    Right ListTargets -> runListTargets
    Right (EmitSettings triple) -> runEmit triple
    Left msg -> die msg
