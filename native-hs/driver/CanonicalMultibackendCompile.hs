-- SPDX-License-Identifier: Apache-2.0
-- | Canonical multi-backend ahead-of-time compiler (@Track F@ slice).
--
-- Compiles one canonical @benchmarks\/suite\/@ @.hs@ program (plus its
-- @BenchmarkHarness@ support module) through the real in-tree pipeline:
--
-- @GHC 9.14 -> StgToMstg -> MstgLint -> MstgOpt -> CilDllWriter \/ MstgToWasmGc \/ Bitstream@
--
-- via 'InTreeMstgPipeline.compileHsToMstg' (which runs the STG export,
-- per-module 'MstgLint', and the default 6-pass 'MstgOpt' pipeline) and
-- then merges every home module into one closed link unit
-- ('mergeForLink') and emits runnable @.dll@ \/ @.wasm@ \/ @.bc@ bytes
-- ('emitDllEntry' \/ 'emitWasmSmart' \/ 'emitBcBytes').
--
-- This module owns no lowering: it only wires the shared pipeline. It
-- stays disjoint from @native-hs\/mstg@ and
-- @native-hs\/mstg\/MstgOpt.hs@ (callers, never copies).
--
-- Exit status: @0@ success; @2@ usage error; @3@ honest
-- @unsupported-canonical-gap@ (the canonical source uses a feature the
-- target refuses; machine-readable @CANONICAL_COMPILE_UNSUPPORTED@
-- line on stdout); @1@ any other failure.
module Main (main) where

import Control.Monad (when)
import Data.List (isPrefixOf)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (dropExtension, takeDirectory)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing)

import CilDllWriter (writeRuntimeConfig)
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig (..)
  , InTreeTarget (..)
  , compileHsToMstg
  , defaultInTreeConfig
  , emitBcBytes
  , emitDllEntry
  , emitWasmSmart
  , mergeForLink
  )
import StgMultiTargetPipeline (countRenamed, disambiguateTopBinders)

-- | Parsed driver flags.
data CanOpts = CanOpts
  { coTarget :: InTreeTarget
  , coTargetName :: String
  , coSource :: FilePath
  , coHarnessDir :: FilePath
  , coOut :: FilePath
  , coWorkDir :: FilePath
  , coEntry :: String
  , coGhcArgs :: [String]
  , coNoVerifyCommute :: Bool
  , coLibdir :: Maybe FilePath
  } deriving (Eq, Show)

defaultCanOpts :: CanOpts
defaultCanOpts = CanOpts
  { coTarget = TargetClr10
  , coTargetName = "clr"
  , coSource = ""
  , coHarnessDir = ""
  , coOut = ""
  , coWorkDir = ""
  , coEntry = "main"
  , coGhcArgs = []
  , coNoVerifyCommute = False
  , coLibdir = Nothing
  }

-- | Exactly the Track F target spellings (fail closed; the in-tree
-- @jvm25@\/@clr10@ aliases are refused so receipts always name the WO
-- target).
parseCanTarget :: String -> Either String (InTreeTarget, String)
parseCanTarget name = case name of
  "clr" -> Right (TargetClr10, name)
  "wasmgc" -> Right (TargetWasmGc, name)
  "llvm-pb" -> Right (TargetLlvmPhaseB, name)
  _ -> Left ("unknown --target: " ++ name ++ " (want clr|wasmgc|llvm-pb)")

-- | Parse flags; unknown flags are refused (fail closed, never defaulted).
parseCanOpts :: [String] -> Either String CanOpts
parseCanOpts = go defaultCanOpts
  where
    go opts [] = Right opts
    go opts ("--target" : v : rest) = case parseCanTarget v of
      Right (t, n) -> go (opts {coTarget = t, coTargetName = n}) rest
      Left err -> Left err
    go opts ("--source" : v : rest) = go (opts {coSource = v}) rest
    go opts ("--harness-dir" : v : rest) = go (opts {coHarnessDir = v}) rest
    go opts ("--out" : v : rest) = go (opts {coOut = v}) rest
    go opts ("--workdir" : v : rest) = go (opts {coWorkDir = v}) rest
    go opts ("--entry" : v : rest) = go (opts {coEntry = v}) rest
    go opts ("--ghc-arg" : v : rest) = go (opts {coGhcArgs = v : coGhcArgs opts}) rest
    go opts ("--no-verify-commute" : rest) = go (opts {coNoVerifyCommute = True}) rest
    go opts ("--libdir" : v : rest) = go (opts {coLibdir = Just v}) rest
    go _ (flag : _)
      | "--" `isPrefixOf` flag = Left ("unknown flag: " ++ flag)
      | otherwise = Left ("unexpected positional argument: " ++ flag)

checkCanOpts :: CanOpts -> Either String CanOpts
checkCanOpts opts
  | null (coSource opts) = Left "missing required --source <Main.hs>"
  | null (coHarnessDir opts) = Left "missing required --harness-dir <dir>"
  | null (coOut opts) = Left "missing required --out <artifact>"
  | null (coWorkDir opts) = Left "missing required --workdir <dir>"
  | otherwise = Right opts

usage :: String -> String
usage prog =
  "usage: " ++ prog ++ " --target clr|wasmgc|llvm-pb --source Main.hs\n"
  ++ "       --harness-dir benchmarks/harness --out OUT --workdir DIR\n"
  ++ "       [--entry main] [--ghc-arg ARG]... [--libdir DIR] [--no-verify-commute]"

-- | Report an honest pipeline/backend refusal on stdout for machine
-- parsing, with detail on stderr for humans.
reportUnsupported :: String -> String -> IO a
reportUnsupported stage reason = do
  putStrLn ("CANONICAL_COMPILE_UNSUPPORTED stage=" ++ stage ++ " reason=" ++ flat reason)
  hPutStrLn stderr ("canonical-multibackend-compile: unsupported-canonical-gap at " ++ stage ++ ": " ++ reason)
  exitWith (ExitFailure 3)
  where
    flat = map (\c -> if c == '\n' then ' ' else c)

main :: IO ()
main = do
  prog <- getProgName
  argv <- getArgs
  case parseCanOpts argv >>= checkCanOpts of
    Left err -> do
      hPutStrLn stderr ("canonical-multibackend-compile: " ++ err)
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right opts -> runCompile opts

runCompile :: CanOpts -> IO ()
runCompile opts = do
  let workDir = coWorkDir opts
      baseCfg = defaultInTreeConfig workDir
      cfg = baseCfg
        { itcLibdir = coLibdir opts
        , itcTarget = coTarget opts
        , itcEntry = coEntry opts
        -- Note [B3 Native Driver Boot Perf]: @--ghc-arg@ values
        -- accumulate by cons and reverse exactly once here (linear
        -- in the flag count); the old risk was a per-flag @(++)@.
        , itcGhcArgs = ["-O2", "-i" ++ coHarnessDir opts, "-i" ++ takeDirectory (coSource opts)]
            ++ reverse (coGhcArgs opts)
        , itcVerifyCommute = not (coNoVerifyCommute opts)
        }
  hPutStrLn stderr ("canonical-multibackend-compile: target=" ++ coTargetName opts
    ++ " source=" ++ coSource opts
    ++ " entry=" ++ coEntry opts)
  eres <- compileHsToMstg cfg [coSource opts]
  case eres of
    Left errs ->
      reportUnsupported "pipeline" errs
    Right [] ->
      reportUnsupported "pipeline" "no home modules captured"
    Right mods -> do
      let bodies = map cmOptimized mods
          -- See Note [Canonical Worker Disambiguation].
          disambiguated = disambiguateTopBinders (coEntry opts) bodies
          renamed = countRenamed bodies disambiguated
      case mergeForLink True (coEntry opts) disambiguated of
        Left err -> reportUnsupported "link" err
        Right linked -> do
          ebytes <- case coTarget opts of
            TargetClr10 -> pure (emitDllEntry linked (coEntry opts))
            TargetWasmGc -> pure (emitWasmSmart linked (coEntry opts))
            TargetLlvmPhaseB -> pure (emitBcBytes linked (coEntry opts))
            TargetJvm25 -> pure (Left "canonical-multibackend-compile: jvm25 is not a Track F target (want clr|wasmgc|llvm-pb)")
          case ebytes of
            Left err -> reportUnsupported "emit-target" err
            Right bytes -> do
              createDirectoryIfMissing True (takeDirectory (coOut opts))
              BS.writeFile (coOut opts) bytes
              -- The host resolves the framework sidecar from the
              -- assembly stem (@foo.dll@ pairs with
              -- @foo.runtimeconfig.json@), so the extension is
              -- dropped before appending the sidecar suffix.
              when (coTarget opts == TargetClr10) $
                writeFile (dropExtension (coOut opts) ++ ".runtimeconfig.json")
                  (writeRuntimeConfig "CanonicalMultibackend")
              when (BS.length bytes == 0) $ do
                hPutStrLn stderr "canonical-multibackend-compile: emitted empty artifact"
                exitWith (ExitFailure 1)
              putStrLn ("CANONICAL_COMPILE_OK target=" ++ coTargetName opts
                ++ " modules=" ++ show (length mods)
                ++ " renamed=" ++ show renamed
                ++ " out=" ++ coOut opts
                ++ " bytes=" ++ show (BS.length bytes))

-- ---------------------------------------------------------------------------
-- Canonical worker disambiguation (shared implementation)
-- ---------------------------------------------------------------------------

-- Note [Canonical Worker Disambiguation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This driver disambiguates the link unit via the shared
-- 'disambiguateTopBinders' (imported from 'StgMultiTargetPipeline':
-- single entry resolution, lexical shadowing, @(unit, module,
-- unique)@ qualification) before 'mergeForLink', then links with
-- @-dmstg-lint@ on. The forensic @renamed=@ count comes from the
-- shared 'countRenamed'.
