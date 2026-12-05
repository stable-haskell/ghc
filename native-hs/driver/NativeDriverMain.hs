-- SPDX-License-Identifier: Apache-2.0
-- | Installed native compiler CLI entry: argv into 'PipelineRequest'.
--
-- PROTOTYPE JSTG-only wiring toward the installed native CLI\/JAR path
-- (Goals 0029\/0030 direction) -- explicitly NOT an installed user
-- compiler: it does not version-bind the frontend, does not vet
-- @--frontend-args@, and trusts the operator-supplied tool paths below.
-- It adds argv handling and exit codes only -- no new validation, no
-- new crypto, no new spawn machinery:
--
-- * discovery\/integrity\/admission\/binding\/freshness\/supervised run\/
--   bounded read\/full validation\/atomic publish are all 'Pipeline';
-- * the consumed schema is BOUND before parse\/use: the @--schema@
--   file must be byte-identical to the discovered installed validator
--   schema ('InstalledLayout.validatorSchema'), whose recomputed digest
--   must equal the pinned 'schemaSha256' (mirroring the live harness
--   warm-hash check); an alternate file without matching bytes refuses.
--   No caller hash assertion is accepted as proof -- without this, a
--   real frontend output could be validated against a weakened
--   alternate schema while borrowing the installed digest.
-- * the consumed schema text passes the established
--   'CanonicalValidate' size\/depth preflight BEFORE the recursive
--   'parseJson' sees it (bounded bytes alone do not bound depth).
-- * digests come from the operator-supplied @sha256sum@ tool executed
--   through qualified 'SupervisedCapture'; Haskell only transports and
--   parses the one-line ASCII output. The @--sha256sum@\/@--supervisor@
--   paths are operator-trusted prototype inputs (relative\/unresolvable
--   refused downstream by the supervisor argv gate); their pinning is
--   the operator's, NOT proven here. The provider recomputes a digest
--   per file per run (no manifest cache), but that alone does not make
--   the tool pinned-by-construction.
--
-- Exit codes: 0 admitted+published; 1 pipeline refusal (evidence on
-- stderr); 2 caller usage\/input\/environment failure. Genuine async
-- cancels propagate: nothing here catches 'SomeException', so a killed
-- caller stays killed (matching 'Pipeline.runPipeline').
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14
-- @-Wall -Werror@ typecheck, argv-parse\/refusal check legs, and the
-- exact @-i@ search-path wiring are owed to a Root strict window; no
-- GHC\/java\/build launch happened here (Root holds the heavy lease
-- for the live Pipeline qualification). Pinned GHC 9.14,
-- base\/directory\/filepath\/unix plus the committed sibling modules
-- (imported read-only, never edited).
module Main where

import DriverBinding (bindSchemaFile, installedSchemaOf, shaProvider)
import InstalledResources (DigestProvider, discoverInstalledResources)
import Jstg.Json (JVal)
import Pipeline
  ( PipelineRequest (..)
  , PipelineSuccess (..)
  , defaultMaxJstgBytes
  , runPipeline
  )
import ProcAdapter (SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..))
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

-- | Parsed operator invocation. Every tool path is caller-bound; this
-- module resolves nothing and defaults no provider.
data CliOpts = CliOpts
  { optHome :: !(Maybe FilePath)
  , optSchema :: !FilePath
  , optSupervisor :: !FilePath
  , optFrontend :: !FilePath
  , optFrontendArgs :: ![String]
  , optJstgOut :: !FilePath
  , optPublish :: !FilePath
  , optSha256sum :: !FilePath
  , optMaxJstgBytes :: !Integer
  , optTimeoutSecs :: !Double
  , optCpuSecs :: !Double
  , optCaps :: !CaptureCaps
  } deriving (Eq, Show)

-- | Provider constructor from CLI options (shared implementation in
-- 'DriverBinding').
mkProvider :: CliOpts -> DigestProvider
mkProvider opts =
  shaProvider (optSupervisor opts) (optSha256sum opts) (optTimeoutSecs opts) (optCpuSecs opts)

-- | Bind the consumed schema (shared implementation in
-- 'DriverBinding').
bindSchema :: CliOpts -> DigestProvider -> FilePath -> IO (Either String JVal)
bindSchema opts = bindSchemaFile (optMaxJstgBytes opts) (optSchema opts)

-- | Usage text naming every required flag.
--
-- B3: 'ShowS' composition instead of a left-nested (++) spine.
-- See Note [B3 Native Driver Remaining Perf].
usage :: String -> String
usage prog =
  ("usage: " ++)
    . (prog ++)
    . (" --home H --schema S --supervisor SV --frontend F" ++)
    . (" --jstg-out J --publish P --sha256sum E" ++)
    . (" [--max-jstg-bytes N] [--timeout S] [--cpu S]" ++)
    . (" [--cap-stdout N --drain-stdout N --cap-stderr N --drain-stderr N]" ++)
    . (" [-- FEARGS...]" ++)
    $ ""

-- | Parse argv. Everything after a literal "--" element is frontend
-- arguments; without "--" the frontend takes no arguments.
parseOpts :: [String] -> Either String CliOpts
parseOpts argv = go argv emptyOpts
  where
    emptyOpts :: CliOpts
    emptyOpts =
      CliOpts
        { optHome = Nothing
        , optSchema = ""
        , optSupervisor = ""
        , optFrontend = ""
        , optFrontendArgs = []
        , optJstgOut = ""
        , optPublish = ""
        , optSha256sum = ""
        , optMaxJstgBytes = defaultMaxJstgBytes
        , optTimeoutSecs = 600
        , optCpuSecs = 60
        , optCaps =
            CaptureCaps
              { capStdout = 1048576
              , drainStdout = 1048576
              , capStderr = 1048576
              , drainStderr = 1048576
              }
        }
    go :: [String] -> CliOpts -> Either String CliOpts
    go [] opts = finish opts
    go ("--" : rest) opts = finish (opts {optFrontendArgs = rest})
    go ("--home" : v : rest) opts = go rest (opts {optHome = Just v})
    go ("--schema" : v : rest) opts = go rest (opts {optSchema = v})
    go ("--supervisor" : v : rest) opts = go rest (opts {optSupervisor = v})
    go ("--frontend" : v : rest) opts = go rest (opts {optFrontend = v})
    go ("--jstg-out" : v : rest) opts = go rest (opts {optJstgOut = v})
    go ("--publish" : v : rest) opts = go rest (opts {optPublish = v})
    go ("--sha256sum" : v : rest) opts = go rest (opts {optSha256sum = v})
    go ("--max-jstg-bytes" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {optMaxJstgBytes = n})
        _ -> Left ("--max-jstg-bytes needs a positive integer, got: " ++ v)
    go ("--timeout" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {optTimeoutSecs = n})
        _ -> Left ("--timeout needs positive seconds, got: " ++ v)
    go ("--cpu" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {optCpuSecs = n})
        _ -> Left ("--cpu needs positive seconds, got: " ++ v)
    go ("--cap-stdout" : v : rest) opts = intCap v (\n caps -> caps {capStdout = n}) opts rest
    go ("--drain-stdout" : v : rest) opts = intCap v (\n caps -> caps {drainStdout = n}) opts rest
    go ("--cap-stderr" : v : rest) opts = intCap v (\n caps -> caps {capStderr = n}) opts rest
    go ("--drain-stderr" : v : rest) opts = intCap v (\n caps -> caps {drainStderr = n}) opts rest
    go (flag : _) _ = Left ("unknown or incomplete flag: " ++ flag)
    intCap :: String -> (Int -> CaptureCaps -> CaptureCaps) -> CliOpts -> [String] -> Either String CliOpts
    intCap v set opts rest =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {optCaps = set n (optCaps opts)})
        _ -> Left ("capture bound needs a positive integer, got: " ++ v)
    finish :: CliOpts -> Either String CliOpts
    finish opts
      | null (optSchema opts) = Left "missing --schema"
      | null (optSupervisor opts) = Left "missing --supervisor"
      | null (optFrontend opts) = Left "missing --frontend"
      | null (optJstgOut opts) = Left "missing --jstg-out"
      | null (optPublish opts) = Left "missing --publish"
      | null (optSha256sum opts) = Left "missing --sha256sum"
      | otherwise = Right opts

-- | Run one installed compilation: discover, bind schema, pipeline
-- through, receipt out. Discovery or schema-binding failure is caller
-- usage (exit 2); only a run pipeline refusal is exit 1.
runCli :: CliOpts -> IO ExitCode
runCli opts = do
  disco <- discoverInstalledResources (optHome opts)
  case disco of
    Left refusal -> do
      hPutStrLn stderr ("install undiscoverable: " ++ show refusal)
      return (ExitFailure 2)
    Right resources -> do
      let provider = mkProvider opts
      schema <- bindSchema opts provider (installedSchemaOf resources)
      case schema of
        Left why -> do
          hPutStrLn stderr why
          return (ExitFailure 2)
        Right val -> do
          let req =
                PipelineRequest
                  { plHome = optHome opts
                  , plDigestProvider = Just provider
                  , plFrontend =
                      SupervisedRequest
                        (optSupervisor opts)
                        (optFrontend opts)
                        (optFrontendArgs opts)
                        (optTimeoutSecs opts)
                        (optCpuSecs opts)
                        (optTimeoutSecs opts)
                  , plCaps = optCaps opts
                  , plJstgOut = optJstgOut opts
                  , plMaxJstgBytes = optMaxJstgBytes opts
                  , plSchema = val
                  , plPublish = optPublish opts
                  -- Follow-up: stage a per-stage compiler policy for
                  -- the direct frontend child here (same discipline
                  -- as runStagedPipeline); until then this entry
                  -- launches unsandboxed and must not be presented
                  -- as policy-covered.
                  , plStagePolicy = Nothing
                  }
          outcome <- runPipeline req
          case outcome of
            Left failure -> do
              hPutStrLn stderr ("pipeline refused: " ++ show failure)
              return (ExitFailure 1)
            Right success -> do
              hPutStrLn stdout ("published " ++ psPublish success ++ " " ++ show (psJstgBytes success) ++ "B via " ++ psTool success)
              return ExitSuccess

-- | Entry point.
main :: IO ()
main = do
  argv <- getArgs
  prog <- getProgName
  case parseOpts argv of
    Left why -> do
      hPutStrLn stderr why
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right opts -> runCli opts >>= exitWith
