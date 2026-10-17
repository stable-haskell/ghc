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

import BoundedInput (BoundedInput (..), readBoundedInput)
import qualified CanonicalValidate
import Capture (DrainOutcome (..))
import Data.Char (chr)
import InstalledResources
  ( DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , discoverInstalledResources
  , schemaSha256
  )
import Jstg.Json (JVal (..), parseJson)
import Pipeline
  ( PipelineRequest (..)
  , PipelineSuccess (..)
  , defaultMaxJstgBytes
  , runPipeline
  )
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  )
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)
import Validate (Verdict (..))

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

-- | Small fixed caps for the one-line digest runs: a complete sha256sum
-- line is ~100 bytes plus the supervisor terminal line; anything
-- capped, hit-bound, or undrained refuses loudly.
digestCaps :: CaptureCaps
digestCaps =
  CaptureCaps
    { capStdout = 4096
    , drainStdout = 4096
    , capStderr = 4096
    , drainStderr = 4096
    }

-- | Exact supervisor terminal marker observed on a clean tool run
-- (supervisor protocol; same marker the live harness requires on
-- stderr). A digest run counts only when stderr is EXACTLY this line:
-- anything else means the run did not reach the expected terminal.
supervisorTerminal :: String
supervisorTerminal = "supervisor: tool-terminal si_code si_status 1 0\n"

-- | Digest provider over the operator-supplied @sha256sum@: run
-- @sha256sum -- path@ through qualified supervised capture and take
-- the first whitespace-delimited token iff it is exactly 64 lowercase
-- hex characters. Acceptance needs the full conjunction: 'ProcOk',
-- BOTH streams fully drained to EOF with no cap, no hit drain bound
-- and no failure, plus the expected terminal on stderr. Anything less
-- is a 'Left' refusal string, which 'Pipeline' carries as an integrity
-- refusal. No hash is computed in Haskell. The @--@ separator keeps a
-- @-@-leading path from being option-interpreted.
shaProvider :: FilePath -> FilePath -> Double -> Double -> FilePath -> IO (Either String String)
shaProvider supervisor shaExe timeoutSecs cpuSecs path = do
  outcome <-
    runCaptured
      (SupervisedRequest supervisor shaExe ["--", path] timeoutSecs cpuSecs timeoutSecs)
      digestCaps
  case (coProc outcome, coStdout outcome, coStderr outcome) of
    (ProcOk, Right out, Right err)
      | doEOF out && doEOF err
      && not (doCapped out) && not (doCapped err)
      && not (doHitDrainBound out) && not (doHitDrainBound err)
      && map (chr . fromIntegral) (doKept err) == supervisorTerminal ->
        case words (map (chr . fromIntegral) (doKept out)) of
          (token : _)
            | length token == 64 && all (`elem` "0123456789abcdef") token ->
                return (Right token)
          _ -> return (Left ("sha256sum output malformed for " ++ path))
    _ -> return (Left ("sha256sum run incomplete for " ++ path ++ ": " ++ show outcome))

-- | Provider constructor from CLI options.
mkProvider :: CliOpts -> DigestProvider
mkProvider opts =
  shaProvider (optSupervisor opts) (optSha256sum opts) (optTimeoutSecs opts) (optCpuSecs opts)

-- | Installed schema file from discovered layout.
installedSchemaOf :: DiscoveredResources -> FilePath
installedSchemaOf disco = validatorSchema layout
  where
    layout :: InstalledLayout
    layout = discoveredLayout disco

-- | Bind the consumed schema BEFORE parse\/use, in this order:
--
-- 1. read the @--schema@ file bounded (unreadable refuses);
-- 2. read the discovered installed schema file bounded (unreadable refuses);
-- 3. require byte-identical contents -- an alternate file without
--    matching bytes refuses here, so a weakened schema can never be
--    validated while borrowing the installed digest;
-- 4. recompute the installed file's digest and require it to equal the
--    pinned 'schemaSha256' (live-harness warm-hash leg; computed, never
--    a caller assertion);
-- 5. run the established 'CanonicalValidate' size\/depth preflight over
--    the consumed text BEFORE the recursive 'parseJson' sees it.
--
-- Failure at any leg is a caller usage failure ('Left'), never a
-- pipeline stage refusal.
bindSchema :: CliOpts -> DigestProvider -> FilePath -> IO (Either String JVal)
bindSchema opts provider installedSchema = do
  consumed <- readBoundedInput (optMaxJstgBytes opts) (optSchema opts)
  case consumed of
    Left failure -> return (Left ("schema unreadable: " ++ show failure))
    Right got -> do
      installed <- readBoundedInput (optMaxJstgBytes opts) installedSchema
      case installed of
        Left failure ->
          return (Left ("installed schema unreadable: " ++ show failure))
        Right want
          | rawBytes got /= rawBytes want ->
              return
                (Left
                  ("schema file does not match the installed validator schema byte-for-byte; refusing alternate schema"))
          | otherwise -> do
              warm <- provider installedSchema
              case warm of
                Right digest | digest == schemaSha256 -> checkText (decodedText got)
                Right _ ->
                  return
                    (Left
                      ("installed schema digest does not match the pinned schema hash; refusing"))
                Left why ->
                  return (Left ("installed schema digest failed: " ++ why))
  where
    checkText :: String -> IO (Either String JVal)
    checkText text =
      case CanonicalValidate.validateCanonical text of
        Pass ->
          case parseJson text of
            Left err -> return (Left ("schema unparsable: " ++ err))
            Right val -> return (Right val)
        other ->
          return
            (Left
              ("schema text refused by canonical size/depth preflight: " ++ show other))

-- | Usage text naming every required flag.
usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " --home H --schema S --supervisor SV --frontend F"
    ++ " --jstg-out J --publish P --sha256sum E"
    ++ " [--max-jstg-bytes N] [--timeout S] [--cpu S]"
    ++ " [--cap-stdout N --drain-stdout N --cap-stderr N --drain-stderr N]"
    ++ " [-- FEARGS...]"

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
