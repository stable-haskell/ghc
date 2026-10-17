-- SPDX-License-Identifier: Apache-2.0
-- | Installed native compiler CLI entry: argv into 'PipelineRequest'.
--
-- This module connects the qualified pieces toward the installed native
-- CLI\/JAR path (Goals 0029\/0030 direction): it parses an operator
-- invocation, reads the caller-bound schema document through the frozen
-- 'BoundedInput' helper, builds the qualified-frontend 'SupervisedRequest',
-- and runs 'Pipeline.runPipeline'. It adds argv handling and exit codes
-- only -- no new validation, no new crypto, no new spawn machinery:
--
-- * discovery\/integrity\/admission\/binding\/freshness\/supervised run\/
--   bounded read\/full validation\/atomic publish are all 'Pipeline';
-- * digests come from the established pinned @sha256sum@ tool executed
--   through qualified 'SupervisedCapture'; Haskell only transports and
--   parses the one-line ASCII output (first token must be exactly 64
--   hex characters). A manifest-as-PASS provider is refused by
--   construction: every digest is recomputed per file per run.
-- * the schema document is read bounded ('readBoundedInput') and parsed
--   with 'Jstg.Json.parseJson'; unreadable\/unparsable schema is a
--   caller usage failure, never a pipeline refusal.
--
-- Exit codes: 0 admitted+published; 1 pipeline refusal (evidence on
-- stderr); 2 caller usage\/input failure. Genuine async cancels
-- propagate: nothing here catches 'SomeException', so a killed caller
-- stays killed (matching 'Pipeline.runPipeline').
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14
-- @-Wall -Werror@ typecheck plus the exact @-i@ search-path wiring are
-- owed to a Root strict window; no GHC\/java\/build launch happened
-- here (Root holds the heavy lease for the live Pipeline qualification).
-- Pinned GHC 9.14, base\/directory\/filepath\/unix plus the committed
-- sibling modules (imported read-only, never edited).
module Main where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Data.Char (chr, isHexDigit)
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
-- line is ~100 bytes; anything capped or undrained refuses loudly.
digestCaps :: CaptureCaps
digestCaps =
  CaptureCaps
    { capStdout = 4096
    , drainStdout = 4096
    , capStderr = 4096
    , drainStderr = 4096
    }

-- | Digest provider over the established pinned @sha256sum@: run
-- @sha256sum path@ through qualified supervised capture and take the
-- first whitespace-delimited token iff it is exactly 64 hex characters.
-- Anything else (non-'ProcOk', capped\/undrained stdout, malformed
-- output) is a 'Left' refusal string, which 'Pipeline' carries as an
-- integrity refusal. No hash is computed in Haskell.
shaProvider :: FilePath -> FilePath -> Double -> Double -> FilePath -> IO (Either String String)
shaProvider supervisor shaExe timeoutSecs cpuSecs path = do
  outcome <-
    runCaptured
      (SupervisedRequest supervisor shaExe [path] timeoutSecs cpuSecs timeoutSecs)
      digestCaps
  case coProc outcome of
    ProcOk ->
      case coStdout outcome of
        Left capFail ->
          return (Left ("sha256sum stdout undrained for " ++ path ++ ": " ++ show capFail))
        Right drain
          | doCapped drain ->
              return (Left ("sha256sum stdout capped for " ++ path ++ "; refusing"))
          | otherwise ->
              case words (map (chr . fromIntegral) (doKept drain)) of
                (token : _)
                  | length token == 64 && all isHexDigit token -> return (Right token)
                _ ->
                  return (Left ("sha256sum output malformed for " ++ path))
    proc ->
      return (Left ("sha256sum run refused for " ++ path ++ ": " ++ show proc))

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

-- | Read and parse the caller-bound schema document. Failure is usage
-- (exit 2), never a pipeline stage refusal.
readSchema :: FilePath -> Integer -> IO (Either String JVal)
readSchema path cap = do
  input <- readBoundedInput cap path
  case input of
    Left failure -> return (Left ("schema unreadable: " ++ show failure))
    Right bounded ->
      case parseJson (decodedText bounded) of
        Left err -> return (Left ("schema unparsable: " ++ err))
        Right val -> return (Right val)

-- | Run one installed compilation: schema in, pipeline through,
-- receipt out.
runCli :: CliOpts -> IO ExitCode
runCli opts = do
  schema <- readSchema (optSchema opts) (optMaxJstgBytes opts)
  case schema of
    Left why -> do
      hPutStrLn stderr why
      return (ExitFailure 2)
    Right val -> do
      let req =
            PipelineRequest
              { plHome = optHome opts
              , plDigestProvider =
                  Just
                    ( shaProvider
                        (optSupervisor opts)
                        (optSha256sum opts)
                        (optTimeoutSecs opts)
                        (optCpuSecs opts)
                    )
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
