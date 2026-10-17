-- SPDX-License-Identifier: Apache-2.0
-- | Native source-to-JAR command entry: one source file in, one
-- installed JAR out, through the frozen 'SourceToJar' library.
--
-- This CLI reconciles with the existing JSTG prototype CLI
-- ('NativeDriverMain') instead of growing another driver pipeline:
-- schema trust comes from the shared 'DriverBinding' implementation
-- (byte-identity plus pinned hash plus canonical preflight), the
-- installed Python path is untouched, and exit-code/async behavior
-- matches (0 admitted+published, 1 stage refusal, 2 caller
-- usage\/input; async cancels propagate).
--
-- Actual remaining native-CLI support (NOT claimed as migrated):
--
-- * metadata pruning: @--prune@ passes through and the library
--   refuses it loudly until the pruning slice lands;
-- * no timings record, no per-stage diagnostics beyond refusal
--   evidence, fixed 1MiB stage caps;
-- * validation is native 'FullValidation' where the reference uses
--   the installed Python @jstg2@ lane -- Python-validator parity
--   stays outstanding, so equivalence is NOT demonstrated here and
--   the installed Python path must not be retired on this CLI's
--   account.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck, argv-parse legs, and execution are owed to a Root
-- strict window; no GHC\/java\/build launch happened here. Pinned
-- GHC 9.14, base plus the committed sibling modules (imported
-- read-only, never edited).
module Main where

import DriverBinding (bindSchemaFile, installedSchemaOf, shaProvider)
import InstalledResources (discoverInstalledResources)
import SourceToJar
  ( JarFailure (..)
  , JarRequest (..)
  , JarSuccess (..)
  , runSourceToJar
  )
import SupervisedCapture (CaptureCaps (..))
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

-- | Parsed operator invocation. Every tool path is caller-bound; this
-- module resolves nothing and defaults no provider.
data JarCliOpts = JarCliOpts
  { coHome :: !(Maybe FilePath)
  , coSchema :: !FilePath
  , coSupervisor :: !FilePath
  , coSha256sum :: !FilePath
  , coSource :: !FilePath
  , coJarOut :: !FilePath
  , coOpt :: !String
  , coTimeoutSecs :: !Double
  , coCpuSecs :: !Double
  , coMaxJstgBytes :: !Integer
  , coPrune :: !Bool
  } deriving (Eq, Show)

-- | Fixed stage caps (1MiB each way), matching the prototype CLI
-- defaults; per-run tuning is not yet CLI support.
jarCaps :: CaptureCaps
jarCaps =
  CaptureCaps
    { capStdout = 1048576
    , drainStdout = 1048576
    , capStderr = 1048576
    , drainStderr = 1048576
    }

-- | Usage text naming every flag.
usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " [--home H] --schema S --supervisor SV --sha256sum E"
    ++ " --source SRC --jar-out JAR [--opt -O0|-O1]"
    ++ " [--timeout S] [--cpu S] [--max-jstg-bytes N] [--prune]"

-- | Parse argv. No frontend flags: the library builds the frontend
-- invocation from the install layout itself.
parseArgs :: [String] -> Either String JarCliOpts
parseArgs argv = go argv emptyOpts
  where
    emptyOpts :: JarCliOpts
    emptyOpts =
      JarCliOpts
        { coHome = Nothing
        , coSchema = ""
        , coSupervisor = ""
        , coSha256sum = ""
        , coSource = ""
        , coJarOut = ""
        , coOpt = "-O1"
        , coTimeoutSecs = 600
        , coCpuSecs = 60
        , coMaxJstgBytes = 1048576
        , coPrune = False
        }
    go :: [String] -> JarCliOpts -> Either String JarCliOpts
    go [] opts = finish opts
    go ("--home" : v : rest) opts = go rest (opts {coHome = Just v})
    go ("--schema" : v : rest) opts = go rest (opts {coSchema = v})
    go ("--supervisor" : v : rest) opts = go rest (opts {coSupervisor = v})
    go ("--sha256sum" : v : rest) opts = go rest (opts {coSha256sum = v})
    go ("--source" : v : rest) opts = go rest (opts {coSource = v})
    go ("--jar-out" : v : rest) opts = go rest (opts {coJarOut = v})
    go ("--opt" : v : rest) opts = go rest (opts {coOpt = v})
    go ("--timeout" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coTimeoutSecs = n})
        _ -> Left ("--timeout needs positive seconds, got: " ++ v)
    go ("--cpu" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coCpuSecs = n})
        _ -> Left ("--cpu needs positive seconds, got: " ++ v)
    go ("--max-jstg-bytes" : v : rest) opts =
      case readMaybe v of
        Just n | n > 0 -> go rest (opts {coMaxJstgBytes = n})
        _ -> Left ("--max-jstg-bytes needs a positive integer, got: " ++ v)
    go ("--prune" : rest) opts = go rest (opts {coPrune = True})
    go (flag : _) _ = Left ("unknown or incomplete flag: " ++ flag)
    finish :: JarCliOpts -> Either String JarCliOpts
    finish opts
      | null (coSchema opts) = Left "missing --schema"
      | null (coSupervisor opts) = Left "missing --supervisor"
      | null (coSha256sum opts) = Left "missing --sha256sum"
      | null (coSource opts) = Left "missing --source"
      | null (coJarOut opts) = Left "missing --jar-out"
      | otherwise = Right opts

-- | Run one source-to-JAR compilation: discover, bind schema, run the
-- frozen library, report the receipt.
runJar :: JarCliOpts -> IO ExitCode
runJar opts = do
  disco <- discoverInstalledResources (coHome opts)
  case disco of
    Left refusal -> do
      hPutStrLn stderr ("install undiscoverable: " ++ show refusal)
      return (ExitFailure 2)
    Right resources -> do
      let provider = shaProvider (coSupervisor opts) (coSha256sum opts) (coTimeoutSecs opts) (coCpuSecs opts)
      schema <- bindSchemaFile (coMaxJstgBytes opts) (coSchema opts) provider (installedSchemaOf resources)
      case schema of
        Left why -> do
          hPutStrLn stderr why
          return (ExitFailure 2)
        Right val -> do
          outcome <-
            runSourceToJar
              (JarRequest
                { jrHome = coHome opts
                , jrDigestProvider = Just provider
                , jrSchema = val
                , jrMaxJstgBytes = coMaxJstgBytes opts
                , jrSupervisor = coSupervisor opts
                , jrTimeoutSecs = coTimeoutSecs opts
                , jrCpuSecs = coCpuSecs opts
                , jrCaps = jarCaps
                , jrSource = coSource opts
                , jrOutput = coJarOut opts
                , jrOpt = coOpt opts
                , jrPrune = coPrune opts
                })
          case outcome of
            Left failure -> do
              hPutStrLn stderr ("source-to-jar refused: " ++ show failure)
              case failure of
                JarUsage _ -> return (ExitFailure 2)
                _ -> return (ExitFailure 1)
            Right success -> do
              hPutStrLn stdout ("published " ++ jsOutput success ++ " " ++ show (jsBytes success) ++ "B")
              return ExitSuccess

-- | Entry point.
main :: IO ()
main = do
  argv <- getArgs
  prog <- getProgName
  case parseArgs argv of
    Left why -> do
      hPutStrLn stderr why
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right opts -> runJar opts >>= exitWith
