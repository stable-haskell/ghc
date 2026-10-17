-- SPDX-License-Identifier: Apache-2.0
-- | Native source-to-JAR command entry: one source file in, one
-- installed JAR out, through the frozen 'SourceToJar' library.
--
-- Operator prototype evolving toward real compiler UX (still a
-- prototype -- NOT the installed compiler): the canonical invocation
-- is positional with defaults (@Main.hs@, default @Main.jar@, @-o@,
-- @--help@\/@--version@), while install discovery is automatic where
-- the install records it. This CLI reconciles with the existing JSTG
-- prototype CLI ('NativeDriverMain') instead of growing another
-- driver pipeline: schema trust comes from the shared
-- 'DriverBinding' implementation, the installed Python path is
-- untouched, and exit-code\/async behavior matches (0
-- admitted+published, 1 stage refusal, 2 caller usage\/input; async
-- cancels propagate).
--
-- What is automatic vs manual today:
--
-- * automatic: install home (@--home@ override; env\/exe-relative
--   discovery otherwise), schema (defaults to the discovered
--   installed validator schema, which satisfies byte-identity by
--   construction while the pinned-hash leg still recomputes),
--   source spelling resolved against the working directory, output
--   default (@takeBaseName SRC.jar@);
-- * still manual (explicit tool bindings, operator-trusted): the
--   supervisor binary and @sha256sum@ paths. No install-recorded
--   source exists for either yet; folding them into the Make install
--   path (pinned Nix tool paths provided by the installation) is
--   remaining work -- the user must not pass them in the final UX,
--   but this slice does not pretend otherwise.
--
-- Install path (documented, not yet wired): the binary installs next
-- to the Java CLI through the @install-demo@ PREFIX layout
-- (@bin\/@ plus pinned Nix tool paths provided by the
-- installation); adding the native target to that flow belongs to a
-- build-capable window, not this source slice.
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
-- GHC 9.14, base\/directory\/filepath plus the committed sibling
-- modules (imported read-only, never edited).
module Main where

import Data.List (isPrefixOf)
import DriverBinding (bindSchemaFile, installedSchemaOf, shaProvider)
import InstalledResources (discoverInstalledResources)
import SourceToJar
  ( JarFailure (..)
  , JarRequest (..)
  , JarSuccess (..)
  , runSourceToJar
  )
import SupervisedCapture (CaptureCaps (..))
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), takeBaseName)
import System.IO (hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

-- | Installed-program version line for @--version@ (parallel to the
-- Java CLI's line, with a distinct provisional binary name).
nativeVersion :: String
nativeVersion =
  "jvm-unknown-java25-ghc-native 0.1.0-prototype "
    ++ "(target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"

-- | Parsed operator invocation. Tool bindings stay explicit (see the
-- header); everything else resolves with install defaults.
data JarCliOpts = JarCliOpts
  { coHome :: !(Maybe FilePath)
  , coSchema :: !(Maybe FilePath)
  , coSupervisor :: !FilePath
  , coSha256sum :: !FilePath
  , coSource :: !FilePath
  , coJarOut :: !(Maybe FilePath)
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

-- | Usage text naming every flag plus the positional source.
usage :: String -> String
usage prog =
  "usage: "
    ++ prog
    ++ " [SRC] [-o OUT] [-O0|-O1] [--home H] [--schema S]"
    ++ " --supervisor SV --sha256sum E"
    ++ " [--timeout S] [--cpu S] [--max-jstg-bytes N] [--prune]"
    ++ " [--help] [--version]\n"
    ++ "  SRC defaults are not accepted: exactly one source file is required;\n"
    ++ "  OUT defaults to <Base>.jar beside the working directory; schema\n"
    ++ "  defaults to the installed validator schema."

-- | Parse argv: flags anywhere, exactly one positional source, bare
-- @-O0@\/@-O1@ like the reference CLI.
parseArgs :: [String] -> Either String JarCliOpts
parseArgs argv = go argv emptyOpts
  where
    emptyOpts :: JarCliOpts
    emptyOpts =
      JarCliOpts
        { coHome = Nothing
        , coSchema = Nothing
        , coSupervisor = ""
        , coSha256sum = ""
        , coSource = ""
        , coJarOut = Nothing
        , coOpt = "-O1"
        , coTimeoutSecs = 600
        , coCpuSecs = 60
        , coMaxJstgBytes = 1048576
        , coPrune = False
        }
    go :: [String] -> JarCliOpts -> Either String JarCliOpts
    go [] opts = finish opts
    go ("--home" : v : rest) opts = go rest (opts {coHome = Just v})
    go ("--schema" : v : rest) opts = go rest (opts {coSchema = Just v})
    go ("--supervisor" : v : rest) opts = go rest (opts {coSupervisor = v})
    go ("--sha256sum" : v : rest) opts = go rest (opts {coSha256sum = v})
    go ("-o" : v : rest) opts = go rest (opts {coJarOut = Just v})
    go ("-o" : []) _ = Left "missing value for -o"
    go ("-O0" : rest) opts = go rest (opts {coOpt = "-O0"})
    go ("-O1" : rest) opts = go rest (opts {coOpt = "-O1"})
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
    go (arg : rest) opts
      | "-" `isPrefixOf` arg = Left ("unknown or incomplete flag: " ++ arg)
      | null (coSource opts) = go rest (opts {coSource = arg})
      | otherwise = Left "at most one source file"
    finish :: JarCliOpts -> Either String JarCliOpts
    finish opts
      | null (coSupervisor opts) = Left "missing --supervisor"
      | null (coSha256sum opts) = Left "missing --sha256sum"
      | null (coSource opts) = Left "missing source file"
      | otherwise = Right opts

-- | Resolve the source spelling against the working directory (the
-- library keeps its absolute-only contract; the CLI resolves once up
-- front) and default the output beside it.
resolvePaths :: JarCliOpts -> IO (FilePath, FilePath)
resolvePaths opts = do
  cwd <- getCurrentDirectory
  let src = cwd </> coSource opts
      out = case coJarOut opts of
        Just given -> given
        Nothing -> cwd </> (takeBaseName (coSource opts) ++ ".jar")
  return (src, out)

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
          installed = installedSchemaOf resources
          schemaPath = case coSchema opts of
            Just given -> given
            Nothing -> installed
      schema <- bindSchemaFile (coMaxJstgBytes opts) schemaPath provider installed
      case schema of
        Left why -> do
          hPutStrLn stderr why
          return (ExitFailure 2)
        Right val -> do
          (src, out) <- resolvePaths opts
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
                , jrSource = src
                , jrOutput = out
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

-- | Entry point: @--help@\/@--version@ win wherever they appear.
main :: IO ()
main = do
  argv <- getArgs
  prog <- getProgName
  if "--help" `elem` argv
    then do
      putStrLn (usage prog)
      exitWith ExitSuccess
    else if "--version" `elem` argv
      then do
        putStrLn nativeVersion
        exitWith ExitSuccess
      else case parseArgs argv of
        Left why -> do
          hPutStrLn stderr why
          hPutStrLn stderr (usage prog)
          exitWith (ExitFailure 2)
        Right opts -> runJar opts >>= exitWith
